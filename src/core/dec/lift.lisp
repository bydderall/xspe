;;;; lift.lisp - a function's instructions as values in SSA form, from what each instruction's description says it does.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;   (define-dec-lifter PREFIX :isa ISA :abi ABI [:assume ((PLACE VALUE) ...)] [:notes (FUNCTION ...)])
;;;;
;;;; makes (PREFIX-LIFT f), which fills the tables of function f (DF-ADDR), and (PREFIX-SWEEP lo hi), which finds the
;;;; functions of a range of code. Every instruction of ISA gives lifting code made from its canonical body (isel's
;;;; INSN-CANON): each operation makes a value (DEC-MK, folded), each place read or written is a variable of the SSA
;;;; form, and a test on a field or a known mode is decided while lifting. :ASSUME gives the places that the program does not
;;;; change: a mode register's value, with a MASK only these bits of it ((PLACE VALUE MASK)). :NOTES names the
;;;; description's functions that only record something for an emulator. What the decompiler takes for granted, and a
;;;; compiler's output keeps:
;;;;   - an instruction does not trap: where one side of a test only raises an exception, the other is what happens;
;;;;   - the operands of a float operation are numbers, no NaN or subnormal one that the processor treats apart, and nothing
;;;;     reads the sticky exception flags;
;;;;   - an operand that an instruction rounds to fewer bits of fraction first has no more than those;
;;;;   - a float of half a register's width leaves nothing in the other half;
;;;;   - an address that the description translates (DEFINE-GUEST-ADDRESS-MAP) is the address the program means;
;;;;   - an object of the frame whose address goes where nothing tells how much of it is used ends before the first word that
;;;;     the function writes itself before it ever reads it;
;;;;   - a function keeps the registers that its convention (DEFABI) says it keeps.
;;;;
;;;; The SSA form is made while lifting, after [BRAUN13]: a read in a block with no write of the variable before it is a
;;;; phi, filled in when all edges are known. A word of the stack frame whose address goes nowhere is a variable too. What
;;;; lifting finds out too late (a branch into the middle of a block, a jump table's targets, a stack word whose address is
;;;; taken) starts the function again with it known.

(in-package :core.dec)

;;; ---- at build time: an instruction's body as lifting code ----------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *lf* nil "the lifter being made: a plist")
  (defvar *lf-fields* nil "((field . width) ...) of the instruction")
  (defvar *lf-env* nil "((name kind . nat) ...): the body's variables; kind :static (a host value) or :value")
  (defvar *lf-defs* nil "((name . form) ...): what the body binds its variables to, for LF-APART-P")
  (defvar *lf-floats* nil "((name . width) ...): the body's variables that hold a float's bits")

  (defun lf-is (x name) (and (symbolp x) x (string= (symbol-name x) name)))
  (defun lf-in (x names) (and (symbolp x) x (member (symbol-name x) names :test #'string=) t))
  (defun lf-isel (name) (or (find-symbol name :isel) (error "dec: isel has no ~A" name)))
  (defun lf-no (why &rest args) (throw 'lf-no (list* why args)))
  (defun lf-bits (hi) (max 1 (integer-length hi)))

  (defun lf-const (x)
    "the integer X is, a number, a constant's name or a rounding mode's, or nil"
    (cond ((integerp x) x)
          ((position x '(:rne :rtz :rdn :rup :rmm)))
          ((and x (symbolp x) (not (keywordp x)) (not (eq x t)) (not (assoc x *lf-env*)) (not (assoc x *lf-fields*))
                (boundp x) (integerp (symbol-value x)))
           (symbol-value x))))

  (defparameter *lf-static-ops*
    '("+" "-" "*" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "ASH" "WRAP" "SEXT" "BIT-AT" "BIT-FIELD" "IF" "AND" "OR" "NOT" "=" "/="
      "<" ">" "<=" ">=" "EQL" "EQ" "ZEROP" "COND" "LET" "LET*" "PROGN" "MIN" "MAX" "FLOOR" "MOD" "ONES" "LOGBITP" "LOGTEST" "LDB"
      "BYTE" "1+" "1-" "B2I" "INTEGER-LENGTH" "LOGANDC2" "CEILING" "LOGCOUNT" "CASE" "DPB" "TRUNCATE" "REM" "EXPT" "ABS"
      "LANE-REPEAT"))

  (defun lf-static-p (x)
    "does X read only the instruction's fields?"
    (cond ((integerp x) t) ((eq x t) t) ((null x) t)
          ((symbolp x)
           (let ((v (assoc x *lf-env*)))
             (cond (v (eq (second v) :static)) ((assoc x *lf-fields*) t) ((lf-const x) t))))
          ((atom x) nil)
          ((lf-in (car x) '("LET" "LET*"))
           (let ((*lf-env* *lf-env*))
             (and (every (lambda (b) (and (consp b) (prog1 (lf-static-p (second b)) (push (list* (first b) :static nil) *lf-env*))))
                         (second x))
                  (every #'lf-static-p (cddr x)))))
          ((lf-is (car x) "COND") (every (lambda (c) (every #'lf-static-p c)) (cdr x)))
          ((lf-is (car x) "CASE") (and (lf-static-p (second x)) (every (lambda (c) (every #'lf-static-p (cdr c))) (cddr x))))
          ((lf-in (car x) *lf-static-ops*) (every #'lf-static-p (cdr x)))))

  ;; ---- places

  (defun lf-file (x)
    "the register file and index form that X reads: (:REG i), (:RF name [i]), (ACCESSOR cpu), (AREF (ACCESSOR cpu) i)"
    (let ((files (getf *lf* :files)))
      (flet ((by-slot (s) (find s files :key (lambda (f) (getf f :slot)))))
        (cond ((atom x) nil)
              ((eq (car x) :reg) (values (find :gpr files :key (lambda (f) (getf f :role))) (second x)))
              ((lf-is (car x) "RF")
               (values (find (symbol-name (second x)) files :key (lambda (f) (symbol-name (getf f :name))) :test #'string=)
                       (or (third x) 0)))
              ((and (lf-is (car x) "AREF") (consp (second x)) (symbolp (car (second x))))
               (values (by-slot (car (second x))) (third x)))
              ((and (symbolp (car x)) (= (length x) 2) (lf-is (second x) "CPU")) (values (by-slot (car x)) 0))))))

  (defun lf-control (x)
    "the control place that X is: :pc :npc :nnpc :taken :exc, or nil"
    (let ((c (getf *lf* :control)))
      (cond ((equal x (getf c :pc)) :pc) ((equal x (getf c :npc)) :npc) ((equal x (getf c :nnpc)) :nnpc)
            ((and (getf c :taken) (equal x (getf c :taken))) :taken)
            ((equal x (getf *lf* :exc)) :exc))))

  (defun lf-assumed (x)
    (find x (getf *lf* :assume) :key #'first :test #'equal))

  ;; ---- what an expression can be: (lo . hi)

  (defun lf-fmt (x) (case x (:f16 16) (:f32 32) (:f64 64) (t (lf-no "float format" x))))
  (defparameter *lf-float-2* '(("FADD" . fadd) ("FSUB" . fsub) ("FMUL" . fmul) ("FDIV" . fdiv)))
  (defparameter *lf-float-cmp* '(("FEQ" . feq) ("FLT" . flt) ("FLE" . fle) ("FUNORD" . funord)))
  (defparameter *lf-apart* '("FNAN-P" "FSNAN-P" "FQNAN-P" "FINF-P" "FSUBNORMAL-P" "FFLAGS")
    "tests of what the decompiler takes as not happening (the header)")
  (defparameter *lf-tests*
    '("=" "/=" "<" ">" "<=" ">=" "EQL" "EQ" "AND" "OR" "NOT" "ZEROP" "PLUSP" "MINUSP" "LOGTEST" "LOGBITP" "FZERO-P"))

  (defun lf-address-map (x)
    "the address of the call X of a function declared to translate one, or nil"
    (and (consp x) (symbolp (car x))
         (let ((m (find-if (lambda (m) (and (eq (second m) (car x)) (eq (first m) (getf *lf* :isa)))) (getf *lf* :maps))))
           (and m (integerp (third m)) (nth (third m) (cdr x))))))

  (defun lf-flag (x)
    "the field that (:FLAG FILE NAME [INDEX]) names: its file, its lowest bit (a form), its width; or nil"
    (when (and (consp x) (eq (car x) :flag))
      (let* ((f (find (symbol-name (second x)) (getf *lf* :files) :key (lambda (f) (symbol-name (getf f :name))) :test #'string=))
             (d (and f (find (symbol-name (third x)) (getf f :fields) :key (lambda (d) (symbol-name (first d))) :test #'string=))))
        (unless d (lf-no "flag" x))
        (values f (core::field-pos d (fourth x)) (third d)))))

  (defun lf-read-flag (x)
    (multiple-value-bind (f pos n) (lf-flag x)
      (unless (lf-static-p pos) (lf-no "flag by a value" x))
      (cond ((/= (getf f :unit) 1) (lf-tr `(bit-field (:rf ,(getf f :name)) ,pos ,n) (lf-width (lf-full n))))
            ((= n 1) `(dec-lf-get (+ ,(getf f :base) ,(lf-host pos))))
            (t (reduce (lambda (a b) `(dec-mk (dop or) 8 ,a ,b))
                       (loop for k below n collect `(dec-mk (dop shl) 8 (dec-mk-fit 8 (dec-lf-get (+ ,(getf f :base) ,(lf-host pos) ,k)) 0) (dec-k 8 ,k))))))))

  (defun lf-write-flag (x value)
    (multiple-value-bind (f pos n) (lf-flag x)
      (unless (lf-static-p pos) (lf-no "flag by a value" x))
      (cond ((/= (getf f :unit) 1) (lf-write f 0 `(dpb ,value (byte ,n ,pos) (:rf ,(getf f :name)))))
            ((= n 1) `(dec-lf-put (+ ,(getf f :base) ,(lf-host pos)) ,(lf-tr value 1)))
            (t (let ((v (gensym "V")))
                 `(let ((,v ,(lf-tr value 8)))
                    (declare (type (unsigned-byte 32) ,v))
                    ,@(loop for k below n collect `(dec-lf-put (+ ,(getf f :base) ,(lf-host pos) ,k) (dec-mk-bits 1 ,v ,k)))))))))

  (defun lf-case-if (x)
    "a CASE as nested IFs on its key"
    (destructuring-bind (key &rest clauses) (cdr x)
      (labels ((nest (cs)
                 (when cs
                   (destructuring-bind (k . body) (car cs)
                     (cond ((or (eq k t) (lf-in k '("T" "OTHERWISE"))) `(progn ,@body))
                           (t `(if (or ,@(mapcar (lambda (v) `(= ,key ,v)) (if (listp k) k (list k)))) (progn ,@body) ,(nest (cdr cs)))))))))
        (nest clauses))))

  (defun lf-static-case (x fn)
    "a CASE on a field: a CASE of the lifter, each clause's body what FN gives for it"
    `(case ,(lf-host (second x))
       ,@(mapcar (lambda (c) (list (if (lf-in (car c) '("T" "OTHERWISE")) 'otherwise (car c)) (funcall fn `(progn ,@(cdr c))))) (cddr x))))

  (defun lf-case-nat (x)
    (let ((rs (mapcar (lambda (c) (lf-nat `(progn ,@(cdr c)))) (cddr x))))
      (cons (reduce #'min rs :key #'car) (reduce #'max rs :key #'cdr))))

  (defun lf-range-ash (r k)
    (let ((a (ash (car r) (car k))) (b (ash (car r) (cdr k))) (c (ash (cdr r) (car k))) (d (ash (cdr r) (cdr k))))
      (cons (min a b c d) (max a b c d))))

  (defun lf-full (w) (cons 0 (1- (ash 1 w))))

  (defun lf-nat (x)
    "the least and the greatest value of the expression X"
    (let ((k (lf-const x)))
      (cond
        (k (cons k k))
        ((eq x t) '(1 . 1)) ((null x) '(0 . 0))
        ((symbolp x)
         (let ((v (assoc x *lf-env*)) (f (assoc x *lf-fields*)))
           (cond (v (cddr v)) (f (lf-full (cdr f))) (t (lf-no "variable" x)))))
        ((atom x) (lf-no "atom" x))
        ((lf-control x) (lf-full 64))
        ((lf-flag x) (lf-full (nth-value 2 (lf-flag x))))
        ((lf-in (car x) '("CARRY-OUT" "ADD-OVERFLOW" "SUB-OVERFLOW")) '(0 . 1))
        ((lf-in (car x) '("CLZ" "CTZ")) (cons 0 (lf-const (second x))))
        ((lf-in (car x) '("BSWAP" "ROTL" "ROTR")) (lf-full (or (lf-const (second x)) (lf-no "width" x))))
        ((lf-is (car x) "INTEGER-LENGTH") (cons 0 (integer-length (cdr (lf-nat (second x))))))
        ((lf-is (car x) "FQUIET") (lf-full (lf-fmt (second x))))
        ((lf-is (car x) "CASE") (lf-case-nat x))
        ((lf-in (car x) '("LOGANDC2")) (lf-nat (second x)))
        ((lf-file x) (lf-full (getf (lf-file x) :storage)))
        ((lf-address-map x) (lf-nat (lf-address-map x)))
        ((lf-in (car x) *lf-tests*) '(0 . 1))
        ((lf-in (car x) *lf-apart*) '(0 . 0))
        ((lf-in (car x) '("B2I" "BIT-AT" "FSIGN" "FZERO-P")) '(0 . 1))
        ((assoc (symbol-name (car x)) *lf-float-cmp* :test #'string=) '(0 . 1))
        ((assoc (symbol-name (car x)) *lf-float-2* :test #'string=) (lf-full (lf-fmt (second x))))
        ((lf-in (car x) '("FSQRT" "FCVT" "INT-TO-F" "FROUND-INT" "FFMA" "FNEG" "FABS")) (lf-full (lf-fmt (second x))))
        ((lf-is (car x) "FCVT-TO-INT") (cons (lf-const (fifth x)) (lf-const (sixth x))))
        ((lf-in (car x) '("MEM-READ" "WMEM-READ")) (lf-full (or (lf-const (second x)) (lf-no "access size" x))))
        ((lf-is (car x) "WRAP")
         (let ((n (or (lf-const (second x)) (lf-no "width" x))) (r (lf-nat (third x))))
           (if (and (>= (car r) 0) (< (cdr r) (ash 1 n))) r (lf-full n))))
        ((lf-is (car x) "SEXT")
         (let* ((n (or (lf-const (second x)) (lf-no "width" x))) (h (ash 1 (1- n))) (r (lf-nat (third x))))
           (if (and (>= (car r) 0) (< (cdr r) h)) r (cons (- h) (1- h)))))
        ((lf-is (car x) "ONES") (lf-full 64))
        ((lf-is (car x) "BIT-FIELD") (lf-full (or (lf-const (fourth x)) (lf-no "width" x))))
        ((lf-is (car x) "LDB") (lf-full (or (lf-const (second (second x))) (lf-no "width" x))))
        ((lf-is (car x) "DPB") (let ((r (lf-nat (fourth x)))) (cons (min 0 (car r)) (max (cdr r) (1- (ash 1 64))))))
        ((lf-is (car x) "+")
         (let ((rs (mapcar #'lf-nat (cdr x)))) (cons (reduce #'+ rs :key #'car) (reduce #'+ rs :key #'cdr))))
        ((lf-is (car x) "1+") (lf-nat `(+ ,(second x) 1)))
        ((lf-is (car x) "1-") (lf-nat `(- ,(second x) 1)))
        ((lf-is (car x) "-")
         (let ((rs (mapcar #'lf-nat (cdr x))))
           (if (rest rs)
               (cons (- (car (first rs)) (reduce #'+ (rest rs) :key #'cdr)) (- (cdr (first rs)) (reduce #'+ (rest rs) :key #'car)))
               (cons (- (cdr (first rs))) (- (car (first rs)))))))
        ((lf-is (car x) "*")
         (reduce (lambda (p q) (let ((l (list (* (car p) (car q)) (* (car p) (cdr q)) (* (cdr p) (car q)) (* (cdr p) (cdr q)))))
                                 (cons (reduce #'min l) (reduce #'max l))))
                 (mapcar #'lf-nat (cdr x))))
        ((lf-in (car x) '("TRUNCATE" "FLOOR"))
         (let* ((r (lf-nat (second x))) (m (max (abs (car r)) (abs (cdr r)))))
           (cons (if (and (>= (car r) 0) (>= (car (lf-nat (third x))) 0)) 0 (- m)) m)))
        ((lf-in (car x) '("REM" "MOD"))
         (let* ((r (lf-nat (third x))) (m (max (abs (car r)) (abs (cdr r)))))
           (cons (if (>= (car (lf-nat (second x))) 0) 0 (- m)) m)))
        ((lf-is (car x) "LOGAND")
         (let* ((rs (mapcar #'lf-nat (cdr x))) (ps (remove-if (lambda (r) (< (car r) 0)) rs)))
           (if ps (cons 0 (reduce #'min ps :key #'cdr)) (cons (- (ash 1 63)) (1- (ash 1 63))))))
        ((lf-in (car x) '("LOGIOR" "LOGXOR"))
         (let* ((rs (mapcar #'lf-nat (cdr x))) (n (reduce #'max (mapcar (lambda (r) (max (integer-length (car r)) (integer-length (cdr r)))) rs))))
           (cons (if (every (lambda (r) (>= (car r) 0)) rs) 0 (- (ash 1 n))) (1- (ash 1 n)))))
        ((lf-is (car x) "LOGNOT") (let ((r (lf-nat (second x)))) (cons (- -1 (cdr r)) (- -1 (car r)))))
        ((lf-is (car x) "ASH")
         (let ((r (lf-nat (second x))) (k (lf-nat (third x))))
           (when (or (> (cdr k) 128) (< (car k) -128)) (lf-no "shift" x))
           (lf-range-ash r k)))
        ((lf-narrowed x) (lf-full 32))
        ((lf-is (car x) "UNDEFINED") (lf-full (lf-const (second x))))
        ((and (lf-in (car x) '("IF")) (lf-never-p (second x))) (lf-nat (fourth x)))
        ((lf-in (car x) '("IF"))
         (let ((a (lf-nat (third x))) (b (lf-nat (fourth x)))) (cons (min (car a) (car b)) (max (cdr a) (cdr b)))))
        ((lf-is (car x) "COND") (lf-nat (lf-cond-if (cdr x))))
        ((lf-is (car x) "PROGN") (lf-nat (car (last x))))
        ((lf-in (car x) '("LET" "LET*")) (lf-with-nats (second x) (lambda () (lf-nat (car (last x))))))
        ((lf-in (car x) '("MIN" "MAX"))
         (let ((rs (mapcar #'lf-nat (cdr x)))) (cons (reduce #'min rs :key #'car) (reduce #'max rs :key #'cdr))))
        (t (lf-no "operation" (car x))))))

  (defun lf-with-nats (binds fn)
    (let ((*lf-env* *lf-env*))
      (dolist (b binds) (push (list* (first b) (if (lf-static-p (second b)) :static :value) (lf-nat (second b))) *lf-env*))
      (funcall fn)))

  (defun lf-cond-if (clauses)
    "a COND's clauses as nested IFs"
    (if (null clauses)
        nil
        (destructuring-bind (test . body) (car clauses)
          (if (or (eq test t) (lf-is test "T"))
              `(progn ,@body)
              `(if ,test (progn ,@body) ,(lf-cond-if (cdr clauses)))))))

  (defun lf-width (r)
    "the bits that hold every value of the range R: unsigned, or signed when it has negative ones; the second value: signed?"
    (let* ((signed (< (car r) 0))
           (n (if signed (1+ (max (integer-length (car r)) (integer-length (cdr r)))) (lf-bits (cdr r)))))
      (values (or (find n '(1 8 16 32 64) :test #'<=) (lf-no "wider than 64 bits" n)) signed)))

  ;; ---- expressions: code that gives the value X in W bits, its value modulo 2^W

  (defun lf-host (x)
    "the static X as code of the lifter: the same, the names of this package"
    (cond ((lf-const x)) ((atom x) (let ((v (assoc x *lf-env*))) (if (and v (eq (second v) :static)) x x)))
          ((lf-is (car x) "B2I") `(if ,(lf-host (second x)) 1 0))
          ((lf-in (car x) '("LET" "LET*"))
           `(,(car x) ,(mapcar (lambda (b) (list (first b) (lf-host (second b)))) (second x)) ,@(mapcar #'lf-host (cddr x))))
          ((lf-is (car x) "COND") `(cond ,@(mapcar (lambda (c) (mapcar #'lf-host c)) (cdr x))))
          (t (cons (car x) (mapcar #'lf-host (cdr x))))))

  (defun lf-never-p (x)
    "is X a test that is false whatever the program does, by what the header takes for granted?"
    (and (consp x) (not (lf-static-p x))
         (or (lf-in (car x) *lf-apart*)
             (and (lf-is (car x) "AND") (some #'lf-never-p (cdr x)))
             (and (lf-is (car x) "OR") (cdr x) (every #'lf-never-p (cdr x)))
             (lf-apart-p x))))

  (defun lf-address (x)
    "the address X as the program means it: without the cut to the bits that the description's memory has"
    (let ((w (getf *lf* :addr-width)))
      (flet ((cut (n rest) (if (and (integerp n) (>= n 32) (< n w)) (lf-address rest) x)))
        (cond ((atom x) x)
              ((lf-is (car x) "WRAP") (cut (lf-const (second x)) (third x)))
              ((and (lf-is (car x) "LDB") (eql (third (second x)) 0)) (cut (lf-const (second (second x))) (third x)))
              ((and (lf-is (car x) "BIT-FIELD") (eql (third x) 0)) (cut (lf-const (fourth x)) (second x)))
              (t x)))))

  (defun lf-fit (code from to signed)
    (if (= from to) code `(dec-mk-fit ,to ,code ,(if signed 1 0))))

  (defun lf-own (x)
    "X in the width of its range: code, width, signed"
    (multiple-value-bind (n signed) (lf-width (lf-nat x)) (values (lf-tr x n) n signed)))

  (defun lf-tr (x w)
    (let ((k (lf-const x)))
      (cond
        (k `(dec-k ,w ,(ldb (byte 64 0) k)))
        ((lf-static-p x)
         (if (or (eq x t) (null x) (and (consp x) (lf-in (car x) *lf-tests*)))
             `(dec-k ,w (if ,(lf-host x) 1 0))
             `(dec-k ,w (wrap 64 ,(lf-host x)))))
        ((symbolp x)
         (let ((v (assoc x *lf-env*)))
           (unless v (lf-no "variable" x))
           (multiple-value-bind (n signed) (lf-width (cddr v)) (lf-fit x n w signed))))
        ((and (lf-assumed x) (null (third (lf-assumed x)))) `(dec-k ,w ,(second (lf-assumed x))))
        ((lf-control x)
         (ecase (lf-control x)
           (:pc `(dec-k ,w *dec-at-address*))
           (:npc `(dec-k ,w (+ *dec-at-address* ,(getf *lf* :insn-bytes))))
           (:nnpc `(dec-mk-fit ,w (dec-lf-get +lf-var-next+) 0))
           ((:taken :exc) `(dec-k ,w 0))))
        ((lf-file x)
         (multiple-value-bind (f i) (lf-file x)
           (let ((n (getf f :storage)) (known (lf-assumed x)))
             (lf-fit (if known
                         `(dec-mk (dop or) ,n (dec-mk (dop and) ,n ,(lf-read f i) (dec-k ,n ,(logxor (third known) (1- (ash 1 n)))))
                                  (dec-k ,n ,(second known)))
                         (lf-read f i w))
                     (if (and (not known) (> n 64)) (max w (getf f :unit)) n) w nil))))
        ((lf-address-map x) (lf-tr (lf-address-map x) w))
        ((lf-rounded x) (lf-tr (lf-rounded x) w))
        ((lf-in (car x) *lf-tests*) (lf-fit (lf-test x) 1 w nil))
        ((lf-in (car x) *lf-apart*) `(dec-k ,w 0))
        ((lf-is (car x) "B2I") (lf-fit (lf-test (second x)) 1 w nil))
        ((assoc (symbol-name (car x)) *lf-float-cmp* :test #'string=)
         (let ((n (lf-fmt (second x))))
           (lf-fit `(dec-mk (dop ,(cdr (assoc (symbol-name (car x)) *lf-float-cmp* :test #'string=))) 1
                            ,(lf-tr (third x) n) ,(lf-tr (fourth x) n))
                   1 w nil)))
        ((assoc (symbol-name (car x)) *lf-float-2* :test #'string=)
         (let ((n (lf-fmt (second x))))
           (lf-fit `(dec-mk (dop ,(cdr (assoc (symbol-name (car x)) *lf-float-2* :test #'string=))) ,n
                            ,(lf-tr (fourth x) n) ,(lf-tr (fifth x) n))
                   n w nil)))
        ((lf-is (car x) "FFMA")
         (let ((n (lf-fmt (second x))))
           (lf-fit `(dec-vn-value (dop fma) ,n ,(lf-tr (fourth x) n) ,(lf-tr (fifth x) n) ,(lf-tr (sixth x) n) 0) n w nil)))
        ((lf-in (car x) '("FNEG" "FABS"))
         (let ((n (lf-fmt (second x)))) (lf-fit `(dec-mk-1 (dop ,(if (lf-is (car x) "FNEG") 'fneg 'fabs)) ,n ,(lf-tr (third x) n)) n w nil)))
        ((lf-is (car x) "FSQRT") (let ((n (lf-fmt (second x)))) (lf-fit `(dec-mk-1 (dop fsqrt) ,n ,(lf-tr (fourth x) n)) n w nil)))
        ((lf-is (car x) "FCVT")
         (let ((n (lf-fmt (second x)))) (lf-fit `(dec-mk-1 (dop ftof) ,n ,(lf-tr (fifth x) (lf-fmt (third x)))) n w nil)))
        ((lf-is (car x) "INT-TO-F")
         (let ((n (lf-fmt (second x))))
           (multiple-value-bind (m signed) (lf-width (lf-nat (fourth x)))
             (let ((m (max m 32)))
               (lf-fit `(dec-mk-1 ,(if signed '(dop itof) '(dop utof)) ,n ,(lf-tr (fourth x) m)) n w nil)))))
        ((lf-is (car x) "FROUND-INT")
         (let ((n (lf-fmt (second x))))
           (lf-fit (if (eq (third x) :rtz)
                       `(dec-lf-round ,n 0 ,(lf-tr (fourth x) n))
                       `(dec-lf-round-by ,n ,(lf-tr (third x) 8) ,(lf-tr (fourth x) n)))
                   n w nil)))
        ((lf-is (car x) "FCVT-TO-INT")
         (let ((n (lf-fmt (second x))) (to (if (<= w 32) 32 64)))
           (lf-fit `(dec-mk-1 ,(if (< (car (lf-nat x)) 0) '(dop ftoi) '(dop ftou)) ,to ,(lf-tr (fourth x) n)) to w t)))
        ((lf-flag x) (lf-fit (lf-read-flag x) (lf-width (lf-nat x)) w nil))
        ((lf-is (car x) "CARRY-OUT")
         (let ((n (lf-const (second x))))
           (lf-fit `(dec-lf-carry ,n ,(lf-tr (third x) n) ,(lf-tr (fourth x) n) ,(lf-test `(= ,(or (fifth x) 0) 1))) 1 w nil)))
        ((lf-is (car x) "ADD-OVERFLOW")
         (let ((n (lf-const (second x))))
           (lf-fit `(dec-lf-overflow ,n ,(lf-tr (third x) n) ,(lf-tr (fourth x) n) ,(lf-test `(= ,(or (fifth x) 0) 1))) 1 w nil)))
        ((lf-is (car x) "SUB-OVERFLOW")
         (let ((n (lf-const (second x))))
           (lf-fit `(dec-lf-overflow ,n ,(lf-tr (third x) n) ,(lf-tr `(lognot ,(fourth x)) n) (dec-k 1 1)) 1 w nil)))
        ((lf-in (car x) '("CLZ" "CTZ" "BSWAP"))
         (let ((n (lf-const (second x))))
           (lf-fit `(dec-mk-1 (dop ,(cdr (assoc (symbol-name (car x)) '(("CLZ" . clz) ("CTZ" . ctz) ("BSWAP" . bswap)) :test #'string=))) ,n
                              ,(lf-tr (third x) n))
                   n w nil)))
        ((lf-in (car x) '("ROTL" "ROTR"))
         (let* ((n (lf-const (second x))) (by (lf-tr (fourth x) n)))
           (lf-fit `(dec-mk (dop rol) ,n ,(lf-tr (third x) n) ,(if (lf-is (car x) "ROTL") by `(dec-mk (dop and) ,n (dec-mk-1 (dop neg) ,n ,by) (dec-k ,n ,(1- n)))))
                   n w nil)))
        ((lf-is (car x) "INTEGER-LENGTH")
         (let ((n (max 32 (lf-width (lf-nat (second x))))))
           (lf-fit `(dec-mk (dop sub) ,n (dec-k ,n ,n) (dec-mk-1 (dop clz) ,n ,(lf-tr (second x) n))) n w nil)))
        ;; a NaN made a quiet one: the numbers stay as they are
        ((lf-is (car x) "FQUIET") (let ((n (lf-fmt (second x)))) (lf-fit (lf-tr (third x) n) n w nil)))
        ((lf-is (car x) "LOGANDC2") (lf-tr `(logand ,(second x) (lognot ,(third x))) w))
        ((lf-is (car x) "CASE")
         (if (lf-static-p (second x)) (lf-static-case x (lambda (y) (lf-tr y w))) (lf-tr (lf-case-if x) w)))
        ((lf-in (car x) '("MEM-READ" "WMEM-READ"))
         (let ((n (lf-const (second x))))
           (when (> n 64) (lf-no "access size" n))
           (lf-fit `(dec-lf-load ,n ,(lf-tr (lf-address (third x)) (getf *lf* :addr-width))) n w nil)))
        ((lf-is (car x) "WRAP") (let ((n (lf-const (second x)))) (if (<= w n) (lf-tr (third x) w) (lf-fit-odd (third x) n w nil))))
        ((lf-is (car x) "SEXT") (let ((n (lf-const (second x)))) (if (<= w n) (lf-tr (third x) w) (lf-fit-odd (third x) n w t))))
        ((lf-in (car x) '("+" "*" "LOGAND" "LOGIOR" "LOGXOR"))
         (let ((op (cdr (assoc (symbol-name (car x))
                               '(("+" . add) ("*" . mul) ("LOGAND" . and) ("LOGIOR" . or) ("LOGXOR" . xor)) :test #'string=))))
           (reduce (lambda (a b) `(dec-mk (dop ,op) ,w ,a ,b)) (mapcar (lambda (y) (lf-tr y w)) (cdr x)))))
        ((lf-is (car x) "1+") (lf-tr `(+ ,(second x) 1) w))
        ((lf-is (car x) "1-") (lf-tr `(- ,(second x) 1) w))
        ((lf-is (car x) "UNDEFINED") `(dec-vn-value (dop undef) ,w 0 0 0 0))
        ((lf-narrowed x) (lf-fit `(dec-vn-value (dop ftof) 32 ,(lf-tr (lf-narrowed x) 64) 0 0 0) 32 w nil))
        ((lf-is (car x) "-")
         (if (cddr x)
             (reduce (lambda (a b) `(dec-mk (dop sub) ,w ,a ,b)) (mapcar (lambda (y) (lf-tr y w)) (cdr x)))
             `(dec-mk-1 (dop neg) ,w ,(lf-tr (second x) w))))
        ((lf-is (car x) "LOGNOT") `(dec-mk-1 (dop not) ,w ,(lf-tr (second x) w)))
        ((lf-is (car x) "ASH")
         (let ((k (lf-nat (third x))))
           (cond ((>= (car k) 0) `(dec-mk (dop shl) ,w ,(lf-tr (second x) w) ,(lf-tr (third x) w)))
                 ((<= (cdr k) 0)
                  (multiple-value-bind (code n signed) (lf-own (second x))
                    (lf-fit `(dec-mk ,(if signed '(dop sar) '(dop shr)) ,n ,code ,(lf-tr `(- ,(third x)) n)) n w signed)))
                 (t (lf-no "a shift either way" x)))))
        ((lf-is (car x) "FSIGN") (lf-tr `(bit-field ,(third x) ,(1- (lf-fmt (second x))) 1) w))
        ((lf-is (car x) "BIT-AT") (lf-tr `(bit-field ,(second x) ,(third x) 1) w))
        ((lf-is (car x) "LDB") (lf-tr `(bit-field ,(third x) ,(third (second x)) ,(second (second x))) w))
        ((lf-is (car x) "BIT-FIELD")
         (let ((n (lf-const (fourth x))))
           (multiple-value-bind (code m) (lf-own (second x))
             (if (lf-static-p (third x))
                 (lf-fit `(dec-mk-bits ,n ,code ,(lf-host (third x))) n w nil)
                 (lf-fit `(dec-mk-fit ,n (dec-mk (dop shr) ,m ,code ,(lf-tr (third x) m)) 0) n w nil)))))
        ((lf-is (car x) "DPB")
         (destructuring-bind (new (byte size pos) old) (cdr x)
           (declare (ignore byte))
           (let ((n (or (lf-const size) (lf-no "width" x))))
             (unless (lf-static-p pos) (lf-no "a field at a place not known" x))
             `(dec-lf-deposit ,w ,(lf-tr new n) ,(lf-host pos) ,(lf-tr old w)))))
        ((lf-in (car x) '("TRUNCATE" "FLOOR" "REM" "MOD"))
         (let* ((ra (lf-nat (second x))) (rb (lf-nat (third x))) (signed (or (< (car ra) 0) (< (car rb) 0)))
                (n (max 32 (lf-width (cons (min (car ra) (if signed -1 0)) (cdr ra)))
                        ;; a divisor's range as the description gives it may be wider than the register that holds it
                        (min 64 (lf-narrow (third x) (lf-width (cons (min (car rb) (if signed -1 0)) (cdr rb))))))))
           (when (and signed (lf-in (car x) '("FLOOR" "MOD"))) (lf-no "a floored division" x))
           (lf-fit `(dec-mk ,(if (lf-in (car x) '("TRUNCATE" "FLOOR")) (if signed '(dop sdiv) '(dop udiv))
                                 (if signed '(dop srem) '(dop urem)))
                            ,n ,(lf-tr (second x) n) ,(lf-tr (third x) n))
                   n w signed)))
        ((and (lf-is (car x) "IF") (lf-never-p (second x))) (lf-tr (fourth x) w))
        ((lf-is (car x) "IF")
         (if (lf-static-p (second x))
             `(if ,(lf-host (second x)) ,(lf-tr (third x) w) ,(lf-tr (fourth x) w))
             (let ((c (gensym "C")) (a (gensym "A")) (b (gensym "B")))
               `(let ((,c ,(lf-test (second x))) (,a 0) (,b 0))
                  (declare (type (unsigned-byte 32) ,c ,a ,b))
                  (unless (dec-lf-false-p ,c) (setq ,a ,(lf-tr (third x) w)))
                  (unless (dec-lf-true-p ,c) (setq ,b ,(lf-tr (fourth x) w)))
                  (cond ((dec-lf-true-p ,c) ,a) ((dec-lf-false-p ,c) ,b) (t (dec-mk-select ,w ,c ,a ,b)))))))
        ((lf-is (car x) "COND") (lf-tr (lf-cond-if (cdr x)) w))
        ((lf-is (car x) "PROGN") `(progn ,@(mapcar #'lf-do (butlast (cdr x))) ,(lf-tr (car (last x)) w)))
        ((lf-in (car x) '("LET" "LET*")) (lf-let x (lambda (body) `(,@(mapcar #'lf-do (butlast body)) ,(lf-tr (car (last body)) w)))))
        (t (lf-no "operation" (car x))))))

  (defun lf-float-width (x)
    "the width of the float that X makes, or nil"
    (cond ((and x (symbolp x)) (cdr (assoc x *lf-floats*)))
          ((atom x) nil)
          ;; a float register that holds one double
          ((lf-file x) (let ((f (lf-file x))) (and (eq (getf f :role) :fpr) (= 64 (getf f :unit) (getf f :storage)) 64)))
          ((lf-in (car x) '("FADD" "FSUB" "FMUL" "FDIV" "FSQRT" "FCVT" "INT-TO-F" "FROUND-INT" "FMA")) (lf-fmt (second x)))
          ((lf-is (car x) "IF") (or (lf-float-width (third x)) (lf-float-width (fourth x))))
          ((lf-in (car x) '("LET" "LET*" "PROGN")) (lf-float-width (car (last x))))))

  (defun lf-note-floats (x)
    "the variables in X that float operations read, or that are bound to what one makes"
    (when (and (consp x) (not (eq (car x) 'quote)))
      (when (or (assoc (symbol-name* (car x)) *lf-float-2* :test #'string=) (assoc (symbol-name* (car x)) *lf-float-cmp* :test #'string=)
                (lf-in (car x) '("FSQRT" "FCVT" "FROUND-INT" "FCVT-TO-INT" "FNAN-P" "FSNAN-P" "FINF-P" "FSUBNORMAL-P")))
        (let ((n (if (lf-is (car x) "FCVT") (third x) (second x))))
          (dolist (y (cddr x)) (when (and y (symbolp y) (not (keywordp y)) (not (lf-const y)) (member n '(:f16 :f32 :f64)))
                                 (pushnew (cons y (lf-fmt n)) *lf-floats* :key #'car)))))
      (when (lf-in (car x) '("LET" "LET*"))
        (dolist (b (second x)) (when (consp b) (pushnew (cons (first b) (second b)) *lf-defs* :key #'car)))
        (dolist (b (second x)) (when (and (consp b) (lf-float-width (second b)))
                                 (pushnew (cons (first b) (lf-float-width (second b))) *lf-floats* :key #'car))))
      (loop for y on x while (consp y) do (lf-note-floats (car y)))))

  (defun symbol-name* (x) (if (symbolp x) (symbol-name x) ""))

  (defun lf-names-in (x)
    (cond ((consp x) (remove-duplicates (append (lf-names-in (car x)) (lf-names-in-rest (cdr x)))))
          ((and x (symbolp x) (or (assoc x *lf-env*) (assoc x *lf-fields*))) (list x))))
  (defun lf-names-in-rest (x) (loop for y on x while (consp y) append (lf-names-in (car y))))

  (defun lf-bits-p (x)
    "is X made of numbers, variables and operations on bits only?"
    (or (integerp x) (and x (symbolp x) (or (assoc x *lf-env*) (lf-const x)))
        (and (consp x) (lf-in (car x) *lf-static-ops*) (every #'lf-bits-p (cdr x)))))

  (defun lf-apart-p (x)
    "does the test X on the bits of a float tell a NaN or a subnormal one from the numbers? It is false for 0, the least and
     the greatest normal number, 1, infinity and a few between, of either sign"
    (let* ((x (lf-with-fields x)) (names (and (consp x) (or (lf-in (car x) '("AND" "OR")) (lf-in (car x) *lf-tests*)) (lf-bits-p x) (lf-names-in x)))
           (w (and names (null (cdr names)) (cdr (assoc (car names) *lf-floats*)))))
      (when w
        (let* ((frac (ecase w (16 10) (32 23) (64 52))) (one (ash (1- (ash 1 (- w frac 2))) frac)) (inf (ash (1- (ash 1 (- w frac 1))) frac))
               (samples (list 0 (ash 1 frac) one (+ one 1) (logior one (ash 1 (1- frac))) (+ one (ash 5 (- frac 3))) (1- inf) inf))
               (test (lf-with-constants x)))
          (loop for s in samples
                never (or (eval (subst s (car names) test)) (eval (subst (logior s (ash 1 (1- w))) (car names) test))))))))

  (defun lf-rounded (x)
    "the float variable that X rounds to fewer bits of fraction, a sum of its high bits and the bit below them; or nil. An
     instruction that does so to an operand is one on narrower floats, and the operand is one already"
    (when (and (consp x) (lf-is (car x) "+") (= (length x) 3) (every (lambda (y) (and (consp y) (lf-is (car y) "LOGAND") (= (length y) 3))) (cdr x)))
      (destructuring-bind (a high) (cdr (second x))
        (let* ((b (second (third x))) (low (third (third x))) (w (and (eq a b) (symbolp a) (cdr (assoc a *lf-floats*)))) (high (lf-const high)) (low (lf-const low)))
          (when (and w high low (> low 0) (= (logand low (1- low)) 0) (= (ldb (byte w 0) high) (- (ash 1 w) low))) a)))))

  (defun lf-widened (s)
    "the bits of the double that is the single of the bits S"
    (let ((sign (ash (ldb (byte 1 31) s) 63)) (e (ldb (byte 8 23) s)) (f (ldb (byte 23 0) s)))
      (cond ((= (logior e f) 0) sign)
            ((= e 255) (logior sign (ash 2047 52) (ash f 29)))
            ((> e 0) (logior sign (ash (+ e 896) 52) (ash f 29)))
            (t (let ((n (integer-length f))) (logior sign (ash (+ n 873) 52) (ldb (byte 52 0) (ash f (- 53 n)))))))))

  (defun lf-narrowed (x)
    "the double variable whose single, where it is one, the choice X makes out of its bits; or nil"
    (when (and (consp x) (lf-is (car x) "IF") (not (lf-static-p x)))
      (let* ((x (lf-with-fields x)) (names (lf-names-in x)))
        (when (and names (null (cdr names)) (eql (cdr (assoc (car names) *lf-floats*)) 64) (lf-pure-p x))
          (let ((test (lf-with-constants x)))
            (when (loop for s in '(0 1 5 #x12345 #x400000 #x7FFFFF #x800000 #x800001 #x3F800000 #x3FC00000 #x40490FDB #x4B7FFFFF #x7F7FFFFF #x7F800000)
                        always (loop for v in (list s (logior s #x80000000))
                                     always (eql v (ignore-errors (eval (subst (lf-widened v) (car names) test))))))
              (car names)))))))

  (defun lf-pure-p (x)
    "does X read no register and no memory?"
    (or (atom x) (and (not (keywordp (car x))) (not (lf-in (car x) '("MEM-READ" "WMEM-READ")))
                      (loop for y on x while (consp y) always (lf-pure-p (car y))))))

  (defun lf-with-fields (x)
    "X with the names that are bound to some bits of a variable as those bits"
    (cond ((and x (symbolp x) (assoc x *lf-env*))
           (let ((d (cdr (assoc x *lf-defs*))))
             (if (and (consp d) (lf-in (car d) '("BIT-FIELD" "LDB" "LOGAND" "BIT-AT")) (not (lf-file d)) (not (assoc x *lf-floats*))) (lf-with-fields d) x)))
          ((consp x) (cons (if (consp (car x)) (lf-with-fields (car x)) (car x)) (mapcar #'lf-with-fields (cdr x))))
          (t x)))

  (defun lf-with-constants (x)
    (cond ((consp x) (cons (if (consp (car x)) (lf-with-constants (car x)) (car x)) (mapcar #'lf-with-constants (cdr x)))) ((lf-const x)) (t x)))

  (defun lf-narrow (x n)
    "the width N of a divisor X, or its register's own where X is a field of one: the VR4300 reads 35 bits of a 32-bit value"
    (if (and (consp x) (lf-is (car x) "SEXT") (lf-file (third x)) (< (getf (lf-file (third x)) :unit) n))
        (getf (lf-file (third x)) :unit)
        n))

  (defun lf-fit-odd (x n w signed)
    "the low N bits of X extended to W > N, N any width"
    (let ((m (find n '(1 8 16 32 64) :test #'<=)))
      (cond ((= m n) (lf-fit (lf-tr x n) n w signed))
            ((and signed (let ((r (lf-nat x))) (and (<= (- (ash 1 (1- n))) (car r)) (< (cdr r) (ash 1 (1- n)))))) (lf-tr x w))
            ;; the register's own width, and bits above that its values do not have
            ((and signed (lf-file x) (<= (getf (lf-file x) :unit) n)) (lf-fit (lf-tr x (getf (lf-file x) :unit)) (getf (lf-file x) :unit) w t))
            (signed `(dec-mk (dop sar) ,w (dec-mk (dop shl) ,w ,(lf-tr x w) (dec-k ,w ,(- w n))) (dec-k ,w ,(- w n))))
            (t `(dec-mk (dop and) ,w ,(lf-tr x w) (dec-k ,w ,(1- (ash 1 n))))))))

  (defun lf-test (x)
    "code that gives the truth of X as a value of one bit"
    (cond
      ((or (eq x t) (lf-is x "T")) '(dec-k 1 1)) ((null x) '(dec-k 1 0))
      ((lf-static-p x) `(dec-k 1 (if ,(lf-host x) 1 0)))
      ((atom x) (let ((v (assoc x *lf-env*))) (if v (lf-tr x 1) (lf-no "test" x))))
      ((or (lf-in (car x) *lf-apart*) (lf-apart-p x)) '(dec-k 1 0))
      ((lf-never-p x) '(dec-k 1 0))
      ((lf-in (car x) '("AND" "OR"))
       (if (cdr x)
           (reduce (lambda (a b) `(dec-mk (dop ,(if (lf-is (car x) "AND") 'and 'or)) 1 ,a ,b)) (mapcar #'lf-test (cdr x)))
           `(dec-k 1 ,(if (lf-is (car x) "AND") 1 0))))
      ((lf-is (car x) "FZERO-P") (let ((n (lf-fmt (second x)))) `(dec-mk (dop feq) 1 ,(lf-tr (third x) n) (dec-k ,n 0))))
      ((lf-is (car x) "NOT") `(dec-not-value ,(lf-test (second x))))
      ((lf-is (car x) "ZEROP") (lf-test `(= ,(second x) 0)))
      ((lf-is (car x) "PLUSP") (lf-test `(> ,(second x) 0)))
      ((lf-is (car x) "MINUSP") (lf-test `(< ,(second x) 0)))
      ((lf-is (car x) "LOGTEST") (lf-test `(/= (logand ,(second x) ,(third x)) 0)))
      ((lf-is (car x) "LOGBITP") (lf-test `(= (bit-at ,(third x) ,(second x)) 1)))
      ((lf-in (car x) '("=" "EQL" "EQ" "/=" "<" ">" "<=" ">="))
       (let* ((ra (lf-nat (second x))) (rb (lf-nat (third x))) (r (cons (min (car ra) (car rb)) (max (cdr ra) (cdr rb))))
              (swap (lf-in (car x) '(">" ">="))) (a (if swap (third x) (second x))) (b (if swap (second x) (third x))))
         (multiple-value-bind (n signed) (lf-width r)
           (let ((op (cond ((lf-in (car x) '("=" "EQL" "EQ")) 'eq) ((lf-is (car x) "/=") 'ne)
                           ((lf-in (car x) '("<" ">")) (if signed 'slt 'ult))
                           (t (if signed 'sle 'ule)))))
             `(dec-mk (dop ,op) 1 ,(lf-tr a n) ,(lf-tr b n))))))
      ((lf-is (car x) "IF") (lf-tr x 1))
      ((lf-in (car x) '("LET" "LET*")) (lf-let x (lambda (body) `(,@(mapcar #'lf-do (butlast body)) ,(lf-test (car (last body)))))))
      ((lf-is (car x) "PROGN") `(progn ,@(mapcar #'lf-do (butlast (cdr x))) ,(lf-test (car (last x)))))
      (t (lf-no "test" (car x)))))

  (defun lf-set-p (name x)
    "does X set the variable NAME?"
    (and (consp x) (not (eq (car x) 'quote))
         (or (and (lf-in (car x) '("SETF" "SETQ")) (loop for y on (cdr x) by #'cddr thereis (eq (car y) name)))
             (loop for y on x while (consp y) thereis (lf-set-p name (car y))))))

  (defun lf-set-range (name r body)
    "the range of a variable that BODY sets: the whole width of its first value, 32 bits at least"
    (declare (ignore name body))
    (lf-full (max 32 (lf-width r))))

  (defun lf-let (x body-fn)
    "LET or LET*: each variable a host's value or the number of a value, in the width of its range"
    (let ((*lf-env* *lf-env*) (binds nil) (new nil) (star (lf-is (car x) "LET*")))
      (dolist (b (second x))
        (destructuring-bind (name form) b
          (let* ((static (and (lf-static-p form) (not (lf-set-p name (cdr x))))) (r (lf-nat form)) (test (and (consp form) (lf-in (car form) *lf-tests*)))
                 (r (if (lf-set-p name (cdr x)) (lf-set-range name r (cddr x)) r))
                 (entry (list* name (if (and static (not test)) :static :value) r)))
            (push (list name (cond ((not (and static (not test))) (lf-tr form (lf-width r))) (t (lf-host form)))) binds)
            (if star (push entry *lf-env*) (push entry new)))))
      (setq *lf-env* (append new *lf-env*))
      (let ((body (remove-if (lambda (f) (and (consp f) (lf-is (car f) "DECLARE"))) (cddr x))))
        `(,(if star 'let* 'let) ,(reverse binds) (declare (ignorable ,@(mapcar #'first binds))) ,@(funcall body-fn body)))))

  ;; ---- registers: a file's units are variables of the SSA form

  (defun lf-index (f i)
    (unless (lf-static-p i) (lf-no "a register by a value" i))
    (let ((h (lf-host i))) (if (getf f :count) h 0)))

  (defun lf-read (f i &optional (want 0))
    "register I of the file F, its slot's width; of one wider than 64 bits the low WANT"
    (let* ((unit (getf f :unit)) (n (getf f :storage)) (per (getf f :per)) (zero (getf f :zero))
           (at `(+ ,(getf f :base) (* ,per ,(lf-index f i))))
           (code (cond ((= per 1) (lf-fit `(dec-lf-get ,at) unit n (getf f :signed)))
                       ((and (> n 64) (<= want unit)) (setq n unit) `(dec-lf-get ,at))
                       ((= per 2) `(dec-mk-concat (dec-lf-get (1+ ,at)) (dec-lf-get ,at)))
                       ((<= n 64)
                        (reduce (lambda (a b) `(dec-mk (dop or) ,n ,a ,b))
                                (loop for k below per
                                      collect `(dec-mk (dop shl) ,n (dec-mk-fit ,n (dec-lf-get (+ ,at ,k)) 0) (dec-k ,n ,(* k unit))))))
                       (t (lf-no "register width" (getf f :name))))))
      (if zero `(if (= ,(lf-index f i) ,zero) (dec-k ,n 0) ,code) code)))

  (defun lf-write (f i x)
    (let* ((unit (getf f :unit)) (n (getf f :storage)) (per (getf f :per)) (zero (getf f :zero))
           (at `(+ ,(getf f :base) (* ,per ,(lf-index f i))))
           (code (cond ((= per 1) `(dec-lf-put ,at ,(lf-tr x unit)))
                       ((and (= unit 64) (= n 128) (lf-below-64-p x)) `(progn (dec-lf-put ,at ,(lf-tr x 64)) (dec-lf-put (1+ ,at) (dec-k 64 0))))
                       ((and (> per 2) (<= n 64))
                        (let ((v (gensym "V")))
                          `(let ((,v ,(lf-tr x n)))
                             (declare (type (unsigned-byte 32) ,v))
                             ,@(loop for k below per collect `(dec-lf-put (+ ,at ,k) (dec-mk-bits ,unit ,v ,(* k unit)))))))
                       ;; a narrow float in a pair: what the other half holds then is no value of the program's
                       ((and (= per 2) (<= n 64) (eq (getf f :role) :fpr) (let ((r (lf-nat x))) (and (>= (car r) 0) (< (cdr r) (ash 1 unit)))))
                        `(progn (dec-lf-put ,at ,(lf-tr x unit)) (dec-lf-put (1+ ,at) (dec-vn-value (dop undef) ,unit 0 0 0 0))))
                       ((and (= per 2) (<= n 64))
                        (let ((v (gensym "V")))
                          `(let ((,v ,(lf-tr x n)))
                             (declare (type (unsigned-byte 32) ,v))
                             (dec-lf-put ,at (dec-mk-bits ,unit ,v 0))
                             (dec-lf-put (1+ ,at) (dec-mk-bits ,unit ,v ,unit)))))
                       (t (lf-no "register width" (getf f :name))))))
      (if zero `(unless (= ,(lf-index f i) ,zero) ,code) code)))

  (defun lf-below-64-p (x) (let ((r (lf-nat x))) (and (>= (car r) 0) (< (cdr r) (ash 1 64)))))

  ;; ---- statements

  (defun lf-raises-p (x)
    "does X end in an exception whatever it is given?"
    (and (consp x)
         (cond ((lf-is (car x) "RAISE") t)
               ((lf-in (car x) '("PROGN" "LET" "LET*")) (some #'lf-raises-p (cdr x)))
               ((lf-is (car x) "IF") (and (lf-raises-p (third x)) (lf-raises-p (fourth x))))
               ((lf-in (car x) '("WHEN" "UNLESS")) nil)
               ((lf-is (car x) "COND") (lf-raises-p (lf-cond-if (cdr x)))))))

  (defun lf-do-or-opaque (x)
    "LF-DO, or the instruction by its name when X has no meaning here and is the first thing that it does"
    (let* ((no t) (code (catch 'lf-no (prog1 (lf-do x) (setq no nil)))))
      (cond ((not no) code)
            ((getf *lf* :insn) (push code (getf *lf* :parts)) (lf-opaque-code (getf *lf* :insn) nil))
            (t (throw 'lf-no code)))))

  (defun lf-do (x)
    "code that lifts the statement X"
    (cond
      ((atom x) nil)
      ((lf-is (car x) "DECLARE") nil)
      ((lf-is (car x) "PROGN") `(progn ,@(mapcar #'lf-do (cdr x))))
      ((lf-in (car x) '("LET" "LET*")) (lf-let x (lambda (body) (mapcar #'lf-do body))))
      ((lf-is (car x) "COND") (lf-do (lf-cond-if (cdr x))))
      ((lf-is (car x) "CASE") (if (lf-static-p (second x)) (lf-static-case x #'lf-do) (lf-do (lf-case-if x))))
      ((lf-is (car x) "WHEN") (lf-do `(if ,(second x) (progn ,@(cddr x)) nil)))
      ((lf-is (car x) "UNLESS") (lf-do `(if ,(second x) nil (progn ,@(cddr x)))))
      ((lf-is (car x) "IF")
       (destructuring-bind (test then &optional else) (cdr x)
         (cond ((lf-never-p test) (lf-do else))
               ;; a field's value chooses: what cannot be read is opaque for the values that lead there only
               ((lf-static-p test) `(if ,(lf-host test) ,(lf-do-or-opaque then) ,(lf-do-or-opaque else)))
               ;; what does not trap
               ((and (lf-raises-p then) (not (lf-raises-p else))) (lf-do else))
               ((and (lf-raises-p else) (not (lf-raises-p then))) (lf-do then))
               (t (let ((c (gensym "C")))
                    `(let ((,c ,(lf-test test)))
                       (declare (type (unsigned-byte 32) ,c))
                       (when (dec-lf-enter ,c) ,(lf-do then) (dec-lf-leave))
                       ,@(when else `((when (dec-lf-enter (dec-not-value ,c)) ,(lf-do else) (dec-lf-leave))))))))))
      ((and (lf-is (car x) "DOTIMES") (lf-static-p (second (second x))))
       (destructuring-bind (i n &rest more) (second x)
         (declare (ignore more))
         (let ((*lf-env* (cons (list* i :static (cons 0 (cdr (lf-nat n)))) *lf-env*)))
           `(dotimes (,i ,(lf-host n)) ,@(mapcar #'lf-do (cddr x))))))
      ((lf-in (car x) '("SETF" "SETQ"))
       `(progn
          ,@(loop for (place value) on (cdr x) by #'cddr
                  collect (let ((v (and (symbolp place) (assoc place *lf-env*))))
                            (cond (v (unless (eq (second v) :value) (lf-no "a field set" place))
                                     `(setq ,place (dec-lf-guarded ,(lf-tr value (lf-width (cddr v))) ,place)))
                                  ((lf-control place)
                                   (let ((c (lf-control place)))
                                     (cond ((member c '(:taken :exc)) nil)
                                           ((eq c (if (= (getf *lf* :delay) 1) :nnpc :npc))
                                            `(dec-lf-jump ,(lf-tr value (getf *lf* :addr-width))))
                                           (t (lf-no "control place" place)))))
                                  ((lf-flag place)
                                   (lf-write-flag place value))
                                  ((and (lf-assumed place) (null (third (lf-assumed place)))) nil)
                                  ((lf-file place) (multiple-value-bind (f i) (lf-file place) (lf-write f i value)))
                                  (t (lf-no "place" place)))))))
      ((lf-in (car x) '("MEM-WRITE" "WMEM-WRITE"))
       (let ((n (lf-const (second x))))
         (when (> n 64) (lf-no "access size" n))
         `(dec-lf-store ,(lf-tr (lf-address (third x)) (getf *lf* :addr-width)) ,(lf-tr (fourth x) n))))
      ((lf-is (car x) "NULLIFY") '(dec-lf-nullify))
      ((lf-is (car x) "RAISE") `(dec-lf-raise (dec-text ,(string-downcase (symbol-name (second x))))))
      ((or (lf-address-map x) (lf-file x) (member (car x) (getf *lf* :notes))) nil)
      (t (lf-no "statement" (car x)))))

  (defun lf-insn-body (insn expanded)
    "INSN's body as isel reads it, with the calls of functions that have their expansion on record written out if EXPANDED"
    (let* ((way (lf-isel "*CANON-EXPAND-CALLS*")) (old (symbol-value way)))
      (setf (symbol-value way) expanded)
      (prog1 (funcall (lf-isel "INSN-CANON") insn) (setf (symbol-value way) old))))

  (defun lf-insn-code (insn)
    "the code that lifts INSN, or that of an opaque instruction; the second value: why it is one"
    (let* ((*lf-fields* (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn))) (*lf-env* nil)
           (binds (loop for (f pos w) in (insn-fields insn) collect `(,f (ldb (byte ,w ,pos) word)))) (code nil))
      (dolist (expanded '(nil t))
        (unless (eq (car code) :ok)
          (setq code (catch 'lf-no
                       (let ((body (lf-insn-body insn expanded)) (*lf-floats* nil) (*lf-defs* nil))
                         ;; twice: a name bound to a float may be read before the binding that tells so is seen
                         (lf-note-floats body) (lf-note-floats body)
                         (setf (getf *lf* :insn) (and expanded insn))
                         (list :ok (mapcar #'lf-do body)))))))
      (if (eq (car code) :ok)
          (values `(let ,binds (declare (ignorable ,@(mapcar #'first binds))) ,@(second code) 1) nil)
          (values (lf-opaque-code insn binds) code))))

  (defun lf-opaque-code (insn binds)
    "INSN as a call of its name: what it reads are the registers that its body names, what it writes those that it sets.
     BINDS binds its fields, nil where they are"
    (let ((reads nil) (writes nil) (gpr (find :gpr (getf *lf* :files) :key (lambda (f) (getf f :role)))))
      (labels ((walk (x)
                 (when (consp x)
                   (cond ((and (lf-is (car x) "SETF") (consp (second x)) (eq (car (second x)) :reg))
                          (pushnew (second (second x)) writes :test #'equal) (walk (cddr x)))
                         ((eq (car x) :reg) (pushnew (second x) reads :test #'equal))
                         ((not (eq (car x) 'quote))
                          (loop for y on x while (consp y) do (walk (car y))))))))
        (walk (funcall (lf-isel "INSN-CANON") insn)))
      (let ((reads (remove-if-not #'lf-static-p reads)) (writes (remove-if-not #'lf-static-p writes)))
        `(let ,binds
           (declare (ignorable ,@(mapcar #'first binds)))
           (dec-lf-opaque (dec-text ,(string-downcase (symbol-name (insn-name insn))))
                          ,(if (and gpr (first reads)) `(dec-mk-fit ,(getf gpr :unit) ,(lf-read gpr (first reads)) 0) 0)
                          ,(if (and gpr (second reads)) `(dec-mk-fit ,(getf gpr :unit) ,(lf-read gpr (second reads)) 0) 0)
                          ,(if (and gpr writes) (getf gpr :unit) 0))
           ,@(when (and gpr writes)
               (let ((i (lf-host (first writes))))
                 `((,@(if (getf gpr :zero) `(unless (= ,i ,(getf gpr :zero))) '(progn))
                    (dec-lf-put (+ ,(getf gpr :base) (* ,(getf gpr :per) ,i)) *dec-lf-last*)))))
           1))))

  (defun lf-signed-file-p (isa unit)
    "do ISA's instructions leave a UNIT-bit result in a wider integer register extended by its sign?"
    (let ((s 0) (z 0))
      (dolist (insn (isa-insn-list isa) (> s z))
        (labels ((walk (x)
                   (when (and (consp x) (not (eq (car x) 'quote)))
                     (when (and (lf-is (car x) "SETF") (consp (second x)) (eq (car (second x)) :reg))
                       (let ((v (third x)))
                         (when (and (consp v) (lf-is (car v) "WRAP") (consp (third v))) (setq v (third v)))
                         (cond ((and (consp v) (lf-is (car v) "SEXT") (eql (second v) unit)) (incf s))
                               ((and (consp v) (lf-is (car v) "WRAP") (eql (second v) unit)) (incf z)))))
                     (loop for y on x while (consp y) do (walk (car y))))))
          (walk (funcall (lf-isel "INSN-CANON") insn))))))

  (defun lf-abi-units (files abi numbers class)
    "the variables that hold the convention's registers NUMBERS of CLASS (:int, :float)"
    (declare (ignore abi))
    (let ((f (if (eq class :int)
                 (find :gpr files :key (lambda (f) (getf f :role)))
                 (find :fpr files :key (lambda (f) (getf f :role))))))
      (when f (loop for n in numbers
                    ;; where the convention's floats are half a register wide, numbers 2K and 2K + 1 are the halves of register 2K
                    for k = (if (and (eq class :float) (= (* 2 (getf f :unit)) 64 (getf f :storage)))
                                (+ (* 2 (- n (mod n 2))) (mod n 2))
                                (* n (getf f :per)))
                    collect (+ (getf f :base) k)))))

  (defun lf-abi-bits (files rows)
    "the variables that the convention's :callee-saved-bits ROWS keep whole"
    (loop for (file first last lsb width) in rows
          for f = (find (symbol-name file) files :key (lambda (f) (symbol-name (getf f :name))) :test #'string=)
          for unit = (and f (getf f :unit))
          append (when f (loop for n from first to last
                               append (loop for k below (getf f :per)
                                            when (and (<= lsb (* k unit)) (<= (* (1+ k) unit) (+ lsb width)))
                                              collect (+ (getf f :base) (* n (getf f :per)) k))))))

  (defun lf-abi-numbers (regs)
    "the numbers that the convention's registers REGS of a class with no names of its own end in"
    (mapcar (lambda (r) (let* ((s (string r)) (k (position-if-not #'digit-char-p s :from-end t)))
                          (parse-integer s :start (if k (1+ k) 0))))
            regs))

  (defun lf-float-file (isa regs)
    "the register file that the instructions with a float operation read and write most, of REGS but the integers'; or nil"
    (let ((n (mapcar (lambda (r) (cons r 0)) (remove-if (lambda (r) (or (eq (core::rf-role r) :gpr) (null (core::rf-count r)))) regs))))
      (dolist (insn (isa-insn-list isa))
        (let ((seen nil) (floats nil))
          (labels ((walk (x)
                     (when (and (consp x) (not (eq (car x) 'quote)))
                       ;; a register by number is a field's; a fixed one is a mode or a flag word
                       (cond ((and (eq (car x) :rf) (cddr x) (not (integerp (third x)))) (pushnew (symbol-name (second x)) seen :test #'string=))
                             ((lf-in (car x) '("FADD" "FSUB" "FMUL" "FDIV")) (setq floats t)))
                       (loop for y on x while (consp y) do (walk (car y))))))
            (dolist (expanded '(nil t))
              (unless floats (walk (lf-insn-body insn expanded)))))
          (when floats
            (dolist (c n) (when (find (symbol-name (core::rf-name (car c))) seen :test #'string=) (incf (cdr c)))))))
      (let ((best (reduce (lambda (a b) (if (> (cdr b) (cdr a)) b a)) n :initial-value '(nil . 0)))) (car best))))

  (defun lf-make-files (isa abi)
    "the register files of ISA whose registers are variables, each a plist: how wide a register is (:storage), the variables
     it has (:per, each :unit wide, the first at :base), and what the description calls it"
    (let* ((base 8) (word (abi abi :word-bits)) (fbits (or (abi abi :float-bits) 64)) (regs (core::find-regs isa))
           (fpr (lf-float-file isa regs)))
      (loop for r in regs
            for width = (core::rf-width r)
            for storage = (or (core::rf-storage r) (and (integerp width) width))
            ;; a register that has bits with names of their own, flags, is as many variables as it has bits
            for bits = (and (integerp storage) (<= storage 64) (null (core::rf-count r))
                            (some (lambda (d) (eql (third d) 1)) (core::rf-fields r)))
            for role = (cond ((eq r fpr) :fpr) (t (core::rf-role r)))
            when (and (integerp storage) (or bits (find storage '(1 8 16 32 64)) (and (= storage 128) (eq role :fpr))))
              collect (let* ((unit (case role (:gpr (min word storage)) (:fpr (min fbits storage)) (t (if bits 1 storage))))
                             (per (if (eq role :gpr) 1 (floor storage unit))) (n (or (core::rf-count r) 1)))
                        (prog1 (list :name (core::rf-name r) :count (core::rf-count r) :storage storage :unit unit :per per
                                     :role role :base base :fields (core::rf-fields r)
                                     :slot (or (core::rf-slot r) (core::rf-accessor isa r))
                                     :zero (or (core::rf-zero r) (core::rf-zero-reads r))
                                     :signed (and (eq role :gpr) (< unit storage) (lf-signed-file-p isa unit)))
                          (incf base (* n per))))))))

;;; ---- at run time: one function's lifting -----------------------------------------------------------------------

;; Variables of the SSA form: +LF-VAR-NEXT+, the registers' units from 8, the stack's granules from +LF-VAR-STACK+.
(defconstant +lf-var-next+ 1)
(defconstant +lf-var-stack+ 1024)
(defconstant +lf-granules+ 4096)    ; of the frame that are variables; what is farther away is memory
(defconstant +lf-below+ 3072)       ; of them under the stack pointer at the start
(defconstant +lf-insns+ 65536)      ; a function's instructions
(defconstant +lf-defs+ 262144)
(defconstant +lf-phis+ 65536)
(defconstant +lf-bans+ 1024)
(defconstant +lf-tables+ 64)        ; a function's jump tables
(defconstant +lf-end-jump+ 6)       ; a block's end while lifting: to the address that its DB-COND is

;; why a function was refused (DF-WHY)
(defconstant +lf-why-full+ 1) (defconstant +lf-why-decode+ 2) (defconstant +lf-why-rounds+ 3) (defconstant +lf-why-jump+ 4)

(defmacro define-lf-state (&rest rows)
  "the lifter's variables: (NAME TYPE) a number that starts as 0, (NAME TYPE N) an array of N"
  `(progn
     ,@(loop for (name type n) in rows
             collect `(declaim (type ,(if n `(simple-array ,type (,(eval n))) type) ,name))
             collect (if n
                         `(defparameter ,name (make-array ,(eval n) :element-type ',type :initial-element 0))
                         `(defparameter ,name 0)))))

(define-lf-state
  ;; the convention and the registers, set by a lifter's own setup
  (*lf-width* (unsigned-byte 8) 1024)        ; a variable's width
  (*lf-lost* (unsigned-byte 8) 1024)         ; 1: a call changes it
  (*lf-int-arg* (unsigned-byte 32) 32) (*lf-int-args* (unsigned-byte 32))
  (*lf-float-arg* (unsigned-byte 32) 32) (*lf-float-args* (unsigned-byte 32))
  (*lf-int-res* (unsigned-byte 32) 8) (*lf-int-ress* (unsigned-byte 32))
  (*lf-float-res* (unsigned-byte 32) 8) (*lf-float-ress* (unsigned-byte 32))
  (*lf-sp* (unsigned-byte 32)) (*lf-link* (unsigned-byte 32)) (*lf-word* (unsigned-byte 8)) (*lf-fbits* (unsigned-byte 8))
  (*lf-unified* (unsigned-byte 8))           ; 1: an argument's place counts the ones before it of either class
  (*lf-args-at* (unsigned-byte 32))          ; the frame's byte of the first argument's place on the stack
  (*lf-insn-bytes* (unsigned-byte 32)) (*lf-slots* (unsigned-byte 32)) ; instructions after a jump that still run
  (*lf-addr-width* (unsigned-byte 8))
  ;; the function
  (*lf-func* (unsigned-byte 32)) (*lf-start* (unsigned-byte 64)) (*lf-insns* (unsigned-byte 32))
  (*lf-phase* (unsigned-byte 32)) (*lf-again* (unsigned-byte 8)) (*lf-why* (unsigned-byte 8))
  (*lf-leader* (unsigned-byte 8) 65536)      ; 1: a block starts at the instruction; 2: lifted inside one in this round
  (*lf-block-at* (unsigned-byte 32) 65536)
  (*lf-slot* (unsigned-byte 16) 4096)        ; what a granule of the frame is (+LF-SLOT-..+)
  (*lf-slot-read* (unsigned-byte 8) 4096)    ; 1: read where it may not have been written
  (*lf-ban* (unsigned-byte 32) 1024) (*lf-bans* (unsigned-byte 32))
  (*lf-tab-pc* (unsigned-byte 32) 64) (*lf-tab-at* (unsigned-byte 64) 64) (*lf-tab-n* (unsigned-byte 32) 64)
  (*lf-tab-entry* (unsigned-byte 32) 64) (*lf-tabs* (unsigned-byte 32))
  ;; a round
  (*lf-key* (unsigned-byte 32) 262144) (*lf-val* (unsigned-byte 32) 262144) (*lf-call* (unsigned-byte 32) 262144)
  (*lf-used* (unsigned-byte 32) 262144) (*lf-useds* (unsigned-byte 32))
  (*lf-phi* (unsigned-byte 32) 65536) (*lf-phi-var* (unsigned-byte 32) 65536) (*lf-phi-is* (unsigned-byte 32) 65536)
  (*lf-phis* (unsigned-byte 32)) (*lf-filled* (unsigned-byte 32))
  (*lf-work* (unsigned-byte 32) 8192) (*lf-works* (unsigned-byte 32)) (*lf-taken* (unsigned-byte 32))
  (*lf-from* (unsigned-byte 32) 8192)        ; the block that first led here
  (*lf-jump-pc* (unsigned-byte 32) 8192)
  (*lf-last-call* (unsigned-byte 32) 8192)   ; the last call in it
  (*lf-ret* (unsigned-byte 32) 8192)         ; a returning block's: what holds the result registers, int 0, 1, float 0, 1
  (*lf-home* (unsigned-byte 32) 32)          ; what was first written to the place of each register argument in the caller's frame
  (*lf-cur* (unsigned-byte 32)) (*lf-pc* (unsigned-byte 32))
  (*dec-at-address* (unsigned-byte 64)) (*dec-lf-last* (unsigned-byte 32))
  (*lf-guard* (unsigned-byte 32)) (*lf-guards* (unsigned-byte 32) 64) (*lf-depth* (unsigned-byte 32))
  (*lf-jump* (unsigned-byte 32)) (*lf-skip* (unsigned-byte 32)) (*lf-linked* (unsigned-byte 32))
  ;; what the program's functions read and give back, by the convention: bits by register of the class
  (*lf-sig-int* (unsigned-byte 32) 65536) (*lf-sig-float* (unsigned-byte 32) 65536) (*lf-sig-stack* (unsigned-byte 32) 65536)
  (*lf-sig-used* (unsigned-byte 32) 65536)   ; results that a caller reads
  (*lf-sig-gives* (unsigned-byte 32) 65536)  ; results that the function has a value of its own in
  (*lf-sig-called* (unsigned-byte 8) 65536) (*lf-sig-changed* (unsigned-byte 32))
  ;; how many bytes from where its argument points the function uses, for each of the first 8; with +LF-FAR+: these at least
  (*lf-sig-reach* (unsigned-byte 32) 524288)
  (*lf-arg-of* (unsigned-byte 32)) (*lf-arg-off* (unsigned-byte 32)) ; what DEC-LF-ARG-BASE found
  (*lf-loc* (unsigned-byte 32) 64) (*lf-locs* (unsigned-byte 32)))

(defconstant +lf-slot-whole+ 1) (defconstant +lf-slot-memory+ 2) (defconstant +lf-slot-part+ 256) (defconstant +lf-slot-put+ 64)
(defconstant +lf-loc-two+ #x10000) (defconstant +lf-loc-stack+ #x20000)

(defun dec-lf-true-p (c) (declare (type (unsigned-byte 32) c)) (and (dec-const-p c) (logtest (dv-imm c) 1)))
(defun dec-lf-false-p (c) (declare (type (unsigned-byte 32) c)) (and (dec-const-p c) (not (logtest (dv-imm c) 1))))

;;; ---- definitions: a variable's value at the end of a block, as far as it is lifted

(defun dec-lf-find (key)
  "where KEY is, or would be, in the table of definitions"
  (declare (type (unsigned-byte 32) key))
  (let ((i (ash (wrap 32 (* key 2654435761)) -14)))
    (declare (type (unsigned-byte 32) i))
    (loop
      (when (or (= (aref *lf-key* i) key) (= (aref *lf-key* i) 0)) (return i))
      (setq i (logand (1+ i) (1- +lf-defs+))))))

(defun dec-lf-define (block var v)
  (declare (type (unsigned-byte 32) block var v))
  (let* ((key (logior (ash block 13) var)) (i (dec-lf-find key)))
    (declare (type (unsigned-byte 32) key i))
    (when (= (aref *lf-key* i) 0)
      (if (>= *lf-useds* (ash (* +lf-defs+ 3) -2))
          (setq *lf-why* +lf-why-full+)
          (setf (aref *lf-key* i) key (aref *lf-used* *lf-useds*) i *lf-useds* (1+ *lf-useds*))))
    (when (= (aref *lf-key* i) key)
      (setf (aref *lf-val* i) v (aref *lf-call* i) (aref *lf-last-call* block))))
  nil)

(defun dec-lf-var-width (var)
  (declare (type (unsigned-byte 32) var))
  (if (< var +lf-var-stack+)
      (aref *lf-width* var)
      (let ((s (aref *lf-slot* (- var +lf-var-stack+))))
        (declare (type (unsigned-byte 16) s))
        (if (logtest s +lf-slot-part+) (ash 8 (logand (ash s -4) 3)) *lf-word*))))

(defun dec-lf-lost-p (var)
  (declare (type (unsigned-byte 32) var))
  (and (< var +lf-var-stack+) (= (aref *lf-lost* var) 1)))

(defun dec-lf-defined (block var)
  "the value VAR has in BLOCK, 0: nothing there says"
  (declare (type (unsigned-byte 32) block var))
  (let* ((key (logior (ash block 13) var)) (i (dec-lf-find key)))
    (declare (type (unsigned-byte 32) key i))
    (if (and (= (aref *lf-key* i) key)
             (or (= (aref *lf-call* i) (aref *lf-last-call* block)) (not (dec-lf-lost-p var))))
        (aref *lf-val* i)
        0)))

(defun dec-lf-result-key (var)
  "the result register that VAR is: its number, a float's from 16; 255: none"
  (declare (type (unsigned-byte 32) var))
  (let ((r 255))
    (declare (type (unsigned-byte 32) r))
    (dotimes (k *lf-int-ress*) (when (= (aref *lf-int-res* k) var) (setq r k)))
    (dotimes (k *lf-float-ress*) (when (= (aref *lf-float-res* k) var) (setq r (+ 16 k))))
    r))

(defun dec-lf-banned-p (block var)
  (declare (type (unsigned-byte 32) block var))
  (let ((key (logior (ash (db-pc block) 13) var)) (r nil))
    (declare (type (unsigned-byte 32) key))
    (dotimes (k *lf-bans*) (when (= (aref *lf-ban* k) key) (setq r t)))
    r))

(defun dec-lf-stack-before (block var)
  "the address in the frame that VAR holds on the way BLOCK was found by, 0: no such"
  (declare (type (unsigned-byte 32) block var))
  (let ((p (aref *lf-from* block)) (r 0))
    (declare (type (unsigned-byte 32) p r))
    (dotimes (k 4096)
      (when (= p 0) (return))
      (let ((v (dec-lf-defined p var)))
        (declare (type (unsigned-byte 32) v))
        (when (/= v 0) (when (= (dv-op v) (dop stack)) (setq r v)) (return))
        (when (and (/= (aref *lf-last-call* p) 0) (dec-lf-lost-p var)) (return)))
      (setq p (aref *lf-from* p)))
    r))

(defun dec-lf-read-at (block var)
  "the value of VAR at the end of what is lifted of BLOCK"
  (declare (type (unsigned-byte 32) block var))
  (let ((v (dec-lf-defined block var)) (w (dec-lf-var-width var)) (call (aref *lf-last-call* block)))
    (declare (type (unsigned-byte 32) v call) (type (unsigned-byte 8) w))
    (when (/= v 0) (return-from dec-lf-read-at v))
    (cond
      ((and (/= call 0) (dec-lf-lost-p var))
       (let ((k (dec-lf-result-key var)))
         (declare (type (unsigned-byte 32) k))
         (setq v (if (= k 255)
                     (dec-new-value (dop clobber) w call 0 0 var)
                     (dec-new-value (dop result) w call 0 0 k)))
         (dec-append block v)))
      ((= block 1)
       (setq v (cond ((= var *lf-sp*) (dec-new-value (dop stack) w 0 0 0 0))
                     ((and (>= var +lf-var-stack+) (< (- var +lf-var-stack+) +lf-below+)) (dec-new-value (dop undef) w 0 0 0 0))
                     (t (dec-new-value (dop entry) w 0 0 0 var))))
       (setf (dv-reg v) var)
       (dec-append block v))
      (t
       (let ((s (if (dec-lf-banned-p block var) 0 (dec-lf-stack-before block var))))
         (declare (type (unsigned-byte 32) s))
         (setq v (dec-new-value (dop phi) w 0 0 0 0))
         (setf (dv-reg v) var)
         (dec-prepend block v)
         (if (< *lf-phis* +lf-phis+)
             (setf (aref *lf-phi* *lf-phis*) v (aref *lf-phi-var* *lf-phis*) var (aref *lf-phi-is* *lf-phis*) s
                   *lf-phis* (1+ *lf-phis*))
             (setq *lf-why* +lf-why-full+))
         (when (/= s 0) (setq v s)))))
    (dec-lf-define block var v)
    v))

(defun dec-lf-get (var) (declare (type (unsigned-byte 32) var)) (dec-lf-read-at *lf-cur* var))

(defun dec-lf-guarded (new old)
  "NEW where the code being lifted runs, else OLD"
  (declare (type (unsigned-byte 32) new old))
  (if (= *lf-guard* 0) new (dec-mk-select (dv-width new) *lf-guard* new old)))

(defun dec-lf-put (var v)
  (declare (type (unsigned-byte 32) var v))
  (when (and (= var *lf-link*) (dec-const-p v)
             (= (dv-imm v) (logand (+ *dec-at-address* (* (1+ *lf-slots*) *lf-insn-bytes*)) (dec-mask *lf-word*))))
    (setq *lf-linked* 1))
  (dec-lf-define *lf-cur* var (if (= *lf-guard* 0) v (dec-lf-guarded v (dec-lf-get var))))
  nil)

;;; ---- control inside an instruction

(defun dec-lf-enter (c)
  "the code after runs where the bit C is 1; NIL: nowhere"
  (declare (type (unsigned-byte 32) c))
  (cond ((dec-lf-false-p c) nil)
        ((>= *lf-depth* 63) (setq *lf-why* +lf-why-full+) nil)
        (t (setf (aref *lf-guards* *lf-depth*) *lf-guard* *lf-depth* (1+ *lf-depth*))
           (unless (dec-lf-true-p c)
             (setq *lf-guard* (if (= *lf-guard* 0) c (dec-mk (dop and) 1 *lf-guard* c))))
           t)))

(defun dec-lf-leave ()
  (setq *lf-depth* (1- *lf-depth*) *lf-guard* (aref *lf-guards* *lf-depth*))
  nil)

(defun dec-lf-start-block (b)
  (declare (type (unsigned-byte 32) b))
  (setq *lf-cur* b *dec-vn-block* b)
  nil)

(defun dec-lf-inner-block ()
  "a block that no address leads to, after the current one"
  (let ((b (dec-new-block *lf-pc*)))
    (declare (type (unsigned-byte 32) b))
    (setf (aref *lf-from* b) *lf-cur* (aref *lf-last-call* b) 0)
    b))

(defun dec-lf-effect (v)
  "V, which has an effect, where the code being lifted runs"
  (declare (type (unsigned-byte 32) v))
  (setf (dv-pc v) *lf-pc*)
  (if (= *lf-guard* 0)
      (dec-append *lf-cur* v)
      (let* ((b (dec-lf-inner-block)) (after (dec-lf-inner-block)))
        (declare (type (unsigned-byte 32) b after))
        (setf (db-end *lf-cur*) +dec-end-if+ (db-cond *lf-cur*) *lf-guard* (db-s0 *lf-cur*) b (db-s1 *lf-cur*) after
              (db-end b) +dec-end-goto+ (db-s0 b) after)
        (dec-append b v)
        (dec-lf-start-block after)))
  (setq *dec-lf-last* v)
  v)

(defun dec-lf-opaque (name a b width)
  (declare (type (unsigned-byte 32) name a b) (type (unsigned-byte 8) width))
  (let* ((n (cond ((/= b 0) 2) ((/= a 0) 1) (t 0))) (v (dec-new-list (dop opaque) width 0 n name)))
    (declare (type (unsigned-byte 32) n v))
    (when (/= a 0) (dec-set-arg v 0 a))
    (when (/= b 0) (dec-set-arg v 1 b))
    (dec-lf-effect v)
    nil))

(defun dec-lf-raise (name)
  (declare (type (unsigned-byte 32) name))
  (dec-lf-opaque name 0 0 0)
  (setf (dv-flags *dec-lf-last*) 1)
  nil)

(defun dec-lf-jump (target)
  (declare (type (unsigned-byte 32) target))
  (when (= *lf-jump* 0)
    (setq *lf-jump* (dec-k *lf-addr-width* (+ *dec-at-address* (* (1+ *lf-slots*) *lf-insn-bytes*)))))
  (setq *lf-jump* (dec-lf-guarded target *lf-jump*))
  nil)

(defun dec-lf-nullify ()
  (setq *lf-skip* (if (= *lf-guard* 0) (dec-k 1 1) *lf-guard*))
  nil)

(defun dec-lf-deposit (w new at old)
  "OLD with the bits of NEW from bit AT up"
  (declare (type (unsigned-byte 8) w at) (type (unsigned-byte 32) new old))
  (let ((m (wrap 64 (ash (dec-mask (dv-width new)) at))))
    (declare (type (unsigned-byte 64) m))
    (dec-mk (dop or) w (dec-mk (dop and) w old (dec-k w (logxor m (dec-mask w))))
            (dec-mk (dop shl) w (dec-mk-fit w new 0) (dec-k w at)))))

(defun dec-lf-round (w how x)
  "the float X as an integral one: HOW 0 toward zero, 1 to nearest, 2 down, 3 up"
  (declare (type (unsigned-byte 8) w how) (type (unsigned-byte 32) x))
  (dec-vn-value (dop ftof) w x 0 0 how))

(defun dec-lf-round-by (w mode x)
  "X rounded in the way of MODE, a constant of the core's rounding modes"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 32) mode x))
  (dec-lf-round w (if (dec-const-p mode) (case (dv-imm mode) (0 1) (1 0) (2 2) (3 3) (otherwise 1)) 1) x))

(defun dec-lf-plain-sum (w b cin)
  "what a sum with B and the carry CIN subtracts, 0: nothing that is known: ~Y + 1, or a constant"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 32) b cin))
  (cond ((and (dec-lf-true-p cin) (dec-const-p b)) (dec-k w (lognot (dv-imm b))))
        ((and (dec-lf-true-p cin) (= (dv-op b) (dop not))) (dv-a b))
        ((and (dec-lf-false-p cin) (dec-const-p b) (/= (dv-imm b) 0)) (dec-k w (wrap 64 (- (dv-imm b)))))
        (t 0)))

(defun dec-lf-carry (w a b cin)
  "the carry out of A + B + CIN, W bits"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 32) a b cin))
  (let ((y (dec-lf-plain-sum w b cin)) (sum (dec-mk (dop add) w a b)))
    (declare (type (unsigned-byte 32) y sum))
    (cond ((/= y 0) (dec-mk (dop ule) 1 y a))
          ((dec-lf-false-p cin) (dec-mk (dop ult) 1 sum a))
          (t (dec-mk (dop or) 1 (dec-mk (dop ult) 1 sum a)
                     (dec-mk (dop and) 1 cin (dec-mk (dop eq) 1 sum (dec-k w (dec-mask w)))))))))

(defun dec-lf-overflow (w a b cin)
  "does A + B + CIN, W bits with a sign, overflow?"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 32) a b cin))
  (let ((y (dec-lf-plain-sum w b cin)) (sum (dec-mk (dop add) w (dec-mk (dop add) w a b) (dec-mk-fit w cin 0))))
    (declare (type (unsigned-byte 32) y sum))
    (if (and (/= y 0) (not (and (dec-const-p y) (= (dv-imm y) (ash 1 (1- w))))))
        ;; A - Y: its sign is that of the compare, but for an overflow
        (dec-mk (dop xor) 1 (dec-mk (dop slt) 1 a y) (dec-mk-bits 1 (dec-mk (dop sub) w a y) (1- w)))
        (dec-mk-bits 1 (dec-mk (dop and) w (dec-mk (dop xor) w a sum) (dec-mk (dop xor) w b sum)) (1- w)))))

;;; ---- memory and the frame

(defun dec-lf-granule (off)
  "the granule of the frame's byte OFF, or +LF-GRANULES+: none"
  (declare (type (signed-byte 64) off))
  (let* ((g (ash *lf-word* -3)) (i (+ +lf-below+ (floor off g))))
    (declare (type (unsigned-byte 8) g) (type (signed-byte 64) i))
    (if (and (>= i 0) (< i +lf-granules+)) i +lf-granules+)))

(defun dec-lf-set-slot (i s)
  "granule I is S; when it was something else until now the function is lifted again"
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 16) s))
  (let ((old (aref *lf-slot* i)))
    (declare (type (unsigned-byte 16) old))
    (when (and (/= old s) (/= old +lf-slot-memory+))
      (when (/= old 0) (setq *lf-again* 1))
      (setf (aref *lf-slot* i) s)))
  nil)

(defun dec-lf-slot-place (n off put)
  "how the N bits at byte OFF of the frame are kept: 0 in memory, 1 whole granules, 2 a part of a whole one, 3 a part that is
   all that is used of its granule"
  (declare (type (unsigned-byte 8) n) (type (signed-byte 64) off) (type (unsigned-byte 8) put))
  (let* ((g (ash *lf-word* -3)) (i (dec-lf-granule off)) (o (mod off g)) (bytes (ash n -3)))
    (declare (type (unsigned-byte 8) g bytes) (type (unsigned-byte 32) i o))
    (cond
      ((>= (+ i (floor bytes g)) +lf-granules+) 0)
      ((>= bytes g)
       (let ((ok 1))
         (declare (type (unsigned-byte 8) ok))
         (when (/= o 0) (setq ok 0))
         (dotimes (k (floor bytes g))
           (let ((s (aref *lf-slot* (+ i k))))
             (declare (type (unsigned-byte 16) s))
             (cond ((= s +lf-slot-memory+) (setq ok 0))
                   ((logtest s +lf-slot-put+) (setq ok 0)))))
         (dotimes (k (floor bytes g)) (dec-lf-set-slot (+ i k) (if (= ok 1) +lf-slot-whole+ +lf-slot-memory+)))
         ok))
      (t
       (let ((s (aref *lf-slot* i))
             (part (logior +lf-slot-part+ (ash (cond ((= bytes 1) 0) ((= bytes 2) 1) (t 2)) 4) o)))
         (declare (type (unsigned-byte 16) s part))
         (cond ((= s +lf-slot-memory+) 0)
               ((and (= s +lf-slot-whole+) (= put 0)) 2)
               ((= s +lf-slot-whole+) (dec-lf-set-slot i +lf-slot-memory+) 0)
               ((= s 0) (setf (aref *lf-slot* i) (if (= put 1) (logior part +lf-slot-put+) part)) 3)
               ((= (logandc2 s +lf-slot-put+) part)
                (when (= put 1) (setf (aref *lf-slot* i) (logior s +lf-slot-put+)))
                3)
               (t (dec-lf-set-slot i +lf-slot-memory+) 0)))))))

(defun dec-lf-load (n a)
  "the N bits of memory at A"
  (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) a))
  (let* ((off (if (= (dv-op a) (dop stack)) (sext 64 (dv-imm a)) 0))
         (how (if (= (dv-op a) (dop stack)) (dec-lf-slot-place n off 0) 0))
         (var (+ +lf-var-stack+ (dec-lf-granule off))) (g (ash *lf-word* -3)))
    (declare (type (signed-byte 64) off) (type (unsigned-byte 8) how g) (type (unsigned-byte 32) var))
    (case how
      (0 (let ((v (dec-new-value (dop load) n a 0 0 0)))
           (declare (type (unsigned-byte 32) v))
           (setf (dv-pc v) *lf-pc*)
           (dec-append *lf-cur* v)))
      (1 (if (= n *lf-word*)
             (dec-lf-get var)
             (let ((x (dec-lf-get var)) (y (dec-lf-get (1+ var))))
               (declare (type (unsigned-byte 32) x y))
               (if (= *dec-big-endian* 1) (dec-mk-concat x y) (dec-mk-concat y x)))))
      (2 (let ((o (mod off g)))
           (declare (type (unsigned-byte 32) o))
           (dec-mk-bits n (dec-lf-get var) (* 8 (if (= *dec-big-endian* 1) (- g o (ash n -3)) o)))))
      (otherwise (dec-lf-get var)))))

(defun dec-lf-store (a x)
  "X at A"
  (declare (type (unsigned-byte 32) a x))
  (let* ((n (dv-width x)) (off (if (= (dv-op a) (dop stack)) (sext 64 (dv-imm a)) 0))
         (how (if (= (dv-op a) (dop stack)) (dec-lf-slot-place n off 1) 0)) (var (+ +lf-var-stack+ (dec-lf-granule off))))
    (declare (type (unsigned-byte 8) n how) (type (signed-byte 64) off) (type (unsigned-byte 32) var))
    ;; an argument kept in its own place on the stack is one, read or not: compilers that do not optimize it away do so
    (when (and (= (dv-op a) (dop stack)) (>= off 0) (< off *lf-args-at*) (= n *lf-word*))
      (let ((k (floor off (ash *lf-word* -3))))
        (declare (type (unsigned-byte 32) k))
        (when (and (< k *lf-int-args*) (= (aref *lf-home* k) 0)) (setf (aref *lf-home* k) x))))
    (cond ((= how 0) (dec-lf-effect (dec-new-value (dop store) 0 a x 0 0)))
          ((or (= how 3) (= n *lf-word*)) (dec-lf-put var x))
          (t (let ((lo (dec-mk-bits *lf-word* x 0)) (hi (dec-mk-bits *lf-word* x *lf-word*)))
               (declare (type (unsigned-byte 32) lo hi))
               (dec-lf-put var (if (= *dec-big-endian* 1) hi lo))
               (dec-lf-put (1+ var) (if (= *dec-big-endian* 1) lo hi)))))
    nil))

;;; ---- calls: where the convention puts a function's arguments

(defun dec-lf-add-loc (x)
  (declare (type (unsigned-byte 32) x))
  (when (< *lf-locs* 64) (setf (aref *lf-loc* *lf-locs*) x *lf-locs* (1+ *lf-locs*)))
  nil)

(defun dec-lf-locate (ints floats stack)
  "*LF-LOC*: the places of the arguments of a function that reads the argument registers INTS and FLOATS, and STACK places of
   the caller's frame: a variable, with +LF-LOC-TWO+ the low one of two, or +LF-LOC-STACK+ and the place"
  (declare (type (unsigned-byte 32) ints floats stack))
  (let* ((per (floor 64 *lf-fbits*)) (nint (integer-length ints)) (slot 0) (j 0))
    (declare (type (unsigned-byte 32) per nint slot j))
    (setq *lf-locs* 0)
    (when (= *lf-unified* 1)
      ;; the floats that come first
      (loop
        (when (or (>= j *lf-float-args*) (not (logtest (ash floats (- j)) (1- (ash 1 per))))) (return))
        (let ((two (and (= per 2) (logbitp (1+ j) floats))))
          (when (and two (oddp slot)) (setq slot (1+ slot)))
          (dec-lf-add-loc (logior (aref *lf-float-arg* j) (if two +lf-loc-two+ 0)))
          (setq slot (+ slot (if two 2 1)) j (+ j per)))))
    (loop
      (when (>= slot nint) (return))
      (dec-lf-add-loc (aref *lf-int-arg* slot))
      (setq slot (1+ slot)))
    (when (= *lf-unified* 0)
      (let ((n (integer-length floats)))
        (declare (type (unsigned-byte 32) n))
        (loop (when (>= j n) (return))
              (dec-lf-add-loc (logior (aref *lf-float-arg* j) (if (and (= per 2) (logbitp (1+ j) floats)) +lf-loc-two+ 0)))
              (setq j (+ j per)))))
    (when (> stack 0)
      (let ((k (if (= *lf-unified* 1) slot 0)) (top (if (= *lf-unified* 1) (+ *lf-int-args* stack) stack)))
        (declare (type (unsigned-byte 32) k top))
        (loop (when (>= k top) (return))
              (if (and (= *lf-unified* 1) (< k *lf-int-args*))
                  (dec-lf-add-loc (aref *lf-int-arg* k))
                  (dec-lf-add-loc (logior +lf-loc-stack+ (if (= *lf-unified* 1) (- k *lf-int-args*) k))))
              (setq k (1+ k))))))
  nil)

(defun dec-lf-at-loc (loc)
  "what the place LOC of an argument holds at a call made now"
  (declare (type (unsigned-byte 32) loc))
  (cond ((logtest loc +lf-loc-stack+)
         (let ((sp (dec-lf-get *lf-sp*)) (off (+ *lf-args-at* (* (logand loc #xFFFF) (ash *lf-word* -3)))))
           (declare (type (unsigned-byte 32) sp) (type (signed-byte 64) off))
           (dec-lf-load *lf-word* (dec-mk (dop add) *lf-word* sp (dec-k *lf-word* (wrap 64 off))))))
        ((logtest loc +lf-loc-two+)
         (dec-mk-concat (dec-lf-get (1+ (logand loc #xFFFF))) (dec-lf-get (logand loc #xFFFF))))
        (t (dec-lf-get loc))))

(defun dec-lf-call (target)
  "a call of TARGET here: its arguments, and what it changes"
  (declare (type (unsigned-byte 32) target))
  (let* ((f (if (dec-const-p target) (dec-func-at (dv-imm target)) 0)) (n 0) (call 0)
         (to (if (dec-const-p target) (dec-new-value (dop addr) *lf-addr-width* 0 0 0 (dv-imm target)) target)))
    (declare (type (unsigned-byte 32) f n call to))
    (if (/= f 0)
        (dec-lf-locate (aref *lf-sig-int* f) (aref *lf-sig-float* f) (aref *lf-sig-stack* f))
        ;; what it reads is not known: all registers that may be arguments, DEC-LF-TRIM leaves those that have been set
        (progn (setq *lf-locs* 0)
               (dotimes (k *lf-int-args*) (dec-lf-add-loc (aref *lf-int-arg* k)))
               (dotimes (k *lf-float-args*) (dec-lf-add-loc (aref *lf-float-arg* k)))))
    (setq n *lf-locs*)
    (let ((vals (dp-count)))
      (declare (type (unsigned-byte 32) vals))
      (dotimes (k n) (let ((p (dp-alloc))) (declare (type (unsigned-byte 32) p)) (setf (dp-value p) (dec-lf-at-loc (aref *lf-loc* k)))))
      (setq call (dec-new-list (dop call) 0 to n 0))
      (dotimes (k n) (dec-set-arg call k (dp-value (+ vals 1 k)))))
    (dec-lf-effect call)
    (setf (aref *lf-last-call* *lf-cur*) call)
    call))

;;; ---- blocks

(defun dec-lf-block-for (index)
  "the block that starts at instruction INDEX of the function, which the current one leads to"
  (declare (type (unsigned-byte 32) index))
  (let ((b (aref *lf-block-at* index)))
    (declare (type (unsigned-byte 32) b))
    (when (= b 0)
      (when (= (aref *lf-leader* index) 2) (setq *lf-again* 1))
      (setf (aref *lf-leader* index) 1)
      (setq b (dec-new-block (* index *lf-insn-bytes*)))
      (setf (aref *lf-block-at* index) b (aref *lf-from* b) *lf-cur* (aref *lf-last-call* b) 0)
      (if (and (/= b 0) (< *lf-works* 8192))
          (setf (aref *lf-work* *lf-works*) b *lf-works* (1+ *lf-works*))
          (setq *lf-why* +lf-why-full+)))
    b))

(defun dec-lf-return ()
  "the current block returns"
  (let ((b *lf-cur*))
    (declare (type (unsigned-byte 32) b))
    (setf (db-end b) +dec-end-return+ (db-cond b) 0)
    ;; held by an instruction of no meaning until it is known which of them a caller reads (DEC-LF-RETURNS)
    (let ((vals (dp-count)) (h 0))
      (declare (type (unsigned-byte 32) vals h))
      (dotimes (k 4)
        (let ((x (cond ((< k 2) (if (< k *lf-int-ress*) (dec-lf-get (aref *lf-int-res* k)) 0))
                       ((< (- k 2) *lf-float-ress*) (dec-lf-get (aref *lf-float-res* (- k 2))))
                       (t 0)))
              (p (dp-alloc)))
          (declare (type (unsigned-byte 32) x p))
          (setf (dp-value p) (if (= x 0) (dec-k 1 0) x))))
      (setq h (dec-new-list (dop opaque) 0 0 4 0))
      (setf (dv-flags h) 2 (aref *lf-ret* b) h)
      (dotimes (k 4) (dec-set-arg h k (dp-value (+ vals 1 k))))
      (dec-append b h)))
  nil)

(defun dec-lf-block-to (address)
  "the block that control goes to at ADDRESS; out of the function, one that calls what is there and returns"
  (declare (type (unsigned-byte 64) address))
  (let ((off (wrap 64 (- address *lf-start*))))
    (declare (type (unsigned-byte 64) off))
    (if (and (< off (* *lf-insns* *lf-insn-bytes*)) (= (mod off *lf-insn-bytes*) 0))
        (dec-lf-block-for (floor off *lf-insn-bytes*))
        (let ((cur *lf-cur*) (b (dec-lf-inner-block)))
          (declare (type (unsigned-byte 32) cur b))
          (dec-lf-start-block b)
          (dec-lf-call (dec-k *lf-addr-width* address))
          (dec-lf-return)
          (dec-lf-start-block cur)
          b))))

(defun dec-lf-table (pc)
  "the jump table of the jump at byte PC, from 1; 0: none is known"
  (declare (type (unsigned-byte 32) pc))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (dotimes (k *lf-tabs*) (when (= (aref *lf-tab-pc* k) pc) (setq r (1+ k))))
    r))

(defun dec-lf-go (target)
  "the current block ends by going to the address TARGET"
  (declare (type (unsigned-byte 32) target))
  (let ((b *lf-cur*) (at *lf-pc*))
    (declare (type (unsigned-byte 32) b at))
    (cond
      ((dec-const-p target) (let ((s (dec-lf-block-to (dv-imm target)))) (declare (type (unsigned-byte 32) s))
                              (setf (db-end b) +dec-end-goto+ (db-s0 b) s)))
      ((and (= (dv-op target) (dop select)) (or (dec-const-p (dv-b target)) (dec-const-p (dv-c target))))
       (let ((way 0) (ways 0))
         (declare (type (unsigned-byte 32) way ways))
         (dotimes (k 2)
           (let ((to (if (= k 0) (dv-b target) (dv-c target))))
             (declare (type (unsigned-byte 32) to))
             (if (dec-const-p to)
                 (setq way (dec-lf-block-to (dv-imm to)))
                 (progn (setq way (dec-lf-inner-block))
                        (dec-lf-start-block way)
                        (setf (db-end way) +lf-end-jump+ (db-cond way) to (aref *lf-jump-pc* way) at)
                        (dec-lf-start-block b)))
             (if (= k 0) (setq ways way)
                 (setf (db-end b) +dec-end-if+ (db-cond b) (dv-a target) (db-s0 b) ways (db-s1 b) way))))))
      (t
       (let ((tab (dec-lf-table at)))
         (declare (type (unsigned-byte 32) tab))
         (if (= tab 0)
             (setf (db-end b) +lf-end-jump+ (db-cond b) target (aref *lf-jump-pc* b) at)
             (let* ((n (aref *lf-tab-n* (1- tab))) (table (aref *lf-tab-at* (1- tab))) (bytes (aref *lf-tab-entry* (1- tab))) (at 0))
               (declare (type (unsigned-byte 32) n bytes at) (type (unsigned-byte 64) table))
               (dotimes (k n)
                 (let ((c (dw-alloc)))
                   (declare (type (unsigned-byte 32) c))
                   (when (= k 0) (setq at c))
                   (when (/= c 0)
                     (setf (dw-value c) k
                           (dw-block c) (dec-lf-block-to (dec-image-read (* 8 bytes) (+ table (* k bytes))))))))
               ;; a value that is none of the cases does not get here: the test before says so
               (setf (db-end b) +dec-end-switch+ (db-cond b) target (db-s0 b) at (db-s1 b) (1- n)
                     (db-s2 b) (dw-block (+ at (1- n)))))))))
    nil))

(defun dec-lf-known (v c yes)
  "V where the bit C is known to be 1 (YES 1) or 0"
  (declare (type (unsigned-byte 32) v c) (type (unsigned-byte 8) yes))
  (cond ((/= (dv-op v) (dop select)) v)
        ((= (dv-a v) c) (if (= yes 1) (dv-b v) (dv-c v)))
        ((= (dec-not-value c) (dv-a v)) (if (= yes 1) (dv-c v) (dv-b v)))
        (t v)))

;;; ---- a round

(defun dec-lf-reset-defs ()
  (dotimes (k *lf-useds*) (setf (aref *lf-key* (aref *lf-used* k)) 0))
  (setq *lf-useds* 0)
  nil)

(defun dec-lf-begin (f)
  "function F from the start, nothing known"
  (declare (type (unsigned-byte 32) f))
  (setq *lf-func* f *lf-start* (df-addr f) *lf-insns* (floor (df-size f) *lf-insn-bytes*) *lf-bans* 0 *lf-tabs* 0 *lf-why* 0)
  (when (> *lf-insns* +lf-insns+) (setq *lf-insns* 0 *lf-why* +lf-why-full+))
  (dotimes (k *lf-insns*) (setf (aref *lf-leader* k) 0))
  (dotimes (k +lf-granules+) (setf (aref *lf-slot* k) 0))
  nil)

(defun dec-lf-begin-round ()
  (dec-begin-func)
  (dec-vn-reset)
  (dec-lf-reset-defs)
  (dotimes (k *lf-insns*)
    (setf (aref *lf-block-at* k) 0)
    (when (= (aref *lf-leader* k) 2) (setf (aref *lf-leader* k) 0)))
  (setq *lf-again* 0 *lf-phis* 0 *lf-filled* 0 *lf-works* 0 *lf-taken* 0 *lf-guard* 0 *lf-depth* 0 *lf-pc* 0 *dec-at-pc* 0)
  (dotimes (k 32) (setf (aref *lf-home* k) 0))
  (let ((b (dec-new-block 0)))
    (declare (type (unsigned-byte 32) b))
    (setf (aref *lf-from* b) 0 (aref *lf-last-call* b) 0)
    (dec-lf-start-block b)
    (dec-lf-get *lf-sp*)
    (when (> *lf-insns* 0) (setf (db-end b) +dec-end-goto+ (db-s0 b) (dec-lf-block-for 0))))
  nil)

(defun dec-lf-take ()
  "the next block to lift, made the current one; 0: none left"
  (if (or (>= *lf-taken* *lf-works*) (/= *lf-why* 0) (dec-full-p))
      0
      (let ((b (aref *lf-work* *lf-taken*)))
        (declare (type (unsigned-byte 32) b))
        (setq *lf-taken* (1+ *lf-taken*) *lf-pc* (db-pc b))
        (dec-lf-start-block b)
        b)))

(defun dec-lf-at (pc)
  "before the instruction at byte PC of the function"
  (declare (type (unsigned-byte 32) pc))
  (setq *lf-pc* pc *dec-at-pc* pc *dec-at-address* (+ *lf-start* pc) *lf-guard* 0 *lf-depth* 0)
  (let ((i (floor pc *lf-insn-bytes*)))
    (declare (type (unsigned-byte 32) i))
    (when (and (< i *lf-insns*) (= (aref *lf-leader* i) 0)) (setf (aref *lf-leader* i) 2)))
  nil)

(defun dec-lf-leads-p (pc)
  "does another block start at byte PC, or the function end there?"
  (declare (type (unsigned-byte 32) pc))
  (let ((i (floor pc *lf-insn-bytes*)))
    (declare (type (unsigned-byte 32) i))
    (or (>= i *lf-insns*) (= (aref *lf-leader* i) 1))))

(defun dec-lf-fall (pc)
  "the current block goes on at byte PC"
  (declare (type (unsigned-byte 32) pc))
  (let ((i (floor pc *lf-insn-bytes*)) (b *lf-cur*))
    (declare (type (unsigned-byte 32) i b))
    (if (>= i *lf-insns*)
        (setf (db-end b) +dec-end-never+)
        (let ((s (dec-lf-block-for i))) (declare (type (unsigned-byte 32) s)) (setf (db-end b) +dec-end-goto+ (db-s0 b) s))))
  nil)

;;; ---- after the blocks: phis, and what only the whole function tells

(defun dec-lf-fill-phis ()
  "the operands of every phi, from the edges (DEC-LINK-PREDS); a guess of a frame's address that fails is not made again"
  (let ((k *lf-filled*))
    (declare (type (unsigned-byte 32) k))
    (loop
      (when (or (>= k *lf-phis*) (/= *lf-why* 0) (dec-full-p)) (return))
      (let* ((v (aref *lf-phi* k)) (var (aref *lf-phi-var* k)) (is (aref *lf-phi-is* k)) (b (dv-block v)) (n (db-npreds b)) (at 0))
        (declare (type (unsigned-byte 32) v var is b n at))
        (dotimes (e n)
          (let ((p (dp-alloc))) (declare (type (unsigned-byte 32) p)) (when (= e 0) (setq at p)) (setf (dp-value p) 0)))
        (unless (dp-overflow-p)
          (setf (dv-b v) at (dv-c v) n)
          (dotimes (e n)
            (let ((x (dec-lf-read-at (de-from (+ (db-preds b) e)) var)))
              (declare (type (unsigned-byte 32) x))
              (setf (dp-value (+ at e)) x)
              (when (and (/= is 0) (or (/= (dv-op x) (dop stack)) (/= (dv-imm x) (dv-imm is))) (/= x v))
                (setq *lf-again* 1)
                (if (< *lf-bans* +lf-bans+)
                    (unless (dec-lf-banned-p b var)
                      (setf (aref *lf-ban* *lf-bans*) (logior (ash (db-pc b) 13) var) *lf-bans* (1+ *lf-bans*)))
                    (setq *lf-why* +lf-why-full+)))))))
      (setq k (1+ k)))
    (setq *lf-filled* k))
  nil)

(defun dec-lf-plain-phis ()
  "a phi whose operands are all one value, or itself, is that value -> how many were"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (k *lf-phis*)
      (let* ((v (aref *lf-phi* k)) (one 0) (many nil))
        (declare (type (unsigned-byte 32) v one))
        (when (= (dv-to v) 0)
          (dotimes (e (dv-c v))
            (let ((x (dec-value-of (dp-value (+ (dv-b v) e)))))
              (declare (type (unsigned-byte 32) x))
              (cond ((= x v) nil) ((= one 0) (setq one x)) ((= one x) nil)
                    ((and (= (dv-op x) (dv-op one)) (= (dv-imm x) (dv-imm one)) (= (dv-width x) (dv-width one))
                          (or (= (dv-op x) (dop const)) (= (dv-op x) (dop stack)) (= (dv-op x) (dop entry))))
                     nil)
                    (t (setq many t)))))
          (unless (or many (= one 0)) (dec-replace v one) (setq n (1+ n))))))
    n))

(defun dec-refold-value (v)
  "V made again from what its operands are now"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (n (aref *dec-op-args* op)) (w (dv-width v)) (a (dec-value-of (dv-a v))) (b (dec-value-of (dv-b v)))
         (c (dec-value-of (dv-c v))))
    (declare (type (unsigned-byte 8) op n w) (type (unsigned-byte 32) a b c))
    (cond ((= op (dop trunc)) (dec-mk-fit w a 0)) ((= op (dop zext)) (dec-mk-fit w a 0)) ((= op (dop sext)) (dec-mk-fit w a 1))
          ((and (= op (dop bits)) (dec-const-p b)) (dec-mk-bits w a (dv-imm b)))
          ((= op (dop concat)) (dec-mk-concat a b))
          ((= op (dop select)) (dec-mk-select w a b c))
          ((= n 1) (if (= (dv-imm v) 0) (dec-mk-1 op w a) (dec-vn-value op w a 0 0 (dv-imm v))))
          ((= n 2) (dec-mk op w a b))
          (t v))))

(defun dec-refold ()
  "the pure values one of whose operands was replaced, folded again -> how many changed"
  (let ((changed 0))
    (declare (type (unsigned-byte 32) changed))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (dec-vn-reset)
             (setq *dec-vn-block* b)
             (let ((v (db-first b)))
               (declare (type (unsigned-byte 32) v))
               (loop
                 (when (or (= v 0) (dec-full-p)) (return))
                 (let ((n (aref *dec-op-args* (dv-op v))) (next (dv-next v)))
                   (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) next))
                   (when (and (= (dv-to v) 0) (> n 0) (< n 3) (not (dec-op-effect-p (dv-op v))) (/= (dv-op v) (dop result))
                              (/= (dv-op v) (dop clobber))
                              (or (/= (dv-to (dv-a v)) 0) (and (= n 2) (/= (dv-to (dv-b v)) 0))))
                     (setq *dec-vn-before* v *dec-at-pc* (dv-pc v))
                     (let ((x (dec-refold-value v)))
                       (declare (type (unsigned-byte 32) x))
                       (when (/= x v) (dec-replace v x) (setq changed (1+ changed)))))
                   (when (and (= n 3) (= (dv-to v) 0) (= (dv-op v) (dop select))
                              (or (/= (dv-to (dv-a v)) 0) (/= (dv-to (dv-b v)) 0) (/= (dv-to (dv-c v)) 0)))
                     (setq *dec-vn-before* v *dec-at-pc* (dv-pc v))
                     (let ((x (dec-refold-value v)))
                       (declare (type (unsigned-byte 32) x))
                       (when (/= x v) (dec-replace v x) (setq changed (1+ changed)))))
                   (setq v next)))))
    (setq *dec-vn-before* 0)
    (dec-vn-reset)
    changed))

(defun dec-lf-simplify ()
  (dotimes (k 8)
    (let ((n (+ (dec-lf-plain-phis) (dec-refold))))
      (declare (type (unsigned-byte 32) n))
      (when (or (= n 0) (dec-full-p)) (return))))
  nil)

(defun dec-lf-same-index-p (a b)
  "is B the index A, or A what is left of it in a narrower or wider register?"
  (declare (type (unsigned-byte 32) a b))
  (or (= a b)
      (and (or (= (dv-op a) (dop zext)) (= (dv-op a) (dop sext)) (= (dv-op a) (dop trunc))) (= (dec-value-of (dv-a a)) b))
      (and (or (= (dv-op b) (dop zext)) (= (dv-op b) (dop sext)) (= (dv-op b) (dop trunc))) (= (dec-value-of (dv-a b)) a))
      ;; the same operation of the same value, made in two blocks
      (and (= (dv-op a) (dv-op b)) (= (dv-width a) (dv-width b)) (= (aref *dec-op-args* (dv-op a)) 2)
           (= (dec-value-of (dv-a a)) (dec-value-of (dv-a b)))
           (let ((x (dec-value-of (dv-b a))) (y (dec-value-of (dv-b b))))
             (declare (type (unsigned-byte 32) x y))
             (or (= x y) (and (dec-const-p x) (dec-const-p y) (= (dv-imm x) (dv-imm y))))))))

(defun dec-lf-bound (b index)
  "how many values INDEX can have where block B runs, by the unsigned compare before it; 0: nothing bounds it"
  (declare (type (unsigned-byte 32) b index))
  (let ((at b) (r 0))
    (declare (type (unsigned-byte 32) at r))
    (dotimes (k 8)
      (when (or (/= r 0) (/= (db-npreds at) 1)) (return))
      (let ((p (de-from (db-preds at))))
        (declare (type (unsigned-byte 32) p))
        (when (= (db-end p) +dec-end-if+)
          (let* ((c (dec-value-of (db-cond p))) (x (dec-value-of (dv-a c))) (y (dec-value-of (dv-b c))) (yes (= (db-s0 p) at)))
            (declare (type (unsigned-byte 32) c x y))
            (cond ((and (= (dv-op c) (dop ult)) yes (dec-const-p y) (dec-lf-same-index-p x index)) (setq r (wrap 32 (dv-imm y))))
                  ((and (= (dv-op c) (dop ule)) yes (dec-const-p y) (dec-lf-same-index-p x index)) (setq r (wrap 32 (1+ (dv-imm y)))))
                  ((and (= (dv-op c) (dop ult)) (not yes) (dec-const-p x) (dec-lf-same-index-p y index)) (setq r (wrap 32 (1+ (dv-imm x)))))
                  ((and (= (dv-op c) (dop ule)) (not yes) (dec-const-p x) (dec-lf-same-index-p y index)) (setq r (wrap 32 (dv-imm x)))))))
        (setq at p)))
    r))

(declaim (type (unsigned-byte 32) *lf-index* *lf-index-bytes*) (type (unsigned-byte 64) *lf-index-at*))
(defparameter *lf-index* 0 "of a load from a table: the index,")
(defparameter *lf-index-bytes* 0 "an entry's bytes")
(defparameter *lf-index-at* 0 "and the table")

(defun dec-lf-table-load (v)
  "is V a word of a constant table, at an index? It sets *LF-INDEX*, *LF-INDEX-BYTES* and *LF-INDEX-AT*"
  (declare (type (unsigned-byte 32) v))
  (let* ((a (if (= (dv-op v) (dop load)) (dec-value-of (dv-a v)) 0)) (table 0) (x 0) (k 0))
    (declare (type (unsigned-byte 32) a x k) (type (unsigned-byte 64) table))
    (when (and (/= a 0) (= (dv-op a) (dop add)))
      (let ((p (dec-value-of (dv-a a))) (q (dec-value-of (dv-b a))) (add 0))
        (declare (type (unsigned-byte 32) p q) (type (unsigned-byte 64) add))
        ;; the table's low half may be in the load: (index + high) + low
        (when (and (dec-const-p q) (= (dv-op p) (dop add)))
          (setq add (dv-imm q) q (dec-value-of (dv-b p)) p (dec-value-of (dv-a p))))
        (when (or (dec-const-p p) (= (dv-op p) (dop addr))) (psetq p q q p))
        (when (or (dec-const-p q) (= (dv-op q) (dop addr)))
          (setq table (logand (wrap 64 (+ add (dv-imm q))) (dec-mask *lf-addr-width*)) x p))))
    (when (and (/= x 0) (= (dv-op x) (dop shl)) (dec-const-p (dec-value-of (dv-b x))))
      (setq k (wrap 32 (ash 1 (logand (dv-imm (dec-value-of (dv-b x))) 7))) x (dec-value-of (dv-a x))))
    (when (and (/= x 0) (= k (ash (dv-width v) -3)) (dec-image-has-p table k))
      (setq *lf-index* x *lf-index-bytes* k *lf-index-at* table)
      (return-from dec-lf-table-load t))
    nil))

(defun dec-lf-aligned (v)
  "the address V without an AND that only clears its lowest bits, and as wide as the register it is from"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dec-value-of v)))
    (declare (type (unsigned-byte 32) x))
    (dotimes (n 4)
      (let* ((op (dv-op x)) (k (if (= op (dop and)) (dec-value-of (dv-b x)) 0)))
        (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) k))
        (cond ((and (/= k 0) (dec-const-p k) (>= (logior (dv-imm k) 7) (dec-mask (min (dv-width x) *lf-addr-width*)))) (setq x (dec-value-of (dv-a x))))
              ((or (= op (dop trunc)) (= op (dop zext)))
               (let ((y (dec-value-of (dv-a x))))
                 (declare (type (unsigned-byte 32) y))
                 (if (or (= (dv-op y) (dop and)) (= (dv-op y) (dop entry)) (= (dv-op y) (dop phi))) (setq x y) (return))))
              (t (return)))))
    x))

(defun dec-lf-jumps ()
  "the jumps to an address that only now is known: returns, tables, and calls in the place of a return"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (= (db-end b) +lf-end-jump+)
             (let ((x (dec-lf-aligned (db-cond b))))
               (declare (type (unsigned-byte 32) x))
               (cond
                 ((and (= (dv-op x) (dop entry)) (= (dv-imm x) *lf-link*)) (dec-lf-start-block b) (dec-lf-return))
                 ((dec-lf-table-load x)
                  (let ((n (dec-lf-bound b *lf-index*)))
                    (declare (type (unsigned-byte 32) n))
                    (if (or (= n 0) (> n 4096) (>= *lf-tabs* +lf-tables+) (not (dec-image-has-p *lf-index-at* (* n *lf-index-bytes*))))
                        (setq *lf-why* +lf-why-jump+)
                        (let ((k *lf-tabs*))
                          (declare (type (unsigned-byte 32) k))
                          (setq *lf-again* 1)
                          (setf (aref *lf-tab-pc* k) (aref *lf-jump-pc* b) (aref *lf-tab-at* k) *lf-index-at* (aref *lf-tab-n* k) n
                                (aref *lf-tab-entry* k) *lf-index-bytes* *lf-tabs* (1+ k))))))
                 (t (dec-lf-start-block b) (dec-lf-call x) (dec-lf-return))))))
  nil)

(defun dec-lf-drop-traps ()
  "a way that only raises an exception, and goes on where the other way goes, is none: the instruction before does not trap"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (= (db-end b) +dec-end-if+)
             (dotimes (k 2)
               (let* ((s (if (= k 0) (db-s0 b) (db-s1 b))) (o (if (= k 0) (db-s1 b) (db-s0 b))) (v (db-first s)) (only 1) (raises 0))
                 (declare (type (unsigned-byte 32) s o v) (type (unsigned-byte 8) only raises))
                 (loop
                   (when (= v 0) (return))
                   (cond ((and (= (dv-op v) (dop opaque)) (= (dv-flags v) 1)) (setq raises 1))
                         ((dec-op-effect-p (dv-op v)) (setq only 0)))
                   (setq v (dv-next v)))
                 (when (and (= (db-end b) +dec-end-if+) (= only 1) (= raises 1) (= (db-npreds s) 1)
                            (or (and (= (db-end s) +dec-end-goto+) (= (db-s0 s) o)) (= (db-end s) +dec-end-never+)
                                (and (= (db-end s) +dec-end-goto+) (= (db-end o) +dec-end-goto+) (= (db-s0 s) (db-s0 o)))))
                   ;; the edge stays in the phis' order: a compare with itself, which settles to a goto with the phis
                   (setf (db-cond b) (dec-const 1 (if (= k 0) 0 1))))))))
  nil)

(defun dec-lf-drop-ways ()
  "an IF on a constant is a goto: the edge goes, and its operand of every phi where it led"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (= (db-end b) +dec-end-if+) (dec-const-p (dec-value-of (db-cond b))))
             (let* ((yes (logtest (dv-imm (dec-value-of (db-cond b))) 1)) (to (if yes (db-s0 b) (db-s1 b))) (gone (if yes (db-s1 b) (db-s0 b)))
                    (at (db-npreds gone)))
               (declare (type (unsigned-byte 32) to gone at))
               ;; the last of B's edges to GONE: of two edges to one block either is as good
               (dotimes (e (db-npreds gone)) (when (= (de-from (+ (db-preds gone) e)) b) (setq at e)))
               (setf (db-end b) +dec-end-goto+ (db-s0 b) to (db-s1 b) 0 (db-cond b) 0)
               (dec-lf-drop-edge gone at))))
  nil)

(defun dec-lf-drop-edge (b at)
  "edge AT into block B is no more"
  (declare (type (unsigned-byte 32) b at))
  (let ((n (db-npreds b)) (v (db-first b)))
    (declare (type (unsigned-byte 32) n v))
    (when (< at n)
      (loop for e of-type (unsigned-byte 32) from at below (1- n)
            do (setf (de-from (+ (db-preds b) e)) (de-from (+ (db-preds b) e 1))))
      (setf (db-npreds b) (1- n))
      (loop
        (when (= v 0) (return))
        (when (and (= (dv-op v) (dop phi)) (= (dv-c v) n))
          (loop for e of-type (unsigned-byte 32) from at below (1- n)
                do (setf (dp-value (+ (dv-b v) e)) (dp-value (+ (dv-b v) e 1))))
          (setf (dv-c v) (1- n)))
        (setq v (dv-next v)))))
  nil)

(defun dec-lf-drop-unreached ()
  "a block that nothing leads to has no way out either, and no values"
  (let ((again t))
    (loop
      (unless again (return))
      (setq again nil)
      (loop for b of-type (unsigned-byte 32) from 2 to (db-count)
            do (when (and (= (db-npreds b) 0) (/= (db-end b) 0))
                 (let ((k (dec-nsuccs b)))
                   (declare (type (unsigned-byte 32) k))
                   (loop
                     (when (= k 0) (return))
                     (setq k (1- k))
                     (let ((s (dec-succ b k)) (at 0))
                       (declare (type (unsigned-byte 32) s at))
                       (setq at (db-npreds s))
                       (dotimes (e (db-npreds s)) (when (= (de-from (+ (db-preds s) e)) b) (setq at e)))
                       (dec-lf-drop-edge s at))))
                 (setf (db-end b) 0 (db-cond b) 0 (db-first b) 0 (db-last b) 0)
                 (setq again t)))))
  nil)

(defconstant +lf-far+ 65536)       ; in a reach: more than its other bits may be used, nothing says how much

(defun dec-lf-reach (c k)
  "how many bytes from where argument K of the call C points the function that is called uses, and +LF-FAR+ if it may be more"
  (declare (type (unsigned-byte 32) c k))
  (let* ((to (dec-value-of (dv-a c))) (f (if (or (= (dv-op to) (dop addr)) (dec-const-p to)) (dec-func-at (dv-imm to)) 0)))
    (declare (type (unsigned-byte 32) to f))
    (if (or (= f 0) (>= k 8)) +lf-far+ (aref *lf-sig-reach* (+ (* 8 f) k)))))

(defun dec-lf-arg-base (v)
  "is the address V one of the function's arguments, or some bytes after it? *LF-ARG-OF* says which, *LF-ARG-OFF* how many"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dec-value-of v)) (off 0))
    (declare (type (unsigned-byte 32) x off))
    (loop
      (if (and (= (dv-op x) (dop add)) (dec-const-p (dec-value-of (dv-b x))) (< (+ off (dv-imm (dec-value-of (dv-b x)))) +lf-far+))
          (setq off (wrap 32 (+ off (dv-imm (dec-value-of (dv-b x))))) x (dec-value-of (dv-a x)))
          (return)))
    (when (and (= (dv-op x) (dop add)) (dec-const-p (dec-value-of (dv-b x)))) (setq x (dec-value-of (dv-a x)) off +lf-far+))
    (setq *lf-arg-of* (wrap 32 (dv-imm x)) *lf-arg-off* off)
    (and (= (dv-op x) (dop arg)) (< (dv-imm x) 8))))

(defun dec-lf-note-reach (v bytes)
  "BYTES at the address V are used"
  (declare (type (unsigned-byte 32) v bytes))
  (when (dec-lf-arg-base v)
    (let* ((i (+ (* 8 *lf-func*) *lf-arg-of*)) (old (aref *lf-sig-reach* i)) (near (if (= bytes +lf-far+) 0 (+ *lf-arg-off* (logandc2 bytes +lf-far+))))
           (far (if (>= near +lf-far+) +lf-far+ (logand (logior old bytes) +lf-far+)))
           (n (logior far (max (logandc2 old +lf-far+) (if (>= near +lf-far+) 0 near)))))
      (declare (type (unsigned-byte 32) i old near far n))
      (when (/= n old)
        ;; one that goes round and round through calls of itself has no end
        (setf (aref *lf-sig-reach* i) (if (> *lf-phase* 8) +lf-far+ n))
        (setq *lf-sig-changed* (1+ *lf-sig-changed*)))))
  nil)

(defun dec-lf-note-reaches ()
  "*LF-SIG-REACH* of the function in the tables: what it loads and stores, and the functions that it passes the address to. An
   address that is stored, chosen between or has something unknown added may go anywhere"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (let ((op (dv-op v)))
                 (declare (type (unsigned-byte 8) op))
                 (cond ((= op (dop load)) (dec-lf-note-reach (dv-a v) (ash (dv-width v) -3)))
                       ((= op (dop store))
                        (dec-lf-note-reach (dv-a v) (ash (dv-width (dec-value-of (dv-b v))) -3))
                        (dec-lf-note-reach (dv-b v) +lf-far+))
                       ((= op (dop call)) (dotimes (k (dec-nargs v)) (dec-lf-note-reach (dec-arg v k) (dec-lf-reach v k))))
                       ((and (= op (dop add)) (dec-const-p (dec-value-of (dv-b v)))) nil)
                       ((or (= op (dop add)) (= op (dop sub)) (= op (dop phi)) (= op (dop select)) (= op (dop opaque)) (= op (dop zext))
                            (= op (dop trunc)) (= op (dop sext)) (= op (dop and)) (= op (dop or)) (= op (dop concat)))
                        (dotimes (k (dec-nargs v)) (dec-lf-note-reach (dec-arg v k) +lf-far+)))))
               (setq v (dv-next v)))))
  nil)

(defun dec-lf-escape (v reach)
  "the address V is used as a value, of REACH bytes: if it is one of the frame, what is there is in memory"
  (declare (type (unsigned-byte 32) v reach))
  (let ((x (dec-value-of v)))
    (declare (type (unsigned-byte 32) x))
    (when (= (dv-op x) (dop stack))
      (let* ((i (dec-lf-granule (sext 64 (dv-imm x)))) (top (if (< i +lf-below+) +lf-below+ +lf-granules+)) (g (ash *lf-word* -3)))
        (declare (type (unsigned-byte 32) i top) (type (unsigned-byte 8) g))
        ;; where nothing says how far the object goes: on to the end of the function's own frame, but for what is a variable
        ;; of its own
        (let ((near (min top (+ i 1 (floor (+ (mod (sext 64 (dv-imm x)) g) (max (logandc2 reach +lf-far+) 1) -1) g)))))
          (declare (type (unsigned-byte 32) near))
          (loop for k of-type (unsigned-byte 32) from i below (if (logtest reach +lf-far+) top near)
                do (when (or (< k near) (= (aref *lf-slot* k) 0) (= (aref *lf-slot-read* k) 1)) (dec-lf-set-slot k +lf-slot-memory+)))))))
  nil)

(defun dec-lf-escapes ()
  "the frame's words whose address is used other than to read or write there"
  ;; the words that are read where the function has not written them on every way there: somebody else did
  (dotimes (k +lf-granules+) (setf (aref *lf-slot-read* k) 0))
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op v) (dop entry)) (/= (dv-block v) 0) (> (dv-uses v) 0) (>= (dv-imm v) +lf-var-stack+))
             (setf (aref *lf-slot-read* (logand (- (dv-imm v) +lf-var-stack+) (1- +lf-granules+))) 1)))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (let ((op (dv-op v)))
                 (declare (type (unsigned-byte 8) op))
                 (cond ((= op (dop load)) nil)
                       ((= op (dop store)) (dec-lf-escape (dv-b v) +lf-far+))
                       ((= op (dop call)) (dotimes (k (dec-nargs v)) (dec-lf-escape (dec-arg v k) (dec-lf-reach v k))))
                       (t (dotimes (k (dec-nargs v)) (dec-lf-escape (dec-arg v k) +lf-far+)))))
               (setq v (dv-next v)))))
  nil)

(defun dec-lf-own-p (v var depth)
  "is V, which the register VAR holds, a value the function put there: none that a call left, or that VAR held before?"
  (declare (type (unsigned-byte 32) v var depth))
  (let* ((x (dec-value-of v)) (op (dv-op x)) (r t))
    (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) op))
    (cond ((= x 0) (setq r nil))
          ((or (= op (dop clobber)) (= op (dop undef)) (and (= op (dop entry)) (= (dv-imm x) var))) (setq r nil))
          ((and (= op (dop phi)) (< depth 6))
           (dotimes (k (dv-c x))
             (unless (or (= (dec-value-of (dec-arg x k)) x) (dec-lf-own-p (dec-arg x k) var (1+ depth))) (setq r nil)))))
    r))

(defun dec-lf-fresh-p (v depth)
  "does nothing read V but what asks here, nor any value that V is one of?"
  (declare (type (unsigned-byte 32) v depth))
  ;; what a phi is made of may be read by another phi too, when it goes round a loop
  (let* ((x (dec-value-of v)) (r (and (<= (dv-uses x) (if (= depth 0) 1 2)) (/= (dv-op x) (dop result)))))
    (declare (type (unsigned-byte 32) x))
    (cond ((dec-const-p x) (setq r t))
          ((and r (= (dv-op x) (dop phi)))
           (if (> depth 6)
               (setq r nil)
               (dotimes (k (dv-c x)) (unless (dec-lf-fresh-p (dec-arg x k) (1+ depth)) (setq r nil)))))
          ;; only as wide as its register
          ((and r (or (= (dv-op x) (dop zext)) (= (dv-op x) (dop ftof)))) (setq r (dec-lf-fresh-p (dv-a x) (1+ depth)))))
    r))

(defun dec-lf-gives ()
  "the result registers that hold a value of the function's own wherever it returns; of those, from bit 16, the ones whose
   value nothing else reads: why else would it be there?"
  (let ((r #xF) (fresh #xF) (any nil))
    (declare (type (unsigned-byte 32) r fresh))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (= (db-end b) +dec-end-return+)
               (setq any t)
               (dotimes (k 4)
                 (let ((v (dec-value-of (dec-arg (aref *lf-ret* b) k))))
                   (declare (type (unsigned-byte 32) v))
                   (when (or (not (dec-lf-own-p v (if (< k 2) (aref *lf-int-res* k) (aref *lf-float-res* (- k 2))) 0)) (= (dv-width v) 1)) (setq r (logandc2 r (ash 1 k))))
                   ;; a result that a callee left may only be passed through by chance
                   (unless (dec-lf-fresh-p v 0) (setq fresh (logandc2 fresh (ash 1 k))))))))
    (if any (logior r (ash (logand r fresh) 16)) 0)))

(defun dec-lf-gives-back (f)
  "the result registers that function F gives a result in: bits 0, 1 integer, 2, 3 float"
  (declare (type (unsigned-byte 32) f))
  (let ((used (aref *lf-sig-used* f)) (gives (aref *lf-sig-gives* f)))
    (declare (type (unsigned-byte 32) used gives))
    (cond ((/= used 0) (if (and (logtest used 3) (logtest used 12))
                           ;; both are read: the one that the function has
                           (if (logtest (logand used gives) 12) (logand used 12) (logand used 3))
                           used))
          ((= (aref *lf-sig-called* f) 1) 0)
          ((logtest (ash gives -16) 4) (logand (ash gives -16) 12))
          (t (logand (ash gives -16) 1)))))

(defun dec-lf-returns ()
  "each return's value, in the registers that the function's callers read"
  (let ((how (dec-lf-gives-back *lf-func*)))
    (declare (type (unsigned-byte 32) how))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (= (db-end b) +dec-end-return+)
               (when (/= how 0)
                 (let* ((h (aref *lf-ret* b)) (k (if (logtest how 3) 0 2)) (two (and (= (logand (ash how (- k)) 3) 3) (or (= k 0) (= *lf-fbits* 32))))
                        (x (dec-value-of (dec-arg h k))) (y (dec-value-of (dec-arg h (1+ k)))))
                   (declare (type (unsigned-byte 32) h k x y))
                   (setq *dec-vn-block* b *dec-vn-before* 0)
                   (dec-vn-reset)
                   (setf (db-cond b) (if two
                                         (if (and (= k 0) (= *dec-big-endian* 1)) (dec-mk-concat x y) (dec-mk-concat y x))
                                         x))))
               (dec-unlink (aref *lf-ret* b)))))
  nil)

(defun dec-lf-note (array f bits)
  "BITS more of what is known of function F: 0 its integer arguments, 1 its float ones, 2 its stack's, 3 its results read"
  (declare (type (unsigned-byte 8) array) (type (unsigned-byte 32) f bits))
  (let ((old (case array (0 (aref *lf-sig-int* f)) (1 (aref *lf-sig-float* f)) (2 (aref *lf-sig-stack* f)) (otherwise (aref *lf-sig-used* f)))))
    (declare (type (unsigned-byte 32) old))
    (let ((new (if (= array 2) (max old bits) (logior old bits))))
      (declare (type (unsigned-byte 32) new))
      (when (/= new old)
        (setq *lf-sig-changed* (1+ *lf-sig-changed*))
        (case array (0 (setf (aref *lf-sig-int* f) new)) (1 (setf (aref *lf-sig-float* f) new))
              (2 (setf (aref *lf-sig-stack* f) new)) (otherwise (setf (aref *lf-sig-used* f) new))))))
  nil)

(defun dec-lf-note-entry (var)
  "the function reads what the register or the place on the stack VAR held when it was called"
  (declare (type (unsigned-byte 32) var))
  (dotimes (k *lf-int-args*) (when (= (aref *lf-int-arg* k) var) (dec-lf-note 0 *lf-func* (ash 1 k))))
  (dotimes (k *lf-float-args*) (when (= (aref *lf-float-arg* k) var) (dec-lf-note 1 *lf-func* (ash 1 k))))
  (when (>= var (+ +lf-var-stack+ +lf-below+))
    (let ((at (- (* (- var +lf-var-stack+ +lf-below+) (ash *lf-word* -3)) *lf-args-at*)))
      (declare (type (signed-byte 32) at))
      (when (and (>= at 0) (< at 256)) (dec-lf-note 2 *lf-func* (1+ (floor at (ash *lf-word* -3)))))))
  nil)

(defun dec-lf-note-entries ()
  "what the function's values read of the registers that its convention passes arguments in"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op v) (dop entry)) (/= (dv-block v) 0) (> (dv-uses v) 0)) (dec-lf-note-entry (wrap 32 (dv-imm v)))))
  (dotimes (k *lf-int-args*)
    (let ((x (dec-value-of (aref *lf-home* k))))
      (declare (type (unsigned-byte 32) x))
      (when (and (/= x 0) (= (dv-op x) (dop entry)) (= (dv-imm x) (aref *lf-int-arg* k))) (dec-lf-note 0 *lf-func* (ash 1 k)))))
  nil)

(defun dec-lf-arguments ()
  "the values that the function was called with, as its arguments, in the convention's order"
  (dec-lf-locate (aref *lf-sig-int* *lf-func*) (aref *lf-sig-float* *lf-func*) (aref *lf-sig-stack* *lf-func*))
  (let ((n *lf-locs*) (first (db-first 1)))
    (declare (type (unsigned-byte 32) n first))
    (dotimes (k n)
      (let* ((loc (aref *lf-loc* k)) (two (logtest loc +lf-loc-two+))
             (var (if (logtest loc +lf-loc-stack+)
                      (+ +lf-var-stack+ +lf-below+ (floor (+ *lf-args-at* (* (logand loc #xFFFF) (ash *lf-word* -3))) (ash *lf-word* -3)))
                      (logand loc #xFFFF)))
             (w (dec-lf-var-width var)) (arg (dec-new-value (dop arg) (if two 64 w) 0 0 0 k)))
        (declare (type (unsigned-byte 32) loc var arg) (type (unsigned-byte 8) w))
        (if (= first 0) (dec-append 1 arg) (dec-insert-before first arg))
        (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
              do (when (and (= (dv-op v) (dop entry)) (/= (dv-block v) 0) (= (dv-to v) 0))
                   (cond ((and (not two) (= (dv-imm v) var)) (dec-replace v arg))
                         ((and two (or (= (dv-imm v) var) (= (dv-imm v) (1+ var))))
                          (setq *dec-vn-block* 1 *dec-vn-before* v)
                          (let ((part (dec-mk-bits w arg (if (= (dv-imm v) var) 0 w))))
                            (declare (type (unsigned-byte 32) part))
                            (setq *dec-vn-before* 0)
                            (dec-replace v part)))))))))
  (dec-vn-reset)
  nil)

(defun dec-lf-trim (c)
  "the arguments of the call C of a function that nobody knows: those registers that were set for it"
  (declare (type (unsigned-byte 32) c))
  (let ((n 0) (all (dv-c c)))
    (declare (type (unsigned-byte 32) n all))
    (dotimes (k (min all *lf-int-args*))
      (let ((x (dec-value-of (dec-arg c k))))
        (declare (type (unsigned-byte 32) x))
        (when (or (dec-lf-own-p x (aref *lf-int-arg* k) 0)
                  (and (= (dv-op x) (dop entry)) (= (dv-imm x) (aref *lf-int-arg* k)) (= n k)
                       (logbitp k (aref *lf-sig-int* *lf-func*))))
          (setq n (1+ k)))))
    ;; the floats after them, those that nothing but this call reads; where a convention counts both in one row, a float
    ;; is there only if the first place is not an integer's
    (when (or (= *lf-fbits* 64) (= n 0))
      (loop for k of-type (unsigned-byte 32) from *lf-int-args* below all
            do (let ((x (dec-value-of (dec-arg c k))) (r (aref *lf-float-arg* (- k *lf-int-args*))))
                 (declare (type (unsigned-byte 32) x r))
                 (when (and (/= (dv-op x) (dop undef)) (dec-lf-own-p x r 0) (dec-lf-fresh-p x 0))
                   (dec-set-arg c n x)
                   (incf n)))))
    (setf (dv-c c) n))
  nil)

(defun dec-lf-results ()
  "each call's result: the call itself is its value, as wide as what is read of it"
  ;; what is read of each, in its DV-VAR, which has no other use yet: bits 0, 1 integer, 2, 3 float
  (loop for r of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op r) (dop result)) (/= (dv-block r) 0) (> (dv-uses r) 0))
             (let ((c (dv-a r)) (k (wrap 32 (dv-imm r))))
               (declare (type (unsigned-byte 32) c k))
               (setf (dv-var c) (logior (dv-var c) (ash 1 (if (< k 16) (logand k 1) (+ 2 (logand k 1)))))))))
  (loop for c of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op c) (dop call)) (/= (dv-block c) 0))
             (let* ((to (dec-value-of (dv-a c))) (f (if (= (dv-op to) (dop addr)) (dec-func-at (dv-imm to)) 0)) (read (dv-var c)))
               (declare (type (unsigned-byte 32) to f read))
               (when (/= f 0)
                 (setf (aref *lf-sig-called* f) 1)
                 (dec-lf-note 3 f read))
               (when (and (logtest read 3) (logtest read 12))
                 (setq read (logand read (if (and (/= f 0) (logtest (dec-lf-gives-back f) 12)) 12 3))))
               (setf (dv-var c) read)
               (when (/= read 0)
                 (setf (dv-width c) (cond ((logtest read 3) (if (logtest read 2) (* 2 *lf-word*) *lf-word*))
                                          ((and (logtest read 8) (= *lf-fbits* 32)) 64)
                                          (t *lf-fbits*)))))))
  (loop for r of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op r) (dop result)) (/= (dv-block r) 0) (= (dv-to r) 0))
             (let* ((c (dv-a r)) (read (dv-var c)) (base (if (logtest read 3) 0 16)))
               (declare (type (unsigned-byte 32) c read base))
               (when (and (/= read 0) (or (= (dv-imm r) base) (= (dv-imm r) (1+ base))))
                 (if (> (dv-width c) (dv-width r))
                     (let ((high (eq (= (dv-imm r) base) (and (= base 0) (= *dec-big-endian* 1)))))
                       (setq *dec-vn-block* (dv-block r) *dec-vn-before* r)
                       (dec-vn-reset)
                       (dec-replace r (dec-mk-bits (dv-width r) c (if high (dv-width r) 0)))
                       (setq *dec-vn-before* 0))
                     (dec-replace r c))))))
  (loop for c of-type (unsigned-byte 32) from 1 to (dv-count) do (when (= (dv-op c) (dop call)) (setf (dv-var c) 0)))
  (dec-vn-reset)
  nil)

(defun dec-lf-addresses ()
  "the constants that are addresses of the program, as such; the calls and the data of the program's tables"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (let ((op (dv-op v)))
                 (declare (type (unsigned-byte 8) op))
                 (dotimes (k (dec-nargs v))
                   (let ((x (dec-arg v k)))
                     (declare (type (unsigned-byte 32) x))
                     (when (and (dec-const-p x) (= (dv-width x) *lf-addr-width*) (/= (dv-imm x) 0) (/= (dec-segment-of (dv-imm x)) 0))
                       (setf (dv-op x) (dop addr)))
                     (when (= (dv-op x) (dop addr))
                       (let ((r (dr-alloc)) (at (and (= k 0) (or (= op (dop load)) (= op (dop store))))))
                         (declare (type (unsigned-byte 32) r))
                         (when (/= r 0)
                           (setf (dr-from r) *lf-func* (dr-addr r) (dv-imm x)
                                 (dr-size r) (if at (ash (if (= op (dop load)) (dv-width v) (dv-width (dv-b v))) -3) 0)
                                 (dr-write r) (if (and at (= op (dop store))) 1 0)))))))
                 (when (and (= op (dop call)) (= (dv-op (dv-a v)) (dop addr)))
                   (let ((c (dc-alloc)) (f (dec-func-at (dv-imm (dv-a v)))))
                     (declare (type (unsigned-byte 32) c f))
                     (when (/= c 0) (setf (dc-from c) *lf-func* (dc-to c) f (dc-pc c) (dv-pc v))))))
               (setq v (dv-next v)))))
  nil)

(defun dec-lf-switches ()
  "a switch is on the index of its table, not on the address read there"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (= (db-end b) +dec-end-switch+) (dec-lf-table-load (dec-value-of (db-cond b))))
             (let ((v (dec-value-of (db-cond b))))
               (declare (type (unsigned-byte 32) v))
               (setf (db-cond b) *lf-index*)
               (dec-unlink v))))
  nil)

(defun dec-lf-finish ()
  "the round's blocks as the function: 1 when it is done, 0 when it has to be lifted again, 2 when it is refused"
  (when (or (/= *lf-why* 0) (dec-full-p))
    (when (= *lf-why* 0) (setq *lf-why* +lf-why-full+))
    (return-from dec-lf-finish 2))
  (when (= *lf-again* 1) (return-from dec-lf-finish 0))
  (dec-link-preds)
  (dec-lf-fill-phis)
  (when (= *lf-again* 1) (return-from dec-lf-finish 0))
  (dec-lf-simplify)
  (dec-lf-jumps)
  (when (and (= *lf-again* 1) (= *lf-why* 0)) (return-from dec-lf-finish 0))
  (dec-lf-fill-phis)
  (when (= *lf-again* 1) (return-from dec-lf-finish 0))
  (dec-lf-drop-traps)
  (dec-lf-drop-ways)
  (dec-lf-drop-unreached)
  (dec-lf-simplify)
  (dec-lf-switches)
  (dec-settle)
  (setf (aref *lf-sig-gives* *lf-func*) (dec-lf-gives))
  (dec-lf-returns)
  (dec-settle)
  (dec-lf-escapes)
  (when (= *lf-again* 1) (return-from dec-lf-finish 0))
  (when (or (/= *lf-why* 0) (dec-full-p))
    (when (= *lf-why* 0) (setq *lf-why* +lf-why-full+))
    (return-from dec-lf-finish 2))
  (loop for c of-type (unsigned-byte 32) from 1 to (dv-count)
        do (when (and (= (dv-op c) (dop call)) (/= (dv-block c) 0)
                   (let ((to (dec-value-of (dv-a c)))) (declare (type (unsigned-byte 32) to))
                     (or (/= (dv-op to) (dop addr)) (= (dec-func-at (dv-imm to)) 0))))
             (dec-lf-trim c)))
  (dec-settle)
  (dec-lf-note-entries)
  (dec-lf-results)
  (dec-lf-arguments)
  (dec-lf-simplify)
  (dec-settle)
  (dec-lf-addresses)
  (dec-lf-note-reaches)
  (if (dec-full-p) (progn (setq *lf-why* +lf-why-full+) 2) 1))

;;; ---- finding the functions of a range of code ----------------------------------------------------------------------

(declaim (type (unsigned-byte 64) *lf-sweep-from* *lf-sweep-far* *lf-sweep-lo* *lf-sweep-hi*) (type (unsigned-byte 8) *lf-sweep-open*))
(defparameter *lf-sweep-from* 0 "where the function that the sweep is in starts, 0: in none")
(defparameter *lf-sweep-far* 0 "the farthest address that it goes to")
(defparameter *lf-sweep-lo* 0)
(defparameter *lf-sweep-hi* 0)
(defparameter *lf-sweep-open* 0 "instructions after the last jump that still belong to it")

(defun dec-lf-sweep-begin (lo hi)
  (declare (type (unsigned-byte 64) lo hi))
  (setq *lf-sweep-from* 0 *lf-sweep-far* 0 *lf-sweep-lo* lo *lf-sweep-hi* hi *lf-sweep-open* 0 *lf-start* lo *lf-insns* 0 *lf-bans* 0
        *lf-tabs* 0)
  nil)

(defun dec-lf-sweep-insn (address)
  "before the instruction at ADDRESS, by itself in an empty function"
  (declare (type (unsigned-byte 64) address))
  (when (> (dv-count) 60000) (dec-lf-begin-round))
  (when (or (= (db-count) 0) (> (db-count) 8000)) (dec-lf-begin-round))
  (let ((b (dec-new-block 0)))
    (declare (type (unsigned-byte 32) b))
    (setf (aref *lf-from* b) 0 (aref *lf-last-call* b) 0)
    (dec-lf-start-block b))
  (setq *dec-at-address* address *lf-guard* 0 *lf-depth* 0 *lf-jump* 0 *lf-skip* 0 *lf-linked* 0 *dec-at-pc* 0)
  nil)

(defun dec-lf-sweep-reach (target)
  "the instruction may go to TARGET"
  (declare (type (unsigned-byte 32) target))
  (cond ((dec-const-p target)
         (let ((to (dv-imm target)))
           (declare (type (unsigned-byte 64) to))
           (when (and (> to *lf-sweep-far*) (< to *lf-sweep-hi*) (< (- to *lf-sweep-from*) 262144)) (setq *lf-sweep-far* to))))
        ((= (dv-op target) (dop select)) (dec-lf-sweep-reach (dv-b target)) (dec-lf-sweep-reach (dv-c target))))
  nil)

(defun dec-lf-sweep-step (word)
  "the instruction WORD at *DEC-AT-ADDRESS* is lifted: does a function start or end there?"
  (declare (type (unsigned-byte 64) word))
  (let ((at *dec-at-address*))
    (declare (type (unsigned-byte 64) at))
    (when (= *lf-sweep-from* 0)
      ;; an instruction that is all zeros is what fills the space before the next function
      (if (= word 0) (return-from dec-lf-sweep-step nil) (setq *lf-sweep-from* at *lf-sweep-far* at *lf-sweep-open* 0)))
    (when (and (/= *lf-jump* 0) (= *lf-linked* 0))
      (let ((t0 (if (or (dec-const-p *lf-jump*) (= (dv-op *lf-jump*) (dop select))) *lf-jump* (dec-lf-aligned *lf-jump*))))
        (declare (type (unsigned-byte 32) t0))
        (cond ((and (dec-const-p t0) (or (< (dv-imm t0) *lf-sweep-from*) (>= (dv-imm t0) *lf-sweep-hi*)))
               (when (<= *lf-sweep-far* at) (setq *lf-sweep-open* (1+ *lf-slots*))))
              ((dec-const-p t0)
               (dec-lf-sweep-reach t0)
               (when (<= *lf-sweep-far* at) (setq *lf-sweep-open* (1+ *lf-slots*))))
              ((= (dv-op t0) (dop select)) (dec-lf-sweep-reach t0))
              ((and (or (= (dv-op t0) (dop phi)) (= (dv-op t0) (dop entry))) (= (dv-reg t0) *lf-link*) (<= *lf-sweep-far* at))
               (setq *lf-sweep-open* (1+ *lf-slots*))))))
    (when (> *lf-sweep-open* 0)
      (setq *lf-sweep-open* (1- *lf-sweep-open*))
      (when (= *lf-sweep-open* 0) (dec-lf-sweep-close (+ at *lf-insn-bytes*)))))
  nil)

(defun dec-lf-sweep-close (end)
  (declare (type (unsigned-byte 64) end))
  (when (/= *lf-sweep-from* 0)
    (let ((f (df-alloc)))
      (declare (type (unsigned-byte 32) f))
      (when (/= f 0)
        (setf (df-addr f) *lf-sweep-from* (df-size f) (wrap 32 (- end *lf-sweep-from*)) (df-flags f) 0 (df-name f) 0 (df-score f) 0
              (df-why f) 0 (df-type f) 0 (df-unit f) 0 (df-class f) 0 (df-slot f) 0
              (aref *lf-sig-int* f) 0 (aref *lf-sig-float* f) 0 (aref *lf-sig-stack* f) 0 (aref *lf-sig-used* f) 0
              (aref *lf-sig-gives* f) 0 (aref *lf-sig-called* f) 0)
        (dotimes (k 8) (setf (aref *lf-sig-reach* (+ (* 8 f) k)) 0)))))
  (setq *lf-sweep-from* 0)
  nil)

;;; ---- a lifter ------------------------------------------------------------------------------------------------------

(defmacro define-dec-lifter (prefix &key isa abi assume notes)
  "the header's functions, from ISA's instructions, its DEFCONTROL and the convention ABI"
  (let* ((info (find-isa isa)) (control (core::find-control isa nil)) (files (lf-make-files isa abi))
         (*lf* (list :isa isa :files files :maps (funcall (lf-isel "GUEST-ADDRESS-MAPS") isa) :assume assume :notes notes
                     :delay (or (getf control :delay) 0) :insn-bytes (or (getf control :insn-bytes) (floor (isa-word-bits info) 8))
                     :addr-width (or (getf control :addr-width) (abi abi :word-bits))
                     :control control :exc (core::exct-place (core::find-exceptions isa nil))))
         (gpr (or (find :gpr files :key (lambda (f) (getf f :role))) (error "dec: ~A has no general registers" isa)))
         (units (+ (getf (car (last files)) :base) (* (or (getf (car (last files)) :count) 1) (getf (car (last files)) :per))))
         (saved (append (lf-abi-units files abi (core::abi-callee-saved-numbers abi) :int)
                        (lf-abi-bits files (abi abi :callee-saved-bits))
                        (lf-abi-units files abi (loop for (kind r) in (abi abi :reserved) unless (member kind '(:assembler :scratch))
                                                      append (let ((n (core::abi-reg-number abi r))) (and n (list n))))
                                      :int)
                        (list (+ (getf gpr :base) (core::abi-reg-number abi (abi abi :sp))))))
         (link (let ((l (abi abi :link)))
                 (cond ((null l) nil)
                       ;; a register of its own: the file of its name
                       ((keywordp l) (getf (find (symbol-name l) files :key (lambda (f) (symbol-name (getf f :name))) :test #'string=) :base))
                       (t (+ (getf gpr :base) (core::abi-reg-number abi l))))))
         (ints (lf-abi-units files abi (core::abi-arg-numbers abi :int) :int))
         (floats (lf-abi-units files abi (lf-abi-numbers (core::abi-args abi :float)) :float))
         (int-res (lf-abi-units files abi (core::abi-result-numbers abi :int) :int))
         (float-res (lf-abi-units files abi (lf-abi-numbers (core::abi-results abi :float)) :float))
         (insns (isa-insn-list isa)) (frame (abi abi :frame)) (unified (eq (getf (abi abi :hook-layout) :slots) :unified))
         (why nil))
    (when (> units 1024) (error "dec: ~A has more than 1024 registers" isa))
    (flet ((name (fmt &rest args) (intern (format nil "~A-~?" prefix fmt args)))
           (fill-in (array n list) `(progn ,@(loop for x in list for k from 0 collect `(setf (aref ,array ,k) ,x)) (setq ,n ,(length list)))))
      (let ((codes (mapcar (lambda (i)
                             (multiple-value-bind (code no) (lf-insn-code i)
                               (when no (push (cons (insn-name i) no) why))
                               `(defun ,(name "I~D" (insn-index i)) (word)
                                  (declare (type (unsigned-byte ,(isa-word-bits info)) word) (ignorable word))
                                  ,code
                                  nil)))
                           insns)))
        `(progn
           ,@codes
           (define-decoder ,(name "INDEX") ,isa)
           (defun ,(name "INSN") (word)
             "lift the instruction WORD; 0: it is none of the ISA's"
             (declare (type (unsigned-byte ,(isa-word-bits info)) word))
             (case (,(name "INDEX") word)
               ,@(mapcar (lambda (i) `(,(insn-index i) (,(name "I~D" (insn-index i)) word) 1)) insns)
               (t 0)))
           ;; the instructions that are calls of their name, and what in their descriptions has no operation here
           (defparameter ,(name "*OPAQUE*") ,(length why))
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (defparameter ,(name "*WHY*") ',(mapcar (lambda (w) (format nil "~A: ~{~A~^ ~}" (car w) (cdr w))) (reverse why))))
           (defun ,(name "SETUP") ()
             (dotimes (k 1024) (setf (aref *lf-width* k) 0 (aref *lf-lost* k) 1))
             (setf (aref *lf-width* +lf-var-next+) ,(getf *lf* :addr-width))
             ,@(loop for f in files
                     collect `(dotimes (k ,(* (or (getf f :count) 1) (getf f :per)))
                                (setf (aref *lf-width* (+ ,(getf f :base) k)) ,(getf f :unit))))
             ,@(loop for v in (remove-duplicates saved) collect `(setf (aref *lf-lost* ,v) 0))
             ,(fill-in '*lf-int-arg* '*lf-int-args* ints) ,(fill-in '*lf-float-arg* '*lf-float-args* floats)
             ,(fill-in '*lf-int-res* '*lf-int-ress* int-res) ,(fill-in '*lf-float-res* '*lf-float-ress* float-res)
             (setq *lf-sp* ,(+ (getf gpr :base) (core::abi-reg-number abi (abi abi :sp))) *lf-link* ,(or link 0)
                   *lf-word* ,(getf gpr :unit) *lf-fbits* ,(or (abi abi :float-bits) 64) *lf-unified* ,(if unified 1 0)
                   *lf-args-at* ,(+ (or (getf frame :linkage) 0) (or (getf frame :param-save) 0))
                   *lf-insn-bytes* ,(getf *lf* :insn-bytes) *lf-slots* ,(getf *lf* :delay) *lf-addr-width* ,(getf *lf* :addr-width))
             nil)
           (defun ,(name "STEP") (pc)
             "lift the instruction at byte PC of the function into the current block"
             (declare (type (unsigned-byte 32) pc))
             (dec-lf-at pc)
             (when (= (,(name "INSN") (dec-image-read ,(isa-word-bits info) *dec-at-address*)) 0)
               (when (= *lf-why* 0) (setq *lf-why* +lf-why-decode+)))
             nil)
           (defun ,(name "BLOCK") ()
             "lift the current block to its end"
             (let ((pc *lf-pc*))
               (declare (type (unsigned-byte 32) pc))
               (loop
                 (setq *lf-jump* 0 *lf-skip* 0 *lf-linked* 0)
                 (,(name "STEP") pc)
                 (setq pc (+ pc ,(getf *lf* :insn-bytes)))
                 (when (or (/= *lf-why* 0) (dec-full-p)) (return))
                 (when (or (/= *lf-jump* 0) (/= *lf-skip* 0))
                   (let ((to *lf-jump*) (skip *lf-skip*) (linked *lf-linked*) (at *lf-pc*))
                     (declare (type (unsigned-byte 32) to skip linked at))
                     (when (= to 0) (setq to (dec-k ,(getf *lf* :addr-width) (+ *dec-at-address* ,(* (1+ (getf *lf* :delay)) (getf *lf* :insn-bytes))))))
                     ;; where the instructions after the jump do not run
                     (when (and (/= skip 0) (not (dec-lf-false-p skip)))
                       ;; the two ways first: the opposite of a compare is found among the values of its own block
                       (let ((b *lf-cur*) (run (dec-lf-inner-block)) (off (dec-lf-inner-block))
                             (to-off (dec-lf-known to skip 1)) (to-run (dec-lf-known to skip 0)))
                         (declare (type (unsigned-byte 32) b run off to-off to-run))
                         (setf (db-end b) +dec-end-if+ (db-cond b) skip (db-s0 b) off (db-s1 b) run)
                         (dec-lf-start-block off)
                         (dec-lf-go to-off)
                         (setq to to-run)
                         (dec-lf-start-block run)))
                     ,@(loop for k from 0 below (getf *lf* :delay)
                             collect `(,(name "STEP") (+ pc ,(* k (getf *lf* :insn-bytes)))))
                     (setq pc (+ pc ,(* (getf *lf* :delay) (getf *lf* :insn-bytes))))
                     (setq *lf-pc* at *dec-at-pc* at)
                     (when (= linked 0) (dec-lf-go to) (return))
                     (dec-lf-call to)))
                 (when (dec-lf-leads-p pc) (dec-lf-fall pc) (return))))
             nil)
           (defun ,(name "LIFT") (f)
             "function F in the tables -> 1, or 0: refused, DF-WHY says why"
             (declare (type (unsigned-byte 32) f))
             (dec-lf-begin f)
             (let ((done 0))
               (declare (type (unsigned-byte 8) done))
               (dotimes (round 64)
                 (when (or (/= done 0) (/= *lf-why* 0)) (return))
                 (dec-lf-begin-round)
                 (loop (when (= (dec-lf-take) 0) (return)) (,(name "BLOCK")))
                 (setq done (dec-lf-finish)))
               (when (and (= done 0) (= *lf-why* 0)) (setq *lf-why* +lf-why-rounds+))
               (setf (df-why f) *lf-why*)
               (if (= *lf-why* 0) 1 0)))
           (defun ,(name "SWEEP") (lo hi)
             "the functions of the code from LO to HI, in the program's table"
             (declare (type (unsigned-byte 64) lo hi))
             (dec-lf-sweep-begin lo hi)
             (dec-lf-begin-round)
             (let ((at lo))
               (declare (type (unsigned-byte 64) at))
               (loop
                 (when (>= at hi) (return))
                 (dec-lf-sweep-insn at)
                 (let ((word (dec-image-read ,(isa-word-bits info) at)))
                   (declare (type (unsigned-byte ,(isa-word-bits info)) word))
                   (,(name "INSN") word)
                   (dec-lf-sweep-step word))
                 (setq at (+ at ,(getf *lf* :insn-bytes)))))
             (dec-lf-sweep-close hi)
             nil))))))
