;;;; defcil.lisp - DEFCIL: stack-slot bindings, trap wrappers, and 48-bit little-endian encodings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defcil MNEMONIC (POPPED...) OPTION... FORM...): the meaning, with the popped slots bound and the last form's
;;;; value pushed as the table (optab.lisp) says. Options:
;;;;   (:trap (TEST KIND)...)  tests in order, each raising KIND; nothing is written then
;;;;   (:i4 FORM...)           the meaning where the operands are 32-bit integers; without it the 64-bit one holds
;;;;                           for them too, because a slot keeps an int32 sign-extended
;;;;   (:r FORM...)            the meaning on two F values of the format FMT; without it F operands are illegal
;;;;   (:raw)                  the body is a call that moves the stack pointer and writes the kinds itself
;;;; :i4 and :r bodies may begin with a (:trap ...) of their own.

(in-package :isa.cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cil-defined* nil "Mnemonics registered via DEFCIL")
  (defvar *cil-sets* nil "(mnemonic :i4 :r): the typed meanings that a DEFCIL gives beside the 64-bit one")
  (defvar *cil-raw* nil "Mnemonics whose body keeps the stack pointer and the kinds itself")

  (defun cil-word-operands (o)
    "Operands fitting inside the 48-bit fetch container (omits 64-bit inline immediates)."
    (let ((bits (if (cil-op-prefix o) 16 8))
          (out nil))
      (dolist (f (cil-op-operands o) (nreverse out))
        (let ((w (second f)))
          (when (<= (+ bits w) 48)
            (push f out)
            (incf bits w))))))

  (defun cil-encoding (o)
    "MSB-to-LSB 48-bit DEFINSN pattern for little-endian byte stream O."
    (let ((low (list (format nil "~8,'0B" (or (cil-op-prefix o) (cil-op-opcode o)))))
          (bits (if (cil-op-prefix o) 16 8)))
      (when (cil-op-prefix o)
        (push (format nil "~8,'0B" (cil-op-opcode o)) low))
      (dolist (f (cil-word-operands o))
        (push (format nil "~(~A~):~D" (first f) (second f)) low)
        (incf bits (second f)))
      (when (< bits 48)
        (push (make-string (- 48 bits) :initial-element #\-) low))
      (format nil "~{~A~^ ~}" low)))

  (defun cil-entry-models (features)
    (remove-if-not (lambda (m) (every (lambda (f) (cil-model-has m f)) features)) (cil-models)))

  (defun cil-pop-bindings (names pops width)
    (unless (= (length names) (length pops))
      (error "DEFCIL: ~D names for pops ~S" (length names) pops))
    (let ((at (- (length pops))))
      (loop for n in names for i from at
            collect `(,n ,(if (= width 64) `(stack-u64 ,i) `(wrap ,width (stack-u64 ,i)))))))

  (defun cil-push-form (pops pushes body)
    (let* ((p (length pops))
           (last-form (car (last body))))
      (cond
        ((null pushes) `(progn ,@body (move-sp ,(- p))))
        ((and (consp last-form) (eq (car last-form) 'push-slots))
         (let* ((vals (cdr last-form))
                (gs (loop for v in vals collect (gensym "S"))))
           (unless (= (length vals) (length pushes))
             (error "DEFCIL: push-slots of ~D values for pushes ~S" (length vals) pushes))
           `(progn ,@(butlast body)
                   (let ,(mapcar #'list gs vals)
                     ,@(loop for g in gs for i from (- p) collect `(set-stack-u64 ,i ,g))
                     (move-sp ,(- (length vals) p))))))
        ((= (length pushes) 1)
         (let ((r (gensym "R")))
           `(let ((,r (progn ,@body)))
              (set-stack-u64 ,(- p) ,r)
              (move-sp ,(- 1 p)))))
        (t (error "DEFCIL: multiple pushes ~S require push-slots" pushes)))))

  (defun cil-trap-form (traps effects)
    (if (null traps)
        effects
        (destructuring-bind (test kind &rest args) (first traps)
          `(if ,test (raise ,kind ,@args) ,(cil-trap-form (rest traps) effects)))))

  (defun cil-body-form (o names traps body &optional (width 64))
    "BODY with its operands bound (their low WIDTH bits) and its value pushed, under TRAPS"
    (let ((pops (cil-op-pops o))
          (pushes (cil-op-pushes o)))
      (cond
        ((member (cil-op-mnemonic o) *cil-raw*)
         (when (or names traps) (error "DEFCIL ~A: a :raw body binds no operands" (cil-op-mnemonic o)))
         `(progn ,@body))
        ((eq pops :var)
         (when names (error "DEFCIL ~A: :var pops cannot bind names" (cil-op-mnemonic o)))
         (cil-trap-form traps `(progn ,@body)))
        ((eq pushes :var)
         `(let* ,(cil-pop-bindings names pops width)
            (declare (ignorable ,@names))
            ,(cil-trap-form traps `(progn ,@body))))
        (t
         `(let* ,(cil-pop-bindings names pops width)
            (declare (ignorable ,@names))
            ,(cil-trap-form traps (cil-push-form pops pushes body))))))))

(defmacro stack-u64 (k) `(reg slot (wrap 16 (+ (reg sp) ,k))))
(defmacro set-stack-u64 (k v) `(set-reg slot (wrap 16 (+ (reg sp) ,k)) (wrap 64 ,v)))
(defmacro move-sp (d) (if (eql d 0) nil `(set-reg sp (wrap 16 (+ (reg sp) ,d)))))
(defmacro local (n) `(reg slot (wrap 16 (+ (reg lp) ,n))))
(defmacro set-local (n v) `(set-reg slot (wrap 16 (+ (reg lp) ,n)) (wrap 64 ,v)))
(defmacro arg (n) `(reg slot (wrap 16 (+ (reg ap) ,n))))
(defmacro set-arg (n v) `(set-reg slot (wrap 16 (+ (reg ap) ,n)) (wrap 64 ,v)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-insn-form (isa o names traps body width)
    `(definsn ,isa ,(cil-op-name o) ,(cil-encoding o)
       (:asm ,(string-downcase (symbol-name (cil-op-mnemonic o)))
             ,@(mapcar #'first (cil-word-operands o)))
       (:doc ,(format nil "~(~A~) [ECMA-335 III]" (cil-op-mnemonic o)))
       ,(cil-body-form o names traps body width)))

  (defun cil-typed-form (set o names body)
    "the DEFINSN of O's meaning BODY in the set of typed meanings SET (:i4, :r4 or :r8)"
    (let* ((fmt (ecase set (:i4 nil) (:r4 :f32) (:r8 :f64)))
           (body (if fmt (subst fmt 'fmt body) body))
           (traps (and (consp (first body)) (eq (car (first body)) :trap) (cdr (pop body)))))
      (cil-insn-form (cdr (assoc set *cil-set-isas*)) o names traps body (if (eq set :r4) 32 64))))

  (defun cil-note (mnemonic sets raw)
    (pushnew mnemonic *cil-defined*)
    (when sets (setq *cil-sets* (cons (cons mnemonic sets) (remove mnemonic *cil-sets* :key #'car))))
    (when raw (pushnew mnemonic *cil-raw*))))

(defmacro defcil (mnemonic names &rest options-and-body)
  (let ((traps nil) (features nil) (i4 nil) (r nil) (raw nil) (body options-and-body))
    (loop while (and (consp (car body)) (keywordp (caar body)))
          do (let ((opt (pop body)))
               (ecase (car opt)
                 (:trap (setq traps (append traps (cdr opt))))
                 (:i4 (setq i4 (cdr opt)))
                 (:r (setq r (cdr opt)))
                 (:raw (setq raw t))
                 (:feature (setq features (append features (cdr opt)))))))
    (let* ((o (cil-op mnemonic))
           (m (cil-op-mnemonic o))
           (sets (append (when i4 '(:i4)) (when r '(:r)))))
      (cil-note m sets raw)
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (cil-note ',m ',sets ',raw))
         ,@(loop for model in (cil-entry-models features)
                 collect (cil-insn-form (cil-model-isa model) o names traps body 64))
         ,@(when i4 (list (cil-typed-form :i4 o names i4)))
         ,@(when r (list (cil-typed-form :r4 o names r) (cil-typed-form :r8 o names r)))
         ',mnemonic))))

(defmacro defcil-n (pattern values var names &rest options-and-body)
  `(progn
     ,@(loop for v in values
             collect `(defcil ,(intern (format nil pattern v) :isa.cil) ,names
                        ,@(subst v var options-and-body)))))

;;; ---- the kind of each slot ----------------------------------------------------------------------
;;; The step (exec.lisp) asks, before an instruction runs, which meaning its operands' kinds choose and which kind
;;; its result has. Both follow from the table's stack effects and from the meanings DEFCIL gave, so that no body
;;; says them: the verifier's rules of ECMA-335 III.1.5 (tables 2 to 8) and III.1.8.1.2.

(defconstant +p-none+   #xFF  "the instruction's result, if any, has its kind already")
(defconstant +p-set+    8     "bits 8-9: 0 the model's own meanings, 1 CIL-I4, 2 CIL-R4, 3 CIL-R8")
(defconstant +p-done+   #x400 "the instruction is done (or raised): its body does not run")
(defconstant +p-copy+   #x800 "the result is a struct that the slot below holds too: it gets a box of its own")
(defconstant +p-prefix+ #x1000 "a prefix: those read before it stay in effect")

(defconstant +by-operands+ #xFE "CIL-PICK's KIND: the result's kind follows from the operands'")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-slot-index-form (o)
    "the index that the ldarg, starg, ldloc or stloc O names, an operand of INSN or the mnemonic's last digit"
    (let ((f (first (cil-op-operands o))) (name (symbol-name (cil-op-mnemonic o))))
      (if f
          `(ldb (byte ,(second f) ,(if (cil-op-prefix o) 16 8)) insn)
          (digit-char-p (char name (1- (length name)))))))

  (defun cil-row-action (o)
    "the form that prepares the instruction O (CPU and INSN in scope): a word of +P-*+"
    (let* ((m (cil-op-mnemonic o)) (name (symbol-name m))
           (pops (cil-op-pops o)) (pushes (cil-op-pushes o))
           (sets (cdr (assoc m *cil-sets*)))
           (base (subseq name 0 (min 5 (length name))))
           (result (and (consp pushes) (car pushes)))
           (kind (ecase result
                   ((nil) '+p-none+) (:s '+by-operands+)
                   (:i '+k-i4+) (:i8 '+k-i8+) (:n '+k-i+) (:r4 '+k-r4+) (:r8 '+k-r8+) (:ref '+k-ref+) (:ptr '+k-byref+))))
      (cond ((char= (char name (1- (length name))) #\.) '(logior +p-prefix+ +p-none+))
            ((member m *cil-raw*) '+p-none+)
            ((and (string= base "LDARG") (equal pushes '(:s))) `(cil-read-slot cpu (wrap 16 (+ (cil-ap cpu) ,(cil-slot-index-form o)))))
            ((and (string= base "LDLOC") (equal pushes '(:s))) `(cil-read-slot cpu (wrap 16 (+ (cil-lp cpu) ,(cil-slot-index-form o)))))
            ((string= base "STARG") `(cil-write-slot cpu (wrap 16 (+ (cil-ap cpu) ,(cil-slot-index-form o)))))
            ((string= base "STLOC") `(cil-write-slot cpu (wrap 16 (+ (cil-lp cpu) ,(cil-slot-index-form o)))))
            ((equal pushes '(:s :s)) '(cil-dup-slot cpu))
            ((or sets (eq result :s))
             `(cil-pick cpu ,(cond ((null (cdr pops)) 1) ((eq (second pops) :i) 3) (t 2))
                        ,(if (member :i4 sets) 1 0) ,(if (member :r sets) 1 0) ,kind))
            ((and (consp pops) (eq (car (last pops)) :r4)) '(cil-coerce-top cpu +k-r4+))
            ((and (consp pops) (eq (car (last pops)) :r8)) '(cil-coerce-top cpu +k-r8+))
            (t kind)))))

(defmacro define-cil-prepare ()
  "CIL-PREPARE, from the table's rows: those with the same action share a clause"
  (flet ((clauses (prefix)
           (let ((groups nil))
             (dolist (o (cil-optab) (reverse groups))
               (when (eql (cil-op-prefix o) prefix)
                 (let* ((a (cil-row-action o)) (g (assoc a groups :test #'equal)))
                   (if g (push (cil-op-opcode o) (cdr g)) (push (list a (cil-op-opcode o)) groups))))))))
    `(defun cil-prepare (cpu insn)
       "the kinds' part of the instruction INSN, before its body: a word of +P-*+"
       (declare (type cil cpu) (type (unsigned-byte 48) insn))
       (case (ldb (byte 8 0) insn)
         (#xFE (case (ldb (byte 8 8) insn)
                 ,@(loop for (a . ops) in (clauses #xFE) collect `(,ops ,a))
                 (otherwise +p-none+)))
         ,@(loop for (a . ops) in (clauses nil) collect `(,ops ,a))
         (otherwise +p-none+)))))
