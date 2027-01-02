;;;; winpass.lisp - a function's known constants, and the windows of window.lisp put where they hold.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; REC-AOT-WINDOWS runs on each function as cbcaot begins its frame (aot.lisp, aot-frame-begin), before the registers are
;;;; planned. aotopt works on a segment, and fpreg.lisp folds a constant its block loads; a constant loaded in another block
;;;; stayed in a register (or in the context) for each reader. Three steps:
;;;;
;;;;   1. what each block knows at its start: a register is known where every way there leaves the same constant in it. An
;;;;      optimistic data flow over the function, over what the description says each instruction reads, writes and where it
;;;;      goes on (AOT-VN-, AOT-LV-). A function's first block and one entered from elsewhere (an address the code or the data
;;;;      holds, a jump of another function) know nothing; past a call only what the convention's callee keeps is known;
;;;;   2. each block again, with what it knows: a value of known operands becomes a li of it, worked out by its description
;;;;      (AOT-WIN-VALUE); an operation or a store with one known operand becomes its window, where the host's proved plan for
;;;;      the window costs no more than the instruction's own (WIN-WORTH). A constant the block itself loads is left to
;;;;      fpreg.lisp, whose fusions start from the li. A load or a store at a known address, or at a register scaled plus a
;;;;      constant (WIN-NOTE), becomes its window whoever loaded the constant;
;;;;   3. a value no path reads now is dropped, as aotopt drops one.
;;;;
;;;; It is sound because each word is rewritten as another of the same meaning in the state the block is entered in, and the
;;;; liveness is worked out again on the words as they are. The runtime interprets the image's own words, which are as they
;;;; were (aot.lisp, "a block's words simplified"). The words of a loop idiom.lisp takes whole are not touched.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *win-operators* '(+ - * logand logior logxor lognot ash wrap sext if = /= < <= > >= and or not)
    "the operators of a value AOT-WIN-VALUE works out")

  (defun win-integer-p (x)
    (or (atom x) (eq (car x) :reg)
        (and (member (car x) *win-operators*) (every #'win-integer-p (cdr x)))))

  (defun win-fpreg-p ()
    "has this host's translator fpreg.lisp and the loop idioms (CB_HAS_OPT in CMakeLists.txt)? Else this pass folds the
     constants a block loads too, and cmpbr.lisp writes a comparison's window with its branch"
    (or (aot-host-is :x86-64) (aot-host-is :a64) (aot-host-is :rv64)))

  (defun win-entry (name)
    "the place + 1 of instruction NAME in AOT-VN-TABLE's entries, its number there"
    (let ((p (position name (first (aot-vn-table)) :key (lambda (e) (insn-name (first e))))))
      (if p (1+ p) (error "winpass: aotopt does not model ~A" name))))

  (defun win-cost (name)
    "the cost of instruction NAME's plans on the host, the dearest variant's; nil where it has none"
    (let ((vs (remove-if-not #'consp (cdr (assoc name (rec-host-tilings 'isa.cbc::cbc 'isa.cbc::cbc))))))
      (and vs (integerp (first (first vs))) (reduce #'max (mapcar #'first vs)))))

  (defun win-compare-p (base)
    "is BASE a comparison (its value 1 or 0 by a test)?"
    (let ((x (isa.cbc::window-value (find-insn 'isa.cbc::cbc base)))) (and (consp x) (eq (car x) 'if))))

  (defun win-a64-kind (base operand)
    "on AArch64, the fpreg.lisp emitter category for window (BASE, OPERAND):
     1 = 32/64-bit ALU or shift with const second operand (-kb),
     2 = sub32/sub64 with const first operand (-ka, for 0 - r),
     3 = st{8,16,32,64} with const value (-kv, for storing 0),
     0 = none"
    (cond
      ((and (eq operand 'isa.cbc::rb)
            (member base '(isa.cbc::add32 isa.cbc::add64 isa.cbc::sub32 isa.cbc::sub64
                           isa.cbc::mul32 isa.cbc::mul64
                           isa.cbc::and32 isa.cbc::and64 isa.cbc::or32 isa.cbc::or64
                           isa.cbc::xor32 isa.cbc::xor64
                           isa.cbc::shl32 isa.cbc::shl64 isa.cbc::shru32 isa.cbc::shru64
                           isa.cbc::shrs32 isa.cbc::shrs64)))
       1)
      ((and (eq operand 'isa.cbc::ra)
            (member base '(isa.cbc::sub32 isa.cbc::sub64)))
       2)
      ((and (eq operand 'isa.cbc::rb)
            (member base '(isa.cbc::st8 isa.cbc::st16 isa.cbc::st32 isa.cbc::st64)))
       3)
      (t 0)))

  (defun win-worth (w)
    "whether window W, (NAME BASE OPERAND), is worth its word on this host: T where its plan is no dearer than BASE's, which
     has the constant in a register; :BRANCH where it is dearer but a comparison's, which its branch takes with it
     (REC-AOT-WIN-OWN); nil. On AArch64, fpreg.lisp emits direct immediate forms for comparisons, ALU/shifts, neg, and zero stores."
    (destructuring-bind (name base operand &rest field) w
      (declare (ignore field))
      (let ((c (win-cost name)) (b (win-cost base)) (compare (win-compare-p base)))
        (cond ((or (null c) (null b)) nil)
              ((aot-host-is :a64)
               (cond (compare t)
                     ((/= (win-a64-kind base operand) 0) t)
                     ((<= c b) t)
                     (t nil)))
              ((and compare (aot-host-is :rv64)) nil)    ; its branch compares registers alone
              ((<= c b) t)
              (compare :branch)))))

  (defun win-operand-width (base operand)
    "the low bits of register OPERAND that instruction BASE reads: W where each read is under a wrap or a sign extension
     of W bits or fewer, else 64"
    (let ((reg `(isa.cbc::reg isa.cbc::gpr ,operand)))
      (labels ((width (x w) (cond ((equal x reg) w)
                                  ((atom x) 0)
                                  (t (let ((w (if (and (member (car x) '(wrap sext)) (integerp (second x))) (min 64 (second x)) 64)))
                                       (reduce #'max (mapcar (lambda (y) (width y w)) (cdr x)) :initial-value 0))))))
        (width (isa.cbc::window-open (first (insn-body (find-insn 'isa.cbc::cbc base)))) 64))))

  (defun win-source (insn reading kind)
    "the places of the sources of value INSN (READING, AOT-VN-READING's) that it is, with every other thing it reads held:
     KIND :sum, itself plus what the value is with a 0 there; :product, itself times what the value is with a 1 there. Each
     is proved for every value of the registers and the immediate (isel's PROVE-SAME), modulo 2^64"
    (let* ((x (fifth reading)) (isa (insn-isa insn)) (regs (third reading)) (imm (fourth reading))
           (samples '(0 1 3 8 63 200 #x8000 #x80000000 #x9ABCDEF0 #xFFFFFFFFFFFFFFF8)))
      (labels ((number (e) (sublis (append (loop for f in regs for v in '(a b) collect (cons (list :reg f) v))
                                           (and imm (list (cons imm 'i))))
                                   e :test #'equal))
               ;; what differs on a sample is not worth a proof
               (agree (y) (let ((fn (eval `(function (lambda (a b i) (declare (ignorable a b i))
                                                       (= (wrap 64 ,(number x)) ,(number y)))))))
                            (every (lambda (a) (every (lambda (b) (every (lambda (i) (funcall fn a b i))
                                                                         (if imm '(0 5 #xFFF8) '(0))))
                                                      (if (cdr regs) samples '(0))))
                                   samples))))
        (loop for f in regs for j from 0
              for with = (subst (if (eq kind :sum) 0 1) (list :reg f) x :test #'equal)
              for y = `(wrap 64 (,(if (eq kind :sum) '+ '*) (:reg ,f) ,with))
              when (and (agree y)
                        (eq (first (isel::prove-same x y :fields (isel::guest-field-widths isa insn)
                                                         :slots (isel::guest-slots isa) :isa isa :reg-width 64))
                            :proved))
                collect j))))

  (defvar *win-list* nil "WIN-LIST's answer, once made")
  (defun win-list ()
    "the windows worth their word here, each its number's place + 1"
    (or *win-list* (setq *win-list* (or (remove-if-not #'win-worth isa.cbc::*cbc-windows*) (list nil)))))

  (defun win-describe ()
    "each window of window.lisp, a line each: its cost here against that of the instruction it is made from"
    (dolist (w isa.cbc::*cbc-windows*)
      (format t "~(~A~): ~A, ~(~A~) ~A: ~A~%" (first w) (or (win-cost (first w)) "no plan") (second w)
              (or (win-cost (second w)) "no plan") (ecase (win-worth w) ((t) "taken") (:branch "taken with its branch") ((nil) "left"))))))

;; the view of the pass, as functions made from the description: K an instruction's number (AOT-VN-INSN), J a source's place
;; (AOT-VN-SRC), W a word, N a window's number (WIN-LIST's, from 1)
(defmacro define-aot-win ()
  (let* ((entries (first (aot-vn-table))) (ws (remove nil (win-list)))
         (vals (loop for e in entries for k from 1
                     when (and (eq (first (second e)) :value) (<= (length (third (second e))) 2)
                               (null (sixth (second e))) (win-integer-p (fifth (second e))))
                       collect (cons k e)))
         ;; the loads and stores with an address window here, each its number, instruction, reading and windows' numbers
         (accesses (loop for base in (remove-duplicates (loop for w in ws when (keywordp (third w)) collect (second w)))
                         for k = (win-entry base) for e = (nth (1- k) entries)
                         collect (list k (first e) (second e)
                                       (loop for op in '(:ak :ax :av)
                                             collect (or (loop for w in ws for n from 1
                                                               when (and (eq (second w) base) (eq (third w) op)) return n)
                                                         0)))))
         (li (or (find-if (lambda (v) (null (third (second (cdr v))))) vals)
                 (error "winpass: the bitcode has no instruction that loads a constant"))))
    (labels ((field (i name) (find name (insn-fields i) :key #'first))
             (get (i name w) (let ((f (field i name))) `(ldb (byte ,(third f) ,(second f)) ,w)))
             (put (i name v) (let ((f (field i name))) `(ash (ldb (byte ,(third f) 0) ,v) ,(second f)))))
      `(progn
         (defun aot-win-value-p (k) "1 when AOT-WIN-VALUE works out a value of instruction K" (declare (type u32 k))
           (case k (,(mapcar #'car vals) 1) (t 0)))
         (defun aot-win-value (k w a b)
           "the value of word W, instruction K, its sources' values A and B in AOT-VN-SRC's order"
           (declare (type u32 k) (type u64 w a b) (ignorable w a b))
           (case k
             ,@(loop for (k insn reading) in (mapcar (lambda (v) (list (first v) (first (cdr v)) (second (cdr v)))) vals)
                     collect `(,k (wrap 64 ,(sublis (append (loop for f in (third reading) for v in '(a b)
                                                                  collect (cons (list :reg f) v))
                                                            (when (fourth reading)
                                                              (list (cons (fourth reading) (get insn (fourth reading) 'w)))))
                                                    (fifth reading) :test #'equal))))
             (t 0)))
         (defun aot-win-li (rd v)
           ,(format nil "the word that loads V into register RD (~(~A~)), or 0 where it cannot hold V" (insn-name (cadr li)))
           (declare (type u64 rd v))
           (let ((w (logior ,(insn-match (cadr li)) ,(put (cadr li) (second (third li)) 'rd)
                            ,(put (cadr li) (fourth (third li)) 'v))))
             (declare (type u64 w))
             (if (= (aot-win-value ,(car li) w 0 0) v) w 0)))
         (defun aot-win-li-p (k) "1 when K loads a constant" (declare (type u32 k)) (if (= k ,(car li)) 1 0))
         (defun aot-win-of (k j q)
           "the window of instruction K with source J a constant, 0 none: with a narrow constant, signed (Q 0) or not (1), or
            with one of 32 bits (2)"
           (declare (type u32 k j q) (ignorable j q))
           (case k
             ,@(loop for base in (remove-duplicates (mapcar #'second (remove-if #'keywordp ws :key #'third)))
                     collect `(,(win-entry base)
                               (case (+ (* 4 j) q)
                                 ,@(loop for w in ws for n from 1
                                         when (and (eq (second w) base) (not (keywordp (third w))))
                                           collect `(,(+ (* 4 (position (third w) (third (second (nth (1- (win-entry base)) entries)))))
                                                         (case (first (fourth w)) (:s 0) (:u 1) (t 2)))
                                                     ,n))
                                 (t 0))))
             (t 0)))
         (defun aot-win-branch-only (n) "1 for a window worth its word with its branch only" (declare (type u32 n))
           ,(let ((ns (loop for w in ws for n from 1 when (eq (win-worth w) :branch) collect n)))
              (if ns `(case n (,ns 1) (t 0)) '(progn n 0))))
         (defun aot-win-source (k kind)
           "a bit for each source J that instruction K's value is a sum of (KIND 0) or a product of (1) (WIN-SOURCE)"
           (declare (type u32 k) (type u8 kind))
           (let ((v (case k
                      ,@(loop for (k insn reading) in (mapcar (lambda (v) (list (first v) (first (cdr v)) (second (cdr v)))) vals)
                              for m = (loop for kind in '(:sum :product) for at in '(0 2)
                                            sum (ash (loop for j in (win-source insn reading kind) sum (ash 1 j)) at))
                              unless (= m 0) collect `(,k ,m))
                      (t 0))))
             (declare (type u8 v))
             (ldb (byte 2 0) (ash v (* -2 kind)))))
         (defun aot-win-access (k op)
           "the window of load or store K at a known address (OP 0), at a scaled register plus a constant (1), or of a store of
            a constant at a known address (2); 0 none"
           (declare (type u32 k) (type u8 op))
           (case k ,@(loop for (k nil nil ns) in accesses collect `(,k (case op (0 ,(first ns)) (1 ,(second ns)) (t ,(third ns))))) (t 0)))
         (defun aot-win-address (k w a)
           "the address of load or store W, instruction K, whose address register holds A"
           (declare (type u32 k) (type u64 w a) (ignorable w a))
           (case k
             ,@(loop for (k insn reading) in accesses
                     for load = (eq (first reading) :value)
                     for address = (if load (third (sixth reading)) (fifth reading))
                     collect `(,k (wrap 64 ,(subst (get insn (fourth reading) 'w) (fourth reading)
                                                   (subst 'a (list :reg (first (third reading))) address :test #'equal)))))
             (t 0)))
         (defun aot-win-word (n w v &optional (x 0) (s 0))
           "window N of word W with the constant V (an access's: at V, or at X * 2^S + V; or a store's of X at V), or 0 where
            the window cannot hold V, or X"
           (declare (type u32 n) (type u64 w v x s))
           (let ((made (case n
                      ,@(loop for (name base operand) in ws for n from 1
                              collect (let* ((i (find-insn 'isa.cbc::cbc name)) (b (find-insn 'isa.cbc::cbc base))
                                             (other (if (and (eq operand 'isa.cbc::ra) (field b 'isa.cbc::rb))
                                                        'isa.cbc::rb 'isa.cbc::ra)))
                                        `(,n (logior ,(insn-match i) ,(put i 'isa.cbc::k 'v)
                                                     ,@(loop for (f) in (insn-fields i)
                                                             unless (eq f 'isa.cbc::k)
                                                               collect (put i f
                                                                            (cond ((eq f 'isa.cbc::s) 's)
                                                                                  ((eq f 'isa.cbc::v) 'x)
                                                                                  ((and (keywordp operand) (eq f 'isa.cbc::ra)) 'x)
                                                                                  ((eq f 'isa.cbc::ra) (get b other 'w))
                                                                                  (t (get b f 'w)))))))))
                      (t 0))))
             (declare (type u64 made))
             ;; the constant's bits that the instruction reads are what the window's field gives
             (let ((vw (case n ,@(loop for (nil base operand) in ws for n from 1
                                       for bits = (if (keywordp operand) 64 (win-operand-width base operand))
                                       unless (= bits 64) collect `(,n ,bits))
                         (t 64)))
                   (xw (case n ,@(loop for (nil base operand) in ws for n from 1
                                       when (eq operand :av) collect `(,n ,(win-operand-width base 'isa.cbc::rb)))
                         (t 0))))
               (declare (type u32 vw xw))
               (if (and (= (logand (logxor (case n ,@(loop for (nil nil nil field) in ws for n from 1
                                                           for bits = `(ldb (byte ,(second field) 0) v)
                                                           when field
                                                             collect `(,n ,(if (eq (first field) :s)
                                                                               `(wrap 64 (sext ,(second field) ,bits))
                                                                               bits)))
                                             (t (wrap 64 (sext 32 (ldb (byte 32 0) v)))))
                                           v)
                                   (win-low-bits vw))
                           0)
                        (= (logand (logxor (wrap 64 (sext 24 (ldb (byte 24 0) x))) x) (win-low-bits xw)) 0))
                   made 0))))
         (defun aot-win-nreg (w)
           "how many register operands window W reads; 0 no window" (declare (type u64 w))
           (case (ldb (byte 8 56) w)
             ,@(loop for (name) in ws for i = (find-insn 'isa.cbc::cbc name)
                     collect `(,(ldb (byte 8 56) (insn-match i))
                               ,(count-if (lambda (f) (member (first f) '(isa.cbc::ra isa.cbc::rb))) (insn-fields i))))
             (t 0)))
         (defun aot-win-compare (w)
           "a window of a comparison as its instruction (its constant's operand 0) with bit 0 set where the constant is
            the first operand, else 0"
           (declare (type u64 w))
           (case (ldb (byte 8 56) w)
             ,@(loop for (name base operand) in ws
                     when (win-compare-p base)
                       collect (let ((i (find-insn 'isa.cbc::cbc name)) (b (find-insn 'isa.cbc::cbc base)))
                                 `(,(ldb (byte 8 56) (insn-match i))
                                   (logior ,(insn-match b) ,(if (eq operand 'isa.cbc::ra) 1 0)
                                           ,(put b 'isa.cbc::rd (get i 'isa.cbc::rd 'w))
                                           ,(put b 'isa.cbc::ra (get i 'isa.cbc::ra 'w))))))
             (t 0)))
         (defun aot-win-constant (w)
           "the constant of W, a comparison's window, as 32 bits that a sign extension makes it of"
           (declare (type u64 w))
           (case (ldb (byte 8 56) w)
             ,@(loop for (name base nil field) in ws
                     when (and (win-compare-p base) (eq (first field) :s))
                       collect `(,(ldb (byte 8 56) (insn-match (find-insn 'isa.cbc::cbc name)))
                                 (wrap 32 (sext ,(second field) (ldb (byte ,(second field) 0) w)))))
             (t (ldb (byte 32 0) w))))
         (defun aot-win-a64-ok-p (n v)
           "on AArch64, true when constant V encodes cheaply for window N (so expensive constants stay hoisted); else T"
           (declare (type u32 n) (type u64 v) (ignorable n v))
           ,(if (aot-host-is :a64)
                `(case n
                   ,@(loop for (nil base operand) in ws for n from 1
                           for b = (find-insn 'isa.cbc::cbc base)
                           for bop = (ldb (byte 8 56) (insn-match b))
                           for bwc = (ldb (byte 4 52) (insn-match b))
                           for kind = (win-a64-kind base operand)
                           when (or (win-compare-p base) (/= kind 0))
                             collect `(,n ,(cond
                                             ((or (win-compare-p base) (= kind 1))
                                              `(fp-a64-imm-cheap-p ,bop ,bwc v))
                                             ((= bwc 3) `(= v 0))
                                             (t `(= (logand v #xFFFFFFFF) 0)))))
                   (t t))
                t))
         (defun aot-win-a64-alu (w)
           "on AArch64, packed (kind<<16 | wc<<8 | base-op) for an immediate ALU/shift/neg/st0 window word W, else 0"
           (declare (type u64 w) (ignorable w))
           ,(if (aot-host-is :a64)
                `(case (ldb (byte 8 56) w)
                   ,@(loop for (name base operand) in ws
                           for kind = (win-a64-kind base operand)
                           when (/= kind 0)
                             collect (let* ((i (find-insn 'isa.cbc::cbc name))
                                            (b (find-insn 'isa.cbc::cbc base))
                                            (bop (ldb (byte 8 56) (insn-match b)))
                                            (bwc (ldb (byte 4 52) (insn-match b))))
                                       `(,(ldb (byte 8 56) (insn-match i))
                                         ,(logior (ash kind 16) (ash bwc 8) bop))))
                   (t 0))
                0))))))

(defun win-low-bits (n)
  "the N low bits, N from 0 to 64"
  (declare (type u32 n))
  (if (>= n 64) #xFFFFFFFFFFFFFFFF (- (ash 1 n) 1)))

(define-aot-win)

(defmacro win-fpreg () "WIN-FPREG-P, in the code" (win-fpreg-p))
(defmacro when-win-fpreg (&body body) "BODY where the host's translator has fpreg.lisp, else nothing" (if (win-fpreg-p) `(progn ,@body) nil))

;;; ---- the state: what is known in a block ----------------------------------------------------------------------------

(defconstant +win-blocks+ 16384 "the most blocks of a function the pass takes")
;; Demand-paged flat-memory backing for per-function block entry bitsets & constant values:
;; zero static .bss; only pages for the largest single function's *win-n* blocks are touched.
;; Defaults preserve standalone unit-test layout; aot-plan-arena re-places them per image.
(defconstant +win-in-ea+   #x0C000000 "default 4 u64 words per block (512 KiB max)")
(defconstant +win-in-v-ea+ #x0C080000 "default 256 u64 values per block (32 MiB max)")
(defconstant +win-words+ #x100000 "the most code words of a function the pass takes")
(defconstant +win-fixed+ (- +aot-fn+ +win-words+))

(declaim (type u64 *win-in-ea* *win-in-v-ea* *win-block-ea* *win-fixed-ea*))
(defparameter *win-in-ea* +win-in-ea+)
(defparameter *win-in-v-ea* +win-in-v-ea+)
(defparameter *win-block-ea* +aot-out+)
(defparameter *win-fixed-ea* +win-fixed+)

(defun rec-aot-win-tables-p () 1)

(defun rec-aot-win-set-tables (in-ea in-v-ea scratch-ea)
  "place winpass flat-memory tables dynamically for the current image"
  (declare (type u64 in-ea in-v-ea scratch-ea))
  (setq *win-in-ea* in-ea
        *win-in-v-ea* in-v-ea
        *win-block-ea* scratch-ea
        *win-fixed-ea* (+ scratch-ea (* 4 +win-words+)))
  nil)

(declaim (inline win-in-at win-in-set win-in-v-at win-in-v-set))
(defun win-in-at    (idx) (declare (type u32 idx)) (mem-read 64 (+ *win-in-ea* (ash (the u64 idx) 3))))
(defun win-in-set   (idx v) (declare (type u32 idx) (type u64 v)) (mem-write 64 (+ *win-in-ea* (ash (the u64 idx) 3)) v) nil)
(defun win-in-v-at  (idx) (declare (type u32 idx)) (mem-read 64 (+ *win-in-v-ea* (ash (the u64 idx) 3))))
(defun win-in-v-set (idx v) (declare (type u32 idx) (type u64 v)) (mem-write 64 (+ *win-in-v-ea* (ash (the u64 idx) 3)) v) nil)

(declaim (type (simple-array u32 (16384)) *win-at* *win-queue*)
         (type (simple-array u8 (16384)) *win-seen* *win-queued*)
         (type (simple-array u64 (4)) *win-k* *win-here*) (type (simple-array u64 (256)) *win-v*)
         (type u32 *win-nqueue* *win-n*) (type u64 *win-value*))
(defparameter *win-at* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0) "each block's first code word")
(defparameter *win-queue* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0) "the blocks to do again")
(defparameter *win-queued* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *win-seen* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: some way to the block is known")
(defparameter *win-k* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0) "the registers known at the word read")
(defparameter *win-v* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0) "their values")
(defparameter *win-here* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
  "of the known ones, those the block itself loads (step 2)")
(defparameter *win-n* 0 "the function's blocks")
(defparameter *win-nqueue* 0)
(defparameter *win-value* 0 "WIN-KNOWN-VALUE's value")

;; per-function scratch in *aot-scratch-ea*: block index per word (4 MiB) + fixed-word byte flags (1 MiB)
(defun win-block (i lo) (declare (type u64 i lo)) (mem-read 32 (+ *win-block-ea* (* 4 (- i lo)))))
(defun win-fixed (i lo) (declare (type u64 i lo)) (mem-read 8 (+ *win-fixed-ea* (- i lo))))

(defun win-bit (a r)
  (declare (type (simple-array u64 (4)) a) (type u64 r))
  (logbitp (logand r 63) (aref a (ash (logand r 255) -6))))

(defun win-bit-set (a r v)
  (declare (type (simple-array u64 (4)) a) (type u64 r) (type u8 v))
  (let ((q (ash (logand r 255) -6)) (m (ash 1 (logand r 63))))
    (declare (type u32 q) (type u64 m))
    (setf (aref a q) (if (= v 1) (logior (aref a q) m) (logandc2 (aref a q) m))))
  nil)

(defmacro win-callee-saved (q)
  "of the 64 registers from 64 Q, those a callee of the convention keeps (*AOT-VN-ABI*)"
  (let ((rs (mapcar (lambda (r) (core::abi-reg-number *aot-vn-abi* r)) (core::abi *aot-vn-abi* :callee-saved))))
    `(case ,q ,@(loop for j below 4
                      collect `(,j ,(reduce #'logior (mapcar (lambda (r) (if (= (ash r -6) j) (ash 1 (logand r 63)) 0)) rs))))
       (t 0))))

(defun win-known-value (k w)
  "1 when word W, instruction K, is a value of known operands: the value in *win-value*"
  (declare (type u32 k) (type u64 w))
  (when (= (aot-win-value-p k) 0) (return-from win-known-value 0))
  (let ((n (aot-vn-nsrc k)) (a 0) (b 0))
    (declare (type u32 n) (type u64 a b))
    (when (> n 0)
      (let ((r (aot-vn-src k 0 w)))
        (declare (type u64 r))
        (when (not (win-bit *win-k* r)) (return-from win-known-value 0))
        (setq a (aref *win-v* (logand r 255)))))
    (when (> n 1)
      (let ((r (aot-vn-src k 1 w)))
        (declare (type u64 r))
        (when (not (win-bit *win-k* r)) (return-from win-known-value 0))
        (setq b (aref *win-v* (logand r 255)))))
    (setq *win-value* (aot-win-value k w a b)))
  1)

(defun win-step (w &optional (idx #xFFFFFFFFFFFFFFFF))
  "what is known past word W (at code index IDX when given)"
  (declare (type u64 w idx))
  (let ((k (aot-vn-insn w)))
    (declare (type u32 k))
    (if (and (/= k 0) (= (aot-vn-kind k) 1))
        (let ((d (aot-vn-dst k w)))
          (declare (type u64 d))
          (if (and (not (and (/= idx #xFFFFFFFFFFFFFFFF) (= *aot-tu-obj* 1)
                             (= (aot-rel-word-p (wrap 32 idx)) 1)))
                   (= (win-known-value k w) 1))
              (progn (setf (aref *win-v* (logand d 255)) *win-value*) (win-bit-set *win-k* d 1))
              (win-bit-set *win-k* d 0)))
        (let ((l (aot-lv-insn w)))
          (declare (type u32 l))
          (if (= l 0)
              (dotimes (q 4) (setf (aref *win-k* q) 0))
              (progn (aot-lv-defs l w)
                     (dotimes (q 4)
                       ;; what the word writes is not known past it, an exit's too: a division, which can raise, or a
                       ;; compare and swap. Past an exit that comes back, a call, the rest is what a callee keeps
                       (setf (aref *win-k* q)
                             (logandc2 (if (= (aot-lv-flow l) 3) (logand (aref *win-k* q) (win-callee-saved q)) (aref *win-k* q))
                                       (aref *aot-lv-bits* q)))))))))
  nil)

(defun win-enter (b)
  "what block B knows at its start, as the state"
  (declare (type u32 b))
  (dotimes (q 4)
    (let ((m (win-in-at (+ (* 4 b) q))))
      (declare (type u64 m))
      (setf (aref *win-k* q) m)
      (when (/= m 0)
        (dotimes (j 64)
          (when (logbitp j m)
            (setf (aref *win-v* (+ (* 64 q) j)) (win-in-v-at (+ (* 256 b) (* 64 q) j))))))))
  nil)

(defun win-push (b)
  (declare (type u32 b))
  (when (= (aref *win-queued* b) 0)
    (setf (aref *win-queued* b) 1 (aref *win-queue* *win-nqueue*) b)
    (setq *win-nqueue* (+ *win-nqueue* 1)))
  nil)

(defun win-meet (b)
  "the state reaches block B: it knows what the ways there agree on"
  (declare (type u32 b))
  (let ((changed 0) (first (aref *win-seen* b)))
    (declare (type u8 changed first))
    (dotimes (q 4)
      (let* ((at (+ (* 4 b) q)) (old (win-in-at at)) (m (aref *win-k* q)) (new 0))
        (declare (type u32 at) (type u64 old m new))
        (if (= first 0)
            (progn (setq new m)
                   (when (/= m 0)
                     (dotimes (j 64)
                       (when (logbitp j m)
                         (win-in-v-set (+ (* 256 b) (* 64 q) j) (aref *win-v* (+ (* 64 q) j)))))))
            (progn (setq new (logand old m))
                   (when (/= new 0)
                     (dotimes (j 64)
                       (when (and (logbitp j new)
                                  (/= (win-in-v-at (+ (* 256 b) (* 64 q) j)) (aref *win-v* (+ (* 64 q) j))))
                         (setq new (logandc2 new (ash 1 j))))))))
        (when (/= new old) (win-in-set at new) (setq changed 1))))
    (when (= first 0) (setf (aref *win-seen* b) 1) (setq changed 1))
    (when (= changed 1) (win-push b)))
  nil)

(defun win-flow (lo hi)
  "the queued blocks of the function from code word LO to HI, and those they change, until none is left"
  (declare (type u64 lo hi))
  (loop while (> *win-nqueue* 0)
        do (setq *win-nqueue* (- *win-nqueue* 1))
           (let* ((b (aref *win-queue* *win-nqueue*)) (i (aref *win-at* b)) (go 1))
             (declare (type u32 b) (type u64 i) (type u8 go))
             (setf (aref *win-queued* b) 0)
             (win-enter b)
             (loop while (= go 1)
                   do (let* ((emptied (/= (logand (mem-read 8 (+ *aot-mark-ea* i)) 8) 0))
                             (w (if emptied 0 (aot-word (+ *aot-load-ea* (* 8 i)))))
                             (l (if emptied 0 (aot-lv-insn w)))
                             (flow (cond
                                     (emptied 0)
                                     ((= l 0) 3)
                                     (t (aot-lv-flow l)))))
                        (declare (type u64 w) (type u32 l flow))
                        (unless emptied (win-step w i))
                        (when (or (= flow 1) (= flow 2))
                          (let ((to (aot-lv-target l (+ *aot-base* (* 8 i)) w)))
                            (declare (type u64 to))
                            (when (and (>= to *aot-fn-lo*) (< to *aot-fn-hi*))
                              (win-meet (- (win-block (floor (- to *aot-base*) 8) lo) 1)))))
                        (setq i (+ i 1))
                        ;; past a jump to a register's value the next word is taken as reached too: that only loses
                        (cond ((or (= flow 1) (= flow 4) (>= i hi)) (setq go 0))
                              ((/= (win-block i lo) 0) (win-meet (- (win-block i lo) 1)) (setq go 0)))))))
  nil)

(defun win-unknown (b)
  "block B is entered in a way the pass does not see: it knows nothing"
  (declare (type u32 b))
  (dotimes (q 4) (win-in-set (+ (* 4 b) q) 0))
  (setf (aref *win-seen* b) 1)
  (win-push b)
  nil)

;;; ---- a register that is another scaled, plus a constant ------------------------------------------------------------------

(declaim (type (simple-array u16 (256)) *win-of*) (type (simple-array u8 (256)) *win-of-s* *win-of-address*)
         (type (simple-array u64 (256)) *win-of-c*))
(defparameter *win-of* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 256)
  "in the block being rewritten, the register each one is made of (*win-of-s*, *win-of-c*), 256 none")
(defparameter *win-of-address* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: only addresses are read of it (WIN-READ-ONLY-P), so it goes when each is a window")
(defparameter *win-of-s* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0) "its shift, 0 to 3")
(declaim (type (simple-array u8 (256)) *win-float*))
(defparameter *win-float* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: the block's last write of the register is a floating value (WIN-FLOAT-P)")
(defparameter *win-of-c* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0) "the constant added")

(defun win-float-p (w)
  "is W a value of the description's that AOT-WIN-VALUE has no way to work out, and no load: a floating one?"
  (declare (type u64 w))
  (let ((k (aot-vn-insn w)))
    (declare (type u32 k))
    (and (/= k 0) (= (aot-vn-kind k) 1) (= (aot-vn-load k) 0) (= (aot-win-value-p k) 0))))

(defun win-read-only-p (i end d x)
  "is register D, written at code word I of a block that ends before END, read in this block only, as the address of loads
   and stores, while register X keeps its value?"
  (declare (type u64 i end d x))
  (loop for j from (+ i 1) below end
        do (when (= (logand (mem-read 8 (+ *aot-mark-ea* j)) 8) 0)
             (let* ((w (aot-word (+ *aot-load-ea* (* 8 j)))) (k (aot-vn-insn w)) (l (aot-lv-insn w)))
               (declare (type u64 w) (type u32 k l))
               (when (= l 0) (return-from win-read-only-p nil))
               (aot-lv-uses l w)
               (when (win-bit *aot-lv-bits* d)
                 (when (= k 0) (return-from win-read-only-p nil))
                 (when (or (and (> (aot-vn-nsrc k) 1) (= (aot-vn-src k 1 w) d)) (= (aot-win-access k 1) 0))
                   (return-from win-read-only-p nil)))
               (when (/= (aot-lv-flow l) 0)
                 ;; the block's last word: D is dead past it. What a call or a return passes on is live-in at the word
                 (return-from win-read-only-p
                   (if (>= (aot-lv-flow l) 3)
                       (not (aot-live-at-p (+ *aot-base* (* 8 j)) (wrap 32 d)))
                       (and (not (aot-live-at-p (aot-lv-target l (+ *aot-base* (* 8 j)) w) (wrap 32 d)))
                            (or (= (aot-lv-flow l) 1)
                                (not (aot-live-at-p (+ *aot-base* (* 8 (+ j 1))) (wrap 32 d))))))))
               (aot-lv-defs l w)
               (when (win-bit *aot-lv-bits* d) (return-from win-read-only-p t))
               (when (win-bit *aot-lv-bits* x) (return-from win-read-only-p nil)))))
  (not (aot-live-at-p (+ *aot-base* (* 8 end)) (wrap 32 d))))

(defun win-forget (d)
  "register D is written: what it was made of, and what was made of it, is not so any more"
  (declare (type u32 d))
  (dotimes (r 256) (when (= (aref *win-of* r) d) (setf (aref *win-of* r) 256)))
  (setf (aref *win-of* (logand d 255)) 256)
  nil)

(defun win-note (i end w)
  "at code word I, W, in the state before it (its result often goes where its constant was): what the register it writes
   is made of (*win-of*)"
  (declare (type u64 i end w))
  (let ((k (aot-vn-insn w)))
    (declare (type u32 k))
    (when (or (= k 0) (/= (aot-vn-kind k) 1))
      ;; no value: what it writes, or everything past a call or a word the liveness does not know
      (let ((l (aot-lv-insn w)))
        (declare (type u32 l))
        (if (or (= l 0) (>= (aot-lv-flow l) 3))
            (dotimes (r 256) (setf (aref *win-of* r) 256))
            (progn (aot-lv-defs l w)
                   (dotimes (d 256) (when (win-bit *aot-lv-bits* d) (win-forget d))))))
      (return-from win-note nil))
    (let* ((d (logand (aot-vn-dst k w) 255)) (n (aot-vn-nsrc k)) (x 256) (s 0) (c 0))
      (declare (type u32 d n x) (type u64 s c))
      (when (= (aot-win-value-p k) 1)
        (dotimes (j n)
          (let* ((r (aot-vn-src k j w)) (o (if (= n 2) (aot-vn-src k (- 1 j) w) r)))
            (declare (type u64 r o))
            (when (and (= x 256) (or (= n 1) (win-bit *win-k* o)) (not (win-bit *win-k* r)))
              (let ((other (if (= n 2) (aref *win-v* (logand o 255)) 0))
                    (y (aref *win-of* (logand r 255))) (ys (aref *win-of-s* (logand r 255))) (yc (aref *win-of-c* (logand r 255))))
                (declare (type u64 other yc) (type u16 y) (type u8 ys))
                (when (= y 256) (setq y (wrap 16 r) ys 0 yc 0))
                (cond ((logbitp j (aot-win-source k 0))
                       (setq x y s ys
                             c (wrap 64 (+ yc (if (= j 0) (aot-win-value k w 0 other) (aot-win-value k w other 0))))))
                      ((logbitp j (aot-win-source k 1))
                       (let ((m (if (= j 0) (aot-win-value k w 1 other) (aot-win-value k w other 1))))
                         (declare (type u64 m))
                         (when (and (or (= m 1) (= m 2) (= m 4) (= m 8)) (<= (* (ash 1 ys) m) 8))
                           (setq x y s (+ ys (case m (1 0) (2 1) (4 2) (t 3))) c (wrap 64 (* yc m))))))))))))
      (win-forget d)
      (when (and (< x 256) (/= x d))
        (setf (aref *win-of* d) (wrap 16 x) (aref *win-of-s* d) (wrap 8 s) (aref *win-of-c* d) c
              (aref *win-of-address* d) (if (win-read-only-p i end d x) 1 0)))))
  nil)

(defun win-access (i end w)
  "code word I, W, a load or a store, as its window at the address known, or W"
  (declare (type u64 i end w))
  (let ((k (aot-vn-insn w)))
    (declare (type u32 k))
    (when (or (= k 0) (= (aot-win-access k 0) 0) (= *rec-aot-data-be* 1)) (return-from win-access w))
    ;; a value of the floating registers' keeps the instruction fpreg.lisp gives one
    (let ((v (if (= (aot-vn-kind k) 1) (aot-vn-dst k w) (aot-vn-src k 1 w))))
      (declare (type u64 v))
      (if (= (aot-vn-kind k) 1)
          (loop for j from (+ i 1) below end
                do (let ((l (aot-lv-insn (aot-word (+ *aot-load-ea* (* 8 j))))))
                     (declare (type u32 l))
                     (when (= (logand (mem-read 8 (+ *aot-mark-ea* j)) 8) 0)
                       (when (= l 0) (return))
                       (aot-lv-uses l (aot-word (+ *aot-load-ea* (* 8 j))))
                       (when (win-bit *aot-lv-bits* v)
                         (when (win-float-p (aot-word (+ *aot-load-ea* (* 8 j)))) (return-from win-access w))
                         (return)))))
          (when (/= (aref *win-float* (logand v 255)) 0) (return-from win-access w))))
    (let* ((a (logand (aot-vn-src k 0 w) 255)) (x (if (= (aref *win-of-address* a) 1) (aref *win-of* a) 256))
           (made (cond ((win-bit *win-k* a) (aot-win-word (aot-win-access k 0) w (aot-win-address k w (aref *win-v* a))))
                       ((< x 256) (aot-win-word (aot-win-access k 1) w (aot-win-address k w (aref *win-of-c* a)) x
                                                (aref *win-of-s* a)))
                       (t 0))))
      (declare (type u32 a) (type u16 x) (type u64 made))
      ;; a constant stored at a known address
      (when (and (win-bit *win-k* a) (/= (aot-win-access k 2) 0) (win-bit *win-k* (aot-vn-src k 1 w)))
        (let ((both (aot-win-word (aot-win-access k 2) w (aot-win-address k w (aref *win-v* a))
                                  (aref *win-v* (logand (aot-vn-src k 1 w) 255)))))
          (declare (type u64 both))
          (when (and (/= both 0) (rec-native both nil)) (return-from win-access both))))
      (if (and (/= made 0) (rec-native made nil)) made w))))

;;; ---- the jumps of one function into another --------------------------------------------------------------------------

(declaim (type (simple-array u64 (256)) *win-into*) (type u32 *win-ninto*))
(defparameter *win-into* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
  "the addresses another function's branch goes to that are no function's first")
(defparameter *win-ninto* #xFFFFFFFF "how many, #xFFFFFFFF before the image is read; past 256 the pass is off")

(defun win-find-into ()
  "*win-into* of the whole image"
  (setq *win-ninto* 0)
  (let ((lo 0) (hi 0))
    (declare (type u64 lo hi))
    (dotimes (i *aot-ncode*)
      (when (/= (logand (mem-read 8 (+ *aot-mark-ea* i)) 4) 0) (setq lo i hi (aot-fn-end i)))
      (let* ((w (aot-word (+ *aot-load-ea* (* 8 i)))) (l (aot-lv-insn w)) (flow (if (= l 0) 0 (aot-lv-flow l))))
        (declare (type u64 w) (type u32 l flow))
        (when (or (= flow 1) (= flow 2))
          (let ((to (aot-lv-target l (+ *aot-base* (* 8 i)) w)))
            (declare (type u64 to))
            (when (aot-code-p to)
              (let ((j (floor (- to *aot-base*) 8)))
                (declare (type u64 j))
                (when (and (or (< j lo) (>= j hi)) (= (logand (mem-read 8 (+ *aot-mark-ea* j)) 4) 0))
                  (when (< *win-ninto* 256) (setf (aref *win-into* *win-ninto*) to))
                  (setq *win-ninto* (+ *win-ninto* 1))))))))))
  nil)

(defun win-into-p (pc)
  (declare (type u64 pc))
  (dotimes (j *win-ninto*) (when (= (aref *win-into* j) pc) (return-from win-into-p t)))
  nil)

;;; ---- the function ----------------------------------------------------------------------------------------------------

(defun win-blocks-of (lo hi)
  "the function's blocks found, 1; 0 when it has too many"
  (declare (type u64 lo hi))
  (setq *win-n* 0 *win-nqueue* 0)
  (dotimes (q (- hi lo))
    (let ((i (+ lo q)) (b 0))
      (declare (type u64 i) (type u32 b))
      (mem-write 8 (+ *win-fixed-ea* q) 0)
      (when (or (= q 0) (/= (logand (mem-read 8 (+ *aot-mark-ea* i)) 1) 0))
        (when (>= *win-n* +win-blocks+) (return-from win-blocks-of 0))
        (setf (aref *win-at* *win-n*) (wrap 32 i) (aref *win-seen* *win-n*) 0 (aref *win-queued* *win-n*) 0)
        (dotimes (j 4) (win-in-set (+ (* 4 *win-n*) j) 0))
        (setq *win-n* (+ *win-n* 1) b *win-n*))
      (mem-write 32 (+ *win-block-ea* (* 4 q)) b)))
  1)

(defun win-entered-p (i lo)
  "is the block at code word I entered from outside what the pass sees: the function's start, an address the code or the data
   holds, a jump of another function; or an entry that no call before it returns to"
  (declare (type u64 i lo))
  (let ((m (mem-read 8 (+ *aot-mark-ea* i))))
    (declare (type u8 m))
    (or (= i lo) (/= (logand m 134) 0) (win-into-p (+ *aot-base* (* 8 i)))
        (and (/= (logand m 16) 0)
             (let ((l (aot-lv-insn (aot-word (+ *aot-load-ea* (* 8 (- i 1)))))))
               (declare (type u32 l))
               (and (/= l 0) (/= (aot-lv-flow l) 3)))))))

(defun win-fix-idioms (lo)
  "the words of each loop idiom.lisp takes whole, left as they are"
  (declare (type u64 lo) (ignorable lo))
  (when-win-fpreg
   (dotimes (b *win-n*)
    (let ((i (aref *win-at* b)))
      (declare (type u64 i))
      (when (and (/= (logand (mem-read 8 (+ *aot-mark-ea* i)) 32) 0)
                 (= (idiom-match-cbc (+ *aot-base* (* 8 i))) 1))
        (dotimes (q *id-hdr-n*) (mem-write 8 (+ *win-fixed-ea* (- (+ i q) lo)) 1))
        (when (and (>= *id-body-pc* *aot-fn-lo*) (< *id-body-pc* *aot-fn-hi*))
          (let ((j (floor (- *id-body-pc* *aot-base*) 8)) (go 1))
            (declare (type u64 j) (type u8 go))
            (loop while (= go 1)
                  do (mem-write 8 (+ *win-fixed-ea* (- j lo)) 1)
                     (let ((l (aot-lv-insn (aot-word (+ *aot-load-ea* (* 8 j))))))
                       (declare (type u32 l))
                       (setq j (+ j 1))
                       (when (or (= l 0) (/= (aot-lv-flow l) 0) (>= (+ *aot-base* (* 8 j)) *aot-fn-hi*)) (setq go 0))))))))))
  nil)

(defun win-branch-p (i d)
  "is the word after code word I, in its block, a branch on register D that nothing past it reads?"
  (declare (type u64 i d))
  (let* ((j (+ i 1)) (m (mem-read 8 (+ *aot-mark-ea* j))) (w (aot-word (+ *aot-load-ea* (* 8 j)))) (l (aot-lv-insn w))
         (pc (+ *aot-base* (* 8 j))))
    (declare (type u64 j w pc) (type u8 m) (type u32 l))
    (when (or (/= (logand m 9) 0) (= l 0) (/= (aot-lv-flow l) 2)) (return-from win-branch-p nil))
    (aot-lv-uses l w)
    (and (win-bit *aot-lv-bits* d)
         (not (aot-live-at-p (aot-lv-target l pc w) (wrap 32 d)))
         (not (aot-live-at-p (+ pc 8) (wrap 32 d))))))

(defun win-rewrite (i w)
  "code word I, W, as a word of the same meaning where the known registers hold their values, or W"
  (declare (type u64 i w))
  (let ((k (aot-vn-insn w)))
    (declare (type u32 k))
    (when (or (= k 0) (= (aot-win-li-p k) 1)) (return-from win-rewrite w))
    (when (and (= (aot-vn-kind k) 1) (= (win-known-value k w) 1))
      (let ((x (aot-win-li (aot-vn-dst k w) *win-value*)))
        (declare (type u64 x))
        (return-from win-rewrite (if (/= x 0) x w))))
    ;; the last source first: the operand a host takes a constant as
    (let ((n (aot-vn-nsrc k)))
      (declare (type u32 n))
      (dotimes (j0 n)
        (let* ((j (- n 1 j0)) (r (aot-vn-src k j w)))
          (declare (type u32 j) (type u64 r))
          (when (and (win-bit *win-k* r)
                     ;; a window's memory is little-endian as the bitcode's; REC-AOT-MEM-BE has no store of a constant
                     (or (= (aot-vn-kind k) 1) (= *rec-aot-data-be* 0))
                     ;; a store's value no fusion of fpreg.lisp's starts from
                     (or (not (win-fpreg)) (not (win-bit *win-here* r)) (/= (aot-vn-kind k) 1)))
            (dotimes (q 3)
              (let ((win (aot-win-of k j q)))
                (declare (type u32 win))
                (when (and (/= win 0)
                           (or (= (aot-win-branch-only win) 0) (win-branch-p i (aot-vn-dst k w)))
                           (aot-win-a64-ok-p win (aref *win-v* (logand r 255))))
                  (let ((x (aot-win-word win w (aref *win-v* (logand r 255)))))
                    (declare (type u64 x))
                    (when (and (/= x 0) (rec-native x nil))
                      (return-from win-rewrite x)))))))))))
  w)

(defun win-rewrite-all (lo hi)
  "step 2 -> the words rewritten"
  (declare (type u64 lo hi))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (b *win-n*)
      (win-enter b)
      (dotimes (q 4) (setf (aref *win-here* q) 0))
      (dotimes (r 256) (setf (aref *win-of* r) 256 (aref *win-float* r) 0))
      (let ((end (if (< (+ b 1) *win-n*) (aref *win-at* (+ b 1)) hi)))
        (declare (type u64 end))
        (loop for i from (aref *win-at* b) below end
              do (when (= (logand (mem-read 8 (+ *aot-mark-ea* i)) 8) 0)
                   (let* ((at (+ *aot-load-ea* (* 8 i))) (w (aot-word at))
                          (y (if (= (win-fixed i lo) 1) w (win-access i end w)))
                          (x (if (and (= y w) (= (win-fixed i lo) 0)) (win-rewrite i w) y))
                          (k (aot-vn-insn x)) (l (aot-lv-insn x)))
                     (declare (type u64 at w y x) (type u32 k l))
                     (when (/= x w) (aot-put-word at x) (setq n (+ n 1)))
                     (win-note i end x)
                     (win-step x i)
                     (when (and (/= k 0) (= (aot-vn-kind k) 1))
                       (setf (aref *win-float* (logand (aot-vn-dst k x) 255)) (if (win-float-p x) 1 0))
                       (win-bit-set *win-here* (aot-vn-dst k x) (aot-win-li-p k)))
                     ;; the translator's block ends at a branch: fpreg.lisp knows no constant past it
                     (when (or (= l 0) (/= (aot-lv-flow (aot-lv-insn w)) 0))
                       (dotimes (q 4) (setf (aref *win-here* q) 0))))))))
    n))

(defun win-drop (lo hi)
  "step 3, from the liveness of the words as they are -> the values dropped"
  (declare (type u64 lo hi))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (q (- hi lo))
      (let* ((i (- hi 1 q)) (m (mem-read 8 (+ *aot-mark-ea* i))))
        (declare (type u64 i) (type u8 m))
        (when (= (logand m 8) 0)
          (let* ((w (aot-word (+ *aot-load-ea* (* 8 i)))) (k (aot-vn-insn w)))
            (declare (type u64 w) (type u32 k))
            (when (and (/= k 0) (= (aot-vn-kind k) 1) (= (win-fixed i lo) 0) (< (+ i 1) hi)
                       (not (aot-live-at-p (+ *aot-base* (* 8 (+ i 1))) (wrap 32 (aot-vn-dst k w)))))
              (mem-write 8 (+ *aot-mark-ea* i) (logior m 8))
              (setq *aot-opt-dropped* (+ *aot-opt-dropped* 1) n (+ n 1)))))))
    n))

(defun rec-aot-windows (lo hi)
  "the pass (the file's comment) on the function from code word LO to HI, its liveness worked out before and after"
  (declare (type u64 lo hi))
  (when (= *win-ninto* #xFFFFFFFF) (win-find-into))
  (when (or (> *win-ninto* 256) (> (- hi lo) +win-words+) (= (win-blocks-of lo hi) 0))
    (return-from rec-aot-windows nil))
  (when-win-fpreg (setq *id-live-fn-lo* (wrap 32 lo)))
  (win-fix-idioms lo)
  (dotimes (b *win-n*) (when (win-entered-p (aref *win-at* b) lo) (win-unknown b)))
  (win-flow lo hi)
  ;; a block no way was found to
  (dotimes (b *win-n*)
    (when (= (aref *win-seen* b) 0) (win-unknown b) (win-flow lo hi)))
  (when (> (win-rewrite-all lo hi) 0)
    (dotimes (round 4)   ; a value read only by one dropped goes in the next
      (aot-live-fn lo hi)
      (when (= (win-drop lo hi) 0) (return-from rec-aot-windows nil)))
    (aot-live-fn lo hi))
  nil)

(defun rec-aot-window-weight (w wt)
  "a window's registers in the frame's plan (aot-frame-begin), WT each"
  (declare (type u64 w) (type u32 wt))
  (let ((l (aot-lv-insn w)))
    (declare (type u32 l))
    (dotimes (pass 2)
      (if (= pass 0) (aot-lv-uses l w) (aot-lv-defs l w))
      (dotimes (q 4)
        (let ((m (aref *aot-lv-bits* q)))
          (declare (type u64 m))
          (when (/= m 0)
            (dotimes (j 64) (when (logbitp j m) (aot-wt-add *aot-int-wts* (+ (* 64 q) j) wt))))))))
  nil)

;;; ---- what fpreg.lisp asks of a window ---------------------------------------------------------------------------------

(defun rec-aot-win-last-read-p (pc w off)
  "is W, at PC, a window whose one register read is of the context's slot OFF, which nothing past it reads?
   (FP-LAST-GPR-READ-P: the store just made of it is then not needed)"
  (declare (type u64 pc w) (type u32 off))
  (when (= (aot-win-nreg w) 1)
    (let ((l (aot-lv-insn w)))
      (declare (type u32 l))
      (aot-lv-uses l w)
      (dotimes (r 256)
        (when (and (win-bit *aot-lv-bits* r) (= off (rec-gpr-off r)))
          (aot-lv-defs l w)
          (return-from rec-aot-win-last-read-p (or (win-bit *aot-lv-bits* r) (not (aot-live-at-p (+ pc 8) r))))))))
  nil)

;;; ---- a comparison's window and the branch on it --------------------------------------------------------------------------

(defmacro win-cmp-br (&rest args)
  "the writer of a comparison with its branch: fpreg.lisp's, or every host's (AOT-CMP-BR)"
  (if (win-fpreg-p) `(fp-emit-fused-int-cmp-br ,@args) `(aot-cmp-br ,@args)))

(defun rec-aot-win-own-p (pc idx w)
  "is W a window written here and not by its plan (a comparison with its branch on every host, and AArch64's immediates)?"
  (declare (type u64 pc w) (type u32 idx))
  (let ((b (aot-win-compare w)))
    (declare (type u64 b))
    (cond
      ((/= b 0) (or (aot-host-is :a64) (aot-cmp-br-p pc idx b)))
      ((aot-host-is :a64)
       (let* ((info (aot-win-a64-alu w))
              (kind (ash info -16)))
         (declare (type u32 info) (type u8 kind))
         (or (= kind 1)
             (and (or (= kind 2) (= kind 3)) (= (ldb (byte 32 0) w) 0)))))
      (t nil))))

(defun rec-aot-win-own (pc i w)
  "emit native code for REC-AOT-WIN-OWN-P's window"
  (declare (type u64 pc w) (type u32 i))
  (let ((b (aot-win-compare w)))
    (declare (type u64 b))
    (cond
      ((and (/= b 0) (aot-cmp-br-p pc i b))
       (let* ((op (ldb (byte 8 56) b)) (wc (ldb (byte 4 52) b)) (ra (ldb (byte 8 16) b))
              (pc1 (+ pc 8)) (w1 (rec-fetch pc1)) (inv (if (= (ldb (byte 8 56) w1) #x32) 1 0))
              (tgt (wrap 64 (+ pc1 (sext 32 (ldb (byte 32 0) w1))))) (fall (wrap 64 (+ pc1 8))))
         (declare (type u64 pc1 w1 tgt fall) (type u8 op wc ra inv))
         ;; the constant first: k < r is not (r <= k), k <= r is not (r < k)
         (when (and (= (logand b 1) 1) (>= op #x12))
           (setq op (case op (#x12 #x14) (#x13 #x15) (#x14 #x12) (t #x13)) inv (- 1 inv)))
         (setq *rec-insn-word* w1)
         (win-cmp-br op wc ra 0 1 (aot-win-constant w) inv tgt fall (+ i 2))
         (setq *rec-aot-fused* 1 *rec-aot-ended* 1)))
      ((/= b 0)
       (let ((op (ldb (byte 8 56) b)) (wc (ldb (byte 4 52) b))
             (rd (ldb (byte 8 32) b)) (ra (ldb (byte 8 16) b))
             (swapped (logand b 1)))
         (declare (type u8 op wc rd ra swapped) (ignorable op wc rd ra swapped))
         (when-win-fpreg (fp-emit-int-cmp-imm-val op wc rd ra (ldb (byte 32 0) w) swapped))))
      (t
       (let* ((info (aot-win-a64-alu w))
              (kind (ash info -16))
              (wc (logand (ash info -8) #xFF))
              (op (logand info #xFF)))
         (declare (type u32 info) (type u8 kind wc op) (ignorable kind wc op))
         (when-win-fpreg
          (case kind
            (1 (fp-emit-a64-alu-imm op wc (ldb (byte 8 32) w) (ldb (byte 8 40) w) (ldb (byte 32 0) w)))
            (2 (fp-emit-a64-neg wc (ldb (byte 8 32) w) (ldb (byte 8 40) w)))
            (3 (fp-emit-a64-st-zero wc (ldb (byte 8 32) w) (sext 16 (ldb (byte 16 40) w))))))))))
  nil)
