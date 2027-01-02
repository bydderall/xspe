;;;; types.lisp - the scalar types every machine description uses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil lowers (unsigned-byte N) / (signed-byte N) to the narrowest C
;;;; integer that holds them, single-float to float and double-float to double.

(in-package :core)

(deftype u1 () '(unsigned-byte 1))
(deftype u2 () '(unsigned-byte 2))
(deftype u3 () '(unsigned-byte 3))
(deftype u4 () '(unsigned-byte 4))
(deftype u5 () '(unsigned-byte 5))
(deftype u6 () '(unsigned-byte 6))
(deftype u7 () '(unsigned-byte 7))
(deftype u8 () '(unsigned-byte 8))
(deftype u16 () '(unsigned-byte 16))
(deftype u24 () '(unsigned-byte 24))
(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype u128 () '(unsigned-byte 128))
(deftype s8 () '(signed-byte 8))
(deftype s16 () '(signed-byte 16))
(deftype s32 () '(signed-byte 32))
(deftype s64 () '(signed-byte 64))
(deftype f32 () 'single-float)
(deftype f64 () 'double-float)

;; Native host word width for DEFHOST/DEFOS-CALL lowering (default 64; overridden by ctil --word-bits N
;; or CORE:DEFINE-HOST-WORD-BITS for 32-bit i486/DOS, 24-bit S/370, 16-bit 6502, or 60-bit CDC hosts).
;; Under ECL / reference evaluation UWORD and SWORD hold up to 64 bits; ctil lowers them to the active
;; target word width.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ctil-host-word-bits* 64
    "Default native host word width in bits for DEFHOST/DEFOS-CALL lowering (8..64).")

  (export '(*pure-ops* *effect-ops* declare-pure declare-effect pure-op-p effect-op-p
            pure-definition-p pure-form-p lambda-list-variables host-function-p *declared-only-packages*))

  (defvar *pure-ops* (make-hash-table :test 'eq)
    "Operators explicitly declared pure (referentially transparent functions of their arguments alone):
     safe to constant-fold at translation time. Any operator absent here is treated as non-static (fail-safe).")

  (defvar *effect-ops* (make-hash-table :test 'eq)
    "Operators explicitly declared effectful (memory writes, atomics, barriers, traps, control transfer):
     never constant-folded, never CSE'd, and never dropped as dead code.")

  (defvar *pure-defs* (make-hash-table :test 'eq)
    "a function name -> (is it pure . what that was read from: each function's name and its PURE-SOURCE then); a declaration
     empties it")

  (defun register-pure-op (sym)
    (clrhash *pure-defs*)
    (remhash sym *effect-ops*)
    (setf (gethash sym *pure-ops*) t)
    sym)

  (defun register-effect-op (sym)
    (clrhash *pure-defs*)
    (remhash sym *pure-ops*)
    (setf (gethash sym *effect-ops*) t)
    sym)

  (defun pure-op-p (op)
    "T iff OP is a function of its arguments alone (no state/lane/memory reads or side effects): declared, or, a function
     of no *DECLARED-ONLY-PACKAGES*, by its own definition (PURE-DEFINITION-P). Default: NIL (fail-safe)."
    (and (symbolp op)
         (or (gethash op *pure-ops*)
             (let ((p (symbol-package op)))
               (and p (not (keywordp op)) (not (member (package-name p) *declared-only-packages* :test #'string=))
                    (not (effect-op-p op)) (not (macro-function op)) (pure-definition-p op))))
         t))

  (defun effect-op-p (op)
    "T iff OP is explicitly declared effectful (memory write, atomic, barrier, trap, control transfer)."
    (and (symbolp op)
         (or (gethash op *effect-ops*)
             (and (boundp '*effectful-vocabulary*)
                  (member (symbol-name op) *effectful-vocabulary* :test #'string=)))
         t))

  (defvar *pure-walk* nil "while a definition is read: a list of one list, the (name . PURE-SOURCE) read so far")
  (defvar *declared-only-packages* (list "COMMON-LISP" "CORE")
    "the packages whose functions are pure only where they are declared to be: a word of theirs may be a marker or a
     device's own primitive, with a body that does nothing (the compiler's packages add themselves)")

  (defun pure-source (f)
    "the function that F names now; NIL for none, a macro, and a hook (NOTINLINE: a machine may define it again)"
    #+ctil (and (symbolp f) (fboundp f) (not (macro-function f)) (get f '%inline t) (symbol-function f))
    #-ctil (progn f nil))

  (defun pure-definition-p (f)
    "is F a function of values: its Lisp definition (%FN-LAMBDA) reads no state, writes nothing but its own
     variables and calls only such functions (the CDC 6600's floating point: (cdc60-fadd v1 v2 round double
     f175))? A call of one is a value for symexec, not an effect. A function that reads a global variable that
     is no constant, or names the state (CPU), is not, nor is a hook, nor one that leaves an argument unread: that one
     means more than it computes, for a reader of bodies ((spv-ulp w tenths x) gives X, (dxbc-barrier flags) gives 0).
     One that the walk has read or is reading is taken as pure: a single refusal ends the walk, so a yes means that all
     of them are. An answer lasts while every function that it was read from is still the same one"
    (let ((known (gethash f *pure-defs*)) (walk *pure-walk*))
      (cond ((and known (every (lambda (s) (eq (pure-source (car s)) (cdr s))) (cdr known)))
             (when walk
               (dolist (s (cdr known)) (unless (assoc (car s) (car walk) :test #'eq) (push s (car walk)))))
             (car known))
            ((and walk (assoc f (car walk) :test #'eq)) t)
            (t (let* ((*pure-walk* (or walk (list nil))) (source (pure-source f))
                      (def (and source #+ctil (%fn-lambda source) #-ctil nil)))
                 (push (cons f source) (car *pure-walk*))
                 (let* ((vars (and def (lambda-list-variables (car def))))
                        (forms (and def (append (mapcar (lambda (x) (and (consp x) (second x))) (car def)) (cdr def))))
                        (ok (and def (pure-lambda-list-p (car def)) (pure-forms-p (cdr def) vars)
                                 (every (lambda (v) (mentions-variable-p forms v)) vars))))
                   ;; a no stands whatever else was being read, a yes of a function inside a walk waits for the walk
                   (unless (and ok walk) (setf (gethash f *pure-defs*) (cons ok (car *pure-walk*))))
                   ok))))))

  (defun lambda-list-variables (ll)
    "the variables a lambda list binds (its keywords left out, a default's form not read: PURE-LAMBDA-LIST-P)"
    (loop for x in ll
          unless (member x '(&optional &rest &key &aux &body &allow-other-keys))
            append (if (consp x) (cons (if (consp (car x)) (second (car x)) (car x)) (cddr x)) (list x))))

  (defun mentions-variable-p (x var)
    "does a form in X name VAR, a quoted one and a declaration aside?"
    (if (consp x)
        (and (not (member (car x) '(quote declare)))
             (or (mentions-variable-p (car x) var) (mentions-variable-p (cdr x) var)))
        (eq x var)))

  (defun pure-lambda-list-p (ll)
    "is each default's form a value of the variables before it?"
    (loop for (x . nil) on ll
          for before = nil then (append (lambda-list-variables (list last)) before)
          for last = x
          always (or (atom x) (pure-form-p (second x) before))))

  (defun pure-forms-p (forms locals)
    (every (lambda (x) (pure-form-p x locals)) forms))

  (defun pure-form-p (x locals)
    "does X, a form with the variables LOCALS bound, compute a value with no effect and no read of state?"
    (cond ((symbolp x) (or (null x) (eq x t) (keywordp x) (member x locals) (constantp x)))
          ((atom x) t)
          ((eq (car x) 'quote) t)
          ((member (car x) '(declare)) t)
          ((eq (car x) 'the) (pure-form-p (third x) locals))
          ((member (car x) '(progn if block)) (pure-forms-p (if (eq (car x) 'block) (cddr x) (cdr x)) locals))
          ((member (car x) '(return-from)) (pure-forms-p (cddr x) locals))
          ((member (car x) '(let let*))
           (let ((vars (mapcar (lambda (b) (if (consp b) (car b) b)) (second x))))
             (and (every (lambda (b) (or (atom b) (pure-form-p (second b) (if (eq (car x) 'let*) (append vars locals) locals))))
                         (second x))
                  (pure-forms-p (cddr x) (append vars locals)))))
          ((and (eq (car x) 'multiple-value-bind) (consp (cdr x)) (listp (second x)) (consp (cddr x)))
           (and (pure-form-p (third x) locals)
                (pure-forms-p (cdddr x) (append (second x) locals))))
          ((and (eq (car x) 'multiple-value-setq) (consp (cdr x)) (listp (second x)) (consp (cddr x)))
           (and (every (lambda (v) (member v locals)) (second x))
                (pure-form-p (third x) locals)))
          ((and (eq (car x) 'nth-value) (= (length x) 3))
           (and (pure-form-p (second x) locals)
                (pure-form-p (third x) locals)))
          ((eq (car x) 'setq)
           (loop for (v e) on (cdr x) by #'cddr always (and (member v locals) (pure-form-p e locals))))
          ((eq (car x) 'tagbody) (every (lambda (y) (or (atom y) (pure-form-p y locals))) (cdr x)))
          ((eq (car x) 'go) t)
          ((not (symbolp (car x))) nil)
          ((special-operator-p (car x)) nil)
          ((macro-function (car x)) (pure-form-p (macroexpand-1 x) locals))
          ;; a read of a mutable object it was given (a structure's slot, an array's element: the state passed
          ;; in, a CPU) is a read of state
          ((member (symbol-name (car x)) '("%STRUCT-REF" "AREF" "SVREF" "ELT" "SCHAR" "CHAR" "BIT" "SBIT")
                   :test #'string=)
           nil)
          ;; a call: its arguments, and a pure operator (PURE-OP-P: declared, or by its own definition)
          (t (and (pure-forms-p (cdr x) locals) (not (effect-op-p (car x)))
                  (pure-op-p (car x)) (not (host-function-p (car x)))))))

  (defun host-function-p (f)
    (and (not (eq f 'core:host-tsc)) (member f core::*ctil-hosts* :key #'car)))

  ;; Standard Common Lisp pure value operators (no mutable state/array/table reads, no I/O, no side effects)
  (dolist (s '(+ - * / 1+ 1- abs min max mod rem floor ceiling truncate round
               ffloor fceiling ftruncate fround gcd lcm expt isqrt ash signum
               logand logior logxor lognot logandc1 logandc2 logorc1 logorc2
               lognand lognor logeqv logtest logbitp logcount integer-length
               byte byte-size byte-position ldb ldb-test dpb deposit-field mask-field boole
               = /= < <= > >= zerop plusp minusp evenp oddp not and or eq eql equal equalp null
               list cons car cdr first second third fourth fifth nth length nthcdr last reverse
               values identity float rational coerce))
    (register-pure-op s))
  (register-effect-op 'error))

(defmacro declare-pure (&rest syms)
  "Declare SYMS as pure value operators (safe to constant-fold on static arguments)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (s ',syms) (register-pure-op s))))

(defmacro declare-effect (&rest syms)
  "Declare SYMS as effectful operators (never constant-folded, CSE'd, or DCE'd)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (dolist (s ',syms) (register-effect-op s))))

(deftype uword () '(unsigned-byte 64))
(deftype sword () '(signed-byte 64))
