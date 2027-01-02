;;;; window.lisp - two instructions of the C bitcode as one, made from their descriptions, for cbcaot to translate whole.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host instruction often does what two of the bitcode's do: an ALU operation takes the constant a li loaded. The
;;;; recompiler has a plan for each instruction of its guest, so a pair of them is made an instruction: DEFINSN of the
;;;; second one's own meaning with the first one's value in an operand's place, read from the two descriptions. Then
;;;; nothing that follows is written by hand: isel searches the pair's host code by cost as it does any instruction's
;;;; (src/isel/guest-cbc.lisp), the prover proves it, gen.lisp makes its emitter, and aotopt and the liveness read what
;;;; it reads and writes from the same description. The pass that puts a window in the place of its two instructions, where
;;;; the host's plan is no dearer than the second one's alone, is winpass.lisp.
;;;;
;;;; A window exists in cbcaot only, as a word it writes over one it read (aot.lisp, +aot-load+). xcc writes none, no image
;;;; holds one, and the interpreter of the runtime (runtime.lisp) has none. Their opcodes are from #x60, above the
;;;; bitcode's, one for each window:
;;;;
;;;;   OP:8 0:8 ra:8 rd:8 k:32      an operation, the constant K (signed, 32 bits) its second operand (NAME-KB) or its
;;;;                                first (NAME-KA, where the operands do not commute): ra is the other one
;;;;   OP:8 imm:16 ra:8 k:32        a store of the constant K at ra + imm (NAME-KV)
;;;;   OP:8 rb:8 0:8 rd:8 k:32      a load into rd, or a store of rb, at the address K (NAME-AK)
;;;;   OP:8 v:24 k:32               a store of the constant V (signed) at the address K (NAME-AV)
;;;;   OP:8 0:6 s:2 ra:8 rd:8 k:32  a load into rd at ra * 2^s + K (NAME-AX)
;;;;   OP:8 rb:8 ra:8 0:6 s:2 k:32  a store of rb there (NAME-AX)
;;;;
;;;; On a host whose immediates are of 16 bits (:narrow-constants, CB_HAS_WIN in CMakeLists.txt) each operation's window is there
;;;; with a constant that fits one too, for the search to find the one instruction of it: signed (-KS, -AS) and unsigned
;;;; (-KU, -AU), and a shift with its count (-KN). Which are of use the plans' prices say (winpass.lisp).
;;;;
;;;;   OP:8 0:8 ra:8 rd:8 0:16 k:16  (a count in the low 6 bits or 5)
;;;;
;;;; rd is where the bitcode's own instructions have it, so what reads that field alone reads a window right.
;;;; Loaded before the executor (src/isa/cbc/exec.lisp), whose decoder and semantics then hold the windows too.

(in-package :isa.cbc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *cbc-windows* nil
    "((NAME BASE OPERAND FIELD) ...): each window, the instruction it is made from and what it holds in the place of an operand: a
     register field of BASE its constant is for, or an address, :AK a constant, :AV one with a constant stored and :AX a scaled register and a constant.
     FIELD the constant's: nil 32 bits, signed; (:S N) or (:U N) N bits, signed or not")

  (defparameter *window-operators*
    '(+ - * logand logior logxor lognot ash wrap sext if = /= < <= > >= reg)
    "the operators of an integer value a window is made of")

  (defun window-narrow-p () "has the host immediates of 16 bits?" (member :narrow-constants (core::build-features)))

  (defun window-open (x)
    "X, an instruction's form, with the bitcode's own macros (DST, SRC, SSRC) expanded"
    (cond ((atom x) x)
          ((and (symbolp (car x)) (eq (symbol-package (car x)) (find-package :isa.cbc)) (macro-function (car x)))
           (window-open (macroexpand-1 x)))
          ((and (window-narrow-p) (eq (car x) '-) (every #'integerp (cdr x))) (apply #'- (cdr x)))
          (t (mapcar #'window-open x))))

  (defun window-width (insn) "the width in bits INSN's word names" (ash 8 (ldb (byte 4 52) (insn-match insn))))

  (defun window-integer-p (x)
    (or (atom x)
        (and (member (car x) *window-operators*) (every #'window-integer-p (cdr x)))))

  (defun window-value (insn)
    "the value INSN writes to rd when it is one of ra and rb and nothing else, an integer operation's; else nil"
    (let ((x (and (null (cdr (insn-body insn))) (window-open (first (insn-body insn))))))
      (and (consp x) (eq (first x) 'set-reg) (equal (mapcar #'first (insn-fields insn)) '(rd ra rb))
           (window-integer-p (fourth x))
           (fourth x))))

  (defun window-address (x)
    "the address of the one access of X, an instruction's form, when it is ra and an immediate; else nil"
    (labels ((find-in (y) (cond ((atom y) nil)
                                ((member (car y) '(mem set-mem)) (third y))
                                (t (some #'find-in (cdr y))))))
      (let ((a (find-in x))) (and (consp a) (equal a '(+ (reg gpr ra) (sext 16 imm))) a))))

  (defun window-commutes-p (value)
    "does VALUE keep on samples when ra and rb change places? (It says which windows are worth a name, no more)"
    (let ((fn (eval `(function (lambda (ra rb) ,(subst 'ra '(reg gpr ra) (subst 'rb '(reg gpr rb) value :test #'equal)
                                                       :test #'equal)))))
          (vs '(0 1 2 5 63 #x80 #xFFFFFFFF #x80000000 #x123456789ABCDEF0 #xFFFFFFFFFFFFFFFF)))
      (every (lambda (a) (every (lambda (b) (= (funcall fn a b) (funcall fn b a))) vs)) vs)))

  (defun window-tidy (x)
    "X, a window's value, as an instruction with an immediate would be described, for the search to know the host's: under
     a wrap of W bits the operands of + - * and the bitwise operations need no wrap of W or more of their own, and a
     comparison has its constant (K, in what holds no register) second"
    (labels ((k-p (y) (and (consp y) (not (reads y)) (holds y)))
             (reads (y) (and (consp y) (or (eq (car y) 'reg) (some #'reads (cdr y)))))
             (holds (y) (or (eq y 'k) (and (consp y) (some #'holds (cdr y)))))
             (bare (w y)
               (cond ((atom y) y)
                     ((and (eq (car y) 'wrap) (integerp (second y)) (>= (second y) w)) (bare w (third y)))
                     ((member (car y) '(+ - * logand logior logxor))
                      (cons (car y) (mapcar (lambda (z) (bare w z)) (cdr y))))
                     (t (walk y))))
             (walk (y)
               (cond ((atom y) y)
                     ((and (eq (car y) 'wrap) (integerp (second y)) (consp (third y))
                           (member (car (third y)) '(+ - * logand logior logxor)))
                      (list 'wrap (second y) (bare (second y) (third y))))
                     ((and (assoc (car y) '((< . >) (<= . >=))) (k-p (second y)))
                      (list (cdr (assoc (car y) '((< . >) (<= . >=)))) (walk (third y)) (walk (second y))))
                     (t (cons (car y) (mapcar #'walk (cdr y)))))))
      (walk x)))

  (defun search-form (x y) "is X a part of Y?" (or (equal x y) (and (consp y) (some (lambda (z) (search-form x z)) y))))

  (defun window-list ()
    "each window -> (NAME BASE OPERAND FIELD SHAPE BODY): SHAPE its fields after the opcode"
    (let ((k '(wrap 64 (sext 32 k))) (out nil))
      (flet ((win (insn operand suffix shape body)
               (push (list (intern (format nil "~A-~A" (symbol-name (insn-name insn)) suffix) :isa.cbc)
                           (insn-name insn) operand nil shape body)
                     out))
             ;; V with a constant of FIELD's bits as OPERAND, the other register ra
             (narrow (insn v operand suffix field)
               (let* ((n (second field)) (c (if (eq (first field) :s) `(wrap 64 (sext ,n k)) 'k))
                      (x (if (eq operand 'rb)
                             (subst c '(reg gpr rb) v :test #'equal)
                             (subst '(reg gpr ra) '(reg gpr rb) (subst c '(reg gpr ra) v :test #'equal) :test #'equal))))
                 (push (list (intern (format nil "~A-~A" (symbol-name (insn-name insn)) suffix) :isa.cbc)
                             (insn-name insn) operand field
                             (format nil "00000000 ra:8 rd:8 ~A k:~D" (make-string (- 32 n) :initial-element #\0) n)
                             `(set-reg gpr rd ,(window-tidy x)))
                       out)))
             (count-bits (v w)                    ; those of a shift's count that the instruction reads, else nil
               (and (search-form `(logand (reg gpr rb) ,(1- w)) v) (integer-length (1- w)))))
        (dolist (i (isa-insn-list 'cbc) (nreverse out))
          (let ((v (window-value i)) (b (and (null (cdr (insn-body i))) (window-open (first (insn-body i))))))
            (cond
              ;; the operations of 32 and 64 bits
              ((and v (>= (window-width i) 32) (count-bits v (window-width i)))
               (narrow i v 'rb "KN" (list :u (count-bits v (window-width i)))))
              ((and v (>= (window-width i) 32))
               (win i 'rb "KB" "00000000 ra:8 rd:8 k:32" `(set-reg gpr rd ,(window-tidy (subst k '(reg gpr rb) v :test #'equal))))
               (unless (window-commutes-p v)
                 (win i 'ra "KA" "00000000 ra:8 rd:8 k:32"
                      `(set-reg gpr rd ,(window-tidy (subst '(reg gpr ra) '(reg gpr rb)
                                                            (subst k '(reg gpr ra) v :test #'equal) :test #'equal)))))
               (when (window-narrow-p)
                 (loop for (kind suffix) in '((:s "S") (:u "U"))
                       do (narrow i v 'rb (format nil "K~A" suffix) (list kind 16))
                          (unless (window-commutes-p v) (narrow i v 'ra (format nil "A~A" suffix) (list kind 16))))))
              ;; a store, but one another thread orders (atomic.lisp)
              ((and (consp b) (eq (first b) 'set-mem) (find 'imm (insn-fields i) :key #'first)
                    (find 'rb (insn-fields i) :key #'first))
               (win i 'rb "KV" "imm:16 ra:8 k:32" (subst k '(reg gpr rb) b :test #'equal))))
            ;; an access at a known address, or at a scaled register and a constant
            (let ((a (and (consp b) (window-address b))) (load (find 'rd (insn-fields i) :key #'first)))
              (when a
                (win i :ak "AK" (if load "00000000 00000000 rd:8 k:32" "rb:8 00000000 00000000 k:32")
                     (subst '(sext 32 k) a b :test #'equal))
                (unless load
                  (win i :av "AV" "v:24 k:32" (subst '(wrap 64 (sext 24 v)) '(reg gpr rb) (subst '(sext 32 k) a b :test #'equal)
                                                     :test #'equal)))
                (win i :ax "AX" (if load "000000 s:2 ra:8 rd:8 k:32" "rb:8 ra:8 000000 s:2 k:32")
                     (subst '(+ (ash (reg gpr ra) s) (sext 32 k)) a b :test #'equal)))))))))

  (defconstant +window-op+ #x60 "the first window's opcode"))

(defmacro define-cbc-windows ()
  (let ((ws (window-list)))
    (when (> (+ +window-op+ (length ws)) 256) (error "~D windows, past the opcodes from ~D" (length ws) +window-op+))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *cbc-windows* ',(mapcar (lambda (w) (subseq w 0 4)) ws)))
       ,@(loop for (name base operand nil shape body) in ws for op from +window-op+
               collect `(definsn cbc ,name ,(format nil "~A ~A" (cbc-bits op 8) shape)
                          (:doc ,(format nil "~(~A~) with a constant for ~(~A~)" base operand))
                          ,body)))))

(define-cbc-windows)
