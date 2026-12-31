;;;; fflagform.lisp - a float operation's exception flags, said from other values that a machine may have.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (fflags OP FMT RM . ARGS [:tiny WHEN]) (float.lisp) is the five IEEE flags of an operation. A machine that has not
;;;; that word itself may have what gives one of its bits:
;;;;  - underflow with tininess before rounding, from the flags of the same operation rounded toward zero (TINY-TOWARD-ZERO);
;;;;  - a conversion's to an integer, from its value or its operand's pattern, and the inexact flag of a conversion toward
;;;;    zero (CONVERSION-FLAGS), and one's from an integer (INT-CONVERSION-FLAGS).
;;;; Each is true on any guest and host. What a machine has, the caller says by a function; the selector prices the
;;;; spellings and proves what it takes (src/isel/fpflags.lisp).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fexact-flag-parts *directed-flag-ops* *truncated-tiny-case* tiny-toward-zero conversion-flags int-conversion-flags))

  (defun fexact-flag-parts (test)
    "TEST, (/= (logand (fflags OP . ARGS) K) 0) or the same with =, K a flag's bit -> (K, the operation
     (OP . ARGS) without its :tiny tail, that tail's word (:after when none), whether the test is the
     negation); nil for another test"
    (when (and (consp test) (member (car test) '(= /=)) (= (length test) 3) (eql (third test) 0)
               (consp (second test)) (eq (car (second test)) 'logand) (= (length (second test)) 3))
      (let* ((fl (second (second test))) (k (third (second test)))
             (kv (cond ((integerp k) k) ((and (symbolp k) (boundp k)) (symbol-value k)) (t nil))))
        (when (and (member kv '(1 2 4 8 16)) (consp fl) (eq (car fl) 'fflags))
          (let ((tail (member :tiny (cdr fl))))
            (list kv (subseq (cdr fl) 0 (- (length (cdr fl)) (length tail))) (if tail (second tail) :after)
                  (eq (car test) '=)))))))

  ;; ---- underflow before rounding, from the flags toward zero -------------------------------------------

  (defparameter *directed-flag-ops* '(fadd fsub fmul fdiv fsqrt ffma)
    "the operations whose underflow before rounding is that of the same one toward zero (TINY-TOWARD-ZERO)")

  (defparameter *truncated-tiny-case* "tininess after rounding toward zero as tininess before rounding"
    "TINY-TOWARD-ZERO's fact, as a proof that trusts it names it")

  (defun tiny-toward-zero (expr flag-of)
    "EXPR, a choice on the underflow flag, with tininess before rounding, of an operation of *DIRECTED-FLAG-OPS* in any
     mode -> a list of that choice on the flag, in its place, that FLAG-OF ((op fmt mode) args) has of the same operation
     toward zero with tininess after rounding; nil where it has none.
     Let MN be the least normal and x the exact result. Tininess before rounding is |x| < MN; tininess after it, toward
     zero, is |t| < MN, t being x cut to the format's precision with no bound on its exponent. MN is such a value and |t|
     is the greatest one not over |x|, so |t| < MN exactly where |x| < MN. Whether the result is inexact does not depend
     on the mode (IEEE 754-2019 7.5, 7.6). It holds for a fused multiply-add too, whose residual is no single operation"
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (&optional k op tiny negated) (fexact-flag-parts (second expr))
        (when (and (eql k 8) (eq tiny :before) (member (car op) *directed-flag-ops*) (keywordp (third op)))
          (let ((flag (funcall flag-of (subseq op 0 3) (cdddr op))))
            (and flag (list `(if (,(if negated '= '/=) ,flag 0) ,(third expr) ,(fourth expr)))))))))

  ;; ---- a conversion's flags, from its operand -------------------------------------------------------

  (defvar *conversion-last* (make-hash-table :test #'equal) "(FMT RM LO HI) -> CONVERSION-LAST's two patterns")

  (defun conversion-last (fmt rm lo hi)
    "the last patterns of FMT (:f32 or :f64), a positive value's and a negative one's, that convert in RM into [LO, HI],
     LO <= 0 <= HI: a list. A greater magnitude rounds to one no smaller, so past the first that is outside none comes
     back, and the primitive itself (IEEE-TO-INT) says of a pattern on which side it is"
    (let ((key (list fmt rm lo hi)))
      (or (gethash key *conversion-last*)
          (setf (gethash key *conversion-last*)
                (multiple-value-bind (w mag inf frac quiet sign) (ieee-float-bits fmt)
                  (declare (ignore w mag frac quiet))
                  (loop for s in (list 0 sign)
                        collect (let ((in s) (out (logior s inf)))
                                  (loop while (> (- out in) 1)
                                        do (let ((p (ash (+ in out) -1)))
                                             (if (= (ieee-to-int (float-desc fmt) (rounding-form rm) p lo hi 1) +fflag-invalid+)
                                                 (setq out p)
                                                 (setq in p))))
                                  in)))))))

  (defun conversion-flags (expr simp-fn values-of)
    "EXPR, the flags of a FMT value converted to an integer in a mode RM and saturated to [LO, HI], LO <= 0 <= HI,
     (fflags fcvt-to-int FMT RM A LO HI) (IEEE-TO-INT: invalid for a NaN or a value out of range, else inexact where A
     has a fraction), as 1 where it is invalid, else the inexact flag of A converted toward zero to the signed 64-bit
     range: a value with a fraction is below 2^53 in magnitude, in that range. A list. It is invalid
     - for a range within the signed 64-bit one, where a machine's conversion to that one is out of it: VALUES-OF
       (FMT RM A) lists those it has, the least integer where there is no value. The result is made of it too;
     - where a machine has none, where A's pattern is past its sign's last (CONVERSION-LAST), as a NaN's and an
       infinity's are.
     Nil for another form, and for that conversion toward zero itself"
    (when (and (consp expr) (eq (car expr) 'fflags) (eq (second expr) 'fcvt-to-int))
      (let ((parts (fflags-parts expr)) (min64 (- (ash 1 63))) (max64 (1- (ash 1 63))))
        (when parts
          (destructuring-bind (fmt rm lo hi) (cdr (second parts))
            (when (and (member fmt '(:f32 :f64)) (keywordp rm) (<= lo 0 hi)
                       (not (and (eq rm :rtz) (eql lo min64) (eql hi max64))))
              (let* ((a (first (third parts))) (w (fp-format-width fmt)) (bits (funcall simp-fn `(wrap ,w ,a)))
                     (inexact `(logand (fflags fcvt-to-int ,fmt :rtz ,a ,min64 ,max64) 16)))
                (or (when (< (- hi lo) max64)
                      (loop for v in (funcall values-of fmt rm a)
                            collect `(if (> (wrap 64 (- ,v ,lo)) ,(- hi lo)) 1 ,inexact)))
                    (destructuring-bind (positive negative) (conversion-last fmt rm lo hi)
                      (list `(if (> ,bits (if (< ,bits ,(ash 1 (1- w))) ,positive ,negative)) 1 ,inexact)))))))))))

  (defun int-conversion-flags (expr uwidth-fn)
    "EXPR, (fflags int-to-f FMT RM I), as the same to nearest, and of an unsigned 64-bit I (UWIDTH-FN gives a width) as
     those of the signed conversion, halved with its lost bit kept where I is 2^63 or more: a list"
    (when (and (consp expr) (eq (car expr) 'fflags) (eq (second expr) 'int-to-f))
      (let ((parts (fflags-parts expr)))
        (when parts
          (destructuring-bind (fmt rm) (cdr (second parts))
            (let* ((i (first (third parts)))
                   (u (funcall uwidth-fn i))
                   (out nil))
              (unless (eq rm :rne)
                (push `(fflags int-to-f ,fmt :rne ,i) out))
              (when (and (eql u 64) (not (and (consp i) (eq (car i) 'sext))))
                (push `(if (< (sext 64 ,i) 0)
                           (fflags int-to-f ,fmt :rne (logior (ash ,i -1) (logand ,i 1)))
                           (fflags int-to-f ,fmt :rne (sext 64 ,i)))
                      out))
              out))))))
)
