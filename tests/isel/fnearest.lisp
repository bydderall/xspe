;;;; fnearest.lisp - a result rounded once to binary32, read from the binary64 result to nearest (src/core/fnearest.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; First the integer half, by SAT for every 64-bit d: the exact result is d, or lies above or below it by less than
;;;; the step of a double, and what rounding it to odd says of the single (its value, whether it is inexact, whether it
;;;; was rounded away from zero) is what d alone says. Then the same without each part of the guard, which must not hold.
;;;; Then the facts of the prover, FP-NEAREST-FACTS, on samples of the primitives, and how many of the samples meet
;;;; each side of them: a fact whose case no sample meets would hold for nothing. Between them the single alone, for a build
;;;; that keeps no float flags, over all of its wider guard, and the operands that are their register for a single.

(in-package :isel)

(let* ((d '(:reg d))
       (odd `(if (= s 0) ,d (if (= s 1) (logior ,d 1) (logior (wrap 64 (- ,d 1)) 1))))
       (single `(fcvt :f32 :f64 :rne ,d)) (back `(fcvt :f64 :f32 :rne ,single))
       (goals (list (list "the single" `(fcvt :f32 :f64 :rne ,odd) single)
                    (list "is it inexact" `(b2i (/= (logand (fflags fcvt :f32 :f64 :rne ,odd) 16) 0)) `(b2i (/= ,back ,d)))
                    (list "is it rounded away from zero" `(b2i (/= (fcvt :f32 :f64 :rne ,odd) (fcvt :f32 :f64 :rtz ,odd)))
                          `(b2i (> ,back ,d)))
                    (list "no overflow and no underflow" `(logand (fflags fcvt :f32 :f64 :rne ,odd :tiny :before) 12) 0))))
  (flet ((field (lo hi) `(<= ,lo (bit-field ,d 52 11) ,hi))
         (ask (title assume)
           (format t "~A:~{ ~A: ~(~A~)~^,~}~%" title
                   (loop for (name guest host) in goals
                         append (list name (first (prove-same guest host :fields '((s . 2)) :assume assume)))))))
    (ask "every d of the fields 897 to 1149 that is neither a single nor halfway, or exact"
         `(and ,(field 897 1149) (or (/= (logand ,d #x0FFFFFFF) 0) (= s 0))))
    (ask "a single or halfway, not exact" (field 897 1149))
    (ask "field 896" `(and ,(field 896 896) (or (/= (logand ,d #x0FFFFFFF) 0) (= s 0))))
    (ask "field 1150" `(and ,(field 1150 1150) (or (/= (logand ,d #x0FFFFFFF) 0) (= s 0))))))

;; the value alone (FP-NEAREST-VALUE-WRITES): no upper bound but the infinities, and only a halfway point left out
(let* ((d '(:reg d)) (odd `(if (= s 0) ,d (if (= s 1) (logior ,d 1) (logior (wrap 64 (- ,d 1)) 1)))))
  (flet ((ask (title assume)
           (format t " ~A: ~(~A~)" title
                   (first (prove-same `(fcvt :f32 :f64 :rne ,odd) `(fcvt :f32 :f64 :rne ,d) :fields '((s . 2)) :assume assume))))
         (halfway (test) `(,test (logand ,d #x1FFFFFFF) #x10000000)))
    (format t "the single alone:")
    (ask "fields 897 to 2046, not halfway" `(and (<= 897 (bit-field ,d 52 11) 2046) ,(halfway '/=)))
    (ask "halfway" `(and (<= 897 (bit-field ,d 52 11) 2046) ,(halfway '=)))
    (ask "field 896, not halfway" `(and (= (bit-field ,d 52 11) 896) ,(halfway '/=)))
    (terpri)))

;; an operand that is its register for a single (FP-SINGLE-OPERANDS): a factor rounded to 25 bits, also where a choice
;; stands before it, whose test may hold NIL as an instruction's own has; not the lower half of a register, which is that for a double too, not a magnitude, and not a function of two registers or of a field too
(let* ((c '(:reg c)) (cut `(wrap 64 (+ (logand ,c #xFFFFFFFFF8000000) (logand ,c #x8000000)))))
  (flet ((of (x) (multiple-value-list (fp-single-operands `(((:reg r) . (fmul :f64 :rtz (:reg a) ,x)))))))
    (let ((*print-pretty* nil))
      (format t "a factor of 25 bits: ~(~S~), for a single: ~(~A~), for each double: ~(~A~)~%" (of cut)
              (first (prove-same cut c :assume `(= (logand ,c #x1FFFFFFF) 0))) (first (prove-same cut c))))
    (format t "another operand is its register: ~{~:[no~;yes~]~^, ~}~%"
            (mapcar (lambda (x) (second (of x))) `((if (if (= (bit-field ,c 52 11) 0) (/= (bit-field ,c 0 52) 0) nil) ,c ,cut) ,c (wrap 64 ,c) (wrap 63 ,c) (logxor ,cut (logand (:reg b) 1)) (wrap 64 (ash ,cut (- h))))))))

;; an integer of 64 bits as a double: what FP-ORDINARY-RESULT says of it, from the number converted back, is what the
;; conversion's own flags say, for every integer whose number is not 2^63; without that bound, and with the direction
;; read of the two integers alone, not so
(let* ((i '(:reg i)) (x `(sext 64 ,i)) (v `(int-to-f :f64 :rne ,x)) (map (nth-value 4 (core::fp-ordinary-result v)))
       (away (cdr (assoc `(/= ,v (int-to-f :f64 :rtz ,x)) map :test #'equal))))
  (flet ((ask (title test assume)
           (format t " ~A: ~(~A~)" title (first (prove-same `(b2i ,(car test)) `(b2i ,(cdr test)) :assume assume)))))
    (format t "an integer as a double:")
    (ask "is it inexact" (first map) `(/= ,v #x43E0000000000000))
    (ask "is it rounded away from zero" (third map) `(/= ,v #x43E0000000000000))
    (ask "the same where it is 2^63" (third map) `(= ,v #x43E0000000000000))
    (ask "the integers' order alone" (cons (car (third map)) (third away)) `(/= ,v #x43E0000000000000))
    (terpri)))

(let ((r (fexact-differences (fp-nearest-pairs 'x 'y 'z))))
  (format t "the prover's facts: ~D of ~D samples differ~%" (car r) (cdr r)))
(let ((seed 20261231))
  (flet ((next () (setq seed (logand (+ (* seed 6364136223846793005) 1442695040888963407) (1- (ash 1 64)))) (ash seed -32)))
    (dolist (name '(fadd fsub fmul fdiv fsqrt ffma))
      (let ((counts (list 0 0 0 0 0 0)) (ops (remove name (fp-nearest-operations 'x 'y 'z) :key #'car :test-not #'eq)))
        (dolist (op ops)
          (let* ((d `(,(car op) :f64 :rne ,@(cdddr op)))
                 (fn (eval `(function (lambda (x y z)
                                        (declare (ignorable x y z))
                                        (let ((d ,d))
                                          (list (<= 897 (bit-field d 52 11) 1149) (= (logand d #x0FFFFFFF) 0)
                                                (= (logand (fflags ,@op) 16) 0) (= ,op d) (= ,(fp-nearest-inexact op 'd) 0)
                                                (= (wrap 63 d) 0) (= ,(fp-nearest-no-zero op 'd) 0))))))))
            (loop repeat 200
                  do (destructuring-bind (in near exact same says zero zero-said) (funcall fn (next) (next) (next))
                       (when (and zero zero-said) (incf (fifth counts)))
                       (when (and zero (not exact)) (incf (sixth counts)))
                       (when in
                         (when (and near exact) (incf (first counts)) (when says (incf (second counts))))
                         (when (and near (not exact)) (incf (third counts)))
                         (unless same (incf (fourth counts))))))))
        (format t "~(~A~): a single or halfway, exact ~:[never~;yes~], said so ~:[never~;yes~], inexact ~:[never~;yes~]; ~
                   toward zero another ~:[never~;yes~]; an exact zero ~:[never~;yes~], a zero of another ~:[never~;yes~]~%"
                name (plusp (first counts)) (plusp (second counts)) (plusp (third counts)) (plusp (fourth counts))
                (plusp (fifth counts)) (plusp (sixth counts)))))))
