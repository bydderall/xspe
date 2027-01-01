;;;; arith.lisp - .NET CIL arithmetic, bitwise operations, shifts, conversions and comparisons.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ECMA-335 III.1.5 and the instructions' own clauses in III.3. The first meaning is the one on 64 bits; :i4 and
;;;; :r are given where 32-bit integers or F values mean something else (defcil.lisp). F arithmetic rounds to
;;;; nearest, ties to even (I.12.1.3), each operation in its operands' own format, and a NaN result is the kit's
;;;; default NaN: the standard does not say which NaN.

(in-package :isa.cil)

(defmacro low32 (x) "the int32 X in its slot form" `(wrap 64 (sext 32 ,x)))

(defcil add (a b)
  (:i4 (low32 (wrap 64 (+ a b))))
  (:r (fadd fmt :rne a b))
  (wrap 64 (+ a b)))

(defcil sub (a b)
  (:i4 (low32 (wrap 64 (- a b))))
  (:r (fsub fmt :rne a b))
  (wrap 64 (- a b)))

(defcil mul (a b)
  (:i4 (low32 (wrap 64 (* a b))))
  (:r (fmul fmt :rne a b))
  (wrap 64 (* a b)))

(defcil div (a b)
  (:i4 (:trap ((= (wrap 32 b) 0) :div-zero)
              ((and (= (wrap 32 a) #x80000000) (= (wrap 32 b) #xFFFFFFFF)) :overflow))
       (wrap 64 (truncate (sext 32 a) (sext 32 b))))
  (:r (fdiv fmt :rne a b))
  (:trap ((= b 0) :div-zero)
         ((and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF)) :overflow))
  (wrap 64 (truncate (sext 64 a) (sext 64 b))))

(defcil div.un (a b)
  (:i4 (:trap ((= (wrap 32 b) 0) :div-zero))
       (low32 (truncate (wrap 32 a) (wrap 32 b))))
  (:trap ((= b 0) :div-zero))
  (truncate a b))

;;; rem on F values (III.3.55) is a - n * b with n the quotient truncated towards zero, as C's fmod. The IEEE
;;; remainder takes the nearest n: where its sign is not the dividend's, n is one too far from zero. The sum is exact
;;; because its value, the truncated remainder, is always a value of the format.
(defmacro frem-truncated (fmt a b)
  `(let ((rest (frem ,fmt ,a ,b)))
     (cond ((fnan-p ,fmt rest) rest)
           ((or (fzero-p ,fmt rest) (= (fsign ,fmt rest) (fsign ,fmt ,a))) (fcopysign ,fmt rest ,a))
           (t (fadd ,fmt :rne rest (fcopysign ,fmt ,b ,a))))))

(defcil rem (a b)
  (:i4 (:trap ((= (wrap 32 b) 0) :div-zero)
              ((and (= (wrap 32 a) #x80000000) (= (wrap 32 b) #xFFFFFFFF)) :overflow))
       (wrap 64 (rem (sext 32 a) (sext 32 b))))
  (:r (frem-truncated fmt a b))
  (:trap ((= b 0) :div-zero)
         ((and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF)) :overflow))
  (wrap 64 (rem (sext 64 a) (sext 64 b))))

(defcil rem.un (a b)
  (:i4 (:trap ((= (wrap 32 b) 0) :div-zero))
       (low32 (rem (wrap 32 a) (wrap 32 b))))
  (:trap ((= b 0) :div-zero))
  (rem a b))

(defcil and (a b)
  (logand a b))

(defcil or (a b)
  (logior a b))

(defcil xor (a b)
  (logxor a b))

;;; a count of the value's width or more leaves the result unspecified (III.3.58 to 60): it is taken modulo the width
(defcil shl (a b)
  (:i4 (low32 (wrap 64 (ash (wrap 32 a) (logand b 31)))))
  (wrap 64 (ash a (logand b 63))))

(defcil shr (a b)
  (:i4 (wrap 64 (ash (sext 32 a) (- (logand b 31)))))
  (wrap 64 (ash (sext 64 a) (- (logand b 63)))))

(defcil shr.un (a b)
  (:i4 (low32 (ash (wrap 32 a) (- (logand b 31)))))
  (wrap 64 (ash a (- (logand b 63)))))

(defcil neg (a)
  (:i4 (low32 (wrap 64 (- a))))
  (:r (fneg fmt a))
  (wrap 64 (- a)))

(defcil not (a)
  (lognot a))

;;; ---- conversions (III.3.27 to 29) ---------------------------------------------------------------
;;; From an F value conv truncates towards zero; where the result does not fit, III.3.27 leaves it unspecified and
;;; the one here is the nearest value of int64 (int32 for conv.i4, uint64 for conv.u8 and conv.u), cut to the type.

(defmacro f-to-int (fmt a lo hi) `(wrap 64 (fcvt-to-int ,fmt :rtz ,a ,lo ,hi)))
(defmacro f-to-i32 (fmt a) `(f-to-int ,fmt ,a ,(- (ash 1 31)) ,(1- (ash 1 31))))
(defmacro f-to-i64 (fmt a) `(f-to-int ,fmt ,a ,(- (ash 1 63)) ,(1- (ash 1 63))))
(defmacro f-to-u64 (fmt a) `(f-to-int ,fmt ,a 0 ,(1- (ash 1 64))))
(defmacro f-to-f (to from a) (if (eq to from) a `(fcvt ,to ,from :rne ,a)))

(defcil conv.i1 (a)
  (:r (wrap 64 (sext 8 (f-to-i32 fmt a))))
  (wrap 64 (sext 8 a)))

(defcil conv.i2 (a)
  (:r (wrap 64 (sext 16 (f-to-i32 fmt a))))
  (wrap 64 (sext 16 a)))

(defcil conv.i4 (a)
  (:r (low32 (f-to-i32 fmt a)))
  (wrap 64 (sext 32 a)))

(defcil conv.i8 (a)
  (:r (f-to-i64 fmt a))
  a)

(defcil conv.u1 (a)
  (:r (wrap 8 (f-to-i32 fmt a)))
  (wrap 8 a))

(defcil conv.u2 (a)
  (:r (wrap 16 (f-to-i32 fmt a)))
  (wrap 16 a))

(defcil conv.u4 (a)
  (:r (low32 (f-to-i64 fmt a)))
  (wrap 64 (sext 32 a)))

(defcil conv.u8 (a)
  (:i4 (wrap 32 a))
  (:r (f-to-u64 fmt a))
  a)

(defcil conv.r4 (a)
  (:r (f-to-f :f32 fmt a))
  (int-to-f :f32 :rne (sext 64 a)))

(defcil conv.r8 (a)
  (:r (f-to-f :f64 fmt a))
  (int-to-f :f64 :rne (sext 64 a)))

(defcil conv.r.un (a)
  (:i4 (int-to-f :f64 :rne (wrap 32 a)))
  (:r (f-to-f :f64 fmt a))
  (int-to-f :f64 :rne a))

;;; native int is int32 or int64, by the model's width
(defmacro define-native-conversions ()
  (if (= (cil-model-ptr-bytes) 8)
      '(progn
         (defcil conv.i (a) (:r (f-to-i64 fmt a)) a)
         (defcil conv.u (a) (:i4 (wrap 32 a)) (:r (f-to-u64 fmt a)) a))
      '(progn
         (defcil conv.i (a) (:r (low32 (f-to-i32 fmt a))) (wrap 64 (sext 32 a)))
         (defcil conv.u (a) (:r (low32 (f-to-i64 fmt a))) (wrap 64 (sext 32 a))))))
(define-native-conversions)

;;; conv.ovf.T takes a signed operand, conv.ovf.T.un an unsigned one; both raise when T cannot hold the value
;;; (III.3.28, III.3.29), a NaN and an infinity among them.
(defmacro defconv-ovf (type bits signed)
  (let* ((lo (if signed (- (ash 1 (1- bits))) 0))
         (hi (1- (ash 1 (if signed (1- bits) bits))))
         (slot (cond ((= bits 64) 'a) ((and (= bits 32) (not signed)) '(low32 a)) (t `(wrap 64 ,(if signed `(sext ,bits a) `(wrap ,bits a))))))
         (from-f `(:r (:trap ((fnan-p fmt a) :overflow)
                             ((let ((i (fcvt-to-int fmt :rtz a ,(1- lo) ,(1+ hi)))) (or (< i ,lo) (> i ,hi))) :overflow))
                      (let ((a (f-to-int fmt a ,lo ,hi))) ,slot)))
         (name (format nil "CONV.OVF.~A" type)))
    `(progn
       (defcil ,(intern name :isa.cil) (a)
         ,from-f
         (:trap ((or (< (sext 64 a) ,lo) ,@(when (< hi (1- (ash 1 63))) `((> (sext 64 a) ,hi)))) :overflow))
         ,slot)
       (defcil ,(intern (concatenate 'string name ".UN") :isa.cil) (a)
         (:i4 ,@(when (< hi (1- (ash 1 32))) `((:trap ((> (wrap 32 a) ,hi) :overflow))))
              (let ((a (wrap 32 a))) ,slot))
         ,from-f
         ,@(when (< hi (1- (ash 1 64))) `((:trap ((> a ,hi) :overflow))))
         ,slot))))

(defconv-ovf i1 8 t)
(defconv-ovf u1 8 nil)
(defconv-ovf i2 16 t)
(defconv-ovf u2 16 nil)
(defconv-ovf i4 32 t)
(defconv-ovf u4 32 nil)
(defconv-ovf i8 64 t)
(defconv-ovf u8 64 nil)
(defmacro define-native-ovf ()
  (let ((bits (* 8 (cil-model-ptr-bytes)))) `(progn (defconv-ovf i ,bits t) (defconv-ovf u ,bits nil))))
(define-native-ovf)

(defcil ckfinite (a)
  (:r (:trap ((or (fnan-p fmt a) (finf-p fmt a)) :not-finite))
      a)
  (:trap (t :illegal))
  a)

;;; ---- arithmetic with an overflow check ----------------------------------------------------------

(defcil add.ovf (a b)
  (:i4 (:trap ((/= (sext 32 (wrap 64 (+ a b))) (+ (sext 32 a) (sext 32 b))) :overflow))
       (low32 (wrap 64 (+ a b))))
  (:trap ((and (= (bit-at a 63) (bit-at b 63))
               (/= (bit-at (wrap 64 (+ a b)) 63) (bit-at a 63)))
          :overflow))
  (wrap 64 (+ a b)))

(defcil add.ovf.un (a b)
  (:i4 (:trap ((> (+ (wrap 32 a) (wrap 32 b)) #xFFFFFFFF) :overflow))
       (low32 (wrap 64 (+ a b))))
  (:trap ((< (wrap 64 (+ a b)) a) :overflow))
  (wrap 64 (+ a b)))

(defcil sub.ovf (a b)
  (:i4 (:trap ((/= (sext 32 (wrap 64 (- a b))) (- (sext 32 a) (sext 32 b))) :overflow))
       (low32 (wrap 64 (- a b))))
  (:trap ((and (/= (bit-at a 63) (bit-at b 63))
               (/= (bit-at (wrap 64 (- a b)) 63) (bit-at a 63)))
          :overflow))
  (wrap 64 (- a b)))

(defcil sub.ovf.un (a b)
  (:i4 (:trap ((< (wrap 32 a) (wrap 32 b)) :overflow))
       (low32 (wrap 64 (- a b))))
  (:trap ((< a b) :overflow))
  (wrap 64 (- a b)))

(defcil mul.ovf (a b)
  (:i4 (:trap ((/= (sext 32 (wrap 64 (* a b))) (* (sext 32 a) (sext 32 b))) :overflow))
       (low32 (wrap 64 (* a b))))
  (:trap ((and (/= a 0)
               (/= b 0)
               (or (and (= a #x8000000000000000) (= b #xFFFFFFFFFFFFFFFF))
                   (and (= b #x8000000000000000) (= a #xFFFFFFFFFFFFFFFF))
                   (/= (truncate (sext 64 (wrap 64 (* a b))) (sext 64 a)) (sext 64 b))))
          :overflow))
  (wrap 64 (* a b)))

(defcil mul.ovf.un (a b)
  (:i4 (:trap ((> (* (wrap 32 a) (wrap 32 b)) #xFFFFFFFF) :overflow))
       (low32 (wrap 64 (* a b))))
  (:trap ((and (/= b 0) (> a (truncate #xFFFFFFFFFFFFFFFF b))) :overflow))
  (wrap 64 (* a b)))

;;; ---- comparisons --------------------------------------------------------------------------------
;;; A condition is given once, for a comparison and for the branches on it. On F values the first form is false when
;;; the operands are unordered and the .un form true (III.3.21 to 26; the branches of III.3.5 to 14 are defined by
;;; these). On 32-bit operands both order as on 64 bits, except an address beside a native int: only the low half counts.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cil-conditions*
    ;; name, test on integers of W bits, test on F values
    '((:eq    (= (wrap w a) (wrap w b))   (= (feq fmt a b) 1))
      (:gt    (> (sext w a) (sext w b))   (= (flt fmt b a) 1))
      (:gt.un (> (wrap w a) (wrap w b))   (or (= (flt fmt b a) 1) (= (funord fmt a b) 1)))
      (:lt    (< (sext w a) (sext w b))   (= (flt fmt a b) 1))
      (:lt.un (< (wrap w a) (wrap w b))   (or (= (flt fmt a b) 1) (= (funord fmt a b) 1)))
      (:ge    (>= (sext w a) (sext w b))  (= (fle fmt b a) 1))
      (:ge.un (>= (wrap w a) (wrap w b))  (or (= (fle fmt b a) 1) (= (funord fmt a b) 1)))
      (:le    (<= (sext w a) (sext w b))  (= (fle fmt a b) 1))
      (:le.un (<= (wrap w a) (wrap w b))  (or (= (fle fmt a b) 1) (= (funord fmt a b) 1)))
      (:ne.un (/= (wrap w a) (wrap w b))  (= (feq fmt a b) 0))))

  (defun cil-condition (name w)
    "the test NAME on the slots A and B, integers of W bits; W :f the one on two F values"
    (destructuring-bind (int f) (rest (or (assoc name *cil-conditions*) (error "no CIL condition ~S" name)))
      (if (eq w :f)
          f
          ;; a slot has 64 bits: no mask is written for them
          (subst w 'w (if (= w 64) (subst 'a '(wrap w a) (subst 'b '(wrap w b) int :test #'equal) :test #'equal) int))))))

(defmacro defcompare (name condition)
  `(defcil ,name (a b)
     (:i4 (if ,(cil-condition condition 32) 1 0))
     (:r (if ,(cil-condition condition :f) 1 0))
     (if ,(cil-condition condition 64) 1 0)))

(defcompare ceq    :eq)
(defcompare cgt    :gt)
(defcompare cgt.un :gt.un)
(defcompare clt    :lt)
(defcompare clt.un :lt.un)
