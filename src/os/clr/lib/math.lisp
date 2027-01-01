;;;; math.lisp - Math, MathF, BitOperations, Convert, BitConverter, Buffer and Random.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A double's function is src/lib/libc's (mathbind.lisp); a float's is the same one rounded to a float.

(in-package :os.clr)

;;; ---- Math and MathF ---------------------------------------------------------------------------------------------

(defmacro defclr-math-all ()
  "the methods of every integer type"
  `(progn
     ,@(loop for (nil shape nil signed) in *int-prims*
             append
             `((defclr-method "System.Math" "Max" ((a ,shape) (b ,shape)) ,shape (:static) (if (> a b) a b))
               (defclr-method "System.Math" "Min" ((a ,shape) (b ,shape)) ,shape (:static) (if (< a b) a b))
               (defclr-method "System.Math" "Clamp" ((x ,shape) (low ,shape) (high ,shape)) ,shape (:static)
                 (when (> low high) (throw-new :argument "The minimum cannot be greater than the maximum."))
                 (cond ((< x low) low) ((> x high) high) (t x)))
               ,@(when (= signed 1)
                   `((defclr-method "System.Math" "Sign" ((x ,shape)) :i4 (:static) (cond ((< x 0) -1) ((> x 0) 1) (t 0)))
                     (defclr-method "System.Math" "Abs" ((x ,shape)) ,shape (:static)
                       (when (= x ,(fifth (find shape *int-prims* :key #'second)))
                         (throw-new :overflow "Negating the minimum value of a twos complement number is invalid."))
                       (if (< x 0) (- x) x))))))
     ,@(loop for (shape fmt class) in '((:r4 :f32 "System.Math") (:r8 :f64 "System.Math") (:r4 :f32 "System.MathF"))
             append
             `((defclr-method ,class "Max" ((a ,shape) (b ,shape)) ,shape (:static) (fmax ,fmt a b))
               (defclr-method ,class "Min" ((a ,shape) (b ,shape)) ,shape (:static) (fmin ,fmt a b))
               (defclr-method ,class "Abs" ((x ,shape)) ,shape (:static) (fabs ,fmt x))
               (defclr-method ,class "Sign" ((x ,shape)) :i4 (:static)
                 (when (= (funord ,fmt x x) 1) (throw-new :arithmetic "Function does not accept floating point Not-a-Number values."))
                 (- (flt ,fmt 0 x) (flt ,fmt x 0)))
               ,@(when (string= class "System.Math")
                   `((defclr-method ,class "Clamp" ((x ,shape) (low ,shape) (high ,shape)) ,shape (:static)
                       (when (= (flt ,fmt high low) 1) (throw-new :argument "The minimum cannot be greater than the maximum."))
                       (cond ((= (flt ,fmt x low) 1) low) ((= (flt ,fmt high x) 1) high) (t x)))))))))
(defclr-math-all)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *math-functions*
    ;; the method, its arguments, its form on doubles
    '(("Sin" (x) (libc::lc-sin x)) ("Cos" (x) (libc::lc-cos x)) ("Tan" (x) (libc::lc-tan x))
      ("Asin" (x) (libc::lc-asin x)) ("Acos" (x) (libc::lc-acos x)) ("Atan" (x) (libc::lc-atan x))
      ("Atan2" (x y) (libc::lc-atan2 x y)) ("Sinh" (x) (libc::lc-sinh x)) ("Cosh" (x) (libc::lc-cosh x))
      ("Tanh" (x) (libc::lc-tanh x)) ("Asinh" (x) (libc::lc-asinh x)) ("Acosh" (x) (libc::lc-acosh x))
      ("Atanh" (x) (libc::lc-atanh x)) ("Exp" (x) (libc::lc-exp x)) ("Log" (x) (libc::lc-log x))
      ("Log2" (x) (libc::lc-log2 x)) ("Log10" (x) (libc::lc-log10 x)) ("Pow" (x y) (libc::lc-pow x y))
      ("Cbrt" (x) (libc::lc-cbrt x)) ("Log" (x y) (log-of-base x y)) ("IEEERemainder" (x y) (frem :f64 x y))))
  (defparameter *math-exact*
    ;; those that IEEE 754 rounds correctly in the format itself
    '(("Sqrt" (x) (fsqrt fmt :rne x)) ("Floor" (x) (fround-int fmt :rdn x)) ("Ceiling" (x) (fround-int fmt :rup x))
      ("Truncate" (x) (fround-int fmt :rtz x)) ("Round" (x) (fround-int fmt :rne x))
      ("CopySign" (x y) (fcopysign fmt x y)) ("FusedMultiplyAdd" (x y z) (ffma fmt :rne x y z)))))

(defun log-of-base (x base)
  "Math.Log(x, base)"
  (declare (type u64 x base))
  (cond ((= (funord :f64 x base) 1) #xFFF8000000000000)
        ((= base (fconst :f64 1)) #xFFF8000000000000)
        ((and (/= x (fconst :f64 1)) (or (= (feq :f64 base 0) 1) (= base #x7FF0000000000000))) #xFFF8000000000000)
        (t (fdiv :f64 :rne (libc::lc-log x) (libc::lc-log base)))))

(defmacro defclr-math-reals ()
  `(progn
     ,@(loop for (name args form) in *math-functions*
             collect `(defclr-method "System.Math" ,name ,(loop for a in args collect (list a :r8)) :r8 (:static) ,form)
             collect `(defclr-method "System.MathF" ,name ,(loop for a in args collect (list a :r4)) :r4 (:static)
                        (let ,(loop for a in args collect `(,a (fcvt :f64 :f32 :rne ,a)))
                          (declare (type u64 ,@args))
                          (fcvt :f32 :f64 :rne ,form))))
     ,@(loop for (name args form) in *math-exact*
             collect `(defclr-method "System.Math" ,name ,(loop for a in args collect (list a :r8)) :r8 (:static) ,(subst :f64 'fmt form))
             collect `(defclr-method "System.MathF" ,name ,(loop for a in args collect (list a :r4)) :r4 (:static) ,(subst :f32 'fmt form)))))
(defclr-math-reals)

(defhelper round-real ((x u64) (digits s32) (mode s32)) u64
  "X with DIGITS digits after the point, by the MidpointRounding MODE"
  (when (or (< digits 0) (> digits 15)) (throw-new :range "Rounding digits must be between 0 and 15, inclusive."))
  (when (or (< mode 0) (> mode 4)) (throw-new :argument "The value is not a MidpointRounding."))
  (if (= (flt :f64 (fabs :f64 x) (fconst :f64 10000000000000000)) 0)
      x
      (let ((p (fconst :f64 1)) (y x))
        (declare (type u64 p y))
        (dotimes (i digits) (setq p (fmul :f64 :rne p (fconst :f64 10))))
        (when (> digits 0) (setq y (fmul :f64 :rne x p)))
        (setq y (case mode
                  (0 (fround-int :f64 :rne y)) (1 (fround-int :f64 :rna y)) (2 (fround-int :f64 :rtz y))
                  (3 (fround-int :f64 :rdn y)) (t (fround-int :f64 :rup y))))
        (if (> digits 0) (fdiv :f64 :rne y p) y))))
(defclr-method "System.Math" "Round" ((x :r8) (digits :i4)) :r8 (:static) (round-real cpu x digits 0))
(defclr-method "System.Math" "Round" ((x :r8) (mode "System.MidpointRounding")) :r8 (:static) (round-real cpu x 0 mode))
(defclr-method "System.Math" "Round" ((x :r8) (digits :i4) (mode "System.MidpointRounding")) :r8 (:static) (round-real cpu x digits mode))
(defclr-method "System.MathF" "Round" ((x :r4) (digits :i4)) :r4 (:static)
  (when (> digits 6) (throw-new :range))
  (fcvt :f32 :f64 :rne (chk (round-real cpu (fcvt :f64 :f32 :rne x) digits 0))))

(defclr-method "System.Math" "DivRem" ((a :i4) (b :i4) (result (:ref :i4))) :i4 (:static)
  (when (= b 0) (throw-new :div-zero))
  (when (and (= b -1) (= a -2147483648)) (throw-new :overflow))
  (wr32 result (wrap 32 (rem a b)))
  (truncate a b))
(defclr-method "System.Math" "DivRem" ((a :i8) (b :i8) (result (:ref :i8))) :i8 (:static)
  (when (= b 0) (throw-new :div-zero))
  (when (and (= b -1) (= a (- (ash 1 63)))) (throw-new :overflow))
  (wr64 result (wrap 64 (rem a b)))
  (truncate a b))
(defclr-method "System.Math" "BigMul" ((a :i4) (b :i4)) :i8 (:static) (* a b))

;;; ---- BitOperations ----------------------------------------------------------------------------------------------

(defmacro defclr-bit-operations ()
  `(progn
     ,@(loop for (shape w) in '((:u4 32) (:u8 64))
             append
             `((defclr-method "System.Numerics.BitOperations" "PopCount" ((x ,shape)) :i4 (:static) (popcnt ,w x))
               (defclr-method "System.Numerics.BitOperations" "LeadingZeroCount" ((x ,shape)) :i4 (:static) (clz ,w x))
               (defclr-method "System.Numerics.BitOperations" "TrailingZeroCount" ((x ,shape)) :i4 (:static) (ctz ,w x))
               (defclr-method "System.Numerics.BitOperations" "Log2" ((x ,shape)) :i4 (:static) (if (= x 0) 0 (- (integer-length x) 1)))
               (defclr-method "System.Numerics.BitOperations" "IsPow2" ((x ,shape)) :bool (:static) (if (= (popcnt ,w x) 1) 1 0))
               (defclr-method "System.Numerics.BitOperations" "RotateLeft" ((x ,shape) (offset :i4)) ,shape (:static)
                 (rotl ,w x (logand offset ,(- w 1))))
               (defclr-method "System.Numerics.BitOperations" "RotateRight" ((x ,shape) (offset :i4)) ,shape (:static)
                 (rotl ,w x (logand (- offset) ,(- w 1))))))))
(defclr-bit-operations)

;;; ---- Convert ----------------------------------------------------------------------------------------------------

(defhelper conv-int ((v u64) (from-unsigned u32) (bytes u32) (signed u32)) u64
  "the integer V, a u64 with FROM-UNSIGNED else an s64, as one of BYTES bytes, or an OverflowException"
  (let ((big (if (and (= from-unsigned 1) (>= v (ash 1 63))) 1 0)) (x (sext 64 v)) (bits (* 8 bytes)))
    (declare (type u32 big bits) (type s64 x))
    (if (= signed 1)
        (when (or (= big 1) (and (< bytes 8) (let ((top (ash x (- (- bits 1))))) (and (/= top 0) (/= top -1)))))
          (throw-new :overflow))
        (when (or (and (= big 0) (< x 0)) (and (< bytes 8) (/= (ash v (- bits)) 0)))
          (throw-new :overflow)))
    v))

(defhelper conv-real ((d u64) (bytes u32) (signed u32)) u64
  "the double D rounded to an integer, halves to even"
  (let* ((r (fround-int :f64 :rne d)) (bits (if (= signed 1) (- (* 8 bytes) 1) (* 8 bytes)))
         (limit (wrap 64 (ash (+ 1023 bits) 52))))                     ; 2^BITS
    (declare (type u64 r limit) (type u32 bits))
    (when (or (= (flt :f64 r limit) 0)
              (= (flt :f64 r (if (= signed 1) (fneg :f64 limit) 0)) 1))
      (throw-new :overflow))
    (if (= signed 1)
        (wrap 64 (fcvt-to-int :f64 :rtz r -9223372036854775808 9223372036854775807))
        (fcvt-to-int :f64 :rtz r 0 #xFFFFFFFFFFFFFFFF))))

(defhelper conv-text ((s u32) (bytes u32) (signed u32)) u64
  "the String S as an integer; null is 0"
  (when (= s 0) (ret 0))
  (chk (throw-parse cpu (parse-integer-units (w+ s 8) (len-of s) 7 bytes signed)))
  *num-value*)

(defun boxed-number (o)
  "the slot form, 64 bits, of the primitive in the box O"
  (declare (type u32 o))
  (let ((at (data-of o)) (k (prim-kind (type-of o))))
    (declare (type u32 at k))
    (cond ((= k +et-i1+) (wrap 64 (sext 8 (rd8 at)))) ((= k +et-i2+) (wrap 64 (sext 16 (rd16 at))))
          ((= k +et-i4+) (wrap 64 (sext 32 (rd32 at))))
          (t (case (value-bytes (type-of o)) (1 (rd8 at)) (2 (rd16 at)) (4 (rd32 at)) (t (rd64 at)))))))

(defhelper check-number ((o u32)) u32
  "the kind of the box O, which has to be a primitive or an enum"
  (let ((k (prim-kind (type-of o))))
    (declare (type u32 k))
    (when (or (struct-type-p (type-of o)) (ref-type-p (type-of o))) (throw-new :cast "Object must implement IConvertible."))
    k))
(defhelper conv-object ((o u32) (bytes u32) (signed u32)) u64
  (when (= o 0) (ret 0))
  (when (= (fld (type-of o) +typ-kind+) +et-string+) (ret (conv-text cpu o bytes signed)))
  (let ((k (chk (check-number cpu o))))
    (declare (type u32 k))
    (cond ((= k +et-r8+) (conv-real cpu (rd64 (data-of o)) bytes signed))
          ((= k +et-r4+) (conv-real cpu (fcvt :f64 :f32 :rne (rd32 (data-of o))) bytes signed))
          (t (conv-int cpu (boxed-number o) (if (or (= k +et-u8+) (= k +et-u+)) 1 0) bytes signed)))))
(defhelper real-of-object ((o u32)) u64
  "the double of a boxed number or of a String"
  (when (= o 0) (ret 0))
  (when (= (fld (type-of o) +typ-kind+) +et-string+)
    (chk (throw-parse cpu (chk (parse-real-units cpu (w+ o 8) (len-of o) 231 0))))
    (ret *num-value*))
  (let ((k (chk (check-number cpu o))) (v 0))
    (declare (type u32 k) (type u64 v))
    (setq v (boxed-number o))
    (cond ((= k +et-r8+) v)
          ((= k +et-r4+) (fcvt :f64 :f32 :rne (wrap 32 v)))
          ((or (= k +et-u8+) (= k +et-u+)) (int-to-f :f64 :rne v))
          (t (int-to-f :f64 :rne (sext 64 v))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *convert-names*
    '((:i1 "ToSByte") (:u1 "ToByte") (:i2 "ToInt16") (:u2 "ToUInt16") (:i4 "ToInt32") (:u4 "ToUInt32") (:i8 "ToInt64") (:u8 "ToUInt64")
      (:char "ToChar"))))
(defmacro defclr-converts ()
  (let ((ints (mapcar #'second *int-prims*)))
    `(progn
       ;; to an integer, and to a character
       ,@(loop for (to name) in *convert-names*
               for row = (or (find to *int-prims* :key #'second) '("System.Char" :char 2 0))
               for bytes = (third row) for signed = (fourth row)
               append
               `(,@(loop for from in (append ints '(:char))
                         collect `(defclr-method "System.Convert" ,name ((value ,from)) ,to (:static)
                                    (slot-in ,to (chk (conv-int cpu (wrap 64 value) ,(if (eq from :u8) 1 0) ,bytes ,signed)))))
                 (defclr-method "System.Convert" ,name ((value :object)) ,to (:static)
                   (slot-in ,to (chk (conv-object cpu value ,bytes ,signed))))
                 ,@(unless (eq to :char)
                     `((defclr-method "System.Convert" ,name ((value :bool)) ,to (:static) value)
                       (defclr-method "System.Convert" ,name ((value :r8)) ,to (:static) (slot-in ,to (chk (conv-real cpu value ,bytes ,signed))))
                       (defclr-method "System.Convert" ,name ((value :r4)) ,to (:static)
                         (slot-in ,to (chk (conv-real cpu (fcvt :f64 :f32 :rne value) ,bytes ,signed))))
                       (defclr-method "System.Convert" ,name ((value :string)) ,to (:static) (slot-in ,to (chk (conv-text cpu value ,bytes ,signed))))
                       (defclr-method "System.Convert" ,name ((value :string) (provider "System.IFormatProvider")) ,to (:static)
                         (slot-in ,to (chk (conv-text cpu value ,bytes ,signed))))
                       (defclr-method "System.Convert" ,name ((value :string) (from-base :i4)) ,to (:static)
                         (slot-in ,to (chk (parse-base cpu value from-base ,bytes ,signed))))))))
       ;; to a real number and to a Boolean
       ,@(loop for from in ints
               collect `(defclr-method "System.Convert" "ToDouble" ((value ,from)) :r8 (:static) (int-to-f :f64 :rne value))
               collect `(defclr-method "System.Convert" "ToSingle" ((value ,from)) :r4 (:static) (int-to-f :f32 :rne value))
               collect `(defclr-method "System.Convert" "ToBoolean" ((value ,from)) :bool (:static) (if (= value 0) 0 1))
               collect `(defclr-method "System.Convert" "ToString" ((value ,from)) :string (:static)
                          (integer-text cpu (sext 64 (wrap 64 value)) ,@(subseq (find from *int-prims* :key #'second) 2 4) 0))))))
(defclr-converts)
(defclr-method "System.Convert" "ToChar" ((value :string)) :char (:static)
  (when (/= (chk (text-units cpu value)) 1) (throw-new :format "String must be exactly one character long."))
  (char-at value 0))
(defclr-method "System.Convert" "ToDouble" ((value :r8)) :r8 (:static) value)
(defclr-method "System.Convert" "ToDouble" ((value :r4)) :r8 (:static) (fcvt :f64 :f32 :rne value))
(defclr-method "System.Convert" "ToDouble" ((value :bool)) :r8 (:static) (if (= value 0) 0 (fconst :f64 1)))
(defclr-method "System.Convert" "ToDouble" ((value :string)) :r8 (:static) (real-of-object cpu value))
(defclr-method "System.Convert" "ToDouble" ((value :string) (provider "System.IFormatProvider")) :r8 (:static) (real-of-object cpu value))
(defclr-method "System.Convert" "ToDouble" ((value :object)) :r8 (:static) (real-of-object cpu value))
(defclr-method "System.Convert" "ToSingle" ((value :r4)) :r4 (:static) value)
(defclr-method "System.Convert" "ToSingle" ((value :r8)) :r4 (:static) (fcvt :f32 :f64 :rne value))
(defclr-method "System.Convert" "ToSingle" ((value :bool)) :r4 (:static) (if (= value 0) 0 (fconst :f32 1)))
(defhelper single-of-text ((s u32)) u32
  (when (= s 0) (ret 0))
  (chk (throw-parse cpu (chk (parse-real-units cpu (w+ s 8) (len-of s) 231 1))))
  (wrap 32 *num-value*))
(defclr-method "System.Convert" "ToSingle" ((value :string)) :r4 (:static) (single-of-text cpu value))
(defclr-method "System.Convert" "ToSingle" ((value :string) (provider "System.IFormatProvider")) :r4 (:static) (single-of-text cpu value))
(defclr-method "System.Convert" "ToSingle" ((value :object)) :r4 (:static) (fcvt :f32 :f64 :rne (chk (real-of-object cpu value))))
(defclr-method "System.Convert" "ToBoolean" ((value :bool)) :bool (:static) value)
(defclr-method "System.Convert" "ToBoolean" ((value :r8)) :bool (:static) (- 1 (feq :f64 value 0)))
(defclr-method "System.Convert" "ToBoolean" ((value :r4)) :bool (:static) (- 1 (feq :f32 value 0)))
(defhelper bool-of-text ((s u32)) u32
  (let ((v (if (= s 0) 0 (chk (parse-bool cpu s)))))
    (declare (type u32 v))
    (when (= v 2) (throw-new :format "String was not recognized as a valid Boolean."))
    v))
(defclr-method "System.Convert" "ToBoolean" ((value :string)) :bool (:static) (bool-of-text cpu value))
(defclr-method "System.Convert" "ToBoolean" ((value :object)) :bool (:static)
  (when (= value 0) (ret 0))
  (when (= (fld (type-of value) +typ-kind+) +et-string+) (ret (bool-of-text cpu value)))
  (- 1 (feq :f64 (chk (real-of-object cpu value)) 0)))
(defclr-method "System.Convert" "ToString" ((value :string)) :string (:static) value)
(defclr-method "System.Convert" "ToString" ((value :object)) :string (:static) (to-string cpu value))
(defclr-method "System.Convert" "ToString" ((value :object) (provider "System.IFormatProvider")) :string (:static) (to-string cpu value))
(defclr-method "System.Convert" "ToString" ((value :bool)) :string (:static) (if (= value 0) (lit "False") (lit "True")))
(defclr-method "System.Convert" "ToString" ((value :char)) :string (:static) (char-text cpu value))
(defclr-method "System.Convert" "ToString" ((value :r8)) :string (:static) (real-text cpu value 0 0))
(defclr-method "System.Convert" "ToString" ((value :r4)) :string (:static) (real-text cpu value 1 0))

(defhelper check-base ((base s32)) u32
  (unless (or (= base 2) (= base 8) (= base 10) (= base 16)) (throw-new :argument "Invalid Base."))
  (wrap 32 base))
(defhelper parse-base ((s u32) (base s32) (bytes u32) (signed u32)) u64
  "S in base 2, 8, 10 or 16; other than in base 10 its digits are the value's bits"
  (let ((b (chk (check-base cpu base))) (v 0) (i 0) (n (if (= s 0) 0 (len-of s))) (bits (* 8 bytes)))
    (declare (type u32 b i n bits) (type u64 v))
    (when (= s 0) (ret 0))
    (when (= b 10) (ret (conv-text cpu s bytes signed)))
    (when (and (= b 16) (> n 1) (= (char-at s 0) 48) (= (logior (char-at s 1) 32) 120)) (setq i 2))
    (when (>= i n) (throw-new :format "Could not find any recognizable digits."))
    (loop while (< i n) do
      (let* ((c (char-at s i)) (d (cond ((digit-p c) (- c 48)) ((and (>= (logior c 32) 97) (<= (logior c 32) 102)) (- (logior c 32) 87)) (t 99))))
        (declare (type u32 c d))
        (when (>= d b) (throw-new :format "Could not find any recognizable digits."))
        (when (> v (truncate #xFFFFFFFFFFFFFFFF b)) (throw-new :overflow))
        (setq v (wrap 64 (+ (* v b) d))))
      (inc i))
    (when (and (< bytes 8) (/= (ash v (- bits)) 0)) (throw-new :overflow))
    v))
(defhelper text-in-base ((v u64) (base s32) (v10 s64)) u32
  (let ((b (chk (check-base cpu base))) (sb (chk (sb-new cpu))) (n 1) (x v))
    (declare (type u32 b sb n) (type u64 x))
    (cond ((= b 10) (chk (sb-dec cpu sb v10)))
          (t (loop while (>= x b) do (setq x (truncate x b)) (inc n))
             (let ((to (chk (sb-room cpu sb n))))
               (declare (type u32 to))
               (setq x v)
               (loop for k from (- n 1) downto 0 do
                 (let ((d (rem x b)))
                   (declare (type u32 d))
                   (wr16 (+ to (* 2 k)) (if (< d 10) (+ 48 d) (+ 87 d))))
                 (setq x (truncate x b))))
             (set-i4 sb "System.Text.StringBuilder" "_length" n)))
    (sb-string cpu sb)))
(defmacro defclr-to-bases ()
  `(progn ,@(loop for (shape bits) in '((:u1 8) (:i2 16) (:i4 32) (:i8 64))
                  collect `(defclr-method "System.Convert" "ToString" ((value ,shape) (to-base :i4)) :string (:static)
                             (text-in-base cpu (wrap ,bits value) to-base value)))))
(defclr-to-bases)

;; Base64: S. Josefsson, "The Base16, Base32, and Base64 Data Encodings", RFC 4648, 2006, section 4
(defhelper base64-of ((ea u32) (n u32)) u32
  (let ((s (chk (new-string cpu (* 4 (truncate (+ n 2) 3))))) (letters (lit "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")) (k 0))
    (declare (type u32 s letters k))
    (loop for i from 0 below n by 3 do
      (let ((left (- n i)) (w (ash (rd8 (+ ea i)) 16)))
        (declare (type u32 left w))
        (when (> left 1) (setq w (logior w (ash (rd8 (+ ea i 1)) 8))))
        (when (> left 2) (setq w (logior w (rd8 (+ ea i 2)))))
        (set-char-at s k (char-at letters (ash w -18)))
        (set-char-at s (+ k 1) (char-at letters (logand (ash w -12) 63)))
        (set-char-at s (+ k 2) (if (> left 1) (char-at letters (logand (ash w -6) 63)) 61))
        (set-char-at s (+ k 3) (if (> left 2) (char-at letters (logand w 63)) 61))
        (inc k 4)))
    s))
(defclr-method "System.Convert" "ToBase64String" ((bytes (:array :u1))) :string (:static)
  (let ((n (chk (text-units cpu bytes)))) (base64-of cpu (w+ bytes 8) n)))
(defclr-method "System.Convert" "FromBase64String" ((s :string)) (:array :u1) (:static)
  (let ((n (chk (text-units cpu s))) (units 0) (pads 0) (w 0) (k 0) (a 0))
    (declare (type u32 n units pads w k a))
    (dotimes (i n)
      (let ((c (char-at s i)))
        (declare (type u32 c))
        (unless (white-p c) (if (= c 61) (inc pads) (progn (when (> pads 0) (setq pads 9)) (inc units))))))
    (when (or (> pads 2) (/= (rem (+ units pads) 4) 0)) (throw-new :format "The input is not a valid Base-64 string."))
    (setq a (chk (new-array cpu (type-rec "System.Byte") (truncate (* units 3) 4))) units 0)
    (dotimes (i n)
      (let* ((c (char-at s i))
             (d (cond ((and (>= c 65) (<= c 90)) (- c 65)) ((and (>= c 97) (<= c 122)) (- c 71)) ((digit-p c) (+ c 4))
                      ((= c 43) 62) ((= c 47) 63) ((or (= c 61) (white-p c)) 64) (t 99))))
        (declare (type u32 c d))
        (when (= d 99) (throw-new :format "The input is not a valid Base-64 string."))
        (when (< d 64)
          (setq w (logior (wrap 24 (ash w 6)) d))
          (inc units)
          ;; every letter after the first of four ends a byte
          (when (/= (logand units 3) 1)
            (wr8 (+ a 8 k) (wrap 8 (ash w (- (case (logand units 3) (2 4) (3 2) (t 0))))))
            (inc k)))))
    a))

;;; ---- BitConverter and Buffer ------------------------------------------------------------------------------------

(defclr-method "System.BitConverter" ".cctor" () :void (:static) (wr8 (static-at "System.BitConverter" "IsLittleEndian") 1))
(defmacro defclr-bit-converter ()
  `(progn
     ,@(loop for (shape name bytes) in '((:i2 "ToInt16" 2) (:u2 "ToUInt16" 2) (:i4 "ToInt32" 4) (:u4 "ToUInt32" 4) (:i8 "ToInt64" 8)
                                         (:u8 "ToUInt64" 8) (:r4 "ToSingle" 4) (:r8 "ToDouble" 8) (:bool "ToBoolean" 1) (:char "ToChar" 2))
             append
             `((defclr-method "System.BitConverter" "GetBytes" ((value ,shape)) (:array :u1) (:static)
                 (let ((a (chk (new-array cpu (type-rec "System.Byte") ,bytes)))) (mem-set ,shape (+ a 8) value) a))
               (defclr-method "System.BitConverter" ,name ((value (:array :u1)) (start :i4)) ,shape (:static)
                 (let ((n (chk (text-units cpu value))))
                   (declare (type u32 n))
                   (when (or (< start 0) (>= start n)) (throw-new :range))
                   (when (> (+ start ,bytes) n) (throw-new :argument "Destination array is not long enough to copy all the items in the collection."))
                   (mem-get ,shape (+ value 8 start))))))))
(defclr-bit-converter)
(defclr-method "System.BitConverter" "DoubleToInt64Bits" ((value :r8)) :i8 (:static) (sext 64 value))
(defclr-method "System.BitConverter" "Int64BitsToDouble" ((value :i8)) :r8 (:static) (wrap 64 value))
(defclr-method "System.BitConverter" "SingleToInt32Bits" ((value :r4)) :i4 (:static) (sext 32 value))
(defclr-method "System.BitConverter" "Int32BitsToSingle" ((value :i4)) :r4 (:static) (wrap 32 value))
(defclr-method "System.BitConverter" "ToString" ((value (:array :u1))) :string (:static)
  (let ((n (chk (text-units cpu value))) (sb (chk (sb-new cpu))))
    (declare (type u32 n sb))
    (dotimes (i n)
      (when (> i 0) (chk (sb-char cpu sb 45)))
      (chk (sb-hex cpu sb (rd8 (+ value 8 i)) 2 1)))
    (sb-string cpu sb)))

(defhelper byte-length ((a u32)) u32
  (when (= a 0) (throw-new :argument-null))
  (let ((e (elem-of a)))
    (when (or (ref-type-p e) (struct-type-p e)) (throw-new :argument "Object must be an array of primitives."))
    (* (len-of a) (value-bytes e))))
(defclr-method "System.Buffer" "ByteLength" ((array "System.Array")) :i4 (:static) (byte-length cpu array))
(defclr-method "System.Buffer" "BlockCopy" ((from "System.Array") (fi :i4) (to "System.Array") (ti :i4) (count :i4)) :void (:static)
  (let ((fn (chk (byte-length cpu from))) (tn (chk (byte-length cpu to))))
    (declare (type u32 fn tn))
    (when (or (< fi 0) (< ti 0) (< count 0)) (throw-new :range))
    (when (or (> (+ fi count) fn) (> (+ ti count) tn)) (throw-new :argument "Offset and length were out of bounds for the array."))
    (copy-bytes (w+ (elem-row to) ti) (w+ (elem-row from) fi) (wrap 32 count))))

;;; ---- Random -----------------------------------------------------------------------------------------------------
;;; xorshift64*: S. Vigna, "An experimental exploration of Marsaglia's xorshift generators, scrambled", ACM Transactions
;;; on Mathematical Software 42(4), 2016, https://doi.org/10.1145/2845077. The numbers of a seed are not .NET's own

(defun random-next (r)
  "32 random bits"
  (declare (type u32 r))
  (let ((x (get-u8 r "System.Random" "_state")))
    (declare (type u64 x))
    (setq x (logxor x (ash x -12)) x (logxor x (wrap 64 (ash x 25))) x (logxor x (ash x -27)))
    (set-u8 r "System.Random" "_state" x)
    (wrap 32 (ash (wrap 64 (* x #x2545F4914F6CDD1D)) -32))))
(defun random-seed (r seed)
  (declare (type u32 r) (type u64 seed))
  (let ((x (wrap 64 (* (+ seed 1) #x9E3779B97F4A7C15))))
    (set-u8 r "System.Random" "_state" (if (= x 0) 1 x)))
  (dotimes (i 4) (random-next r))
  nil)
(defhelper random-below ((r u32) (n u64)) u64
  "0 to N - 1, each as likely (a value of the last, short run is drawn again)"
  (when (= n 0) (ret 0))
  (let* ((bound #x100000000) (limit (- bound (rem bound n))))
    (declare (type u64 bound limit))
    (loop (let ((x (random-next r))) (declare (type u64 x)) (when (< x limit) (ret (rem x n)))))))
(defun random-real (r)
  "a double from 0 to below 1, of 53 bits"
  (declare (type u32 r))
  (let ((v (logior (ash (ash (random-next r) -5) 26) (ash (random-next r) -6))))
    (declare (type u64 v))
    (fmul :f64 :rne (int-to-f :f64 :rne v) #x3CA0000000000000)))      ; 2^-53
(defclr-method "System.Random" ".ctor" () :void () (random-seed this (wrap 64 (+ (clr-os-utc-ticks) (clr-os-tick-usec) this))))
(defclr-method "System.Random" ".ctor" ((seed :i4)) :void () (random-seed this (wrap 32 seed)))
(defclr-method "System.Random" "Next" () :i4 (:virtual) (wrap 31 (chk (random-below cpu this 2147483647))))
(defclr-method "System.Random" "Next" ((most :i4)) :i4 (:virtual)
  (when (< most 0) (throw-new :range))
  (wrap 31 (chk (random-below cpu this (wrap 32 most)))))
(defclr-method "System.Random" "Next" ((least :i4) (most :i4)) :i4 (:virtual)
  (when (> least most) (throw-new :range))
  (sext 32 (w+ least (wrap 32 (chk (random-below cpu this (wrap 32 (- most least))))))))
(defclr-method "System.Random" "NextDouble" () :r8 (:virtual) (random-real this))
(defclr-method "System.Random" "NextBytes" ((buffer (:array :u1))) :void (:virtual)
  (dotimes (i (chk (text-units cpu buffer))) (wr8 (+ buffer 8 i) (ash (random-next this) -24))))
