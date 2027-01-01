;;;; num.lisp - numbers as text and text as numbers: the standard and the custom format strings, and Parse.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A number to be written is a row of decimal digits and the place of its point (*ND*, *ND-N*, *ND-POINT*). A double's
;;;; exact digits come of integer arithmetic on limbs of 10^9: m 2^e is an integer for e >= 0, and m 5^-e / 10^-e
;;;; otherwise. The shortest digits that read back as the same double are the shortest decimal in the interval that
;;;; rounds to it: G. L. Steele Jr. and J. L. White, "How to print floating-point numbers accurately", PLDI 1990,
;;;; https://doi.org/10.1145/93542.93559; R. G. Burger and R. K. Dybvig, "Printing floating-point numbers quickly and
;;;; accurately", PLDI 1996, https://doi.org/10.1145/231379.231397. Here the interval's two ends are written out in
;;;; full and compared digit by digit.
;;;;
;;;; The formats are those of the invariant culture ("Standard numeric format strings" and "Custom numeric format
;;;; strings", learn.microsoft.com/dotnet/standard/base-types). Reading a real is LIB's HOST-STRTOD.

(in-package :os.clr)

(declaim (type (simple-array u32 (128)) *big*) (type u32 *big-n*)
         (type (simple-array u8 (1200)) *nd* *nd-hi* *nd-lo*)
         (type u32 *nd-n* *nd-neg*) (type s32 *nd-point*))
(defparameter *big* (make-array 128 :element-type 'u32 :initial-element 0) "an integer in limbs of 10^9, the lowest first")
(defparameter *big-n* 0)
(defparameter *nd* (make-array 1200 :element-type 'u8 :initial-element 0) "the digits, the first not 0")
(defparameter *nd-hi* (make-array 1200 :element-type 'u8 :initial-element 0) "the digits of the interval's upper end")
(defparameter *nd-lo* (make-array 1200 :element-type 'u8 :initial-element 0) "and of its lower end")
(defparameter *nd-n* 0 "how many; 0 for the number 0")
(defparameter *nd-point* 0 "the value is 0.D1D2... times 10^this")
(defparameter *nd-neg* 0 "1 for a minus sign")

;;; ---- digits -----------------------------------------------------------------------------------------------------

(defun big-times (k)
  "*BIG* times K < 2^32"
  (declare (type u32 k))
  (lets ((carry u64 0))
    (dotimes (i *big-n*)
      (let ((x (+ (* (aref *big* i) k) carry)))
        (declare (type u64 x))
        (setf (aref *big* i) (wrap 32 (rem x 1000000000)))
        (setq carry (truncate x 1000000000))))
    (loop while (> carry 0) do
      (setf (aref *big* *big-n*) (wrap 32 (rem carry 1000000000)))
      (setq *big-n* (+ *big-n* 1) carry (truncate carry 1000000000))))
  nil)

(defun big-set (m e)
  "*BIG* := m 2^e, or m 5^-e for e < 0"
  (declare (type u64 m) (type s32 e))
  (setq *big-n* 0)
  (loop while (> m 0) do
    (setf (aref *big* *big-n*) (wrap 32 (rem m 1000000000)))
    (setq *big-n* (+ *big-n* 1) m (truncate m 1000000000)))
  (let ((k (abs e)))
    (declare (type s32 k))
    (if (>= e 0)
        (progn (loop while (>= k 29) do (big-times 536870912) (setq k (- k 29)))
               (when (> k 0) (big-times (wrap 32 (ash 1 k)))))
        (progn (loop while (>= k 13) do (big-times 1220703125) (setq k (- k 13)))
               (loop while (> k 0) do (big-times 5) (setq k (- k 1))))))
  nil)

(defmacro big-out (to width)
  "the digits of *BIG* to the array TO, with zeros before them up to WIDTH; the value is the digits written"
  `(let ((total (* 9 *big-n*)) (w ,width))
     (declare (type u32 total w))
     (when (> total w) (setq w total))
     (dotimes (i (- w total)) (setf (aref ,to i) 0))
     (dotimes (i *big-n*)
       (let ((limb (aref *big* i)) (at (- w (* 9 i))))
         (declare (type u32 limb at))
         (dotimes (k 9)
           (setf (aref ,to (- at 1 k)) (rem limb 10))
           (setq limb (truncate limb 10)))))
     w))

(defun nd-trim (n)
  "*ND-N* := N less the zeros at the end"
  (declare (type u32 n))
  (loop while (and (> n 0) (= (aref *nd* (- n 1)) 0)) do (setq n (- n 1)))
  (setq *nd-n* n)
  nil)

(defun nd-strip (n point)
  "the N digits in *ND* have their point after POINT of them: drop the zeros before and behind"
  (declare (type u32 n) (type s32 point))
  (lets ((s u32 0))
    (loop while (and (< s n) (= (aref *nd* s) 0)) do (setq s (+ s 1)))
    (when (> s 0) (dotimes (i (- n s)) (setf (aref *nd* i) (aref *nd* (+ i s)))))
    (nd-trim (- n s))
    (setq *nd-point* (if (= *nd-n* 0) 0 (- point s))))
  nil)

(defun nd-integer (v)
  "the digits of V"
  (declare (type u64 v))
  (big-set v 0)
  (let ((n (big-out *nd* 0))) (nd-strip n n))
  nil)

(defmacro with-binary64 ((m e bits single) &body body)
  "M 2^E is the magnitude of the finite double, or float with SINGLE, of BITS"
  `(lets ((field s32 (if (= ,single 1) (logand (ash ,bits -23) 255) (logand (ash ,bits -52) 2047)))
          (,m u64 (if (= ,single 1) (logand ,bits #x7FFFFF) (logand ,bits #xFFFFFFFFFFFFF)))
          (,e s32 (- (if (= field 0) 1 field) (if (= ,single 1) 150 1075))))
     (when (> field 0) (setq ,m (logior ,m (if (= ,single 1) #x800000 #x10000000000000))))
     ,@body))

(defun nd-exact (bits single)
  "every digit of the finite number of BITS"
  (declare (type u64 bits) (type u32 single))
  (with-binary64 (m e bits single)
    (setq *nd-neg* (wrap 32 (logand (ash bits (if (= single 1) -31 -63)) 1)))
    (big-set m e)
    (let ((n (big-out *nd* 0)))
      (declare (type u32 n))
      (nd-strip n (+ n (if (< e 0) e 0)))))
  nil)

(defun nd-round (n)
  "round to the first N digits, a half away from 0"
  (declare (type s32 n))
  (cond ((< n 0) (setq *nd-n* 0 *nd-point* 0))
        ((< n *nd-n*)
         (let ((up (>= (aref *nd* n) 5)) (i n))
           (declare (type s32 i))
           (when up
             (loop while (and (> i 0) (= (aref *nd* (- i 1)) 9)) do (setq i (- i 1)))
             (if (= i 0)
                 (progn (setf (aref *nd* 0) 1) (setq *nd-point* (+ *nd-point* 1) n 1))
                 (progn (setf (aref *nd* (- i 1)) (+ 1 (aref *nd* (- i 1)))) (setq n i))))
           (nd-trim n)
           (when (= *nd-n* 0) (setq *nd-point* 0)))))
  nil)

(defun nd-shortest (bits single)
  "the fewest digits that read back as the finite number of BITS, and of those the nearest to it"
  (declare (type u64 bits) (type u32 single))
  (with-binary64 (m e bits single)
    (setq *nd-neg* (wrap 32 (logand (ash bits (if (= single 1) -31 -63)) 1)))
    (when (= m 0) (setq *nd-n* 0 *nd-point* 0) (return-from nd-shortest nil))
    ;; the ends are half way to the neighbours: 4m +- 2 in units of 2^(e-2), and the lower neighbour of a power of two
    ;; is half as far
    (lets ((even u32 (wrap 32 (- 1 (logand m 1)))) (ee s32 (- e 2)) (w u32 0) (s u32 0) (n u32 0) (hi-tail u32 0)
           (lo-tail u32 0) (up u32 0) (down u32 0) (cmp-hi s32 0) (cmp-lo s32 0) (round-up u32 0))
      (big-set (+ (* 4 m) 2) ee)
      (setq w (big-out *nd-hi* 0))
      (big-set (- (* 4 m) (if (and (> field 1) (= m (if (= single 1) #x800000 #x10000000000000))) 1 2)) ee)
      (big-out *nd-lo* w)
      (big-set (* 4 m) ee)
      (big-out *nd* w)
      (loop while (= (aref *nd* s) 0) do (setq s (+ s 1)))
      ;; the digits after which each end has only zeros
      (setq hi-tail w lo-tail w)
      (loop while (and (> hi-tail 0) (= (aref *nd-hi* (- hi-tail 1)) 0)) do (setq hi-tail (- hi-tail 1)))
      (loop while (and (> lo-tail 0) (= (aref *nd-lo* (- lo-tail 1)) 0)) do (setq lo-tail (- lo-tail 1)))
      ;; what stands before the first digit of the number decides nothing but the upper end
      (dotimes (i s) (when (> (aref *nd-hi* i) 0) (setq cmp-hi 1)))
      (setq n s)
      (loop
        (when (= cmp-hi 0) (setq cmp-hi (- (aref *nd-hi* n) (aref *nd* n))))
        (when (= cmp-lo 0) (setq cmp-lo (- (aref *nd* n) (aref *nd-lo* n))))
        (setq n (+ n 1))
        ;; cut after N digits: is it at least the lower end? One more in the last place: at most the upper end?
        (setq down (if (or (> cmp-lo 0) (and (= even 1) (<= lo-tail n))) 1 0)
              up (if (and (> cmp-hi 0) (or (= even 1) (> hi-tail n))) 1 0))
        (when (or (= down 1) (= up 1) (= n w)) (return)))
      ;; the nearer of the two when both will do
      (when (< n w)
        (let ((d (aref *nd* n)) (rest 0))
          (declare (type u32 d rest))
          (loop for i from (+ n 1) below w do (when (> (aref *nd* i) 0) (setq rest 1)))
          (setq round-up (if (or (> d 5) (and (= d 5) (or (= rest 1) (= (logand (aref *nd* (- n 1)) 1) 1)))) 1 0))
          (when (= down 0) (setq round-up 1))
          (when (= up 0) (setq round-up 0))))
      (let ((point (+ w (if (< ee 0) ee 0))))
        (declare (type s32 point))
        (when (= round-up 1)
          (let ((i n))
            (declare (type u32 i))
            (loop while (and (> i 0) (= (aref *nd* (- i 1)) 9)) do
              (setf (aref *nd* (- i 1)) 0)
              (setq i (- i 1)))
            (if (= i 0)
                ;; 99.. became 100..: a digit more before the point
                (progn (setf (aref *nd* 0) 1) (setq point (+ point 1)))
                (setf (aref *nd* (- i 1)) (+ 1 (aref *nd* (- i 1)))))))
        (nd-strip n point))))
  nil)

;;; ---- the standard formats ---------------------------------------------------------------------------------------

(defmacro nd-digit (i) "digit I, 0 past the end" `(if (< ,i *nd-n*) (+ 48 (aref *nd* ,i)) 48))

(defhelper sb-fixed ((sb u32) (places u32) (group u32)) u32
  "the digits as a fixed-point number with PLACES digits after the point; GROUP 1 puts commas between thousands"
  (nd-round (+ *nd-point* places))
  (if (<= *nd-point* 0)
      (chk (sb-char cpu sb 48))
      (dotimes (i *nd-point*)
        (when (and (= group 1) (> i 0) (= (rem (- *nd-point* i) 3) 0)) (chk (sb-char cpu sb 44)))
        (chk (sb-char cpu sb (nd-digit i)))))
  (when (> places 0)
    (chk (sb-char cpu sb 46))
    (dotimes (k places)
      (let ((i (+ *nd-point* k)))
        (declare (type s32 i))
        (chk (sb-char cpu sb (if (< i 0) 48 (nd-digit i)))))))
  0)

(defhelper sb-exponent ((sb u32) (mark u32) (e s32) (digits u32) (plus u32)) u32
  (chk (sb-char cpu sb mark))
  (cond ((< e 0) (chk (sb-char cpu sb 45)))
        ((= plus 1) (chk (sb-char cpu sb 43))))
  (sb-udec cpu sb (wrap 64 (abs e)) digits))

(defhelper sb-scientific ((sb u32) (places s32) (mark u32) (edigits u32)) u32
  "d.ddd and an exponent; PLACES -1 writes the digits there are"
  (when (>= places 0) (nd-round (+ places 1)))
  (chk (sb-char cpu sb (nd-digit 0)))
  (let ((n (if (< places 0) (- *nd-n* 1) places)))
    (declare (type s32 n))
    (when (> n 0)
      (chk (sb-char cpu sb 46))
      (dotimes (k n) (chk (sb-char cpu sb (nd-digit (+ k 1)))))))
  (sb-exponent cpu sb mark (if (= *nd-n* 0) 0 (- *nd-point* 1)) edigits 1))

(defhelper sb-general ((sb u32) (most s32) (mark u32)) u32
  "the digits there are, with an exponent when more than MOST stand before the point, or four zeros after it"
  (when (and (> *nd-n* 0) (or (> *nd-point* most) (< *nd-point* -3)))
    (ret (sb-scientific cpu sb -1 mark 2)))
  (let ((places (- *nd-n* *nd-point*)))
    (declare (type s32 places))
    (sb-fixed cpu sb (if (< places 0) 0 places) 0)))

(declaim (type u32 *fmt-kind*) (type s32 *fmt-prec*))
(defparameter *fmt-kind* 0 "a standard format's letter, 0 for a custom format")
(defparameter *fmt-prec* -1 "its precision, -1 without one")

(defun read-format (fmt)
  "the String FMT, 0 or empty for G, to *FMT-KIND* and *FMT-PREC*"
  (declare (type u32 fmt))
  (setq *fmt-kind* 71 *fmt-prec* -1)
  (when (and (/= fmt 0) (> (len-of fmt) 0))
    (lets ((c u32 (char-at fmt 0)) (n u32 (len-of fmt)) (v s32 0))
      (if (and (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))) (<= n 10))
          (progn
            (setq *fmt-kind* c)
            (loop for i from 1 below n do
              (let ((d (char-at fmt i)))
                (declare (type u32 d))
                (when (or (< d 48) (> d 57)) (setq *fmt-kind* 0) (return-from read-format nil))
                (setq v (+ (* v 10) (- d 48)))))
            (when (> n 1) (setq *fmt-prec* (if (> v 999) 999 v))))
          (setq *fmt-kind* 0))))
  nil)

(defhelper bad-format () u32 (throw-new :format "Format specifier was invalid."))

(defhelper sb-standard ((sb u32) (most s32)) u32
  "the digits in the standard format read last; MOST is G's limit without a precision"
  (let* ((kind *fmt-kind*) (prec *fmt-prec*) (up (logand kind #xDF)) (lower (logand kind 32)))
    (declare (type u32 kind up lower) (type s32 prec))
    (cond ((= up 71)                                                  ; G
           (when (> prec 0) (nd-round prec) (setq most prec))
           (when (= *nd-neg* 1) (chk (sb-char cpu sb 45)))
           (sb-general cpu sb most (logior 69 lower)))
          ((= up 70) (when (= *nd-neg* 1) (chk (sb-char cpu sb 45)))  ; F
           (sb-fixed cpu sb (if (< prec 0) 2 prec) 0))
          ((= up 78) (when (= *nd-neg* 1) (chk (sb-char cpu sb 45)))  ; N
           (sb-fixed cpu sb (if (< prec 0) 2 prec) 1))
          ((= up 69) (when (= *nd-neg* 1) (chk (sb-char cpu sb 45)))  ; E
           (sb-scientific cpu sb (if (< prec 0) 6 prec) kind 3))
          ((= up 80) (when (= *nd-neg* 1) (chk (sb-char cpu sb 45)))  ; P
           (when (> *nd-n* 0) (setq *nd-point* (+ *nd-point* 2)))
           (chk (sb-fixed cpu sb (if (< prec 0) 2 prec) 1))
           (sb-lit sb " %"))
          ((= up 67)                                                  ; C: the invariant culture's sign of no currency
           (let ((neg *nd-neg*))
             (when (= neg 1) (chk (sb-char cpu sb 40)))
             (chk (sb-char cpu sb #xA4))
             (chk (sb-fixed cpu sb (if (< prec 0) 2 prec) 1))
             (when (= neg 1) (chk (sb-char cpu sb 41)))
             0))
          (t (bad-format cpu)))))

;;; ---- the custom formats -----------------------------------------------------------------------------------------

(defun section-end (fmt at)
  "the place of the ; that ends the section of FMT at AT, or its length"
  (declare (type u32 fmt at))
  (lets ((n u32 (len-of fmt)) (quote-char u32 0))
    (loop while (< at n) do
      (let ((c (char-at fmt at)))
        (declare (type u32 c))
        (cond ((/= quote-char 0) (when (= c quote-char) (setq quote-char 0)))
              ((or (= c 34) (= c 39)) (setq quote-char c))
              ((= c 92) (inc at))
              ((= c 59) (return))))
      (inc at))
    (if (> at n) n at)))

(defhelper sb-custom ((sb u32) (fmt u32)) u32
  "the digits in the custom format FMT: 0 # . , % and literal text, in up to three sections"
  (lets ((a u32 0) (b u32 (section-end fmt 0)) (n u32 (len-of fmt)) (neg u32 *nd-neg*) (i u32 0) (c u32 0) (q u32 0)
         (before u32 0) (after u32 0) (zeros-before u32 0) (zeros-after u32 0) (point u32 0) (comma u32 0) (group u32 0)
         (scale s32 0) (k s32 0) (left s32 0) (first u32 1))
    ;; the section: positive;negative;zero
    (when (< b n)
      (let* ((a2 (+ b 1)) (b2 (section-end fmt a2)))
        (declare (type u32 a2 b2))
        (cond ((and (= *nd-n* 0) (< b2 n)) (setq a (+ b2 1) b (section-end fmt a)))
              ((and (= neg 1) (> *nd-n* 0) (> b2 a2)) (setq a a2 b b2 neg 0)))))
    ;; what the section has
    (setq i a)
    (loop while (< i b) do
      (setq c (char-at fmt i))
      (cond ((/= q 0) (when (= c q) (setq q 0)))
            ((or (= c 34) (= c 39)) (setq q c))
            ((= c 92) (inc i))
            ((= c 37) (setq scale (+ scale 2)))
            ((= c #x2030) (setq scale (+ scale 3)))
            ((= c 46) (when (= point 0) (setq point 1) (when (= comma 1) (setq scale (- scale 3) comma 0))))
            ((= c 44) (when (and (= point 0) (> before 0)) (setq comma 1)))
            ((or (= c 48) (= c 35))
             (when (= comma 1) (setq group 1 comma 0))
             (if (= point 0)
                 (progn (inc before) (when (or (= c 48) (> zeros-before 0)) (inc zeros-before)))
                 (progn (inc after) (when (= c 48) (setq zeros-after after)))))
            ((and (or (= c 69) (= c 101)) (< (+ i 1) b)
                  (or (= (char-at fmt (+ i 1)) 48) (= (char-at fmt (+ i 1)) 43) (= (char-at fmt (+ i 1)) 45)))
             (throw-new :not-supported "A custom format with an exponent.")))
      (inc i))
    (when (= comma 1) (setq scale (- scale 3)))
    (when (> *nd-n* 0) (setq *nd-point* (+ *nd-point* scale)))
    (nd-round (+ *nd-point* after))
    (when (and (= neg 1) (> *nd-n* 0)) (chk (sb-char cpu sb 45)))
    ;; the digits before the point, more than the places when there are more
    (setq left (if (> *nd-point* zeros-before) *nd-point* zeros-before))
    (setq i a q 0 point 0 k (if (> left before) left before))
    (loop while (< i b) do
      (setq c (char-at fmt i))
      (cond ((/= q 0) (if (= c q) (setq q 0) (chk (sb-char cpu sb c))))
            ((or (= c 34) (= c 39)) (setq q c))
            ((= c 92) (inc i) (when (< i b) (chk (sb-char cpu sb (char-at fmt i)))))
            ((= c 44) nil)
            ((= c 46)
             (when (= point 0)
               (setq point 1 k 0)
               (when (or (> zeros-after 0) (and (> after 0) (> *nd-n* *nd-point*))) (chk (sb-char cpu sb 46)))))
            ((or (= c 48) (= c 35))
             (if (= point 0)
                 ;; the first place takes the digits that have none
                 (let ((count (if (= first 1) (+ 1 (- k before)) 1)))
                   (declare (type s32 count))
                   (setq first 0)
                   (dotimes (j count)
                     (when (<= k left)
                       (let ((d (- *nd-point* k)))
                         (declare (type s32 d))
                         (chk (sb-char cpu sb (if (< d 0) 48 (nd-digit d))))
                         (when (and (= group 1) (> k 1) (= (rem (- k 1) 3) 0)) (chk (sb-char cpu sb 44)))))
                     (setq k (- k 1))))
                 (let ((d (+ *nd-point* k)))
                   (declare (type s32 d))
                   (when (or (< k zeros-after) (< d *nd-n*)) (chk (sb-char cpu sb (if (< d 0) 48 (nd-digit d)))))
                   (setq k (+ k 1)))))
            (t (chk (sb-char cpu sb c))))
      (inc i))
    0))

;;; ---- a number as a String ---------------------------------------------------------------------------------------

(defhelper sb-integer ((sb u32) (v s64) (bytes u32) (signed u32) (fmt u32)) u32
  "append the integer V of BYTES bytes, unsigned (V its 64 bits) without SIGNED, in the format FMT"
  (lets ((neg u32 (if (and (= signed 1) (< v 0)) 1 0)) (mag u64 (if (= neg 1) (wrap 64 (- v)) (wrap 64 v))) (up u32 0))
    (read-format fmt)
    (setq up (logand *fmt-kind* #xDF))
    (cond ((and (= up 71) (< *fmt-prec* 1))
           (when (= neg 1) (chk (sb-char cpu sb 45)))
           (ret (sb-udec cpu sb mag 1)))
          ((= up 68)                                                   ; D
           (when (= neg 1) (chk (sb-char cpu sb 45)))
           (ret (sb-udec cpu sb mag (if (< *fmt-prec* 1) 1 (wrap 32 *fmt-prec*)))))
          ((= up 88)                                                   ; X: the value's own bytes
           (ret (sb-hex cpu sb (if (= bytes 8) (wrap 64 v) (logand (wrap 64 v) (- (ash 1 (* 8 bytes)) 1)))
                        (if (< *fmt-prec* 1) 1 (wrap 32 *fmt-prec*)) (if (= *fmt-kind* 88) 1 0))))
          ((= up 66)                                                   ; B
           (let* ((x (if (= bytes 8) (wrap 64 v) (logand (wrap 64 v) (- (ash 1 (* 8 bytes)) 1))))
                  (n (max 1 (integer-length x) *fmt-prec*)))
             (declare (type u64 x) (type s32 n))
             (loop for i from (- n 1) downto 0 do
               (chk (sb-char cpu sb (if (> i 63) 48 (+ 48 (logand (ash x (- i)) 1))))))
             (ret 0))))
    (nd-integer mag)
    (setq *nd-neg* neg)
    (if (= *fmt-kind* 0) (sb-custom cpu sb fmt) (sb-standard cpu sb 20))))

(defhelper sb-real ((sb u32) (bits u64) (single u32) (fmt u32)) u32
  "append the double, or float with SINGLE, of BITS in the format FMT"
  (lets ((mag u64 (if (= single 1) (logand bits #x7FFFFFFF) (logand bits #x7FFFFFFFFFFFFFFF)))
         (inf u64 (if (= single 1) #x7F800000 #x7FF0000000000000)) (neg u32 (if (= mag bits) 0 1)) (up u32 0)
         (most s32 (if (= single 1) 7 15)))
    (when (> mag inf) (ret (sb-lit sb "NaN")))
    (when (= mag inf) (ret (if (= neg 1) (sb-lit sb "-Infinity") (sb-lit sb "Infinity"))))
    (read-format fmt)
    (setq up (logand *fmt-kind* #xDF))
    (when (= up 82) (setq *fmt-kind* (logior 71 (logand *fmt-kind* 32)) *fmt-prec* -1 up 71))     ; R is G's shortest
    (when (or (= up 68) (= up 88) (= up 66)) (ret (bad-format cpu)))
    (if (and (= up 71) (< *fmt-prec* 1))
        (progn
          (nd-shortest bits single)
          ;; 15 (7) digits before an exponent is used, or all there are when they are more
          (when (> *nd-n* most) (setq most (sext 32 (wrap 32 *nd-n*)))))
        (nd-exact bits single))
    (if (= *fmt-kind* 0)
        (progn
          ;; a custom format has the 15 (7) digits that the type is sure of
          (nd-round most)
          (sb-custom cpu sb fmt))
        (sb-standard cpu sb most))))

(defhelper integer-text ((v s64) (bytes u32) (signed u32) (fmt u32)) u32
  (let ((sb (chk (sb-new cpu))))
    (chk (sb-integer cpu sb v bytes signed fmt))
    (sb-string cpu sb)))
(defhelper real-text ((bits u64) (single u32) (fmt u32)) u32
  (let ((sb (chk (sb-new cpu))))
    (chk (sb-real cpu sb bits single fmt))
    (sb-string cpu sb)))

;;; ---- text to numbers --------------------------------------------------------------------------------------------

(defconstant +num-ok+ 0)
(defconstant +num-format+ 1)
(defconstant +num-overflow+ 2)
(declaim (type u64 *num-value*))
(defparameter *num-value* 0 "the number read: 64 bits")

(defun white-p (c)
  "T for a white-space character (The Unicode Standard, White_Space)"
  (declare (type u32 c))
  (or (and (>= c 9) (<= c 13)) (= c 32) (= c #x85) (= c #xA0) (= c #x1680) (and (>= c #x2000) (<= c #x200A))
      (= c #x2028) (= c #x2029) (= c #x202F) (= c #x205F) (= c #x3000)))

(defun parse-integer-units (ea n style bytes signed)
  "the N units at EA as an integer of BYTES bytes in the NumberStyles STYLE -> +NUM-*+, and *NUM-VALUE*"
  (declare (type u32 ea n style bytes signed))
  (lets ((i u32 0) (v u64 0) (neg u32 0) (digits u32 0) (over u32 0) (c u32 0) (hex u32 (if (flagp style 512) 1 0))
         (most u64 0))
    (setq *num-value* 0)
    (when (flagp style 1) (loop while (and (< i n) (white-p (rd16 (+ ea (* 2 i))))) do (inc i)))
    (when (flagp style 2) (loop while (and (> n i) (white-p (rd16 (+ ea (* 2 (- n 1)))))) do (setq n (- n 1))))
    (when (and (flagp style 4) (< i n))
      (setq c (rd16 (+ ea (* 2 i))))
      (when (or (= c 45) (= c 43)) (setq neg (if (= c 45) 1 0)) (inc i)))
    (loop while (< i n) do
      (setq c (rd16 (+ ea (* 2 i))))
      (cond ((and (>= c 48) (<= c 57)) (setq c (- c 48)))
            ((and (= hex 1) (>= (logior c 32) 97) (<= (logior c 32) 102)) (setq c (- (logior c 32) 87)))
            ((and (= c 44) (flagp style 64) (> digits 0)) (setq c 99))
            ((and (= c 46) (flagp style 32))
             ;; a fraction of zeros
             (inc i)
             (loop while (and (< i n) (= (rd16 (+ ea (* 2 i))) 48)) do (inc i))
             (if (and (= i n) (> digits 0)) (return) (return-from parse-integer-units +num-format+)))
            (t (return-from parse-integer-units +num-format+)))
      (when (/= c 99)
        (inc digits)
        (if (= hex 1)
            (progn (when (/= (ash v -60) 0) (setq over 1)) (setq v (logior (wrap 64 (ash v 4)) c)))
            (progn (when (or (> v 1844674407370955161) (and (= v 1844674407370955161) (> c 5))) (setq over 1))
                   (setq v (wrap 64 (+ (* v 10) c))))))
      (inc i))
    (when (= digits 0) (return-from parse-integer-units +num-format+))
    (setq most (wrap 64 (- (ash 1 (* 8 bytes)) 1)))
    (cond ((= hex 1)
           (when (> v most) (setq over 1))
           (when (and (= signed 1) (< bytes 8)) (setq v (case bytes
                                                          (4 (wrap 64 (sext 32 (wrap 32 v))))
                                                          (2 (wrap 64 (sext 16 (wrap 16 v))))
                                                          (t (wrap 64 (sext 8 (wrap 8 v))))))))
          ((= signed 1)
           (setq most (ash most -1))
           (when (> v (if (= neg 1) (+ most 1) most)) (setq over 1))
           (when (= neg 1) (setq v (wrap 64 (- v)))))
          (t (when (or (> v most) (and (= neg 1) (> v 0))) (setq over 1))))
    (setq *num-value* v)
    (if (= over 1) +num-overflow+ +num-ok+)))

(defun units-are (ea n text)
  "1 when the N units at EA are the String TEXT, whatever the case of the letters"
  (declare (type u32 ea n text))
  (when (/= n (len-of text)) (return-from units-are 0))
  (dotimes (i n)
    (let ((a (rd16 (+ ea (* 2 i)))) (b (char-at text i)))
      (declare (type u32 a b))
      (when (and (/= a b) (or (/= (logior a 32) (logior b 32)) (< (logior a 32) 97) (> (logior a 32) 122)))
        (return-from units-are 0))))
  1)

(defhelper parse-real-units ((ea u32) (n u32) (style u32) (single u32)) u32
  "the N units at EA as a double, or a float with SINGLE -> +NUM-*+, and *NUM-VALUE* its bits"
  (lets ((i u32 0) (neg u32 0) (at u32 0) (m u32 0) (digits u32 0) (c u32 0) (sign u64 (if (= single 1) #x80000000 (ash 1 63)))
         (inf u64 (if (= single 1) #x7F800000 #x7FF0000000000000)))
    (setq *num-value* 0)
    (when (flagp style 1) (loop while (and (< i n) (white-p (rd16 (+ ea (* 2 i))))) do (inc i)))
    (when (flagp style 2) (loop while (and (> n i) (white-p (rd16 (+ ea (* 2 (- n 1)))))) do (setq n (- n 1))))
    (when (and (flagp style 4) (< i n))
      (setq c (rd16 (+ ea (* 2 i))))
      (when (or (= c 45) (= c 43)) (setq neg (if (= c 45) 1 0)) (inc i)))
    (when (= (units-are (w+ ea (* 2 i)) (- n i) (lit "NaN")) 1)
      (setq *num-value* (if (= single 1) #xFFC00000 #xFFF8000000000000))
      (ret +num-ok+))
    (when (= (units-are (w+ ea (* 2 i)) (- n i) (lit "Infinity")) 1)
      (setq *num-value* (if (= neg 1) (logior inf sign) inf))
      (ret +num-ok+))
    (setq at (data-of (chk (new-array cpu (type-rec "System.Byte") (+ n 1)))))
    (loop while (< i n) do
      (setq c (rd16 (+ ea (* 2 i))))
      (cond ((and (>= c 48) (<= c 57)) (wr8 (+ at m) c) (inc m) (inc digits))
            ((and (= c 44) (flagp style 64) (> digits 0)) nil)
            ((and (= c 46) (flagp style 32))
             (setq style (logandc2 style 96))                  ; one point, and no comma after it
             (wr8 (+ at m) 46) (inc m))
            ((and (= (logior c 32) 101) (flagp style 128) (> digits 0))
             (wr8 (+ at m) 101) (inc m) (inc i)
             (when (and (< i n) (or (= (rd16 (+ ea (* 2 i))) 43) (= (rd16 (+ ea (* 2 i))) 45)))
               (wr8 (+ at m) (rd16 (+ ea (* 2 i)))) (inc m) (inc i))
             (when (>= i n) (ret +num-format+))
             (loop while (< i n) do
               (setq c (rd16 (+ ea (* 2 i))))
               (when (or (< c 48) (> c 57)) (ret +num-format+))
               (wr8 (+ at m) c) (inc m) (inc i))
             (return))
            (t (ret +num-format+)))
      (inc i))
    (when (= digits 0) (ret +num-format+))
    (setq *num-value* (host-strtod at m single))
    ;; rounded once, to the float: HOST-STRTOD gives it in a double
    (when (= single 1) (setq *num-value* (fcvt :f32 :f64 :rne *num-value*)))
    (when (= neg 1) (setq *num-value* (logior *num-value* sign)))
    +num-ok+))

(defhelper throw-parse ((status u32)) u32
  "0, or the exception that Parse throws for a STATUS"
  (cond ((= status +num-format+) (throw-new :format "The input string was not in a correct format."))
        ((= status +num-overflow+) (throw-new :overflow "Value was either too large or too small for the type."))
        (t 0)))
