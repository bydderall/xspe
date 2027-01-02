;; Each operation that lowers to a function of C's <math.h> (resolute/common/inc/mathfn.def), of single and of double
;; floats: ctil_mathfn compiles the C of this for the systems that bring no C library.
(in-package :core)

(defun show (bits)
  (declare (type (unsigned-byte 64) bits))
  (host-write-hex bits 16)
  (host-newline))

(macrolet ((each-operation (name width from-bits to-bits)
             `(defun ,name (a b)
                (declare (type (unsigned-byte ,width) a b))
                (let ((x (,from-bits a)) (y (,from-bits b)))
                  ,@(loop for form in '((sin x) (cos x) (tan x) (asin x) (acos x) (atan x) (atan y x) (exp x) (log x)
                                        (log x 2) (log x 10) (expt x y) (sqrt x) (abs x))
                          collect `(show (,to-bits ,form)))
                  ,@(loop for to-integer in '(floor truncate ceiling)
                          collect `(show (ldb (byte 64 0) (,to-integer x))))))))
  (each-operation singles 32 bits-f32 f32-bits)
  (each-operation doubles 64 bits-f64 f64-bits))

(define-entry main "main" ()
  (singles #x3F000000 #x3FC00000)
  (doubles #x3FE0000000000000 #x3FF8000000000000))
