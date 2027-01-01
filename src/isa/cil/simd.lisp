;;;; simd.lisp - System.Numerics and System.Runtime.Intrinsics methods by name, as core's operations on lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; These types are structs whose methods the class library declares; a method whose meaning is one operation on
;;;; each lane is a row here, which names the operation. The library looks a method up when its tables are made
;;;; (CIL-VECTOR-CODE, compile time) and runs it with CIL-VECTOR-RUN. Only what has one meaning in every release is
;;;; here: no Min and Max of F lanes (NaN), no shifts, no quotient of integers.
;;;;
;;;; The classes of one processor (Runtime.Intrinsics.X86, .Arm) have no row: their IsSupported is false, as on any
;;;; processor without them, and programs then take their general path.

(in-package :isa.cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cil-vector-ops*
    ;; operation, operands, lanes (:any, :int, :f), one lane of W bits from the lanes X, Y, Z: on integers, on F values
    '((:add 2 :any (+ x y)                     (fadd fmt :rne x y))
      (:sub 2 :any (- x y)                     (fsub fmt :rne x y))
      (:mul 2 :any (* x y)                     (fmul fmt :rne x y))
      (:div 2 :f   nil                         (fdiv fmt :rne x y))
      (:neg 1 :any (- x)                       (fneg fmt x))
      (:abs 1 :any (abs (lane-int x))          (fabs fmt x))
      (:sqrt 1 :f  nil                         (fsqrt fmt :rne x))
      (:and 2 :any (logand x y)                (logand x y))
      (:or  2 :any (logior x y)                (logior x y))
      (:xor 2 :any (logxor x y)                (logxor x y))
      (:andnot 2 :any (logandc2 x y)           (logandc2 x y))
      (:not 1 :any (lognot x)                  (lognot x))
      (:eq  2 :any (if (= x y) -1 0)           (- (feq fmt x y)))
      (:gt  2 :any (if (> (lane-int x) (lane-int y)) -1 0)  (- (flt fmt y x)))
      (:ge  2 :any (if (>= (lane-int x) (lane-int y)) -1 0) (- (fle fmt y x)))
      (:lt  2 :any (if (< (lane-int x) (lane-int y)) -1 0)  (- (flt fmt x y)))
      (:le  2 :any (if (<= (lane-int x) (lane-int y)) -1 0) (- (fle fmt x y)))
      ;; the bits of X choose between Y and Z
      (:select 3 :any (logior (logand x y) (logandc2 z x)) (logior (logand x y) (logandc2 z x)))))

  (defparameter *cil-vector-methods*
    ;; operation, its methods' names. An operator with a scalar operand has the name of the one on two vectors: a row
    ;; is for the overload whose operands are all vectors of the result's type
    '((:add "Add" "op_Addition") (:sub "Subtract" "op_Subtraction") (:mul "Multiply" "op_Multiply")
      (:div "Divide" "op_Division") (:neg "Negate" "op_UnaryNegation") (:abs "Abs") (:sqrt "Sqrt" "SquareRoot")
      (:and "BitwiseAnd" "op_BitwiseAnd") (:or "BitwiseOr" "op_BitwiseOr") (:xor "Xor" "op_ExclusiveOr")
      (:andnot "AndNot") (:not "OnesComplement" "op_OnesComplement")
      (:eq "Equals") (:gt "GreaterThan") (:ge "GreaterThanOrEqual") (:lt "LessThan") (:le "LessThanOrEqual")
      (:select "ConditionalSelect")))

  (defparameter *cil-vector-types*
    ;; namespace, types (the static class and the generic struct), the operations that they have
    '(("System.Runtime.Intrinsics"
       ("Vector64" "Vector64`1" "Vector128" "Vector128`1" "Vector256" "Vector256`1" "Vector512" "Vector512`1") t)
      ("System.Numerics" ("Vector" "Vector`1") t)
      ;; float32 lanes only, and their Equals is the one of Object, with one answer
      ("System.Numerics" ("Vector2" "Vector3" "Vector4") (:add :sub :mul :div :neg :abs :sqrt))))

  (defparameter *cil-vector-lanes*
    ;; element type, bits, sort
    '((+et-i1+ 8 :s) (+et-u1+ 8 :u) (+et-i2+ 16 :s) (+et-u2+ 16 :u) (+et-i4+ 32 :s) (+et-u4+ 32 :u)
      (+et-i8+ 64 :s) (+et-u8+ 64 :u) (+et-r4+ 32 :f32) (+et-r8+ 64 :f64)))

  (defun cil-vector-code (namespace type method)
    "the number of the operation of a method for CIL-VECTOR-RUN and how many vectors it takes, or NIL"
    (let ((op (car (find-if (lambda (row) (member method (rest row) :test #'string=)) *cil-vector-methods*))))
      (when (and op (find-if (lambda (row)
                               (destructuring-bind (ns types ops) row
                                 (and (string= ns namespace) (member type types :test #'string=)
                                      (or (eq ops t) (member op ops)))))
                             *cil-vector-types*))
        (values (position op *cil-vector-ops* :key #'car)
                (second (assoc op *cil-vector-ops*))))))

  (defun cil-vector-form (row bits sort)
    "the v128 of the operation ROW on A, B and C, lanes of BITS bits; nil when such lanes have none"
    (destructuring-bind (name operands lanes int f) row
      (declare (ignore name))
      (let* ((fmt (and (member sort '(:f32 :f64)) sort))
             (lane (cond (fmt (subst fmt 'fmt f)) ((eq lanes :f) nil) (t int))))
        (when lane
          `(vlanes-le ,bits ,(floor 128 bits) (i)
             (let ,(loop for v in '(x y z) for from in '(a b c) repeat operands
                         collect `(,v (lane-le ,bits ,from i)))
               ,(subst-lane-int lane (if (eq sort :s) `(sext ,bits) '(progn)))))))))

  (defun subst-lane-int (x with)
    "X with (lane-int V) as the integer that the lane V is, by the form WITH"
    (cond ((atom x) x)
          ((eq (car x) 'lane-int) (append with (cdr x)))
          (t (mapcar (lambda (y) (subst-lane-int y with)) x)))))

(defmacro define-cil-vector-ops ()
  `(defun cil-vector-lanes (cpu op elem a b c)
     "16 bytes of lanes of the element type ELEM (+ET-*+, plain) by the operation OP (CIL-VECTOR-CODE); 0 after a
raise, where the operation has no such lanes"
     (declare (type cil cpu) (type (unsigned-byte 8) op elem) (type (unsigned-byte 128) a b c) (ignorable b c))
     (case op
       ,@(loop for row in *cil-vector-ops* for n from 0
               collect `(,n (case elem
                              ,@(loop for (et bits sort) in *cil-vector-lanes*
                                      for form = (cil-vector-form row bits sort)
                                      when form collect `(,(symbol-value et) ,form))
                              (otherwise (with-isa (cil) (raise :refused)) 0))))
       (otherwise (with-isa (cil) (raise :refused)) 0))))
(define-cil-vector-ops)

(defun cil-vector-part (cpu at n)
  "the N bytes at AT (4, 8, 12, or 16 and more), the first lowest"
  (declare (type cil cpu) (type (unsigned-byte 64) at n) (ignorable cpu))
  (with-isa (cil)
    (cond ((= n 4) (mem 32 at))
          ((= n 8) (mem 64 at))
          ((= n 12) (logior (mem 64 at) (ash (mem 32 (+ at 8)) 64)))
          (t (logior (mem 64 at) (ash (mem 64 (+ at 8)) 64))))))

(defun cil-vector-run (cpu op elem to a b c bytes)
  "the operation OP on the vectors of BYTES bytes at A, B and C (0 for one it does not take), its result at TO.
BYTES is a multiple of 4; every struct of the rows has such a size"
  (declare (type cil cpu) (type (unsigned-byte 8) op elem) (type (unsigned-byte 64) to a b c bytes))
  (with-isa (cil)
    (let ((i 0))
      (declare (type (unsigned-byte 64) i))
      (loop
        (when (or (>= i bytes) (/= (cil-exc cpu) 0)) (return))
        (let* ((n (min 16 (- bytes i)))
               (x (cil-vector-part cpu (+ a i) n))
               (y (if (= b 0) 0 (cil-vector-part cpu (+ b i) n)))
               (z (if (= c 0) 0 (cil-vector-part cpu (+ c i) n)))
               (v (cil-vector-lanes cpu op elem x y z)))
          (declare (type (unsigned-byte 64) n) (type (unsigned-byte 128) x y z v))
          (when (= (cil-exc cpu) 0)
            (set-mem 32 (+ to i) (ldb (byte 32 0) v))
            (when (> n 4) (set-mem 32 (+ to i 4) (ldb (byte 32 32) v)))
            (when (> n 8) (set-mem 32 (+ to i 8) (ldb (byte 32 64) v)))
            (when (> n 12) (set-mem 32 (+ to i 12) (ldb (byte 32 96) v)))))
        (setq i (+ i 16)))))
  nil)
