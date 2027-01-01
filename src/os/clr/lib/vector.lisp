;;;; vector.lisp - System.Runtime.Intrinsics' and System.Numerics' vectors, on ISA.CIL's operations on lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A method with one operation a lane has a row in src/isa/cil/simd.lisp (CIL-VECTOR-CODE). What a program needs
;;;; beside them to fill and read a vector is here. IsHardwareAccelerated is false: a program that asks takes its
;;;; path for any processor, and that one needs none of the shuffles and narrowings that are missing.

(in-package :os.clr)

(defun vec-lane-kind (type)
  "the element type of the lanes of a vector of TYPE, or 0 when a vector has no such lanes"
  (declare (type u32 type))
  (let ((k (prim-kind type)))
    (declare (type u32 k))
    (cond ((and (>= k +et-i1+) (<= k +et-r8+)) k)
          ((= k +et-i+) (if (= (ptr-bytes) 8) +et-i8+ +et-i4+))
          ((= k +et-u+) (if (= (ptr-bytes) 8) +et-u8+ +et-u4+))
          (t 0))))
(defhelper lanes-of ((type u32) (elem u32)) u32
  "how many lanes of ELEM the vector TYPE has"
  (when (= (vec-lane-kind elem) 0) (throw-new :not-supported "Specified type is not supported"))
  (truncate (value-bytes type) (value-bytes elem)))
(defhelper vec-run ((type u32) (elem u32) (op u32) (a u32) (b u32) (c u32) (floats u32)) u32
  "a new vector of TYPE: the operation OP on the boxes A, B and C, 0 for one that it does not take"
  (let ((k (vec-lane-kind elem)))
    (declare (type u32 k))
    (when (or (= k 0) (and (= floats 1) (/= k +et-r4+) (/= k +et-r8+)))
      (throw-new :not-supported "Specified type is not supported"))
    (let ((o (chk (new-obj cpu type))))
      (declare (type u32 o))
      (cil-vector-run cpu (wrap 8 op) (wrap 8 k) (+ o 8) (+ a 8) (if (= b 0) 0 (+ b 8)) (if (= c 0) 0 (+ c 8))
                      (value-bytes type))
      o)))
(defhelper vec-splat ((type u32) (elem u32) (x u64)) u32
  (let ((n (chk (lanes-of cpu type elem))) (size (value-bytes elem)) (o (chk (new-obj cpu type))))
    (declare (type u32 n size o))
    (dotimes (i n) (store-value (w+ o 8 (* i size)) elem x))
    o))
(defhelper vec-copy ((type u32) (from u32)) u32
  (let ((o (chk (new-obj cpu type)))) (copy-bytes (+ o 8) from (value-bytes type)) o))
(defhelper vec-sum ((elem u32) (at u32) (n u32)) u64
  "the sum of the N lanes at AT, from the first on"
  (let ((s (chk (load-value cpu at elem))) (size (value-bytes elem)) (k (vec-lane-kind elem)))
    (declare (type u64 s) (type u32 size k))
    (loop for i from 1 below n do
      (let ((x (chk (load-value cpu (w+ at (* i size)) elem))))
        (declare (type u64 x))
        (setq s (cond ((= k +et-r4+) (fadd :f32 :rne (wrap 32 s) (wrap 32 x)))
                      ((= k +et-r8+) (fadd :f64 :rne s x))
                      (t (wrap 64 (+ s x)))))))
    ;; an integer of fewer bits wraps: as it does in memory
    (store-value *one-arg* elem s)
    (load-value cpu *one-arg* elem)))
(defhelper vec-text ((elem u32) (at u32) (n u32)) u32
  (let ((sb (chk (sb-new cpu))))
    (declare (type u32 sb))
    (chk (sb-char cpu sb 60))
    (dotimes (i n)
      (with-pins
        (when (> i 0) (chk (sb-lit sb ", ")))
        (chk (sb-str cpu sb (chk (to-string cpu (chk (box-value cpu elem (chk (lane-of cpu elem at n i))))))))))
    (chk (sb-char cpu sb 62))
    (sb-string cpu sb)))
(defhelper lanes-equal ((elem u32) (a u32) (b u32) (n u32)) u32
  "how many of the N lanes at A and B are equal, as the numbers that they are"
  (let ((k (vec-lane-kind elem)) (size (value-bytes elem)) (same 0))
    (declare (type u32 k size same))
    (dotimes (i n)
      (let ((x (chk (load-value cpu (w+ a (* i size)) elem))) (y (chk (load-value cpu (w+ b (* i size)) elem))))
        (declare (type u64 x y))
        (when (cond ((= k +et-r4+) (= (feq :f32 (wrap 32 x) (wrap 32 y)) 1))
                    ((= k +et-r8+) (= (feq :f64 x y) 1))
                    (t (= x y)))
          (inc same))))
    same))
(defhelper lane-of ((elem u32) (at u32) (n u32) (i s64)) u64
  (when (or (< i 0) (>= i n)) (throw-new :range))
  (load-value cpu (w+ at (* (wrap 32 i) (value-bytes elem))) elem))
(defhelper lane-one ((elem u32)) u64
  (let ((k (vec-lane-kind elem)))
    (declare (type u32 k))
    (cond ((= k +et-r4+) (fconst :f32 1)) ((= k +et-r8+) (fconst :f64 1)) (t 1))))

;;; ---- the vectors of any lanes -----------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *float-rows* '("Divide" "op_Division" "Sqrt" "SquareRoot") "the rows with no integer lanes")
  (defun vec-row (full method)
    "the number of the operation of FULL's METHOD and how many vectors it takes"
    (let ((p (position #\. full :from-end t)))
      (multiple-value-bind (op n) (cil-vector-code (subseq full 0 p) (subseq full (+ p 1)) method)
        (unless op (error "os.clr: no row for ~A.~A" full method))
        (values op n))))
  (defun vec-args (full method type)
    "the parameters A, B and C that the row takes, each of TYPE"
    (multiple-value-bind (op n) (vec-row full method)
      (declare (ignore op))
      (loop for a in '(a b c) repeat n collect (list a type))))
  (defun vec-body (full method rec elem)
    "the row on the boxes A, B and C: a vector of the record REC, lanes of ELEM"
    (multiple-value-bind (op n) (vec-row full method)
      `(vec-run cpu ,rec ,elem ,op a ,(if (> n 1) 'b 0) ,(if (> n 2) 'c 0)
                ,(if (member method *float-rows* :test #'string=) 1 0)))))

(defmacro defclr-vector-classes ()
  "the static classes: methods with the lanes' type as their own parameter"
  `(progn
     ,@(loop for (class struct) in *vec-types*
             for numerics = (string= class "System.Numerics.Vector")
             for mine = (list :inst struct '(:mvar 0))
             for rec = `(chk (instance ,struct (marg 0)))
             append
             (loop for name in (list "Add" "Subtract" "Multiply" "Divide" "Negate" "Abs" (if numerics "SquareRoot" "Sqrt")
                                     "BitwiseAnd" "BitwiseOr" "Xor" "AndNot" "OnesComplement" "Equals" "GreaterThan"
                                     "GreaterThanOrEqual" "LessThan" "LessThanOrEqual" "ConditionalSelect")
                   collect `(defclr-method ,class ,name ,(vec-args class name mine) ,mine (:static (:gen 1))
                              ,(vec-body class name rec '(marg 0))))
             append
             `((defclr-method ,class "get_IsHardwareAccelerated" () :bool (:static) 0)
               (defclr-method ,class "Sum" ((a ,mine)) (:mvar 0) (:static (:gen 1))
                 (vec-sum cpu (marg 0) (+ a 8) (chk (lanes-of cpu (type-of a) (marg 0)))))
               (defclr-method ,class "Dot" ((a ,mine) (b ,mine)) (:mvar 0) (:static (:gen 1))
                 (let ((p (chk ,(vec-body class "Multiply" '(type-of a) '(marg 0)))))
                   (declare (type u32 p))
                   (vec-sum cpu (marg 0) (+ p 8) (chk (lanes-of cpu (type-of a) (marg 0))))))
               (defclr-method ,class "EqualsAll" ((a ,mine) (b ,mine)) :bool (:static (:gen 1))
                 (let ((n (chk (lanes-of cpu (type-of a) (marg 0)))))
                   (declare (type u32 n))
                   (if (= (chk (lanes-equal cpu (marg 0) (+ a 8) (+ b 8) n)) n) 1 0)))
               (defclr-method ,class "EqualsAny" ((a ,mine) (b ,mine)) :bool (:static (:gen 1))
                 (if (> (chk (lanes-equal cpu (marg 0) (+ a 8) (+ b 8) (chk (lanes-of cpu (type-of a) (marg 0))))) 0) 1 0))))))
(defclr-vector-classes)

(defmacro defclr-intrinsic-makers ()
  "what the classes of System.Runtime.Intrinsics have to fill a vector and to read one"
  `(progn
     ,@(loop for (class struct words) in (remove "System.Numerics.Vector" *vec-types* :key #'first :test #'string=)
             for bytes = (* 8 words)
             for mine = (list :inst struct '(:mvar 0))
             for rec = `(chk (instance ,struct (marg 0)))
             append
             `((defclr-method ,class "Create" ((value (:mvar 0))) ,mine (:static (:gen 1)) (vec-splat cpu ,rec (marg 0) value))
               (defclr-method ,class "GetElement" ((a ,mine) (index :i4)) (:mvar 0) (:static (:gen 1))
                 (lane-of cpu (marg 0) (+ a 8) (chk (lanes-of cpu (type-of a) (marg 0))) index))
               (defclr-method ,class "ToScalar" ((a ,mine)) (:mvar 0) (:static (:gen 1)) (load-value cpu (+ a 8) (marg 0)))
               (defclr-method ,class "Load" ((source (:ptr (:mvar 0)))) ,mine (:static (:gen 1))
                 (vec-copy cpu ,rec (chk (far-check cpu source))))
               (defclr-method ,class "LoadUnsafe" ((source (:ref (:mvar 0)))) ,mine (:static (:gen 1)) (vec-copy cpu ,rec source))
               (defclr-method ,class "Store" ((a ,mine) (to (:ptr (:mvar 0)))) :void (:static (:gen 1))
                 (copy-bytes (chk (far-check cpu to)) (+ a 8) ,bytes))
               (defclr-method ,class "StoreUnsafe" ((a ,mine) (to (:ref (:mvar 0)))) :void (:static (:gen 1))
                 (copy-bytes to (+ a 8) ,bytes))
               (defclr-method ,class "As" ((a ,mine)) (:inst ,struct (:mvar 1)) (:static (:gen 2))
                 (vec-copy cpu (chk (instance ,struct (marg 1))) (+ a 8))))
             append
             (loop for (shape type size) in '((:u1 "Byte" 1) (:i1 "SByte" 1) (:i2 "Int16" 2) (:u2 "UInt16" 2) (:i4 "Int32" 4)
                                              (:u4 "UInt32" 4) (:i8 "Int64" 8) (:u8 "UInt64" 8) (:r4 "Single" 4) (:r8 "Double" 8))
                   for elem = `(type-rec ,(format nil "System.~A" type))
                   for n = (floor bytes size)
                   for args = (loop for i below n collect (intern (format nil "E~D" i) :os.clr))
                   collect `(defclr-method ,class "Create" ((value ,shape)) (:inst ,struct ,shape) (:static)
                              (vec-splat cpu (chk (instance ,struct ,elem)) ,elem (slot-out ,shape value)))
                   collect `(defclr-method ,class ,(format nil "As~A" type) ((a ,mine)) (:inst ,struct ,shape) (:static (:gen 1))
                              (vec-copy cpu (chk (instance ,struct ,elem)) (+ a 8)))
                   when (<= 2 n 8)
                     collect `(defclr-method ,class "Create" ,(mapcar (lambda (a) (list a shape)) args) (:inst ,struct ,shape)
                                  (:static)
                                (let ((o (chk (new-obj cpu (chk (instance ,struct ,elem))))))
                                  (declare (type u32 o))
                                  ,@(loop for a in args for i from 0 collect `(mem-set ,shape (+ o ,(+ 8 (* i size))) ,a))
                                  o))))))
(defclr-intrinsic-makers)

(defmacro vec-lanes () "the lanes of the struct at work" '(chk (lanes-of cpu (owner) (targ 0))))
(defmacro defclr-vector-structs ()
  `(progn
     ,@(loop for (nil struct words) in *vec-types*
             for own = (list :inst struct '(:var 0))
             append
             (loop for name in '("op_Addition" "op_Subtraction" "op_Multiply" "op_Division" "op_UnaryNegation" "op_BitwiseAnd"
                                 "op_BitwiseOr" "op_ExclusiveOr" "op_OnesComplement")
                   collect `(defclr-method ,struct ,name ,(vec-args struct name own) ,own (:static)
                              ,(vec-body struct name '(owner) '(targ 0))))
             append
             `((defclr-method ,struct "op_Multiply" ((a ,own) (x (:var 0))) ,own (:static)
                 (let ((b (chk (vec-splat cpu (owner) (targ 0) x)))) ,(vec-body struct "op_Multiply" '(owner) '(targ 0))))
               (defclr-method ,struct "op_Multiply" ((x (:var 0)) (b ,own)) ,own (:static)
                 (let ((a (chk (vec-splat cpu (owner) (targ 0) x)))) ,(vec-body struct "op_Multiply" '(owner) '(targ 0))))
               (defclr-method ,struct "op_Division" ((a ,own) (x (:var 0))) ,own (:static)
                 (let ((b (chk (vec-splat cpu (owner) (targ 0) x)))) ,(vec-body struct "op_Division" '(owner) '(targ 0))))
               ,@(loop for (name yes no) in '(("op_Equality" 1 0) ("op_Inequality" 0 1))
                       collect `(defclr-method ,struct ,name ((a ,own) (b ,own)) :bool (:static)
                                  (let ((n (vec-lanes)))
                                    (declare (type u32 n))
                                    (if (= (chk (lanes-equal cpu (targ 0) (+ a 8) (+ b 8) n)) n) ,yes ,no))))
               (defclr-method ,struct "get_Count" () :i4 (:static) (vec-lanes))
               (defclr-method ,struct "get_IsSupported" () :bool (:static) (if (= (vec-lane-kind (targ 0)) 0) 0 1))
               (defclr-method ,struct "get_Zero" () ,own (:static) (vec-lanes) (new-obj cpu (owner)))
               (defclr-method ,struct "get_One" () ,own (:static) (vec-lanes) (vec-splat cpu (owner) (targ 0) (chk (lane-one cpu (targ 0)))))
               (defclr-method ,struct "get_AllBitsSet" () ,own (:static)
                 (vec-lanes)
                 (let ((o (chk (new-obj cpu (owner)))))
                   (declare (type u32 o))
                   (dotimes (i ,words) (wr64 (+ o 8 (* 8 i)) #xFFFFFFFFFFFFFFFF))
                   o))
               (defclr-method ,struct "get_Item" ((index :i4)) (:var 0) () (lane-of cpu (targ 0) this (vec-lanes) index))
               (defclr-method ,struct "ToString" () :string (:virtual) (vec-text cpu (targ 0) this (vec-lanes)))))))
(defclr-vector-structs)

(defclr-method "System.Numerics.Vector`1" ".ctor" ((value (:var 0))) :void ()
  (let ((o (chk (vec-splat cpu (owner) (targ 0) value)))) (copy-bytes this (+ o 8) 16)))
(defmacro defclr-vector-arrays ()
  `(progn
     ,@(loop for (more at) in '((() 0) (((index :i4)) index))
             collect `(defclr-method "System.Numerics.Vector`1" ".ctor" ((values (:array (:var 0))) ,@more) :void ()
                        (chk (check-slice cpu ,at (vec-lanes) (chk (text-units cpu values))))
                        (copy-bytes this (elem-at values ,at (value-bytes (targ 0))) 16))
             collect `(defclr-method "System.Numerics.Vector`1" "CopyTo" ((to (:array (:var 0))) ,@more) :void ()
                        (chk (check-slice cpu ,at (vec-lanes) (chk (text-units cpu to))))
                        (copy-bytes (elem-at to ,at (value-bytes (targ 0))) this 16)))))
(defclr-vector-arrays)

(defmacro defclr-no-cpu ()
  `(progn ,@(loop for c in *no-cpu-classes* collect `(defclr-method ,c "get_IsSupported" () :bool (:static) 0))))
(defclr-no-cpu)

;;; ---- Vector2, Vector3 and Vector4: float32 lanes ----------------------------------------------------------------

(defmacro lane4 (at i) `(rd32 (+ ,at ,(* 4 i))))
(defmacro vec-dot (a b n)
  "the sum of the products of the N lanes at A and B, from the first on"
  (let ((sum `(fmul :f32 :rne (lane4 ,a 0) (lane4 ,b 0))))
    (loop for i from 1 below n do (setq sum `(fadd :f32 :rne ,sum (fmul :f32 :rne (lane4 ,a ,i) (lane4 ,b ,i)))))
    sum))
(defmacro defclr-small-vectors ()
  `(progn
     ,@(loop for name in '("System.Numerics.Vector2" "System.Numerics.Vector3" "System.Numerics.Vector4") for n from 2
             for args = (subseq '(x y z w) 0 n)
             for rec = `(type-rec ,name)
             for r4 = '(type-rec "System.Single")
             append
             (loop for m in '("Add" "op_Addition" "Subtract" "op_Subtraction" "Multiply" "op_Multiply" "Divide" "op_Division"
                              "Negate" "op_UnaryNegation" "Abs" "SquareRoot")
                   collect `(defclr-method ,name ,m ,(vec-args name m name) ,name (:static) ,(vec-body name m rec r4)))
             append
             (loop for (m last) in '(("Multiply" t) ("op_Multiply" t) ("Multiply" nil) ("op_Multiply" nil) ("Divide" t)
                                     ("op_Division" t))
                   collect `(defclr-method ,name ,m ,(if last `((a ,name) (s :r4)) `((s :r4) (b ,name))) ,name (:static)
                              (let ((,(if last 'b 'a) (chk (vec-splat cpu ,rec ,r4 s)))) ,(vec-body name m rec r4))))
             append
             `((defclr-method ,name ".ctor" ,(mapcar (lambda (a) (list a :r4)) args) :void ()
                 ,@(loop for a in args for i from 0 collect `(wr32 (+ this ,(* 4 i)) ,a)))
               (defclr-method ,name ".ctor" ((value :r4)) :void () ,@(loop for i below n collect `(wr32 (+ this ,(* 4 i)) value)))
               (defclr-method ,name "get_Zero" () ,name (:static) (new-obj cpu ,rec))
               (defclr-method ,name "get_One" () ,name (:static) (vec-splat cpu ,rec ,r4 (fconst :f32 1)))
               ,@(loop for a in args for i from 0
                       collect `(defclr-method ,name ,(format nil "get_Unit~A" (symbol-name a)) () ,name (:static)
                                  (let ((o (chk (new-obj cpu ,rec))))
                                    (declare (type u32 o))
                                    (wr32 (+ o ,(+ 8 (* 4 i))) (fconst :f32 1))
                                    o)))
               (defclr-method ,name "Dot" ((a ,name) (b ,name)) :r4 (:static) (vec-dot (+ a 8) (+ b 8) ,n))
               (defclr-method ,name "LengthSquared" () :r4 () (vec-dot this this ,n))
               (defclr-method ,name "Length" () :r4 () (fsqrt :f32 :rne (vec-dot this this ,n)))
               (defclr-method ,name "DistanceSquared" ((a ,name) (b ,name)) :r4 (:static)
                 (let ((d (chk ,(vec-body name "Subtract" rec r4)))) (declare (type u32 d)) (vec-dot (+ d 8) (+ d 8) ,n)))
               (defclr-method ,name "Distance" ((a ,name) (b ,name)) :r4 (:static)
                 (let ((d (chk ,(vec-body name "Subtract" rec r4))))
                   (declare (type u32 d))
                   (fsqrt :f32 :rne (vec-dot (+ d 8) (+ d 8) ,n))))
               (defclr-method ,name "Normalize" ((a ,name)) ,name (:static)
                 (let ((b (chk (vec-splat cpu ,rec ,r4 (fsqrt :f32 :rne (vec-dot (+ a 8) (+ a 8) ,n))))))
                   ,(vec-body name "Divide" rec r4)))
               (defclr-method ,name "Lerp" ((a ,name) (b ,name) (amount :r4)) ,name (:static)
                 ;; a (1 - t) + b t, as the .NET API reference has it
                 (let ((o (chk (new-obj cpu ,rec))) (left (fsub :f32 :rne (fconst :f32 1) amount)))
                   (declare (type u32 o left))
                   ,@(loop for i below n
                           collect `(wr32 (+ o ,(+ 8 (* 4 i)))
                                          (fadd :f32 :rne (fmul :f32 :rne (lane4 (+ a 8) ,i) left)
                                                (fmul :f32 :rne (lane4 (+ b 8) ,i) amount))))
                   o))
               (defclr-method ,name "op_Equality" ((a ,name) (b ,name)) :bool (:static)
                 (if (= (chk (lanes-equal cpu ,r4 (+ a 8) (+ b 8) ,n)) ,n) 1 0))
               (defclr-method ,name "op_Inequality" ((a ,name) (b ,name)) :bool (:static)
                 (if (= (chk (lanes-equal cpu ,r4 (+ a 8) (+ b 8) ,n)) ,n) 0 1))
               (defclr-method ,name "Equals" ((other ,name)) :bool (:virtual)
                 (if (= (chk (lanes-equal cpu ,r4 this (+ other 8) ,n)) ,n) 1 0))
               (defclr-method ,name "ToString" () :string (:virtual) (vec-text cpu ,r4 this ,n))))))
(defclr-small-vectors)
(defmacro cross-lane (i j)
  `(fsub :f32 :rne (fmul :f32 :rne (lane4 (+ a 8) ,i) (lane4 (+ b 8) ,j))
         (fmul :f32 :rne (lane4 (+ a 8) ,j) (lane4 (+ b 8) ,i))))
(defclr-method "System.Numerics.Vector3" "Cross" ((a "System.Numerics.Vector3") (b "System.Numerics.Vector3"))
    "System.Numerics.Vector3" (:static)
  (let ((o (chk (new-obj cpu (type-rec "System.Numerics.Vector3")))))
    (declare (type u32 o))
    (wr32 (+ o 8) (cross-lane 1 2))
    (wr32 (+ o 12) (cross-lane 2 0))
    (wr32 (+ o 16) (cross-lane 0 1))
    o))
(defclr-method "System.Numerics.Vector3" ".ctor" ((value "System.Numerics.Vector2") (z :r4)) :void ()
  (copy-bytes this (+ value 8) 8)
  (wr32 (+ this 8) z))
(defclr-method "System.Numerics.Vector4" ".ctor" ((value "System.Numerics.Vector3") (w :r4)) :void ()
  (copy-bytes this (+ value 8) 12)
  (wr32 (+ this 12) w))
