;;;; word.lisp - memory words, pointer-width references and the words the library's bodies are written with.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A record, an object and a static lie in low guest memory, little-endian (src/isa/cil/state.lisp). A
;;;; reference in a field or an element has the target's pointer width; an evaluation slot has 64 bits.

(in-package :os.clr)

(defmacro rd8 (a) `(mem-read 8 (wrap 32 ,a) :le))
(defmacro rd16 (a) `(mem-read 16 (wrap 32 ,a) :le))
(defmacro rd32 (a) `(mem-read 32 (wrap 32 ,a) :le))
(defmacro rd64 (a) `(mem-read 64 (wrap 32 ,a) :le))
(defmacro wr8 (a v) `(mem-write 8 (wrap 32 ,a) ,v :le))
(defmacro wr16 (a v) `(mem-write 16 (wrap 32 ,a) ,v :le))
(defmacro wr32 (a v) `(mem-write 32 (wrap 32 ,a) ,v :le))
(defmacro wr64 (a v) `(mem-write 64 (wrap 32 ,a) ,v :le))

(defmacro w+ (&rest xs) "the sum modulo 2^32" `(wrap 32 (+ ,@xs)))
(defmacro w- (&rest xs) "the difference modulo 2^32" `(wrap 32 (- ,@xs)))
(defmacro inc (v &optional (d 1)) "the u32 variable V raised by D" `(setq ,v (wrap 32 (+ ,v ,d))))

(defmacro lets (bindings &body body)
  "LET* with a type in each binding: (name type value)"
  `(let* ,(loop for (n nil v) in bindings collect (list n v))
     (declare ,@(loop for (n type nil) in bindings collect `(type ,type ,n)) (ignorable ,@(mapcar #'first bindings)))
     ,@body))

(defmacro ptr-bytes () "the target's pointer width in bytes" '(isa.cil::cil-ptr-bytes))

(defmacro rd-ref (a) "the reference stored at A (references are below 4 GiB)" `(rd32 ,a))
(defmacro wr-ref (a v)
  "store the reference V at A, as wide as a pointer"
  (let ((at (gensym "A")) (x (gensym "V")))
    `(let ((,at (wrap 32 ,a)) (,x ,v))
       (if (= (ptr-bytes) 8) (wr64 ,at (wrap 32 ,x)) (wr32 ,at (wrap 32 ,x)))
       nil)))

;; a record's word; the offsets are constants of ISA.CIL
(defmacro fld (rec off) `(rd32 (+ ,rec ,off)))
(defmacro set-fld (rec off v) `(wr32 (+ ,rec ,off) ,v))
(defmacro nth32 (table i) `(rd32 (+ ,table (* 4 ,i))))
(defmacro set-nth32 (table i v) `(wr32 (+ ,table (* 4 ,i)) ,v))
(defmacro flagp (word bit) `(/= (logand ,word ,bit) 0))

(defmacro type-of (obj) `(rd32 (+ ,obj +obj-type+)))
(defmacro len-of (obj) "elements of an array or a string" `(rd32 (+ ,obj +obj-len+)))
(defmacro data-of (obj) `(w+ ,obj +obj-header+))

(defmacro align-up (x n) "X raised to a multiple of N, a power of two" `(logandc2 (+ ,x (- ,n 1)) (- ,n 1)))

(defconstant +lib-module+ #xFFFFFFFF "the module of every record that this area makes")

;;; The words before a type record that this area made (only those: +TYP-MODULE+ is +LIB-MODULE+)
(defconstant +typh-open+ -16 "the open type of an instance, 0: none")
(defconstant +typh-next+ -12 "an open type's first instance, an instance's or an array's next in its chain")
(defconstant +typh-arity+ -8 "bits 0-7 generic parameters, 8-15 covariant ones, 16-23 contravariant, 24-31 an array's rank")
(defconstant +typh-number+ -4 "the declaration's number")
(defconstant +typh-bytes+ 16)

;; before a method or a field record: its name; an instance of a generic method has its chain and its open method too
(defconstant +member-name+ -4)
(defconstant +mthh-next+ -8)
(defconstant +mthh-open+ -12)
(defconstant +mth-stride+ (+ +mth-size+ 4) "from one method of a library type to the next")
(defconstant +fld-stride+ (+ +fld-size+ 4))

(defmacro lib-type-p (type) `(= (fld ,type +typ-module+) +lib-module+))

(defun cstr= (a b)
  "1 when the NUL-ended texts at A and B are equal"
  (declare (type u32 a b))
  (lets ((i u32 0) (x u8 0))
    (loop
      (setq x (rd8 (+ a i)))
      (when (/= x (rd8 (+ b i))) (return-from cstr= 0))
      (when (= x 0) (return-from cstr= 1))
      (inc i))))

(defmacro name-is (ea text)
  "T when the NUL-ended text at EA is the literal ASCII TEXT"
  (let ((a (gensym "A")))
    `(let ((,a ,ea))
       (declare (type u32 ,a))
       (and ,@(loop for c across text for i from 0 collect `(= (rd8 (+ ,a ,i)) ,(char-code c)))
            (= (rd8 (+ ,a ,(length text))) 0)))))

(defun cstr-units (a)
  "the bytes of the NUL-ended text at A"
  (declare (type u32 a))
  (lets ((i u32 0))
    (loop while (/= (rd8 (+ a i)) 0) do (inc i))
    i))

;; zero N bytes (a multiple of 8) at A, 8-aligned
(defun zero-words (a n)
  (declare (type u32 a n))
  (lets ((i u32 0))
    (loop while (< i n) do (wr64 (+ a i) 0) (inc i 8)))
  nil)

(defun copy-bytes (to from n)
  "N bytes, as if through a buffer (the ranges may overlap)"
  (declare (type u32 to from n))
  (if (or (<= to from) (>= to (+ from n)))
      (lets ((i u32 0))
        (loop while (<= (+ i 8) n) do (wr64 (+ to i) (rd64 (+ from i))) (inc i 8))
        (loop while (< i n) do (wr8 (+ to i) (rd8 (+ from i))) (inc i)))
      (lets ((i u32 n))
        (loop while (>= i 8) do (setq i (w- i 8)) (wr64 (+ to i) (rd64 (+ from i))))
        (loop while (> i 0) do (setq i (w- i 1)) (wr8 (+ to i) (rd8 (+ from i))))))
  nil)

;;; ---- slots ------------------------------------------------------------------------------------------------------
;;; src/isa/cil/state.lisp: a 32-bit integer, and a native int of a 32-bit model, is sign-extended to the slot's 64
;;; bits, an address zero-extended, a float32 its 32 bits; the kind of each slot is beside it (+K-*+)
(defmacro native-in (x) "a native unsigned integer out of a slot" `(if (= (ptr-bytes) 4) (wrap 32 ,x) ,x))
(defmacro native-out (x) `(if (= (ptr-bytes) 4) (wrap 64 (sext 32 (wrap 32 ,x))) (wrap 64 ,x)))

(defmacro push-slot (x kind)
  "push the slot X of KIND"
  (let ((v (gensym "V")) (sp (gensym "SP")))
    `(let ((,v ,x) (,sp (cil-sp cpu)))
       (declare (type u64 ,v) (type u16 ,sp))
       (setf (aref (cil-slots cpu) ,sp) ,v
             (aref (cil-kinds cpu) ,sp) ,kind
             (cil-sp cpu) (wrap 16 (+ ,sp 1)))
       nil)))
(defmacro push-ref (x) `(push-slot (wrap 32 ,x) +k-ref+))
(defmacro push-i4 (x) `(push-slot (wrap 64 ,x) +k-i4+))
