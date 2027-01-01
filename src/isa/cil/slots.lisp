;;;; slots.lisp - the kinds of slots, and values of a type in memory: fields, elements, boxes, locals with an address.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defmacro kind-at (k) "the kind of the slot K from the stack pointer" `(reg kind (wrap 16 (+ (reg sp) ,k))))
(defmacro set-kind-at (k v) `(set-reg kind (wrap 16 (+ (reg sp) ,k)) ,v))
(defmacro slot-kind (n) "the kind of slot N, without the mark of a declared type" `(logand (reg kind ,n) #x7F))
(defmacro push-typed (v k)
  "push V, a value of the kind K in its slot form"
  (let ((value (gensym "V")) (kind (gensym "K")))
    `(let ((,value ,v) (,kind ,k))
       (set-stack-u64 0 ,value)
       (set-kind-at 0 ,kind)
       (move-sp 1))))

(defmacro flag-p (word mask) `(/= (logand ,word ,mask) 0))

(defmacro et-case (x &rest clauses)
  "CASE on an element type, its keys the names +ET-*+"
  `(case ,x
     ,@(loop for (keys . body) in clauses
             collect (if (eq keys t) `(otherwise ,@body) `(,(mapcar #'symbol-value keys) ,@body)))))

;;; a pointer-sized word of memory: an address is zero-extended into a slot, a native int sign-extended
(defmacro mem-ptr (a) `(mem ,(* 8 (cil-model-ptr-bytes)) ,a))
(defmacro set-mem-ptr (a v)
  (let ((w (* 8 (cil-model-ptr-bytes)))) `(set-mem ,w ,a (wrap ,w ,v))))
(defmacro ptr-value (v) "the address V of the model's width in a slot" `(wrap ,(* 8 (cil-model-ptr-bytes)) ,v))
(defmacro int-value (v) "the native int V of the model's width in a slot" `(wrap 64 (sext ,(* 8 (cil-model-ptr-bytes)) ,v)))

;;; ---- kinds and types ----------------------------------------------------------------------------

(defun cil-stack-kind (k)
  "the kind on the evaluation stack of a value from a place of the kind K (ECMA-335 III.1.1.1: small integers widen)"
  (declare (type (unsigned-byte 8) k))
  (let ((p (logand k #x7F))) (if (>= p +k-i1+) +k-i4+ p)))

(defun cil-plain-type (cpu type)
  "TYPE, or the underlying type of the enumeration TYPE (ECMA-335 I.8.5.2)"
  (declare (type cil cpu) (type (unsigned-byte 32) type) (ignorable cpu))
  (with-isa (cil)
    (let ((elem (mem 32 (+ type +typ-elem+))))
      (declare (type (unsigned-byte 32) elem))
      (if (and (flag-p (mem 32 (+ type +typ-flags+)) +typf-enum+) (/= elem 0)) elem type))))

(defun cil-type-kind (cpu type)
  "the kind of a place of TYPE"
  (declare (type cil cpu) (type (unsigned-byte 32) type))
  (with-isa (cil)
    (let* ((plain (cil-plain-type cpu type))
           (value (flag-p (mem 32 (+ plain +typ-flags+)) +typf-value+)))
      (declare (type (unsigned-byte 32) plain))
      (et-case (mem 32 (+ plain +typ-kind+))
        ((+et-boolean+ +et-u1+) +k-u1+)
        ((+et-i1+) +k-i1+)
        ((+et-char+ +et-u2+) +k-u2+)
        ((+et-i2+) +k-i2+)
        ((+et-i4+ +et-u4+) +k-i4+)
        ((+et-i8+ +et-u8+) +k-i8+)
        ((+et-r4+) +k-r4+)
        ((+et-r8+) +k-r8+)
        ((+et-i+ +et-u+ +et-ptr+ +et-fnptr+) +k-i+)
        ((+et-byref+) +k-byref+)
        ((+et-valuetype+ +et-typedbyref+) +k-struct+)
        (t (if value +k-struct+ +k-ref+))))))

(defun cil-kind-bytes (cpu k type)
  "bytes of a place of the kind K and TYPE (a struct's, without the header of its box)"
  (declare (type cil cpu) (type (unsigned-byte 8) k) (type (unsigned-byte 32) type) (ignorable cpu))
  (with-isa (cil)
    (cond ((or (= k +k-i1+) (= k +k-u1+)) 1)
          ((or (= k +k-i2+) (= k +k-u2+)) 2)
          ((or (= k +k-i4+) (= k +k-r4+)) 4)
          ((or (= k +k-i8+) (= k +k-r8+)) 8)
          ((= k +k-struct+)
           (let ((size (mem 32 (+ type +typ-size+))))
             (declare (type (unsigned-byte 32) size))
             (if (> size +obj-header+) (- size +obj-header+) 0)))
          (t (cil-ptr-bytes)))))

(defun cil-type-bytes (cpu type)
  "sizeof TYPE (ECMA-335 III.4.25): of a reference, for a reference type"
  (declare (type cil cpu) (type (unsigned-byte 32) type))
  (cil-kind-bytes cpu (cil-type-kind cpu type) type))

;;; ---- blocks of memory ---------------------------------------------------------------------------

(defun cil-copy-block (cpu to from n)
  "N bytes, as if through a buffer. Aligned words go whole, so that another thread never sees half a reference
(ECMA-335 I.12.6.6)"
  (declare (type cil cpu) (type (unsigned-byte 64) to from n) (ignorable cpu))
  (with-isa (cil)
    (if (or (<= to from) (>= to (wrap 64 (+ from n))))
        (let ((i 0))
          (declare (type (unsigned-byte 64) i))
          (loop (when (> 8 (- n i)) (return))
                (set-mem 64 (+ to i) (mem 64 (+ from i)))
                (setq i (+ i 8)))
          (loop (when (>= i n) (return))
                (set-mem 8 (+ to i) (mem 8 (+ from i)))
                (setq i (+ i 1))))
        (let ((i n))
          (declare (type (unsigned-byte 64) i))
          (loop (when (< i 8) (return))
                (setq i (- i 8))
                (set-mem 64 (+ to i) (mem 64 (+ from i))))
          (loop (when (= i 0) (return))
                (setq i (- i 1))
                (set-mem 8 (+ to i) (mem 8 (+ from i)))))))
  nil)

(defun cil-fill-block (cpu to byte n)
  (declare (type cil cpu) (type (unsigned-byte 64) to n) (type (unsigned-byte 8) byte) (ignorable cpu))
  (with-isa (cil)
    (let ((i 0) (word (wrap 64 (* byte #x0101010101010101))))
      (declare (type (unsigned-byte 64) i word))
      (loop (when (> 8 (- n i)) (return))
            (set-mem 64 (+ to i) word)
            (setq i (+ i 8)))
      (loop (when (>= i n) (return))
            (set-mem 8 (+ to i) byte)
            (setq i (+ i 1)))))
  nil)

;;; ---- values in memory ---------------------------------------------------------------------------

(defun cil-box-data (cpu type from)
  "reference to a new box of the struct TYPE, its data copied from FROM (0: left zero); 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) type) (type (unsigned-byte 64) from))
  (with-isa (cil)
    (let ((ref (cil-alloc-object cpu type (mem 32 (+ type +typ-size+)) 0)))
      (declare (type (unsigned-byte 64) ref))
      (when (and (/= ref 0) (/= from 0))
        (cil-copy-block cpu (+ ref +obj-header+) from (cil-kind-bytes cpu +k-struct+ type)))
      ref)))

(defun cil-load-value (cpu k type at)
  "the slot form of the value of the kind K and TYPE at the address AT. A struct gets a box: 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 8) k) (type (unsigned-byte 32) type) (type (unsigned-byte 64) at))
  (with-isa (cil)
    (cond ((= k +k-i4+) (wrap 64 (sext 32 (mem 32 at))))
          ((or (= k +k-i8+) (= k +k-r8+)) (mem 64 at))
          ((= k +k-r4+) (mem 32 at))
          ((= k +k-i1+) (wrap 64 (sext 8 (mem 8 at))))
          ((= k +k-u1+) (mem 8 at))
          ((= k +k-i2+) (wrap 64 (sext 16 (mem 16 at))))
          ((= k +k-u2+) (mem 16 at))
          ((= k +k-i+) (int-value (mem-ptr at)))
          ((= k +k-struct+) (cil-box-data cpu type at))
          (t (mem-ptr at)))))

(defun cil-store-value (cpu k type at v)
  "store V, of the kind K in its slot form, in the place of TYPE at AT"
  (declare (type cil cpu) (type (unsigned-byte 8) k) (type (unsigned-byte 32) type) (type (unsigned-byte 64) at v))
  (with-isa (cil)
    (cond ((or (= k +k-i4+) (= k +k-r4+)) (set-mem 32 at (wrap 32 v)))
          ((or (= k +k-i8+) (= k +k-r8+)) (set-mem 64 at v))
          ((or (= k +k-i1+) (= k +k-u1+)) (set-mem 8 at (wrap 8 v)))
          ((or (= k +k-i2+) (= k +k-u2+)) (set-mem 16 at (wrap 16 v)))
          ((= k +k-struct+)
           (when (/= v 0) (cil-copy-block cpu at (+ v +obj-header+) (cil-kind-bytes cpu k type))))
          (t (set-mem-ptr at v))))
  nil)

(defun cil-coerce (cpu n k)
  "convert the value of slot N to what a place of the kind K takes (ECMA-335 III.1.6, implicit argument coercion;
III.1.1.1 for the two F formats), still in its slot form, and give the slot that kind"
  (declare (type cil cpu) (type (unsigned-byte 16) n) (type (unsigned-byte 8) k))
  (with-isa (cil)
    (let ((v (reg slot n)) (from (slot-kind n)))
      (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) from))
      (set-reg slot n
               (cond ((and (= k +k-r4+) (= from +k-r8+)) (fcvt :f32 :f64 :rne v))
                     ((and (= k +k-r8+) (= from +k-r4+)) (fcvt :f64 :f32 :rne (wrap 32 v)))
                     ((= k +k-i4+) (wrap 64 (sext 32 v)))
                     ((= k +k-i1+) (wrap 64 (sext 8 v)))
                     ((= k +k-u1+) (wrap 8 v))
                     ((= k +k-i2+) (wrap 64 (sext 16 v)))
                     ((= k +k-u2+) (wrap 16 v))
                     ((= k +k-i+) (int-value v))
                     ((or (= k +k-ref+) (= k +k-byref+)) (ptr-value v))
                     (t v)))
      (set-reg kind n (cil-stack-kind k))))
  nil)

(defun cil-coerce-top (cpu k)
  (declare (type cil cpu) (type (unsigned-byte 8) k))
  (with-isa (cil) (cil-coerce cpu (wrap 16 (+ (reg sp) -1)) k))
  +p-none+)

;;; ---- locals and arguments -----------------------------------------------------------------------
;;; A struct local is a reference to its own box. A local of another type whose address is taken moves to memory, to
;;; the one element of a vector of its type, and its slot then refers to that vector: +K-HOME+. So the collector
;;; meets no object of a new sort, and an address (a byref) is an interior pointer that outlives the slot safely.

(defun cil-vector-elem (cpu ref)
  "the element type of the vector REF: its array type's, or that type itself when it has none (the default CIL-ARRAY-TYPE)"
  (declare (type cil cpu) (type (unsigned-byte 64) ref) (ignorable cpu))
  (with-isa (cil)
    (let* ((type (mem 32 (+ ref +obj-type+))) (elem (mem 32 (+ type +typ-elem+))))
      (declare (type (unsigned-byte 32) type elem))
      (if (and (/= elem 0) (flag-p (mem 32 (+ type +typ-flags+)) +typf-array+)) elem type))))

(defun cil-elem-bytes (cpu array-type elem)
  "bytes from one element to the next in a vector of ARRAY-TYPE, whose element type is ELEM"
  (declare (type cil cpu) (type (unsigned-byte 32) array-type elem))
  (with-isa (cil)
    (let ((size (mem 32 (+ array-type +typ-elem-size+))))
      (declare (type (unsigned-byte 32) size))
      (if (and (/= size 0) (flag-p (mem 32 (+ array-type +typ-flags+)) +typf-array+))
          size
          (cil-type-bytes cpu elem)))))

(defun cil-new-vector (cpu elem n)
  "reference to a vector of N elements of type ELEM; 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) elem n))
  (let ((type (cil-array-type cpu elem)))
    (declare (type (unsigned-byte 32) type))
    (if (= type 0)
        0
        (cil-alloc-object cpu type (+ +obj-header+ (* n (cil-elem-bytes cpu type elem))) n))))

(defun cil-read-slot (cpu n)
  "prepare the push of the local or argument in slot N"
  (declare (type cil cpu) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((k (slot-kind n)) (v (reg slot n)))
      (declare (type (unsigned-byte 8) k) (type (unsigned-byte 64) v))
      (cond ((= k +k-struct+)
             (let ((box (if (= v 0) 0 (cil-box-data cpu (mem 32 (+ v +obj-type+)) (+ v +obj-header+)))))
               (declare (type (unsigned-byte 64) box))
               (when (= (cil-exc cpu) 0) (push-typed box +k-struct+)))
             (logior +p-done+ +p-none+))
            ((= k +k-home+)
             (let* ((elem (cil-vector-elem cpu v)) (ek (cil-type-kind cpu elem)))
               (declare (type (unsigned-byte 32) elem) (type (unsigned-byte 8) ek))
               (push-typed (cil-load-value cpu ek elem (+ v +obj-header+)) (cil-stack-kind ek)))
             (logior +p-done+ +p-none+))
            (t (cil-stack-kind k))))))

(defun cil-write-slot (cpu n)
  "prepare the pop into the local or argument in slot N"
  (declare (type cil cpu) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((k (slot-kind n)) (home (reg slot n)) (top (wrap 16 (+ (reg sp) -1))))
      (declare (type (unsigned-byte 8) k) (type (unsigned-byte 64) home) (type (unsigned-byte 16) top))
      (cond ((= k +k-home+)
             (let* ((elem (cil-vector-elem cpu home)) (ek (cil-type-kind cpu elem)))
               (declare (type (unsigned-byte 32) elem) (type (unsigned-byte 8) ek))
               (cil-coerce cpu top ek)
               (cil-store-value cpu ek elem (+ home +obj-header+) (reg slot top)))
             (move-sp -1)
             (logior +p-done+ +p-none+))
            ((and (= k +k-struct+) (/= home 0))
             (cil-store-value cpu k (mem 32 (+ home +obj-type+)) (+ home +obj-header+) (reg slot top))
             (move-sp -1)
             (logior +p-done+ +p-none+))
            ((flag-p (reg kind n) +k-declared+)
             (cil-coerce cpu top k)
             +p-none+)
            (t (set-reg kind n (slot-kind top))
               +p-none+)))))

(defun cil-slot-address (cpu n type)
  "push the address of the local or argument in slot N, of TYPE (ldloca, ldarga)"
  (declare (type cil cpu) (type (unsigned-byte 16) n) (type (unsigned-byte 32) type))
  (with-isa (cil)
    (let ((k (slot-kind n)))
      (declare (type (unsigned-byte 8) k))
      (cond ((and (/= k +k-home+) (/= k +k-struct+) (= type 0))
             (raise :refused :address (insn-pc)))   ; no type says how wide the place is
            (t
             (when (and (/= k +k-home+) (/= k +k-struct+))
               (let ((home (cil-new-vector cpu type 1)) (tk (cil-type-kind cpu type)))
                 (declare (type (unsigned-byte 64) home) (type (unsigned-byte 8) tk))
                 (when (/= home 0)
                   (cil-store-value cpu tk type (+ home +obj-header+) (reg slot n))
                   (set-reg slot n home)
                   (set-reg kind n (logior +k-declared+ +k-home+)))))
             (when (= (cil-exc cpu) 0)
               (push-typed (ptr-value (+ (reg slot n) +obj-header+)) +k-byref+))))))
  nil)

;;; ---- operands of numeric instructions -------------------------------------------------------------

(defun cil-dup-slot (cpu)
  (declare (type cil cpu))
  (with-isa (cil)
    (let ((k (kind-at -1)))
      (declare (type (unsigned-byte 8) k))
      (if (= k +k-struct+) (logior +p-copy+ k) k))))

(defmacro narrow-kind-p (k)
  "a value of the kind K has 32 bits in this model"
  (if (= (cil-model-ptr-bytes) 4)
      `(or (= ,k +k-i4+) (= ,k +k-i+) (= ,k +k-ref+) (= ,k +k-byref+))
      `(= ,k +k-i4+)))

(defun cil-pick (cpu operands i4 r kind)
  "the set of meanings and the result's kind of a numeric instruction. OPERANDS: 1 one, 2 two of one type, 3 a value
and a shift count (III.1.5, tables 2 to 7). I4 and R are 1 when the instruction has such a meaning."
  (declare (type cil cpu) (type (unsigned-byte 8) operands i4 r kind))
  (with-isa (cil)
    (let* ((b (kind-at -1)) (a (if (= operands 1) b (kind-at -2))) (set 0) (result kind))
      (declare (type (unsigned-byte 8) a b set result))
      (when (= operands 3) (setq b a))
      (cond ((or (= a +k-r4+) (= a +k-r8+) (= b +k-r4+) (= b +k-r8+))
             (when (or (= r 0) (not (or (= a +k-r4+) (= a +k-r8+))) (not (or (= b +k-r4+) (= b +k-r8+))))
               (raise :illegal)
               (return-from cil-pick (logior +p-done+ +p-none+)))
             ;; float32 with float64: in the wider format
             (when (/= a b)
               (cil-coerce cpu (wrap 16 (+ (reg sp) (if (= a +k-r4+) -2 -1))) +k-r8+)
               (setq a +k-r8+))
             (setq set (if (= a +k-r4+) 2 3))
             (when (= kind +by-operands+) (setq result a)))
            (t
             (when (and (= i4 1) (narrow-kind-p a) (narrow-kind-p b)) (setq set 1))
             (when (= kind +by-operands+)
               (setq result
                     (cond ((= a b) (if (and (= operands 2) (= a +k-byref+)) +k-i+ a))   ; & - & is a native int
                           ((or (= a +k-byref+) (= b +k-byref+)) +k-byref+)
                           ((or (= a +k-i+) (= b +k-i+) (= a +k-ref+) (= b +k-ref+)) +k-i+)
                           (t +k-i8+))))))
      (logior (ash set +p-set+) result))))

(defun cil-finish (cpu prepared)
  "the kinds' part of an instruction after its body, which raised nothing"
  (declare (type cil cpu) (type (unsigned-byte 16) prepared))
  (with-isa (cil)
    (let ((k (logand prepared #xFF)))
      (declare (type (unsigned-byte 8) k))
      (when (/= k +p-none+)
        (set-kind-at -1 k)
        (when (or (= k +k-ref+) (= k +k-byref+)) (set-stack-u64 -1 (ptr-value (stack-u64 -1))))
        (when (flag-p prepared +p-copy+)
          (let ((v (stack-u64 -1)))
            (declare (type (unsigned-byte 64) v))
            (set-stack-u64 -1 (if (= v 0) 0 (cil-box-data cpu (mem 32 (+ v +obj-type+)) (+ v +obj-header+))))))))
    (when (and (/= (cil-pfx cpu) 0) (not (flag-p prepared +p-prefix+)))
      ;; a volatile access is before every later one (ECMA-335 I.12.6.7); its prefix put it after every earlier one
      (when (flag-p (cil-pfx cpu) +pfx-volatile+) (order-accesses :ll :ls :ss :sl))
      (setf (cil-pfx cpu) 0
            (cil-ctype cpu) 0)))
  nil)
