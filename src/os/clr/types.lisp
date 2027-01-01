;;;; types.lisp - types at run time: names, layout, instances of generic types, arrays, members by signature.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An instance of a generic type has records of its own (ECMA-335 I.8.9.1, II.9): CLR-TYPE-INSTANCE copies the open
;;;; type's, with its parameters put in (CLR-SUBST). The bodies are shared: a body asks its method's record for the
;;;; type arguments (TARG, MARG). An array T[] is an instance of the hidden System.SZArray`1, whose methods are what
;;;; an array has beyond System.Array (I.8.9.1, IList<T> and the interfaces under it).

(in-package :os.clr)

(declaim (type u32 *meta-at* *meta-left* *one-arg*)
         (type (simple-array u32 (1024)) *array-cache*)
         (type (simple-array u32 (1024)) *array-chains*)
         (type (simple-array u32 (256)) *method-chains*))
(defparameter *meta-at* 0 "the block that records are made in")
(defparameter *meta-left* 0)
(defparameter *one-arg* 0 "room for one type argument")
(defparameter *array-cache* (make-array 1024 :element-type 'u32 :initial-element 0) "vectors, by their element type")
(defparameter *array-chains* (make-array 1024 :element-type 'u32 :initial-element 0)
  "the arrays of a rank, managed pointers and pointers made, by their element type")
(defparameter *method-chains* (make-array 256 :element-type 'u32 :initial-element 0)
  "the instances of generic methods, by their open method")
(defconstant +meta-block+ 32768)

(defun meta-new (cpu n)
  "N zeroed bytes for a record, 16-aligned -> their address, or 0"
  (declare (type cil cpu) (type u32 n))
  (let ((n (align-up n 16)))
    (declare (type u32 n))
    (when (> n *meta-left*)
      (let* ((size (if (> n +meta-block+) n +meta-block+)) (b (gc-block cpu size)))
        (declare (type u32 size b))
        (when (= b 0) (return-from meta-new 0))
        (setq *meta-at* b *meta-left* size)))
    (let ((a *meta-at*))
      (setq *meta-at* (w+ a n) *meta-left* (- *meta-left* n))
      a)))

;;; ---- names ------------------------------------------------------------------------------------------------------

(defun clr-type-named (ns name)
  "the library's type of the NUL-ended UTF-8 names, whatever assembly it is asked of -> its record, or 0. A nested
type's name is Outer+Inner"
  (declare (type u32 ns name))
  (dotimes (i (lib-type-count))
    (let ((type (nth32 *clr-types* i)))
      (declare (type u32 type))
      (when (and (= (cstr= (fld type +typ-name+) name) 1) (= (cstr= (fld type +typ-namespace+) ns) 1))
        (return-from clr-type-named type))))
  0)

;;; ---- sizes ------------------------------------------------------------------------------------------------------

(defun kind-bytes (kind)
  "the bytes of a primitive in a field or an element (I.12.1), 0 for no primitive"
  (declare (type u32 kind))
  (cond ((or (= kind +et-boolean+) (= kind +et-i1+) (= kind +et-u1+)) 1)
        ((or (= kind +et-char+) (= kind +et-i2+) (= kind +et-u2+)) 2)
        ((or (= kind +et-i4+) (= kind +et-u4+) (= kind +et-r4+)) 4)
        ((or (= kind +et-i8+) (= kind +et-u8+) (= kind +et-r8+)) 8)
        ((or (= kind +et-i+) (= kind +et-u+) (= kind +et-ptr+) (= kind +et-fnptr+)) (ptr-bytes))
        (t 0)))

(defun struct-type-p (type)
  "T for a value type that is neither a primitive nor an enum: its slot is a reference to a boxed copy"
  (declare (type u32 type))
  (and (= (fld type +typ-kind+) +et-valuetype+) (not (flagp (fld type +typ-flags+) +typf-enum+))))

(defun prim-kind (type)
  "the element type of a primitive or of an enum's underlying type; otherwise TYPE's own kind"
  (declare (type u32 type))
  (if (and (flagp (fld type +typ-flags+) +typf-enum+) (/= (fld type +typ-elem+) 0))
      (fld (fld type +typ-elem+) +typ-kind+)
      (fld type +typ-kind+)))

(defun value-bytes (type)
  "the bytes of a value of TYPE in a field or an element"
  (declare (type u32 type))
  (cond ((struct-type-p type)
         (when (= (fld type +typ-size+) 0) (layout-instance type))
         (- (fld type +typ-size+) +obj-header+))
        ((ref-type-p type) (ptr-bytes))
        (t (let ((n (kind-bytes (prim-kind type)))) (declare (type u32 n)) (if (= n 0) (ptr-bytes) n)))))

(defun value-align (type)
  (declare (type u32 type))
  (if (struct-type-p type)
      (progn (value-bytes type) (let ((a (fld type +typ-align+))) (declare (type u32 a)) (if (= a 0) 1 a)))
      (value-bytes type)))

(defun layout-instance (type)
  "the offsets of TYPE's instance fields in the order declared, each on a multiple of its size (II.10.7, sequential),
its size, alignment and reference map; a type with a size is not changed"
  (declare (type u32 type))
  (when (/= (fld type +typ-size+) 0) (return-from layout-instance nil))
  (lets ((parent u32 (fld type +typ-parent+)) (at u32 +obj-header+) (al u32 1) (map u32 0)
         (n u32 (fld type +typ-n-fields+)) (fs u32 (fld type +typ-fields+)) (i u32 0)
         (value u32 (logand (fld type +typ-flags+) +typf-value+)))
    (when (and (/= parent 0) (= value 0))
      (layout-instance parent)
      (setq at (fld parent +typ-size+) al (fld parent +typ-align+) map (fld parent +typ-refmap+)))
    (loop while (< i n) do
      (lets ((f u32 (nth32 fs i)) (flags u32 (fld f +fld-flags+)) (ft u32 (fld f +fld-type+)) (b u32 8) (a u32 8)
             (fm u32 0) (ref u32 0))
        (unless (or (flagp flags +fldf-literal+) (flagp flags +fldf-static+))
          (when (/= ft 0)
            (setq b (value-bytes ft) a (value-align ft))
            (if (ref-type-p ft) (setq ref 1) (when (struct-type-p ft) (setq fm (fld ft +typ-refmap+)))))
          (setq at (align-up at a))
          (when (> a al) (setq al a))
          (set-fld f +fld-off+ at)
          (when (or (= ref 1) (/= fm 0))
            (let ((w (truncate (- at +obj-header+) (ptr-bytes))))
              (declare (type u32 w))
              (when (= ref 1) (setq fm 1))
              ;; bit 31: the fields say it
              (if (or (flagp fm #x80000000) (> (+ w (integer-length fm)) 31))
                  (setq map (logior map #x80000000))
                  (setq map (logior map (wrap 32 (ash fm w)))))))
          (inc at b)))
      (inc i))
    (when (and (= value 1) (= at +obj-header+)) (inc at))            ; an empty struct has one byte (II.10.1.2)
    (when (= value 1) (setq at (w+ +obj-header+ (align-up (- at +obj-header+) al))))
    (set-fld type +typ-size+ at)
    (set-fld type +typ-align+ al)
    (set-fld type +typ-refmap+ map)
    ;; vectors of this struct that were made before it had a size
    (when (and (= value 1) (struct-type-p type))
      (lets ((a u32 (fld (type-rec "System.SZArray`1") +typh-next+)))
        (loop while (/= a 0) do
          (when (= (fld a +typ-elem+) type) (set-fld a +typ-elem-size+ (- at +obj-header+)))
          (setq a (fld a +typh-next+))))))
  nil)

(defun clr-layout-type (type)
  "LAYOUT-INSTANCE, then the offsets of TYPE's static fields -> the bytes of the statics, whose block the caller makes.
+TYP-PARENT+ and the fields' +FLD-TYPE+ say it all. The instance is first: a static field may be of TYPE itself, as
TimeSpan.Zero is"
  (declare (type u32 type))
  (layout-instance type)
  (lets ((st u32 0) (n u32 (fld type +typ-n-fields+)) (fs u32 (fld type +typ-fields+)) (i u32 0))
    (loop while (< i n) do
      (lets ((f u32 (nth32 fs i)) (flags u32 (fld f +fld-flags+)) (ft u32 (fld f +fld-type+)) (b u32 8) (a u32 8))
        (when (and (flagp flags +fldf-static+) (not (flagp flags +fldf-literal+)))
          (when (/= ft 0) (setq b (value-bytes ft) a (value-align ft)))
          (setq st (align-up st a))
          (set-fld f +fld-off+ st)
          (inc st b)))
      (inc i))
    st))

(defun make-statics (cpu type bytes)
  "the block of TYPE's static fields, of BYTES, a root"
  (declare (type cil cpu) (type u32 type bytes))
  (when (and (> bytes 0) (= (fld type +typ-statics+) 0))
    (set-fld type +typ-statics+ (meta-new cpu bytes))
    (clr-note-statics type))
  nil)

;;; ---- instances --------------------------------------------------------------------------------------------------

(defun copy-record (to from n)
  (declare (type u32 to from n))
  (dotimes (i (ash n -2)) (set-nth32 to i (nth32 from i)))
  nil)

(defun clr-subst (cpu type args margs)
  "TYPE with the arguments ARGS of its type and MARGS of its method (tables of a count and records) for its
parameters -> a record, or 0"
  (declare (type cil cpu) (type u32 type args margs))
  (when (or (= type 0) (not (lib-type-p type))) (return-from clr-subst type))
  (lets ((kind u32 (fld type +typ-kind+)) (i u32 (fld type +typ-token+)))
    (cond ((= kind +et-var+) (if (or (= args 0) (>= i (rd32 args))) type (nth32 args (+ i 1))))
          ((= kind +et-mvar+) (if (or (= margs 0) (>= i (rd32 margs))) type (nth32 margs (+ i 1))))
          ((= kind +et-genericinst+)
           (lets ((open u32 (fld type +typ-elem+)) (own u32 (fld type +typ-inst+)) (n u32 (rd32 own)) (k u32 0)
                  (table u32 (meta-new cpu (+ 4 (* 4 n)))))
             (when (= table 0) (return-from clr-subst 0))
             (loop while (< k n) do
               (let ((x (clr-subst cpu (nth32 own (+ k 1)) args margs)))
                 (declare (type u32 x))
                 (when (= x 0) (return-from clr-subst 0))
                 (set-nth32 table k x))
               (inc k))
             (clr-type-instance cpu open n table)))
          ((and (or (= kind +et-szarray+) (= kind +et-array+) (= kind +et-byref+) (= kind +et-ptr+))
                (= (fld type +typ-size+) 0))
           (let ((e (clr-subst cpu (fld type +typ-elem+) args margs)))
             (declare (type u32 e))
             (cond ((= e 0) 0)
                   ((= kind +et-szarray+) (clr-array-of cpu e))
                   ((= kind +et-array+) (clr-array-rank-of cpu e (ash (fld type +typh-arity+) -24)))
                   (t (pointer-to cpu e kind)))))
          (t type))))

(defun open-of (type)
  "the open type of an instance of the library, or 0"
  (declare (type u32 type))
  (if (lib-type-p type) (fld type +typh-open+) 0))

(defun own-method (type mth)
  "the method of TYPE, or of a parent, that stands where MTH does in the open type"
  (declare (type u32 type mth))
  (lets ((owner u32 (fld mth +mth-owner+)) (at u32 type))
    (loop while (/= at 0) do
      (let ((open (open-of at)))
        (declare (type u32 open))
        (when (= at owner) (return-from own-method mth))
        (when (or (= open owner) (and (/= (open-of owner) 0) (= open (open-of owner))))
          (let ((from (if (= open owner) owner (open-of owner))) (k 0))
            (declare (type u32 from k))
            (loop while (< k (fld from +typ-n-methods+)) do
              (when (= (nth32 (fld owner +typ-methods+) k) mth)
                (return-from own-method (nth32 (fld at +typ-methods+) k)))
              (inc k))))
        ;; a parent named with arguments stands for its open type in the open type's tables
        (setq at (fld at +typ-parent+)))))
  mth)

(defun slot-types-with (cpu table n args margs)
  "the table of N slot types with the arguments put in"
  (declare (type cil cpu) (type u32 table n args margs))
  (let ((to (meta-new cpu (* 4 (+ n 1)))))
    (declare (type u32 to))
    (when (/= to 0)
      (dotimes (k n) (set-nth32 to k (clr-subst cpu (nth32 table k) args margs))))
    to))

(defun clr-type-instance (cpu open n args)
  "the instance of the library's generic type OPEN with the N type records at ARGS -> its record, made once, or 0"
  (declare (type cil cpu) (type u32 open n args))
  (when (or (not (lib-type-p open)) (/= n (logand (fld open +typh-arity+) 255))) (return-from clr-type-instance 0))
  (lets ((at u32 (fld open +typh-next+)))
    (loop while (/= at 0) do
      (let ((own (fld at +typ-inst+)) (same 1))
        (declare (type u32 own) (type u32 same))
        (dotimes (k n) (when (/= (nth32 own (+ k 1)) (nth32 args k)) (setq same 0)))
        (when (= same 1) (return-from clr-type-instance at)))
      (setq at (fld at +typh-next+))))
  (lets ((rec u32 (meta-new cpu (+ +typh-bytes+ +typ-record-size+))) (table u32 (meta-new cpu (+ 4 (* 4 n)))) (type u32 0)
         (nf u32 (fld open +typ-n-fields+)) (nm u32 (fld open +typ-n-methods+)) (nv u32 (fld open +typ-n-vtable+))
         (ni u32 (fld open +typ-n-ifaces+)) (k u32 0) (at u32 0))
    (when (or (= rec 0) (= table 0)) (return-from clr-type-instance 0))
    (setq type (w+ rec +typh-bytes+))
    (wr32 table n)
    (dotimes (j n) (set-nth32 table (+ j 1) (nth32 args j)))
    (copy-record rec (+ open (- +typh-bytes+)) (+ +typh-bytes+ +typ-record-size+))
    (set-fld type +typh-open+ open)
    (set-fld type +typh-next+ (fld open +typh-next+))
    (set-fld open +typh-next+ type)                                  ; before its members: they may name it
    (set-fld type +typ-inst+ table)
    (set-fld type +typ-size+ 0)
    (set-fld type +typ-statics+ 0)
    (set-fld type +typ-cctor-state+ 0)
    (set-fld type +typ-parent+ (clr-subst cpu (fld open +typ-parent+) table 0))
    ;; the fields
    (when (> nf 0)
      (setq at (meta-new cpu (* nf (+ 4 +fld-stride+))))
      (when (= at 0) (return-from clr-type-instance 0))
      (set-fld type +typ-fields+ at)
      (setq k 0)
      (loop while (< k nf) do
        (lets ((from u32 (nth32 (fld open +typ-fields+) k)) (to u32 (w+ at (* 4 nf) (* k +fld-stride+) 4)))
          (copy-record (+ to -4) (+ from -4) +fld-stride+)
          (set-fld to +fld-type+ (clr-subst cpu (fld from +fld-type+) table 0))
          (set-fld to +fld-owner+ type)
          (set-nth32 at k to))
        (inc k)))
    ;; the methods
    (when (> nm 0)
      (setq at (meta-new cpu (* nm (+ 4 +mth-stride+))))
      (when (= at 0) (return-from clr-type-instance 0))
      (set-fld type +typ-methods+ at)
      (setq k 0)
      (loop while (< k nm) do
        (lets ((from u32 (nth32 (fld open +typ-methods+) k)) (to u32 (w+ at (* 4 nm) (* k +mth-stride+) 4)))
          (copy-record (+ to -4) (+ from -4) +mth-stride+)
          (set-fld to +mth-owner+ type)
          (set-fld to +mth-locals-sig+ (slot-types-with cpu (fld from +mth-locals-sig+)
                                                        (+ (fld from +mth-nargs+) 1) table 0))
          (set-nth32 at k to)
          (when (= (fld open +typ-cctor+) from) (set-fld type +typ-cctor+ to)))
        (inc k)))
    ;; the virtual methods
    (when (> nv 0)
      (setq at (meta-new cpu (* 4 nv)) k 0)
      (when (= at 0) (return-from clr-type-instance 0))
      (loop while (< k nv) do
        (set-nth32 at k (own-method type (nth32 (fld open +typ-vtable+) k)))
        (inc k))
      (set-fld type +typ-vtable+ at))
    ;; the interfaces
    (when (> ni 0) (set-fld type +typ-ifaces+ (ifaces-with cpu type (fld open +typ-ifaces+) ni table)))
    (make-statics cpu type (clr-layout-type type))
    type))

(defun ifaces-with (cpu type from n args)
  "the table of N interfaces at FROM with the arguments ARGS put in, their methods TYPE's own"
  (declare (type cil cpu) (type u32 type from n args))
  (lets ((to u32 (meta-new cpu (* 8 n))) (k u32 0))
    (when (= to 0) (return-from ifaces-with 0))
    (loop while (< k n) do
      (lets ((i u32 (clr-subst cpu (nth32 from (* 2 k)) args 0)) (table u32 (nth32 from (+ 1 (* 2 k)))) (own u32 0)
             (j u32 0) (m u32 0))
        (when (and (/= table 0) (/= i 0))
          (setq m (fld i +typ-n-vtable+) own (meta-new cpu (+ 4 (* 4 m))))
          (when (/= own 0)
            (loop while (< j m) do
              (set-nth32 own j (own-method type (nth32 table j)))
              (inc j))))
        (set-nth32 to (* 2 k) i)
        (set-nth32 to (+ 1 (* 2 k)) own))
      (inc k))
    to))

(defun clr-method-instance (cpu mth n args)
  "the instance of the library's generic method MTH with the N type records at ARGS -> its record, made once, or 0"
  (declare (type cil cpu) (type u32 mth n args))
  (lets ((h u32 (logand (ash mth -2) 255)) (at u32 (aref *method-chains* h)))
    (loop while (/= at 0) do
      (when (= (fld at +mthh-open+) mth)
        (let ((same 1))
          (declare (type u32 same))
          (dotimes (k n) (when (/= (nth32 (fld at +mth-inst+) (+ k 1)) (nth32 args k)) (setq same 0)))
          (when (= same 1) (return-from clr-method-instance at))))
      (setq at (fld at +mthh-next+)))
    (lets ((rec u32 (meta-new cpu (+ 16 +mth-size+))) (table u32 (meta-new cpu (+ 4 (* 4 n)))) (to u32 (w+ rec 16)))
      (when (or (= rec 0) (= table 0)) (return-from clr-method-instance 0))
      (copy-record (+ to -4) (+ mth -4) +mth-stride+)
      (wr32 table n)
      (dotimes (k n) (set-nth32 table (+ k 1) (nth32 args k)))
      (set-fld to +mth-inst+ table)
      (set-fld to +mth-locals-sig+ (slot-types-with cpu (fld mth +mth-locals-sig+) (+ (fld mth +mth-nargs+) 1)
                                                    (fld (fld mth +mth-owner+) +typ-inst+) table))
      (set-fld to +mthh-open+ mth)
      (set-fld to +mthh-next+ (aref *method-chains* h))
      (setf (aref *method-chains* h) to)
      to)))

;;; ---- arrays and pointers ----------------------------------------------------------------------------------------

(defun made-of (elem kind rank)
  "the record of KIND and RANK over ELEM made before, or 0"
  (declare (type u32 elem kind rank))
  (lets ((at u32 (aref *array-chains* (logand (ash elem -4) 1023))))
    (loop while (/= at 0) do
      (when (and (= (fld at +typ-elem+) elem) (= (fld at +typ-kind+) kind) (= (ash (fld at +typh-arity+) -24) rank))
        (return-from made-of at))
      (setq at (fld at +typh-next+)))
    0))

(defun note-made (type elem)
  (declare (type u32 type elem))
  (let ((h (logand (ash elem -4) 1023)))
    (set-fld type +typh-next+ (aref *array-chains* h))
    (setf (aref *array-chains* h) type))
  nil)

(defun element-name (cpu elem suffix)
  "a NUL-ended name: ELEM's and the characters of SUFFIX, a word of up to four"
  (declare (type cil cpu) (type u32 elem suffix))
  (lets ((from u32 (fld elem +typ-name+)) (n u32 (if (= from 0) 0 (cstr-units from))) (to u32 (meta-new cpu (+ n 5))))
    (when (/= to 0)
      (copy-bytes to from n)
      (wr32 (+ to n) suffix))
    to))

(defun set-element (type elem)
  "the array TYPE's elements are ELEM; a struct that is not laid out yet says their bytes later (CLR-LAYOUT-TYPE)"
  (declare (type u32 type elem))
  (set-fld type +typ-elem+ elem)
  (set-fld type +typ-elem-size+
           (if (and (struct-type-p elem) (= (fld elem +typ-size+) 0)) 0 (value-bytes elem)))
  nil)

(defun finish-array (cpu type elem rank)
  "the instance TYPE of System.SZArray`1 or System.MDArray`1 made into ELEM's array of RANK dimensions"
  (declare (type cil cpu) (type u32 type elem rank))
  (set-fld type +typ-kind+ (if (= rank 1) +et-szarray+ +et-array+))
  (set-fld type +typ-flags+ (logior +typf-array+ +typf-sealed+))
  (set-element type elem)
  (set-fld type +typ-align+ 8)
  (set-fld type +typ-namespace+ (fld elem +typ-namespace+))
  (set-fld type +typ-name+ (element-name cpu elem (if (= rank 1) #x5D5B #x5D2C5B)))       ; "[]", "[,]"
  (set-fld type +typh-arity+ (wrap 32 (ash rank 24)))
  nil)

(defun clr-array-of (cpu elem)
  "the vector type whose elements are ELEM (I.8.9.1) -> its record, made once, or 0"
  (declare (type cil cpu) (type u32 elem))
  (when (= elem 0) (return-from clr-array-of 0))
  (lets ((h u32 (logand (ash elem -4) 1023)) (type u32 (aref *array-cache* h)))
    (when (and (/= type 0) (= (fld type +typ-elem+) elem)) (return-from clr-array-of type))
    (wr32 *one-arg* elem)
    ;; its methods name T[], which is the record being made
    (setq type (clr-type-instance cpu (type-rec "System.SZArray`1") 1 *one-arg*))
    (when (/= type 0)
      (when (/= (fld type +typ-kind+) +et-szarray+) (finish-array cpu type elem 1))
      (setf (aref *array-cache* h) type))
    type))

(defun clr-array-rank-of (cpu elem rank)
  "the array type of RANK dimensions"
  (declare (type cil cpu) (type u32 elem rank))
  (when (or (= rank 0) (> rank 32)) (return-from clr-array-rank-of 0))
  (let ((at (made-of elem +et-array+ rank)))
    (declare (type u32 at))
    (when (and (= at 0) (/= elem 0))
      (wr32 *one-arg* elem)
      (lets ((open u32 (type-rec "System.MDArray`1")))
        (setq at (clr-type-instance cpu open 1 *one-arg*))
        (when (/= at 0)
          ;; each rank is a type: it leaves the chain of the open type's instances for the chain of what is made of ELEM
          (set-fld open +typh-next+ (fld at +typh-next+))
          (finish-array cpu at elem rank)
          (note-made at elem))))
    at))

(defun pointer-to (cpu elem kind)
  "the managed (+ET-BYREF+) or native (+ET-PTR+) pointer type to ELEM"
  (declare (type cil cpu) (type u32 elem kind))
  (let ((at (made-of elem kind 0)))
    (declare (type u32 at))
    (when (= at 0)
      (let ((rec (meta-new cpu (+ +typh-bytes+ +typ-record-size+))))
        (declare (type u32 rec))
        (when (= rec 0) (return-from pointer-to 0))
        (setq at (w+ rec +typh-bytes+))
        (set-fld at +typ-kind+ kind)
        (set-fld at +typ-elem+ elem)
        (set-fld at +typ-size+ (+ +obj-header+ (ptr-bytes)))
        (set-fld at +typ-module+ +lib-module+)
        (set-fld at +typ-namespace+ (fld elem +typ-namespace+))
        (set-fld at +typ-name+ (element-name cpu elem (if (= kind +et-ptr+) 42 38)))
        (note-made at elem)))
    at))

;;; ---- members by name and signature ------------------------------------------------------------------------------

(declaim (type u32 *sig-a* *sig-b*))
(defparameter *sig-a* 0 "the place in the library's signature")
(defparameter *sig-b* 0 "and in the one asked for")

(defun sig-number ()
  "the compressed unsigned number at *SIG-B* (II.23.2)"
  (lets ((b u32 (rd8 *sig-b*)))
    (cond ((< b #x80) (inc *sig-b*) b)
          ((< b #xC0) (let ((v (logior (ash (logand b #x3F) 8) (rd8 (+ *sig-b* 1))))) (inc *sig-b* 2) v))
          (t (let ((v (logior (ash (logand b #x1F) 24) (ash (rd8 (+ *sig-b* 1)) 16) (ash (rd8 (+ *sig-b* 2)) 8)
                              (rd8 (+ *sig-b* 3)))))
               (inc *sig-b* 4)
               v)))))

(defun sig-type= (module)
  "1 when the types at *SIG-A* and *SIG-B* are the same; both places are past them then"
  (declare (type u32 module))
  (lets ((a u32 0) (b u32 0))
    ;; custom modifiers say nothing of the type (II.23.2.7)
    (loop
      (setq b (rd8 *sig-b*))
      (unless (or (= b #x1F) (= b #x20) (= b #x45)) (return))
      (inc *sig-b*)
      (unless (= b #x45) (sig-number)))
    (setq a (rd8 *sig-a*))
    (inc *sig-a*) (inc *sig-b*)
    (when (= a #x21)
      (let ((rec (rd32 *sig-a*)) (of 0))
        (declare (type u32 rec of))
        (inc *sig-a* 4)
        (cond ((or (= b +et-class+) (= b +et-valuetype+))
               (let ((c (sig-number)))
                 (declare (type u32 c))
                 ;; TypeDefOrRefEncoded: the table in two bits (II.23.2.8)
                 (setq of (clr-module-type module
                                           (logior (ash c -2)
                                                   (case (logand c 3) (0 #x02000000) (1 #x01000000) (t #x1B000000)))))))
              ((= b #x21) (setq of (rd32 *sig-b*)) (inc *sig-b* 4)))
        (return-from sig-type= (if (and (= rec of) (/= rec 0)) 1 0))))
    (when (/= a b) (return-from sig-type= 0))
    (cond ((or (= a +et-var+) (= a +et-mvar+))
           (let ((n (rd8 *sig-a*))) (inc *sig-a*) (if (= n (sig-number)) 1 0)))
          ((or (= a +et-ptr+) (= a +et-byref+) (= a +et-szarray+)) (sig-type= module))
          ((= a +et-array+)
           (if (= (sig-type= module) 0)
               0
               ;; the rank; the library's arrays have no sizes and no bounds, what another says of them is not compared
               (let ((rank (rd8 *sig-a*)))
                 (declare (type u32 rank))
                 (inc *sig-a* 3)
                 (if (/= rank (sig-number))
                     0
                     (progn
                       (dotimes (pass 2)
                         (let ((n (sig-number))) (declare (type u32 n)) (dotimes (k n) (sig-number))))
                       1)))))
          ((= a +et-genericinst+)
           (if (= (sig-type= module) 0)
               0
               (let ((n (rd8 *sig-a*)))
                 (declare (type u32 n))
                 (inc *sig-a*)
                 (when (/= n (sig-number)) (return-from sig-type= 0))
                 (dotimes (k n) (when (= (sig-type= module) 0) (return-from sig-type= 0)))
                 1)))
          (t 1))))

(defun sig= (mine theirs module)
  "1 when the library's signature MINE is the method signature THEIRS of MODULE (II.23.2.1)"
  (declare (type u32 mine theirs module))
  (setq *sig-a* mine *sig-b* theirs)
  (let ((ca (rd8 mine)) (cb (rd8 theirs)) (n 0))
    (declare (type u32 ca cb n))
    (when (/= (logand ca #x30) (logand cb #x30)) (return-from sig= 0))
    (inc *sig-a*) (inc *sig-b*)
    (when (flagp ca #x10)
      (setq n (rd8 *sig-a*))
      (inc *sig-a*)
      (when (/= n (sig-number)) (return-from sig= 0)))
    (setq n (rd8 *sig-a*))
    (inc *sig-a*)
    (when (/= n (sig-number)) (return-from sig= 0))
    (dotimes (k (+ n 1)) (when (= (sig-type= module) 0) (return-from sig= 0)))
    1))

(defun clr-find-method (type name sig module)
  "the method of the library's TYPE, or of a parent, with the NUL-ended NAME and the signature at SIG, whose tokens
are MODULE's -> its record, or 0"
  (declare (type u32 type name sig module))
  (lets ((at u32 type))
    (loop while (and (/= at 0) (lib-type-p at)) do
      (lets ((n u32 (fld at +typ-n-methods+)) (ms u32 (fld at +typ-methods+)) (k u32 0))
        (loop while (< k n) do
          (let ((m (nth32 ms k)))
            (declare (type u32 m))
            (when (and (= (cstr= (fld m +member-name+) name) 1)
                       (or (= sig 0) (= (sig= (fld m +mth-sig+) sig module) 1)))
              (return-from clr-find-method m)))
          (inc k)))
      (setq at (fld at +typ-parent+)))
    0))

(defun clr-find-field (type name)
  (declare (type u32 type name))
  (lets ((at u32 type))
    (loop while (and (/= at 0) (lib-type-p at)) do
      (dotimes (k (fld at +typ-n-fields+))
        (let ((f (nth32 (fld at +typ-fields+) k)))
          (declare (type u32 f))
          (when (= (cstr= (fld f +member-name+) name) 1) (return-from clr-find-field f))))
      (setq at (fld at +typ-parent+)))
    0))

(defun clr-runtime-method (type name)
  "the number for +MTH-NATIVE+ (with +MTHF-INTERNAL+) of a method that the runtime provides (II.14.6, II.14.2): a
delegate type's .ctor and Invoke, an array's .ctor, Get, Set and Address; 0 for any other"
  (declare (type u32 type name))
  (let ((array (flagp (fld type +typ-flags+) +typf-array+)) (new (name-is name ".ctor")))
    (cond ((and new array) +ic-array-new+)
          (new +ic-delegate-new+)
          ((and (not array) (name-is name "Invoke")) +ic-delegate-invoke+)
          ((and array (name-is name "Get")) +ic-array-get+)
          ((and array (name-is name "Set")) +ic-array-set+)
          ((and array (name-is name "Address")) +ic-array-address+)
          (t 0))))

(defun clr-array-method (cpu type name nargs)
  "the method NAME of the array TYPE that a MemberRef with NARGS arguments, the receiver counted, asks for -> a
record, or 0"
  (declare (type cil cpu) (type u32 type name nargs))
  (let ((number (clr-runtime-method type name)))
    (declare (type u32 number))
    (when (or (= number 0) (not (flagp (fld type +typ-flags+) +typf-array+))) (return-from clr-array-method 0))
    (lets ((rec u32 (meta-new cpu (+ 16 +mth-size+))) (table u32 (meta-new cpu (* 4 (+ nargs 1)))) (m u32 (w+ rec 16))
           (elem u32 (fld type +typ-elem+)) (i4 u32 (type-rec "System.Int32")))
      (when (or (= rec 0) (= table 0)) (return-from clr-array-method 0))
      (set-fld m +member-name+ name)
      (set-fld m +mth-nargs+ nargs)
      (set-fld m +mth-ret-kind+ (if (= number +ic-array-set+) +ret-void+ +ret-val+))
      (set-fld m +mth-flags+ +mthf-internal+)
      (set-fld m +mth-owner+ type)
      (set-fld m +mth-vslot+ +vslot-none+)
      (set-fld m +mth-native+ number)
      (set-fld m +mth-module+ +lib-module+)
      (set-fld m +mth-locals-sig+ table)
      (set-nth32 table 0 type)
      (loop for k from 1 below nargs do
        (set-nth32 table k (if (and (= number +ic-array-set+) (= k (- nargs 1))) elem i4)))
      (set-nth32 table nargs (cond ((= number +ic-array-new+) type)
                                   ((= number +ic-array-get+) elem)
                                   ((= number +ic-array-address+) (pointer-to cpu elem +et-byref+))
                                   (t 0)))
      m)))

;;; ---- the start --------------------------------------------------------------------------------------------------

(defun note-offsets (type first n)
  "the offsets of TYPE's N fields, the FIRST of *CLR-FOFF* on"
  (declare (type u32 type first n))
  (dotimes (k n)
    (setf (aref *clr-foff* (+ first k)) (fld (nth32 (fld type +typ-fields+) k) +fld-off+)))
  nil)

(defun close-type (cpu type)
  "a type of the library that has no parameters: what it mentions with arguments is made"
  (declare (type cil cpu) (type u32 type))
  (set-fld type +typ-parent+ (clr-subst cpu (fld type +typ-parent+) 0 0))
  (dotimes (k (fld type +typ-n-ifaces+))
    (let ((at (+ (fld type +typ-ifaces+) (* 8 k))))
      (wr32 at (clr-subst cpu (rd32 at) 0 0))))
  (dotimes (k (fld type +typ-n-fields+))
    (let ((f (nth32 (fld type +typ-fields+) k)))
      (declare (type u32 f))
      (set-fld f +fld-type+ (clr-subst cpu (fld f +fld-type+) 0 0))))
  (dotimes (k (fld type +typ-n-methods+))
    (lets ((m u32 (nth32 (fld type +typ-methods+) k)) (table u32 (fld m +mth-locals-sig+)))
      (dotimes (j (+ (fld m +mth-nargs+) 1))
        (set-nth32 table j (clr-subst cpu (nth32 table j) 0 0)))))
  nil)

(defun clr-start (cpu at end)
  "the library's records and the heap in the guest memory from AT to END -> 1, or 0 when that is too little. CPU is the
first thread's state"
  (declare (type cil cpu) (type u32 at end))
  (let* ((base (align-up at 16)) (heap (align-up (+ base (lib-bytes)) 16)))
    (declare (type u32 base heap))
    (when (or (>= heap end) (= (gc-start heap end) 0)) (return-from clr-start 0))
    (setq *meta-at* 0 *meta-left* 0)
    (dotimes (i 1024) (setf (aref *array-chains* i) 0 (aref *array-cache* i) 0))
    (dotimes (i 256) (setf (aref *method-chains* i) 0))
    (lib-copy base)
    (setq *one-arg* (meta-new cpu 16))
    (when (= *one-arg* 0) (return-from clr-start 0))
    (dotimes (i (lib-type-count))
      (let ((type (nth32 *clr-types* i)))
        (declare (type u32 type))
        (when (= (logand (fld type +typh-arity+) 255) 0) (close-type cpu type))))
    (dotimes (i (lib-type-count))
      (let* ((type (nth32 *clr-types* i)) (st (clr-layout-type type)))
        (declare (type u32 type st))
        (when (= (logand (fld type +typh-arity+) 255) 0) (make-statics cpu type st))))
    (lib-note-offsets)
    (runtime-reset)
    1))

(defmacro find-named (type name)
  "the first method of TYPE, or of a parent, with the literal ASCII NAME, or 0"
  `(lets ((at u32 ,type) (found u32 0))
     (loop while (and (/= at 0) (= found 0)) do
       (dotimes (i (fld at +typ-n-methods+))
         (let ((m (nth32 (fld at +typ-methods+) i)))
           (declare (type u32 m))
           (when (and (= found 0) (name-is (fld m +member-name+) ,name)) (setq found m))))
       (setq at (fld at +typ-parent+)))
     found))
