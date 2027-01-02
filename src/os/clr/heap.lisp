;;;; heap.lisp - the managed heap: allocation, and a mark and sweep collector over the records' reference maps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mark and sweep: J. McCarthy, "Recursive functions of symbolic expressions and their computation by machine,
;;;; Part I", Communications of the ACM 3(4), 1960, https://doi.org/10.1145/367177.367199. Objects never move, so a
;;;; pinned object and an interior pointer (a byref, a Span) need nothing but to be found.
;;;;
;;;; The heap is traced exactly, by each type's reference map, and the slots of the thread at work by their kinds. A
;;;; slot of another thread, or one without a type, is 64 bits that may be an integer or a pointer into the middle
;;;; of an object: an address inside an object keeps it, as in H.-J. Boehm and M. Weiser, "Garbage collection in an
;;;; uncooperative environment", Software: Practice and Experience 18(9), 1988,
;;;; https://doi.org/10.1002/spe.4380180902. An integer that looks like one keeps garbage for a while; it can never
;;;; free a live object. From the same paper: a mark stack that runs full loses nothing, the heap is looked through
;;;; for marked objects whose references are not (GC-DRAIN).
;;;;
;;;; Finalizers run once, after an object is found unreachable, and the object lives until the next collection:
;;;; B. Hayes, "Finalization in the collector interface", International Workshop on Memory Management, LNCS 637,
;;;; 1992, https://doi.org/10.1007/BFb0017196.
;;;;
;;;; A granule is 16 bytes. Two bit tables have a bit a granule: STARTS, where an object begins, and MARKS. A free
;;;; run has the next run's address and its bytes in its first two words. An object of type 0 is a block of the
;;;; runtime's own (records made while the program runs) and is never freed.
;;;;
;;;; A body of the library may hold a new object that nothing refers to yet: every object that a body makes is
;;;; pinned until the body returns (GC-PIN, in the order of a stack a thread).

(in-package :os.clr)

(declaim (type u32 *gc-base* *gc-end* *gc-starts* *gc-marks* *gc-cur* *gc-lim* *gc-free* *gc-stack* *gc-sp*
               *gc-spill* *gc-live* *gc-count* *gc-blocks* *gc-room*)
         (type u32 *gc-busy* *fin-list* *fin-n* *fin-ready* *han-table* *root-n* *stat-n* *gc-pins*)
         (type u64 *gc-allocated*) (type u32 *gc-hold*)
         (type (simple-array u32 (1024)) *roots*)
         (type (simple-array u32 (4096)) *stat-types*)
         (type (simple-array u32 (256)) *pin-top*))
(defparameter *gc-base* 0 "the heap's first byte, 16-aligned")
(defparameter *gc-end* 0)
(defparameter *gc-starts* 0)
(defparameter *gc-marks* 0)
(defparameter *gc-cur* 0 "the run that allocation takes from: its next byte")
(defparameter *gc-lim* 0)
(defparameter *gc-free* 0 "the first of the other free runs")
(defparameter *gc-stack* 0 "the mark stack, of +GC-STACK+ references")
(defparameter *gc-sp* 0)
(defparameter *gc-spill* 0 "1: the mark stack was full")
(defparameter *gc-live* 0 "bytes in use after the last collection")
(defparameter *gc-room* 0 "bytes free then")
(defparameter *gc-count* 0 "collections")
(defparameter *gc-allocated* 0 "bytes allocated since the start")
(defparameter *gc-blocks* 0 "the newest block of the runtime's own")
(defparameter *gc-busy* 0)
(defparameter *fin-list* 0 "objects with a finalizer that has not run: +FIN-MAX+ references")
(defparameter *fin-n* 0)
(defparameter *fin-ready* 0 "of these, how many at the table's end are unreachable and wait for their finalizer")
(defparameter *han-table* 0 "the handles: kind and reference, +HAN-MAX+ of them")
(defparameter *roots* (make-array 1024 :element-type 'u32 :initial-element 0) "64-bit slots that the loader registered")
(defparameter *root-n* 0)
(defparameter *stat-types* (make-array 4096 :element-type 'u32 :initial-element 0) "the types that have static references")
(defparameter *stat-n* 0)
(defparameter *gc-pins* 0 "the pins: +PIN-MAX+ references for each thread")
(defparameter *pin-top* (make-array 256 :element-type 'u32 :initial-element 0))

(defparameter *gc-hold* 0 "the thread, plus 1, of a body with more new objects than pins: no collection may run")

(defconstant +gc-stack+ 65536)
(defconstant +fin-max+ 16384)
(defconstant +han-max+ 8192)
(defconstant +pin-max+ 512)
(defconstant +han-free+ 0)
(defconstant +han-weak+ 1 "cleared when the object is unreachable, before its finalizer")
(defconstant +han-long+ 2 "cleared when the object is gone: it tracks resurrection")
(defconstant +han-strong+ 3)
(defconstant +han-pinned+ 4)
(defconstant +gc-min+ 65536 "no heap is smaller")

(defun pins-back (th k)
  "the pins of the thread TH are K again"
  (declare (type u32 th k))
  (setf (aref *pin-top* th) k)
  (when (and (= *gc-hold* (+ th 1)) (< k +pin-max+)) (setq *gc-hold* 0))
  nil)

(defmacro granule (a) `(ash (w- ,a *gc-base*) -4))
(defmacro bit-set-p (table g) `(= (logand (ash (rd32 (+ ,table (* 4 (ash ,g -5)))) (- (logand ,g 31))) 1) 1))
(defmacro bit-put (table g)
  (let ((a (gensym "A")))
    `(let ((,a (w+ ,table (* 4 (ash ,g -5)))))
       (wr32 ,a (logior (rd32 ,a) (wrap 32 (ash 1 (logand ,g 31))))))))

(defun clr-heap-live () *gc-live*)
(defun clr-collections () *gc-count*)

;;; ---- the size of an object and its references -------------------------------------------------------------------

(defun array-data (type)
  "the offset of the elements of an array: past the lengths and the lower bounds of more than one dimension"
  (declare (type u32 type))
  (let ((rank (if (lib-type-p type) (ash (fld type +typh-arity+) -24) 1)))
    (if (<= rank 1)
        +obj-header+
        (w+ +obj-header+ (* 8 rank)))))

(defun obj-bytes (o)
  "the bytes of the object O, its header in"
  (declare (type u32 o))
  (lets ((type u32 (type-of o)) (n u32 (len-of o)))
    (cond ((= type 0) (w+ 8 n))
          ((= (fld type +typ-kind+) +et-string+) (w+ 10 (* 2 n)))
          ((flagp (fld type +typ-flags+) +typf-array+) (w+ (array-data type) (* n (fld type +typ-elem-size+))))
          (t (fld type +typ-size+)))))

(defun gc-start-of (a)
  "the object that the address A lies in, 0 for none"
  (declare (type u32 a))
  (if (or (< a *gc-base*) (>= a *gc-end*))
      0
      (lets ((g u32 (granule a)) (w u32 0) (i u32 0))
        (if (and (= (logand a 15) 0) (bit-set-p *gc-starts* g))
            a
            (progn
              (setq i (ash g -5)
                    w (logand (rd32 (+ *gc-starts* (* 4 i)))
                              (let ((bit (wrap 32 (ash 1 (logand g 31)))))
                                (logior bit (wrap 32 (- bit 1))))))
              (loop while (and (= w 0) (> i 0)) do
                (setq i (- i 1) w (rd32 (+ *gc-starts* (* 4 i)))))
              (if (= w 0)
                  0
                  (let ((o (w+ *gc-base* (ash (+ (* 32 i) (- (integer-length w) 1)) 4))))
                    (if (< (w- a o) (obj-bytes o)) o 0))))))))

(defun gc-mark (a)
  "mark the object that A lies in, if it does, and note it to be traced"
  (declare (type u32 a))
  (let ((o (gc-start-of a)))
    (declare (type u32 o))
    (when (/= o 0)
      (let ((g (granule o)))
        (unless (bit-set-p *gc-marks* g)
          (bit-put *gc-marks* g)
          (if (< *gc-sp* +gc-stack+)
              (progn (set-nth32 *gc-stack* *gc-sp* o) (inc *gc-sp*))
              (setq *gc-spill* 1))))))
  nil)

(defun gc-mark-slot (v)
  "a root of 64 bits"
  (declare (type u64 v))
  (when (< v #x100000000) (gc-mark (wrap 32 v)))
  nil)

(defun gc-trace-map (base type)
  "the references of a value of TYPE whose first field after the header's place is at BASE"
  (declare (type u32 base type))
  (lets ((map u32 (fld type +typ-refmap+)) (k u32 0))
    (if (flagp map #x80000000)
        ;; more words than the map has bits: by the fields, this type's and its parents'
        (loop while (/= type 0) do
          (lets ((n u32 (fld type +typ-n-fields+)) (fs u32 (fld type +typ-fields+)) (i u32 0))
            (loop while (< i n) do
              (lets ((f u32 (nth32 fs i)) (ft u32 (fld f +fld-type+)) (at u32 (w+ base (w- (fld f +fld-off+) 8))))
                (when (and (not (flagp (fld f +fld-flags+) (logior +fldf-static+ +fldf-literal+))) (/= ft 0))
                  (cond ((ref-type-p ft) (gc-mark (rd-ref at)))
                        ((/= (fld ft +typ-refmap+) 0) (gc-trace-map at ft)))))
              (inc i)))
          (setq type (fld type +typ-parent+)))
        (loop while (/= map 0) do
          (when (= (logand map 1) 1) (gc-mark (rd-ref (+ base (* k (ptr-bytes))))))
          (setq map (ash map -1))
          (inc k))))
  nil)

(defun ref-type-p (type)
  "T when a field of TYPE holds a reference or a managed pointer"
  (declare (type u32 type))
  (let ((kind (fld type +typ-kind+)) (flags (fld type +typ-flags+)))
    (and (not (flagp flags +typf-value+))
         (or (= kind +et-string+) (= kind +et-class+) (= kind +et-object+) (= kind +et-szarray+) (= kind +et-array+)
             (= kind +et-byref+) (= kind +et-genericinst+) (= kind +et-var+) (= kind +et-mvar+)))))

(defun gc-trace (o)
  "mark what the object O refers to"
  (declare (type u32 o))
  (lets ((type u32 (type-of o)))
    (cond ((= type 0) nil)
          ((= (fld type +typ-kind+) +et-string+) nil)
          ((flagp (fld type +typ-flags+) +typf-array+)
           (lets ((elem u32 (fld type +typ-elem+)) (n u32 (len-of o)) (size u32 (fld type +typ-elem-size+))
                  (at u32 (w+ o (array-data type))) (i u32 0))
             (cond ((= elem 0) nil)
                   ((ref-type-p elem)
                    (loop while (< i n) do (gc-mark (rd-ref at)) (inc at size) (inc i)))
                   ((/= (fld elem +typ-refmap+) 0)
                    (loop while (< i n) do (gc-trace-map at elem) (inc at size) (inc i))))))
          (t (gc-trace-map (data-of o) type))))
  nil)

(defmacro do-marked ((o) &body body)
  "BODY for each marked object, from the heap's start"
  (let ((i (gensym "I")) (n (gensym "N")) (w (gensym "W")) (b (gensym "B")))
    `(lets ((,i u32 0) (,n u32 (ash (+ (granule *gc-end*) 31) -5)) (,w u32 0))
       (loop while (< ,i ,n) do
         (setq ,w (rd32 (+ *gc-marks* (* 4 ,i))))
         (loop while (/= ,w 0) do
           (let* ((,b (- (integer-length (logand ,w (wrap 32 (- ,w)))) 1))
                  (,o (w+ *gc-base* (ash (+ (* 32 ,i) ,b) 4))))
             (declare (type u32 ,o))
             (setq ,w (logand ,w (- ,w 1)))
             ,@body))
         (inc ,i)))))

(defun gc-drain ()
  "trace until every reachable object is marked"
  (loop
    (loop while (> *gc-sp* 0) do
      (setq *gc-sp* (- *gc-sp* 1))
      (gc-trace (nth32 *gc-stack* *gc-sp*)))
    (when (= *gc-spill* 0) (return))
    ;; the stack was full: every marked object is traced again, until no mark is new
    (setq *gc-spill* 0)
    (do-marked (o)
      (gc-trace o)
      (loop while (> *gc-sp* 0) do
        (setq *gc-sp* (- *gc-sp* 1))
        (gc-trace (nth32 *gc-stack* *gc-sp*)))))
  nil)

(defmacro marked-p (o) `(bit-set-p *gc-marks* (granule ,o)))

;;; ---- a collection -----------------------------------------------------------------------------------------------

(defun gc-mark-static-block (type st)
  "the references in the static fields of TYPE, whose block is at ST"
  (declare (type u32 type st))
  (lets ((n u32 (fld type +typ-n-fields+)) (fs u32 (fld type +typ-fields+)) (i u32 0))
    (loop while (< i n) do
      (lets ((f u32 (nth32 fs i)) (flags u32 (fld f +fld-flags+)) (ft u32 (fld f +fld-type+))
             (at u32 (w+ st (fld f +fld-off+))))
        (when (and (flagp flags +fldf-static+) (not (flagp flags +fldf-literal+)) (/= ft 0))
          (cond ((ref-type-p ft) (gc-mark (rd-ref at)))
                ((/= (fld ft +typ-refmap+) 0) (gc-trace-map at ft)))))
      (inc i)))
  nil)

(defun gc-mark-statics ()
  (dotimes (k *stat-n*)
    (let ((type (aref *stat-types* k)))
      (declare (type u32 type))
      (when (/= (fld type +typ-statics+) 0) (gc-mark-static-block type (fld type +typ-statics+)))))
  nil)

(defun gc-mark-roots (cpu)
  (declare (type cil cpu))
  ;; the thread at work
  (dotimes (k (cil-sp cpu))
    (let ((kind (logand (aref (cil-kinds cpu) k) #x7F)))
      ;; +K-I8+ is also the kind of a slot that nobody gave a type
      (when (or (= kind +k-ref+) (= kind +k-byref+) (= kind +k-struct+) (= kind +k-home+) (= kind +k-i8+))
        (gc-mark-slot (aref (cil-slots cpu) k)))))
  (gc-mark-slot (cil-exo cpu))
  ;; the others
  (dotimes (th 256)
    (let ((n (clr-os-slots th)))
      (declare (type u32 n))
      (dotimes (k n) (gc-mark-slot (clr-os-slot th k))))
    (dotimes (k (aref *pin-top* th)) (gc-mark (nth32 (+ *gc-pins* (* 4 +pin-max+ th)) k))))
  (dotimes (k *root-n*) (gc-mark-slot (rd64 (aref *roots* k))))
  (dotimes (k +han-max+)
    (when (>= (nth32 *han-table* (* 2 k)) +han-strong+) (gc-mark (nth32 *han-table* (+ 1 (* 2 k))))))
  (gc-mark-statics)
  (gc-mark-runtime)
  (lets ((b u32 *gc-blocks*))
    (loop while (/= b 0) do (gc-mark b) (setq b (rd32 (+ b 8)))))
  ;; what waits for its finalizer
  (dotimes (k *fin-ready*) (gc-mark (nth32 *fin-list* (- +fin-max+ 1 k))))
  nil)

(defun gc-clear-weak (kind)
  (declare (type u32 kind))
  (dotimes (k +han-max+)
    (let ((o (nth32 *han-table* (+ 1 (* 2 k)))))
      (declare (type u32 o))
      (when (and (= (nth32 *han-table* (* 2 k)) kind) (>= o *gc-base*) (< o *gc-end*) (not (marked-p o)))
        (set-nth32 *han-table* (+ 1 (* 2 k)) 0))))
  nil)

(defun gc-find-dead ()
  "move the unreachable objects that have a finalizer to those that wait for it, and keep them"
  (lets ((i u32 0))
    (loop while (< i *fin-n*) do
      (let ((o (nth32 *fin-list* i)))
        (declare (type u32 o))
        (if (marked-p o)
            (inc i)
            (progn
              (setq *fin-n* (- *fin-n* 1))
              (set-nth32 *fin-list* i (nth32 *fin-list* *fin-n*))
              (inc *fin-ready*)
              (set-nth32 *fin-list* (- +fin-max+ *fin-ready*) o))))))
  (dotimes (k *fin-ready*) (gc-mark (nth32 *fin-list* (- +fin-max+ 1 k))))
  nil)

(defun gc-run-free (at end)
  "the bytes from AT to END are a free run"
  (declare (type u32 at end))
  (when (> end at)
    (wr32 at *gc-free*)
    (wr32 (+ at 4) (- end at))
    (setq *gc-free* at *gc-room* (w+ *gc-room* (- end at))))
  nil)

(defun gc-sweep ()
  "what is not marked is free: the runs between the marked objects, and STARTS is MARKS"
  (setq *gc-free* 0 *gc-cur* 0 *gc-lim* 0 *gc-room* 0)
  (lets ((p u32 *gc-base*) (n u32 (ash (+ (granule *gc-end*) 31) -5)))
    (do-marked (o)
      (gc-run-free p o)
      (setq p (w+ o (align-up (obj-bytes o) 16))))
    (gc-run-free p *gc-end*)
    (dotimes (i n)
      (let ((w (rd32 (+ *gc-marks* (* 4 i)))))
        (wr32 (+ *gc-starts* (* 4 i)) w))))
  (setq *gc-live* (w- (w- *gc-end* *gc-base*) *gc-room*))
  nil)

(defun clr-collect (cpu)
  "collect the heap. Every other thread stops at a safe point first; the thread at work is at one: its references
are in its slots and its pins"
  (declare (type cil cpu))
  (when (or (= *gc-base* 0) (= *gc-busy* 1) (/= *gc-hold* 0)) (return-from clr-collect nil))
  (clr-os-stop-world)
  (setq *gc-busy* 1 *gc-sp* 0 *gc-spill* 0)
  (let ((n (ash (+ (granule *gc-end*) 31) -5)))
    (dotimes (i n) (wr32 (+ *gc-marks* (* 4 i)) 0)))
  (gc-mark-roots cpu)
  (gc-drain)
  (gc-clear-weak +han-weak+)
  (gc-find-dead)
  (gc-drain)
  (gc-clear-weak +han-long+)
  (gc-forget-runtime)
  (gc-sweep)
  (inc *gc-count*)
  (setq *gc-busy* 0)
  (clr-os-resume-world)
  nil)

;;; ---- allocation -------------------------------------------------------------------------------------------------

(defun gc-take (n)
  "N bytes, a multiple of 16, from the free runs, first fit -> their address, or 0"
  (declare (type u32 n))
  (when (and (/= *gc-cur* 0) (<= n (- *gc-lim* *gc-cur*)))
    (let ((a *gc-cur*))
      (setq *gc-cur* (w+ a n))
      (return-from gc-take a)))
  (lets ((prev u32 0) (at u32 *gc-free*) (next u32 0) (size u32 0) (rest u32 *gc-cur*) (end u32 *gc-lim*))
    (loop while (/= at 0) do
      (setq next (rd32 at) size (rd32 (+ at 4)))
      (when (>= size n)
        (if (= prev 0) (setq *gc-free* next) (wr32 prev next))
        ;; the run goes on as the current one; what was left of that is a run again
        (setq *gc-cur* (w+ at n) *gc-lim* (w+ at size))
        (when (> end rest)
          (wr32 rest *gc-free*) (wr32 (+ rest 4) (- end rest))
          (setq *gc-free* rest))
        (return-from gc-take at))
      (setq prev at at next)))
  0)

(defun gc-new (cpu type bytes len)
  "a zeroed object of BYTES with its header -> its address, or 0 when the heap is full even after a collection"
  (declare (type cil cpu) (type u32 type len) (type u64 bytes))
  (when (or (= *gc-base* 0) (< bytes +obj-header+) (> bytes (- *gc-end* *gc-base*))) (return-from gc-new 0))
  (lets ((n u32 (wrap 32 (align-up bytes 16))) (a u32 0))
    (when (or (= n 0) (> n (- *gc-end* *gc-base*))) (return-from gc-new 0))
    (setq a (gc-take n))
    (when (and (= a 0) (= *gc-busy* 0))
      (clr-collect cpu)
      (setq a (gc-take n)))
    (when (/= a 0)
      (zero-words a n)
      (wr32 (+ a +obj-type+) type)
      (wr32 (+ a +obj-len+) len)
      (bit-put *gc-starts* (granule a))
      (setq *gc-allocated* (wrap 64 (+ *gc-allocated* n)))
      (when (and (/= type 0) (flagp (fld type +typ-flags+) +typf-finalizer+)
                 (< (+ *fin-n* *fin-ready*) +fin-max+))
        (set-nth32 *fin-list* *fin-n* a)
        (inc *fin-n*)))
    a))

(defun gc-pin (o)
  "keep O until the body at work returns"
  (declare (type u32 o))
  (let* ((th (logand (clr-os-self) 255)) (k (aref *pin-top* th)))
    (declare (type u32 th k))
    (if (< k +pin-max+)
        (progn
          (set-nth32 (+ *gc-pins* (* 4 +pin-max+ th)) k o)
          (setf (aref *pin-top* th) (+ k 1)))
        ;; no room to note it: nothing is collected until the body returns
        (setq *gc-hold* (+ th 1))))
  nil)

(defmacro with-pins (&body body)
  "BODY, a step of a loop, whose new objects are kept no longer than it runs"
  (let ((th (gensym "TH")) (k (gensym "K")))
    `(let* ((,th (logand (clr-os-self) 255)) (,k (aref *pin-top* ,th)))
       (declare (type u32 ,th ,k))
       ,@body
       (pins-back ,th ,k)
       nil)))

(defun gc-block (cpu bytes)
  "a zeroed block that is never freed, 16-aligned, for the runtime's own records -> its address, or 0"
  (declare (type cil cpu) (type u32 bytes))
  (let ((o (gc-new cpu 0 (+ bytes 16) (w+ bytes 8))))
    (declare (type u32 o))
    (if (= o 0)
        0
        (progn (wr32 (+ o 8) *gc-blocks*)
               (setq *gc-blocks* o)
               (w+ o 16)))))

(defun gc-start (at end)
  "the heap and its tables in the bytes from AT, 16-aligned, to END -> 1, or 0 when they are too few"
  (declare (type u32 at end))
  (let ((tables (+ (* 4 +gc-stack+) (* 4 +fin-max+) (* 8 +han-max+) (* 4 +pin-max+ 256))))
    (declare (type u32 tables))
    (when (or (<= end at) (< (- end at) (+ tables +gc-min+))) (return-from gc-start 0))
    (setq *gc-stack* at
          *fin-list* (w+ *gc-stack* (* 4 +gc-stack+))
          *han-table* (w+ *fin-list* (* 4 +fin-max+))
          *gc-pins* (w+ *han-table* (* 8 +han-max+))
          *gc-starts* (w+ *gc-pins* (* 4 +pin-max+ 256)))
    ;; a bit for each 16 bytes, twice: 1/64 of the rest
    (let ((table (align-up (+ (ash (- end *gc-starts*) -7) 16) 16)))
      (declare (type u32 table))
      (setq *gc-marks* (w+ *gc-starts* table)
            *gc-base* (w+ *gc-marks* table)
            *gc-end* (logandc2 end 15))
      (zero-words *fin-list* (- *gc-base* *fin-list*))))
  (setq *gc-cur* *gc-base* *gc-lim* *gc-end* *gc-free* 0 *gc-blocks* 0 *gc-busy* 0 *gc-hold* 0 *fin-n* 0 *fin-ready* 0
        *root-n* 0 *stat-n* 0 *gc-count* 0 *gc-live* 0 *gc-allocated* 0 *gc-room* (w- *gc-end* *gc-base*))
  (dotimes (i 256) (setf (aref *pin-top* i) 0))
  1)

;;; ---- roots and handles ------------------------------------------------------------------------------------------

(defun clr-root-add (slot)
  "the 64-bit word at SLOT is a root from now on -> 1, or 0 when the table is full"
  (declare (type u32 slot))
  (if (>= *root-n* 1024)
      0
      (progn (setf (aref *roots* *root-n*) slot)
             (setq *root-n* (+ *root-n* 1))
             1)))

(defun clr-root-remove (slot)
  (declare (type u32 slot))
  (dotimes (k *root-n*)
    (when (= (aref *roots* k) slot)
      (setq *root-n* (- *root-n* 1))
      (setf (aref *roots* k) (aref *roots* *root-n*))
      (return-from clr-root-remove nil)))
  nil)

(defun clr-note-statics (type)
  "the static references of TYPE are roots from now on -> 1, or 0 when the table is full"
  (declare (type u32 type))
  (dotimes (k *stat-n*)
    (when (= (aref *stat-types* k) type) (return-from clr-note-statics 1)))
  (if (>= *stat-n* 4096)
      0
      (progn (setf (aref *stat-types* *stat-n*) type)
             (setq *stat-n* (+ *stat-n* 1))
             1)))

(defun han-new (kind o)
  "a handle of KIND to O -> its number from 1, or 0 when there is none left"
  (declare (type u32 kind o))
  (dotimes (k +han-max+)
    (when (= (nth32 *han-table* (* 2 k)) +han-free+)
      (set-nth32 *han-table* (* 2 k) kind)
      (set-nth32 *han-table* (+ 1 (* 2 k)) o)
      (return-from han-new (+ k 1))))
  0)
(defun han-get (h)
  (declare (type u32 h))
  (if (or (= h 0) (> h +han-max+)) 0 (nth32 *han-table* (- (* 2 h) 1))))
(defun han-set (h o)
  (declare (type u32 h o))
  (unless (or (= h 0) (> h +han-max+)) (set-nth32 *han-table* (- (* 2 h) 1) o))
  nil)
(defun han-free (h)
  (declare (type u32 h))
  (unless (or (= h 0) (> h +han-max+))
    (set-nth32 *han-table* (- (* 2 h) 2) +han-free+)
    (set-nth32 *han-table* (- (* 2 h) 1) 0))
  nil)
