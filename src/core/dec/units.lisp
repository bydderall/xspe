;;;; units.lisp - the translation units of a program: which functions were one source file, and which data are theirs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The linker lays the objects out in one order in every section, so a unit is a run of functions and a run of each
;;;; section's data, and the runs of all the sections are in the same order. DEC-UNITS finds the most probable cut of
;;;; the functions into runs. What tells one cut from another is a sum of log-likelihood ratios:
;;;;
;;;;   * a NODE is a datum or a function that others use. Its PLACE is the function whose unit must own it: a
;;;;     function's is itself, a datum's comes from the order of its section (DEC-UN-PLACES). Its users are in its
;;;;     unit, or anywhere
;;;;   * the padding before a function, when objects are aligned to more than functions are (DEC-UN-TEXT)
;;;;   * the alignment of a unit's first datum in each section (DEC-UN-ALIGN)
;;;;   * how many functions a unit has
;;;;
;;;; Every term but the last is an ITEM: a weight that a unit has when it holds the functions LO to HI. So the sum for
;;;; the units that end at one function grows by an addition a cell, and the dynamic programme (the best cut,
;;;; [JACKSON05]) and the same with sums for maxima (each boundary's probability, [RABINER89]) take functions x longest
;;;; unit steps. The probabilities are estimated from the program itself by expectation-maximisation [DEMPSTER77]
;;;; in a few rounds, from the table *DEC-UN-PRIOR*, which DEC-UNITS-FIT makes from programs whose units are known.
;;;;
;;;; [JACKSON05] B. Jackson et al., "An Algorithm for Optimal Partitioning of Data on an Interval", IEEE Signal
;;;;   Processing Letters 12(2), 2005, https://doi.org/10.1109/LSP.2001.838216
;;;; [RABINER89] L. Rabiner, "A Tutorial on Hidden Markov Models and Selected Applications in Speech Recognition",
;;;;   Proceedings of the IEEE 77(2), 1989, https://doi.org/10.1109/5.18626
;;;; [DEMPSTER77] A. Dempster, N. Laird, D. Rubin, "Maximum Likelihood from Incomplete Data via the EM Algorithm",
;;;;   Journal of the Royal Statistical Society B 39(1), 1977, https://doi.org/10.1111/j.2517-6161.1977.tb01600.x
;;;; [FREDMAN75] M. Fredman, "On Computing the Length of Longest Increasing Subsequences", Discrete Mathematics 11(1),
;;;;   1975, https://doi.org/10.1016/0012-365X(75)90103-X
;;;; [KARRER11] B. Karrer, M. Newman, "Stochastic Blockmodels and Community Structure in Networks", Physical Review E
;;;;   83, 2011, https://doi.org/10.1103/PhysRevE.83.016107

(in-package :core.dec)

(defconstant +dec-un-longest+ 512)   ; the functions of the longest unit looked for: a longer one is cut
(defconstant +dec-un-bins+ 10)       ; sizes 1, 2, 3-4, 5-8 ... 257-512
(defconstant +dec-un-rounds+ 5)
(defconstant +dec-un-block+ 16)      ; the functions of each unit of the cut that the rounds start from
(defconstant +dec-un-orders+ 8)      ; runs of segments that each have the objects in order
(defconstant +dec-un-near+ 32)       ; a user outside the unit is often in one beside it: so many functions away at most
(defconstant +dec-un-weight+ 5040)   ; a datum's weight in its section's order, shared by its users

;;; ---- the probabilities -----------------------------------------------------------------------------------------

;; what *DEC-UN-PRIOR* holds: six for each class of node (constant, written, zero, function), then four of the text. A
;; program's own (*DEC-UN-P*) are six for each of its eight orders, six for its functions and the four
(defconstant +dec-un-whole+ 0)       ; a node is private: every user is in its unit
(defconstant +dec-un-inside+ 1)      ; one that is not: a user is in its unit all the same
(defconstant +dec-un-close+ 2)       ; a user outside is near
(defconstant +dec-un-next+ 3)        ; a datum's first user is the last datum's or comes soon after it
(defconstant +dec-un-step+ 4)        ; ... and one function further on, again and again (geometric)
(defconstant +dec-un-before+ 5)      ; a private function stands before its callers
(defconstant +dec-un-loose+ 54)      ; an object that is not aligned as the objects are
(defconstant +dec-un-lucky+ 55)      ; a function inside a unit that is, with padding no function needs
(defconstant +dec-un-zero-out+ 56)   ; padding of zeros before a unit, and inside one
(defconstant +dec-un-zero-in+ 57)

;; The means from which a program's own estimates start, and for how many observations each stands. DEC-UNITS-FIT makes
;; them from programs whose units are known: each is a count over a count, and the two shares of *DEC-UN-TEMPER* are
;; those, of 1/8 1/4 1/2 1, that make the true cuts most probable. These are of nine x86-64 programs that Clang
;; compiled, with the units of their debug data: six runs of 300 functions of the FreeBSD 15 kernel and three programs
;; of 36 to 364 functions. Three things are set by hand, because those programs cannot tell: the padding (no object of
;; theirs has more than a function), what stands before a private function (Clang writes it after its first caller,
;; others in the source's order) and the units of more than 128 functions.
(defmacro dec-un-rows (&rest rows)
  `'(,@(loop for r in rows append (mapcar (lambda (x) (float x 1d0)) r))))
(declaim (type (simple-array double-float (28)) *dec-un-prior* *dec-un-strength* *dec-un-fit-num* *dec-un-fit-den*)
         (type (simple-array double-float (10)) *dec-un-size-prior* *dec-un-size-p* *dec-un-size-n* *dec-un-fit-size*)
         (type (simple-array double-float (2)) *dec-un-temper*))
(defparameter *dec-un-prior*
  (make-array 28 :element-type 'double-float :initial-contents
              (dec-un-rows (0.22 0.07 0.16 0.18 0.75 0.5)  ; constant: whole inside close next step before
                           (0.36 0.51 0.11 0.43 0.53 0.5)  ; written
                           (0.53 0.28 0.19 0.34 0.20 0.5)  ; zero
                           (0.41 0.10 0.16 0.5 0.5 0.5)    ; function
                           (0.02 0.01 0.5 0.5)))           ; text
  "the mean of each probability before the program is seen")
(defparameter *dec-un-strength*
  (make-array 28 :element-type 'double-float :initial-contents
              (dec-un-rows (20 20 20 20 20 20) (20 20 20 20 20 20) (20 20 20 20 20 20) (20 20 20 20 20 20)
                           (50 100 20 20)))
  "how many observations each stands for")
(defparameter *dec-un-size-prior*
  (make-array 10 :element-type 'double-float :initial-contents
              (dec-un-rows (0.116 0.041 0.156 0.179 0.174 0.196 0.105 0.023 0.007 0.003)))
  "how often a unit has 1, 2, 3-4, 5-8 ... functions")
(defparameter *dec-un-temper*
  (make-array 2 :element-type 'double-float :initial-contents (dec-un-rows (0.125 0.25)))
  "what share of the evidence of data and of calls counts: uses that come together are not independent")

(defmacro dec-un-doubles (&rest name-length-doc)
  "tables of double-floats that start as zeros"
  `(progn ,@(loop for (name n doc) in name-length-doc
                  collect `(declaim (type (simple-array double-float (,n)) ,name))
                  collect `(defparameter ,name (make-array ,n :element-type 'double-float :initial-element 0d0) ,doc))))
(defmacro dec-un-words (bits &rest name-length-doc)
  "tables of unsigned numbers of BITS that start as zeros"
  `(progn ,@(loop for (name n doc) in name-length-doc
                  collect `(declaim (type (simple-array (unsigned-byte ,bits) (,n)) ,name))
                  collect `(defparameter ,name (make-array ,n :element-type '(unsigned-byte ,bits) :initial-element 0)
                             ,doc))))

(dec-un-doubles
 (*dec-un-p* 58 "the probabilities in use")
 (*dec-un-num* 58 "what the last cut counts for each, of ...")
 (*dec-un-den* 58 "... so many")
 (*dec-un-fit-num* 28 "the same over the programs of a fit")
 (*dec-un-fit-den* 28 "")
 (*dec-un-size-p* 10 "the sizes' probabilities in use")
 (*dec-un-size-n* 10 "how many units of each size the last round expects")
 (*dec-un-fit-size* 10 "")
 (*dec-un-fit-temper* 16 "the log-probability of the true cuts for each pair of shares, 1/8 1/4 1/2 1 each")
 (*dec-un-size-w* 513 "log-probability of a unit of so many functions")
 (*dec-un-log* 8192 "logarithms of whole numbers")
 (*dec-un-cut* 65536 "the padding's weight for a boundary after a function")
 (*dec-un-fwd* 65536 "log of the sum over the cuts of the functions up to this one")
 (*dec-un-bwd* 65536 "log of the sum over the cuts of those after it")
 (*dec-un-best* 65536 "the best cut's weight up to this one")
 (*dec-un-post* 65536 "the probability of a boundary after it")
 (*dec-un-cum* 65536 "items' weights by one of their ends")
 (*dec-un-cum-data* 65536 "how often the logarithm of the unit's uses of data comes off, by the same end")
 (*dec-un-cum-call* 65536 "... and of its uses of functions")
 (*dec-un-own* 65536 "the weights that belong to a unit's start")
 (*dec-un-tmp* 513 "")
 (*dec-un-align-hit* 8 "an order's weight for a first datum that is aligned")
 (*dec-un-align-miss* 8 "... and is not"))

(dec-un-words 32
 (*dec-un-perm* 1048576 "the edges in order")
 (*dec-un-perm2* 1048576 "")
 (*dec-un-digit* 2049 "")
 (*dec-un-user* 1048576 "the nodes' users, each node's in order")
 (*dec-un-use-node* 1048576 "the node of each of them")
 (*dec-un-use-next* 1048576 "the next datum that the same function uses")
 (*dec-un-use-head* 65536 "a function's first")
 (*dec-un-hist* 65536 "")
 (*dec-un-uses* 131072 "how many data the functions up to one use, then how many functions: an edge each")
 (*dec-un-tail* 524289 "the least end of a rising run of each length")
 (*dec-un-long* 1048578 "the longest rising run of the first so many data, and of the last from 524289 on")
 (*dec-un-in-order* 524289 "the data, each order's together and by address")
 (*dec-un-order-at* 9 "where each order starts in it")
 (*dec-un-order-q3* 8 "where three quarters of the uses of its last segment are over")
 (*dec-un-split* 524288 "order x 65536 + a function: the first datum of the order that is after it")
 (*dec-un-by-hi* 65536 "the items by their last function")
 (*dec-un-by-lo* 65536 "... and their first")
 (*dec-un-back* 65536 "the first function of the best last unit that ends here")
 (*dec-un-first* 65536 "the first function of a function's unit")
 (*dec-un-last* 65536 "its last")
 (*dec-un-data* 16384 "a unit's first range of data (DUD-)"))
(dec-un-words 8
 (*dec-un-order-class* 8 "0 constant, 1 written, 2 zero")
 (*dec-un-order-align* 8 "log2 of what its objects are aligned to, 0: nothing tells")
 (*dec-un-seen* 65536 "the padding after a function: 1 a boundary's, 2 none, 3 another segment's, 0 says nothing")
 (*dec-un-fill* 65536 "its bytes: 1 zeros, 2 others, 0 none"))
(declaim (type (simple-array (signed-byte 64) (1048576)) *dec-un-sum* *dec-un-min*)
         (type (unsigned-byte 32) *dec-un-orders* *dec-un-segment* *dec-un-precision* *dec-un-recall*)
         (type (unsigned-byte 8) *dec-un-use*)
         (type double-float *dec-un-true-weight*))
(defparameter *dec-un-sum* (make-array 1048576 :element-type '(signed-byte 64) :initial-element 0))
(defparameter *dec-un-min* (make-array 1048576 :element-type '(signed-byte 64) :initial-element 0))
(defparameter *dec-un-orders* 0)
(defparameter *dec-un-segment* 0 "the one that DEC-UN-SEGMENT found last")
(defparameter *dec-un-precision* 0 "DEC-UNITS-MEASURE's, of 1000")
(defparameter *dec-un-recall* 0 "the same")
(defparameter *dec-un-use* 15 "the evidence that is used: 1 data, 2 calls, 4 padding, 8 the alignment of data")
(defparameter *dec-un-true-weight* 0d0 "what *DEC-UN-FIRST*'s cut weighed in the last DEC-UN-FORWARD that was asked")

(define-soa (dec-un-edge :conc-name dec-une-) 1048575 (key (unsigned-byte 64)) (from (unsigned-byte 32)))
(define-soa (dec-un-node :conc-name dec-unn-) 589822
  (addr (unsigned-byte 64)) (at (unsigned-byte 32)) (n (unsigned-byte 32)) (place (unsigned-byte 32))
  (segment (unsigned-byte 32)) (rank (unsigned-byte 32)) (order (unsigned-byte 8)) (class (unsigned-byte 8)))
;; LOG: the logarithm of the unit's uses comes off, 1 of data, 2 of functions. OWN: the unit starts at LO
(define-soa (dec-un-item :conc-name dec-uni-) 2097151
  (lo (unsigned-byte 32)) (hi (unsigned-byte 32)) (next-lo (unsigned-byte 32)) (next-hi (unsigned-byte 32))
  (log (unsigned-byte 8)) (own (unsigned-byte 8)) (w double-float))

;; the data of a unit: a range of a segment, up to where the next unit's first known datum is
(define-soa (dec-unit-data :conc-name dud-) 131071
  (unit (unsigned-byte 32)) (segment (unsigned-byte 32)) (next (unsigned-byte 32))
  (lo (unsigned-byte 64)) (hi (unsigned-byte 64)))

;; ROW: a datum's order, 8 for a function
(defmacro dec-un-row (v) `(if (= (dec-unn-class ,v) 3) 8 (dec-unn-order ,v)))
(defmacro dec-un-prob (row which) `(aref *dec-un-p* (+ (* 6 ,row) ,which)))
(defmacro dec-un-tally (row which hit of)
  "HIT more of OF more for a probability"
  `(let ((k (+ (* 6 ,row) ,which)))
     (declare (type (unsigned-byte 32) k))
     (incf (aref *dec-un-num* k) ,hit)
     (incf (aref *dec-un-den* k) ,of)))
;; KIND 0 data, 1 functions
(defmacro dec-un-uses (kind first last)
  "how many of them the functions FIRST to LAST use, each function's each once"
  `(- (aref *dec-un-uses* (+ (* 65536 ,kind) ,last)) (aref *dec-un-uses* (+ (* 65536 ,kind) ,first -1))))
(defmacro dec-un-split (order c) `(aref *dec-un-split* (+ (* 65536 ,order) ,c)))

;;; ---- nodes and their users ---------------------------------------------------------------------------------------

(defun dec-un-pass (by-key shift n)
  "the N edges of *DEC-UN-PERM* in order of 11 bits of their key (or their user); equal ones stay as they were"
  (declare (type (unsigned-byte 8) by-key shift) (type (unsigned-byte 32) n))
  (dotimes (i 2049) (setf (aref *dec-un-digit* i) 0))
  (dotimes (i n)
    (let* ((e (aref *dec-un-perm* i)) (x (if (= by-key 1) (dec-une-key e) (dec-une-from e)))
           (d (logand (ash x (- shift)) 2047)))
      (declare (type (unsigned-byte 32) e d) (type (unsigned-byte 64) x))
      (incf (aref *dec-un-digit* (1+ d)))))
  (let ((same nil))
    (dotimes (i 2048)
      (when (= (aref *dec-un-digit* (1+ i)) n) (setq same t))
      (incf (aref *dec-un-digit* (1+ i)) (aref *dec-un-digit* i)))
    (unless same
      (dotimes (i n)
        (let* ((e (aref *dec-un-perm* i)) (x (if (= by-key 1) (dec-une-key e) (dec-une-from e)))
               (d (logand (ash x (- shift)) 2047)))
          (declare (type (unsigned-byte 32) e d) (type (unsigned-byte 64) x))
          (setf (aref *dec-un-perm2* (aref *dec-un-digit* d)) e)
          (incf (aref *dec-un-digit* d))))
      (dotimes (i n) (setf (aref *dec-un-perm* i) (aref *dec-un-perm2* i)))))
  nil)

(defun dec-un-edges ()
  "the calls and the uses of data, by what is used, then by who uses it -> how many"
  (dec-une-reset)
  (loop for c of-type (unsigned-byte 32) from 1 to (dc-count)
        do (when (and (/= (dc-to c) 0) (/= (dc-from c) 0))
             (let ((e (dec-une-alloc)))
               (declare (type (unsigned-byte 32) e))
               (when (/= e 0) (setf (dec-une-key e) (df-addr (dc-to c)) (dec-une-from e) (dc-from c))))))
  (loop for r of-type (unsigned-byte 32) from 1 to (dr-count)
        do (when (/= (dr-from r) 0)
             (let ((e (dec-une-alloc)))
               (declare (type (unsigned-byte 32) e))
               (when (/= e 0) (setf (dec-une-key e) (dr-addr r) (dec-une-from e) (dr-from r))))))
  (let ((n (dec-une-count)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (setf (aref *dec-un-perm* i) (1+ i)))
    (dec-un-pass 0 0 n)
    (dec-un-pass 0 11 n)
    (dotimes (k 6) (dec-un-pass 1 (* 11 k) n))
    n))

(defun dec-un-segment (addr)
  "DEC-SEGMENT-OF, when it is mostly the segment of the address before"
  (declare (type (unsigned-byte 64) addr))
  (let ((last *dec-un-segment*))
    (declare (type (unsigned-byte 32) last))
    (unless (and (/= last 0) (<= last (dg-count)) (>= addr (dg-addr last)) (< (- addr (dg-addr last)) (dg-size last)))
      (setq last (dec-segment-of addr))
      (when (/= last 0) (setq *dec-un-segment* last)))
    last))

(defun dec-un-class (addr)
  "the class of a datum at ADDR, 9: it is in no segment, or among the code"
  (declare (type (unsigned-byte 64) addr))
  (let* ((g (dec-un-segment addr)) (x (if (= g 0) +dec-seg-exec+ (dg-flags g))))
    (declare (type (unsigned-byte 32) g) (type (unsigned-byte 8) x))
    (cond ((logtest x +dec-seg-exec+) 9) ((logtest x +dec-seg-zero+) 2) ((logtest x +dec-seg-write+) 1) (t 0))))

(defun dec-un-same-users-p (a b)
  (declare (type (unsigned-byte 32) a b))
  (and (= (dec-unn-n a) (dec-unn-n b))
       (dotimes (k (dec-unn-n a) t)
         (when (/= (aref *dec-un-user* (+ (dec-unn-at a) k)) (aref *dec-un-user* (+ (dec-unn-at b) k))) (return nil)))))

(defun dec-un-nodes ()
  "a node for each function and each datum that a function uses, its users each once. A datum with the very users of
   the one before it is taken for a part of the same object: its uses say nothing new"
  (dec-unn-reset)
  (let ((n (dec-un-edges)) (i 0) (top 0) (f 1) (segment 0) (before 0))
    (declare (type (unsigned-byte 32) n i top f segment before))
    (loop
      (when (>= i n) (return))
      (let* ((addr (dec-une-key (aref *dec-un-perm* i))) (at top) (last 0) (class 9))
        (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) at last) (type (unsigned-byte 8) class))
        (loop (when (or (> f (df-count)) (>= (df-addr f) addr)) (return)) (incf f))
        (setq class (if (and (<= f (df-count)) (= (df-addr f) addr)) 3 (dec-un-class addr)))
        (when (and (/= class 3) (/= class 9)) (setq segment (dec-un-segment addr)))
        (loop
          (when (or (>= i n) (/= (dec-une-key (aref *dec-un-perm* i)) addr)) (return))
          (let ((u (dec-une-from (aref *dec-un-perm* i))))
            (declare (type (unsigned-byte 32) u))
            (when (and (/= u last) (not (and (= class 3) (= u f))))
              (setf (aref *dec-un-user* top) u)
              (incf top))
            (setq last u))
          (incf i))
        (when (= class 9) (setq top at))
        (when (> top at)
          (let ((v (dec-unn-alloc)))
            (declare (type (unsigned-byte 32) v))
            (when (/= v 0)
              (setf (dec-unn-addr v) addr (dec-unn-at v) at (dec-unn-n v) (- top at) (dec-unn-class v) class
                    (dec-unn-place v) (if (= class 3) f 0) (dec-unn-segment v) (if (= class 3) 0 segment)
                    (dec-unn-rank v) 0 (dec-unn-order v) 255)
              (when (/= class 3)
                (if (and (/= before 0) (= (dec-unn-segment before) segment) (dec-un-same-users-p before v))
                    (setq *dec-unn-count* (1- v) top at) ; the last node, taken back
                    (setq before v)))))))))
  nil)

(defun dec-un-rising (base n back)
  "for the first K of the N data from BASE, the length of the longest run of them, others left out, whose first users
   never go back, into *DEC-UN-LONG* at K; BACK 1: for the data from K on [FREDMAN75]"
  (declare (type (unsigned-byte 32) base n) (type (unsigned-byte 8) back))
  (let ((top 0) (at (if (= back 1) 524289 0)))
    (declare (type (unsigned-byte 32) top at))
    (setf (aref *dec-un-long* (+ at (if (= back 1) n 0))) 0)
    (dotimes (k n)
      (let* ((v (aref *dec-un-in-order* (+ base (if (= back 1) (- n 1 k) k)))) (u (aref *dec-un-user* (dec-unn-at v)))
             (x (if (= back 1) (- 65536 u) u)) (lo 0) (hi top))
        (declare (type (unsigned-byte 32) v u x lo hi))
        ;; the first run's end that is greater than X
        (loop
          (when (>= lo hi) (return))
          (let ((m (ash (+ lo hi) -1)))
            (declare (type (unsigned-byte 32) m))
            (if (<= (aref *dec-un-tail* m) x) (setq lo (1+ m)) (setq hi m))))
        (setf (aref *dec-un-tail* lo) x)
        (when (= lo top) (incf top))
        (setf (aref *dec-un-long* (+ at (if (= back 1) (- n 1 k) (1+ k)))) top))))
  nil)

(defun dec-un-split-orders ()
  "a linker puts the sections of one kind of every object after those of another in one segment (the merged strings, the
   constants of 16 bytes): each kind has the objects in order once more. An order is cut in two where the two halves
   have longer rising runs of users than the whole, by more than chance gives: a run of M in no order has one of 2
   sqrt(M)"
  (let ((o 0))
    (declare (type (unsigned-byte 32) o))
    (loop
      (when (or (>= o *dec-un-orders*) (= *dec-un-orders* +dec-un-orders+)) (return))
      (let* ((base (aref *dec-un-order-at* o)) (n (- (aref *dec-un-order-at* (1+ o)) base)) (most 0) (cut 0))
        (declare (type (unsigned-byte 32) base n most cut))
        (dec-un-rising base n 0)
        (dec-un-rising base n 1)
        (loop for k of-type (unsigned-byte 32) from 1 below n
              do (let ((x (+ (aref *dec-un-long* k) (aref *dec-un-long* (+ 524289 k)))))
                   (declare (type (unsigned-byte 32) x))
                   (when (> x most) (setq most x cut k))))
        (if (and (> cut 0)
                 (> (float (- most (min most (aref *dec-un-long* n))) 1d0) (+ 8d0 (* 1.25d0 (sqrt (float n 1d0))))))
            (progn
              (loop for q of-type (unsigned-byte 32) from *dec-un-orders* above o
                    do (setf (aref *dec-un-order-at* (1+ q)) (aref *dec-un-order-at* q)
                             (aref *dec-un-order-class* q) (aref *dec-un-order-class* (1- q))))
              (setf (aref *dec-un-order-at* (1+ o)) (+ base cut))
              (incf *dec-un-orders*)) ; the first half may have another cut
            (incf o))))
    (dotimes (q *dec-un-orders*)
      (loop for k of-type (unsigned-byte 32) from (aref *dec-un-order-at* q) below (aref *dec-un-order-at* (1+ q))
            do (setf (dec-unn-order (aref *dec-un-in-order* k)) q))))
  nil)

(defun dec-un-order-segments ()
  "the data in orders: a segment goes on with an order of its class if the functions that use it come after those that
   use that order's last one, as an overlay's do; a second segment for the same functions (small data) is an order of
   its own"
  (let ((v 1) (n (df-count)) (many (dec-unn-count)))
    (declare (type (unsigned-byte 32) v n many))
    (setq *dec-un-orders* 0)
    (loop
      (loop (when (or (> v many) (/= (dec-unn-class v) 3)) (return)) (incf v))
      (when (> v many) (return))
      (let ((g (dec-unn-segment v)) (end v) (total 0) (sum 0) (q1 0) (q3 0) (order 255) (class (dec-unn-class v)))
        (declare (type (unsigned-byte 32) g end q1 q3) (type (unsigned-byte 64) total sum)
                 (type (unsigned-byte 8) order class))
        (loop for f of-type (unsigned-byte 32) from 0 to n do (setf (aref *dec-un-hist* f) 0))
        (loop
          (when (or (> end many) (and (/= (dec-unn-class end) 3) (/= (dec-unn-segment end) g))) (return))
          (when (/= (dec-unn-class end) 3)
            (let ((w (max 1 (floor 64 (dec-unn-n end)))))
              (declare (type (unsigned-byte 32) w))
              (dotimes (k (dec-unn-n end))
                (incf (aref *dec-un-hist* (aref *dec-un-user* (+ (dec-unn-at end) k))) w)
                (incf total w))))
          (incf end))
        (loop for f of-type (unsigned-byte 32) from 1 to n
              do (incf sum (aref *dec-un-hist* f))
                 (when (and (= q1 0) (>= (* 4 sum) total)) (setq q1 f))
                 (when (and (= q3 0) (>= (* 4 sum) (* 3 total))) (setq q3 f)))
        (dotimes (o *dec-un-orders*)
          (when (and (= (aref *dec-un-order-class* o) class) (<= (aref *dec-un-order-q3* o) q1))
            (setq order o)
            (return)))
        (when (and (= order 255) (< *dec-un-orders* +dec-un-orders+))
          (setq order *dec-un-orders*)
          (incf *dec-un-orders*))
        (when (/= order 255)
          (setf (aref *dec-un-order-class* order) class (aref *dec-un-order-q3* order) q3))
        (loop
          (when (>= v end) (return))
          (when (/= (dec-unn-class v) 3) (setf (dec-unn-order v) order))
          (incf v))))
    (let ((top 0))
      (declare (type (unsigned-byte 32) top))
      (dotimes (o *dec-un-orders*)
        (setf (aref *dec-un-order-at* o) top)
        (loop for x of-type (unsigned-byte 32) from 1 to many
              do (when (= (dec-unn-order x) o)
                   (setf (aref *dec-un-in-order* top) x (dec-unn-rank x) top)
                   (incf top))))
      (setf (aref *dec-un-order-at* *dec-un-orders*) top)))
  nil)

;;; ---- where each datum belongs ------------------------------------------------------------------------------------

(defmacro dec-un-tree-fix (i)
  "the node I of the tree from its two halves: its sum, and the least of its prefixes' sums"
  `(let ((l (* 2 ,i)))
     (declare (type (unsigned-byte 32) l))
     (setf (aref *dec-un-sum* ,i) (+ (aref *dec-un-sum* l) (aref *dec-un-sum* (1+ l)))
           (aref *dec-un-min* ,i) (min (aref *dec-un-min* l) (+ (aref *dec-un-sum* l) (aref *dec-un-min* (1+ l)))))))

(defun dec-un-places ()
  "*DEC-UN-SPLIT* and the data's places. If a boundary is after function C, the order splits at one datum: those before
   it are for the functions up to C. The split is where the fewest uses are on the wrong side, each datum's users
   sharing one weight, so that data used from everywhere move nothing. It never goes back as C grows, so a datum's
   place is the first C whose split is after it. A tree of sums of prefixes has the least one after each change in log
   steps"
  (let ((n (df-count)))
    (declare (type (unsigned-byte 32) n))
    (loop for f of-type (unsigned-byte 32) from 0 to n do (setf (aref *dec-un-use-head* f) 0))
    (loop for v of-type (unsigned-byte 32) from 1 to (dec-unn-count)
          do (when (/= (dec-unn-order v) 255)
               (dotimes (k (dec-unn-n v))
                 (let* ((u (+ (dec-unn-at v) k)) (f (aref *dec-un-user* u)))
                   (declare (type (unsigned-byte 32) u f))
                   (setf (aref *dec-un-use-node* u) v (aref *dec-un-use-next* u) (aref *dec-un-use-head* f)
                         (aref *dec-un-use-head* f) (1+ u))))))
    (dotimes (o *dec-un-orders*)
      (let* ((base (aref *dec-un-order-at* o)) (many (- (aref *dec-un-order-at* (1+ o)) base)) (leaves 1) (next base))
        (declare (type (unsigned-byte 32) base many leaves next))
        (loop (when (>= leaves many) (return)) (setq leaves (* 2 leaves)))
        (dotimes (k leaves)
          (let ((w 0))
            (declare (type (signed-byte 64) w))
            (when (< k many)
              (let ((m (dec-unn-n (aref *dec-un-in-order* (+ base k)))))
                (declare (type (unsigned-byte 32) m))
                (setq w (* m (max 1 (floor +dec-un-weight+ m))))))
            (setf (aref *dec-un-sum* (+ leaves k)) w (aref *dec-un-min* (+ leaves k)) 0)))
        (loop for i of-type (unsigned-byte 32) from (1- leaves) above 0 do (dec-un-tree-fix i))
        (setf (dec-un-split o 0) base)
        (loop for c of-type (unsigned-byte 32) from 1 to n
              do (let ((u (aref *dec-un-use-head* c)) (i 1))
                   (declare (type (unsigned-byte 32) u i))
                   (loop
                     (when (= u 0) (return))
                     (let ((v (aref *dec-un-use-node* (1- u))))
                       (declare (type (unsigned-byte 32) v))
                       (when (= (dec-unn-order v) o)
                         (let ((x (+ leaves (- (dec-unn-rank v) base))))
                           (declare (type (unsigned-byte 32) x))
                           (decf (aref *dec-un-sum* x) (* 2 (max 1 (floor +dec-un-weight+ (dec-unn-n v)))))
                           (setf (aref *dec-un-min* x) (min 0 (aref *dec-un-sum* x)))
                           (loop (setq x (ash x -1)) (when (= x 0) (return)) (dec-un-tree-fix x)))))
                     (setq u (aref *dec-un-use-next* (1- u))))
                   (loop
                     (when (>= i leaves) (return))
                     (setq i (* 2 i))
                     (when (> (aref *dec-un-min* i) (+ (aref *dec-un-sum* i) (aref *dec-un-min* (1+ i)))) (incf i)))
                   (let ((split (+ base (- i leaves) (if (< (aref *dec-un-sum* i) 0) 1 0))))
                     (declare (type (unsigned-byte 32) split))
                     (setf (dec-un-split o c) split)
                     (loop
                       (when (>= next split) (return))
                       (setf (dec-unn-place (aref *dec-un-in-order* next)) c)
                       (incf next))))))))
  nil)

;;; ---- the padding -------------------------------------------------------------------------------------------------

(defun dec-un-round-up (x shift)
  (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) shift))
  (let ((a (ash 1 shift)))
    (declare (type (unsigned-byte 64) a))
    (logand (wrap 64 (+ x (1- a))) (logxor #xFFFFFFFFFFFFFFFF (1- a)))))

(defun dec-un-junction (c inner outer)
  "what the start of the function after C tells, if functions are aligned to 2^INNER and objects to 2^OUTER: 1 it has
   the padding of an object, 2 only a function's, 0 they are the same or it has neither"
  (declare (type (unsigned-byte 32) c) (type (unsigned-byte 8) inner outer))
  (let* ((end (wrap 64 (+ (df-addr c) (df-size c)))) (start (df-addr (1+ c))) (near (dec-un-round-up end inner)))
    (declare (type (unsigned-byte 64) end start near))
    (cond ((= start near) (if (= start (dec-un-round-up end outer)) 0 2))
          ((and (> start near) (= (logand start (1- (ash 1 outer))) 0)) 1)
          (t 0))))

(defun dec-un-text ()
  "*DEC-UN-SEEN* and *DEC-UN-FILL* of each function. What functions are aligned to is what (almost) all of them are;
   what objects are, the one that explains the most starts at the least cost: every start is then an object's or a
   function's"
  (let ((n (df-count)) (inner 0) (outer 0) (cost 0d0))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) inner outer) (type double-float cost))
    (loop for a of-type (unsigned-byte 8) from 1 to 8
          do (let ((odd 0))
               (declare (type (unsigned-byte 32) odd))
               (loop for f of-type (unsigned-byte 32) from 1 to n
                     do (when (/= (logand (df-addr f) (1- (ash 1 a))) 0) (incf odd)))
               (if (<= (* 100 odd) n) (setq inner a) (return))))
    (loop for a of-type (unsigned-byte 8) from inner to 12
          do (let ((out 0) (in 0) (strange 0) (x 0d0))
               (declare (type (unsigned-byte 32) out in strange) (type double-float x))
               (loop for c of-type (unsigned-byte 32) from 1 below n
                     do (let ((j (dec-un-junction c inner a)))
                          (declare (type (unsigned-byte 8) j))
                          (cond ((= j 1) (if (= a inner) (incf strange) (incf out)))
                                ((= j 2) (incf in))
                                ((/= (df-addr (1+ c)) (dec-un-round-up (wrap 64 (+ (df-addr c) (df-size c))) inner))
                                 (incf strange)))))
               (setq x (* 6.9d0 (float strange 1d0))) ; one in a thousand has a reason of its own
               (when (and (> out 0) (> in 0))
                 (let ((p (/ (float out 1d0) (float (+ out in) 1d0))))
                   (declare (type double-float p))
                   (decf x (+ (* (float out 1d0) (log p)) (* (float in 1d0) (log (- 1d0 p)))))))
               (when (or (= a inner) (< x cost)) (setq cost x outer a))))
    (loop for c of-type (unsigned-byte 32) from 1 below n
          do (let ((end (wrap 64 (+ (df-addr c) (df-size c)))) (start (df-addr (1+ c))) (fill 0)
                   (g (dec-un-segment (df-addr c))))
               (declare (type (unsigned-byte 64) end start) (type (unsigned-byte 8) fill) (type (unsigned-byte 32) g))
               (when (and (> start end) (< (- start end) 4096) (dec-image-has-p end (- start end)))
                 (setq fill 1)
                 (dotimes (k (- start end))
                   (when (/= (dec-image-byte (+ end k)) 0) (setq fill 2) (return))))
               (setf (aref *dec-un-fill* c) fill
                     (aref *dec-un-seen* c) (cond ((/= (dec-un-segment start) g) 3)
                                                  ((= inner outer) 0)
                                                  (t (dec-un-junction c inner outer)))))))
  nil)

(defun dec-un-cuts ()
  "*DEC-UN-CUT* from the probabilities"
  (let ((loose (aref *dec-un-p* +dec-un-loose+)) (lucky (aref *dec-un-p* +dec-un-lucky+))
        (out (aref *dec-un-p* +dec-un-zero-out+)) (in (aref *dec-un-p* +dec-un-zero-in+)))
    (declare (type double-float loose lucky out in))
    (setf (aref *dec-un-cut* 0) 0d0)
    (loop for c of-type (unsigned-byte 32) from 1 below (df-count)
          do (let ((w 0d0))
               (declare (type double-float w))
               (when (logtest *dec-un-use* 4)
                 (case (aref *dec-un-seen* c)
                   (1 (setq w (log (/ (- 1d0 loose) lucky))))
                   (2 (setq w (log (/ loose (- 1d0 lucky))))))
                 (case (aref *dec-un-fill* c)
                   (1 (incf w (log (/ out in))))
                   (2 (incf w (log (/ (- 1d0 out) (- 1d0 in)))))))
               (when (= (aref *dec-un-seen* c) 3) (setq w 100d0)) ; no object is in two segments
               (setf (aref *dec-un-cut* c) w))))
  nil)

;;; ---- the items ---------------------------------------------------------------------------------------------------

(defun dec-un-item (lo hi w log own)
  (declare (type (unsigned-byte 32) lo hi) (type double-float w) (type (unsigned-byte 8) log own))
  (when (< (- hi lo) +dec-un-longest+)
    (let ((x (dec-uni-alloc)))
      (declare (type (unsigned-byte 32) x))
      (when (/= x 0)
        (setf (dec-uni-lo x) lo (dec-uni-hi x) hi (dec-uni-w x) w (dec-uni-log x) log (dec-uni-own x) own
              (dec-uni-next-lo x) (aref *dec-un-by-lo* lo) (dec-uni-next-hi x) (aref *dec-un-by-hi* hi)
              (aref *dec-un-by-lo* lo) x (aref *dec-un-by-hi* hi) x))))
  nil)

(defun dec-un-step-of (v)
  "how many functions after the first user of the datum before V its own first user comes, 65535: before it, or no
   datum is"
  (declare (type (unsigned-byte 32) v))
  (if (or (= (dec-unn-class v) 3) (= (dec-unn-order v) 255)
          (= (dec-unn-rank v) (aref *dec-un-order-at* (dec-unn-order v))))
      65535
      (let ((a (aref *dec-un-user* (dec-unn-at (aref *dec-un-in-order* (1- (dec-unn-rank v))))))
            (b (aref *dec-un-user* (dec-unn-at v))))
        (declare (type (unsigned-byte 32) a b))
        (if (< b a) 65535 (- b a)))))

(defun dec-un-power (x n)
  (declare (type double-float x) (type (unsigned-byte 32) n))
  (let ((r 1d0))
    (declare (type double-float r))
    (dotimes (k (min n 64) r) (setq r (* r x)))))

(defun dec-un-count-uses ()
  "*DEC-UN-USES*"
  (let ((n (df-count)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (kind 2)
      (loop for f of-type (unsigned-byte 32) from 0 to n do (setf (aref *dec-un-uses* (+ (* 65536 kind) f)) 0)))
    (loop for v of-type (unsigned-byte 32) from 1 to (dec-unn-count)
          do (when (/= (dec-unn-place v) 0)
               (let ((at (if (= (dec-unn-class v) 3) 65536 0)))
                 (declare (type (unsigned-byte 32) at))
                 (dotimes (k (dec-unn-n v))
                   (incf (aref *dec-un-uses* (+ at (aref *dec-un-user* (+ (dec-unn-at v) k)))))))))
    (dotimes (kind 2)
      (loop for f of-type (unsigned-byte 32) from 1 to n
            do (incf (aref *dec-un-uses* (+ (* 65536 kind) f)) (aref *dec-un-uses* (+ (* 65536 kind) f -1))))))
  nil)

(defun dec-un-far (row f place)
  "the probability that a user outside the unit of a node at PLACE is F, over how many nodes F uses: one that uses many
   is any node's user the more often [KARRER11]"
  (declare (type (unsigned-byte 8) row) (type (unsigned-byte 32) f place))
  (let* ((close (dec-un-prob row +dec-un-close+)) (d (if (> f place) (- f place) (- place f))) (n (df-count))
         (kind (if (= row 8) 1 0)) (all (float (dec-un-uses kind 1 n) 1d0)))
    (declare (type double-float close all) (type (unsigned-byte 32) d n kind))
    (+ (/ (- 1d0 close) all)
       (if (<= d +dec-un-near+)
           (/ close (float (dec-un-uses kind (if (> place +dec-un-near+) (- place +dec-un-near+) 1)
                                        (min n (+ place +dec-un-near+)))
                           1d0))
           0d0))))

(defun dec-un-node-items (v size)
  "the items of node V: one for each user, which is in V's unit or not, and one for all of them in it. SIZE: how many
   data the functions of a mean unit use"
  (declare (type (unsigned-byte 32) v) (type double-float size))
  (let* ((class (dec-unn-class v)) (row (dec-un-row v)) (place (dec-unn-place v)) (many (dec-unn-n v))
         (at (dec-unn-at v)) (share (aref *dec-un-temper* (if (= class 3) 1 0))) (log (if (= class 3) 2 1))
         (whole (dec-un-prob row +dec-un-whole+)) (inside (dec-un-prob row +dec-un-inside+))
         (odds (log (/ inside (- 1d0 inside)))) (next (dec-un-prob row +dec-un-next+))
         (step (dec-un-step-of v)) (lo place) (hi place))
    (declare (type (unsigned-byte 8) class row log) (type (unsigned-byte 32) place many at step lo hi)
             (type double-float share whole inside odds next))
    (dotimes (k many)
      (let* ((f (aref *dec-un-user* (+ at k))) (w (- odds (log (dec-un-far row f place)))) (size-log log))
        (declare (type (unsigned-byte 32) f) (type double-float w) (type (unsigned-byte 8) size-log))
        (setq lo (min lo f) hi (max hi f))
        ;; a datum's first user: the one that the order of the data foretells, or any of the unit
        (when (and (= k 0) (/= class 3))
          (let ((told (if (= step 65535)
                          0d0
                          (* next (- 1d0 (dec-un-prob row +dec-un-step+))
                             (dec-un-power (dec-un-prob row +dec-un-step+) step))))
                (any (/ (- 1d0 next) size)))
            (declare (type double-float told any))
            (setq told (/ told (float (dec-un-uses 0 f f) 1d0))) ; as the others: over how many it uses
            (if (> told any)
                (progn (incf w (log (+ told any))) (setq size-log 0))
                (incf w (log (- 1d0 next))))))
        (dec-un-item (min f place) (max f place) (* share w) size-log 0)))
    (when (< (- hi lo) +dec-un-longest+)
      (let* ((before (dec-un-prob row +dec-un-before+))
             (x (- (log (/ (* whole (if (= class 3) (* 2d0 (if (= lo place) before (- 1d0 before))) 1d0))
                           (- 1d0 whole)))
                   (* (float many 1d0) (log inside)))))
        (declare (type double-float before x))
        (dec-un-item lo hi (* share (if (> x 40d0) x (log (+ 1d0 (exp x))))) 0 0))))
  nil)

(defun dec-un-items ()
  "every item, from the probabilities"
  (let ((n (df-count)) (size 0d0))
    (declare (type (unsigned-byte 32) n) (type double-float size))
    (dec-uni-reset)
    (loop for f of-type (unsigned-byte 32) from 0 to n do (setf (aref *dec-un-by-lo* f) 0 (aref *dec-un-by-hi* f) 0))
    (dotimes (b +dec-un-bins+)
      (incf size (* (aref *dec-un-size-p* b) (if (= b 0) 1d0 (* 0.75d0 (float (ash 1 b) 1d0))))))
    (setq size (max 1d0 (/ (* size (float (dec-un-uses 0 1 n) 1d0)) (float n 1d0))))
    (loop for v of-type (unsigned-byte 32) from 1 to (dec-unn-count)
          do (when (if (= (dec-unn-class v) 3)
                       (logtest *dec-un-use* 2)
                       (and (logtest *dec-un-use* 1) (/= (dec-unn-order v) 255)))
               (dec-un-node-items v size)))
    (when (logtest *dec-un-use* 8)
      (dotimes (o *dec-un-orders*)
        (when (/= (aref *dec-un-order-align* o) 0)
          (loop for f of-type (unsigned-byte 32) from 1 to n
                do (let ((k (dec-un-split o (1- f))))
                     (declare (type (unsigned-byte 32) k))
                     (when (< k (aref *dec-un-order-at* (1+ o)))
                       (let ((v (aref *dec-un-in-order* k)))
                         (declare (type (unsigned-byte 32) v))
                         (dec-un-item f (dec-unn-place v)
                                      (if (= (logand (dec-unn-addr v) (1- (ash 1 (aref *dec-un-order-align* o)))) 0)
                                          (aref *dec-un-align-hit* o)
                                          (aref *dec-un-align-miss* o))
                                      0 1)))))))))
  nil)

;;; ---- the dynamic programme ---------------------------------------------------------------------------------------

(defun dec-un-bin (size)
  (declare (type (unsigned-byte 32) size))
  (min (1- +dec-un-bins+) (integer-length (1- size))))

(defun dec-un-size-logs ()
  (loop for k of-type (unsigned-byte 32) from 1 below 8192 do (setf (aref *dec-un-log* k) (log (float k 1d0))))
  (loop for s of-type (unsigned-byte 32) from 1 to +dec-un-longest+
        do (let ((b (dec-un-bin s)))
             (declare (type (unsigned-byte 32) b))
             (setf (aref *dec-un-size-w* s)
                   (log (/ (aref *dec-un-size-p* b) (if (= b 0) 1d0 (float (ash 1 (1- b)) 1d0)))))))
  nil)

(defun dec-un-ln (x)
  "the logarithm of X, to four digits; 0 for 0"
  (declare (type (unsigned-byte 32) x))
  (if (< x 8192)
      (aref *dec-un-log* x)
      (let ((k (- (integer-length x) 13)))
        (declare (type (unsigned-byte 32) k))
        (+ (aref *dec-un-log* (ash x (- k))) (* 0.6931471805599453d0 (float k 1d0))))))

(defmacro dec-un-logs (i j)
  "what comes off for the unit I to J: DATA and CALLS logarithms of its uses"
  `(+ (if (= data 0d0) 0d0 (* data (dec-un-ln (dec-un-uses 0 ,i ,j))))
      (if (= calls 0d0) 0d0 (* calls (dec-un-ln (dec-un-uses 1 ,i ,j))))))

(defmacro dec-un-add-items (from next at n)
  "the items of a chain, each into the sums at its other end"
  `(let ((x ,from))
     (declare (type (unsigned-byte 32) x))
     (loop
       (when (= x 0) (return))
       (let ((e ,at))
         (declare (type (unsigned-byte 32) e))
         (when (<= e ,n)
           (if (= (dec-uni-own x) 1)
               (incf (aref *dec-un-own* e) (dec-uni-w x))
               (incf (aref *dec-un-cum* e) (dec-uni-w x)))
           (case (dec-uni-log x)
             (1 (incf (aref *dec-un-cum-data* e) (aref *dec-un-temper* 0)))
             (2 (incf (aref *dec-un-cum-call* e) (aref *dec-un-temper* 1))))))
       (setq x (,next x)))))

(defun dec-un-clear (n)
  (declare (type (unsigned-byte 32) n))
  (loop for f of-type (unsigned-byte 32) from 0 to n
        do (setf (aref *dec-un-cum* f) 0d0 (aref *dec-un-cum-data* f) 0d0 (aref *dec-un-cum-call* f) 0d0
                 (aref *dec-un-own* f) 0d0))
  nil)

(defun dec-un-log-sum (n most)
  "log of the sum of the exponentials of *DEC-UN-TMP*'s first N, the greatest of which is MOST"
  (declare (type (unsigned-byte 32) n) (type double-float most))
  (let ((sum 0d0))
    (declare (type double-float sum))
    (dotimes (k n)
      (let ((d (- (aref *dec-un-tmp* k) most)))
        (declare (type double-float d))
        (when (> d -40d0) (incf sum (exp d)))))
    (+ most (log sum))))

(defun dec-un-forward (true)
  "the best cut and the sum over all cuts, function by function -> log of the sum. TRUE 1: what the cut of
   *DEC-UN-FIRST* and *DEC-UN-LAST* weighs, too"
  (declare (type (unsigned-byte 8) true))
  (let ((n (df-count)))
    (declare (type (unsigned-byte 32) n))
    (dec-un-size-logs)
    (dec-un-clear n)
    (setq *dec-un-true-weight* 0d0)
    (setf (aref *dec-un-fwd* 0) 0d0 (aref *dec-un-best* 0) 0d0)
    (loop for j of-type (unsigned-byte 32) from 1 to n
          do (dec-un-add-items (aref *dec-un-by-hi* j) dec-uni-next-hi (dec-uni-lo x) j)
             (let ((w 0d0) (data 0d0) (calls 0d0) (most -1d300) (best -1d300) (back j) (cells (min j +dec-un-longest+)))
               (declare (type double-float w data calls most best) (type (unsigned-byte 32) back cells))
               (dotimes (k cells)
                 (let* ((i (- j k)) (s 0d0))
                   (declare (type (unsigned-byte 32) i) (type double-float s))
                   (incf w (aref *dec-un-cum* i))
                   (incf data (aref *dec-un-cum-data* i))
                   (incf calls (aref *dec-un-cum-call* i))
                   (setq s (+ (- w (dec-un-logs i j)) (aref *dec-un-size-w* (1+ k))
                              (aref *dec-un-cut* (1- i)) (aref *dec-un-own* i)))
                   (when (and (= true 1) (= (aref *dec-un-last* j) j) (= (aref *dec-un-first* j) i))
                     (incf *dec-un-true-weight* s))
                   (let ((b (+ s (aref *dec-un-best* (1- i)))))
                     (declare (type double-float b))
                     (when (> b best) (setq best b back i)))
                   (incf s (aref *dec-un-fwd* (1- i)))
                   (setf (aref *dec-un-tmp* k) s)
                   (when (> s most) (setq most s))))
               (setf (aref *dec-un-best* j) best (aref *dec-un-back* j) back
                     (aref *dec-un-fwd* j) (dec-un-log-sum cells most))))
    (aref *dec-un-fwd* n)))

(defun dec-un-backward (all)
  "after DEC-UN-FORWARD gave ALL: each boundary's probability (*DEC-UN-POST*), and how many units of each size to
   expect"
  (declare (type double-float all))
  (let ((n (df-count)))
    (declare (type (unsigned-byte 32) n))
    (dec-un-clear n)
    (dotimes (b +dec-un-bins+) (setf (aref *dec-un-size-n* b) 0d0))
    (setf (aref *dec-un-bwd* n) 0d0)
    (loop for i of-type (unsigned-byte 32) from n above 0
          do (dec-un-add-items (aref *dec-un-by-lo* i) dec-uni-next-lo (dec-uni-hi x) n)
             (let ((w 0d0) (data 0d0) (calls 0d0) (most -1d300) (cells (min (1+ (- n i)) +dec-un-longest+))
                   (start (+ (aref *dec-un-fwd* (1- i)) (- all))))
               (declare (type double-float w data calls most start) (type (unsigned-byte 32) cells))
               (dotimes (k cells)
                 (let* ((j (+ i k)) (s 0d0))
                   (declare (type (unsigned-byte 32) j) (type double-float s))
                   (incf w (+ (aref *dec-un-cum* j) (aref *dec-un-own* j)))
                   (setf (aref *dec-un-own* j) 0d0)
                   (incf data (aref *dec-un-cum-data* j))
                   (incf calls (aref *dec-un-cum-call* j))
                   (setq s (+ (- w (dec-un-logs i j)) (aref *dec-un-size-w* (1+ k))
                              (aref *dec-un-cut* (1- i)) (aref *dec-un-bwd* j)))
                   (setf (aref *dec-un-tmp* k) s)
                   (when (> s most) (setq most s))
                   (when (> (+ s start) -40d0)
                     (incf (aref *dec-un-size-n* (dec-un-bin (1+ k))) (exp (+ s start))))))
               (setf (aref *dec-un-bwd* (1- i)) (dec-un-log-sum cells most)
                     (aref *dec-un-post* (1- i)) (min 1d0 (exp (+ start (aref *dec-un-bwd* (1- i)))))))))
  nil)

(defun dec-un-trace ()
  "the best cut, into *DEC-UN-FIRST* and *DEC-UN-LAST*"
  (let ((j (df-count)))
    (declare (type (unsigned-byte 32) j))
    (loop
      (when (= j 0) (return))
      (let ((i (aref *dec-un-back* j)))
        (declare (type (unsigned-byte 32) i))
        (loop for f of-type (unsigned-byte 32) from i to j
              do (setf (aref *dec-un-first* f) i (aref *dec-un-last* f) j))
        (setq j (1- i)))))
  nil)

;;; ---- what a cut says of the probabilities ------------------------------------------------------------------------

(defun dec-un-count-node (v)
  (declare (type (unsigned-byte 32) v))
  (let* ((class (dec-unn-class v)) (row (dec-un-row v)) (place (dec-unn-place v)) (many (dec-unn-n v))
         (at (dec-unn-at v)) (in 0) (near 0)
         (first (aref *dec-un-first* place)) (last (aref *dec-un-last* place))
         (whole (dec-un-prob row +dec-un-whole+)) (inside (dec-un-prob row +dec-un-inside+)) (private 0d0))
    (declare (type (unsigned-byte 8) class row) (type (unsigned-byte 32) place many at in near first last)
             (type double-float whole inside private))
    (dotimes (k many)
      (let ((f (aref *dec-un-user* (+ at k))))
        (declare (type (unsigned-byte 32) f))
        (cond ((and (>= f first) (<= f last)) (incf in))
              ((<= (if (> f place) (- f place) (- place f)) +dec-un-near+) (incf near)))))
    (when (= in many)
      (let ((before (= (min place (aref *dec-un-user* at)) place)) (p (dec-un-prob row +dec-un-before+)))
        (declare (type double-float p))
        (when (= class 3) (setq whole (* whole 2d0 (if before p (- 1d0 p)))))
        (setq private (/ whole (+ whole (* (- 1d0 (dec-un-prob row +dec-un-whole+)) (dec-un-power inside many)))))
        (when (= class 3) (dec-un-tally row +dec-un-before+ (if before private 0d0) private))))
    (dec-un-tally row +dec-un-whole+ private 1d0)
    (dec-un-tally row +dec-un-inside+ (* (- 1d0 private) (float in 1d0)) (* (- 1d0 private) (float many 1d0)))
    (when (< in many) (dec-un-tally row +dec-un-close+ (float near 1d0) (float (- many in) 1d0)))
    (let ((f (aref *dec-un-user* at)) (step (dec-un-step-of v)))
      (declare (type (unsigned-byte 32) f step))
      (when (and (/= class 3) (>= f first) (<= f last) (> (dec-unn-rank v) (aref *dec-un-order-at* (dec-unn-order v))))
        (let ((a (aref *dec-un-user* (dec-unn-at (aref *dec-un-in-order* (1- (dec-unn-rank v)))))) (told 0d0)
              (next (dec-un-prob row +dec-un-next+)) (on (dec-un-prob row +dec-un-step+)))
          (declare (type (unsigned-byte 32) a) (type double-float told next on))
          (when (and (>= a first) (<= a last) (< first last)) ; in a unit of one function every user is the next one
            (when (/= step 65535)
              (setq told (* next (- 1d0 on) (dec-un-power on step))
                    told (/ told (+ told (/ (* (- 1d0 next) (float (dec-un-uses 0 f f) 1d0))
                                           (float (dec-un-uses 0 first last) 1d0)))))
              (dec-un-tally row +dec-un-step+ (* told (float step 1d0)) (* told (float (1+ step) 1d0))))
            (dec-un-tally row +dec-un-next+ told 1d0))))))
  nil)

(defun dec-un-count ()
  "*DEC-UN-NUM* and *DEC-UN-DEN*: the nodes' by the cut of *DEC-UN-FIRST*, the padding's by *DEC-UN-POST*"
  (dotimes (k 58) (setf (aref *dec-un-num* k) 0d0 (aref *dec-un-den* k) 0d0))
  (loop for v of-type (unsigned-byte 32) from 1 to (dec-unn-count)
        do (when (/= (dec-unn-place v) 0) (dec-un-count-node v)))
  (loop for c of-type (unsigned-byte 32) from 1 below (df-count)
        do (let ((p (aref *dec-un-post* c)) (seen (aref *dec-un-seen* c)) (fill (aref *dec-un-fill* c)))
             (declare (type double-float p) (type (unsigned-byte 8) seen fill))
             (when (or (= seen 1) (= seen 2))
               (dec-un-tally 0 +dec-un-loose+ (if (= seen 2) p 0d0) p)
               (dec-un-tally 0 +dec-un-lucky+ (if (= seen 1) (- 1d0 p) 0d0) (- 1d0 p)))
             (when (and (/= seen 3) (/= fill 0))
               (dec-un-tally 0 +dec-un-zero-out+ (if (= fill 1) p 0d0) p)
               (dec-un-tally 0 +dec-un-zero-in+ (if (= fill 1) (- 1d0 p) 0d0) (- 1d0 p)))))
  nil)

(defun dec-un-mean-of (k)
  "where *DEC-UN-PRIOR* has the mean of a program's probability K: its order's class's"
  (declare (type (unsigned-byte 32) k))
  (cond ((>= k 48) (- k 30))
        ((< (floor k 6) *dec-un-orders*) (+ (* 6 (aref *dec-un-order-class* (floor k 6))) (mod k 6)))
        (t (mod k 6))))

(defun dec-un-estimate ()
  "the probabilities from the last counts and the table"
  (let ((all 20d0))
    (declare (type double-float all))
    (dotimes (k 58)
      (let* ((m (dec-un-mean-of k)) (s (aref *dec-un-strength* m)))
        (declare (type (unsigned-byte 32) m) (type double-float s))
        (setf (aref *dec-un-p* k)
              (min 0.9999d0 (max 0.0001d0 (/ (+ (aref *dec-un-num* k) (* s (aref *dec-un-prior* m)))
                                             (+ (aref *dec-un-den* k) s)))))))
    (dotimes (b +dec-un-bins+) (incf all (aref *dec-un-size-n* b)))
    (dotimes (b +dec-un-bins+)
      (setf (aref *dec-un-size-p* b)
            (max 1d-6 (/ (+ (aref *dec-un-size-n* b) (* 20d0 (aref *dec-un-size-prior* b))) all)))))
  nil)

(defun dec-un-align ()
  "what each order's objects are aligned to: the power of two that the first data of the cut's units have and the
   others have not, and what having it weighs"
  (dotimes (o *dec-un-orders*)
    (let ((base (aref *dec-un-order-at* o)) (end (aref *dec-un-order-at* (1+ o))) (most 3d0))
      (declare (type (unsigned-byte 32) base end) (type double-float most))
      (setf (aref *dec-un-order-align* o) 0)
      (loop for a of-type (unsigned-byte 8) from 1 to 8
            do (let ((hits 0) (units 0) (have 0) (f 1) (mask (1- (ash 1 a))))
                 (declare (type (unsigned-byte 32) hits units have f mask))
                 (loop for k of-type (unsigned-byte 32) from base below end
                       do (when (= (logand (dec-unn-addr (aref *dec-un-in-order* k)) mask) 0) (incf have)))
                 (loop
                   (when (> f (df-count)) (return))
                   (let ((k (dec-un-split o (1- f))) (last (aref *dec-un-last* f)))
                     (declare (type (unsigned-byte 32) k last))
                     (when (< k (dec-un-split o last))
                       (incf units)
                       (when (= (logand (dec-unn-addr (aref *dec-un-in-order* k)) mask) 0) (incf hits)))
                     (setq f (1+ last))))
                 (let* ((rate (/ (+ (float have 1d0) 1d0) (+ (float (- end base) 1d0) 2d0)))
                        (p (min 0.995d0 (/ (+ (float hits 1d0) (* 4d0 rate)) (+ (float units 1d0) 4d0))))
                        (hit (log (/ p rate))) (miss (log (/ (- 1d0 p) (- 1d0 rate))))
                        (gain (+ (* hit (float hits 1d0)) (* miss (float (- units hits) 1d0)))))
                   (declare (type double-float rate p hit miss gain))
                   (when (and (> p rate) (> gain most))
                     (setq most gain)
                     (setf (aref *dec-un-order-align* o) a (aref *dec-un-align-hit* o) hit
                           (aref *dec-un-align-miss* o) miss)))))))
  nil)

;;; ---- the pass ----------------------------------------------------------------------------------------------------

(defun dec-un-prepare ()
  "what does not depend on a cut, and the probabilities of the table"
  (dec-un-nodes)
  (dec-un-order-segments)
  (dec-un-split-orders)
  (dec-un-places)
  (dec-un-count-uses)
  (dec-un-text)
  (dotimes (k 58) (setf (aref *dec-un-num* k) 0d0 (aref *dec-un-den* k) 0d0))
  (dotimes (b +dec-un-bins+) (setf (aref *dec-un-size-n* b) 0d0))
  (dotimes (o +dec-un-orders+) (setf (aref *dec-un-order-align* o) 0))
  (dec-un-estimate)
  nil)

(defun dec-un-unit-data (u)
  "the ranges of data of unit U (*DEC-UN-DATA*, DUD-); DU-DATA-LO and -HI its written data, else its constants, else
   its zeros, and DU-FLAGS the flags of that segment"
  (declare (type (unsigned-byte 32) u))
  (let ((last 0) (rank 9))
    (declare (type (unsigned-byte 32) last rank))
    (setf (aref *dec-un-data* u) 0)
    (dotimes (o *dec-un-orders*)
      (let ((k (dec-un-split o (1- (du-first u)))) (end (dec-un-split o (du-last u)))
            (top (aref *dec-un-order-at* (1+ o))))
        (declare (type (unsigned-byte 32) k end top))
        (loop
          (when (>= k end) (return))
          ;; the data of one segment from K on
          (let* ((v (aref *dec-un-in-order* k)) (g (dec-unn-segment v)) (x (dud-alloc))
                 (lo (if (or (= k (aref *dec-un-order-at* o)) (/= (dec-unn-segment (aref *dec-un-in-order* (1- k))) g))
                         (dg-addr g)
                         (dec-unn-addr v)))
                 (class (aref *dec-un-order-class* o)) (r (case class (0 1) (1 0) (otherwise 2))))
            (declare (type (unsigned-byte 32) v g x r) (type (unsigned-byte 64) lo) (type (unsigned-byte 8) class))
            (loop (when (or (>= k end) (/= (dec-unn-segment (aref *dec-un-in-order* k)) g)) (return)) (incf k))
            (when (= x 0) (return))
            (setf (dud-unit x) u (dud-segment x) g (dud-next x) 0 (dud-lo x) lo
                  (dud-hi x) (if (and (< k top) (= (dec-unn-segment (aref *dec-un-in-order* k)) g))
                                 (dec-unn-addr (aref *dec-un-in-order* k))
                                 (wrap 64 (+ (dg-addr g) (dg-size g)))))
            (if (= last 0) (setf (aref *dec-un-data* u) x) (setf (dud-next last) x))
            (setq last x)
            (when (< r rank)
              (setq rank r)
              (setf (du-data-lo u) lo (du-data-hi u) (dud-hi x) (du-flags u) (dg-flags g))))))))
  nil)

(defun dec-un-write ()
  "the units of the best cut into the tables -> how many, 0: there are too many"
  (let ((f 1) (n (df-count)))
    (declare (type (unsigned-byte 32) f n))
    (du-reset) (dud-reset)
    (loop for g of-type (unsigned-byte 32) from 1 to n
          do (setf (df-unit g) 0)
             (unless (logtest (df-flags g) +dec-func-named+) ; a symbol table knows better
               (setf (df-flags g) (logand (df-flags g) (logxor #xFFFFFFFF +dec-func-static+)))))
    (loop
      (when (> f n) (return))
      (let ((u (du-alloc)) (last (aref *dec-un-last* f)))
        (declare (type (unsigned-byte 32) u last))
        (when (= u 0) (return))
        (setf (du-first u) f (du-last u) last (du-name u) 0 (du-data-lo u) 0 (du-data-hi u) 0 (du-flags u) 0
              (du-score u) (if (= f 1) 1000 (min 1000 (floor (+ 0.5d0 (* 1000d0 (aref *dec-un-post* (1- f))))))))
        (loop for g of-type (unsigned-byte 32) from f to last do (setf (df-unit g) u))
        (dec-un-unit-data u)
        (setq f (1+ last))))
    (if (du-overflow-p)
        (progn
          (loop for g of-type (unsigned-byte 32) from 1 to n do (setf (df-unit g) 0))
          (du-reset) (dud-reset)
          0)
        (progn
          (loop for v of-type (unsigned-byte 32) from 1 to (dec-unn-count)
                do (when (= (dec-unn-class v) 3)
                     (let ((g (dec-unn-place v)) (all t))
                       (declare (type (unsigned-byte 32) g))
                       (dotimes (k (dec-unn-n v))
                         (when (/= (df-unit (aref *dec-un-user* (+ (dec-unn-at v) k))) (df-unit g))
                           (setq all nil)
                           (return)))
                       (when (and all (not (logtest (df-flags g) +dec-func-named+)))
                         (setf (df-flags g) (logior (df-flags g) +dec-func-static+))))))
          (du-count)))))

(defun dec-un-blocks ()
  "a first cut, into units of the same size: what it counts says how much of each class is shared, before any cut is
   known"
  (let ((n (df-count)))
    (declare (type (unsigned-byte 32) n))
    (loop for f of-type (unsigned-byte 32) from 1 to n
          do (let ((i (1+ (* +dec-un-block+ (floor (1- f) +dec-un-block+)))))
               (declare (type (unsigned-byte 32) i))
               (setf (aref *dec-un-first* f) i (aref *dec-un-last* f) (min n (+ i +dec-un-block+ -1))
                     (aref *dec-un-post* f) 0d0))))
  nil)

(defun dec-units ()
  "the program's translation units (DU-, DF-UNIT, *DEC-UN-DATA*), from functions sorted by address, calls and uses of
   data -> how many; 0: none, or too many for the table"
  (du-reset) (dud-reset)
  (if (= (df-count) 0)
      0
      (progn
        (dec-un-prepare)
        (dec-un-blocks)
        (dotimes (round +dec-un-rounds+)
          (dec-un-count)
          (when (= round 0) ; no boundary of that cut is a true one: the padding waits
            (loop for k of-type (unsigned-byte 32) from +dec-un-loose+ to +dec-un-zero-in+
                  do (setf (aref *dec-un-num* k) 0d0 (aref *dec-un-den* k) 0d0)))
          (dec-un-estimate)
          (when (> round 0) (dec-un-align))
          (dec-un-cuts)
          (dec-un-items)
          (dec-un-backward (dec-un-forward 0))
          (dec-un-trace))
        (dec-un-write))))

(defun dec-unit-of-data (addr)
  "the unit whose data ADDR is in, 0: none known"
  (declare (type (unsigned-byte 64) addr))
  (let ((u 0))
    (declare (type (unsigned-byte 32) u))
    (loop for x of-type (unsigned-byte 32) from 1 to (dud-count)
          do (when (and (>= addr (dud-lo x)) (< addr (dud-hi x))) (setq u (dud-unit x)) (return)))
    u))

;;; ---- programs whose units are known ------------------------------------------------------------------------------

(defun dec-units-measure (true)
  "the boundaries DEC-UNITS found against TRUE, 1 for each function that is the first of its unit -> F1 of 1000, and
   *DEC-UN-PRECISION* and *DEC-UN-RECALL*. The first function's is none"
  (declare (type (simple-array (unsigned-byte 8) (65536)) true))
  (let ((both 0) (found 0) (are 0))
    (declare (type (unsigned-byte 32) both found are))
    (loop for f of-type (unsigned-byte 32) from 2 to (df-count)
          do (when (= (aref true f) 1) (incf are))
             (when (/= (df-unit f) (df-unit (1- f)))
               (incf found)
               (when (= (aref true f) 1) (incf both))))
    (setq *dec-un-precision* (if (= found 0) 1000 (floor (* 1000 both) found))
          *dec-un-recall* (if (= are 0) 1000 (floor (* 1000 both) are)))
    (if (= (+ found are) 0) 1000 (floor (* 2000 both) (+ found are)))))

(defun dec-units-fit (true first last)
  "the table from programs whose units are known: called for each of them when its functions, calls and uses are in the
   tables, with TRUE as DEC-UNITS-MEASURE's. FIRST 1: forget the programs before; LAST 1: write the table"
  (declare (type (simple-array (unsigned-byte 8) (65536)) true) (type (unsigned-byte 8) first last))
  (when (= first 1)
    (dotimes (k 28) (setf (aref *dec-un-fit-num* k) 0d0 (aref *dec-un-fit-den* k) 0d0))
    (dotimes (b +dec-un-bins+) (setf (aref *dec-un-fit-size* b) 0d0))
    (dotimes (g 16) (setf (aref *dec-un-fit-temper* g) 0d0)))
  (when (> (df-count) 0)
    (let ((n (df-count)) (data (aref *dec-un-temper* 0)) (calls (aref *dec-un-temper* 1)) (f 1))
      (declare (type (unsigned-byte 32) n f) (type double-float data calls))
      (dec-un-prepare)
      (loop
        (when (> f n) (return))
        (let ((l f))
          (declare (type (unsigned-byte 32) l))
          (loop (when (or (= l n) (= (aref true (1+ l)) 1) (= (- l f) (1- +dec-un-longest+))) (return)) (incf l))
          (loop for g of-type (unsigned-byte 32) from f to l
                do (setf (aref *dec-un-first* g) f (aref *dec-un-last* g) l (aref *dec-un-post* g) 0d0))
          (setf (aref *dec-un-post* l) 1d0)
          (incf (aref *dec-un-size-n* (dec-un-bin (1+ (- l f)))))
          (setq f (1+ l))))
      ;; which nodes are private is not known from the units alone: a few rounds
      (dotimes (round +dec-un-rounds+) (dec-un-count) (dec-un-estimate))
      (dec-un-align)
      (dec-un-cuts)
      (dotimes (g 16)
        (setf (aref *dec-un-temper* 0) (* 0.125d0 (float (ash 1 (logand g 3)) 1d0))
              (aref *dec-un-temper* 1) (* 0.125d0 (float (ash 1 (ash g -2)) 1d0)))
        (dec-un-items)
        (let ((all (dec-un-forward 1)))
          (declare (type double-float all))
          (incf (aref *dec-un-fit-temper* g) (- *dec-un-true-weight* all))))
      (setf (aref *dec-un-temper* 0) data (aref *dec-un-temper* 1) calls)
      (dotimes (k 58)
        (let ((m (dec-un-mean-of k)))
          (declare (type (unsigned-byte 32) m))
          (incf (aref *dec-un-fit-num* m) (aref *dec-un-num* k))
          (incf (aref *dec-un-fit-den* m) (aref *dec-un-den* k))))
      (dotimes (b +dec-un-bins+) (incf (aref *dec-un-fit-size* b) (aref *dec-un-size-n* b)))))
  (when (= last 1)
    (let ((units 0d0) (best 0))
      (declare (type double-float units) (type (unsigned-byte 32) best))
      (dotimes (k 28) ; one observation's worth of the old table, so that no probability is 0 or 1
        (setf (aref *dec-un-prior* k)
              (/ (+ (aref *dec-un-fit-num* k) (aref *dec-un-prior* k)) (+ (aref *dec-un-fit-den* k) 1d0))))
      (dotimes (b +dec-un-bins+) (incf units (aref *dec-un-fit-size* b)))
      (dotimes (b +dec-un-bins+)
        (setf (aref *dec-un-size-prior* b)
              (/ (+ (aref *dec-un-fit-size* b) (aref *dec-un-size-prior* b)) (+ units 1d0))))
      (loop for g of-type (unsigned-byte 32) from 1 below 16
            do (when (> (aref *dec-un-fit-temper* g) (aref *dec-un-fit-temper* best)) (setq best g)))
      (setf (aref *dec-un-temper* 0) (* 0.125d0 (float (ash 1 (logand best 3)) 1d0))
            (aref *dec-un-temper* 1) (* 0.125d0 (float (ash 1 (ash best -2)) 1d0)))))
  nil)
