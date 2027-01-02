;;;; namefit.lisp - the weights of the decompiler's names, fitted to functions whose names are known.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The weights of names.lisp are those that make the true names of examples likely. The likelihood of a whole
;;;; function's names has a sum over all assignments, so each name's is taken given its neighbours' true ones, which
;;;; needs a sum over its own labels only: the pseudo-likelihood of [BESAG75], convex in the weights. Its gradient
;;;; goes to core's AdamW (src/core/adamw.lisp), 64 weights at a time through one state, each with its own moments.
;;;;
;;;; A weight exists for a key that the true names of a training example have, and for no other: what was never seen
;;;; is 0.
;;;;
;;;; (DEC-NAMEFIT-BEGIN two pairs)   no examples, labels or weights. TWO 1: with modifiers; PAIRS 0: the unary factors
;;;;                                 only, to compare with
;;;; (DEC-NAMEFIT-FUNC f split)      the variables of F, the function at hand, with their true names in DX-NAME, are
;;;;                                 examples: SPLIT 1 to fit, 2 to calibrate, 3 to measure
;;;; (DEC-NAMEFIT-PROGRAM split)     so are the functions (but the library's, which are known) and the fields
;;;; (DEC-NAMEFIT-FIT steps lr wd)   the weights, as AdamW leaves them -> the loss, in nats a name, before the last step
;;;; (DEC-NAMEFIT-STORE)             the weights, rounded, in the table that DEC-NAMES reads -> how many
;;;; (DEC-NAMEFIT-CALIBRATE)         the temperature that makes the scores of split 2 true -> it
;;;; (DEC-NAMEFIT-MEASURE split)     *DEC-NF-EXACT*, -F1*, -ECE* of 1000
;;;; (DEC-NAMEFIT-SAVE)              the file of DEC-NAMES-LOAD in *DEC-NM-FILE* -> its bytes
;;;;
;;;; * [BESAG75] J. Besag, "Statistical Analysis of Non-Lattice Data", The Statistician 24(3), 1975,
;;;;   https://doi.org/10.2307/2987782
;;;; * [GUO17] C. Guo, G. Pleiss, Y. Sun, K. Weinberger, "On Calibration of Modern Neural Networks", ICML 2017,
;;;;   https://arxiv.org/abs/1706.04599: one temperature, and the calibration error in ten bins
;;;;
;;;; More examples than the tables hold are fitted in turns: DEC-NAMEFIT-NEXT empties the examples and keeps the weights
;;;; and their moments.

(in-package :core.dec)

(defconstant +dec-nf-cands+ 16)     ; the labels that compete for an example's name

(define-soa (dec-nf-weight :conc-name nw-) 65535
  (key (unsigned-byte 32)) (w double-float) (g double-float) (m double-float) (v double-float))
;; a label that competes for an example: its weights, N cells of NA- from FIRST. An example's own label is its first
(define-soa (dec-nf-cand :conc-name nc-) 262143 (first (unsigned-byte 32)) (n (unsigned-byte 16)))
(define-soa (dec-nf-active :conc-name na-) 1048575 (weight (unsigned-byte 32)))
(define-soa (dec-nf-example :conc-name ne-) 32767 (first (unsigned-byte 32)) (n (unsigned-byte 8)))

(declaim (type (simple-array (unsigned-byte 32) (131072)) *dec-nf-find*)
         (type (simple-array (unsigned-byte 8) (1024)) *dec-nf-seen*)
         (type core::adamw-state *dec-nf-state*) (type double-float *dec-nf-beta1* *dec-nf-beta2*)
         (type (unsigned-byte 8) *dec-nf-pairs*) (type (unsigned-byte 32) *dec-nf-step*)
         (type (unsigned-byte 32) *dec-nf-exact* *dec-nf-f1* *dec-nf-ece* *dec-nf-names*))
(defparameter *dec-nf-find* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0)
  "by key: NW-, 0 free")
(defparameter *dec-nf-seen* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: the label is the name of a training example")
(defvar *dec-nf-state* (core::make-adamw-state))
(defparameter *dec-nf-beta1* 1d0 "the powers of AdamW's betas at the step")
(defparameter *dec-nf-beta2* 1d0)
(defparameter *dec-nf-pairs* 1)
(defparameter *dec-nf-step* 0)
(defparameter *dec-nf-exact* 0 "of 1000 names, those that are right as a whole")
(defparameter *dec-nf-f1* 0 "the F1 of their tokens, of 1000")
(defparameter *dec-nf-ece* 0 "the expected calibration error of the scores [GUO17], of 1000")
(defparameter *dec-nf-names* 0 "how many names were measured")

;;; ---- examples ----------------------------------------------------------------------------------------------------

(defun dec-namefit-next ()
  "no examples; the weights stay"
  (dec-nm-reset) (nc-reset) (na-reset) (ne-reset)
  nil)

(defun dec-namefit-begin (two pairs)
  (declare (type (unsigned-byte 8) two pairs))
  (dec-namefit-next)
  (nw-reset)
  (dec-nm-no-weights)
  (dec-nm-no-labels)
  (dotimes (i 131072) (setf (aref *dec-nf-find* i) 0))
  (dotimes (i 1024) (setf (aref *dec-nf-seen* i) 0))
  (setq *dec-nm-two* two *dec-nm-temperature* 256 *dec-nf-pairs* pairs *dec-nf-step* 0
        *dec-nf-beta1* 1d0 *dec-nf-beta2* 1d0)
  nil)

(defun dec-namefit-func (f split)
  (declare (type (unsigned-byte 32) f split))
  (dec-nm-facts)
  (dec-nm-build-func f split)
  nil)

(defun dec-namefit-program (split)
  (declare (type (unsigned-byte 32) split))
  (let ((lo 1))
    (declare (type (unsigned-byte 32) lo))
    (loop (when (> lo (df-count)) (return))
          (dec-nm-build-funcs lo (min (df-count) (+ lo (1- +dec-nm-window+))) split)
          (setq lo (+ lo +dec-nm-window+))))
  (loop for ty of-type (unsigned-byte 32) from 1 to (dt-count)
        do (when (dec-nm-record-p ty) (dec-nm-build-struct ty split)))
  nil)

(defmacro dec-nf-example-p (n split)
  "does node N have a true name, to be found, in SPLIT?"
  `(and (= (nn-split ,n) ,split) (= (nn-known ,n) 0) (= (nn-named ,n) 1)))

;;; ---- the weights that an example meets ---------------------------------------------------------------------------

(defun dec-nf-weight (key add)
  "the weight of KEY, 0: it has none, and ADD is 0 or the table is full"
  (declare (type (unsigned-byte 32) key add))
  (let ((slot (logand key 131071)))
    (declare (type (unsigned-byte 32) slot))
    (loop
      (let ((w (aref *dec-nf-find* slot)))
        (declare (type (unsigned-byte 32) w))
        (when (= w 0)
          (when (= add 1)
            (setq w (nw-alloc))
            (when (/= w 0)
              (setf (nw-key w) key (nw-w w) 0d0 (nw-g w) 0d0 (nw-m w) 0d0 (nw-v w) 0d0 (aref *dec-nf-find* slot) w)))
          (return w))
        (when (= (nw-key w) key) (return w))
        (setq slot (logand (1+ slot) 131071))))))

(defmacro dec-nf-each-key ((key n hash) &body body)
  "BODY for the KEY of each weight in the score of the token with HASH at node N, its neighbours being their true ones"
  `(let ((,key 0) (fa (* ,n +dec-nm-feats+)) (ha (* ,n +dec-nm-hints+)) (e (nn-edges ,n)))
     (declare (type (unsigned-byte 32) ,key fa ha e))
     (dotimes (i (nn-nfeats ,n))
       (setq ,key (dec-nm-mix (aref *dec-nm-feat* (+ fa i)) ,hash))
       ,@body)
     (dotimes (i (nn-nhints ,n))
       (when (= (aref *dec-nm-hint* (+ ha i)) ,hash)
         (setq ,key (aref *dec-nm-hint-rel* (+ ha i)))
         ,@body))
     (when (= *dec-nf-pairs* 1)
       (loop
         (when (= e 0) (return))
         (let* ((first (= (nx-a e) ,n)) (o (if first (nx-b e) (nx-a e))))
           (declare (type (unsigned-byte 32) o))
           (when (= (nn-named o) 1)
             (setq ,key (if first
                            (dec-nm-key-pair (nx-rel e) (nx-sym e) ,hash (nn-hash o))
                            (dec-nm-key-pair (nx-rel e) (nx-sym e) (nn-hash o) ,hash)))
             ,@body
             (when (and (/= ,hash 0) (= (nn-hash o) ,hash))
               (setq ,key (dec-nm-key-same (nx-rel e)))
               ,@body))
           (setq e (if first (nx-next-a e) (nx-next-b e))))))))

(defun dec-nf-meets (n hash)
  "how many weights the score of the token with HASH has at node N"
  (declare (type (unsigned-byte 32) n hash))
  (let ((c 0))
    (declare (type (unsigned-byte 32) c))
    (dec-nf-each-key (key n hash) (when (/= (dec-nf-weight key 0) 0) (incf c)))
    c))

(defun dec-nf-compete (n hash)
  "the token with HASH competes at node N: its weights, listed"
  (declare (type (unsigned-byte 32) n hash))
  (let ((c (nc-alloc)))
    (declare (type (unsigned-byte 32) c))
    (when (/= c 0)
      (setf (nc-first c) (1+ (na-count)) (nc-n c) 0)
      (dec-nf-each-key (key n hash)
        (let ((w (dec-nf-weight key 0)))
          (declare (type (unsigned-byte 32) w))
          (when (/= w 0)
            (let ((a (na-alloc)))
              (declare (type (unsigned-byte 32) a))
              (when (/= a 0) (setf (na-weight a) w) (incf (nc-n c))))))))
    c))

(defun dec-nf-gather ()
  "the weights of the true names of split 1, then for each of these its rivals: the labels that meet most weights there"
  (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
        do (when (dec-nf-example-p n 1)
             (setf (aref *dec-nf-seen* (dec-nm-label-of (nn-hash n))) 1)
             (let ((hash (nn-hash n)))
               (declare (type (unsigned-byte 32) hash))
               (dec-nf-each-key (key n hash) (dec-nf-weight key 1)))))
  (nc-reset) (na-reset) (ne-reset)
  (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
        do (when (dec-nf-example-p n 1)
             (let ((rival (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
                   (met (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
                   (c 0) (x (ne-alloc)))
               (declare (type (simple-array (unsigned-byte 32) (16)) rival met) (type (unsigned-byte 32) c x))
               (dotimes (l *dec-nm-nlabels*)
                 (let ((h (if (= l 0) 0 (aref *dec-nm-label-hash* l))))
                   (declare (type (unsigned-byte 32) h))
                   (when (and (/= h (nn-hash n)) (or (= l 0) (= (aref *dec-nf-seen* l) 1)))
                     (let ((s (dec-nf-meets n h)) (k c))
                       (declare (type (unsigned-byte 32) s k))
                       (when (or (< c (1- +dec-nf-cands+)) (> s (aref met (1- c))))
                         (if (< c (1- +dec-nf-cands+)) (incf c) (decf k))
                         (loop (when (or (= k 0) (<= s (aref met (1- k)))) (return))
                               (setf (aref met k) (aref met (1- k)) (aref rival k) (aref rival (1- k)))
                               (decf k))
                         (setf (aref met k) s (aref rival k) h))))))
               (when (/= x 0)
                 (let ((first (dec-nf-compete n (nn-hash n))) (got 0))
                   (declare (type (unsigned-byte 32) first got))
                   (when (/= first 0)
                     (setq got 1)
                     (dotimes (k c)
                       (if (/= (dec-nf-compete n (aref rival k)) 0) (incf got) (return))))
                   (setf (ne-first x) first (ne-n x) got))))))
  nil)

;;; ---- the gradient and the step -----------------------------------------------------------------------------------

(defun dec-nf-loss ()
  "the mean of -log p of the true names, and its gradient in NW-G"
  (let ((loss 0d0) (scale (if (= (ne-count) 0) 0d0 (/ 1d0 (float (ne-count) 1d0))))
        (score (make-array 16 :element-type 'double-float :initial-element 0d0)))
    (declare (type double-float loss scale) (type (simple-array double-float (16)) score))
    (loop for w of-type (unsigned-byte 32) from 1 to (nw-count) do (setf (nw-g w) 0d0))
    (loop for x of-type (unsigned-byte 32) from 1 to (ne-count)
          do (when (and (/= (ne-first x) 0) (> (ne-n x) 0))
               (let ((c (ne-first x)) (top -1d300) (sum 0d0))
                 (declare (type (unsigned-byte 32) c) (type double-float top sum))
                 (dotimes (k (ne-n x))
                   (let ((s 0d0) (a (nc-first (+ c k))))
                     (declare (type double-float s) (type (unsigned-byte 32) a))
                     (dotimes (i (nc-n (+ c k))) (setq s (+ s (nw-w (na-weight (+ a i))))))
                     (setf (aref score k) s)
                     (when (> s top) (setq top s))))
                 (dotimes (k (ne-n x))
                   (setf (aref score k) (exp (- (aref score k) top)))
                   (setq sum (+ sum (aref score k))))
                 (setq loss (+ loss (- (log (/ (max (aref score 0) 1d-300) sum)))))
                 (dotimes (k (ne-n x))
                   (let ((g (* scale (- (/ (aref score k) sum) (if (= k 0) 1d0 0d0)))) (a (nc-first (+ c k))))
                     (declare (type double-float g) (type (unsigned-byte 32) a))
                     (dotimes (i (nc-n (+ c k)))
                       (let ((w (na-weight (+ a i))))
                         (declare (type (unsigned-byte 32) w))
                         (setf (nw-g w) (+ (nw-g w) g)))))))))
    (* loss scale)))

(defun dec-nf-update (lr)
  "a step of AdamW on every weight"
  (declare (type double-float lr))
  (let* ((st *dec-nf-state*) (p (core::aw-params st)) (g (core::aw-grad st)) (m (core::aw-m st))
         (v (core::aw-v st)) (at 1))
    (declare (type core::adamw-state st) (type (simple-array double-float (64)) p g m v) (type (unsigned-byte 32) at))
    (loop
      (when (> at (nw-count)) (return))
      (let ((n (min 64 (- (1+ (nw-count)) at))))
        (declare (type (unsigned-byte 32) n))
        (setf (core::aw-dim st) n (core::aw-step st) *dec-nf-step*
              (core::aw-beta1-pow st) *dec-nf-beta1* (core::aw-beta2-pow st) *dec-nf-beta2*)
        (dotimes (i n)
          (let ((w (+ at i)))
            (declare (type (unsigned-byte 32) w))
            (setf (aref p i) (nw-w w) (aref g i) (nw-g w) (aref m i) (nw-m w) (aref v i) (nw-v w))))
        (core::adamw-rt-step st lr)
        (dotimes (i n)
          (let ((w (+ at i)))
            (declare (type (unsigned-byte 32) w))
            (setf (nw-w w) (aref p i) (nw-m w) (aref m i) (nw-v w) (aref v i))))
        (setq at (+ at n))))
    (setq *dec-nf-beta1* (* *dec-nf-beta1* (core::aw-beta1 st)) *dec-nf-beta2* (* *dec-nf-beta2* (core::aw-beta2 st)))
    (incf *dec-nf-step*))
  nil)

(defun dec-namefit-fit (steps lr wd)
  (declare (type (unsigned-byte 32) steps) (type double-float lr wd))
  (let ((loss 0d0))
    (declare (type double-float loss))
    (dec-nf-gather)
    (core::adamw-rt-init *dec-nf-state* 64 lr 0.9d0 0.99d0 1d-8 wd 0d0)
    (dotimes (i steps)
      (setq loss (dec-nf-loss))
      (dec-nf-update (core::adamw-rt-lr-schedule lr (* 0.1d0 lr) i steps core::+adamw-sched-cosine+)))
    loss))

(defun dec-namefit-store ()
  (dec-nm-no-weights)
  (loop for w of-type (unsigned-byte 32) from 1 to (nw-count)
        do (let* ((x (* (nw-w w) 16d0)) (n (floor (+ x 0.5d0))) (q (max -127 (min 127 n))))
             (declare (type double-float x) (type (signed-byte 32) n q))
             (when (/= q 0) (dec-nm-set-weight (nw-key w) q))))
  *dec-nm-nweights*)

;;; ---- calibration and measures ------------------------------------------------------------------------------------

(defun dec-namefit-calibrate ()
  ;; one number, and the loss has one minimum in it: each of a geometric row is tried
  (dec-nm-infer 2)
  (let ((best 256) (least 1d300) (temperature 64))
    (declare (type (unsigned-byte 32) best temperature) (type double-float least))
    (loop
      (when (> temperature 4096) (return))
      (let ((loss 0d0))
        (declare (type double-float loss))
        (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
              do (when (dec-nf-example-p n 2)
                   (let* ((l (dec-nm-label-of (nn-hash n)))
                          (p (if (and (= l 0) (/= (nn-hash n) 0)) 0 (dec-nm-share n l temperature))))
                     (declare (type (unsigned-byte 32) l p))
                     (setq loss (- loss (log (/ (float (max p 1) 1d0) 1000d0)))))))
        (when (< loss least) (setq least loss best temperature)))
      (setq temperature (+ temperature (ash temperature -3))))
    (setq *dec-nm-temperature* best)
    best))

(defun dec-namefit-measure (split)
  (declare (type (unsigned-byte 32) split))
  (dec-nm-infer split)
  (let ((names 0) (right 0) (hit 0) (given 0) (true 0)
        (bin-n (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
        (bin-right (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
        (bin-sure (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0)) (off 0))
    (declare (type (unsigned-byte 32) names right hit given true off)
             (type (simple-array (unsigned-byte 32) (10)) bin-n bin-right bin-sure))
    (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
          do (when (and (dec-nf-example-p n split) (= (nn-mod n) 0))
               (let* ((two (= (nn-mod (1+ n)) 1)) (h (nn-hash n)) (m (if two (nn-hash (1+ n)) 0))
                      (gh (dec-nm-given n)) (gm (if two (dec-nm-given (1+ n)) 0)) (ok (and (= h gh) (= m gm)))
                      (sure (dec-nm-sure n)) (bin (min 9 (floor sure 100))))
                 (declare (type (unsigned-byte 32) h m gh gm sure bin))
                 (incf names)
                 (when ok (incf right) (incf (aref bin-right bin)))
                 (incf (aref bin-n bin))
                 (incf (aref bin-sure bin) sure)
                 (when (/= h 0) (incf true))
                 (when (/= m 0) (incf true))
                 (when (/= gh 0) (incf given) (when (or (= gh h) (= gh m)) (incf hit)))
                 (when (/= gm 0) (incf given) (when (or (= gm h) (= gm m)) (incf hit))))))
    (dotimes (i 10)
      (let ((a (* 1000 (aref bin-right i))) (b (aref bin-sure i)))
        (declare (type (unsigned-byte 32) a b))
        (incf off (if (> a b) (- a b) (- b a)))))
    (setq *dec-nf-names* names
          *dec-nf-exact* (if (= names 0) 0 (floor (* 1000 right) names))
          *dec-nf-f1* (if (= (+ given true) 0) 0 (floor (* 2000 hit) (+ given true)))
          *dec-nf-ece* (if (= names 0) 0 (floor off names))))
  nil)

(defun dec-nm-given (n)
  "the hash of the label that the inference gave node N"
  (declare (type (unsigned-byte 32) n))
  (let ((l (nn-label n))) (declare (type (unsigned-byte 32) l)) (if (= l 0) 0 (aref *dec-nm-label-hash* l))))

;;; ---- the file ----------------------------------------------------------------------------------------------------

(defun dec-nf-put (at n x)
  "the N low bytes of X at AT of the file -> the place after them"
  (declare (type (unsigned-byte 32) at n x))
  (dotimes (k n) (setf (aref *dec-nm-file* (+ at k)) (logand (ash x (- (* 8 k))) 255)))
  (+ at n))

(defun dec-namefit-save ()
  (let ((at 0))
    (declare (type (unsigned-byte 32) at))
    (setq at (dec-nf-put at 4 #x574E4458) at (dec-nf-put at 1 +dec-nm-file-version+) at (dec-nf-put at 1 *dec-nm-two*)
          at (dec-nf-put at 2 *dec-nm-temperature*) at (dec-nf-put at 2 *dec-nm-threshold*)
          at (dec-nf-put at 2 (1- *dec-nm-nlabels*)) at (dec-nf-put at 4 *dec-nm-nweights*))
    (dotimes (i *dec-nm-vocab-end*) (setq at (dec-nf-put at 1 (aref *dec-nm-vocab* i))))
    (dotimes (slot +dec-nm-cells+)
      (when (/= (aref *dec-nm-weights* slot) 0)
        (setq at (dec-nf-put at 3 slot) at (dec-nf-put at 2 (aref *dec-nm-weights* slot)))))
    at))
