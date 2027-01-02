;;;; units.lisp - translation units found again in programs that a small linker of the test lays out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core.dec)

(declaim (type (unsigned-byte 32) *rng*) (type (simple-array (unsigned-byte 8) (65536)) *true*)
         (type (simple-array (unsigned-byte 32) (4096)) *unit-of* *firsts* *all* *pool* *pool-of*))
(defparameter *rng* 1)
(defparameter *true* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *unit-of* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *firsts* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *all* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) "the shared functions")
(defparameter *pool* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
  "the shared data's addresses")
(defparameter *pool-of* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
  "the first function of its unit")

(defun rnd (n)
  "0 to N-1, the same each time"
  (setq *rng* (wrap 32 (+ (* *rng* 1664525) 1013904223)))
  (floor (* n (ash *rng* -8)) (ash 1 24)))

(defun use (f addr)
  (let ((r (dr-alloc))) (setf (dr-from r) f (dr-addr r) addr (dr-size r) 4 (dr-write r) 0)))
(defun up (x a) (* a (ceiling x a)))

;; PAD: objects at 16 and functions and data at 4, else the same for both, 16 and 4: no start tells anything. DATA:
;; uses of data. CALLS: calls. One datum or function in three is shared, and half of the uses from outside are from
;; near functions
(defun outside (f n)
  "a function of the N, as often as not one near F"
  (if (= 0 (rnd 2)) (1+ (rnd n)) (max 1 (min n (- (+ f (rnd 41)) 20)))))

(defun make-program (seed units pad data calls)
  (setq *rng* seed)
  (dec-begin-program) (dg-reset)
  (dotimes (i 65536) (setf (aref *true* i) 0))
  (let ((text #x80001000) (const #x80100000) (written #x80200000) (zero #x80300000) (shared 0) (pool 0) (n 0))
    (dec-image-add #x80000000 #x100000 0 +dec-seg-exec+ 0)
    (dec-image-add const #x100000 0 0 0)
    (dec-image-add written #x100000 0 +dec-seg-write+ 0)
    (dec-image-add zero #x100000 0 (logior +dec-seg-write+ +dec-seg-zero+) 0)
    (dotimes (u units)
      (let ((many (1+ (floor (* (1+ (rnd 24)) (1+ (rnd 24))) 24))))
        (setf (aref *firsts* u) (1+ n) (aref *true* (1+ n)) 1)
        (setq text (up text 16))
        (dotimes (k many)
          (let ((f (df-alloc)) (size (* 4 (+ 3 (rnd 60)))))
            (unless pad (setq text (up text 16)))
            (setf (df-addr f) text (df-size f) size (df-flags f) 0 (aref *unit-of* f) u)
            (incf n) (incf text size)
            (when (= 0 (rnd 3)) (setf (aref *all* shared) f) (incf shared))))))
    (setf (aref *firsts* units) (1+ n))
    (dotimes (u units)
      (let* ((first (aref *firsts* u)) (many (- (aref *firsts* (1+ u)) first)))
        (when data
          (when pad (setq const (up const 16) written (up written 16) zero (up zero 16)))
          ;; the strings in the functions' order, then the floats and the tables of jumps
          (dotimes (pass 2)
            (dotimes (k many)
              (dotimes (x (rnd 3)) (use (+ first k) const) (incf const (* 4 (1+ (rnd 6)))))))
          (dotimes (section 2)
            (dotimes (x (rnd (+ 2 many)))
              (let ((addr (if (= section 0) written zero)))
                (if (= section 0) (incf written (* 4 (1+ (rnd 8)))) (incf zero (* 4 (1+ (rnd 20)))))
                (dotimes (k (1+ (rnd 3))) (use (+ first (rnd many)) addr))
                (when (= 0 (rnd 3)) (setf (aref *pool* pool) addr (aref *pool-of* pool) first) (incf pool))))))))
    (when data (dotimes (k (* 3 pool)) (let ((x (rnd pool))) (use (outside (aref *pool-of* x) n) (aref *pool* x)))))
    (when calls
      (loop for f from 1 to n
            do (let ((first (aref *firsts* (aref *unit-of* f))))
                 (dotimes (k (rnd 5))
                   (let ((c (dc-alloc)))
                     (setf (dc-from c) f (dc-pc c) 0
                           (dc-to c) (if (and (> f first) (= 0 (rnd 2)))
                                         (+ first (rnd (- f first)))
                                         (aref *all* (if (= 0 (rnd 2)) (rnd shared) (floor (* f shared) (1+ n)))))))))))
    n))

(defun run-one (what seed units pad data calls)
  (let* ((n (make-program seed units pad data calls)) (found (dec-units)) (f1 (dec-units-measure *true*)))
    (format t "~A seed ~D: ~D functions, ~D units, found ~D; precision ~D recall ~D F1 ~D~%"
            what seed n units found *dec-un-precision* *dec-un-recall* f1)
    f1))

(defun run-all ()
  (loop for (what pad data calls) in '(("all" t t t) ("no padding" nil t t) ("no data" t nil t)
                                       ("padding only" t nil nil)
                                       ("calls only" nil nil t) ("nothing" nil nil nil))
        do (let ((sum 0))
             (loop for seed in '(1 2) do (incf sum (run-one what seed 20 pad data calls)))
             (format t "~A: mean F1 ~D~%" what (floor sum 2)))))
(run-all)

;; what is the units', how sure the cut is, and the sum over all cuts from both ends
(defun test-score ()
  (make-program 5 12 t t t)
  (dec-units)
  (let ((sure 0) (right 0) (owned 0) (statics 0))
    (loop for u from 1 to (du-count)
          do (incf sure (du-score u)) (incf right (* 1000 (aref *true* (du-first u)))))
    (loop for r from 1 to (dr-count)
          do (when (/= (dec-unit-of-data (dr-addr r)) 0) (incf owned)))
    (loop for f from 1 to (df-count) do (when (logtest (df-flags f) +dec-func-static+) (incf statics)))
    (format t "~D units: the mean score ~D, right ~D; ~D of ~D uses are of data with a unit; ~D static functions~%"
            (du-count) (floor sure (du-count)) (floor right (du-count)) owned (dr-count) statics)
    (format t "the two sums agree: ~A~%" (< (abs (- (aref *dec-un-fwd* (df-count)) (aref *dec-un-bwd* 0))) 1d-6))))
(test-score)

;; the table fitted from three programs, and three others read with it
(defun test-fit ()
  (loop for seed from 11 to 13
        do (make-program seed 20 nil t t)
           (dec-units-fit *true* (if (= seed 11) 1 0) (if (= seed 13) 1 0)))
  (format t "shares ~,2F ~,2F; private data ~,2F ~,2F ~,2F, functions ~,2F~%"
          (aref *dec-un-temper* 0) (aref *dec-un-temper* 1)
          (aref *dec-un-prior* 0) (aref *dec-un-prior* 6) (aref *dec-un-prior* 12) (aref *dec-un-prior* 18))
  (let ((sum 0))
    (loop for seed in '(1 2) do (incf sum (run-one "fitted, no padding" seed 20 nil t t)))
    (format t "fitted, no padding: mean F1 ~D~%" (floor sum 2))))
(test-fit)

;; the least programs: none, one function, two in different segments of code
(defun test-small ()
  (dec-begin-program) (dg-reset)
  (format t "no function: ~D units;" (dec-units))
  (dec-image-add #x1000 #x100 0 +dec-seg-exec+ 0)
  (dec-image-add #x1100 #x100 0 +dec-seg-exec+ 0)
  (dotimes (k 2)
    (let ((f (df-alloc))) (setf (df-addr f) (+ #x10F0 (* 16 k)) (df-size f) 16 (df-flags f) 0))
    (format t " ~D: ~D;" (1+ k) (dec-units)))
  (format t " the score of a segment's start ~D~%" (du-score 2)))
(test-small)
