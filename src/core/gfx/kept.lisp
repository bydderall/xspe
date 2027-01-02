;;;; kept.lisp - converted vertices and indices that stay in the upload space from frame to frame
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A draw's vertices and indices are converted into the upload space, and most of them are what the frame before converted.
;;;; A part of that space belongs to no frame here. What is made there is a reading of its guest range in the buffer cache
;;;; (pbufcache.lisp), and serves each draw that asks for the same reading until a page of the range is written.
;;;;
;;;; Three things make that right:
;;;;   1. the range's generation is taken BEFORE its bytes are read (PRESENT-WPG-ARM-AND-NOW), so a write that comes
;;;;      while they are converted is found by the next look;
;;;;   2. the reading's word (PRESENT-KEPT-VERTICES, PRESENT-KEPT-INDICES) has everything in it that the conversion
;;;;      depends on. What does not fit the word is not kept;
;;;;   3. a place that is given up, for its range was written or others need the room, is written again only when the frames
;;;;      in flight that may read it are done: PRESENT-KEPT-TURN counts them.
;;;;
;;;; A machine takes it by loading this file, and the one that answers for its written pages (flatwatch.lisp), after
;;;; pbufcache.lisp, and by saying yes to PRESENT-KEPT-WANTED. The presenter then opens the part with its upload space, and
;;;; counts the frames. Where it does not, or the host cannot tell what was written, all goes to the ring as before.

(in-package :present)

(defconstant +present-kept-places+ 16384)       ; the arrays' length: as many places as the cache may have entries
(defconstant +present-kept-in-place+ #xFFFFFFFE) ; an upload offset that is none: the caller makes the bytes in their place

(define-present-soa-struct present-kept pkp-
  (base 0 :type u32) (end 0 :type u32)  ; the part of the upload space, END 0: closed
  (next 0 :type u32)                    ; what is above it was never given
  (places 0 :type u32)
  (turn 0 :type u32)                    ; the frames that were begun
  (turns 1 :type u32)                   ; a frame that was begun so many turns ago is done
  (draining 0 :type u8) (since 0 :type u32)
  ;; places of 64 bytes twice CLASS times; those given up wait in the order in which they were
  (:arr head 32 (unsigned-byte 32)) (:arr tail 32 (unsigned-byte 32)) ; place + 1
  (:arr at 16384 (unsigned-byte 32))
  (:arr class 16384 (unsigned-byte 8))
  (:arr gone 16384 (unsigned-byte 32))  ; the turn in which it was given up
  (:arr follow 16384 (unsigned-byte 32))
  (:arr note 16384 (unsigned-byte 64))  ; the caller's, of what is there: an index range's largest and smallest
  (hits 0 :type u64) (hit-bytes 0 :type u64) (made 0 :type u64) (made-bytes 0 :type u64) (refused 0 :type u64)
  (drains 0 :type u64))

(declaim (type present-kept *present-kept*))
(defparameter *present-kept* (make-present-kept))

(defun present-kept-clear (k)
  "all places are free, and none is in use by a frame"
  (declare (type present-kept k))
  (dotimes (c 32) (setf (aref (pkp-head k) c) 0 (aref (pkp-tail k) c) 0))
  (setf (pkp-next k) (pkp-base k) (pkp-places k) 0 (pkp-draining k) 0)
  nil)

(defun present-kept-open (base end turns)
  "the upload space's [BASE, END) keeps what is made there; TURNS frames may be in flight -> 1. END 0 closes it -> 0"
  (declare (type u32 base end turns))
  (let ((k *present-kept*))
    (present-pbufcache-reset)
    (setf (pkp-base k) base (pkp-end k) end (pkp-turns k) turns)
    (present-kept-clear k)
    (when (<= end base)
      (setf (pkp-end k) 0)
      (return-from present-kept-open 0))
    ;; a frame of BLUS31197 asks for some 1,490 readings; the cache looks at four entries for each
    (present-pbufcache-open 4096 1)
    ;; (the part's end is the bound: when nothing fits any more it is cut anew, and nobody looks for the entry used least)
    (setf (pbc1-budget *present-pbufcache*) #xFFFFFFFFFFFFFFFF)
    1))

(defun present-kept-end () (pkp-end *present-kept*))

(defun present-kept-turn ()
  "a frame begins in the place of one that is done"
  (setf (pkp-turn *present-kept*) (wrap 32 (+ (pkp-turn *present-kept*) 1)))
  nil)

(defun present-kept-ripe-p (k turn)
  (declare (type present-kept k) (type u32 turn))
  (>= (wrap 32 (- (pkp-turn k) turn)) (pkp-turns k)))

(defun present-kept-take (k class)
  "the place of CLASS that was given up first, when no frame reads it any more -> place + 1, or 0"
  (declare (type present-kept k) (type u32 class))
  (let ((h (aref (pkp-head k) class)))
    (declare (type u32 h))
    (cond ((or (= h 0) (not (present-kept-ripe-p k (aref (pkp-gone k) (1- h))))) 0)
          (t (setf (aref (pkp-head k) class) (aref (pkp-follow k) (1- h)))
             (when (= (aref (pkp-head k) class) 0) (setf (aref (pkp-tail k) class) 0))
             h))))

;;; ---- the buffer cache's hooks: a handle is a place + 1 ----

(defun present-pbuf-supported-p () (if (= (pkp-end *present-kept*) 0) 0 1))

(defun present-pbuf-alloc (bytes)
  (declare (type u32 bytes))
  (let* ((k *present-kept*) (class (if (<= bytes 64) 0 (- (integer-length (1- bytes)) 6)))
         (size (ash (the u64 64) class)))
    (declare (type u32 class) (type u64 size))
    (when (= (pkp-draining k) 1)
      (unless (present-kept-ripe-p k (pkp-since k)) (return-from present-pbuf-alloc 0))
      (present-kept-clear k))
    (when (> size (- (pkp-end k) (pkp-base k))) (return-from present-pbuf-alloc 0))
    (let ((h (present-kept-take k class)))
      (declare (type u32 h))
      (when (/= h 0) (return-from present-pbuf-alloc h)))
    (when (and (<= (+ (the u64 (pkp-next k)) size) (pkp-end k)) (< (pkp-places k) +present-kept-places+))
      (let ((n (pkp-places k)))
        (declare (type u32 n))
        (setf (aref (pkp-at k) n) (pkp-next k) (aref (pkp-class k) n) (wrap 8 class)
              (pkp-next k) (wrap 32 (+ (pkp-next k) size)) (pkp-places k) (1+ n))
        (return-from present-pbuf-alloc (1+ n))))
    (loop for c of-type u32 from (1+ class) below 32
          do (let ((h (present-kept-take k c)))
               (declare (type u32 h))
               (when (/= h 0) (return-from present-pbuf-alloc h))))
    ;; the part is cut into places of other sizes: all of it is given up, and cut anew when no frame reads it any more.
    ;; Until then the ring takes everything, so nobody waits for the card
    (setf (pkp-draining k) 1 (pkp-since k) (pkp-turn k) (pkp-drains k) (+ (pkp-drains k) 1))
    (present-pbufcache-reset)
    0))

(defun present-pbuf-free (handle)
  (declare (type u64 handle))
  (let* ((k *present-kept*) (h (wrap 32 handle)))
    (declare (type u32 h))
    (when (and (/= h 0) (<= h (pkp-places k)))
      (let* ((n (1- h)) (c (aref (pkp-class k) n)) (last (aref (pkp-tail k) c)))
        (declare (type u32 n c last))
        (setf (aref (pkp-gone k) n) (pkp-turn k) (aref (pkp-follow k) n) 0 (aref (pkp-tail k) c) h)
        (if (= last 0)
            (setf (aref (pkp-head k) c) h)
            (setf (aref (pkp-follow k) (1- last)) h)))))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignore handle dst-off bytes))
  (if (= upload-off +present-kept-in-place+) 1 0))

;;; ---- a draw's readings ----

(defun present-kept-find (p address bytes how room)
  "The reading HOW of the guest BYTES at ADDRESS, ROOM bytes long -> (values what at place). WHAT 1: it is at the upload
   offset AT. 2: it is to be made at AT, now. 0: it goes to the ring. PLACE is for PRESENT-KEPT-NOTE."
  (declare (type present p) (type u32 address bytes room) (type u64 how))
  (let ((k *present-kept*))
    (when (or (= (pkp-end k) 0) (= how 0) (= bytes 0) (= room 0))
      (return-from present-kept-find (values 0 0 0)))
    (let ((h (wrap 32 (the u64 (values (present-pbufcache-lookup-or-patch p address bytes how))))))
      (declare (type u32 h))
      (when (/= h 0)
        (setf (pkp-hits k) (+ (pkp-hits k) 1) (pkp-hit-bytes k) (+ (pkp-hit-bytes k) (the u64 room)))
        (return-from present-kept-find (values 1 (aref (pkp-at k) (1- h)) (1- h))))
      (setq h (wrap 32 (the u64 (present-pbufcache-promote p address bytes +present-kept-in-place+
                                                           (present-wpg-arm-and-now address bytes) how room))))
      (when (= h 0)
        (setf (pkp-refused k) (+ (pkp-refused k) 1))
        (return-from present-kept-find (values 0 0 0)))
      (setf (pkp-made k) (+ (pkp-made k) 1) (pkp-made-bytes k) (+ (pkp-made-bytes k) (the u64 room)))
      (values 2 (aref (pkp-at k) (1- h)) (1- h)))))

(defun present-kept-kib (kept)
  "since the presenter opened: the KiB that were converted into the part, KEPT 1: those that a draw found there"
  (declare (type u1 kept))
  (ash (if (= kept 1) (pkp-hit-bytes *present-kept*) (pkp-made-bytes *present-kept*)) -10))
(defun present-kept-drains () (pkp-drains *present-kept*))

(defun present-kept-note (place) (declare (type u32 place)) (aref (pkp-note *present-kept*) place))
(defun present-kept-set-note (place note)
  (declare (type u32 place) (type u64 note))
  (setf (aref (pkp-note *present-kept*) place) note)
  nil)
