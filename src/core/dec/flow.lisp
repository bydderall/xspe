;;;; flow.lisp - a function's flow graph: reverse postorder, dominators, post-dominators, the nesting of its loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEC-FLOW), after DEC-LINK-PREDS. The function starts at block 1. A block that nothing reaches keeps the order 0, and
;;;; no pass after this one reads it. Dominators are [COOPER01]'s, over the reverse postorder; post-dominators the same over
;;;; the edges reversed, from an exit that is no block (0). A block that ends the function has an edge to it, and so has
;;;; one block of each part that never ends (an endless loop's last), so that every block has a post-dominator.
;;;;
;;;; A loop is a natural one: its header dominates the blocks that go back to it. An edge that goes back to a block that
;;;; does not dominate its source makes no loop: its target gets +DEC-BLK-IRREDUCIBLE+ in DB-FLAGS.

(in-package :core.dec)

(defconstant +dec-blk-irreducible+ 128) ; DB-FLAGS: an edge goes back to this block from one that it does not dominate

(defmacro define-dec-fl-array (name n type doc)
  "NAME, an array of N of TYPE, all 0"
  `(progn (declaim (type (simple-array ,type (,n)) ,name))
          (defparameter ,name (make-array ,n :element-type ',type :initial-element 0) ,doc)))

(define-dec-fl-array *dec-fl-rpo* 8192 (unsigned-byte 32) "the block at a place of the reverse postorder, from 1")
(define-dec-fl-array *dec-fl-stack* 32768 (unsigned-byte 32) "the walks' stack; a walk puts at most one cell for an edge")
(define-dec-fl-array *dec-fl-at* 8192 (unsigned-byte 32) "the next edge in of a block on the stack")
(define-dec-fl-array *dec-fl-mark* 8192 (unsigned-byte 8) "1 seen, 2 has an edge to the exit, 4 its post-dominator is known")
(define-dec-fl-array *dec-fl-end* 8192 (unsigned-byte 32) "a block's place in the postorder of the edges reversed")
(define-dec-fl-array *dec-fl-list* 8192 (unsigned-byte 32) "the block at such a place")
(define-dec-fl-array *dec-loop-outer* 8192 (unsigned-byte 32) "of a loop's header: the header of the loop around it, 0 none")

(defun dec-fl-next-succ (b)
  "the block after B not seen yet, of several the one that is last in the program: it finishes first, so the reverse
   postorder keeps the program's order where the edges leave it a choice. 0: none"
  (declare (type (unsigned-byte 32) b))
  (let ((best 0))
    (declare (type (unsigned-byte 32) best))
    (dotimes (k (dec-nsuccs b))
      (let ((s (dec-succ b k)))
        (declare (type (unsigned-byte 32) s))
        (when (and (/= s 0) (= (aref *dec-fl-mark* s) 0) (or (= best 0) (> (db-pc s) (db-pc best))))
          (setq best s))))
    best))

(defun dec-fl-order ()
  "DB-ORDER -> the blocks reached"
  (let ((n 0) (sp 0) (count (db-count)))
    (declare (type (unsigned-byte 32) n sp count))
    (loop for b of-type (unsigned-byte 32) from 0 to count
          do (setf (aref *dec-fl-mark* b) 0))
    (loop for b of-type (unsigned-byte 32) from 1 to count
          do (setf (db-order b) 0 (db-idom b) 0 (db-ipdom b) 0 (db-head b) 0 (db-depth b) 0
                   (db-flags b) (logand (db-flags b) (logxor 255 +dec-blk-irreducible+))
                   (aref *dec-loop-outer* b) 0))
    (when (> count 0)
      (setf (aref *dec-fl-stack* 0) 1 (aref *dec-fl-mark* 1) 1 sp 1))
    (loop
      (when (= sp 0) (return))
      (let* ((b (aref *dec-fl-stack* (1- sp))) (s (dec-fl-next-succ b)))
        (declare (type (unsigned-byte 32) b s))
        (cond ((/= s 0) (setf (aref *dec-fl-mark* s) 1 (aref *dec-fl-stack* sp) s sp (1+ sp)))
              (t (setq n (1+ n) sp (1- sp))
                 (setf (db-order b) n)))))
    (loop for b of-type (unsigned-byte 32) from 1 to count
          do (when (/= (db-order b) 0)
               (let ((o (- (1+ n) (db-order b))))
                 (declare (type (unsigned-byte 32) o))
                 (setf (db-order b) o (aref *dec-fl-rpo* o) b))))
    n))

(defun dec-fl-meet (a b)
  "the nearest block that dominates A and B, whose dominators are known"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b))
    (declare (type (unsigned-byte 32) x y))
    (loop
      (cond ((= x y) (return x))
            ((> (db-order x) (db-order y)) (setq x (db-idom x)))
            (t (setq y (db-idom y)))))))

(defun dec-fl-dominators (n)
  "DB-IDOM of the N blocks reached; the first block's is 0"
  (declare (type (unsigned-byte 32) n))
  (let ((again t))
    (when (> n 0) (setf (db-idom 1) 1))
    (loop
      (unless again (return))
      (setq again nil)
      (loop for o of-type (unsigned-byte 32) from 2 to n
            do (let ((b (aref *dec-fl-rpo* o)) (d 0))
                 (declare (type (unsigned-byte 32) b d))
                 (dotimes (k (db-npreds b))
                   (let ((p (de-from (+ (db-preds b) k))))
                     (declare (type (unsigned-byte 32) p))
                     (when (and (/= (db-order p) 0) (/= (db-idom p) 0))
                       (setq d (if (= d 0) p (dec-fl-meet p d))))))
                 (when (/= d (db-idom b))
                   (setf (db-idom b) d)
                   (setq again t)))))
    (when (> n 0) (setf (db-idom 1) 0)))
  nil)

(defun dec-dominates-p (a b)
  "does every way to B go through A? (A block dominates itself.)"
  (declare (type (unsigned-byte 32) a b))
  (let ((x b))
    (declare (type (unsigned-byte 32) x))
    (loop (when (or (= x 0) (<= (db-order x) (db-order a))) (return (= x a)))
          (setq x (db-idom x)))))

(defun dec-fl-back-from (root n)
  "the blocks from which ROOT is reached and that were not seen: their places after the first N -> how many places are taken"
  (declare (type (unsigned-byte 32) root n))
  (let ((sp 1) (m n))
    (declare (type (unsigned-byte 32) sp m))
    (setf (aref *dec-fl-stack* 0) root (aref *dec-fl-at* root) 0
          (aref *dec-fl-mark* root) (logior (aref *dec-fl-mark* root) 3))
    (loop
      (when (= sp 0) (return m))
      (let* ((b (aref *dec-fl-stack* (1- sp))) (k (aref *dec-fl-at* b)))
        (declare (type (unsigned-byte 32) b k))
        (if (< k (db-npreds b))
            (let ((p (de-from (+ (db-preds b) k))))
              (declare (type (unsigned-byte 32) p))
              (setf (aref *dec-fl-at* b) (1+ k))
              (when (and (/= (db-order p) 0) (= (aref *dec-fl-mark* p) 0))
                (setf (aref *dec-fl-mark* p) 1 (aref *dec-fl-at* p) 0 (aref *dec-fl-stack* sp) p sp (1+ sp))))
            (progn
              (setq m (1+ m) sp (1- sp))
              (setf (aref *dec-fl-end* b) m (aref *dec-fl-list* m) b)))))))

(defun dec-fl-meet-back (a b)
  "the nearest block that post-dominates A and B, 0 the exit"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b))
    (declare (type (unsigned-byte 32) x y))
    (loop
      (cond ((= x y) (return x))
            ((or (= x 0) (= y 0)) (return 0))
            ((< (aref *dec-fl-end* x) (aref *dec-fl-end* y)) (setq x (db-ipdom x)))
            (t (setq y (db-ipdom y)))))))

(defun dec-fl-postdominators (n)
  "DB-IPDOM of the N blocks reached, 0: only the exit"
  (declare (type (unsigned-byte 32) n))
  (let ((m 0) (again t))
    (declare (type (unsigned-byte 32) m))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count) do (setf (aref *dec-fl-mark* b) 0))
    (loop for o of-type (unsigned-byte 32) from 1 to n
          do (let ((b (aref *dec-fl-rpo* o)))
               (declare (type (unsigned-byte 32) b))
               (when (= (dec-nsuccs b) 0) (setq m (dec-fl-back-from b m)))))
    ;; what never ends: from its last block
    (loop for o of-type (unsigned-byte 32) from n downto 1
          do (let ((b (aref *dec-fl-rpo* o)))
               (declare (type (unsigned-byte 32) b))
               (when (= (aref *dec-fl-mark* b) 0) (setq m (dec-fl-back-from b m)))))
    (loop
      (unless again (return))
      (setq again nil)
      (loop for e of-type (unsigned-byte 32) from m downto 1
            do (let* ((b (aref *dec-fl-list* e)) (any (logtest (aref *dec-fl-mark* b) 2)) (d 0))
                 (declare (type (unsigned-byte 32) b d))
                 (dotimes (k (dec-nsuccs b))
                   (let ((s (dec-succ b k)))
                     (declare (type (unsigned-byte 32) s))
                     (when (logtest (aref *dec-fl-mark* s) 4)
                       (setq d (if any (dec-fl-meet-back s d) s) any t))))
                 (when (and any (or (not (logtest (aref *dec-fl-mark* b) 4)) (/= d (db-ipdom b))))
                   (setf (db-ipdom b) d (aref *dec-fl-mark* b) (logior (aref *dec-fl-mark* b) 4))
                   (setq again t))))))
  nil)

(defun dec-in-loop-p (b h)
  "is B in the loop of the header H?"
  (declare (type (unsigned-byte 32) b h))
  (let ((x (db-head b)))
    (declare (type (unsigned-byte 32) x))
    (loop (when (or (= x 0) (= x h)) (return (and (/= x 0) (= x h))))
          (setq x (aref *dec-loop-outer* x)))))

(defun dec-fl-loop (h)
  "the blocks of the loop of H, if edges go back to it. The loops inside are done: each counts as its header"
  (declare (type (unsigned-byte 32) h))
  (let ((sp 0))
    (declare (type (unsigned-byte 32) sp))
    (dotimes (k (db-npreds h))
      (let ((p (de-from (+ (db-preds h) k))))
        (declare (type (unsigned-byte 32) p))
        (when (>= (db-order p) (db-order h)) ; no unreached block: its order is 0
          (cond ((dec-dominates-p h p) (setf (db-head h) h (aref *dec-fl-stack* sp) p sp (1+ sp)))
                (t (setf (db-flags h) (logior (db-flags h) +dec-blk-irreducible+)))))))
    (loop
      (when (= sp 0) (return))
      (setq sp (1- sp))
      (let ((x (aref *dec-fl-stack* sp)))
        (declare (type (unsigned-byte 32) x))
        ;; the outermost loop found around X so far, for which X stands
        (when (/= (db-head x) 0)
          (setq x (db-head x))
          (loop (when (= (aref *dec-loop-outer* x) 0) (return)) (setq x (aref *dec-loop-outer* x))))
        (when (/= x h)
          (if (= (db-head x) 0) (setf (db-head x) h) (setf (aref *dec-loop-outer* x) h))
          (dotimes (k (db-npreds x))
            (let ((p (de-from (+ (db-preds x) k))))
              (declare (type (unsigned-byte 32) p))
              (when (and (/= (db-order p) 0) (< sp 32768))
                (setf (aref *dec-fl-stack* sp) p sp (1+ sp)))))))))
  nil)

(defun dec-flow ()
  "the order, the dominators and the loops of the function's blocks -> how many blocks are reached"
  (let ((n (dec-fl-order)))
    (declare (type (unsigned-byte 32) n))
    (dec-fl-dominators n)
    (dec-fl-postdominators n)
    (loop for o of-type (unsigned-byte 32) from n downto 1 do (dec-fl-loop (aref *dec-fl-rpo* o)))
    ;; a header is before its loop's blocks in the order
    (loop for o of-type (unsigned-byte 32) from 1 to n
          do (let* ((b (aref *dec-fl-rpo* o)) (h (db-head b)) (out (aref *dec-loop-outer* b)))
               (declare (type (unsigned-byte 32) b h out))
               (setf (db-depth b) (cond ((= h 0) 0)
                                        ((/= h b) (db-depth h))
                                        ((= out 0) 1)
                                        (t (1+ (db-depth out)))))))
    n))
