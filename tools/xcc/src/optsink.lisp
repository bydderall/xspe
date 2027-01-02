;;;; optsink.lisp - xcc's optimizer: a constant is made on the way that reads it (opt.lisp runs it)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A constant that is made before a conditional branch and read on one of its two ways alone is work for nothing on the
;;;; other. Checked code is full of them: what a check says when it fails is an argument of an inline function, so its
;;;; address is made before the test, every time, for a call that never comes.
;;;;
;;;; Here such a constant goes to the start of the block that reads it, where the branch is the only way into that block.
;;;; No way through the function runs more words than before, and the register is free for others until the branch. A
;;;; constant is an li alone, or with the lih or the addi that finishes it in its own register. All of a function's move
;;;; in one pass over its words: what goes only ever goes down, so the words between close up first and the place is there.

(in-package :xcc)

(defconstant +snk-held+ (floor +opt-fn-cap+ 16) "constants on their way at once; past it they stay where they are")

(defstore-grown snk *snk*
  (npred +opt-blk-cap+)                                    ; the ways into a block
  (from +opt-blk-cap+) (first +opt-blk-cap+) (count +opt-blk-cap+) ; the block + 1 whose constants come here; where its own are
  (nheld) (held-w +snk-held+ (unsigned-byte 64)) (held-to +snk-held+) (held-id +snk-held+) (held-fl +snk-held+ (unsigned-byte 8)))
(defaccess snk *snk*)

(defun opt-call-p (op)
  "does a word of OP leave the function and come back?"
  (declare (type (unsigned-byte 32) op))
  (or (= op +o-call+) (= op +o-callr+) (= op +o-sys+) (= op +o-hcall+)))

(defun snk-touch (op d a b)
  "the registers that the word reads or writes are marked in REG-USED"
  (declare (type (unsigned-byte 32) op d a b))
  (when (and (< d +opt-regs+) (or (opt-insn-writes-p op d d) (opt-insn-reads-p op d a b d))) (setf (opt reg-used d) 1))
  (when (and (< a +opt-regs+) (opt-insn-reads-p op d a b a)) (setf (opt reg-used a) 1))
  (when (and (< b +opt-regs+) (opt-insn-reads-p op d a b b)) (setf (opt reg-used b) 1))
  nil)

(defun snk-way (bi r)
  "the block + 1, of the two after block BI, that alone reads register R and that only BI goes to; 0 where there is none"
  (declare (type (unsigned-byte 32) bi r))
  (let* ((s0 (- (opt b-s0 bi) 1)) (s1 (- (opt b-s1 bi) 1))
         (l0 (opt-bit-get (opt-b-in *opt*) (* 4 s0) r)) (l1 (opt-bit-get (opt-b-in *opt*) (* 4 s1) r))
         (to (if (= l0 0) s1 s0)))
    (declare (type (unsigned-byte 32) s0 s1 l0 l1 to))
    (if (and (/= l0 l1) (> to bi) (= (snk npred to) 1)) (+ to 1) 0)))

(defun snk-start (st j r)
  "the word, from ST to before J, of the li that the word J finishes in register R; J where something else comes first"
  (declare (type (unsigned-byte 32) st j r))
  (loop for q from (- j 1) downto st
        do (when (= (logand (opt wflag q) +of-dead+) 0)
             (let* ((v (lw w (+ (opt fn-start) q))) (op (ldb (byte 8 56) v)) (d (ldb (byte 16 32) v)))
               (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op d))
               (when (and (= op +o-li+) (= d r)) (return-from snk-start q))
               (when (or (opt-call-p op) (opt-insn-writes-p op d r)
                         (opt-insn-reads-p op d (ldb (byte 16 16) v) (ldb (byte 16 0) v) r))
                 (return-from snk-start j)))))
  j)

(defun snk-block (bi)
  "which of block BI's constants go: REMAP of each is the block + 1 that it goes to -> how many"
  (declare (type (unsigned-byte 32) bi))
  (let ((fs (opt fn-start)) (st (opt b-start bi)) (k (opt b-end bi)) (made 0))
    (declare (type (unsigned-byte 32) fs st k made))
    (loop while (and (> k st) (/= (logand (opt wflag (- k 1)) +of-dead+) 0)) do (setq k (- k 1)))
    (when (or (= k st) (= (opt b-s0 bi) 0) (= (opt b-s1 bi) 0) (= (opt b-s0 bi) (opt b-s1 bi))) (return-from snk-block 0))
    (setq k (- k 1))
    (let* ((v (lw w (+ fs k))) (op (ldb (byte 8 56) v)))
      (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op))
      (unless (or (= op +o-bnz+) (= op +o-bz+)) (return-from snk-block 0))
      (dotimes (r +opt-regs+) (setf (opt reg-used r) 0))
      (setf (opt reg-used (logand (ldb (byte 16 32) v) 255)) 1))
    (loop for j from (- k 1) downto st
          do (when (and (= (logand (opt wflag j) +of-dead+) 0) (= (opt remap j) 0))
               (let* ((v (lw w (+ fs j))) (op (ldb (byte 8 56) v)) (d (ldb (byte 16 32) v)) (a (ldb (byte 16 16) v))
                      (to 0) (q j))
                 (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) op d a to q))
                 (when (opt-call-p op) (return))
                 (when (and (or (= op +o-li+) (= op +o-lih+) (and (= op +o-addi+) (= a d)))
                            (/= d +r-sp+) (= (opt reg-used d) 0) (< (+ (snk nheld) 1) +snk-held+))
                   (setq to (snk-way bi d))
                   (when (and (/= to 0) (/= op +o-li+))
                     (setq q (snk-start st j d))
                     (when (= q j) (setq to 0))))
                 (cond ((= to 0) (snk-touch op d a (ldb (byte 16 0) v)))
                       (t (setf (opt remap j) to (opt remap q) to (snk from (- to 1)) (+ bi 1))
                          (setq made (+ made (if (= q j) 1 2)))
                          (setf (snk nheld) (+ (snk nheld) (if (= q j) 1 2))))))))
    made))

(defun snk-move (n)
  "the words that REMAP says go to their blocks' starts, the others close up; REMAP is then each word's new place"
  (declare (type (unsigned-byte 32) n))
  (let ((fs (opt fn-start)) (to-k 0) (nh 0))
    (declare (type (unsigned-byte 32) fs to-k nh))
    (dotimes (k n)
      (let ((to (opt remap k)) (bi (opt wblk k)))
        (declare (type (unsigned-byte 32) to bi))
        (setf (opt remap k) to-k)
        (when (= (opt b-start bi) k)
          (setf (snk first bi) nh (snk count bi) 0)
          (when (/= (snk from bi) 0)
            (let ((h (snk first (- (snk from bi) 1))))
              (declare (type (unsigned-byte 32) h))
              (dotimes (i (snk count (- (snk from bi) 1)))
                (when (= (snk held-to (+ h i)) (+ bi 1))
                  (setf (lw w (+ fs to-k)) (snk held-w (+ h i)) (opt wflag to-k) (snk held-fl (+ h i))
                        (opt br-lab to-k) 0 (opt addr-id to-k) (snk held-id (+ h i)))
                  (setq to-k (+ to-k 1)))))))
        (cond ((/= to 0)
               (setf (snk held-w nh) (lw w (+ fs k)) (snk held-fl nh) (opt wflag k) (snk held-id nh) (opt addr-id k)
                     (snk held-to nh) to (snk count bi) (+ (snk count bi) 1))
               (setq nh (+ nh 1)))
              (t (when (/= to-k k)
                   (setf (lw w (+ fs to-k)) (lw w (+ fs k)) (opt wflag to-k) (opt wflag k) (opt br-lab to-k) (opt br-lab k)
                         (opt addr-id to-k) (opt addr-id k)))
                 (setq to-k (+ to-k 1))))))
    (setf (opt remap n) n))
  nil)

(defun opt-pass-sink-to-way (n dbg0)
  "each constant that one way of its block's branch reads is made there -> 1 where one moved"
  (declare (type (unsigned-byte 32) n dbg0))
  (when (or (= n 0) (= (opt-has-pinned-lab-p) 1)) (return-from opt-pass-sink-to-way 0))
  (let ((fs (opt fn-start)) (moved 0) (again 1))
    (declare (type (unsigned-byte 32) fs moved again))
    ;; again where a constant came to a block that has two ways itself
    (loop while (= again 1)
          do (setq again 0)
             (opt-mark-targets n)
             (when (= (opt-build-liveness n) 0) (return))
             (setf (snk nheld) 0)
             (dotimes (k n) (setf (opt remap k) 0))
             (dotimes (bi (opt nb)) (setf (snk npred bi) 0 (snk from bi) 0))
             (dotimes (bi (opt nb))
               (let ((s0 (opt b-s0 bi)) (s1 (opt b-s1 bi)))
                 (declare (type (unsigned-byte 32) s0 s1))
                 (when (/= s0 0) (setf (snk npred (- s0 1)) (+ (snk npred (- s0 1)) 1)))
                 (when (/= s1 0) (setf (snk npred (- s1 1)) (+ (snk npred (- s1 1)) 1)))))
             (dotimes (bi (opt nb)) (snk-block bi))
             (when (= (snk nheld) 0) (return))
             (setq moved 1)
             (dotimes (bi (opt nb))
               (when (and (/= (snk from bi) 0) (/= (opt b-s0 bi) 0) (/= (opt b-s1 bi) 0)) (setq again 1)))
             ;; a label on dead words is that of the live one after them: a block of dead words alone may be before it, and
             ;; what comes to that block is not for who jumps past it
             (dotimes (i (opt nflab))
               (let* ((l (opt flab i)) (at (lw lab l)))
                 (declare (type (unsigned-byte 32) l at))
                 (when (and (>= at fs) (< (- at fs) n)) (setf (lw lab l) (+ fs (opt-next-live (- at fs) n))))))
             (snk-move n)
             (dotimes (i (opt nflab))
               (let* ((l (opt flab i)) (at (lw lab l)))
                 (declare (type (unsigned-byte 32) l at))
                 (when (and (>= at fs) (<= (- at fs) n)) (setf (lw lab l) (+ fs (opt remap (- at fs)))))))
             (when (= (lw pass) 2)
               (loop for j from dbg0 below (lw ndbg)
                     do (let ((dw (lw dbg-word j)))
                          (declare (type (unsigned-byte 32) dw))
                          (when (and (>= dw fs) (<= (- dw fs) n))
                            (setf (lw dbg-word j) (+ fs (opt remap (- dw fs)))))))))
    (when (= moved 1) (opt-mark-targets n))
    moved))
