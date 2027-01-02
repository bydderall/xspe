;;;; cmpbr.lisp - a comparison and the branch on its truth value as one, for every host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The bitcode has no compare-and-branch: a comparison leaves 1 or 0 in a register and bnz or bz reads it. Where nothing
;;;; else reads that register the host needs neither the value nor the test of it. AOT-CMP-BR-P finds the pair;
;;;; AOT-CMP-BR writes an integer one from what the host's emitter says of itself (DEFINE-REC-AOT-BRANCH-OPS, :CMP-BRANCH
;;;; and :CMP-BRANCH-SKIP in src/rec/emitcore.lisp): which block comes next, and so which way the branch is turned, is
;;;; decided here. x86-64 and AArch64 write their own (fpreg.lisp), with the forms of a compare with a constant.

(in-package :rec)

(defun aot-int-cmp-kind (op)
  "map CBC integer cmp opcode #x10..#x15 to loopres-cmp-branch-cond kind (0..5), else 255"
  (declare (type u8 op))
  (case op
    (#x10 0) (#x11 1) (#x13 2) (#x15 3) (#x12 4) (#x14 5) (t 255)))

(defun aot-flt-cmp-kind (op)
  "map CBC FP cmp opcode #x48..#x4B to loopres-cmp-branch-cond kind (10..13), else 255"
  (declare (type u8 op))
  (case op
    (#x48 10) (#x49 11) (#x4A 12) (#x4B 13) (t 255)))

(defun aot-cmp-br-p (pc idx insn)
  "true if INSN at PC (index IDX) is an integer or FP compare followed by bnz/bz on its dead result"
  (declare (type u64 pc insn) (type u32 idx))
  (when (not (< (+ idx 1) *rec-aot-block-n*))
    (return-from aot-cmp-br-p nil))
  (let ((op (ldb (byte 8 56) insn)) (wc (ldb (byte 4 52) insn))
        (rd (ldb (byte 8 32) insn)))
    (declare (type u8 op wc rd))
    (when (or (< wc 2)
              (and (= (aot-int-cmp-kind op) 255) (= (aot-flt-cmp-kind op) 255)))
      (return-from aot-cmp-br-p nil))
    (let ((pc1 (+ pc 8)))
      (declare (type u64 pc1))
      (when (aot-emptied-p pc1)
        (return-from aot-cmp-br-p nil))
      (let* ((w1 (rec-fetch pc1))
             (op1 (ldb (byte 8 56) w1))
             (r1 (ldb (byte 8 32) w1)))
        (declare (type u64 w1) (type u8 op1 r1))
        (when (and (or (= op1 #x31) (= op1 #x32)) (= r1 rd))
          (let ((tgt (wrap 64 (+ pc1 (sext 32 (ldb (byte 32 0) w1)))))
                (fall (wrap 64 (+ pc1 8))))
            (declare (type u64 tgt fall))
            (and (not (aot-live-at-p tgt rd))
                 (not (aot-live-at-p fall rd)))))))))

;;; ---- the pair, written ------------------------------------------------------------------------------------------------

(defun aot-cmp-br (cmp-op wc ra rb imm-p imm inv tgt fall n)
  "the comparison CMP-OP of width class WC of registers RA and RB (or of RA and IMM, 32 bits of a signed constant, where IMM-P
   is 1) and the branch on it, to TGT where it is true (false with INV 1) and on to FALL, N instructions run"
  (declare (type u8 cmp-op wc ra rb imm-p inv) (type u64 imm tgt fall) (type u32 n))
  (rec-aot-fp-int-in ra)
  (when (= imm-p 0) (rec-aot-fp-int-in rb))
  (rec-aot-fp-flush-live tgt fall)
  (let* ((pred (core:loopres-cmp-branch-cond (aot-int-cmp-kind cmp-op) inv))
         (ga (rec-gpr-in ra)) (gb (if (= imm-p 1) +no-reg+ (rec-gpr-in rb))))
    (declare (type u8 pred ga gb))
    (flet ((done () (when (= imm-p 0) (rec-temp-free gb +no-reg+)) (rec-temp-free ga +no-reg+) nil))
      ;; a predicate's opposite is its neighbour's (LOOPRES-CMP-BRANCH-COND)
      (cond ((aot-next-p tgt fall)
             (rec-aot-emit-cmp-branch (logxor pred 1) wc ga gb imm-p imm fall 5)
             (done)
             (aot-go tgt n))
            ((aot-frame-p tgt)
             (rec-aot-emit-cmp-branch pred wc ga gb imm-p imm tgt 5)
             (done)
             (aot-go fall n))
            (t
             (let ((over (rec-aot-emit-cmp-branch-skip (logxor pred 1) wc ga gb imm-p imm)))
               (declare (type u32 over))
               (done)
               (aot-go tgt n)
               (rec-patch-rel32 over)
               (aot-go fall n))))))
  nil)

;;; ---- a host without fpreg.lisp ----------------------------------------------------------------------------------------

;; fpreg.lisp, where the host has it, comes after this file and says what it writes itself; the windows (winpass.lisp) too
(defun rec-aot-fp-own-p (insn)
  (declare (type u64 insn))
  (let ((op (ldb (byte 8 56) insn)))
    (declare (type u8 op))
    (and (rec-aot-cmp-branch-p) (= *rec-aot-frame* 1)
         (if (>= op #x60)
             (rec-aot-win-own-p *rec-insn-pc* *rec-insn-index* insn)
             (and (<= #x10 op #x15) (aot-cmp-br-p *rec-insn-pc* *rec-insn-index* insn))))))

(defun rec-aot-fp-own (pc i insn)
  (declare (type u64 pc insn) (type u32 i))
  (when (>= (ldb (byte 8 56) insn) #x60)
    (rec-aot-win-own pc i insn)
    (return-from rec-aot-fp-own nil))
  (let* ((pc1 (+ pc 8)) (w1 (rec-fetch pc1)) (inv (if (= (ldb (byte 8 56) w1) #x32) 1 0)))
    (declare (type u64 pc1 w1) (type u8 inv))
    (setq *rec-insn-word* w1)
    (aot-cmp-br (ldb (byte 8 56) insn) (ldb (byte 4 52) insn) (ldb (byte 8 16) insn) (ldb (byte 8 0) insn) 0 0 inv
                (wrap 64 (+ pc1 (sext 32 (ldb (byte 32 0) w1)))) (wrap 64 (+ pc1 8)) (+ i 2))
    (setq *rec-aot-fused* 1 *rec-aot-ended* 1))
  nil)
