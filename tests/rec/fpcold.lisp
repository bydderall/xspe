;;;; fpcold.lisp - PPU floats recompiled where the FPSCR is kept, against the interpreter, whole state and all.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A float's plan is of its ordinary result; what that one leaves runs in the block's cold end, which emits the plan of
;;;; exact zeros (src/core/fmode.lisp, FP-ZERO-WRITES; src/rec/gen.lisp, GEN-COLD-EMITTER) or calls the interpreter. An
;;;; hle build computes no flags and has neither. Each instruction, plain and in its record form, runs over every
;;;; combination of values of all kinds and over FPSCRs that a plan's seeds hold and do not hold, in a block of its own and
;;;; in a loop over memory whose registers are written before and after it; a block as long as they get, all of the one
;;;; float, runs over zeros, where each has its place in the cold end. Exact zeros take no step of the
;;;; interpreter where their case has a plan, and no more does an ordinary result that is exact or comes after an inexact one.
;;;; A vector float's plan for what the first one leaves takes most of the host's vector registers: it runs in a block whose
;;;; registers are all aliases.

(in-package :rec)

(defun lv2-syscall (cpu) (declare (type ppu cpu) (ignore cpu)) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore index)) (setf (ppu-npc cpu) (ppu-lr cpu)))

(defconstant +org+ #x10000)
(defconstant +in+ #x20000)
(defconstant +out+ #x40000)
(defconstant +none+ #xFFFFFFFFFFFFFFFF)

(declaim (type ppu *fc-a* *fc-b*))
(defvar *fc-a* (make-ppu))
(defvar *fc-b* (make-ppu))

(defmacro fc-table (name type &rest values)
  `(progn (declaim (type (simple-array ,type (,(length values))) ,name))
          (defparameter ,name (make-array ,(length values) :element-type ',type :initial-contents ',values))))

;; signed zeros; 1, -1, 1.5, 3, 1/10 and numbers a single has not; halfway between two singles; the least numbers of both
;; formats and below them; the largest; infinities; quiet and signalling NaNs
(fc-table *fc-values* u64
  0 #x8000000000000000 #x3FF0000000000000 #xBFF0000000000000 #x3FF8000000000000 #x4008000000000000 #x3FB999999999999A
  #xBFB999999999999A #x3FF0000010000000 #x3FF0000030000000 #x3FF0000000000001 #x3690000000000000 #x3810000000000000
  #x380FFFFFFFFFFFFF #x0010000000000000 #x800FFFFFFFFFFFFF 1 #x47EFFFFFE0000000 #xC7EFFFFFF0000000 #x7FEFFFFFFFFFFFFF
  #x7FF0000000000000 #xFFF0000000000000 #x7FF8000000000123 #xFFF0000000000042)
;; none; what earlier results leave (XX and FX, then every flag); the other rounding modes, then each after an inexact
;; result; the non-IEEE bit; two enables
(fc-table *fc-fpscrs* u32 0 #x82000000 #xBFF9F000 1 2 3 #x82000001 #x82000002 #x82000003 4 #x40 #x8)

(declaim (type (simple-array u64 (7)) *fc-n*))
;; runs, exact zeros, ordinary results; then the wrong ones: another state, zeros and ordinary results interpreted, loops
;; with too many steps
(defvar *fc-n* (make-array 7 :element-type 'u64 :initial-element 0))

(defun fc-init (cpu fpscr a b c)
  (declare (type ppu cpu) (type u32 fpscr) (type u64 a b c))
  (dotimes (r 32)
    (setf (aref (ppu-gpr cpu) r) 0 (aref (ppu-fpr cpu) r) 0))
  (setf (aref (ppu-gpr cpu) 5) +in+ (aref (ppu-gpr cpu) 6) +out+
        (aref (ppu-fpr cpu) 1) a (aref (ppu-fpr cpu) 2) b (aref (ppu-fpr cpu) 3) c
        (ppu-cr cpu) 0 (ppu-xer cpu) 0 (ppu-lr cpu) 0 (ppu-ctr cpu) (length *fc-values*) (ppu-fpscr cpu) fpscr
        (ppu-pc cpu) +org+ (ppu-npc cpu) (+ +org+ 4) (ppu-exc cpu) 0)
  nil)

(defun fc-same-p (a b)
  (declare (type ppu a b))
  (dotimes (r 32)
    (unless (and (= (aref (ppu-gpr a) r) (aref (ppu-gpr b) r)) (= (aref (ppu-fpr a) r) (aref (ppu-fpr b) r)))
      (return-from fc-same-p nil)))
  (and (= (ppu-cr a) (ppu-cr b)) (= (ppu-xer a) (ppu-xer b)) (= (ppu-ctr a) (ppu-ctr b)) (= (ppu-fpscr a) (ppu-fpscr b))
       (= (ppu-pc a) (ppu-pc b)) (= (ppu-exc a) (ppu-exc b))))

(defun fc-finite-p (x)
  (declare (type u64 x))
  (/= (ldb (byte 11 52) x) #x7FF))

(defun fc-wrong (name kind a b c fpscr)
  "note a wrong result of KIND (its place in *FC-N*), the first four of each written out"
  (declare (type string name) (type u8 kind) (type u64 a b c) (type u32 fpscr))
  (setf (aref *fc-n* kind) (wrap 64 (+ (aref *fc-n* kind) 1)))
  (when (<= (aref *fc-n* kind) 4)
    (host-write-string "WRONG ") (host-write-string name)
    (host-write-string (case kind
                         (3 ", the state")
                         (4 ", an exact zero interpreted")
                         (5 ", an ordinary result interpreted")
                         (t ", a loop's steps and those it may take")))
    (host-write-string ": ") (host-write-hex a 16) (host-write-string " ") (host-write-hex b 16) (host-write-string " ") (host-write-hex c 16)
    (host-write-string " FPSCR ") (host-write-hex fpscr 8)
    (host-write-string ": FPSCR ") (host-write-hex (ppu-fpscr *fc-a*) 8) (host-write-string " and ") (host-write-hex (ppu-fpscr *fc-b*) 8)
    (host-write-string ", f4 ") (host-write-hex (aref (ppu-fpr *fc-a*) 4) 16) (host-write-string " and ") (host-write-hex (aref (ppu-fpr *fc-b*) 4) 16)
    (host-newline))
  nil)

(defun fc-near-p (x y z)
  "has the sum or the difference of X Y and Z, to nearest in binary64, no bit under those of a number halfway between two
   singles?"
  (declare (type u64 x y z))
  (let ((d (ffma :f64 :rne x y z)) (e (ffma :f64 :rne x y (fneg :f64 z))))
    (or (= (logand d #x0FFFFFFF) 0) (= (logand e #x0FFFFFFF) 0))))

(defun fc-halfway-p (kind inexact a b c)
  "may a single of A, B and C, INEXACT where that is so, be one whose plan to nearest leaves it (src/core/fnearest.lisp)?
   By KIND, *FPCOLD-FLOATS*'s: 1 where a double is among the operands, 2 the same and where the fused sum is inexact and
   its double is a single or halfway between two, 3 the same of a sum of two, 4 of an integer FC-CASE, 0 never"
  (declare (type u8 kind) (type (member t nil) inexact) (type u64 a b c))
  (or (and (or (= kind 1) (= kind 2)) (/= (logand (logior a b c) #x1FFFFFFF) 0))
      (and (= kind 2) inexact (fc-near-p a b c))
      (and (= kind 3) inexact (fc-near-p a #x3FF0000000000000 b))))

(defun fc-zero-left-p (kind a b c)
  "may the exact zero A B + C or A B - C of KIND be one that its case leaves? The product may have lost bits as far as its
   plan knows (FP-NEAREST-NO-ZERO): a factor is a double, or C is no number to speak of, and neither factor is a zero"
  (declare (type u8 kind) (type u64 a b c))
  (and (= kind 2) (/= (wrap 63 a) 0) (/= (wrap 63 b) 0)
       (or (/= (logand (logior a b) #x1FFFFFFF) 0) (= (ldb (byte 5 58) c) 0))))

(defun fc-case (r before after kind a b c)
  "R, a result of A, B and C, with the FPSCR BEFORE and AFTER it: 1 an exact zero, 2 an ordinary result, else 0. An inexact
   result is the interpreter's until XX (bit 25) is set, which it then stays; so is each one with NI or an enable set, and
   to nearest FC-HALFWAY-P's of KIND, FC-ZERO-LEFT-P's, and an integer as 2^63 of either sign"
  (declare (type u64 r a b c) (type u32 before after) (type u8 kind))
  (cond ((/= (logand before #x7C) 0) 0)
        ((and (= (logand r #x7FFFFFFFFFFFFFFF) 0) (not (logbitp 17 after))) (if (fc-zero-left-p kind a b c) 0 1))
        ((and (= kind 4) (= (ldb (byte 11 52) r) #x43E)) 0)
        ((and (= (logand before 3) 0) (fc-halfway-p kind (logbitp 17 after) a b c)) 0)
        ((and (< #x3A0 (ldb (byte 11 52) r) #x460) (or (logbitp 25 before) (not (logbitp 17 after)))) 2)
        (t 0)))

(defun fc-cases (cases fpscr)
  "how many trapped cases the plans have under FPSCR's RN; CASES: two bits for each value of it, then FC-CASE's KIND"
  (declare (type u16 cases) (type u32 fpscr))
  (logand (ash cases (- (* 2 (logand fpscr 3)))) 3))

(defun fc-check (name index cases fpscr a b c)
  "the loaded program from this state both ways; INDEX: the float's number, CASES: its plans' trapped cases (FC-CASES)"
  (declare (type string name) (type u32 index fpscr) (type u16 cases) (type u64 a b c))
  (fc-init *fc-a* fpscr a b c)
  (fc-init *fc-b* fpscr a b c)
  (let* ((s0 (aref *rec-interp-counts* index))
         (na (ppu-run *fc-a* +none+ 1000)) (nb (rec-run *fc-b* +none+ 1000))
         (steps (- (aref *rec-interp-counts* index) s0))
         (mid (ldb (byte 32 0) (aref (ppu-fpr *fc-a*) 5)))                        ; the FPSCR between the two floats
         (kind (ash cases -8)) (first (fc-case (aref (ppu-fpr *fc-a*) 4) fpscr mid kind a b c))
         ;; the second one reads the first's result in A's place
         (second (fc-case (aref (ppu-fpr *fc-a*) 6) mid (ppu-fpscr *fc-a*) kind (aref (ppu-fpr *fc-a*) 4) b c)))
    (declare (type u32 na nb mid) (type u64 s0 steps) (type u8 kind first second))
    (setf (aref *fc-n* 0) (wrap 64 (+ (aref *fc-n* 0) 1)))
    (unless (and (= na nb) (fc-same-p *fc-a* *fc-b*)) (fc-wrong name 3 a b c fpscr))
    (when (and (> first 0) (> second 0) (fc-finite-p a) (fc-finite-p b) (fc-finite-p c))
      (let ((zero (or (= first 1) (= second 1))))
        (setf (aref *fc-n* (if zero 1 2)) (wrap 64 (+ (aref *fc-n* (if zero 1 2)) 1)))
        (when (and (> steps 0) (>= (fc-cases cases fpscr) (if zero 2 1))) (fc-wrong name (if zero 4 5) a b c fpscr))))
    nil))

(defun fc-values-loop (name index cases operands)
  (declare (type string name) (type u32 index) (type u16 cases) (type u8 operands))
  (let ((n (length *fc-values*)))
    (dotimes (s (length *fc-fpscrs*))
      (dotimes (i n)
        (dotimes (j (if (> operands 1) n 1))
          (dotimes (k (if (> operands 2) n 1))
            (fc-check name index cases (aref *fc-fpscrs* s) (aref *fc-values* i) (aref *fc-values* j) (aref *fc-values* k))))))))

(declaim (type (simple-array u64 (256)) *fc-out*))
(defvar *fc-out* (make-array 256 :element-type 'u64 :initial-element 0)) ; what the interpreter's loop wrote

(defun fc-loop-check (name index cases fpscr)
  "the loaded loop both ways: each value beside every other, a third one fixed, the results and their FPSCRs to memory.
   The interpreter takes no more steps than there are results that are neither exact zeros nor ordinary"
  (declare (type string name) (type u32 index fpscr) (type u16 cases))
  (let ((n (length *fc-values*)))
    (dotimes (first n)
      (dotimes (i n)
        (mem-write 64 (+ +in+ (* 16 i)) (aref *fc-values* i))
        (mem-write 64 (+ +in+ 8 (* 16 i)) (aref *fc-values* (mod (+ i first) n))))
      (let ((c (aref *fc-values* (mod (* 7 first) n))) (same t))
        (declare (type u64 c))
        (fc-init *fc-a* fpscr 0 0 c)
        (fc-init *fc-b* fpscr 0 0 c)
        (let ((na (ppu-run *fc-a* +none+ 100000)))
          (declare (type u32 na))
          (dotimes (i (* 2 n))
            (setf (aref *fc-out* i) (mem-read 64 (+ +out+ (* 8 i))))
            (mem-write 64 (+ +out+ (* 8 i)) #xDEADBEEF))
          (let* ((s0 (aref *rec-interp-counts* index)) (nb (rec-run *fc-b* +none+ 100000))
                 (steps (- (aref *rec-interp-counts* index) s0)) (left 0) (before fpscr))
            (declare (type u32 nb before) (type u64 s0 steps left))
            (dotimes (i (* 2 n))
              (unless (= (aref *fc-out* i) (mem-read 64 (+ +out+ (* 8 i)))) (setq same nil)))
            (setf (aref *fc-n* 0) (wrap 64 (+ (aref *fc-n* 0) 1)))
            (unless (and same (= na nb) (fc-same-p *fc-a* *fc-b*))
              (fc-wrong name 3 first 0 c fpscr))
            (dotimes (i n)
              (let ((after (ldb (byte 32 0) (aref *fc-out* (+ (* 2 i) 1)))))
                (declare (type u32 after))
                (when (or (= (fc-case (aref *fc-out* (* 2 i)) before after (ash cases -8)
                                        (aref *fc-values* i) (aref *fc-values* (mod (+ i first) n)) c)
                               0)
                          (not (fc-finite-p (aref *fc-values* i))) (not (fc-finite-p (aref *fc-values* (mod (+ i first) n))))
                          (not (fc-finite-p c)))
                  (setq left (+ left 1)))
                (setq before after)))
            (when (and (>= (fc-cases cases fpscr) 2) (> steps left)) (fc-wrong name 6 steps left c fpscr))))))
    nil))

(defun fc-long-check (name index cases)
  "the loaded block of nothing but the one float, on zeros: no step of the interpreter where that is a zero each time"
  (declare (type string name) (type u32 index) (type u16 cases))
  (fc-init *fc-a* 0 0 0 0)
  (fc-init *fc-b* 0 0 0 0)
  (let* ((s0 (aref *rec-interp-counts* index)) (na (ppu-run *fc-a* +none+ 1000)) (nb (rec-run *fc-b* +none+ 1000))
         (steps (- (aref *rec-interp-counts* index) s0)))
    (declare (type u32 na nb) (type u64 s0 steps))
    (setf (aref *fc-n* 0) (wrap 64 (+ (aref *fc-n* 0) 1)))
    (unless (and (= na nb) (fc-same-p *fc-a* *fc-b*)) (fc-wrong name 3 0 0 0 0))
    (when (and (>= (fc-cases cases 0) 2) (> steps 0) (= (wrap 63 (aref (ppu-fpr *fc-a*) 4)) 0)) (fc-wrong name 6 steps 0 0 0)))
  nil)

(fc-table *fv-values* u32
  0 #x80000000 #x3F800000 #xBF800000 #x3FC00000 #x3DCCCCCD 1 #x807FFFFF #x00800000 #x7F7FFFFF #xFF7FFFFF #x7F800000 #xFF800000
  #x7FC00123 #xFF812345)

(defun fv-vector (i)
  "four of the values, from the I-th on"
  (declare (type u32 i))
  (let ((v 0) (n (length *fv-values*)))
    (declare (type (unsigned-byte 128) v))
    (dotimes (l 4) (setq v (logior (ldb (byte 128 0) (ash v 32)) (aref *fv-values* (mod (+ i (* l l)) n)))))
    v))

(defun fv-init (cpu vscr i j k)
  (declare (type ppu cpu) (type u32 vscr i j k))
  (fc-init cpu 0 0 0 0)
  (dotimes (r 32) (setf (aref (ppu-vr cpu) r) 0))
  (setf (ppu-vscr cpu) vscr (aref (ppu-vr cpu) 1) (fv-vector i) (aref (ppu-vr cpu) 2) (fv-vector j) (aref (ppu-vr cpu) 3) (fv-vector k))
  nil)

(defun fv-check (index whole)
  "the loaded block of vmaddfps from every three values, both ways, in both of the VSCR's modes; WHOLE: the plans of the
   flushing one leave nothing to the interpreter"
  (declare (type u32 index) (type u8 whole))
  (let ((n (length *fv-values*)) (runs 0) (wrong 0) (steps 0))
    (declare (type u64 runs wrong steps))
    (dotimes (nj 2)
      (dotimes (i n)
        (dotimes (j n)
          (dotimes (k n)
            (let ((vscr (* nj #x10000)))
              (declare (type u32 vscr))
              (fv-init *fc-a* vscr i j k)
              (fv-init *fc-b* vscr i j k)
              (let* ((s0 (aref *rec-interp-counts* index))
                     (na (ppu-run *fc-a* +none+ 1000)) (nb (rec-run *fc-b* +none+ 1000)) (same (fc-same-p *fc-a* *fc-b*)))
                (declare (type u32 na nb) (type u64 s0))
                (dotimes (r 32) (unless (= (aref (ppu-vr *fc-a*) r) (aref (ppu-vr *fc-b*) r)) (setq same nil)))
                (setq runs (+ runs 1))
                (unless (and same (= na nb)) (setq wrong (+ wrong 1)))
                (when (= nj 1) (setq steps (wrap 64 (+ steps (- (aref *rec-interp-counts* index) s0)))))))))))
    (host-write-string "vmaddfp: ") (host-write-udec runs) (host-write-string " runs, ") (host-write-udec wrong)
    (host-write-string " wrong, interpreted ") (host-write-udec (if (= whole 1) steps 0))
    (host-newline)
    (wrap 64 (+ wrong (if (= whole 1) steps 0)))))

(defmacro fc-load (&rest program)
  (let ((words (append (ppu-assemble program +org+) '(0))))
    `(progn
       (rec-reset)
       ,@(loop for w in words for i from 0 collect `(mem-write 32 ,(+ +org+ (* 4 i)) ,w)))))

(defmacro fv-all ()
  "a block of vmaddfps whose registers are each read and written more than once -> what was wrong"
  (let ((n 12))
    `(progn
       (fc-load ,@(loop for i below n collect `(vmaddfp ,(+ 4 i) ,(+ 1 (mod i 3)) ,(+ 1 (mod (+ i 1) 3)) ,(+ 1 (mod (+ i 2) 3))))
                ,@(loop for i below n collect `(vmaddfp ,(+ 4 i) ,(+ 4 i) ,(+ 4 (mod (+ i 1) n)) ,(+ 1 (mod i 3)))))
       (host-write-string ,(format nil "plans: vmaddfp's leave ~:[something~;nothing~]" (isel::fpcold-whole-p 'isa.ppc::vmaddfp)))
       (host-newline)
       (fv-check ,(insn-index (find-insn 'isa.ppc::ppu 'isa.ppc::vmaddfp)) ,(if (isel::fpcold-whole-p 'isa.ppc::vmaddfp) 1 0)))))

(defmacro fc-all ()
  `(progn
     ,@(loop for (insn operands kind) in isel::*fpcold-floats*
             for name = (string-downcase (symbol-name insn))
             for args = (loop for f from 1 to operands collect f)
             for index = (insn-index (find-insn 'isa.ppc::ppu insn))
             for each = (isel::fpcold-cases insn)
             for cases = (loop for c in each for rn from 0 sum (ash c (* 2 rn)) into all
                              finally (return (+ all (if (>= (first each) 3) 0 (ash (or kind 0) 8)))))
             collect `(progn
                        ;; the plain form over its first operand, its FPSCR kept, a pointer moved around it, then over its
                        ;; last one with that result as an operand: a plan that loads a source again reads the old value
                        (fc-load (addi 7 7 1) (,insn 1 ,@args) (fmr 4 1) (mffs 5) (addi 7 7 2)
                                 (,insn ,operands ,@args) (fmr 6 ,operands) (addi 7 7 4))
                        (fc-values-loop ,name ,index ,cases ,operands)
                        ;; the record form
                        (fc-load (addi 7 7 1) (,(intern (format nil "~A." (symbol-name insn)) :rec) 4 ,@args) (mffs 5) (addi 7 7 2))
                        (fc-values-loop ,(format nil "~A." name) ,index ,cases ,operands)
                        (fc-load top (lfd 1 0 5) (lfd 2 8 5) (addi 5 5 16) (,insn 4 ,@args) (mffs 5) (stfd 4 0 6) (stfd 5 8 6)
                                 (addi 6 6 16) (bdnz top))
                        (dotimes (s (length *fc-fpscrs*)) (fc-loop-check ,name ,index ,cases (aref *fc-fpscrs* s)))
                        (fc-load ,@(loop repeat (- +rec-max-insns+ 1) collect `(,insn 4 ,@args)))
                        (fc-long-check ,name ,index ,cases)
                        (host-write-string ,(format nil "~A: " name))
                        (host-write-udec (aref *fc-n* 0)) (host-write-string " runs, ")
                        (host-write-udec (aref *fc-n* 1)) (host-write-string " exact zeros, ")
                        (host-write-udec (aref *fc-n* 2)) (host-write-string " ordinary results, ")
                        (host-write-udec (aref *fc-n* 3)) (host-write-string " wrong, interpreted ")
                        (host-write-udec (aref *fc-n* 4)) (host-write-string " and ") (host-write-udec (aref *fc-n* 5))
                        (host-write-string ", loops ") (host-write-udec (aref *fc-n* 6))
                        (host-newline)
                        (setq wrong (wrap 64 (+ wrong (aref *fc-n* 3) (aref *fc-n* 4) (aref *fc-n* 5) (aref *fc-n* 6))))
                        (dotimes (i 7) (setf (aref *fc-n* i) 0))
                        ;; how many cases this processor's plans have for each RN
                        (host-write-string ,(format nil "plans: ~A has ~{~D~^ ~} trapped" name each))
                        (host-newline)))))

(define-entry main "main" ()
  (let ((wrong 0))
    (declare (type u64 wrong))
    (fc-all)
    (setq wrong (wrap 64 (+ wrong (fv-all))))
    (host-write-string (if (= wrong 0) "ok" "FAIL"))
    (host-newline)
    (if (= wrong 0) 0 1)))
