;; The PS1's R3000A recompiled (src/rec/mips.lisp, cpuloop.lisp: blocks of x86-64 code from the isel's plans,
;; src/isel/mipsx86.lisp) against its interpreter, on the PS1 machine itself (src/sys/ps1): the same programs
;; run by the machine's run loop with the recompiler off (every instruction stepped, as an interpreted build) and
;; on, from the same state, must end in the same state and at the same time: the CPU (its registers, the load in
;; flight, the delay slot's marks, COP0's SR, Cause and EPC), the clock (*NOW*, the multiplier's and the GTE's busy
;; times), the instruction count, the instruction cache's tags and the data the programs wrote.
;;
;; The programs: straight code at 80010000h (KSEG0, cached) or A0010000h (KSEG1, uncached: 7 cycles a fetch, so the
;; event bound refuses more blocks), ending in a jump back to its start, run for a fixed count of instructions
;; with the machine's events (the video beam, the timers) between. Draw from the R3000A description, with
;; loads at r29 (RAM, 80040000h, aligned and at times not: an address
;; error) and at r28 (the scratchpad, 1F800000h: the interpreter's way), I_STAT at r27 (1F801000h: a device, which
;; the block leaves before), stores at r29, LWL and LWR (they merge with the load in flight), the multiplier (its
;; waits), ADD, ADDI and SUB (an overflow at times), forward branches and jumps of 1 to 4 words (never in a delay
;; slot), random register fields (r0 among them, and equal fields) of r1 to r25, random immediates. The registers
;; start as random 32-bit values. The exception handler at 80000080h returns past the instruction that raised
;; (its MFC0 lands after the NOP, its ADDIU then reads it), with RFE in JR's delay slot. Then a program that
;; rewrites an instruction of its own loop each time round (a store into translated code: the block leaves, its
;; line's blocks are dropped and made again from the new word), and one whose loop rewrites a block that a block of
;; another line goes on into (the blocks link: the cell that names the dropped block is emptied, or the old code
;; runs). Each line says how many times blocks were entered from the run loop and how many of those runs went on
;; into another block through a link: a run of linked blocks is charged its cycles block after block, the cache's
;; tags as they go, and an interpreted instruction in a later block of the run finds them charged before it.
;; The programs are r3kprog.lisp's, loaded before this.
(in-package :rec)

(defun machine-start (pc k)
  "the machine reset, the handler, the data and the scratchpad written, the CPU at PC with program K's registers
   (K -1: zero), HI, LO, the load in flight, COP0's BadVAddr, Cause and EPC and the last step's charge zero,
   kernel mode, interrupts off, the instruction cache on"
  (declare (type u32 pc) (type s32 k))
  (let ((cpu sys.ps1::*cpu*))
    (sys.ps1::ps1-reset)
    (rec-reset)
    (setq sys.ps1::*cache-ctl* #x804)
    (put-handler)
    (dotimes (i 256) (isa.mips::mips-bus-write32 (+ #x80000000 +data+ (* 4 i)) (wrap 32 (* (+ i 1) #x9E3779B9))))
    (dotimes (i 256) (isa.mips::mips-bus-write32 (+ #x1F800000 (* 4 i)) (wrap 32 (* (+ i 7) #x7F4A7C15))))
    (isa.mips::mips-reset cpu pc)
    ;; what neither reset sets: each arm starts from the same state, not the one the run before it left
    ;; Enable the GTE for random programs so its instructions run instead of trapping.
    (setf (aref (isa.mips::mips-cop0 cpu) 12) (if (< k 0) 0 #x40000000)
          (aref (isa.mips::mips-cop0 cpu) 8) 0 (aref (isa.mips::mips-cop0 cpu) 13) 0 (aref (isa.mips::mips-cop0 cpu) 14) 0
          (isa.mips::mips-hi cpu) 0 (isa.mips::mips-lo cpu) 0 (isa.mips::mips-ldv cpu) 0 (isa.mips::mips-lfv cpu) 0)
    ;; the last step's charge, which each step sets anew (sched.lisp PS1-CPU-STEP): as a step leaves it
    (setq sys.ps1::*fetch-cycles* 1 sys.ps1::*data-cycles* 0 sys.ps1::*fetch-word* 0)
    (dotimes (i 32)
      (setf (aref (isa.mips::mips-cop2d cpu) i) 0 (aref (isa.mips::mips-cop2c cpu) i) 0
            (aref (isa.mips::mips-gpr cpu) i) (if (< k 0) 0 (aref *init* (+ (* 32 k) i)))))
    (setf (aref (isa.mips::mips-gpr cpu) 0) 0
          (aref (isa.mips::mips-gpr cpu) 26) 0
          (aref (isa.mips::mips-gpr cpu) 27) #x1F801000
          (aref (isa.mips::mips-gpr cpu) 28) #x1F800000
          (aref (isa.mips::mips-gpr cpu) 29) (+ #x80000000 +data+))
    nil))

(defun machine-run (n)
  "the machine's run loop (sys.ps1's PS1-RUN, without its HLE) until the first event due after N instructions ran:
   where its instruction limit stops it (PS1-LIMITS)"
  (declare (type u64 n))
  (loop
    (when (>= sys.ps1::*now* sys.ps1::*next-event*)
      (sys.ps1::run-events)
      (when (>= sys.ps1::*insns* n) (return)))
    (sys.ps1::ps1-cpu-run sys.ps1::*cpu*))
  nil)

(defun mix (h x)
  (declare (type u64 h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

;; the state compared, a part a value: the CPU's registers, its other slots, the clock, the cache's tags, the data
(defconstant +parts+ 60)
(declaim (type (simple-array u64 (60)) *got* *was*))
(defparameter *got* (make-array 60 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *was* (make-array 60 :element-type '(unsigned-byte 64) :initial-element 0))
;; each arm's state as it starts, which must be the same: what an arm leaves must not reach the next
(declaim (type (simple-array u64 (60)) *start-was* *start-got*))
(defparameter *start-was* (make-array 60 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *start-got* (make-array 60 :element-type '(unsigned-byte 64) :initial-element 0))

(defun state-parts ()
  "*GOT* = the state, a part a value: 0-31 the GPRs, then hi lo pc npc nnpc ldr ldv lfr lfv bd bt jmp exc, COP0's 8
   12 13 14, now insns muldiv-free gte-free fetch-cycles data-cycles fetch-word, the tags, the data, the scratchpad, the GTE"
  (let ((cpu sys.ps1::*cpu*) (h 0))
    (declare (type u64 h))
    (dotimes (i 32) (setf (aref *got* i) (aref (isa.mips::mips-gpr cpu) i)))
    (setf (aref *got* 32) (isa.mips::mips-hi cpu) (aref *got* 33) (isa.mips::mips-lo cpu)
          (aref *got* 34) (isa.mips::mips-pc cpu) (aref *got* 35) (isa.mips::mips-npc cpu)
          (aref *got* 36) (isa.mips::mips-nnpc cpu) (aref *got* 37) (isa.mips::mips-ldr cpu)
          (aref *got* 38) (isa.mips::mips-ldv cpu) (aref *got* 39) (isa.mips::mips-lfr cpu)
          (aref *got* 40) (isa.mips::mips-lfv cpu) (aref *got* 41) (isa.mips::mips-bd cpu)
          (aref *got* 42) (isa.mips::mips-bt cpu) (aref *got* 43) (isa.mips::mips-jmp cpu)
          (aref *got* 44) (isa.mips::mips-exc cpu) (aref *got* 45) (aref (isa.mips::mips-cop0 cpu) 8)
          (aref *got* 46) (aref (isa.mips::mips-cop0 cpu) 12) (aref *got* 47) (aref (isa.mips::mips-cop0 cpu) 13)
          (aref *got* 48) (aref (isa.mips::mips-cop0 cpu) 14) (aref *got* 49) sys.ps1::*now*
          (aref *got* 50) sys.ps1::*insns* (aref *got* 51) sys.ps1::*muldiv-free*
          (aref *got* 52) sys.ps1::*gte-free* (aref *got* 53) sys.ps1::*fetch-cycles*
          (aref *got* 54) sys.ps1::*data-cycles* (aref *got* 55) sys.ps1::*fetch-word*)
    (dotimes (i 256) (setq h (mix h (aref sys.ps1::*itag* i))))
    (setf (aref *got* 56) h h 0)
    (dotimes (i 256) (setq h (mix h (isa.mips::mips-bus-read32 (+ #x80000000 +data+ (* 4 i))))))
    (setf (aref *got* 57) h h 0)
    (dotimes (i 256) (setq h (mix h (isa.mips::mips-bus-read32 (+ #x1F800000 (* 4 i))))))
    (setf (aref *got* 58) h h 0)
    (dotimes (i 32)
      (setq h (mix h (aref (isa.mips::mips-cop2d cpu) i)))
      (setq h (mix h (aref (isa.mips::mips-cop2c cpu) i))))
    (setf (aref *got* 59) h))
  nil)

;; the data's words as the interpreter left them, to name the first that a recompiled run left otherwise
(declaim (type (simple-array u32 (256)) *data-was*))
(defparameter *data-was* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))

(defun data-word (i)
  (declare (type u32 i))
  (isa.mips::mips-bus-read32 (+ #x80000000 +data+ (* 4 i))))

(defun say-data ()
  "the first word of the data that differs, its offset and both values, interpreted then recompiled"
  (dotimes (i 256)
    (unless (= (aref *data-was* i) (data-word i))
      (host-write-string ", the first at +") (host-write-hex (* 4 i) 3) (host-write-string " ")
      (host-write-hex (aref *data-was* i) 8) (host-write-string "/") (host-write-hex (data-word i) 8)
      (return-from say-data nil)))
  nil)

(defun parts-hash (a)
  (declare (type (simple-array u64 (60)) a))
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i +parts+) (setq h (mix h (aref a i))))
    h))

(defun say-part (i)
  "the name of part I (STATE-PARTS)"
  (declare (type u32 i))
  (cond ((< i 32) (host-write-string "r") (host-write-dec i))
        ((= i 32) (host-write-string "hi")) ((= i 33) (host-write-string "lo")) ((= i 34) (host-write-string "pc"))
        ((= i 35) (host-write-string "npc")) ((= i 36) (host-write-string "nnpc")) ((= i 37) (host-write-string "ldr"))
        ((= i 38) (host-write-string "ldv")) ((= i 39) (host-write-string "lfr")) ((= i 40) (host-write-string "lfv"))
        ((= i 41) (host-write-string "bd")) ((= i 42) (host-write-string "bt")) ((= i 43) (host-write-string "jmp"))
        ((= i 44) (host-write-string "exc")) ((= i 45) (host-write-string "badvaddr")) ((= i 46) (host-write-string "sr"))
        ((= i 47) (host-write-string "cause")) ((= i 48) (host-write-string "epc")) ((= i 49) (host-write-string "now"))
        ((= i 50) (host-write-string "insns")) ((= i 51) (host-write-string "muldiv-free"))
        ((= i 52) (host-write-string "gte-free")) ((= i 53) (host-write-string "fetch-cycles"))
        ((= i 54) (host-write-string "data-cycles")) ((= i 55) (host-write-string "fetch-word"))
        ((= i 56) (host-write-string "tags")) ((= i 57) (host-write-string "data"))
        ((= i 58) (host-write-string "scratchpad")) (t (host-write-string "gte")))
  nil)

(defun arm (pc from n k on)
  "the program of the N words of *WORDS* from FROM at PC, with program K's registers, run with the recompiler ON
   or off: its state in *GOT*"
  (declare (type u32 pc from n on) (type s32 k))
  (machine-start pc k)
  (put-program pc from n)
  (state-parts)
  (dotimes (i +parts+) (setf (aref (if (= on 0) *start-was* *start-got*) i) (aref *got* i)))
  (setq *rec-enabled* on)
  (machine-run +steps+)
  (setq *rec-enabled* 1)
  (state-parts))

(defun compare (pc from n k)
  "the program (ARM's) interpreted, then recompiled: the state's hash, and whether they agree, else each part that
   differs, interpreted then recompiled; first each part they started with that differs (START DIFFERS)"
  (declare (type u32 pc from n) (type s32 k))
  (arm pc from n k 0)
  (dotimes (i +parts+) (setf (aref *was* i) (aref *got* i)))
  (dotimes (i 256) (setf (aref *data-was* i) (data-word i)))
  (let ((e0 (rec-entered)) (l0 (rec-linked)) (same t))
    (declare (type u64 e0 l0))
    (arm pc from n k 1)
    (dotimes (i +parts+) (unless (= (aref *was* i) (aref *got* i)) (setq same nil)))
    (dotimes (i +parts+)
      (unless (= (aref *start-was* i) (aref *start-got* i))
        (setq same nil)
        (host-write-string ": START DIFFERS ") (say-part i) (host-write-string " ")
        (host-write-hex (aref *start-was* i) 8) (host-write-string "/") (host-write-hex (aref *start-got* i) 8)))
    (host-write-string ": state ")
    (host-write-hex (parts-hash *was*) 16)
    (host-write-string ", pc ") (host-write-hex (aref *was* 34) 8)
    (host-write-string ", insns ") (host-write-udec (aref *was* 50))
    (host-write-string ", now ") (host-write-udec (aref *was* 49))
    (if same
        (progn (host-write-string ": same, entered ") (host-write-udec (- (rec-entered) e0))
               (host-write-string " times, ") (host-write-udec (- (rec-linked) l0)) (host-write-string " through links"))
        (progn
          (host-write-string ": DIFFER")
          (dotimes (i +parts+)
            (unless (= (aref *was* i) (aref *got* i))
              (host-write-string " ") (say-part i) (host-write-string " ")
              (host-write-hex (aref *was* i) 8) (host-write-string "/") (host-write-hex (aref *got* i) 8)))
          (say-data)))
    (host-newline)))

(defun check-slot-ovf-prog (name pc words n r6 r9 r15)
  "run a short program catching dirty-register flush and EPC/Cause.BD on a trapping delay slot
   both interpreted and recompiled, stopping at the exception vector (#x80000080) and comparing
   all 60 state parts (all 32 GPRs, EPC, Cause, SR, clock, tags, data); silent on match, 1 on diff"
  (declare (type string name) (type u32 pc n r6 r9 r15) (type (simple-array u32 (8)) words))
  (let ((cpu sys.ps1::*cpu*) (ok 0))
    (declare (type u32 ok))
    (dotimes (arm-i 2)
      (machine-start pc -1)
      ;; Loop at #x80000080 so EPC, Cause.BD/ExcCode, SR, and all GPRs stay intact at trap entry
      (isa.mips::mips-bus-write32 #x80000080 #x08000020)
      (isa.mips::mips-bus-write32 #x80000084 0)
      (dotimes (i n) (isa.mips::mips-bus-write32 (+ pc (* 4 i)) (aref words i)))
      (setf (aref (isa.mips::mips-gpr cpu) 6) r6
            (aref (isa.mips::mips-gpr cpu) 9) r9
            (aref (isa.mips::mips-gpr cpu) 15) r15)
      (setq *rec-enabled* arm-i)
      (machine-run 10)
      (setq *rec-enabled* 1)
      (state-parts)
      (when (= arm-i 0)
        (dotimes (i +parts+) (setf (aref *was* i) (aref *got* i)))))
    (unless (= (logand (aref *got* 47) #x8000007C) #x80000030)
      (setq ok 1)
      (host-write-string "slot-ovf ") (host-write-string name)
      (host-write-string " cause ") (host-write-hex (aref *got* 47) 8) (host-newline))
    (dotimes (i +parts+)
      (unless (= (aref *was* i) (aref *got* i))
        (setq ok 1)
        (host-write-string "slot-ovf ") (host-write-string name) (host-write-string " DIFFER ")
        (say-part i) (host-write-string " ") (host-write-hex (aref *was* i) 8)
        (host-write-string "/") (host-write-hex (aref *got* i) 8) (host-newline)))
    ok))

(defun check-slot-overflow-flush ()
  "regression checks for delay-slot overflow register flush + EPC/Cause.BD on x86-64 and i386"
  (let ((w (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
        (rc 0))
    (declare (type (simple-array u32 (8)) w) (type u32 rc))
    ;; 1. LB r14, 0x1DE(r29); BLTZAL r14, +3; ADD r14, r31, r6 (slot reads new r31, writes branch reg, overflows)
    (setf (aref w 0) #x83AE01DE (aref w 1) #x05D00003 (aref w 2) #x03E67020
          (aref w 3) 0 (aref w 4) #x08004000 (aref w 5) 0 (aref w 6) 0 (aref w 7) 0)
    (setq rc (logior rc (check-slot-ovf-prog "bltzal" #x80010000 w 6 #x80000001 0 0)))
    ;; 2. JAL +4; NOP; J .; NOP; ORI r11, r11, 0xFFFD; JR r31; ADD r9, r9, r15 (dirty r11 flush + JR slot overflow)
    (setf (aref w 0) #x0C004004 (aref w 1) 0 (aref w 2) #x08004002 (aref w 3) 0
          (aref w 4) #x356BFFFD (aref w 5) #x03E00008 (aref w 6) #x012F4820 (aref w 7) 0)
    (setq rc (logior rc (check-slot-ovf-prog "jal-jr" #x80010000 w 8 0 #x80000003 #x80000001)))
    rc))

(defun check-scratchpad-rmw ()
  "regression check: PS1 scratchpad SWL/SWR across all 4 byte offsets (KUSEG and KSEG0) plus RAM must match
   the interpreter on all 60 state parts including *now* and *data-cycles* (0 waitstates on scratchpad)"
  (let ((pc #x80022000)
        (words (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0))
        (rc 0) (fb0 0) (e0 0))
    (declare (type u32 pc rc) (type u64 fb0 e0) (type (simple-array u32 (12)) words))
    (setf (aref words 0) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swl :rt 1 :rs 28 :imm 0)
          (aref words 1) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swr :rt 2 :rs 28 :imm 1)
          (aref words 2) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swl :rt 3 :rs 28 :imm 2)
          (aref words 3) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swr :rt 4 :rs 28 :imm 3)
          (aref words 4) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swl :rt 5 :rs 28 :imm 4)
          (aref words 5) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swr :rt 6 :rs 28 :imm 7)
          (aref words 6) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swl :rt 7 :rs 25 :imm 8)
          (aref words 7) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swr :rt 8 :rs 25 :imm 11)
          (aref words 8) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swl :rt 9 :rs 29 :imm 0)
          (aref words 9) #.(isa-encode 'isa.mips::r3000a 'isa.mips::swr :rt 10 :rs 29 :imm 3)
          (aref words 10) #.(first (isa.mips::mips-assemble :r3000a '((j #x80022000)) #x80022028))
          (aref words 11) 0)
    (dotimes (arm-i 2)
      (machine-start pc 0)
      (setf (aref (isa.mips::mips-gpr sys.ps1::*cpu*) 25) #x9F800000)
      (dotimes (i 12) (isa.mips::mips-bus-write32 (+ pc (* 4 i)) (aref words i)))
      (when (= arm-i 1) (setq fb0 *rec-fallback* e0 (rec-entered)))
      (setq *rec-enabled* arm-i)
      (machine-run 64)
      (setq *rec-enabled* 1)
      (state-parts)
      (when (= arm-i 0)
        (dotimes (i +parts+) (setf (aref *was* i) (aref *got* i)))))
    (dotimes (i +parts+)
      (unless (= (aref *was* i) (aref *got* i))
        (setq rc 1)
        (host-write-string "scratchpad-rmw DIFFER ") (say-part i) (host-write-string " ")
        (host-write-hex (aref *was* i) 8) (host-write-string "/") (host-write-hex (aref *got* i) 8)
        (host-newline)))
    ;; a 64-bit host steps none of them, unless its tiles cover no SWL at all: said, for it is slow
    (when (and (= (rec-word-bits) 64) (= (rec-store-bits (aref words 0)) 0))
      (host-write-string "scratchpad-rmw: this host has no plan for SWL: interpreted") (host-newline))
    (when (or (= (- (rec-entered) e0) 0)
              (and (= (rec-word-bits) 64) (/= (rec-store-bits (aref words 0)) 0) (/= (- *rec-fallback* fb0) 0)))
      (setq rc 1)
      (host-write-string "scratchpad-rmw unexpected exec entered ")
      (host-write-udec (- (rec-entered) e0))
      (host-write-string " fallback ") (host-write-udec (- *rec-fallback* fb0))
      (host-newline))
    rc))

;; Each command of the GTE, native against interpreted.  A program is one command eight times, of random fields, each
;; followed by a read of FLAG that r2 collects (OR) and r3 adds up; it runs from +GTE-SETS+ random states of the unit's
;; registers (of random sizes, so that some saturate and some do not), then with SR.CU2 off, where every one traps and
;; none may change the unit
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *gte-commands*
    (loop for insn in (isa-insn-list 'isa.mips::r3000a)
          for bits = (isa.mips::mips-encoding (insn-name insn) :r3000a)
          when (and bits (eql 0 (search "0100101" bits)) (not (eq (insn-name insn) 'isa.mips::c2)))
            collect insn)))

(defmacro define-gte-programs ()
  (let* ((org #x80024000) (sets 6)
         (progs (loop for insn in *gte-commands*
                      collect (append
                               (loop repeat 8
                                     collect (apply #'isa-encode 'isa.mips::r3000a (insn-name insn)
                                                    (loop for (f nil w) in (insn-fields insn)
                                                          append (list (intern (symbol-name f) :keyword) (lcg (ash 1 w)))))
                                     append (isa.mips::mips-assemble :r3000a '((cfc2 1 31) (sll 0 0 0) (or 2 2 1) (addu 3 3 1)) 0))
                               (isa.mips::mips-assemble :r3000a `((j ,org) (sll 0 0 0)) (+ org 160)))))
         (words (apply #'append progs))
         (regs (loop repeat (* 64 sets) collect (ash (lcg (ash 1 32)) (- (lcg 28))))))
    `(progn
       (defconstant +gte-org+ ,org)
       (defconstant +gte-sets+ ,sets)
       (defconstant +gte-n+ ,(length progs))
       (defconstant +gte-len+ ,(length (first progs)))
       (declaim (type (simple-array u32 (,(length words))) *gte-words*) (type (simple-array u32 (,(length regs))) *gte-regs*))
       (defparameter *gte-words* (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))
       (defparameter *gte-regs* (make-array ,(length regs) :element-type '(unsigned-byte 32) :initial-contents ',regs))
       (defun say-gte-command (k)
         (declare (type u32 k))
         (cond ,@(loop for insn in *gte-commands* for k from 0
                       collect `((= k ,k) (host-write-string ,(string-downcase (symbol-name (insn-name insn)))))))
         nil))))

(define-gte-programs)

(defun gte-arm (k set sr on)
  "program K from state SET of the unit under SR, with the recompiler ON or off: its state in *GOT*"
  (declare (type u32 k set sr on))
  (let ((cpu sys.ps1::*cpu*))
    (machine-start +gte-org+ -1)
    (dotimes (i +gte-len+)
      (isa.mips::mips-bus-write32 (+ +gte-org+ (* 4 i)) (aref *gte-words* (+ (* k +gte-len+) i))))
    (setf (aref (isa.mips::mips-cop0 cpu) 12) sr)
    ;; by the unit's own writes, which keep each register to its width; IRGB (28) first, for it writes IR1 to IR3
    (isa.mips::gte-write cpu 28 (aref *gte-regs* (+ (* 64 set) 28)))
    (dotimes (r 64)
      (unless (= r 28)
        (isa.mips::gte-write cpu r (aref *gte-regs* (+ (* 64 set) r)))))
    (setq *rec-enabled* on)
    (machine-run 400)
    (setq *rec-enabled* 1)
    (state-parts)))

(defun check-gte ()
  "each command's line: the FLAG bits it set, and whether both ways agree on every part of the state; 1 if one does not"
  (let ((rc 0))
    (declare (type u32 rc))
    (dotimes (k +gte-n+)
      (let ((flags 0) (same t) (e0 0))
        (declare (type u32 flags) (type u64 e0))
        (dotimes (j (* 2 +gte-sets+))
          (let ((set (ash j -1)) (sr (if (= (logand j 1) 0) #x40000000 0)))
            (declare (type u32 set sr))
            (gte-arm k set sr 0)
            (dotimes (i +parts+) (setf (aref *was* i) (aref *got* i)))
            (setq flags (logior flags (wrap 32 (aref *was* 2))) e0 (rec-entered))
            (gte-arm k set sr 1)
            (dotimes (i +parts+)
              (unless (= (aref *was* i) (aref *got* i))
                (setq same nil rc 1)
                (host-write-string "gte ") (say-gte-command k)
                (host-write-string (if (= sr 0) " with the unit off" ""))
                (host-write-string " set ") (host-write-udec set)
                (host-write-string " DIFFER ") (say-part i) (host-write-string " ")
                (host-write-hex (aref *was* i) 8) (host-write-string "/") (host-write-hex (aref *got* i) 8)
                (host-newline)))
            (when (= (- (rec-entered) e0) 0) (setq rc 1 same nil) (host-write-string "gte: no block entered") (host-newline))))
        (host-write-string "gte ") (say-gte-command k)
        (host-write-string ": FLAG bits ") (host-write-hex flags 8)
        (host-write-string (if same ", same" ", DIFFER"))
        (host-newline)))
    rc))

(defun kept-empty ()
  (dotimes (i +rec-kept-index+) (setf (aref *rec-kept-index* i) 0))
  (setf (aref *rec-kept-ready* 0) 1)    ; nothing is read from the disk
  (setq *rec-kept-used* +rec-kept-head+ *rec-kept-n* 0 *rec-kept-dirty* 0)
  nil)

(defun rec-kept-part-out (part)
  "the test's records stay in memory"
  (declare (type u32 part) (ignore part))
  nil)

(defun kept-programs (what)
  "the programs in the modes that the block kept and the block made may differ in, from blocks that are WHAT"
  (declare (type string what))
  (host-write-string what) (host-write-string ": prog 0") (compare (+ #x80000000 +org+) 0 +rlen+ 0)
  (host-write-string what) (host-write-string ": a loop rewritten from another line")
  (compare #x80014000 +selfmod-far-at+ +selfmod-far-len+ -1)
  (host-write-string what) (host-write-string ": both sides of a branch")
  (compare #x80018000 +two-ways-at+ +two-ways-len+ -1)
  nil)

(defun test-kept ()
  "a guest through block.lisp's hooks with its translations kept (kept.lisp): made, taken, and made again and compared"
  (kept-empty)
  (setq *rec-stack-check* 0 *rec-kept-on* 1)
  (kept-programs "kept, made")
  (let ((made *rec-kept-n*) (hits *rec-kept-hits*) (blocks *rec-blocks*) (taken 0))
    (declare (type u32 made) (type u64 hits blocks taken))
    (kept-programs "kept, taken")
    (setq taken (- *rec-kept-hits* hits) blocks (- *rec-blocks* blocks))
    (setq *rec-kept-on* 2 *rec-kept-differ* 0)
    (kept-programs "kept, compared")
    (host-write-string "kept: ") (host-write-udec made) (host-write-string " made, ") (host-write-udec taken)
    (host-write-string " of ") (host-write-udec blocks) (host-write-string " taken, ") (host-write-udec *rec-kept-differ*)
    (host-write-string " differ; not kept: ") (host-write-udec *rec-kept-hosts*) (host-write-string " host address, ")
    (host-write-udec *rec-kept-callee*) (host-write-string " callee, ") (host-write-udec *rec-kept-faults*)
    (host-write-string " fault table, ") (host-write-udec *rec-kept-long*) (host-write-string " long")
    (host-newline))
  ;; the cycles of --cpi are in the exits' code: a run with others reads other files
  (let ((was sys.ps1::*cpi*) (key (rec-kept-host)))
    (declare (type u32 was) (type u64 key))
    (setq sys.ps1::*cpi* (+ was 1))
    (host-write-string (if (= (rec-kept-host) key) "kept: another --cpi, the same files" "kept: another --cpi, other files"))
    (setq sys.ps1::*cpi* was)
    (host-newline))
  (setq *rec-kept-on* 0)
  nil)

(defmacro test-kept-unless-bytes ()
  "rec_bytes_r3000a hashes what the emitters write: blocks kept and made again are the same lines once more"
  (unless (boundp '*bytes-at*) '(test-kept)))

(define-entry main "main" ()
  ;; The decoded NOP must have an entry of its own, even on a model with slot state.
  (when (= (rec-step-address 0) (entry-address rec-step))
    (host-write-string "decoded instruction uses the full step")
    (return-from main 1))
  ;; a call into C from a block on a misaligned stack stops at its INT3 (emit.lisp), whatever the C compiler
  (setq *rec-stack-check* 1)
  (dotimes (k +nprogs+)
    (host-write-string "prog ") (host-write-dec k)
    (compare (if (= (mod k 3) 2) (+ #xA0000000 +org+) (+ #x80000000 +org+)) (* k +rlen+) +rlen+ k))
  (host-write-string "self-modifying loop")
  (compare #x80012000 +selfmod-at+ +selfmod-len+ -1)
  (host-write-string "a loop rewritten from another line")
  (compare #x80014000 +selfmod-far-at+ +selfmod-far-len+ -1)
  (host-write-string "the stack")
  (compare #x80016000 +stack-at+ +stack-len+ -1)
  (host-write-string "both sides of a branch")
  (compare #x80018000 +two-ways-at+ +two-ways-len+ -1)
  (host-write-string "the cache isolated")
  (compare #x8001A000 +isolated-at+ +isolated-len+ -1)
  (host-write-string "interrupts")
  (compare #xA001C000 +interrupts-at+ +interrupts-len+ -1)
  (host-write-string "loads after a DMA burst")
  (compare #x8001E000 +burst-at+ +burst-len+ -1)
  (host-write-string "the ends of the plain memory")
  (compare #x80020000 +edges-at+ +edges-len+ -1)
  (host-write-string "the multiplier, cached")
  (compare #x80022000 +muldiv-at+ +muldiv-len+ -1)
  (host-write-string "the multiplier, uncached")
  (compare #xA0022000 +muldiv-at+ +muldiv-len+ -1)
  (host-write-string "blocks ") (host-write-udec *rec-blocks*)
  (host-newline)
  (host-write-string "instructions native ") (host-write-udec *rec-native*)
  (host-newline)
  (host-write-string "instructions fallback ") (host-write-udec *rec-fallback*)
  (host-newline)
  (rec-say-left)
  (host-write-string "branches ") (host-write-udec *rec-branches*)
  (host-write-string " (native slots ") (host-write-udec *rec-slots-native*) (host-write-string ")")
  (host-write-string "; device exits ") (host-write-udec *rec-io-exits*)
  (host-write-string ", lines dropped ") (host-write-udec *rec-dropped*)
  (host-write-string ", stepped for an event ") (host-write-udec *rec-worst-steps*)
  (host-write-string ", cells emptied for a dropped block ") (host-write-udec *rec-unlinked*)
  (host-newline)
  (host-write-string "through sp: loads ") (host-write-udec *rec-sp-loads*)
  (host-write-string ", stores ") (host-write-udec *rec-sp-stores*)
  (host-write-string " direct, ") (host-write-udec *rec-sp-generic*)
  (host-write-string " generic; sp ranges changed ") (host-write-udec *rec-sp-switches*)
  (host-newline)
  (unless (= (check-slot-overflow-flush) 0)
    (return-from main 1))
  (unless (= (check-scratchpad-rmw) 0)
    (return-from main 1))
  (unless (= (check-gte) 0)
    (return-from main 1))
  (test-kept-unless-bytes))

#-ctil (main)
