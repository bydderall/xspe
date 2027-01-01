;;;; n64.lisp - the N64's VR4300 recompiled: its code and RDRAM in the map, the step entry, the run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4379): a machine's glue to its recompiler. Wanted: one form, as DEFINE-REC-M68K-MACHINE is.
;;;;
;;;; The machine's part of the VR4300's recompiler (the MIPS glue is
;;;; mips.lisp, loaded before this). A block runs only from KSEG0 or KSEG1
;;;; code in RDRAM (an address whose physical one the CPU's mapping does not
;;;; change) and marks the 256-byte lines it read (sys.n64's *CODE-LINES*):
;;;; a write to one drops the blocks that may hold it before the next block
;;;; runs (REC-CODE-CHECK). The run loop (sys.n64's CPU-STEPS, redefined
;;;; here) steps the instructions no block holds, and one in a delay slot
;;;; when it starts there (bd), so Count is exact when an MFC0 reads it.
;;;; The blocks link (block.lisp's header): a block's normal end goes on into
;;;; the next within the run loop's budget, as REC-RUN-BLOCKS would run it,
;;;; since a normal end leaves what it asks before the next block: no
;;;; instruction to step (a device access leaves the block before it), no
;;;; delay slot, no exception and no interrupt to take (an interpreted
;;;; instruction that raises one leaves), RDRAM code (a linked block was made
;;;; at the loop's pc). A self-loop's block is never gone on into: the loop
;;;; runs it at once (REC-SELF-LOOP), and fills no cell at its pc.

(in-package :rec)

(defun rec-phys (pc)
  "the physical address of PC when it is KSEG0 or KSEG1 code in RDRAM, else
   #xFFFFFFFF. An unaligned PC is not code: its fetch raises an address
   error (the interpreter's), and no block starts there"
  (declare (type u64 pc))
  (let ((p (logand pc #x1FFFFFFF)))
    (if (and (>= pc #x80000000) (< pc #xC0000000) (< p sys.n64::*rdram-size*) (= (logand pc 3) 0))
        p
        #xFFFFFFFF)))

(defun rec-fetch (addr)
  "the instruction word at ADDR (a block's: KSEG0 or KSEG1 code in RDRAM); its page marked"
  (declare (type u64 addr))
  (let ((p (rec-phys addr)))
    (if (= p #xFFFFFFFF)
        0
        (progn (sys.n64::code-mark p)
               ;; a libultra function taken over inline: its block is the HLE's call (REC-STEP)
               (if (= (sys.n64.libultra:ultra-inline-site (wrap 32 addr)) 1)
                   sys.n64.libultra:+ultra-word+
                   (isa.mips::mips-bus-read32 p))))))

;; the word at an inline site ends its block: the HLE's call is its one instruction
(defun rec-ends-block-p (insn) (declare (type u32 insn)) (= insn sys.n64.libultra:+ultra-word+))

;;; A call's plan (src/rec/mips.lisp, REC-CALL-DECIDE): libultra's functions' :inline clauses
;;; (src/sys/n64/libultra.lisp, ULTRA-CALL-PLAN), on x86-64. The plan in host code, after the slot,
;;; the guest's registers in the state: each address a sign-extended 32-bit KSEG0 or KSEG1 one whose N
;;; bytes are in RDRAM, a move's destination not inside its source past its start (the guest's
;;; bcopy then copies backwards), else the call (nnpc 1: the jump taken). Then REP STOSB or REP MOVSB
;;; on the host's copy of RDRAM ([membase + physical], the guest's byte order), and the interpreter's
;;; entry for what was written (REC-PLAN-WROTE): the code lines in it, and the block left
;;; if there were any. The call's state otherwise: the link written (the JAL's), pc past the slot.
(defun rec-call-site-plan (target)
  (declare (type u32 target))
  (build-case
    (:rdp-grv 0)
    (t (if (rec-bulk-mem-p) (sys.n64.libultra:ultra-call-plan target) 0))))

(declaim (type (simple-array u32 (8)) *rec-plan-fails*) (type u32 *rec-plan-nfails*))
(defparameter *rec-plan-fails* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
  "the ends of a plan's jumps to the call (REC-EMIT-CALL-PLAN)")
(defparameter *rec-plan-nfails* 0)

(defun rec-plan-fail ()
  "the rel32 jump just emitted goes to the call"
  (setf (aref *rec-plan-fails* *rec-plan-nfails*) *rec-pos*)
  (setq *rec-plan-nfails* (+ *rec-plan-nfails* 1))
  nil)

(defmacro rec-bulk-if (&body forms)
  (when (host-layer (rec-host-key) :bulk-mem) `(progn ,@forms)))

(defun rec-plan-addr (g r n)
  "host register R = the physical address in guest GPR G (from the state), jumping to the call unless its
   N bytes are KSEG0/KSEG1 RDRAM"
  (declare (type u8 g r) (type u64 n) (ignorable g r n))
  (rec-bulk-if
    (rec-load-gpr r g)
    (rec-emit-sext32-guard r (rec-bulk-tmp-reg))
    (rec-plan-fail)
    (rec-emit-range-guard r r #xDFFFFFFF #x80000000 (wrap 32 (- sys.n64::*rdram-size* n)) 1)
    (rec-plan-fail))
  nil)

(defun rec-emit-call-plan (plan n ra)
  (declare (type u64 plan n) (type u32 ra) (ignorable plan n ra))
  (rec-bulk-if
    (let ((kind (ldb (byte 8 0) plan)) (dst (ldb (byte 8 8) plan)) (src (ldb (byte 8 16) plan))
          (fill (ldb (byte 8 32) plan)))
      (declare (type u8 kind dst src fill))
      (setq *rec-plan-nfails* 0)
      (rec-plan-addr dst (rec-bulk-dst-reg) n)
      (when (= kind 2)
        (rec-plan-addr src (rec-bulk-src-reg) n))
      (let ((ov (rec-emit-bulk-mem kind (rec-bulk-dst-reg) (rec-bulk-src-reg) fill n)))
        (declare (type u32 ov))
        (unless (= ov 0)
          (setf (aref *rec-plan-fails* *rec-plan-nfails*) ov)
          (setq *rec-plan-nfails* (+ *rec-plan-nfails* 1))))
      ;; what it wrote: the code lines (REC-PLAN-WROTE), the block left past the slot when it held code
      (n64-rec-extra-entries)
      (rec-emit-fallback ra *rec-insn-index* (logior (ash dst 14) n) (entry-address rec-plan-wrote))
      (rec-store-state-imm (rec-nnpc-off) 32 0)
      (let ((done (rec-emit-skip)))
        (declare (type u32 done))
        (dotimes (k *rec-plan-nfails*) (rec-patch-rel32 (aref *rec-plan-fails* k)))
        ;; the call
        (rec-store-state-imm (rec-nnpc-off) 32 1)
        (rec-patch-rel32 done))))
  nil)

;; A store to RDRAM through KSEG0/KSEG1: native on 64-bit hosts in HLE builds without Voodoo2
;; (LLE needs RDP ninth-bit hidden-write; Voodoo2 needs RV-RDRAM-WRITTEN; MI repeat mode steps
;; via the interpreter in cpu-steps). A marked code line exits to the interpreter.
(defmacro define-n64-ram-write ()
  (if (or (find-package :isa.voodoo) (rec-i386-p))
      '(define-rec-ram-write)
      '(build-case
         (:hle (define-rec-ram-write :sext32 :align (:range #xDFFFFFFF #x80000000 sys.n64::*rdram-size*)
                                     :bswap (:code :sys.n64)))
         (t (define-rec-ram-write)))))
(define-n64-ram-write)

;;; A load from RDRAM. The machine's host map (src/sys/n64/rdram.lisp): a
;;; KSEG0 or KSEG1 address whose physical one is in RDRAM is at guest
;;; memory's host address + (address AND 1FFFFFFFh) (REC-X86-MEM's operand),
;;; its bytes in the guest's order (big-endian): ((va AND DFFFFFFFh) -
;;; 80000000h) below the RDRAM's size selects it. The block tests that the
;;; address is a sign-extended 32-bit one, aligned and in RDRAM, reads and
;;; swaps the bytes. The hosts differ in two places: x86-64 tests the
;;; address whole and reads a doubleword into one register; IA-32 has the
;;; address's low half and the base's guard from the plans
;;; (src/isel/mipsi386.lisp), tests the guard, and reads a doubleword as two
;;; words, the loaded bits' halves (:reg +LOADED-REG+) and (:reg
;;; +LOADED-HIGH-REG+).
(define-rec-ram-read :sext32 :align (:range #xDFFFFFFF #x80000000 sys.n64::*rdram-size*) :bswap)

;; the interpreter for one instruction, called from recompiled code: one
;; step at (mips-pc cpu) (pc, npc and nnpc made exact by the block); true
;; when the block must be left (an exception, the instruction went
;; elsewhere than the next one, it wrote translated code, or an interrupt
;; is to be taken: the run loop takes it before the next step).
(declaim (type u8 *rec-unrun* *rec-step-next*) (type u64 *rec-io-exits*))
(defparameter *rec-unrun* 0 "1: the block left before its last instruction (REC-STEP)")
(defparameter *rec-step-next* 0 "1: the run loop steps the next instruction (one a block left unrun)")
(defparameter *rec-io-exits* 0 "blocks left before a load or store not in RDRAM")
(declaim (type u64 *rec-ultra-inline*))
(defparameter *rec-ultra-inline* 0 "libultra HLE calls made inline, from a block")

(defun rec-io-p (insn cpu)
  "does INSN, a load or store, access anything but RDRAM through KSEG0 or
   KSEG1 (a device, the cartridge, a TLB-mapped address)? (1 from REC-VADDR:
   no access)"
  (declare (type u32 insn) (type isa.mips::mips cpu))
  (let ((v (rec-vaddr insn cpu)))
    (and (/= v 1)
         (or (/= v (wrap 64 (sext 32 v))) (= (rec-phys (wrap 32 v)) #xFFFFFFFF)))))

(defun n64-rec-mode (cpu)
  "the VR4300 block mode from Status (COP0 12): bit 0 = FR (bit 26), bit 1 = CU1 (bit 29)"
  (declare (type isa.mips::mips cpu))
  (let ((st (aref (isa.mips::mips-cop0 cpu) 12)))
    (logior (bit-at st 26) (ash (bit-at st 29) 1))))

(defun n64-rec-key (cpu)
  "block table key: 32-bit PC with VR4300 COP1 mode (CU1, FR) in bits 33..32"
  (declare (type isa.mips::mips cpu))
  (logior (wrap 32 (isa.mips::mips-pc cpu)) (ash (n64-rec-mode cpu) 32)))

(defmacro rec-step-body (form)
  `(let ((pc (isa.mips::mips-pc cpu)) (mode (n64-rec-mode cpu)))
     ;; a device access: the block leaves before it, so that the run loop
     ;; brings time, the RSP and the events up to it first and steps it
     (cond
       ;; an inline site's HLE (src/sys/n64/libultra.lisp): it returns to the caller, the block left; its charge
       ;; beyond this one instruction to the run loop (REC-RUN-BLOCKS). Declined, or the code no longer the
       ;; function's: the guest's own instruction, stepped
       ;; (the reference run of a Lisp, which runs no block, steps with no word: the site then)
       ((or (= insn sys.n64.libultra:+ultra-word+)
            (and (= insn 0) (= (sys.n64.libultra:ultra-inline-site (wrap 32 pc)) 1)))
        (let ((c (sys.n64.libultra:ultra-enter cpu)))
          (declare (type u32 c))
          (if (/= c 0)
              (progn (setq sys.n64.libultra:*ultra-extra* (+ sys.n64.libultra:*ultra-extra* (1- c))
                           *rec-ultra-inline* (+ *rec-ultra-inline* 1))
                     t)
              (progn (isa.mips::vr4300-step cpu)
                     (or (/= (isa.mips::mips-exc cpu) 0) (/= (isa.mips::mips-pc cpu) (wrap 32 (+ pc 4)))
                         (/= (n64-rec-mode cpu) mode)
                         (/= sys.n64::*code-ndirty* 0) (/= sys.n64::*code-overflow* 0)
                         (isa.mips::vr4300-interrupt-p cpu))))))
       ((rec-io-p insn cpu)
        (setq *rec-unrun* 1 *rec-io-exits* (+ *rec-io-exits* 1))
        t)
       (t
        ,form
        (or (/= (isa.mips::mips-exc cpu) 0) (/= (isa.mips::mips-pc cpu) (wrap 32 (+ pc 4)))
            (/= (n64-rec-mode cpu) mode)
            ;; a store into translated code (the next instruction may be new), or
            ;; one that raised an interrupt the CPU takes before the next
            (/= sys.n64::*code-ndirty* 0) (/= sys.n64::*code-overflow* 0)
            (isa.mips::vr4300-interrupt-p cpu))))))

(define-entry rec-step "rec_step" (cpu insn)
  (declare (type isa.mips::mips cpu) (type u32 insn))
  (rec-step-body (isa.mips::vr4300-step cpu)))

(define-mips-rec-steps :vr4300 rec-step rec-step-body :pos nil :fetch t)

;; after a call's plan wrote RDRAM (REC-EMIT-CALL-PLAN): the lines of WHAT that hold code marked written, the
;; block left when there are any (the next instruction may be new). WHAT: the destination's GPR in bits 14-18,
;; the size in bits 0-13. An entry of its own, for any word that REC-STEP could be given is an instruction of
;; the guest's too, and what REC-STEP does not know it runs
(define-entry rec-plan-wrote "rec_plan_wrote" (cpu what)
  (declare (type isa.mips::mips cpu) (type u32 what))
  (let* ((n (ldb (byte 14 0) what))
         (p (logand (wrap 32 (aref (isa.mips::mips-gpr cpu) (ldb (byte 5 14) what))) #x1FFFFFFF)))
    (declare (type u32 n p))
    (loop for a of-type u32 from (logand p #xFFFFFF00) below (+ p n) by 256
          do (sys.n64::code-line-check a))
    (or (/= sys.n64::*code-ndirty* 0) (/= sys.n64::*code-overflow* 0))))

(define-rec-entry-group n64-rec-extra-entries rec-plan-wrote)

;; a block of VR4300 code: uint32_t (*)(mips *cpu, uint8_t *mem) -> the
;; instructions run. A Lisp runs no machine code: the reference interprets
;; the instructions the block was made from, with its exit rules.
(defhost host-code-run ((entry u32) (cpu isa.mips::mips)) u32
  (rec-reference-run entry cpu))

;; the blocks link (the header): the block at ENTRY and those its normal ends go on into, within LEFT
;; instructions (hosts.lisp)
(defun rec-links-p () t)
(defun rec-link-ways () 2)
(defmacro define-n64-link-probe ()
  `(defun rec-link-probe-p () ,(not (rec-i386-p))))
(define-n64-link-probe)

(define-rec-reference-links isa.mips::mips (isa.mips::mips-pc cpu) (rec-step cpu 0) (= *rec-unrun* 1)
                            k rec-reference-links (n64-rec-key cpu))

(defhost host-code-run-chain ((entry u32) (cpu isa.mips::mips) (left u32)) u32
  (rec-reference-links entry cpu left))

(defun rec-reference-run (entry cpu)
  (let* ((slot (rec-slot (n64-rec-key cpu))) (len (aref *rec-len* slot)) (n 0))
    (unless (= (aref *rec-entry* slot) entry)
      (error "no block at ~X has entry ~D" (isa.mips::mips-pc cpu) entry))
    (loop
      (when (>= n len) (return n))
      (setq n (1+ n))
      (when (rec-step cpu 0) (return n)))))

;;; ---- the N64's run loop ------------------------------------------------------------------------

(define-rec-switch)
(declaim (type u64 *rec-idle*))
(defparameter *rec-idle* 0 "instructions of loops that only wait, a self-loop or one that asks a device, counted and not run")
(declaim (type u32 *rec-waited*))
(defparameter *rec-waited* 0 "what the loop that waits ran and counted")

;; the drop of the blocks of a written code line across all four COP1 (CU1, FR) modes (block.lisp)
(define-rec-code-check :sys.n64 isa.mips::mips
  :keys ((0 4) (#x100000000 4) (#x200000000 4) (#x300000000 4)))

;; The self-loop: a branch or jump to its own address (B ., J to itself, or
;; a conditional branch with offset -1: a poll of a register, BEQ v0, r0, .)
;; whose delay slot is the canonical NOP (SLL r0, r0, 0, which writes r0:
;; nothing). No block is linked into one, so that the run loop meets it. What
;; it does there is every waiting loop's (sys.n64's WAIT-TURNS,
;; core/waitturn.lisp): one turn is run and proved to change nothing, the
;; others up to N64-BUDGET are counted. The recognition is mips.lisp's, any
;; MIPS machine's (DEFINE-REC-SELF-LOOP), over RDRAM.
(define-rec-self-loop sys.n64::*rdram-size*)

(defun rec-step-one (cpu)
  (declare (type isa.mips::mips cpu))
  (rec-link-forget)
  (lib:with-time-bucket-void (:step)
    (isa.mips::vr4300-step cpu)
    (sys.n64::n64-exception cpu))
  1)

(defun sys.n64::n64-run-bucket ()
  "the time bucket that N64-RUN bills CPU execution to: :cpu when JIT is active, :step under --interp"
  (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+))

(defmacro rec-repeat-armed-p ()
  "true when MI repeat mode is armed in a full N64 machine build (bus.lisp), nil in standalone VR4300 stubs"
  (if (macro-function 'sys.n64::repeat-armed-p)
      '(sys.n64::repeat-armed-p)
      nil))

(defmacro rec-interp-steps (cpu cpi)
  (if (fboundp 'sys.n64::interp-steps)
      `(sys.n64::interp-steps ,cpu ,cpi)
      `(rec-step-one ,cpu)))

;; sys.n64's CPU-STEPS (loop.lisp): a block at the pc when one may run there
;; and fits in the budget, else one step
(defun sys.n64::cpu-steps (cpu cpi)
  (declare (type isa.mips::mips cpu) (type u32 cpi))
  ;; the drop the RSP's thread wanted, before anything else (REC-ROOM-WANTED)
  (unless (= *rec-room-wanted* 0) (rec-room-wanted))
  (let ((pc (isa.mips::mips-pc cpu))
        ;; a libultra function taken over as a thunk (src/sys/n64/libultra.lisp), any when interpreting
        (h (sys.n64.libultra:ultra-step cpu *rec-enabled*)))
    (declare (type u32 h))
    (if (/= h 0)
      h
      (cond ((= *rec-enabled* 0)
             (setq *rec-step-next* 0)
             (rec-interp-steps cpu cpi))
            ;; a register asked again: a loop that only waits (sys.n64's WAIT-HINTED), or the program's next instructions
            ((and (= sys.n64::*wait-hint* 1) (= *rec-step-next* 0)
                  (progn (setq *rec-waited* (sys.n64::wait-hinted cpu cpi)) (/= *rec-waited* 0)))
             (setq *rec-idle* (+ *rec-idle* *wait-counted*))
             *rec-waited*)
            ((or (/= (isa.mips::mips-bd cpu) 0) (= (rec-phys pc) #xFFFFFFFF)
                 (= *rec-step-next* 1) (rec-repeat-armed-p))
             (setq *rec-step-next* 0)
             (rec-step-one cpu))
            ((/= (rec-self-loop pc) 0)
             (let ((n (sys.n64::wait-turns cpu (sys.n64::n64-budget cpu cpi))))
               (declare (type u32 n))
               (setq *rec-idle* (+ *rec-idle* *wait-counted*))
               (if (= n 0) (rec-step-one cpu) n)))
            (t (rec-run-blocks cpu (sys.n64::n64-budget cpu cpi)))))))

(defun n64-rec-lookup (pc key)
  "the slot of the VR4300's block at PC in mode KEY, translated if need be under
   the translation lock; one that does not fit drops every block (rec-room,
   the RSP's thread out of its window) and is translated again"
  (declare (type u64 pc key))
  (let ((slot (rec-slot key)) (tag (wrap 64 (1+ key))))
    (declare (type u32 slot) (type u64 tag))
    (if (= (host-rec-tag *rec-tag* slot) tag)
        slot
        (loop
          (rec-lock)
          (let* ((s (rec-slot key))
                 (r (if (= (host-rec-tag *rec-tag* s) tag) s (rec-translate-key pc key 0)))
                 (gen *rec-gen*) (cause *rec-room-cause*))
            (declare (type u32 s r gen) (type u8 cause))
            (host-rec-unlock)
            (if (= r +rec-no-room+) (rec-room gen cause) (return r)))))))

;; Blocks one after the other, in one step of the run loop: as long as the
;; next block fits in what is left of BUDGET (nothing the CPU would see
;; happens before its end: N64-BUDGET) and the last one left nothing for
;; the loop to do: no exception, no interrupt to take, no instruction to
;; step (a device access, a delay slot, code outside RDRAM, a self-loop).
;; The RSP then runs after them all (as after one block, loop.lisp): what
;; the CPU sees of it comes through the devices, and each device access
;; first returns to the loop. A block's normal end goes on into the next
;; through its cell within the budget (the header), so a run here is
;; often many blocks; the loop's pc is never a self-loop's, so its fills
;; never name one.
(defun rec-run-blocks (cpu budget)
  "run blocks from the pc (above) -> the instructions run (one stepped
   when no block fits)"
  (declare (type isa.mips::mips cpu) (type u32 budget))
  (let ((total 0) (go t))
    (declare (type u32 total))
    (loop
      (unless go (return))
      (setq go nil)
      (rec-code-check)
      (let* ((pc (isa.mips::mips-pc cpu)) (key (n64-rec-key cpu))
             (slot (n64-rec-lookup pc key)) (len (aref *rec-len* slot)))
        (rec-link-after pc slot len key)
        (when (and (> len 0) (<= len (- budget total)))
          (let ((n (progn (setq *rec-entered* (+ *rec-entered* 1))
                          (with-rec-entries (isa.mips::mips cpu)
                            (host-code-run-chain (aref *rec-entry* slot) cpu (- budget total))))))
            (declare (type u32 n))
            (when (= *rec-unrun* 1)
              ;; it left before its last instruction, a device access
              (setq *rec-unrun* 0 n (1- n) *rec-step-next* 1))
            (rec-count-chain len n (n64-rec-key cpu))
            ;; what inline HLE calls charged beyond their one instruction each
            (setq total (+ total n sys.n64.libultra:*ultra-extra*) sys.n64.libultra:*ultra-extra* 0)
            (if (/= (isa.mips::mips-exc cpu) 0)
                (sys.n64::n64-exception cpu)
                (let ((at (isa.mips::mips-pc cpu)))
                  (setq go (and (= *rec-step-next* 0) (= (isa.mips::mips-bd cpu) 0)
                                (/= (rec-phys at) #xFFFFFFFF) (= (rec-self-loop at) 0)
                                ;; a thunk site: the run loop's (CPU-STEPS)
                                (= (aref sys.n64.libultra::*ultra-at* (ash (logand at #x7FFFFF) -2)) 0)
                                (not (rec-repeat-armed-p))
                                (not (isa.mips::vr4300-interrupt-p cpu))))))))))
    (if (= total 0)
        (progn (setq *rec-step-next* 0) (rec-step-one cpu))
        total)))

(defun rec-summary ()
  "the recompiler's counts, after the run's summary"
  (rec-say-blocks) (rec-say-mips-code)
  (host-write-string ", device exits ") (host-write-udec *rec-io-exits*)
  (host-write-string "; ") (rec-say-chains)
  (host-write-string "), self-loops ") (host-write-udec *rec-idle*)
  (host-write-string ", stepped ") (host-write-udec (- sys.n64::*insns* (+ (rec-ran) *rec-idle*)))
  (host-newline)
  (host-write-string "libultra: sites ") (host-write-udec sys.n64.libultra:*ultra-sites*)
  (host-write-string ", HLE calls ") (host-write-udec sys.n64.libultra:*ultra-calls*)
  (host-write-string " (inline ") (host-write-udec *rec-ultra-inline*) (host-write-string ")")
  (host-newline)
  nil)
