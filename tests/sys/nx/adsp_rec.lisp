;;;; adsp_rec.lisp - the Switch's audio DSP: its blocks as machine code against the interpreter, to the instruction
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ADSP's recompiler is a kit's second one (from what src/sys/nx/adsp declares), beside the main cores', and both are here.
;;;; Each program is random A32 and Thumb-2 in three virtual pages that are not contiguous in memory, in a loop. Its
;;;; instructions are of a pool: random words of every instruction with a plan and of the loads and stores, those that
;;;; the interpreter itself runs with no exception and that leave the pc and the registers the loop needs alone.
;;;; Between them is what a system does besides: SVC, CPS and MSR of the interrupt mask, WFI, accesses of the timers,
;;;; a store over an instruction, a page moved by its table's entry, a function in it; now and then the SMMU has all
;;;; of the ADSP's memory elsewhere, or keeps something by a page of its data. The timers interrupt it. A program runs
;;;; in stretches of random length, once a step at a time (ADSP-STEP-LOOKING) and once in turns with blocks
;;;; (ADSP-TURN), a wait that is proven counted in both: after each stretch the two must have the same registers,
;;;; banks, CP15, timers, count of instructions, memory, look for a wait, and pages kept by which a store was told of.
;;;; Every second program has SCTLR.A set, as the console's audio firmware does: an access that is not aligned raises.
;;;; The instructions that the interpreter ran for the recompiler are counted: most must be native.
;;;; Small programs after them have each one rule of the blocks that chance does not reach (DEFINE-CASE).

(in-package :sys.nx.adsp)

(defconstant +f+ #x80100000 "the DRAM the test has, its first page a table")
(defconstant +programs+ 24)
(defconstant +turns+ 80)
(defconstant +values+ 26)
(defconstant +hashed+ #x40000 "the bytes from +F+ that a turn's memory is compared by")
(defconstant +irqs+ #x2AEAC "the handler's count of the interrupts, in the page of its stack")
(defconstant +each+ 6 "the words of one instruction in a pool")

(declaim (type u64 *seed*) (type u32 *at* *slot-a* *rec-steps* *waited* *interrupts* *ram*)
         (type (simple-array u64 (2080)) *left*))
(defparameter *seed* 1)
(defparameter *at* 0 "the virtual address the next instruction goes to")
(defparameter *slot-a* 0)
(defparameter *ram* +f+ "where the SMMU has what the ADSP finds at +F+: there, or 4 MiB above")
(defparameter *rec-steps* 0 "the instructions of the runs with blocks that ADSP-TURN stepped")
(defparameter *waited* 0 "those of its proven waits, which are counted and not run")
(defparameter *interrupts* 0)
(declaim (type u32 *masterless*))
(defparameter *masterless* 0 "accesses that the bus would not take as the ADSP's, and turns that leave it so")
(defparameter *left* (make-array 2080 :element-type 'u64 :initial-element 0)
  "what the interpreter left after each turn")

;; the machine's bus is the BPMP's file's (sys/nx/bpmp), which asks who the master is
(defun bus-read (a size)
  (declare (type u32 a size))
  (unless (= *ape-master* 1) (setq *masterless* (+ *masterless* 1)))
  (adsp-read-any a size))
(defun bus-write (a size v)
  (declare (type u32 a size v))
  (unless (= *ape-master* 1) (setq *masterless* (+ *masterless* 1)))
  (adsp-write-any a size v)
  nil)
(defun arm-bus-read8 (a) (declare (type u32 a)) (bus-read a 1))
(defun arm-bus-read16 (a) (declare (type u32 a)) (bus-read a 2))
(defun arm-bus-read32 (a) (declare (type u32 a)) (bus-read a 4))
(defun arm-bus-read64 (a)
  (declare (type u32 a))
  (logior (bus-read a 4) (ash (bus-read (wrap 32 (+ a 4)) 4) 32)))
(defun arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (bus-write a 1 v))
(defun arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (bus-write a 2 v))
(defun arm-bus-write32 (a v) (declare (type u32 a v)) (bus-write a 4 v))
(defun arm-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (bus-write a 4 (ldb (byte 32 0) v))
  (bus-write (wrap 32 (+ a 4)) 4 (ldb (byte 32 32) v)))

(defun rnd (n)
  (declare (type u32 n))
  (let ((s *seed*))
    (declare (type u64 s))
    (setq s (logxor s (wrap 64 (ash s 13))))
    (setq s (logxor s (ash s -7)))
    (setq s (logxor s (wrap 64 (ash s 17))))
    (setq *seed* s)
    (wrap 32 (mod (ash s -11) n))))

;;; ---- the pools ----------------------------------------------------------------------------------------------------
;;; r0 to r7 are the programs', r8 the data, r9 the private region, r10 where slot A is seen as data, r11 the loop's
;;; count, r12 the word for the slot

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pool-seed* 12345)
  (defun pool-random (n)
    (setq *pool-seed* (mod (+ (* *pool-seed* 1103515245) 12345) 4294967296))
    (mod (ash *pool-seed* -12) n))
  (defun access-insns (isa)
    (loop for i in (isa-insn-list isa)
          for n = (symbol-name (insn-name i))
          when (member (subseq n 0 (position #\- n))
                       '("LDR" "LDRB" "LDRH" "LDRD" "LDRSB" "LDRSH" "LDM" "STR" "STRB" "STRH" "STRD" "STM")
                       :test #'string=)
            collect (insn-name i)))
  (defun pool-word (insn access)
    "a word of INSN: registers of r0 to r7, an access's base r8 with an index or an offset that is small"
    (apply #'isa-encode (insn-isa insn) (insn-name insn)
           (loop for f in (insn-fields insn)
                 for k = (intern (symbol-name (first f)) :keyword)
                 append (list k (case k
                                  (:cond (if (= (pool-random 3) 0) (pool-random 14) 14))
                                  (:rn (if access 8 (pool-random 8)))
                                  ((:rd :rm :rs :ra :rt :rt2 :rdlo :rdhi) (pool-random 8))
                                  ((:regs :list :reglist) (+ 1 (pool-random 255)))
                                  (t (pool-random (ash 1 (min 24 (third f)))))))))))

(defmacro define-pool (name isa)
  (let ((words (append (loop for n in (isel::adsp-insns isa)
                             append (loop repeat +each+ collect (pool-word (find-insn isa n) nil)))
                       (loop for n in (access-insns isa)
                             append (loop repeat +each+ collect (pool-word (find-insn isa n) t))))))
    `(progn
       (declaim (type (simple-array u32 (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type 'u32 :initial-contents ',words)))))
(define-pool *pool-a32* isa.a32::a32)
(define-pool *pool-t32* isa.a32::t32)
(define-pool *pool-t16* isa.a32::t16)

;;; ---- the program --------------------------------------------------------------------------------------------------

(defun put (offset w)
  (declare (type u32 offset w))
  (soc-write32 (+ +f+ offset) w #xFFFFFFFF)
  nil)

(defun code-pa (va)
  "the code's three pages, 8000h to AFFFh"
  (declare (type u32 va))
  (+ *ram* (case (ash va -12) (8 #x13000) (9 #x11000) (t #x17000)) (logand va #xFFF)))

(defun a32 (w)
  (declare (type u32 w))
  (soc-write32 (code-pa *at*) w #xFFFFFFFF)
  (setq *at* (+ *at* 4))
  nil)
(defun t16 (h)
  (declare (type u32 h))
  (soc-write (code-pa *at*) 2 (logand h #xFFFF))
  (setq *at* (+ *at* 2))
  nil)
(defun t32 (w) (declare (type u32 w)) (t16 (ash w -16)) (t16 w))

(defun t16-access (h)
  "what of the T16 word H are an access's registers: 0 none, 1 a base in bits 3 to 5, 2 an index in bits 6 to 8 too"
  (declare (type u32 h))
  (case (ash h -12) (5 2) ((6 7 8) 1) (t 0)))
(defun t16-pool (h)
  "a word of the pool: an access of T16, whose registers are r0 to r7, first has its base from r8 and a small index"
  (declare (type u32 h))
  (let ((access (t16-access h)))
    (declare (type u32 access))
    (when (= access 2) (t16 (logior #x2000 (ash (ldb (byte 3 6) h) 8) (rnd 256)))) ; movs rm,#n
    (when (> access 0) (t16 (logior #x4640 (ldb (byte 3 3) h))))                   ; mov rn,r8
    (t16 h)))

(defun word-runs-p (w bytes thumb flags)
  "does the interpreter run W with no exception, going on to the next instruction, and leave r8 to r14 alone?"
  (declare (type u32 w bytes thumb flags))
  (let* ((c *adsp*) (r (arm-r c)) (good t))
    (dotimes (i 8) (setf (aref r i) (rnd #xFFFFFFFF)))
    (when (= bytes 2)
      (when (= (t16-access w) 2) (setf (aref r (ldb (byte 3 6) w)) (rnd 256)))
      (when (> (t16-access w) 0) (setf (aref r (ldb (byte 3 3) w)) #x20700)))
    (setf (aref r 8) #x20700 (arm-pc c) #x8000 (arm-npc c) #x8000 (arm-exc c) 0
          (arm-cpsr c) (logior #xD3 (ash thumb 5) (ash flags 28)))
    (setq *at* #x8000)
    (cond ((= thumb 0) (a32 w)) ((= bytes 4) (t32 w)) (t (t16 w)))
    (dotimes (i 7) (unless (= i 0) (setf (aref r (+ i 8)) (* i #x100))))
    (arm-step c)
    (unless (and (= (arm-exc c) 0) (= (arm-pc c) (+ #x8000 bytes)) (= (aref r 8) #x20700)
                 (= (logand (arm-cpsr c) #x0600FC3F) (logior #x13 (ash thumb 5))))
      (setq good nil))
    (dotimes (i 6) (unless (= (aref r (+ i 9)) (* (+ i 1) #x100)) (setq good nil)))
    (setf (arm-exc c) 0)
    good))

(defun word-good-p (w bytes thumb)
  "WORD-RUNS-P whatever the flags and with other registers each time: an alignment or a condition may hide it"
  (declare (type u32 w bytes thumb))
  (dotimes (flags 16 t)
    (unless (word-runs-p w bytes thumb flags) (return nil))))

(defmacro sift (pool bytes thumb)
  "the words of POOL that will do, first in it -> how many"
  `(let ((n 0))
     (declare (type u32 n))
     (dotimes (i (length ,pool))
       (when (word-good-p (aref ,pool i) ,bytes ,thumb) (setf (aref ,pool n) (aref ,pool i)) (setq n (+ n 1))))
     n))
(declaim (type u32 *n-a32* *n-t32* *n-t16*))
(defparameter *n-a32* 0) (defparameter *n-t32* 0) (defparameter *n-t16* 0)

(defun call-function ()
  (a32 (logior #xEB000000 (logand (ash (- #xB000 (+ *at* 8)) -2) #xFFFFFF)))) ; bl

(defun rare-a32 ()
  "what only a system does"
  (case (rnd 13)
    (0 (a32 (logior #xEF000000 (rnd 256))))                          ; svc
    (1 (a32 #xE7F000F0))                                             ; udf
    (2 (a32 #xF1080080))                                             ; cpsie i
    (3 (a32 #xF10C0080))                                             ; cpsid i
    (4 (a32 (logior #xE321F000 (if (= (rnd 2) 0) #x13 #x93))))       ; msr cpsr_c
    (5 (a32 #xE320F003))                                             ; wfi
    (6 (a32 (logior #xE5990604 (ash (rnd 8) 12))))                   ; ldr rd,[the private timer's counter]
    (7 (a32 (logior #xE5990200 (ash (rnd 8) 12))))                   ; ldr rd,[the global timer's]
    (8 (a32 #xE3A00FFA) (a32 #xE5890600))                            ; mov r0,#1000; str r0,[the private timer's load]
    (9 (a32 #xE22CC002) (a32 #xE58AC000))                            ; eor r12,r12,#2; str r12,[slot A]
    ;; the function's entry in the table toggled between two pages, and the TLB flushed
    ;; a word of the page read before and after it
    (10 (a32 #xE3A06A0B) (a32 #xE5967004)                            ; mov r6,#B000h; ldr r7,[r6,#4]
     (a32 #xE3A00C0F) (a32 #xE890000E) (a32 #xE5914000) (a32 #xE0244002) (a32 #xE5814000) (a32 #xEE084F17)
     (a32 #xE5965004) (call-function))                               ; ldr r5,[r6,#4]
    (11 (a32 (logior #xE10F0000 (ash (rnd 8) 12))))                  ; mrs
    (t (call-function)))
  nil)

(defun put-program ()
  (let ((start (+ #x8E00 (* 4 (rnd 64)))))
    (declare (type u32 start))
    (setq *at* start)
    (dotimes (i (+ 100 (rnd 60)))
      (if (= (rnd 12) 0) (rare-a32) (a32 (aref *pool-a32* (rnd *n-a32*)))))
    (setq *slot-a* *at*)
    (a32 #xE2800001)
    (dotimes (i (+ 1 (rnd 40))) (a32 (aref *pool-a32* (rnd *n-a32*))))
    (a32 #xE28FE001)                                                 ; add lr,pc,#1; bx lr: Thumb from here
    (a32 #xE12FFF1E)
    ;; over the end of a page, a 32-bit instruction in both now and then
    (loop while (< *at* #xA100) do
      (case (rnd 12)
        ((0 1 2 3 4) (t16-pool (aref *pool-t16* (rnd *n-t16*))))
        (5 (t16 (logior #xD000 (ash (rnd 14) 8) (rnd 2)))            ; b<cond> over the next one or two
         (dotimes (i 2) (t16 (logior #x3000 (ash (rnd 8) 8) (rnd 256)))))
        (6 (t16 (logior #xBF08 (ash (rnd 14) 4)))                    ; it, and one under it
         (t16 (logior #x3000 (ash (rnd 8) 8) (rnd 256))))
        (t (t32 (aref *pool-t32* (rnd *n-t32*))))))
    (when (/= (logand *at* 2) 0) (t16 #x46C0))
    (t16 #x4778)                                                     ; bx pc
    (t16 #x46C0)
    (a32 #xE25BB001)                                                 ; subs r11,r11,#1
    (a32 (logior #x1A000000 (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF))) ; bne
    (a32 #xE3A0B014)                                                 ; mov r11,#20
    (a32 (logior #xEA000000 (logand (ash (- start (+ *at* 8)) -2) #xFFFFFF)))
    (setf (arm-pc *adsp*) start (arm-npc *adsp*) start))
  nil)

;;; ---- the machine --------------------------------------------------------------------------------------------------

(defun put-tables ()
  "the first level at +F+: the first MiB by the second level at 4000h, the private region's a section"
  (dotimes (i 4096) (put (* 4 i) 0))
  (dotimes (i 256) (put (+ #x4000 (* 4 i)) 0))
  (put 0 (logior +f+ #x4000 1))
  (put (* 4 #xC) #x00C00C02)
  (put (* 4 #x801) #x80100C02)
  ;; what a store by a random address must not change is read-only: the code is stored to by its other address
  (flet ((page (va pa rights) (declare (type u32 va pa rights)) (put (+ #x4000 (* 4 va)) (logior +f+ pa rights)) nil))
    (page 0 #x10000 #x232)
    (loop for p of-type u32 from 8 to 10
          do (page p (- (code-pa (ash p 12)) +f+) #x232)
             (page (+ p #x30) (- (code-pa (ash p 12)) +f+) #x32))
    (page 11 #x30000 #x232)
    (page #x20 #x20000 #x32)
    (page #x21 #x2A000 #x32))
  nil)

(defun put-handlers ()
  (put #x10004 #xE1B0F00E)                      ; undefined: movs pc,lr
  (put #x10008 #xEA00003C)                      ; svc: b 100h
  (put #x1000C #xE1B0F00E)
  (put #x10010 #xEA00005A)                      ; data abort: b 180h
  (put #x10018 #xEA000048)                      ; irq: b 140h
  (put #x10100 #xE2855001)                      ; add r5,r5,#1; movs pc,lr
  (put #x10104 #xE1B0F00E)
  (let ((at #x10140))
    (declare (type u32 at))
    (macrolet ((words (&rest l) `(progn ,@(loop for w in l collect `(progn (put at ,w) (setq at (+ at 4)))))))
      (words #xE24EE004 #xE92D400F              ; sub lr,lr,#4; push {r0-r3,lr}
             #xE3A01503                         ; r1 := C00000h, the private region
             #xE591010C #xE3A03001 #xE581360C   ; the interrupt acknowledged, the timers' status cleared
             #xE581320C
             #xE5912604 #xE50D2044              ; the timer's counter kept in the stack's page
             #xE51D2040 #xE2822001 #xE50D2040   ; and the interrupts counted
             #xE5810110 #xE8FD800F)))           ; ended; pop {r0-r3,pc}^
  ;; the abort goes on after the instruction, whose length in Thumb is by its first halfword. The flags are the SPSR's
  (let ((at #x10180))
    (declare (type u32 at))
    (macrolet ((words (&rest l) `(progn ,@(loop for w in l collect `(progn (put at ,w) (setq at (+ at 4)))))))
      (words #xE14FD000 #xE31D0020 #x025EF004   ; mrs sp,spsr; tst sp,#20h; subseq pc,lr,#4
             #xE15ED0B8 #xE1A0D5AD #xE35D001C   ; ldrh sp,[lr,#-8]; mov sp,sp,lsr #11; cmp sp,#1Ch
             #x825EF004 #xE25EF006)))           ; subshi pc,lr,#4; subs pc,lr,#6
  ;; RARE-A32's constants: the function's entry, what its two pages differ in
  (put #x10F00 (+ +f+ #x402C)) (put #x10F04 #x2000)
  (dotimes (k 3)
    (dotimes (i 8) (put (+ #x30000 (* k #x1000) (* 4 i)) (+ #xE2811001 (* 16 k) i)))
    (put (+ #x30020 (* k #x1000)) #xE12FFF1E))
  nil)

(defun put-smmu ()
  "the 4 MiB that the ADSP finds +F+ in are those of *RAM*, by the SMMU, whose old translation is dropped"
  (soc-write32 (+ +f+ #x80800) (logior #xE0000000 (ash (- *ram* #x100000) -12)) #xFFFFFFFF)
  (soc-write32 #x70019030 0 #xFFFFFFFF)
  nil)

(defun move-ram ()
  "the main cores move the ADSP's memory to the SMMU's other place, and use what was its data's page"
  (let ((from *ram*))
    (declare (type u32 from))
    (setq *ram* (if (= from +f+) (+ +f+ #x400000) +f+))
    (loop for i of-type u32 from 0 below +hashed+ by 4
          do (soc-write32 (+ *ram* i) (soc-read32 (+ from i)) #xFFFFFFFF))
    (loop for i of-type u32 from #x20000 below #x21000 by 4
          do (soc-write32 (+ from i) (wrap 32 (* i #x01010101)) #xFFFFFFFF))
    (put-smmu))
  nil)

(defun start-adsp ()
  "the ADSP out of its reset, at nothing"
  (soc-reset)
  (setq *ram* +f+)
  (soc-write32 #x7001901C 5 #xFFFFFFFF)         ; ASID 5: its directory, the ADSP is of it, the SMMU on
  (soc-write32 #x70019020 (logior #xE0000000 (ash (+ +f+ #x80000) -12)) #xFFFFFFFF)
  (put-smmu)
  (soc-write32 #x70019AB8 #x80000005 #xFFFFFFFF)
  (soc-write32 #x70019010 1 #xFFFFFFFF)
  (adsp-power-reset)
  (soc-write32 #x600062A8 #x80 #xFFFFFFFF) (adsp-step)
  (soc-write32 #x6000629C #x80 #xFFFFFFFF) (soc-write32 #x600062AC #x80 #xFFFFFFFF)
  (adsp-step)
  (let ((c *adsp*))
    (dotimes (i 16) (setf (aref (arm-r c) i) 0))
    (dotimes (i 22) (setf (aref (arm-bank c) i) 0))
    (dotimes (i 6) (setf (aref (arm-spsr c) i) 0))
    (setf (arm-exc c) 0 (arm-halted c) 0 (arm-cpsr c) #xD3
          (aref (arm-cp15 c) +cp15-ttbr0+) +f+ (aref (arm-cp15 c) +cp15-dacr+) 1
          (aref (arm-cp15 c) +cp15-control+) 1 (arm-vbase c) 0))
  (adsp-wait-drop)
  (setq *soc-watch-gen* 0 *adsp-waited* 0 *adsp-stepped* 0)
  (setq *adsp-insns* 0 *adsp-said* 64)         ; the exceptions, which are many, are not said
  nil)

(defun put-machine (seed)
  (declare (type u64 seed))
  (setq *seed* seed)
  (start-adsp)
  (loop for a of-type u32 from #x10000 below +hashed+ by 4 do (put a (rnd #xFFFFFFFF)))
  (put-program)
  (put-tables)
  (put-handlers)
  (put +irqs+ 0)
  (let* ((c *adsp*) (r (arm-r c)))
    (dotimes (i 8) (setf (aref r i) (rnd #xFFFFFFFF)))
    (setf (aref r 8) #x20700 (aref r 9) #x00C00000 (aref r 10) (+ *slot-a* #x30000) (aref r 11) 20
          (aref r 12) #xE2800001 (aref r 13) #x21E00 (arm-cpsr c) #x13)
    (arm-set-mode-r13 c +mode-irq+ #x21F00)
    (when (logbitp 0 seed) (setf (aref (arm-cp15 c) +cp15-control+) 3)))
  ;; the A9's interrupt controller, the private timer and the global one with its comparator
  (adsp-periph-write #x1000 1 #xFFFFFFFF)
  (adsp-periph-write #x1100 #x28000000 #xFFFFFFFF)
  (adsp-periph-write #x104 #xF0 #xFFFFFFFF)
  (adsp-periph-write #x100 1 #xFFFFFFFF)
  (adsp-periph-write #x600 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x608 (logior 7 (ash (rnd 4) 8)) #xFFFFFFFF)
  (adsp-periph-write #x210 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x218 (+ 300 (rnd 3000)) #xFFFFFFFF)
  (adsp-periph-write #x208 #xF #xFFFFFFFF)
  nil)

(defun value (j)
  "one of what a turn leaves"
  (declare (type u32 j))
  (flet ((mix (h v) (declare (type u64 h v)) (wrap 64 (* (logxor h v) #x100000001B3))))
    (let ((c *adsp*) (h 0))
      (declare (type u64 h))
      (case j
        (15 (arm-pc c))
        (16 (arm-cpsr c))
        (17 (dotimes (i 6) (setq h (mix h (aref (arm-spsr c) i)))) h)
        (18 (dotimes (i 22) (setq h (mix h (aref (arm-bank c) i)))) h)
        (19 (logior (arm-exc c) (ash (arm-halted c) 8) (ash *adsp-stop* 9) (ash *adsp-run* 10)))
        (20 (dotimes (i 32) (setq h (mix h (aref (arm-cp15 c) i)))) h)
        (21 *adsp-insns*)
        (22 (dotimes (i 8)
              (setq h (mix (mix h (dev-reg *adsp-scu* (+ #x200 (* 4 i)))) (dev-reg *adsp-scu* (+ #x600 (* 4 i))))))
         (mix (mix h *adsp-ptmr-div*) *adsp-gtmr-div*))
        (23 (loop for a of-type u32 from *ram* below (+ *ram* +hashed+) by 8
                  do (setq h (mix h (wmem-read 64 a :le))))
         h)
        (24 *soc-watch-gen*)
        (25 (logior *adsp-look* (if (= *adsp-look* 0) 0 (logior (ash *adsp-wait-n* 2) (ash *adsp-wait-at* 8)))
                    (ash *adsp-waited* 16)))
        (t (aref (arm-r c) j))))))

(defun run-for (n way)
  "N instructions of the ADSP as the machine's loop runs them (BPMP-RUN-BESIDE, BPMP-RUN-HALTED)"
  (declare (type u32 n way))
  (loop
    (when (= n 0) (return nil))
    (let ((ran (adsp-wait-left n)))
      (declare (type u32 ran))
      (cond ((> ran 0) (adsp-wait-count ran))
            ((= way 0) (adsp-step-looking) (setq ran 1))
            (t (setq ran (adsp-turn (min n (+ 1 (logand n 127)))))))
      (unless (= *ape-master* 0) (setq *masterless* (+ *masterless* 1)))
      (setq n (- n ran)))))

(declaim (notinline cores-turn))
(defun cores-turn ()
  "the main cores run a block of theirs, whose recompiler has the region (adsp_rec_main.lisp)"
  nil)

(defun run-way (way seed)
  "WAY 0: interpreted, what each turn leaves kept; 1: with blocks, compared -> the turns that ran alike"
  (declare (type u32 way) (type u64 seed))
  (put-machine seed)
  (setq rec::*rec-enabled* way)
  (dotimes (s +turns+ +turns+)
    (run-for (+ 1 (rnd 1200)) way)
    ;; another CPU writes over the instruction that the program writes too
    (when (= (rnd 4) 0) (soc-write32 (code-pa *slot-a*) (logior #xE2800000 (rnd 256)) #xFFFFFFFF))
    (when (= (rnd 8) 0) (move-ram))
    ;; and one keeps something by the data's page
    (when (= (rnd 3) 0) (soc-watch (+ *ram* #x20000)))
    (when (and (= way 1) (= (logand s 7) 7)) (cores-turn))
    (let ((bad 0))
      (declare (type u32 bad))
      (dotimes (j +values+)
        (let ((v (value j)) (at (+ (* s +values+) j)))
          (declare (type u64 v) (type u32 at))
          (if (= way 0)
              (setf (aref *left* at) v)
              (unless (= v (aref *left* at))
                (when (< bad 6)
                  (say 0 "  turn " (udec s) ", value " (udec j) ": interpreted " (hex (aref *left* at) 16) ", blocks "
                       (hex v 16)))
                (setq bad (+ bad 1))))))
      (when (> bad 0) (return s)))))

(defun interpreted ()
  "the instructions of its blocks that the recompiler's interpreter ran"
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i (length rec::*rec-interp-counts*) n)
      (setq n (wrap 32 (+ n (aref rec::*rec-interp-counts* i)))))))

;;; ---- the cases ----------------------------------------------------------------------------------------------------
;;; a program of a few instructions at 8000h with no timer: r7 the page 21h, r8 the data, r10 the code's page as data

(defun case-start (way)
  (declare (type u32 way))
  (start-adsp)
  (setq rec::*rec-enabled* way)
  (loop for a of-type u32 from #x10000 below +hashed+ by 4 do (put a #x01010101))
  (put-tables)
  (put-handlers)
  (let ((r (arm-r *adsp*)))
    (setf (aref r 7) #x21A00 (aref r 8) #x20700 (aref r 10) #x38000 (aref r 13) #x21E00
          (arm-pc *adsp*) #x8000 (arm-npc *adsp*) #x8000))
  (setq *at* #x8000)
  nil)

(defmacro program (&rest words) `(progn ,@(loop for w in words collect `(a32 ,w))))

(defun case-left (way)
  "WAY 0: what the program left is kept; 1: compared -> how much of it is another"
  (declare (type u32 way))
  (let ((bad 0))
    (declare (type u32 bad))
    (dotimes (j +values+ bad)
      (let ((v (if (= j 22)             ; no timer runs: the SMMU's interrupt status and its first error instead
                   (logior (soc-read32 #x70019000) (ash (the u64 (soc-read32 #x70019008)) 32))
                   (value j))))
        (declare (type u64 v))
        (cond ((= way 0) (setf (aref *left* j) v))
              ((/= v (aref *left* j)) (setq bad (+ bad 1))))))))

(defmacro define-case (name (way) says &body body)
  "NAME: SAYS, and 1 when BODY leaves the same with blocks (WAY 1) as one step at a time (0) and is not NIL then"
  `(defun ,name ()
     (let ((good t))
       (dotimes (,way 2)
         (case-start ,way)
         (let ((kept (progn ,@body)))
           (unless (and (= (case-left ,way) 0) (or (= ,way 0) kept)) (setq good nil))))
       (say 0 ,says ": " (udec (if good 1 0))))
     nil))

(define-case case-turn-end (way)
    "a turn that ends where the SMMU has no page yet leaves no fault, and the cores then give it one"
  (put (* 4 #x802) #x80500C02)
  (put #x80804 0)
  (put-smmu)
  (dotimes (i 200) (a32 #xE5881000))                ; str r1,[r8]
  (program #xE3A00102 #xE3800602 #xE12FFF10)        ; mov r0,#80000000h; orr r0,r0,#200000h; bx r0
  (run-for 203 way)
  (let ((fault (soc-read32 #x70019000)))
    (declare (type u32 fault))
    (soc-write32 (+ +f+ #x800000) #xE2811001 #xFFFFFFFF)                             ; add r1,r1,#1; b .-4
    (soc-write32 (+ +f+ #x800004) #xEAFFFFFD #xFFFFFFFF)
    (put #x80804 #xE0080800)
    (soc-write32 #x70019030 0 #xFFFFFFFF)
    (run-for 200 way)
    (and (= fault 0) (= (aref (arm-r *adsp*) 1) 100))))

(define-case case-data-by-code (way)
    "a store beside code drops no block, one to a line of code does"
  (let ((dropped rec::*rec-sys-dropped*) (beside 0))
    (declare (type u64 dropped beside))
    (program #xE58A1800 #xE2811001 #xEAFFFFFC)      ; str r1,[r10,#800h]; add r1,r1,#1; b
    (run-for 3000 way)
    (setq beside (- rec::*rec-sys-dropped* dropped))
    (setq *at* #x8000)
    (program #xE58A1080)                            ; str r1,[r10,#80h]
    (run-for 3000 way)
    (and (= beside 0) (> rec::*rec-sys-dropped* (+ dropped 100)))))

(define-case case-loads (way)
    "of ten plain loads and stores at most one is interpreted"
  (let ((n (interpreted)))
    (declare (type u32 n))
    (program #xE5981000 #xE2811001 #xE5881004       ; ldr r1,[r8]; add r1,r1,#1; str r1,[r8,#4]
             #xE1D820B2 #xE5C82008 #xEAFFFFF9)      ; ldrh r2,[r8,#2]; strb r2,[r8,#8]; b
    (run-for 6000 way)
    (< (* 10 (- (interpreted) n)) 4000)))

(define-case case-page-kept (way)
    "an interpreted access of a block has the page kept, loads and stores each theirs; one outside a block the MMU's"
  (let ((other (+ *ram* #x28000)) (good t))
    (put #x20704 #x11111111)
    (put #x28704 #x22222222)
    (arm-page-keep #x20704 other 0)
    (setq *lle-in-block* 1)
    (unless (and (= (adsp-read-any #x20704 4) #x22222222) (= (adsp-read-any #x20706 2) #x2222))
      (setq good nil))
    (arm-page-keep #x20704 other 1)
    (adsp-write-any #x20708 4 #x33333333)
    (adsp-write-any #x2070C 1 #x44)
    (setq *lle-in-block* 0)
    (unless (and (= (soc-read32 (+ other #x708)) #x33333333) (= (soc-read32 (+ other #x70C)) #x01010144)
                 (= (adsp-read-any #x20704 4) #x11111111))
      (setq good nil))
    (arm-pages-forget)
    good))

(defun ask-alignment ()
  "SCTLR.A set, beside the MMU's bit"
  (setf (aref (arm-cp15 *adsp*) +cp15-control+) 3)
  nil)

(define-case case-loads-asked (way)
    "with SCTLR.A set, aligned loads and stores are native"
  (let ((n (interpreted)))
    (declare (type u32 n))
    (ask-alignment)
    (program #xE5981000 #xE2811001 #xE5881004       ; CASE-LOADS's
             #xE1D820B2 #xE5C82008 #xEAFFFFF9)
    (run-for 6000 way)
    (< (* 4 (+ *adsp-stepped* (- (interpreted) n))) 6000)))

(define-case case-unaligned-asked (way)
    "and one that is not aligned, on a page kept, raises before its base or the memory changes"
  (ask-alignment)
  (program #xE5981000 #xE1E01001 #xE5881004         ; ldr r1,[r8]; mvn r1,r1; str r1,[r8,#4]
           #xE2886002 #xE4962004 #xE0463008         ; add r6,r8,#2; ldr r2,[r6],#4; sub r3,r6,r8
           #xE5A61004 #xE0464008 #xEAFFFFF6)        ; str r1,[r6,#4]!; sub r4,r6,r8; b
  (run-for 3000 way)
  (let ((r (arm-r *adsp*)))
    (and (= (aref r 2) 0) (= (aref r 3) 2) (= (aref r 4) 2)
         (= (soc-read32 (+ *ram* #x20704)) #xFEFEFEFE) (= (soc-read32 (+ *ram* #x20708)) #x01010101))))

(define-case case-asked-by-turns (way)
    "SCTLR.A set and cleared by turns: the same block's load that is not aligned raises and does not"
  (program #xE2886002                               ; add r6,r8,#2
           #xE5961000 #xE0822001 #xE3A01000         ; ldr r1,[r6]; add r2,r2,r1; mov r1,#0
           #xE2833001 #xEE110F10 #xE2200002         ; add r3,r3,#1; mrc p15,0,r0,c1,c0,0; eor r0,r0,#2
           #xEE010F10 #xEAFFFFF7)                   ; mcr p15,0,r0,c1,c0,0; b
  (run-for 3000 way)
  (let* ((r (arm-r *adsp*)) (sum (aref r 2)) (loops (aref r 3)))
    (declare (type u32 sum loops))
    ;; every second one of the loops adds the word, the first does; the run may end before a loop is counted
    (flet ((after (n) (declare (type u32 n)) (wrap 32 (* (ash (+ n 1) -1) #x01010101))))
      (and (> loops 100) (or (= sum (after loops)) (= sum (after (+ loops 1))))))))

(defun put-mode-handler ()
  "SVC goes on in User mode from Supervisor mode, and back; the page 21h is not User mode's"
  (put (+ #x4000 (* 4 #x21)) (logior +f+ #x2A000 #x12))
  (put #x10100 #xE14F5000) (put #x10104 #xE2255003)         ; mrs r5,spsr; eor r5,r5,#3
  (put #x10108 #xE161F005) (put #x1010C #xE1B0F00E)         ; msr spsr_c,r5; movs pc,lr
  nil)

(define-case case-user-svc (way)
    "User mode has its own rights to the pages kept"
  (put-mode-handler)
  (program #xE3A01000 #xE5971000 #xE0822001 #xEF000000      ; mov r1,#0; ldr r1,[r7]; add r2,r2,r1; svc
           #xE3A01000 #xE5971000 #xE0822081 #xE5872008      ; in User mode, and add r2,r2,r1,lsl #1; str r2,[r7,#8]
           #xEF000000 #xE5872004 #xEAFFFFF4)                ; svc; str r2,[r7,#4]; b
  (run-for 6000 way)
  (> (aref (arm-r *adsp*) 2) 0))

(define-case case-user-msr (way)
    "and has them from the instruction after the MSR that enters it"
  (put-mode-handler)
  (program #xE3A01000 #xE5971000 #xE0822001 #xE321F0D0      ; the same, by msr cpsr_c,#D0h
           #xE3A01000 #xE5971000 #xE0822081 #xE5872008
           #xEF000000 #xE5872004 #xEAFFFFF4)
  (run-for 6000 way)
  (> (aref (arm-r *adsp*) 2) 0))

(define-case case-user-push (way)
    "and so has an LDM or an STM behind that MSR, which the interpreter runs in the block"
  (put-mode-handler)
  (program #xE3A01000 #xE8970002 #xE0822001 #xE321F0D0      ; CASE-USER-MSR's, by ldmia r7,{r1} and stmia r6,{r2}
           #xE3A01000 #xE8970002 #xE0822081 #xE2876008
           #xE8860004 #xEF000000 #xE5872004 #xEAFFFFF3)
  (run-for 6000 way)
  (> (aref (arm-r *adsp*) 2) 0))

(define-case case-device-code (way)
    "code that a device wrote runs once the instruction cache lets go of the old, all of it or its line"
  (dotimes (k 2 t)
    (setq *at* #x8000)
    ;; add r1,r1,#1; mcr p15,0,r0,c7,c5,0 (ICIALLU) or 1 (ICIMVAU) with r0 its address; b
    (program #xE2811001 (if (= k 0) #xEE070F15 #xEE070F35) #xEAFFFFFC)
    (setf (aref (arm-r *adsp*) 0) #x8000 (arm-pc *adsp*) #x8000 (arm-npc *adsp*) #x8000)
    (run-for 1501 way)
    (wmem-write 32 (code-pa #x8000) #xE2811003 :le)
    (run-for 1500 way)))

(defun say-native (insns)
  "how much of the INSNS instructions up to here was native"
  (declare (type u64 insns))
  (let* ((stepped *rec-steps*) (ran (- insns *waited*)) (all (+ (the u64 stepped) (interpreted))))
    (declare (type u32 stepped) (type u64 ran all))
    ;; the numbers are the build's: which instructions have a plan is by the host's processor
    (say 0 "instructions before the region is full: " (udec insns) ", stepped: " (udec stepped) " by the loop, "
         (udec all) " in all, and in waits " (udec *waited*))
    (rec::rec-say-interp-top10)
    (say 0 "of ten instructions more than six native: " (udec (if (> (* 10 (- ran all)) (* 6 ran)) 1 0)))
    (say 0 "fewer than one in seven stepped by the loop: " (udec (if (< (* 7 stepped) ran) 1 0))))
  nil)

(define-entry adsp-rec-test "adsp_rec_test" ()
  (setq *fmt-verbose* 0)
  (start-adsp)
  (put-tables)
  (setq *ape-master* 1)
  (setq *n-a32* (sift *pool-a32* 4 0) *n-t32* (sift *pool-t32* 4 1) *n-t16* (sift *pool-t16* 2 1))
  (say 0 "words of the pools the interpreter runs, more than 200 of each: "
       (udec (if (and (> *n-a32* 200) (> *n-t32* 200) (> *n-t16* 100)) 1 0)))
  (setq *ape-master* 0 *masterless* 0)
  (let ((good 0) (insns 0))
    (declare (type u32 good) (type u64 insns))
    (dotimes (p +programs+)
      (let ((seed (+ #x9E3779B97F4A7C15 (* p 977))) (same 0))
        (declare (type u64 seed) (type u32 same))
        ;; the last ones with a region that is full again and again, until its owner, the main cores' recompiler, runs
        (when (= p (- +programs+ 4))
          (say-native insns)
          (setq rec::*rec-region-limit* #x28000))
        (run-way 0 seed)
        (when (or (/= *adsp-stop* 0) (> *at* #xB000)) (say 0 "program " (udec p) " is not one"))
        (setq *interrupts* (+ *interrupts* (soc-read32 (+ *ram* +irqs+)))
              insns (+ insns *adsp-insns*)
              same (run-way 1 seed)
              *rec-steps* (+ *rec-steps* *adsp-stepped*) *waited* (+ *waited* *adsp-waited*))
        (if (= same +turns+)
            (setq good (+ good 1))
            (say 0 "program " (udec p) ": the same up to turn " (udec same)))))
    (setq rec::*rec-region-limit* rec::+code-size+)
    (cores-turn)
    (say 0 "random programs as the interpreter, to the instruction: " (udec good) " of " (udec +programs+))
    (say 0 "blocks that found no room, until the cores' recompiler made some: "
         (udec (if (> rec::*rec-region-waits* 0) 1 0)))
    (say 0 "interrupts taken: " (udec *interrupts*) ", instructions: " (udec insns)))
  (case-turn-end)
  (case-data-by-code)
  (case-loads)
  (case-page-kept)
  (case-loads-asked)
  (case-unaligned-asked)
  (case-asked-by-turns)
  (case-user-svc)
  (case-user-msr)
  (case-user-push)
  (case-device-code)
  (say 0 "accesses without the ADSP as the bus's master: " (udec *masterless*))
  nil)
