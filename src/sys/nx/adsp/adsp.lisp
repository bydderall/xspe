;;;; adsp.lisp - the APE's ADSP: a Cortex-A9 running audio's firmware from DRAM, its bus, its private timers, its interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ADSP ([T210TRM] 23.1.1) is a single Cortex-A9 (src/isa/a32, the model a9sys: every mode, CP15's VMSA
;;;; registers, VFPv3-D32 and NEON), interpreted. It runs what the CCPLEX loads: audio maps its firmware for the
;;;; APE's SMMU client and writes the EVP (the AMC's 700h-73Fh) before it lets the ADSP out of reset; the ADSP
;;;; starts at its address 0, which the EVP answers ("LOVEC", 23.2.1.5), and jumps from there into DRAM.
;;;;
;;;; Its reset: CAR's RST_DEVICES_Y (2A4h) SWR_ADSP_RST (7) and CLK_OUT_ENB_Y (298h) CLK_ENB_ADSP (7)
;;;; ([T210TRM] 5.7): it runs while its clock is on and its reset off, and starts again from its reset whenever
;;;; it comes out of one. Its reset is held until software has asserted it once: CAR's registers here start
;;;; at 0 (the reset off), and the ADSP has nothing to run before audio loads its firmware.
;;;;
;;;; Its bus ([T210TRM] 2.2, Table 2, the APE's map as the ADSP sees it):
;;;;
;;;;   0000_0000h-0000_003Fh  the EVP: the AMC's 700h-73Fh (the vectors, then their addresses)
;;;;   0000_0040h-003F_FFFFh  AROM: reads 0 (nothing is said to be there), said once
;;;;   0040_0000h-00BF_FFFFh  ARAM, 64 KiB, repeated
;;;;   00C0_0000h-00C0_1FFFh  the A9's private region (PERIPHBASE): the SCU, its interrupt controller (CPU
;;;;                          interface 100h, distributor 1000h), the global timer (200h), the private timer
;;;;                          and watchdog (600h) ([A9MPTRM] 1.5, 4, 5)
;;;;   00C0_2000h-00C0_2FFFh  the PL310 (L2_REGFILEBASE): its maintenance done at once ([PL310TRM] 3.3)
;;;;   702C_0000h-702F_FFFFh  the APE's registers (sys/nx/soc/ape.lisp), the ADSP their master
;;;;   the rest               DRAM through the SMMU, the APE's client (MC_SMMU_APE_ASID, AB8h: [T210TRM] 18)
;;;;
;;;; The ADSP's MMU implements ARMv7-A short-descriptor translation ([ARMv7AR] B3.5) when SCTLR.M is set:
;;;; TTBR0/TTBR1 split by TTBCR.N/PD0/PD1, 1 MiB sections, 16 MiB supersections, 64 KiB large pages, and
;;;; 4 KiB small pages, with DACR domain checks, AP[2:0]/AFE permission checks, and CP15 AT (PAR) lookups.
;;;; The TLB keeps the global sections read by a walk until their invalidation (c8, by MVA or all): the firmware
;;;; puts an empty second-level table over the section its own code runs in and fills the table then ([ARMARM7]
;;;; B3.9 and B3.10: a translation may be held until then; faults never are). The architecture lets any entry
;;;; go earlier: that they all stay is this model's choice. The pages are in a TLB of 64 places, which any of
;;;; them may leave.
;;;; Cacheability/shareability/XN attributes and SCTLR.AFE are *unverified* against live audio firmware.
;;;; The timers count the ADSP's instructions (its PERIPHCLK here), divided by their prescalers: the global
;;;; timer is interrupt 27, the private timer 29, the watchdog 30, of the A9's controller, edge-triggered
;;;; ([A9MPTRM] 3.3.7): an event flag left set interrupts once. The AGIC's CPU interface 1 reaches
;;;; the A9 as its legacy nFIQ (28) and nIRQ (31), and straight to the core while the A9's CPU interface is
;;;; disabled (the bypass, [A9MPTRM] 3.3.8 *unverified: read from memory*).
;;;;
;;;; An exception the firmware raises is taken through its vectors, and said (the first 64): undefined
;;;; instructions, aborts. An UNPREDICTABLE one stops the ADSP, said with its registers. The firmware is run,
;;;; never read: nothing here looks into it.

(in-package :sys.nx.adsp)

(declaim (type arm *adsp*)
         (type u64 *adsp-insns* *adsp-quiet-gen*)
         (type u8 *adsp-quiet-valid*)
         (type u32 *adsp-run* *adsp-stop* *adsp-in* *adsp-said* *adsp-mmu-said* *adsp-rom-said* *adsp-ptmr-div*
               *adsp-gtmr-div* *adsp-wdog-div* *adsp-wdog-dis* *adsp-out* *adsp-armed*))
(defparameter *adsp* (make-arm))
(defparameter *adsp-insns* 0)
(defparameter *adsp-quiet-valid* 0)
(defparameter *adsp-quiet-gen* 0)
(defparameter *adsp-run* 0)        ; 1 out of reset with its clock on
(defparameter *adsp-stop* 0)       ; 1 stopped by an UNPREDICTABLE step
(defparameter *adsp-in* 0)         ; the AGIC's CPU interface 1's IRQ (1) and FIQ (2) as last told
(defparameter *adsp-out* 0)        ; the PPIs of the timers as last told: 27 (1), 29 (2), 30 (4)
(defparameter *adsp-said* 0)       ; the exceptions said
(defparameter *adsp-mmu-said* 0)
(defparameter *adsp-rom-said* 0)
(defparameter *adsp-ptmr-div* 0)   ; the instructions since the private timer's last tick
(defparameter *adsp-gtmr-div* 0)
(defparameter *adsp-wdog-div* 0)   ; the instructions since the private watchdog's last tick
(defparameter *adsp-wdog-dis* 0)   ; 1 once WATCHDOG_DISABLE saw 0x12345678
(defparameter *adsp-armed* 0)      ; 1 once its reset has been seen asserted

;; a look for a wait (below): 0 none, 1 going on, 2 the wait proven; 1 once a step did what no wait does; the
;; instruction that the step fetched
(declaim (type u32 *adsp-look* *adsp-look-broken* *adsp-look-insn*))
(declaim (type u64 *adsp-look-at* *adsp-look-gap*))
(defparameter *adsp-look-at* 0)         ; the next look begins once *ADSP-INSNS* is this; 0: after the next step
(defparameter *adsp-look-gap* 64)       ; if that look proves nothing, the one after it begins so much later
(defparameter *adsp-look* 0)
(defparameter *adsp-look-broken* 0)
(defparameter *adsp-look-insn* 0)

(defun adsp-reset ()
  "the A9 at its reset: Supervisor mode, ARM state, the vectors low; SCTLR its reset value ([A9TRM] 4.3.9),
   MPIDR CPU 0 of a cluster, CBAR the private region's base (AMISC's PERIPHBASE)"
  (let ((c *adsp*))
    (dotimes (i 32) (setf (aref (arm-cp15 c) i) 0))
    (setf (aref (arm-cp15 c) +cp15-control+) #x00C50078
          (aref (arm-cp15 c) +cp15-mpidr+) #x80000000
          (aref (arm-cp15 c) 30) (dev-reg *amisc* #x08))
    (setf (arm-vbase c) 0 (arm-halted c) 0 (arm-irq-line c) 0 (arm-fiq-line c) 0)
    (arm-reset c)
    (setf (arm-pc c) 0 (arm-exc c) 0))
  (setq *adsp-stop* 0 *adsp-in* 0 *adsp-out* 0 *adsp-ptmr-div* 0 *adsp-gtmr-div* 0
        *adsp-wdog-div* 0 *adsp-wdog-dis* 0 *adsp-quiet-valid* 0 *adsp-look* 0 *adsp-look-at* 0
        *adsp-look-gap* 64)
  (gic-reset *adsp-gic*)
  (gic-ppi-edge *adsp-gic* 0 27)
  (gic-ppi-edge *adsp-gic* 0 29)
  (gic-ppi-edge *adsp-gic* 0 30)
  (dev-reset *adsp-scu*)
  (adsp-tlb-drop-all)
  (adsp-code-all-gone)
  (ape-adsp-wfi 0)
  nil)

(defun adsp-power-reset ()
  "cold reset of the ADSP and its CAR/log tracking (called on system/BPMP reset)"
  (setq *adsp-insns* 0 *adsp-run* 0 *adsp-armed* 0 *adsp-said* 0 *adsp-mmu-said* 0 *adsp-rom-said* 0)
  (adsp-reset))

;;; ---- the private region -------------------------------------------------------------------------

(defun adsp-down-tick (base div)
  "tick a Cortex-A9 down-counter timer/watchdog at BASE (LOAD, COUNTER, CONTROL, STATUS); return new DIV"
  (declare (type u32 base div))
  (let ((ctl (dev-reg *adsp-scu* (+ base 8))))
    (when (logbitp 0 ctl)
      (setq div (+ div 1))
      (when (> div (ldb (byte 8 8) ctl))
        (setq div 0)
        (let ((n (dev-reg *adsp-scu* (+ base 4))))
          (if (= n 0)
              (progn
                (setf (dev-reg *adsp-scu* (+ base 12)) 1)
                (when (and (= base #x620) (logbitp 3 ctl))
                  (setf (dev-reg *adsp-scu* #x630) 1))
                (if (logbitp 1 ctl)
                    (setf (dev-reg *adsp-scu* (+ base 4)) (dev-reg *adsp-scu* base))
                    (setf (dev-reg *adsp-scu* (+ base 8)) (logand ctl #xFFFFFFFE))))
              (setf (dev-reg *adsp-scu* (+ base 4)) (- n 1)))))))
  div)

(defun adsp-ptmr-tick ()
  "the private timer (600h-60Ch), watchdog (620h-62Ch) and global timer (200h-218h): one instruction of the ADSP's"
  (setq *adsp-ptmr-div* (adsp-down-tick #x600 *adsp-ptmr-div*)
        *adsp-wdog-div* (adsp-down-tick #x620 *adsp-wdog-div*))
  (let ((ctl (dev-reg *adsp-scu* #x208)))
    (when (logbitp 0 ctl)
      (setq *adsp-gtmr-div* (+ *adsp-gtmr-div* 1))
      (when (> *adsp-gtmr-div* (ldb (byte 8 8) ctl))
        (setq *adsp-gtmr-div* 0)
        (let* ((lo (wrap 32 (+ (dev-reg *adsp-scu* #x200) 1)))
               (hi (if (= lo 0) (wrap 32 (+ (dev-reg *adsp-scu* #x204) 1)) (dev-reg *adsp-scu* #x204))))
          (setf (dev-reg *adsp-scu* #x200) lo (dev-reg *adsp-scu* #x204) hi)
          ;; the comparator (210h, 214h) reached (>= 64-bit) with it enabled (bit 1): the event flag; auto-increment (bit 3)
          (let ((clo (dev-reg *adsp-scu* #x210))
                (chi (dev-reg *adsp-scu* #x214)))
            (when (and (logbitp 1 ctl) (or (> hi chi) (and (= hi chi) (>= lo clo))))
              (setf (dev-reg *adsp-scu* #x20C) 1)
              (when (logbitp 3 ctl)
                (let ((nlo (wrap 32 (+ clo (dev-reg *adsp-scu* #x218))))
                      (nhi chi))
                  (when (< nlo clo) (setq nhi (wrap 32 (+ nhi 1))))
                  (setf (dev-reg *adsp-scu* #x210) nlo (dev-reg *adsp-scu* #x214) nhi))))))))))

;; The A9's private region but its two interrupt controllers: the SCU (registers kept), the timers. The timers'
;; status registers and the watchdog's reset status are cleared by a 1.
(defun adsp-wdog-magic (w)
  "WATCHDOG_DISABLE: 0x12345678 then 0x87654321 (UNVERIFIED) turns the watchdog's mode off"
  (declare (type u32 w))
  (cond ((= w #x12345678) (setq *adsp-wdog-dis* 1))
        ((and (= *adsp-wdog-dis* 1) (= w #x87654321))
         (setq *adsp-wdog-dis* 0)
         (dev-clear-bits *adsp-scu* #x628 8))
        (t (setq *adsp-wdog-dis* 0))))

(defdevice adsp-scu :size #x2000 :order :le :lanes t :aligned t
  :rest (dev-reg *adsp-scu* off) :rest-write ((dev-store *adsp-scu* off v mask)))

(defdevreg adsp-scu scu-config   #x004 :place (dev-reg *adsp-scu* #x004) :read 0)   ; one CPU, not in SMP mode
(defdevreg adsp-scu gtmr-status  #x20C :place (dev-reg *adsp-scu* #x20C) :fields ((event 0 1 :w1c) (kept 1 31 :ro)))
;; the load writes the counter too
(defdevreg adsp-scu ptmr-load    #x600 :place (dev-reg *adsp-scu* #x600) :write ((dev-store *adsp-scu* #x604 v mask)))
(defdevreg adsp-scu ptmr-status  #x60C :place (dev-reg *adsp-scu* #x60C) :fields ((event 0 1 :w1c) (kept 1 31 :ro)))
(defdevreg adsp-scu wdog-load    #x620 :place (dev-reg *adsp-scu* #x620) :write ((dev-store *adsp-scu* #x624 v mask)))
(defdevreg adsp-scu wdog-status  #x62C :place (dev-reg *adsp-scu* #x62C) :fields ((event 0 1 :w1c) (kept 1 31 :ro)))
(defdevreg adsp-scu wdog-reset-status #x630 :place (dev-reg *adsp-scu* #x630) :fields ((reset 0 1 :w1c) (kept 1 31 :ro)))
(defdevreg adsp-scu wdog-disable #x634 :access :wo :keep 0 :write ((adsp-wdog-magic (dev-merge 0 v mask))))
(define-device-access adsp-scu :read adsp-scu-read :write adsp-scu-write :reset adsp-scu-registers-reset)

(defun adsp-periph-read (off)
  (declare (type u32 off))
  (cond ((and (>= off #x100) (< off #x200)) (gic-cpu-read *adsp-gic* 0 0 (- off #x100)))
        ((and (>= off #x1000) (< off #x2000)) (gic-dist-read *adsp-gic* 0 0 (- off #x1000)))
        (t (adsp-scu-read off))))

(defun adsp-periph-write (off v mask)
  (declare (type u32 off v mask))
  (cond ((and (>= off #x100) (< off #x200)) (gic-cpu-write *adsp-gic* 0 0 (- off #x100) v mask))
        ((and (>= off #x1000) (< off #x2000)) (gic-dist-write *adsp-gic* 0 0 (- off #x1000) v mask))
        (t (adsp-scu-write off v mask)))
  nil)

;; The PL310: the ID and type kept, the maintenance by way and the sync done at once (they read 0, nothing pending)
(defdevice pl310 :size #x1000 :order :le :lanes t :aligned t
  :rest (dev-reg *pl310* off) :rest-write ((dev-store *pl310* off v mask)))

(defdevreg pl310 cache-id    #x000 :access :ro :place (dev-reg *pl310* #x000))
(defdevreg pl310 cache-type  #x004 :access :ro :place (dev-reg *pl310* #x004))
(defdevreg pl310 cache-sync           #x730 :place (dev-reg *pl310* #x730) :read 0)
(defdevreg pl310 invalidate-pa        #x770 :place (dev-reg *pl310* #x770) :read 0)
(defdevreg pl310 invalidate-way       #x77C :place (dev-reg *pl310* #x77C) :read 0)
(defdevreg pl310 clean-pa             #x7B0 :place (dev-reg *pl310* #x7B0) :read 0)
(defdevreg pl310 clean-way            #x7BC :place (dev-reg *pl310* #x7BC) :read 0)
(defdevreg pl310 clean-invalidate-pa  #x7F0 :place (dev-reg *pl310* #x7F0) :read 0)
(defdevreg pl310 clean-invalidate-way #x7FC :place (dev-reg *pl310* #x7FC) :read 0)
(define-device-access pl310 :read pl310-read :write pl310-write :reset pl310-registers-reset)

;;; ---- blocks of its code (src/rec/a32.lisp) --------------------------------------------------------
;;; A kit with the recompiler runs the ADSP's code from DRAM in blocks, by the names that src/rec/a32.lisp's
;;; DEFINE-ARM-SYSTEM-BLOCKS says. A block is what so many ADSP-STEPs in a row do:
;;;   - its instructions are at most those before a timer of the ADSP's own has its event (ADSP-TIMERS-LEFT), and the
;;;     timers count them after it;
;;;   - an access of a device finds the timers and *ADSP-INSNS* as its step would, those of the instructions before it
;;;     counted first, and is the block's last instruction (LLE-DEVICE-TOUCHED), as is one that writes CP15 or the
;;;     code, waits for an interrupt or lets one in (LLE-BLOCK-LEFT-P);
;;;   - the interrupt lines are the first instruction's: only a device or a timer changes them.
;;; A store of a CPU's to a page with a block goes through the bus (SOC-WATCH-CODE), and to a line of 256 bytes that a
;;; block has code of it drops the page's blocks: data beside the code does not. What a device writes by itself is seen
;;; when the ADSP is reset or invalidates its instruction cache.

(define-code-watch :base #x80000000 :bytes #x100000000 :queue 255 :views (0) :stored t) ; +DRAM+, 4 GiB

;; what the pages kept for the blocks' loads and stores (ADSP-PAGE-FOUND) are of
(declaim (type u64 *adsp-pages-gen* *adsp-pages-of*) (type u32 *adsp-pages-mc* *adsp-pages-ptb*))
(defparameter *adsp-pages-gen* 0)       ; *A64-PAGES-GEN* as they were kept; 0: there are none, and no tables yet
(defparameter *adsp-pages-of* 0)        ; the SMMU's switch, the ADSP's ASID register and whether it is User mode
(defparameter *adsp-pages-mc* 0)        ; *TMC-TLB-GEN*
(defparameter *adsp-pages-ptb* 0)       ; the ASID's directory
(define-run-variables *adsp-pages-gen* *adsp-pages-of* *adsp-pages-mc* *adsp-pages-ptb*)

(defun soc-marked-code-written (pa bytes)
  "a store of BYTES at physical PA, to a page with a mark of the ADSP's code"
  (declare (type u64 pa) (type u32 bytes))
  (code-range-check pa bytes)
  nil)
(defun adsp-code-all-gone ()
  "every block of the ADSP's is dropped before the next one runs"
  (setq *code-overflow* 1 *code-stored* 1)
  nil)
(defun soc-marked-code-replaced ()
  "RAM's bytes are others: no block stays, and the tables of the pages kept, which are in the wide space too, are made
   anew"
  (setq *adsp-pages-gen* 0)
  (adsp-code-all-gone))

(declaim (type u32 *lle-leave* *lle-in-block* *lle-block-touched* *lle-block-pc*) (type u64 *lle-code-at*))
(defparameter *lle-leave* 0)            ; 1: the block ends with the instruction that runs
(defparameter *lle-in-block* 0)
(defparameter *lle-block-touched* 0)    ; 1: the instructions before the one that runs are counted
(defparameter *lle-block-pc* 0)
(defparameter *lle-code-at* 0)          ; the page of the block's code in DRAM
(define-run-variables *lle-leave* *lle-in-block* *lle-block-touched* *lle-block-pc* *lle-code-at*)

(defun lle-pass (n)
  "N instructions of a block are counted; no timer has an event in them"
  (declare (type u32 n))
  (when (> n 0)
    (setq *adsp-insns* (+ *adsp-insns* n))
    (adsp-timers-count n))
  nil)

(defun lle-block-before ()
  "how many instructions of the block are before the one at the pc: Thumb's are of two lengths"
  (let ((pc (arm-pc *adsp*)) (at *lle-block-pc*) (n 0))
    (declare (type u32 pc at n))
    (if (logbitp 5 (arm-cpsr *adsp*))
        (loop
          (when (>= at pc) (return n))
          (let ((first (wmem-read 16 (logior *lle-code-at* (logand at #xFFF)) :le)))
            (setq at (+ at (if (isa.a32::thumb32-first-p first) 4 2))
                  n (+ n 1))))
        (ash (- pc at) -2))))

(defun lle-device-touched ()
  (when (and (= *lle-in-block* 1) (= *lle-block-touched* 0))
    (setq *lle-leave* 1 *lle-block-touched* 1)
    (lle-pass (lle-block-before)))
  nil)

;;; ---- the bus ----------------------------------------------------------------------------------------

(defun adsp-word-read (a)
  "the word at the ADSP's A (aligned) outside DRAM"
  (declare (type u32 a))
  (lle-device-touched)
  (cond ((< a #x40) (ape-read32 (+ #x702EF700 a)))
        ((< a #x400000)
         (when (= *adsp-rom-said* 0)
           (setq *adsp-rom-said* 1)
           (say 1 "nx adsp: a read of AROM at " (hex a 8) " (reads 0; said once)"))
         0)
        ((< a #xC00000) (aram-read32 a))
        ((< a #xC02000) (adsp-periph-read (logand a #x1FFC)))
        ((< a #xC03000) (pl310-read (logand a #xFFC)))
        ((and (>= a #x702C0000) (< a #x70300000)) (ape-read32-lines a))
        (t 0)))

(defun adsp-word-write (a v mask)
  (declare (type u32 a v mask))
  (lle-device-touched)
  (cond ((< a #x40) (ape-write32 (+ #x702EF700 a) v mask))
        ((< a #xC00000) (aram-write32 a v mask))
        ((< a #xC02000) (adsp-periph-write (logand a #x1FFC) v mask))
        ((< a #xC03000) (pl310-write (logand a #xFFC) v mask))
        ((and (>= a #x702C0000) (< a #x70300000)) (ape-write32 a v mask)))
  nil)

(defun adsp-direct-p (a)
  "is the ADSP's A outside DRAM (the EVP, AROM, ARAM, the private region, the PL310, the APE's registers)?"
  (declare (type u32 a))
  (or (< a #x01000000) (and (>= a #x702C0000) (< a #x70300000))))

(defun adsp-look-read (pa a)
  "during a look: a read at PA, which the SMMU puts at A: DRAM's page and those of the SMMU's entries are marked"
  (declare (type u32 pa) (type u64 a))
  (let ((e1 (tmc-entry-address *mc* #xAB8 pa 1)) (e2 (tmc-entry-address *mc* #xAB8 pa 2)))
    (declare (type u64 e1 e2))
    (unless (= e1 0) (soc-watch e1))
    (unless (= e2 0) (soc-watch e2))
    (if (or (< a +dram+) (>= (- a +dram+) *dram-size*)) (setq *adsp-look-broken* 1) (soc-watch a)))
  nil)

(defun adsp-phys-read (pa size)
  "SIZE bytes (1, 2, 4) at physical address PA (aligned to SIZE)"
  (declare (type u32 pa size))
  (if (adsp-direct-p pa)
      (progn (when (= *adsp-look* 1) (setq *adsp-look-broken* 1))
             (dev-lane-value (adsp-word-read (logand pa #xFFFFFFFC)) pa size))
      (let ((a (tmc-translate-checked *mc* #xAB8 pa +tmc-dir-compat+)))
        (declare (type u64 a))
        (when (= a +tmc-fault+) (setq a pa *adsp-look-broken* 1))
        (when (< a +dram+) (lle-device-touched))
        (when (and (= *adsp-look* 1) (= *adsp-wait-watch* *soc-watch-gen*)) (adsp-look-read pa a))
        (soc-read a size))))

(defun adsp-phys-write (pa size v)
  "SIZE bytes (1, 2, 4) of V to physical address PA (aligned to SIZE)"
  (declare (type u32 pa size v))
  (if (adsp-direct-p pa)
      (adsp-word-write (logand pa #xFFFFFFFC) (wrap 32 (ash v (dev-lane-shift pa))) (dev-lane-mask pa size))
      (let ((a (tmc-translate *mc* #xAB8 pa)))
        (declare (type u64 a))
        (when (< a +dram+) (lle-device-touched))
        (soc-write a size v)))
  nil)

(defun adsp-walk-read32 (a) (declare (type u32 a)) (adsp-phys-read a 4))
(defun adsp-walk-root (va) (declare (type u64 va)) (arm-short-root *adsp* va))

(declaim (type u32 *adsp-mmu-status*))
(defparameter *adsp-mmu-status* 0)     ; the last translation's fault status, 0 none
(defun adsp-mmu-stop (va access level reason)
  (declare (type u64 va) (type u8 access level reason) (ignore va access))
  (setq *adsp-mmu-status* (arm-short-status level reason))
  0)

;; The A9's tables (src/isa/arm/a32/short.lisp). *ADSP-TLB* has the section or supersection held for each MiB of
;; virtual addresses, 0 none. A write of SCTLR, TTBR0, TTBR1 or TTBCR leaves it (the maintenance is the program's,
;; [ARMARM7] *(unverified: from memory)*), and a save state has it: the firmware runs from a held section while the
;; table under it is empty. The other pages are in a TLB of 64 places, which goes at each write of a register that the
;; walk reads: without it each fetch read the tables, two reads through the SMMU.
(defpt adsp-mmu :format arm-short :storage (:bus adsp-walk 32) :form :fine :root (:by adsp-walk-root)
  :env ((dacr (aref (arm-cp15 *adsp*) +cp15-dacr+)) (afe (ldb (byte 1 29) (aref (arm-cp15 *adsp*) +cp15-control+))))
  :hold (*adsp-tlb* ng) :tlb-bits 6 :fault adsp-mmu-stop)
;; a save state has the held sections and not the TLB, which the state's load empties (ADSP-WAIT-DROP)
(define-run-variables *adsp-mmu-pt-tlb* *adsp-mmu-pt-tlb-gen*)

;; What a block's interpreted access found is kept for the blocks' own loads and stores (ARM-PAGE-KEEP,
;; src/isa/arm/a32/pages.lisp): DRAM that has no other effect, a store's only while no page's mark or block has to hear
;; of it, whoever's (SOC-KEPT-PAGE-MARKED). The pages go with the ADSP's TLB, and before a block where the SMMU's
;; translation of the ADSP, its TLB, the mode's rights or what the main cores keep of the same memory is another
;; (ADSP-PAGES-CHECK).
(defmacro adsp-with-pages (&body body)
  "BODY where the build keeps the ADSP's pages (the switch a32-pages)"
  (when (a32-pages-p) `(progn ,@body)))

(defun adsp-page-found (va pa store)
  "an access of the ADSP's at VA, with every right it needs, is one at PA before the SMMU"
  (declare (type u32 va pa store) (ignorable va pa store))
  (adsp-with-pages
    (when (and (= *lle-in-block* 1) (not (adsp-direct-p pa)))
      (let ((a (tmc-translate-checked *mc* #xAB8 (logand pa #xFFFFF000) +tmc-dir-compat+)))
        (declare (type u64 a))
        (when (and (/= a +tmc-fault+) (>= a +dram+) (= (soc-ram-fetch-direct-p a 1) 1)
                   (or (= store 0) (and (= (soc-marked-p a) 0) (not (isa.a64:a64-code-page-p a)))))
          (when (= store 1) (soc-store-kept a))
          (arm-page-keep va a store)))))
  nil)

(defun soc-kept-page-marked (pa)
  "something is kept by the page of physical PA from now on (a wait's proof, a block): the ADSP's blocks store to it by
   the bus again. A mark is of every page with the same 12 low bits of its number"
  (declare (type u64 pa) (ignorable pa))
  (adsp-with-pages (unless (= *adsp-pages-gen* 0) (arm-store-page-forget pa #xFFF000)))
  nil)

(defun adsp-pages-gone ()
  "the ADSP's MMU may translate another way"
  (adsp-with-pages (unless (= *adsp-pages-gen* 0) (arm-pages-forget)))
  nil)

(defun adsp-pages-check ()
  "before a block: the pages kept are still right, or go"
  (adsp-with-pages
    (let* ((asid (dev-reg *mc* #xAB8)) (ptb (aref (tmc-ptb *mc*) (logand asid 127)))
           (of (logior (ash (the u64 asid) 32) (ash (logand (dev-reg *mc* #x10) 1) 1)
                       (if (= (logand (arm-cpsr *adsp*) #x1F) #x10) 1 0))))
      (declare (type u32 asid ptb) (type u64 of))
      (unless (and (= *adsp-pages-gen* isa.a64:*a64-pages-gen*) (= *adsp-pages-of* of)
                   (= *adsp-pages-mc* (tmc-tlb-gen)) (= *adsp-pages-ptb* ptb))
        (if (= *adsp-pages-gen* 0) (arm-pages-clear) (arm-pages-forget))
        (setq *adsp-pages-gen* isa.a64:*a64-pages-gen* *adsp-pages-of* of
              *adsp-pages-mc* (tmc-tlb-gen) *adsp-pages-ptb* ptb))))
  nil)

(defun adsp-tlb-drop-all ()
  (pt-invalidate adsp-mmu)
  (adsp-pages-gone)
  nil)

(defun adsp-mmu-translate (va write-p user-p)
  "the ADSP's address VA -> (values pa fault-status), the status 0 without a fault"
  (declare (type u32 va))
  (setq *adsp-mmu-status* 0)
  (let ((pa (pt-translate adsp-mmu va (logior (if write-p +pt-write+ +pt-read+) (if user-p +pt-user+ 0)))))
    (declare (type u64 pa))
    (values (wrap 32 pa) *adsp-mmu-status*)))

(defun adsp-mmu-fault (va write-p fs)
  "record a short-descriptor translation/domain/permission fault in DFSR and DFAR (UNVERIFIED)"
  (declare (type u32 va fs))
  (setq *adsp-look-broken* 1)
  (let ((cp (arm-cp15 *adsp*)))
    (setf (aref cp +cp15-dfsr+) (logior (if write-p #x800 0) (logand fs #xF))
          (aref cp +cp15-far+) va))
  (when (< *adsp-mmu-said* 8)
    (setq *adsp-mmu-said* (+ *adsp-mmu-said* 1))
    (if write-p
        (say 1 "nx adsp: MMU fault " (udec fs) " (write) at VA " (hex va 8))
        (say 1 "nx adsp: MMU fault " (udec fs) " (read) at VA " (hex va 8))))
  nil)

(defun adsp-read (a size)
  "SIZE bytes (1, 2, 4) at the ADSP's address A (aligned to SIZE; ADSP-STEP has set *APE-MASTER*)"
  (declare (type u32 a size))
  (if (logbitp 0 (aref (arm-cp15 *adsp*) +cp15-control+))
      (multiple-value-bind (pa fs)
          (adsp-mmu-translate a nil (= (logand (arm-cpsr *adsp*) #x1F) #x10))
        (if (= fs 0)
            (progn (adsp-page-found a pa 0) (adsp-phys-read pa size))
            (progn (adsp-mmu-fault a nil fs) 0)))
      (progn (adsp-page-found a a 0) (adsp-phys-read a size))))

(defun adsp-write (a size v)
  "SIZE bytes (1, 2, 4) of V to the ADSP's address A (aligned to SIZE)"
  (declare (type u32 a size v))
  (if (logbitp 0 (aref (arm-cp15 *adsp*) +cp15-control+))
      (multiple-value-bind (pa fs)
          (adsp-mmu-translate a t (= (logand (arm-cpsr *adsp*) #x1F) #x10))
        (if (= fs 0)
            (progn (adsp-page-found a pa 1) (adsp-phys-write pa size v))
            (adsp-mmu-fault a t fs)))
      (progn (adsp-page-found a a 1) (adsp-phys-write a size v)))
  nil)

(defun adsp-read-any (a size)
  "SIZE bytes at A, aligned or not (the A9 reads a word or a halfword that is not aligned: SCTLR.A 0), a byte
   at a time when not. In a block by the page kept for its own loads, where there is one: a PUSH or an LDM is the
   interpreter's there, a call for each register. The page is of the mode that the block began in, which an instruction that
   changes it ends (LLE-BLOCK-LEFT-P)"
  (declare (type u32 a size))
  (adsp-with-pages
    (when (= *lle-in-block* 1)
      (let ((at (arm-page-place a size 0)))
        (declare (type u64 at))
        (unless (= at #xFFFFFFFFFFFFFFFF)
          (return-from adsp-read-any
            (case size (4 (wmem-read 32 at :le)) (2 (wmem-read 16 at :le)) (t (wmem-read 8 at))))))))
  (if (= (logand a (- size 1)) 0)
      (let ((v (adsp-read a size)))
        (declare (type u32 v))
        ;; the instruction: its word, or its one or two halfwords, the first in the high half
        (when (= *adsp-look* 1)
          (cond ((and (= a (arm-pc *adsp*)) (= *adsp-look-insn* #xFFFFFFFF)) (setq *adsp-look-insn* v))
                ((and (= size 2) (= a (wrap 32 (+ (arm-pc *adsp*) 2))) (>= *adsp-look-insn* #xE800)
                      (< *adsp-look-insn* #x10000))
                 (setq *adsp-look-insn* (logior (ash *adsp-look-insn* 16) v)))))
        v)
      (let ((v 0))
        (dotimes (k size) (setq v (logior v (ash (adsp-read (wrap 32 (+ a k)) 1) (* 8 k)))))
        v)))

(defun adsp-write-any (a size v)
  (declare (type u32 a size v))
  (setq *adsp-look-broken* 1)
  (adsp-with-pages
    (when (= *lle-in-block* 1)
      (let ((at (arm-page-place a size 1)))
        (declare (type u64 at))
        (unless (= at #xFFFFFFFFFFFFFFFF)
          (case size
            (4 (wmem-write 32 at v :le))
            (2 (wmem-write 16 at (ldb (byte 16 0) v) :le))
            (t (wmem-write 8 at (ldb (byte 8 0) v))))
          (return-from adsp-write-any nil)))))
  (if (= (logand a (- size 1)) 0)
      (adsp-write a size v)
      (dotimes (k size) (adsp-write (wrap 32 (+ a k)) 1 (ldb (byte 8 (* 8 k)) v))))
  nil)

;;; ---- CP15's hook -------------------------------------------------------------------------------------

(defun arm-cp15-written (cpu key value)
  "the ADSP's CP15: update PAR on stage-1 AT translations (c7, c8, 0..3) when the MMU is enabled; the TLB's
   maintenance (c8), and what the walk reads (c1, c2, c3, and c13's ASID); and the instruction cache's maintenance (c7,
   c1 and c5): code that a device wrote to memory by itself is seen from there on, as on the A9. A block ends with such
   a write (LLE-BLOCK-LEFT-P)"
  (declare (type arm cpu) (type (unsigned-byte 16) key) (type (unsigned-byte 32) value) (ignore cpu))
  (setq *lle-leave* 1)
  (when (or (= key #x0710) (= key #x0750) (= key #x0751)) (adsp-code-all-gone))
  (let ((cp (arm-cp15 *adsp*)))
    (when (and (= (logand key #xFFFC) #x0780) (logbitp 0 (aref cp +cp15-control+)))
      (multiple-value-bind (pa fs)
          (adsp-mmu-translate (logand value #xFFFFF000) (logbitp 0 key) (logbitp 1 key))
        (setf (aref cp isa.a32::+cp15-par+)
              (if (= fs 0) (logand pa #xFFFFF000) (logior 1 (ash fs 1)))))))
  (when (= (logand key #xFF00) #x0800)
    (adsp-pages-gone)
    (case (logand key 7)
      (0 (adsp-tlb-drop-all))
      ((1 3) (pt-invalidate adsp-mmu value))
      (t (pt-tlb-drop adsp-mmu))))              ; 2, by ASID: the held are global
  (when (case (ash key -8) ((1 2 3) t) (13 (< (logand key #xFF) 2)) (t nil))
    (pt-tlb-drop adsp-mmu)
    (adsp-pages-gone))
  nil)

;;; ---- the step ------------------------------------------------------------------------------------------

(defun adsp-say-regs ()
  (let ((c *adsp*))
    (host-write-string "nx adsp:")
    (dotimes (i 15) (host-write-string " r") (host-write-udec i) (host-write-string "=") (host-write-hex (aref (arm-r c) i) 8))
    (host-write-string " pc=") (host-write-hex (arm-pc c) 8)
    (host-write-string " cpsr=") (host-write-hex (arm-cpsr c) 8)
    (host-newline)))

(defun adsp-timer-lines ()
  "the timers' interrupts: the global timer's (1), the private timer's (2), the watchdog's (4)"
  (logior (if (logbitp 2 (dev-reg *adsp-scu* #x208)) (dev-reg *adsp-scu* #x20C) 0)
          (ash (if (logbitp 2 (dev-reg *adsp-scu* #x608)) (dev-reg *adsp-scu* #x60C) 0) 1)
          (ash (if (logbitp 2 (dev-reg *adsp-scu* #x628)) (dev-reg *adsp-scu* #x62C) 0) 2)))

(defun adsp-lines ()
  "the core's IRQ and FIQ: the A9's controller, its PPIs the AGIC's interface 1 and the timers"
  (let ((i (logior (gic-irq *agic* 1) (ash (gic-fiq *agic* 1) 1)))
        (o (adsp-timer-lines)))
    (unless (= i *adsp-in*)
      (gic-ppi *adsp-gic* 0 31 (logand i 1))
      (gic-ppi *adsp-gic* 0 28 (ash i -1))
      (setq *adsp-in* i))
    (unless (= o *adsp-out*)
      (gic-ppi *adsp-gic* 0 27 (logand o 1))
      (gic-ppi *adsp-gic* 0 29 (ldb (byte 1 1) o))
      (gic-ppi *adsp-gic* 0 30 (ldb (byte 1 2) o))
      (setq *adsp-out* o))
    (let ((c *adsp*))
      (if (= (logand (gic-cpu-read *adsp-gic* 0 0 0) 3) 0)
          (setf (arm-irq-line c) (logand i 1) (arm-fiq-line c) (ash i -1))
          (setf (arm-irq-line c) (gic-irq *adsp-gic* 0) (arm-fiq-line c) (gic-fiq *adsp-gic* 0)))))
  nil)

(declaim (inline adsp-quiet-p))
(defun adsp-quiet-p ()
  "1 when ADSP-STEP is a proven no-op until *SOC-HALT-GEN* changes (CAR write or reset)"
  (if (and (= *adsp-quiet-valid* 1) (= *adsp-quiet-gen* *soc-halt-gen*)) 1 0))

(defun adsp-live-p ()
  "1 while the ADSP runs, a step of it in each step of the machine"
  (if (and (= *adsp-run* 1) (= *adsp-stop* 0)) 1 0))

(defun adsp-ran ()
  "after what the ADSP ran: whether it waits for an interrupt, told, and an exception that it raised, taken"
  (let ((c *adsp*))
    (ape-adsp-wfi (arm-halted c))
    (unless (= (arm-exc c) 0)
      (setq *adsp-look-broken* 1)
      (let ((e (arm-exc c)) (pc (arm-pc c)))
        (when (< *adsp-said* 64)
          (setq *adsp-said* (+ *adsp-said* 1))
          (say 1 "nx adsp: exception " (udec e) " (1 undefined, 2 unpredictable, 3 svc, 4 bkpt, 5 alignment) at "
               (hex pc 8) " after " (udec *adsp-insns*) " instructions")
          (adsp-say-regs))
        (when (= (arm-take-exception c) 0)
          (setq *adsp-stop* 1 *adsp-quiet-valid* 1 *adsp-quiet-gen* *soc-halt-gen*)
          (say 0 "nx adsp: stopped at " (hex pc 8) " (an UNPREDICTABLE step)")
          (adsp-say-regs)))))
  nil)

(defun adsp-step-done ()
  "the instruction that ran is counted"
  (setq *adsp-insns* (+ *adsp-insns* 1))
  (adsp-ptmr-tick)
  (adsp-ran))

(declaim (type u64 *adsp-turn-touch* *adsp-turn-halt*))
(defparameter *adsp-turn-touch* 0)      ; *SOC-TOUCH-GEN* and *SOC-HALT-GEN* as the turn began
(defparameter *adsp-turn-halt* 0)
(define-run-variables *adsp-turn-touch* *adsp-turn-halt*)
(defun adsp-turn-over-p ()
  "did the ADSP change what another CPU asks for, or something wake one, since its turn began?"
  (or (/= *adsp-turn-touch* *soc-touch-gen*) (/= *adsp-turn-halt* *soc-halt-gen*)))

(defun lle-blocks-run-p ()
  "may the ADSP run a block? Not in a look for a wait, which asks of each instruction, nor once something ended the
   turn (ADSP-TURN)"
  (and (not (adsp-turn-over-p)) (= *adsp-run* 1) (= *adsp-stop* 0) (/= *adsp-look* 1) (= (arm-halted *adsp*) 0)
       (let ((cpu *adsp*)) (with-isa (isa.a32::a32) (not (interrupt-p))))))

(defun lle-quiet-insns (most)
  "how many instructions, up to MOST, the ADSP may run at once before a timer of its own has its event"
  (declare (type u64 most))
  (wrap 32 (min most #xFFFFFFFF (adsp-timers-left))))

(defun lle-block-begin ()
  "a block of the ADSP's runs from its pc"
  (setq *lle-leave* 0 *lle-block-touched* 0 *lle-in-block* 1 *lle-block-pc* (arm-pc *adsp*)
        *ape-master* 1)
  (adsp-pages-check)
  nil)

(defun lle-block-end (ran)
  "the block ran RAN instructions"
  (declare (type u32 ran))
  (setq *lle-in-block* 0 *ape-master* 0)
  (if (= *lle-block-touched* 1)
      (adsp-step-done)                  ; those before the access of a device are counted
      (progn (lle-pass ran) (adsp-ran)))
  nil)

(defun lle-block-left-p (cpu)
  (declare (type arm cpu))
  (or (= *lle-leave* 1) (adsp-turn-over-p) (/= *code-stored* 0) (/= (arm-halted cpu) 0)
      (with-isa (isa.a32::a32) (interrupt-p))
      ;; the pages kept are the mode's that the block began in
      (/= (if (= (logand (arm-cpsr cpu) #x1F) #x10) 1 0) (logand *adsp-pages-of* 1))))

(defun lle-code-page (va)
  "the page of DRAM that holds the ADSP's code at VA, counted from the first; all ones for a VA with none"
  (declare (type u32 va))
  (let ((pa va) (fs 0))
    (declare (type u32 pa fs))
    (when (logbitp 0 (aref (arm-cp15 *adsp*) +cp15-control+))
      (multiple-value-setq (pa fs) (adsp-mmu-translate va nil (= (logand (arm-cpsr *adsp*) #x1F) #x10))))
    (if (or (/= fs 0) (adsp-direct-p pa))
        #xFFFFFFFF
        (let ((a (tmc-translate-checked *mc* #xAB8 pa +tmc-dir-compat+)))
          (declare (type u64 a))
          (if (or (= a +tmc-fault+) (< a +dram+) (>= (- a +dram+) #x100000000)
                  (= (soc-ram-fetch-direct-p (logand a #xFFFFFFFFFFFFF000) *soc-ns*) 0))
              #xFFFFFFFF
              (progn (setq *lle-code-at* (logand a #xFFFFFFFFFFFFF000))
                     (wrap 32 (ash (- a +dram+) -12))))))))

(defun lle-code-read (bits va)
  "BITS (16 or 32) of a block's code at VA, in the page LLE-CODE-PAGE found; that page then holds code"
  (declare (type u32 bits va))
  (let ((p (logior *lle-code-at* (logand va #xFFF))))
    (declare (type u64 p))
    (code-mark p)
    (soc-watch-code p)
    (if (= bits 16) (wmem-read 16 p :le) (wmem-read 32 p :le))))

;; the ADSP's blocks, up to a count of instructions or until something else has to happen
(define-cpu-system-blocks arm lle-blocks :cpu *adsp* :say lle-blocks-say)

(defun adsp-follow-reset ()
  "the ADSP's reset as the CAR has it: 1 while it is out of it"
  (when (logbitp 7 (dev-reg *car* #x2A4)) (setq *adsp-armed* 1))
  (let ((run (if (and (= *adsp-armed* 1) (logbitp 7 (dev-reg *car* #x298)) (not (logbitp 7 (dev-reg *car* #x2A4))))
                 1 0)))
    (unless (= run *adsp-run*)
      (setq *adsp-run* run)
      (if (= run 1)
          (progn (adsp-reset)
                 (say 1 "nx adsp: out of reset, its reset vector " (hex (dev-reg *amc* #x720) 8)))
          (progn (ape-adsp-wfi 0)
                 (say 1 "nx adsp: held in reset after " (udec *adsp-insns*) " instructions"))))
    run))

(defun adsp-step ()
  "one step of the ADSP when it runs; its reset followed"
  (when (= (adsp-quiet-p) 1) (return-from adsp-step nil))
  (let ((run (adsp-follow-reset)))
    (when (and (= run 1) (= *adsp-stop* 0))
      (let ((c *adsp*))
        (adsp-lines)
        (setq *ape-master* 1)
        (arm-step c)
        (setq *ape-master* 0)
        (adsp-step-done)))
    (if (or (= *adsp-run* 0) (/= *adsp-stop* 0))
        (setq *adsp-quiet-valid* 1 *adsp-quiet-gen* *soc-halt-gen*)
        (setq *adsp-quiet-valid* 0)))
  nil)

;;; ---- waiting (core/waitturn.lisp's proof, a step at a time) --------------------------------------------

;; Audio's firmware mostly waits: it halts (WFI), or goes round a loop that asks nothing. Unlike the BPMP's waits
;; (BPMP-WAIT-TURN) the main cores work meanwhile, a step of theirs for each of its, so the proof is made while the ADSP
;; steps beside them, and holds while nothing of theirs reaches it. The proof is a turn of at most +ADSP-WAIT-MOST+
;; steps in which
;;   - each instruction only computes in the registers compared (DEFINE-WAIT-INSNS), in the same mode: none is an
;;     interrupt's entry (one that is masked may be up);
;;   - each read (the instructions, the MMU's and the SMMU's tables too) is of DRAM, its page marked (SOC-WATCH); a
;;     device's ends the look, and so does a store;
;;   - the registers come back to what they were at its begin.
;; Its next turns are the same until a marked page is stored to (*SOC-WATCH-GEN*), a device's register is written or a
;; device may write memory (*SOC-TOUCH-GEN*), the AGIC's outputs change, or a timer of its own fires, which is counted
;; ahead (ADSP-TIMERS-LEFT). The registers of each step of the turn are kept, so the wait may end in any step of it.
;; A halted ADSP waits with a turn of one step that reads nothing.
;; A look that proves nothing makes the way to the next one twice as long, up to 1024 instructions: a CPU at work is
;; seldom stepped, and a wait that begins then is run a little longer before it is counted, which changes nothing else.
;; A proof makes the way short again (a halt is one).
;; A machine that never calls ADSP-STEP-LOOKING steps as ever: the reference of the tests.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun arm-wait-expanded (isa form)
    "FORM with ISA.A32's own macros, FEATURE-CASE, INSN-PC, MODEL-VALUE and MODEL-HAS expanded for ISA,
     keeping BRANCH-TO (core/waitturn.lisp)"
    (let ((*isa-context* isa) (pkg (find-package :isa.a32)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote) (cdr (last x))) x)
                       ((member (car x) '(let let*))
                        (list* (car x)
                               (mapcar (lambda (b) (if (consp b) (list (first b) (walk (second b))) b))
                                       (second x))
                               (mapcar #'walk (cddr x))))
                       ((or (member (car x) '(feature-case insn-pc model-value model-has))
                            (and (symbolp (car x)) (eq (symbol-package (car x)) pkg)
                                 (not (eq (car x) 'branch-to)) (macro-function (car x))))
                        (walk (macroexpand-1 x)))
                       (t (mapcar #'walk x)))))
        (walk form))))
  (defun adsp-a32-expanded (form) (arm-wait-expanded 'isa.a32::a32 form))
  (defun adsp-t32-expanded (form) (arm-wait-expanded 'isa.a32::t32 form))
  (defun adsp-t16-expanded (form) (arm-wait-expanded 'isa.a32::t16 form)))

;; ARM-EXCEPTION-RETURN stands in every instruction that writes a register given by its number: one that takes it
;; changes the mode, which ADSP-STEP-LOOKING sees. ARM-ALIGNMENT-ASKED reads a register that no such instruction writes
(define-wait-insns adsp-a32-waits-p isa.a32::a32 :files (gpr cpsr)
  :decode isa.a32::a32-word-decode :expand adsp-a32-expanded
  :calls (isa.a32::arm-exception-return isa.a32::arm-alignment-asked))
(define-wait-insns adsp-t32-waits-p isa.a32::t32 :files (gpr cpsr)
  :decode isa.a32::t32-decode :expand adsp-t32-expanded
  :calls (isa.a32::arm-exception-return isa.a32::arm-alignment-asked))
(define-wait-insns adsp-t16-waits-p isa.a32::t16 :files (gpr cpsr)
  :decode isa.a32::t16-decode :expand adsp-t16-expanded
  :calls (isa.a32::arm-exception-return isa.a32::arm-alignment-asked))

(defconstant +adsp-wait-most+ 16)
(defconstant +adsp-wait-row+ 18)          ; R0-R14, the pc, the next pc, CPSR
(declaim (type (simple-array (unsigned-byte 32) (288)) *adsp-wait-rows*)
         (type u32 *adsp-wait-n* *adsp-wait-at*)
         (type u64 *adsp-wait-watch* *adsp-wait-touch* *adsp-waited* *adsp-stepped*))
(defparameter *adsp-wait-rows* (make-array 288 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *adsp-wait-n* 0)            ; the steps kept; proven: the turn's
(defparameter *adsp-wait-at* 0)           ; proven: the step of the turn that comes next
(defparameter *adsp-wait-watch* 0)        ; *SOC-WATCH-GEN* and *SOC-TOUCH-GEN* as the look began
(defparameter *adsp-wait-touch* 0)
(defparameter *adsp-waited* 0)            ; the steps counted and not run
(defparameter *adsp-stepped* 0)           ; those a turn ran outside blocks
(define-run-variables *adsp-look* *adsp-look-at* *adsp-look-gap* *adsp-look-broken* *adsp-look-insn*
  *adsp-wait-rows* *adsp-wait-n* *adsp-wait-at* *adsp-wait-watch* *adsp-wait-touch* *adsp-waited* *adsp-stepped*)

(defun adsp-wait-keep (k)
  "the registers as they are, in row K"
  (declare (type u32 k))
  (let ((c *adsp*) (b (* k +adsp-wait-row+)))
    (declare (type u32 b))
    (dotimes (i 15) (setf (aref *adsp-wait-rows* (+ b i)) (aref (arm-r c) i)))
    (setf (aref *adsp-wait-rows* (+ b 15)) (arm-pc c)
          (aref *adsp-wait-rows* (+ b 16)) (arm-npc c)
          (aref *adsp-wait-rows* (+ b 17)) (arm-cpsr c)))
  nil)

(defun adsp-wait-back-p ()
  "are the registers those of row 0?"
  (let ((c *adsp*))
    (and (= (aref *adsp-wait-rows* 15) (arm-pc c))
         (= (aref *adsp-wait-rows* 16) (arm-npc c))
         (= (aref *adsp-wait-rows* 17) (arm-cpsr c))
         (dotimes (i 15 t)
           (unless (= (aref *adsp-wait-rows* i) (aref (arm-r c) i)) (return nil))))))

(defun adsp-wait-drop ()
  "before a save state is loaded: forget any ADSP wait proof or look in progress, and what the TLB has of the machine
   that was"
  (pt-tlb-drop adsp-mmu)
  (setq *adsp-look* 0 *adsp-look-at* 0 *adsp-look-gap* 64)
  nil)

(defun adsp-look-begin ()
  "the next step is the first of a look"
  (setq *adsp-look* 1 *adsp-look-broken* 0 *adsp-wait-n* 0 *adsp-wait-at* 0
        *adsp-wait-watch* *soc-watch-gen* *adsp-wait-touch* *soc-touch-gen*)
  nil)

(defun adsp-look-failed ()
  "the steps looked at are no wait"
  (setq *adsp-look* 0 *adsp-look-at* (+ *adsp-insns* *adsp-look-gap*) *adsp-look-gap* (min 1024 (* 2 *adsp-look-gap*)))
  nil)

(defun adsp-look-proved ()
  "the steps kept are a turn of a wait"
  (setq *adsp-look* 2 *adsp-look-gap* 64)
  nil)

(defun adsp-step-looking ()
  "ADSP-STEP, looked at: whether it is a step of a wait"
  (let ((c *adsp*))
    (when (= *adsp-look* 2) (adsp-look-begin))          ; a wait that something ended
    (if (= *adsp-look* 0)
        (progn
          (adsp-step)
          (when (or (/= (arm-halted c) 0) (>= *adsp-insns* *adsp-look-at*)) (adsp-look-begin)))
        (let ((cpsr (arm-cpsr c)) (halted (arm-halted c)))
          (declare (type u32 cpsr halted))
          (adsp-wait-keep *adsp-wait-n*)
          (setq *adsp-look-insn* #xFFFFFFFF)
          (adsp-step)
          (cond ((or (/= *adsp-look-broken* 0) (= *adsp-run* 0) (/= *adsp-stop* 0))
                 (adsp-look-failed))
                ;; something else happened during the look: it begins again
                ((or (/= *adsp-wait-watch* *soc-watch-gen*) (/= *adsp-wait-touch* *soc-touch-gen*)) (adsp-look-begin))
                ((/= halted 0)
                 (if (and (/= (arm-halted c) 0) (= *adsp-wait-n* 0))
                     (progn (setq *adsp-wait-n* 1) (adsp-look-proved))
                     (adsp-look-failed)))
                ((or (/= (logand (logxor cpsr (arm-cpsr c)) 31) 0) (/= (arm-halted c) 0)
                     (= *adsp-look-insn* #xFFFFFFFF)
                     (= (if (logbitp 5 cpsr)
                            (if (>= (ash *adsp-look-insn* -16) 1)
                                (adsp-t32-waits-p *adsp-look-insn*)
                                (adsp-t16-waits-p *adsp-look-insn*))
                            (adsp-a32-waits-p *adsp-look-insn*))
                        0))
                 (adsp-look-failed))
                (t (setq *adsp-wait-n* (+ *adsp-wait-n* 1))
                   (cond ((adsp-wait-back-p) (adsp-look-proved))
                         ((= *adsp-wait-n* +adsp-wait-most+) (adsp-look-failed))))))))
  nil)

(defun adsp-look-left ()
  "how many instructions the ADSP runs, the last one the one after which ADSP-STEP-LOOKING begins its next look; it
   begins one after a halt besides, which ends a block"
  (if (> *adsp-look-at* *adsp-insns*) (- *adsp-look-at* *adsp-insns*) 1))

(defun adsp-turn (most)
  "ADSP-STEP-LOOKING up to MOST times (at least once), to the step that ends the ADSP's turn (ADSP-TURN-OVER-P) or
   proves a wait -> how many. What is no look runs in blocks where it may: they end where the steps would"
  (declare (type u32 most))
  (let ((c *adsp*) (n 0))
    (declare (type u32 n))
    (setq *adsp-turn-touch* *soc-touch-gen* *adsp-turn-halt* *soc-halt-gen*)
    (loop
      (let ((ran 0))
        (declare (type u32 ran))
        (when (and (= *adsp-look* 0) (= (adsp-quiet-p) 0) (= (adsp-follow-reset) 1) (= *adsp-stop* 0))
          (adsp-lines)
          (setq ran (wrap 32 (lle-blocks (min (- most n) (adsp-look-left)))))
          (when (and (> ran 0) (or (/= (arm-halted c) 0) (>= *adsp-insns* *adsp-look-at*))) (adsp-look-begin)))
        (when (= ran 0)
          (adsp-step-looking)
          (setq ran 1 *adsp-stepped* (+ *adsp-stepped* 1)))
        (setq n (+ n ran)))
      (when (or (>= n most) (= *adsp-look* 2) (adsp-turn-over-p)) (return n)))))

(defun adsp-down-left (base div)
  "the steps before the one in which the down-counter at BASE (ADSP-DOWN-TICK) reaches its event"
  (declare (type u32 base div))
  (let* ((ctl (dev-reg *adsp-scu* (+ base 8))) (p (ldb (byte 8 8) ctl)))
    (declare (type u32 ctl p))
    (cond ((not (logbitp 0 ctl)) #xFFFFFFFF)
          ((> div p) 0)
          (t (- (* (+ (the u64 (dev-reg *adsp-scu* (+ base 4))) 1) (+ p 1)) 1 div)))))

(defun adsp-global-left ()
  "the steps before the one in which the global timer's comparator sets the event flag, or sets it anew"
  (let* ((ctl (dev-reg *adsp-scu* #x208)) (p (ldb (byte 8 8) ctl))
         (n (logior (the u64 (dev-reg *adsp-scu* #x200)) (ash (the u64 (dev-reg *adsp-scu* #x204)) 32)))
         (at (logior (the u64 (dev-reg *adsp-scu* #x210)) (ash (the u64 (dev-reg *adsp-scu* #x214)) 32))))
    (declare (type u32 ctl p) (type u64 n at))
    (cond ((not (logbitp 0 ctl)) #xFFFFFFFF)
          ((> *adsp-gtmr-div* p) 0)
          ((not (logbitp 1 ctl)) #xFFFFFFFF)
          ((< n at) (- (* (min (- at n) #xFFFFFFFF) (+ p 1)) 1 *adsp-gtmr-div*))
          ;; past it: the flag that is set stays so, unless the comparator moves on
          ((and (/= (dev-reg *adsp-scu* #x20C) 0) (not (logbitp 3 ctl))) #xFFFFFFFF)
          (t (- p *adsp-gtmr-div*)))))

(defun adsp-timers-left ()
  "the steps of the ADSP before the one in which a timer of its own has its event"
  (let ((a (adsp-down-left #x600 *adsp-ptmr-div*)) (b (adsp-down-left #x620 *adsp-wdog-div*)) (g (adsp-global-left)))
    (declare (type u64 a b g))
    (min a (min b g))))

(defun adsp-down-count (base div n)
  "N steps of the down-counter at BASE that has no event in them -> its new DIV"
  (declare (type u32 base div n))
  (let* ((ctl (dev-reg *adsp-scu* (+ base 8))) (p (+ (ldb (byte 8 8) ctl) 1)))
    (declare (type u32 ctl p))
    (when (logbitp 0 ctl)
      (let ((all (+ div n)))
        (declare (type u32 all))
        (setf (dev-reg *adsp-scu* (+ base 4)) (- (dev-reg *adsp-scu* (+ base 4)) (floor all p)))
        (setq div (mod all p))))
    div))

(defun adsp-timers-count (n)
  "N times ADSP-PTMR-TICK, with no event in them (ADSP-TIMERS-LEFT)"
  (declare (type u32 n))
  (setq *adsp-ptmr-div* (adsp-down-count #x600 *adsp-ptmr-div* n)
        *adsp-wdog-div* (adsp-down-count #x620 *adsp-wdog-div* n))
  (let* ((ctl (dev-reg *adsp-scu* #x208)) (p (+ (ldb (byte 8 8) ctl) 1)))
    (declare (type u32 ctl p))
    (when (logbitp 0 ctl)
      (let* ((all (+ *adsp-gtmr-div* n))
             (v (wrap 64 (+ (logior (the u64 (dev-reg *adsp-scu* #x200)) (ash (the u64 (dev-reg *adsp-scu* #x204)) 32))
                            (floor all p)))))
        (declare (type u32 all) (type u64 v))
        (setq *adsp-gtmr-div* (mod all p))
        (setf (dev-reg *adsp-scu* #x200) (ldb (byte 32 0) v) (dev-reg *adsp-scu* #x204) (ldb (byte 32 32) v)))))
  nil)

(defun adsp-wait-left (most)
  "the next steps of the ADSP, up to MOST, that are its proven wait's while nothing from outside reaches it (0: none)"
  (declare (type u32 most))
  (if (and (= *adsp-look* 2)
           (= *adsp-wait-watch* *soc-watch-gen*) (= *adsp-wait-touch* *soc-touch-gen*)
           (= (logior (gic-irq *agic* 1) (ash (gic-fiq *agic* 1) 1)) *adsp-in*)
           (= (adsp-timer-lines) *adsp-out*))
      (let ((left (adsp-timers-left)))
        (declare (type u64 left))
        (if (< left most) (wrap 32 left) most))
      0))

(defun adsp-wait-count (n)
  "N steps of the ADSP's proven wait pass, N up to ADSP-WAIT-LEFT"
  (declare (type u32 n))
  (when (> n 0)
    (let ((c *adsp*))
      (setq *adsp-wait-at* (mod (+ *adsp-wait-at* n) *adsp-wait-n*)
            *adsp-insns* (+ *adsp-insns* n)
            *adsp-waited* (+ *adsp-waited* n))
      (adsp-timers-count n)
      (when (= (arm-halted c) 0)
        (let ((b (* *adsp-wait-at* +adsp-wait-row+)))
          (declare (type u32 b))
          (dotimes (i 15) (setf (aref (arm-r c) i) (aref *adsp-wait-rows* (+ b i))))
          (setf (arm-pc c) (aref *adsp-wait-rows* (+ b 15))
                (arm-npc c) (aref *adsp-wait-rows* (+ b 16))
                (arm-cpsr c) (aref *adsp-wait-rows* (+ b 17)))))))
  nil)

(defun adsp-say-summary ()
  (when (> *adsp-insns* 0)
    (say 0 "nx adsp: instructions " (udec *adsp-insns*) ", pc " (hex (arm-pc *adsp*) 8) ", stopped "
         (udec *adsp-stop*) ", waiting for an interrupt " (udec (arm-halted *adsp*)))
    (lle-blocks-say)))
