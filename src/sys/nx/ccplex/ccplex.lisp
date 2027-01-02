;;;; ccplex.lisp - the T210's CCPLEX: four Cortex-A57s on the SoC's bus, their interrupts and timers, stepped beside the BPMP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Four cores of src/isa/a64's a57 model, one A64 each (*CCPLEX*). A core
;;;; runs while the SoC says it may (SOC-CPU-RUNNING: out of reset in CAR's
;;;; RST_CPUG_CMPLX, its power partitions on): when it is released it starts
;;;; at a cold reset, MPIDR_EL1 8000_000nh (core n of cluster 0), RVBAR_EL3
;;;; the reset vector SB_AA64_RESET_LOW/HIGH hold (SOC-CPU-RESET-VECTOR);
;;;; held in reset again, it stops and starts over at its next release. A
;;;; core's warm reset request (RMR_EL3.RR, A64-WARM-REQ) is done when the
;;;; core then waits (WFI or WFE, as Atmosphère's loader stub does after the
;;;; request): a warm reset (A64-WARM-RESET) at RVBAR the SoC holds then.
;;;;
;;;; The bus: A64-BUS-READ8 .. A64-BUS-WRITE64 are defined again here over
;;;; the SoC's (SOC-READ, SOC-WRITE), each access with the core's number and
;;;; the access's NS attribute in *SOC-CPU* and *SOC-NS* (the GIC's banked
;;;; registers and views), both back to the BPMP's (0, secure) after it. A
;;;; 64-bit access is two 32-bit ones, low word first. The memory
;;;; controller's TrustZone carve-outs are not described: a non-secure
;;;; access reaches TZRAM and the secure carve-outs (said nowhere yet).
;;;;
;;;; Interrupts: before each step a core's IRQ and FIQ inputs are the GIC's
;;;; outputs for its CPU interface (src/dev/irq/gic); its generic timers' outputs
;;;; (A64-TIMER-LINES) drive its PPIs 29 (CNTPS), 30 (CNTP), 27 (CNTV) and 26
;;;; (CNTHP) ([GIC400TRM]'s A57 PPI map *(unverified)*), told to the GIC when
;;;; they change. The counter (A64-COUNTER) is SysCtr0's (SOC-COUNTER). SEV
;;;; sets the event register of every core (A64-SEND-EVENT), the sender's too
;;;; *(unverified: [SAILARM]'s SendEvent leaves the PEs to the system)*.
;;;; The exclusive monitors: a core's store clears the local monitor of
;;;; every other core that marks the same 64-byte granule (the A57's ERG,
;;;; CTR_EL0.ERG 4), and that sets the other core's event register: the
;;;; event the architecture sends when a global monitor is cleared (the Arm
;;;; ARM's WFE wake-up events *(unverified)*; [SAILARM] stubs.sail leaves
;;;; ClearExclusiveByAddress and SendEvent to the system); Horizon's spin
;;;; locks wait in WFE for it. So
;;;; A64-EXCL-GLOBAL keeps its default (passes): the local monitor, cleared
;;;; here, already says whether another core wrote.
;;;;
;;;; TLBI ...IS: the four cores are one Inner Shareable domain, so one
;;;; empties every core's TLB (A64-TLB-FLUSH-OTHERS), at once: a core that
;;;; waits or whose quiet turns are skipped too, so it wakes without the old
;;;; translations. That wakes no core and is no input of a turn: no change
;;;; of *SOC-TOUCH-GEN*. The A57 lets a core take part only with
;;;; CPUECTLR_EL1.SMPEN set ([A57TRM] *(unverified)*); here each takes part,
;;;; which only drops entries that a TLB may drop at any time. A core out of
;;;; power starts with its TLB empty (A64-RESET).
;;;;
;;;; Time: CCPLEX-STEP runs one instruction of each running core; the BPMP's
;;;; loop runs *CCPLEX-RATE* CCPLEX steps per BPMP tick (32 * rate per us;
;;;; default 1, a model of speed rather than a cycle count: the real A57s
;;;; run at ~1 GHz against the BPMP's 408 MHz).
;;;;
;;;; What a core cannot do yet (an A64-REFUSED reason: AArch32, a 16 or 64
;;;; KiB granule, stage 2, big-endian data) stops that core, said once with
;;;; its state.

(in-package :sys.nx.ccplex)

(defconstant +ccplex-cores+ 4)

(declaim (type (simple-array a64 (4)) *ccplex*) (type (simple-array (unsigned-byte 64) (4)) *ccplex-insns*)
         (type (simple-array (unsigned-byte 8) (4)) *ccplex-lines*)
         (type (simple-array (unsigned-byte 64) (4)) *ccplex-timer-soc-gen* *ccplex-timer-a64-gen*)
         (type (simple-array (unsigned-byte 64) (4)) *ccplex-core-ctr-gen* *ccplex-core-timer-gen* *ccplex-core-touch-gen*)
         (type (simple-array (unsigned-byte 32) (4)) *ccplex-core-irq* *ccplex-core-fiq* *ccplex-core-event*)
         (type u32 *ccplex-on* *ccplex-stopped*
               *ccplex-cache-valid* *ccplex-cache-irq* *ccplex-cache-fiq*
               *ccplex-cache-events* *ccplex-cache-mask*
               *ccplex-core-valid* *ccplex-core-raised*)
         (type u64 *ccplex-cache-ctr-gen* *ccplex-cache-timer-gen* *ccplex-cache-touch-gen*))
(defparameter *ccplex* (let ((v (make-array 4))) (dotimes (i 4 v) (setf (aref v i) (make-a64)))))
(defparameter *ccplex-insns* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
;; the steps each core has done past its turns' ends, which its next turns are shorter by (CCPLEX-BURST)
(declaim (type (simple-array (unsigned-byte 32) (4)) *ccplex-ahead*))
(defparameter *ccplex-ahead* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ccplex-lines* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
;; the SoC counter and A64 timer generations of each core's last timer sync
(defparameter *ccplex-timer-soc-gen* (make-array 4 :element-type '(unsigned-byte 64) :initial-element #xFFFFFFFFFFFFFFFF))
(defparameter *ccplex-timer-a64-gen* (make-array 4 :element-type '(unsigned-byte 64) :initial-element #xFFFFFFFFFFFFFFFF))
(defparameter *ccplex-on* 0)            ; the cores running, a bit each
(defparameter *ccplex-stopped* 0)       ; the cores stopped on a refusal, a bit each
(declaim (type u32 *ccplex-rate*))
(defparameter *ccplex-rate* 1)          ; A57 instructions per BPMP tick (speed model, not a cycle count)
;; the steps a core at work takes before the next one at work has its turn. Real cores run at the same time, with no
;; order between them but what barriers and events make, so any number is one of their orders; 1 is the finest
(defparameter *ccplex-quantum* 128)
(define-run-variables *ccplex-rate* *ccplex-quantum*)
;; the microseconds that cores at work may run in one go, up to the next event that is known (BPMP-SPAN-US)
(declaim (type u32 *ccplex-span*))
(defparameter *ccplex-span* 64)
(define-run-variables *ccplex-span*)
;; 1: a go of several microseconds (BPMP-RUN-SPAN). The machine's time stands still in it, and the counter that a core
;; reads goes on with the core's own instructions (A64-COUNTER-AFTER). A read of a device's time (TIMERUS, the RTC's
;; milliseconds), which stands still, ends the go and sets this to 0. One counter read too many, which may be of a loop
;; that waits for a time, ends it too and sets this to 3: the run of recompiled code that the read is in goes on to its own
;; end, and the counter with it. 2: one microsecond by itself. A loop that waits (CCPLEX-WAIT-TRY) or a read sets this to 0
(declaim (type u8 *ccplex-count-look*))
(defparameter *ccplex-count-look* 0)
;; the counter reads that a go has left, and how many it begins with: a loop that waits for a time runs its turns in full
;; until this many, then the go ends and CCPLEX-WAIT-TRY counts the rest of them
(defconstant +ccplex-go-reads+ 64)
(declaim (type u32 *ccplex-go-reads* *ccplex-go-ran* *ccplex-now*))
(defparameter *ccplex-go-reads* 0)
;; the steps that each core has had before the turn it is in, from the start of the microsecond in which the go began, and
;; those of the core that runs now
(defparameter *ccplex-go-ran* 0)
(defparameter *ccplex-now* 0)
(define-run-variables *ccplex-go-reads* *ccplex-go-ran* *ccplex-now*)
;; the last all-quiet step's inputs and the cores whose count it raised
(defparameter *ccplex-cache-valid* 0)
(defparameter *ccplex-cache-irq* 0)
(defparameter *ccplex-cache-fiq* 0)
(defparameter *ccplex-cache-events* 0)
(defparameter *ccplex-cache-ctr-gen* 0)
(defparameter *ccplex-cache-timer-gen* 0)
(defparameter *ccplex-cache-touch-gen* 0)
(defparameter *ccplex-cache-mask* 0)
;; each quiet core's last quiet full turn: inputs, whether it raised the count, and validity
(defparameter *ccplex-core-ctr-gen* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ccplex-core-timer-gen* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ccplex-core-touch-gen* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ccplex-core-irq* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ccplex-core-fiq* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ccplex-core-event* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ccplex-core-valid* 0)
(defparameter *ccplex-core-raised* 0)
(declaim (type (simple-array (unsigned-byte 32) (256)) *ccplex-svcs*))
(defparameter *ccplex-svcs* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)) ; SVCs from EL0 by number
;; the requests waiting for their replies (--log 2): a thread's TLS and its ASID in each, 0 free
(declaim (type (simple-array (unsigned-byte 64) (32)) *ccplex-waiting*))
(defparameter *ccplex-waiting* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
;; each waiting request's first receive buffer (its first B descriptor): the address and the size, 0 none
(declaim (type (simple-array (unsigned-byte 64) (32)) *ccplex-waiting-buf*))
(defparameter *ccplex-waiting-buf* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
;; --log 3: each thread in an SVC (TLS, ASID, the SVC's number + 1), its result said when it is back at EL0
(declaim (type (simple-array (unsigned-byte 64) (96)) *ccplex-in-svc*))
(defparameter *ccplex-in-svc* (make-array 96 :element-type '(unsigned-byte 64) :initial-element 0))

;;; ---- the bus ---------------------------------------------------------------------------------------

(defmacro with-access ((ns) &body body)
  "BODY as an access of the current core's with security NS; the bus the BPMP's (CPU 0, secure) after it"
  `(progn (setq *soc-ns* ,ns)
          (let ((r (progn ,@body)))
            (setq *soc-ns* 0)
            r)))

(defun ccplex-snoop-others (pa)
  "a store of the current core at PA: the other cores' exclusives on its granule cleared, their events set"
  (declare (type u64 pa))
  (let ((g (logand pa #xFFFFFFFFFFC0)))
    (dotimes (n +ccplex-cores+)
      (let ((c (aref *ccplex* n)))
        (when (and (/= n *soc-cpu*) (= (a64-excl-on c) 1) (= (logand (a64-excl-addr c) #xFFFFFFFFFFC0) g))
          (a64-excl-clear c)
          (setf (a64-event c) 1)
          (setq *soc-touch-gen* (wrap 64 (+ *soc-touch-gen* 1)))))))
  nil)

(defmacro ccplex-snoop (pa)
  "CCPLEX-SNOOP-OTHERS where another core has an exclusive at all: *A64-EXCL-MASK* has a bit for each that does, core
   N's at N (A64-CORE-SLOT of its MPIDR, CCPLEX-START)"
  `(unless (= (logand *a64-excl-mask* (wrap 32 (lognot (ash 1 *soc-cpu*)))) 0)
     (ccplex-snoop-others ,pa)))

(defmacro ccplex-say-device (pa v w digits)
  "CCPLEX-DEVICE-LINE with --log 3 alone, so that an access costs one test without it"
  `(when (>= *fmt-verbose* 3) (ccplex-device-line ,pa ,v ,w ,digits)))

(defun ccplex-device-line (pa v w digits)
  "said: an access of a core at EL0 to a device (5000_0000h-7FFF_FFFFh): a driver of Horizon's
   system modules. DIGITS, the hex digits of V, give its width (2, 4 or 8: a byte, a halfword, a word)"
  (declare (type u64 pa v) (type u32 w digits))
  (when (and (>= pa #x50000000) (< pa #x80000000)
             (= (a64-el (aref *ccplex* *soc-cpu*)) 0))
    (if (= w 1)
        (say 3 "nx ccplex: core " (udec *soc-cpu*) " asid " (hex (ccplex-asid (aref *ccplex* *soc-cpu*)) 4)
             " writes " (hex v digits) " to " (hex pa 8))
        (say 3 "nx ccplex: core " (udec *soc-cpu*) " asid " (hex (ccplex-asid (aref *ccplex* *soc-cpu*)) 4)
             " reads " (hex v digits) " at " (hex pa 8))))
  nil)

(defun a64-bus-read8 (pa ns)
  (declare (type u64 pa) (type u1 ns))
  (let ((v (with-access (ns) (soc-read pa 1))))
    (ccplex-say-device pa v 0 2)
    v))
(defun a64-bus-read16 (pa ns)
  (declare (type u64 pa) (type u1 ns))
  (let ((v (with-access (ns) (soc-read pa 2))))
    (ccplex-say-device pa v 0 4)
    v))
(defun a64-bus-read32 (pa ns)
  (declare (type u64 pa) (type u1 ns))
  (let ((v (with-access (ns) (soc-read pa 4))))
    (ccplex-say-device pa v 0 8)
    v))
(defun a64-bus-read64 (pa ns)
  (declare (type u64 pa) (type u1 ns))
  (with-access (ns) (soc-read64 pa)))
(defun a64-bus-write8 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u8 v))
  (ccplex-snoop pa) (ccplex-say-device pa v 1 2) (with-access (ns) (soc-write pa 1 v)) nil)
(defun a64-bus-write16 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u16 v))
  (ccplex-snoop pa) (ccplex-say-device pa v 1 4) (with-access (ns) (soc-write pa 2 v)) nil)
(defun a64-bus-write32 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u32 v))
  (ccplex-snoop pa)
  (ccplex-say-device pa v 1 8)
  (with-access (ns) (soc-write pa 4 v))
  nil)
(defun a64-bus-write64 (pa ns v)
  (declare (type u64 pa) (type u1 ns) (type u64 v))
  (ccplex-snoop pa)
  (with-access (ns) (soc-write64 pa v))
  nil)

(declaim (inline ccplex-in-a-go-p))
(defun ccplex-in-a-go-p ()
  "is this a go of several microseconds, in which the counter goes on with the core that reads it?"
  (logbitp 0 *ccplex-count-look*))

(defun soc-clock-read ()
  "a core read a device's time (SOC-READ32-AT): what *CCPLEX-COUNT-LOOK* asks"
  (unless (= *ccplex-count-look* 0)
    (when (ccplex-in-a-go-p) (isa.a64::a64-timer-changed))
    (setq *ccplex-count-look* 0))
  nil)

;; wait-turn hooks (redefined in waits.lisp)
(declaim (notinline ccplex-wait-try ccplex-wait-note-counter ccplex-wait-reset))
(defun ccplex-wait-try (n c budget)
  (declare (type u32 n budget) (type a64 c) (ignore n c budget))
  0)
(defun ccplex-wait-note-counter () nil)
(defun ccplex-wait-reset () nil)

(defun a64-counter-after (cpu steps)
  "the cores' system counter: SysCtr0's; in a go of several microseconds as far on as the core itself is, and for no core
   less than what one was told before. STEPS: those of its run of recompiled code"
  (declare (type a64 cpu) (type u32 steps) (ignore cpu))
  (let ((rate (* +bpmp-insns-per-us+ (max 1 *ccplex-rate*))) (ahead 0))
    (declare (type u32 rate) (type u64 ahead))
    (if (ccplex-in-a-go-p)
        (progn
          (setq ahead (ctr-ticks-of (+ *ccplex-now* steps) rate))
          (when (= *ccplex-count-look* 1)
            (setq *ccplex-go-reads* (- *ccplex-go-reads* 1))
            (when (= *ccplex-go-reads* 0)
              (setq *ccplex-count-look* 3)
              (isa.a64::a64-timer-changed))))
        (ccplex-wait-note-counter))
    (soc-counter-ahead ahead)))
(defun a64-counter (cpu)
  (declare (type a64 cpu))
  (a64-counter-after cpu 0))

(defun a64-send-event (cpu)
  "SEV: every core's event register set"
  (declare (type a64 cpu) (ignore cpu))
  (dotimes (n +ccplex-cores+) (setf (a64-event (aref *ccplex* n)) 1))
  (setq *soc-touch-gen* (wrap 64 (+ *soc-touch-gen* 1)))
  nil)

(defun a64-tlb-flush-others (cpu)
  "a TLBI that reaches the Inner Shareable domain: the TLB of every core but the current one emptied"
  (declare (type a64 cpu) (ignore cpu))
  (dotimes (n +ccplex-cores+)
    (unless (= n *soc-cpu*) (a64-tlb-flush (aref *ccplex* n))))
  nil)

(defun a64-tlb-flush-asid-others (cpu asid)
  "A64-TLB-FLUSH-OTHERS for a TLBI of one ASID"
  (declare (type a64 cpu) (type u32 asid) (ignore cpu))
  (dotimes (n +ccplex-cores+)
    (unless (= n *soc-cpu*) (a64-tlb-flush-asid (aref *ccplex* n) asid)))
  nil)

(defun a64-bus-fetch-direct-p (pa-page ns)
  "1 for plain wide-space IRAM or non-carveout DRAM pages (outside guest profiling)"
  (declare (type u64 pa-page) (type u1 ns))
  (soc-ram-fetch-direct-p pa-page ns))

(defun a64-bus-data-direct-p (pa-page ns write-p)
  "1 for plain wide-space IRAM or non-carveout DRAM pages (both RW on T210, outside guest profiling); a store to
   a page that has or had a mark (SOC-WATCH) goes through the bus, which drops what was kept"
  (declare (type u64 pa-page) (type u1 ns write-p))
  (if (and (= write-p 1) (= (soc-watched-p pa-page) 1)) 0 (soc-ram-fetch-direct-p pa-page ns)))

(defun soc-watch-added ()
  "a page got its first mark: no core goes on storing to it without the bus"
  (a64-data-write-flush-all))

(defun soc-code-written (pa bytes)
  "a bus master (BPMP, ADSP, APB-DMA) writes BYTES of RAM at PA: the A57 blocks made of them go"
  (declare (type u64 pa) (type u32 bytes))
  (when (/= *a64-code-watch* 0) (a64-code-written pa bytes))
  nil)

(defun ccplex-sync-excl-mask ()
  "rebuild *A64-EXCL-MASK* from the four cores' A64-EXCL-ON flags (after reset or state load)"
  (setq *a64-excl-mask* 0)
  (dotimes (n +ccplex-cores+)
    (let ((c (aref *ccplex* n)))
      (when (= (a64-excl-on c) 1)
        (a64-excl-set c))))
  nil)

(defun soc-ram-changed ()
  "invalidate all cores' L0 fetch and data caches and resync *A64-EXCL-MASK* and *A64-UPPER-NG* on carveout, reset, or
   state change"
  (dotimes (n +ccplex-cores+) (a64-upper-ng-note (aref *ccplex* n)))
  (a64-fetch-flush-all)
  (a64-data-flush-all)
  (ccplex-sync-excl-mask))

(defun soc-ram-replaced ()
  "RAM holds other bytes (a reset, a loaded state): the recompiled code goes too"
  (a64-code-changed #xFFFFFFFFFFFFFFFF)
  (setq *a64-upper-ng* 0)               ; SOC-RAM-CHANGED finds it again in the TLBs, now and after a load
  (soc-ram-changed))

;;; ---- reset and the step ----------------------------------------------------------------------------

(defun ccplex-reset ()
  "every core held, its GIC lines low"
  (setq *ccplex-on* 0 *ccplex-stopped* 0 *ccplex-cache-valid* 0
        *ccplex-core-valid* 0 *ccplex-core-raised* 0)
  (a64-fetch-flush-all)
  (a64-data-flush-all)
  (a64-code-changed #xFFFFFFFFFFFFFFFF)
  (setq *a64-excl-mask* 0)
  (dotimes (n +ccplex-cores+)
    (setf (aref *ccplex-insns* n) 0 (aref *ccplex-ahead* n) 0 (aref *ccplex-lines* n) 0
          (aref *ccplex-timer-soc-gen* n) #xFFFFFFFFFFFFFFFF (aref *ccplex-timer-a64-gen* n) #xFFFFFFFFFFFFFFFF))
  (dotimes (i 256) (setf (aref *ccplex-svcs* i) 0))
  (ccplex-wait-reset)
  nil)

(defun ccplex-start (n)
  "core N at its cold reset: MPIDR core N of cluster 0, RVBAR the SoC's reset vector"
  (declare (type u32 n))
  (let ((c (aref *ccplex* n)))
    (setf (a64-mpidr c) (logior #x80000000 n) (a64-rvbar c) (soc-cpu-reset-vector))
    (a64-reset c)
    (setf (a64-exc c) 0 (aref *ccplex-ahead* n) 0)
    (say 1 "nx ccplex: core " (udec n) " starts at EL3 at " (hex (a64-pc c) 10)))
  nil)

(defun ccplex-timer-ppis (n lines)
  "core N's timer outputs LINES to its PPIs, where they changed -> 1 if a PPI line changed"
  (declare (type u32 n lines))
  (let ((was (aref *ccplex-lines* n)))
    (if (= was lines)
        0
        (progn
          (setf (aref *ccplex-lines* n) lines)
          (unless (= (ldb (byte 1 0) was) (ldb (byte 1 0) lines)) (gic-ppi *gic* n 29 (ldb (byte 1 0) lines)))
          (unless (= (ldb (byte 1 1) was) (ldb (byte 1 1) lines)) (gic-ppi *gic* n 30 (ldb (byte 1 1) lines)))
          (unless (= (ldb (byte 1 2) was) (ldb (byte 1 2) lines)) (gic-ppi *gic* n 27 (ldb (byte 1 2) lines)))
          (unless (= (ldb (byte 1 3) was) (ldb (byte 1 3) lines)) (gic-ppi *gic* n 26 (ldb (byte 1 3) lines)))
          1))))

(defun ccplex-timer-sync (n c)
  "core N's timer outputs to its PPIs when the counter or timer state changed -> 1 if a PPI line changed"
  (declare (type u32 n) (type a64 c))
  (let ((sg (soc-counter-gen)) (ag (a64-timer-gen)))
    (if (and (= (aref *ccplex-timer-soc-gen* n) sg) (= (aref *ccplex-timer-a64-gen* n) ag))
        0
        (progn
          (setf (aref *ccplex-timer-soc-gen* n) sg
                (aref *ccplex-timer-a64-gen* n) ag)
          ;; the machine's own look at the counter is no core's read
          (let ((look *ccplex-count-look*))
            (declare (type u8 look))
            (setq *ccplex-count-look* 0)
            (let ((lines (a64-timer-lines c)))
              (setq *ccplex-count-look* look)
              (ccplex-timer-ppis n lines)))))))

(defun ccplex-say-core (n)
  (declare (type u32 n))
  (let ((c (aref *ccplex* n)))
    (say 0 "nx ccplex: core " (udec n) " pc " (hex (a64-pc c) 10) " EL" (udec (a64-el c)) " wait "
         (udec (a64-wait c)) " (1 WFI, 2 WFE), " (udec (aref *ccplex-insns* n)) " instructions, x30 "
         (hex (aref (a64-x c) 30) 10))
    (say 0 "nx ccplex: core " (udec n) " ELR_EL3 " (hex (aref (a64-sr c) +sr-elr-el3+) 10)
         " ESR_EL3 " (hex (aref (a64-sr c) +sr-esr-el3+) 8) ", ELR_EL1 " (hex (aref (a64-sr c) +sr-elr-el1+) 10)
         " ESR_EL1 " (hex (aref (a64-sr c) +sr-esr-el1+) 8)))
  nil)

(defun ccplex-refused (n)
  (declare (type u32 n))
  (let ((r (a64-refused (aref *ccplex* n))))
    (cond ((= r +refused-aarch32+) (say 0 "nx ccplex: core " (udec n) " stops: AArch32 is not described"))
          ((= r +refused-granule+) (say 0 "nx ccplex: core " (udec n) " stops: a 16 or 64 KiB granule is not described"))
          ((= r +refused-stage2+) (say 0 "nx ccplex: core " (udec n) " stops: stage 2 translation is not described"))
          ((= r +refused-bigend+) (say 0 "nx ccplex: core " (udec n) " stops: big-endian data is not described"))
          (t (say 0 "nx ccplex: core " (udec n) " stops: exception " (udec (a64-exc (aref *ccplex* n)))))))
  (ccplex-say-core n)
  (setq *ccplex-stopped* (logior *ccplex-stopped* (ash 1 n)))
  nil)

(defun ccplex-say-around (c r)
  "--log 3: the 16 words from 10h below where register xR of core C points (an abort's objects)"
  (declare (type a64 c) (type u32 r))
  (let ((p (logand (- (logand (aref (a64-x c) r) #xFFFFFFFFFFFFFFFC) #x10) #xFFFFFFFFFFFFFFFF)))
    ;; a register that holds no address (below 10h, or a result code) is left out
    (dotimes (k (if (< (aref (a64-x c) r) #x10000) 0 4))
      (let ((q (+ p (* 16 k))))
        (say 3 "nx ccplex:   [x" (udec r) "] " (hex q 10) ": " (hex (ccplex-user-word c q) 8) " "
             (hex (ccplex-user-word c (+ q 4)) 8) " " (hex (ccplex-user-word c (+ q 8)) 8) " "
             (hex (ccplex-user-word c (+ q 12)) 8)))))
  nil)

(defun ccplex-say-bytes (c va n)
  "--log 2: the N bytes (a multiple of 16) from user VA of core C, 16 to a line as 4 little-endian words"
  (declare (type a64 c) (type u64 va n))
  (let ((p (logand va #xFFFFFFFFFFFFFFFC)))
    (dotimes (k (floor n 16))
      (let ((q (+ p (* 16 k))))
        (say 2 "nx ccplex:   " (hex q 10) ": " (hex (ccplex-user-word c q) 8) " " (hex (ccplex-user-word c (+ q 4)) 8) " "
             (hex (ccplex-user-word c (+ q 8)) 8) " " (hex (ccplex-user-word c (+ q 12)) 8)))))
  nil)

(defun ccplex-user-word (c va)
  "the word at user VA of core C, read as its EL0 would (its fault state kept as it was)"
  (declare (type a64 c) (type u64 va))
  (let* ((exc (a64-exc c)) (v (isa.a64::a64-read c va 4)))
    (setf (a64-exc c) exc)
    v))

(defun ccplex-ipc-raw (c tls)
  "the raw data's address (16-byte aligned, after the HIPC header, the special header and the descriptors) of
   the message in the TLS at TLS of core C"
  (declare (type a64 c) (type u64 tls))
  (let ((w0 (ccplex-user-word c tls)) (w1 (ccplex-user-word c (+ tls 4))) (off 8))
    (declare (type u64 off))
    (when (logbitp 31 w1)
      (let ((sp (ccplex-user-word c (+ tls 8))))
        (setq off (+ 12 (if (logbitp 0 sp) 8 0) (* 4 (+ (ldb (byte 4 1) sp) (ldb (byte 4 5) sp)))))))
    (setq off (+ off (* 8 (ldb (byte 4 16) w0)) (* 12 (+ (ldb (byte 4 20) w0) (ldb (byte 4 24) w0) (ldb (byte 4 28) w0)))))
    (+ tls (logand (+ off 15) (lognot 15)))))

(defun ccplex-ipc-recv-buf (c tls)
  "the first receive buffer (B descriptor) of the HIPC message in the TLS at TLS of core C: its address in the
   low 39 bits, its size above (bit 39 up); 0 when it has none"
  (declare (type a64 c) (type u64 tls))
  (let* ((w0 (ccplex-user-word c tls)) (w1 (ccplex-user-word c (+ tls 4))) (off 8))
    (declare (type u64 off))
    (when (logbitp 31 w1)
      (let ((sp (ccplex-user-word c (+ tls 8))))
        (setq off (+ 12 (if (logbitp 0 sp) 8 0) (* 4 (+ (ldb (byte 4 1) sp) (ldb (byte 4 5) sp)))))))
    (if (= (ldb (byte 4 24) w0) 0)
        0
        (let* ((d (+ tls off (* 8 (ldb (byte 4 16) w0)) (* 12 (ldb (byte 4 20) w0))))
               (size (ccplex-user-word c d)) (lo (ccplex-user-word c (+ d 4))) (w2 (ccplex-user-word c (+ d 8)))
               (addr (logior lo (ash (ldb (byte 4 28) w2) 32) (ash (ldb (byte 3 2) w2) 36)))
               (n (logior size (ash (ldb (byte 4 24) w2) 32))))
          (logior addr (ash (logand n #xFFFFFF) 39))))))

(defun ccplex-fnv (c a n)
  "FNV-1a (32-bit) over the N / 4 little-endian words from user VA A of core C, a word as 4 octets"
  (declare (type a64 c) (type u64 a n))
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (k (floor n 4))
      (let ((w (ccplex-user-word c (+ a (* 4 k)))))
        (dotimes (j 4)
          (setq h (wrap 32 (* (logxor h (ldb (byte 8 (* 8 j)) w)) #x01000193))))))
    h))

(defun ccplex-asid (c)
  (declare (type a64 c))
  (ldb (byte 16 48) (aref (a64-sr c) +sr-ttbr0-el1+)))

(declaim (type u32 *ccplex-waiting-next*))
(defparameter *ccplex-waiting-next* 0)

(defun ccplex-wait-reply (c)
  "SendSyncRequest from the thread on core C: its reply said when the thread is back at EL0. The thread's own
   slot is taken again, else a free one, else the oldest in turn (a thread whose server never answers is left
   behind)"
  (declare (type a64 c))
  (let ((slot 16) (tid (a64-tpidrro c)) (asid (ccplex-asid c)))
    (dotimes (i 16)
      (when (and (= slot 16) (= (aref *ccplex-waiting* (* 2 i)) tid) (= (aref *ccplex-waiting* (+ (* 2 i) 1)) asid))
        (setq slot i)))
    (dotimes (i 16)
      (when (and (= slot 16) (= (aref *ccplex-waiting* (* 2 i)) 0)) (setq slot i)))
    (when (= slot 16)
      (setq slot *ccplex-waiting-next* *ccplex-waiting-next* (logand (+ *ccplex-waiting-next* 1) 15)))
    (setf (aref *ccplex-waiting* (* 2 slot)) tid (aref *ccplex-waiting* (+ (* 2 slot) 1)) asid
          (aref *ccplex-waiting-buf* slot) (ccplex-ipc-recv-buf c tid)))
  nil)

(declaim (type u32 *ccplex-in-svc-next*))
(defparameter *ccplex-in-svc-next* 0)

(defun ccplex-note-svc (c imm)
  "--log 3: the thread on core C entered SVC IMM: its result is said at its return. A thread is in one SVC
   at a time, so its own slot is taken again (one that never came back, ExitThread's, is left behind); with
   no slot free the oldest taken in turn"
  (declare (type a64 c) (type u32 imm))
  (let ((slot 32) (tid (a64-tpidrro c)) (asid (ccplex-asid c)))
    (dotimes (i 32)
      (when (and (= slot 32) (= (aref *ccplex-in-svc* (* 3 i)) tid) (= (aref *ccplex-in-svc* (+ (* 3 i) 1)) asid))
        (setq slot i)))
    (dotimes (i 32)
      (when (and (= slot 32) (= (aref *ccplex-in-svc* (* 3 i)) 0)) (setq slot i)))
    (when (= slot 32)
      (setq slot *ccplex-in-svc-next* *ccplex-in-svc-next* (logand (+ *ccplex-in-svc-next* 1) 31)))
    (setf (aref *ccplex-in-svc* (* 3 slot)) tid (aref *ccplex-in-svc* (+ (* 3 slot) 1)) asid
          (aref *ccplex-in-svc* (+ (* 3 slot) 2)) (1+ imm)))
  nil)

(defun ccplex-note-return (n c)
  "core N (C) just went down to EL0: when its thread waits for a reply, the reply's raw words said (--log 2):
   a domain's reply has its object count, then SFCO; SFCO's word 2 the result"
  (declare (type u32 n) (type a64 c))
  (when (>= *fmt-verbose* 3)
    (dotimes (i 32)
      (when (and (/= (aref *ccplex-in-svc* (* 3 i)) 0) (= (aref *ccplex-in-svc* (* 3 i)) (a64-tpidrro c))
                 (= (aref *ccplex-in-svc* (+ (* 3 i) 1)) (ccplex-asid c)))
        (say 3 "nx ccplex: core " (udec n) " asid " (hex (ccplex-asid c) 4) " svc "
             (hex (- (aref *ccplex-in-svc* (+ (* 3 i) 2)) 1) 2) " returns x0 " (hex (aref (a64-x c) 0) 8)
             " x1 " (hex (aref (a64-x c) 1) 16))
        (setf (aref *ccplex-in-svc* (* 3 i)) 0))))
  (dotimes (i 16)
    (when (and (/= (aref *ccplex-waiting* (* 2 i)) 0) (= (aref *ccplex-waiting* (* 2 i)) (a64-tpidrro c))
               (= (aref *ccplex-waiting* (+ (* 2 i) 1)) (ccplex-asid c)))
      (setf (aref *ccplex-waiting* (* 2 i)) 0)
      (let ((raw (ccplex-ipc-raw c (a64-tpidrro c))))
        (say 2 "nx ipc: core " (udec n) " asid " (hex (ccplex-asid c) 4) " reply x0 " (hex (aref (a64-x c) 0) 8)
             " raw " (hex (ccplex-user-word c raw) 8) " " (hex (ccplex-user-word c (+ raw 4)) 8)
             " " (hex (ccplex-user-word c (+ raw 8)) 8) " " (hex (ccplex-user-word c (+ raw 12)) 8)
             " " (hex (ccplex-user-word c (+ raw 16)) 8) " " (hex (ccplex-user-word c (+ raw 20)) 8)
             " " (hex (ccplex-user-word c (+ raw 24)) 8) " " (hex (ccplex-user-word c (+ raw 28)) 8)
             " " (hex (ccplex-user-word c (+ raw 32)) 8) " " (hex (ccplex-user-word c (+ raw 36)) 8))
        ;; its receive buffer: the first 8 words, and the first 4 of its next page when it is unaligned and
        ;; crosses one (an unaligned buffer's head is a page of the kernel's, copied back at the reply)
        (let* ((b (aref *ccplex-waiting-buf* i)) (a (ldb (byte 39 0) b)) (sz (ash b -39)))
          (when (> sz 0)
            (say 2 "nx ipc: core " (udec n) " asid " (hex (ccplex-asid c) 4) " buffer " (hex a 10) " size " (hex sz 6)
                 " " (hex (ccplex-user-word c a) 8) " " (hex (ccplex-user-word c (+ a 4)) 8)
                 " " (hex (ccplex-user-word c (+ a 8)) 8) " " (hex (ccplex-user-word c (+ a 12)) 8)
                 " " (hex (ccplex-user-word c (+ a 16)) 8) " " (hex (ccplex-user-word c (+ a 20)) 8)
                 " " (hex (ccplex-user-word c (+ a 24)) 8) " " (hex (ccplex-user-word c (+ a 28)) 8))
            (let ((p (logand (+ a #x1000) #x7FFFFFF000)))
              (when (and (/= (logand a #xFFF) 0) (>= (+ a sz) (+ p 16)))
                (say 2 "nx ipc:   its page " (hex p 10) " " (hex (ccplex-user-word c p) 8) " " (hex (ccplex-user-word c (+ p 4)) 8)
                     " " (hex (ccplex-user-word c (+ p 8)) 8) " " (hex (ccplex-user-word c (+ p 12)) 8)
                     " fnv " (hex (ccplex-fnv c a (- p a)) 8) " " (hex (ccplex-fnv c p (min (- (+ a sz) p) #x8000)) 8)))))))))
  nil)

(defun ccplex-say-ipc (n c)
  "SendSyncRequest's message in the TLS of core N (C), with --log 2: its type, the CMIF command (when its
   data starts with SFCI), the data's first words after the command, the TIPC body's first words"
  (declare (type u32 n) (type a64 c))
  (let ((tls (a64-tpidrro c)))
    (let ((raw (ccplex-ipc-raw c tls)))
      (say 2 "nx ipc: core " (udec n) " asid " (hex (ldb (byte 16 48) (aref (a64-sr c) +sr-ttbr0-el1+)) 4)
           " handle " (hex (aref (a64-x c) 0) 8) " type " (hex (logand (ccplex-user-word c tls) #xFFFF) 4)
           " magic " (hex (ccplex-user-word c raw) 8) " cmd " (hex (ccplex-user-word c (+ raw 8)) 8)
           " domain cmd " (hex (ccplex-user-word c (+ raw 24)) 8) " object " (hex (ccplex-user-word c (+ raw 4)) 8) " d " (hex (ccplex-user-word c (+ raw 16)) 8) (hex (ccplex-user-word c (+ raw 20)) 8)
           " t " (hex (ccplex-user-word c (+ tls 8)) 8) (hex (ccplex-user-word c (+ tls 12)) 8))))
  nil)

(defun ccplex-el1-sync-p (c el)
  "core C, which was at EL, has just taken a synchronous exception from EL0 to EL1: it is at VBAR_EL1 + 400h (from a
   lower level in AArch64); an interrupt leaves ESR_EL1 as it was, so ESR alone does not tell"
  (declare (type a64 c) (type u32 el))
  (and (= el 0) (= (a64-el c) 1)
       (= (logand (wrap 64 (- (a64-pc c) (aref (a64-sr c) +sr-vbar-el1+))) #xFFFFFFFFFFFFFF80) #x400)))

(defun ccplex-count-svc (c el)
  "core C, which was at EL, has changed its level: an SVC from EL0 is counted"
  (declare (type a64 c) (type u32 el))
  (when (and (ccplex-el1-sync-p c el) (= (ash (aref (a64-sr c) +sr-esr-el1+) -26) #x15))
    (let ((imm (logand (aref (a64-sr c) +sr-esr-el1+) #xFF)))
      (setf (aref *ccplex-svcs* imm) (+ (aref *ccplex-svcs* imm) 1))))
  nil)

(defun ccplex-note-entry (n c el)
  "--log 2: core N (C) just went up from EL to a higher level: an SVC from EL0, another exception from there, an SMC said"
  (declare (type u32 n el) (type a64 c))
  (let* ((now (a64-el c))
         (sync (ccplex-el1-sync-p c el)))
    (cond ((and sync (= (ash (aref (a64-sr c) +sr-esr-el1+) -26) #x15))
           (let ((imm (logand (aref (a64-sr c) +sr-esr-el1+) #xFF)))
             (when (and (= imm #x21) (>= *fmt-verbose* 2)) (ccplex-say-ipc n c) (ccplex-wait-reply c))
             (when (>= *fmt-verbose* 3) (ccplex-note-svc c imm))
             (say 2 "nx ccplex: core " (udec n) " asid " (hex (ldb (byte 16 48) (aref (a64-sr c) +sr-ttbr0-el1+)) 4)
                  " svc " (hex imm 2) " at " (hex (aref (a64-sr c) +sr-elr-el1+) 10)
                  " x0 " (hex (aref (a64-x c) 0) 16) " x1 " (hex (aref (a64-x c) 1) 16)
                  " x2 " (hex (aref (a64-x c) 2) 16) " x3 " (hex (aref (a64-x c) 3) 16))
             ;; Break: its argument buffer (x1, x2 bytes: an abort's reason and where), 64 bytes at most
             (when (and (= imm #x26) (>= *fmt-verbose* 2) (> (aref (a64-x c) 2) 0) (>= (aref (a64-x c) 1) #x10000))
               (ccplex-say-bytes c (aref (a64-x c) 1) 64))
             (when (and (= imm #x1F) (>= *fmt-verbose* 2))
               (say 2 "nx ccplex: the port's name " (hex (ccplex-user-word c (aref (a64-x c) 1)) 8)
                    (hex (ccplex-user-word c (+ (aref (a64-x c) 1) 4)) 8) " (little-endian words)"))
             (when (and (= imm #x79) (>= *fmt-verbose* 2))
               ;; CreateProcess: x1 the parameter, its name (12 bytes) at 0, its program id at 10h
               (let ((p (aref (a64-x c) 1)))
                 (say 2 "nx ccplex: CreateProcess name " (hex (ccplex-user-word c p) 8) (hex (ccplex-user-word c (+ p 4)) 8)
                      (hex (ccplex-user-word c (+ p 8)) 8) " (little-endian words) program "
                      (hex (ccplex-user-word c (+ p #x14)) 8) (hex (ccplex-user-word c (+ p #x10)) 8))))))
          ((and sync (/= (ash (aref (a64-sr c) +sr-esr-el1+) -26) #x15))
           ;; a synchronous exception from EL0 that is no SVC: an abort, say;
           ;; Atmosphère's aborts store to a magic address with the Result in x0 ([AMS] diag_assertion_impl.cpp)
           (say 2 "nx ccplex: core " (udec n) " asid " (hex (ldb (byte 16 48) (aref (a64-sr c) +sr-ttbr0-el1+)) 4)
                " EL0 exception ESR " (hex (aref (a64-sr c) +sr-esr-el1+) 8) " at " (hex (aref (a64-sr c) +sr-elr-el1+) 10)
                " FAR " (hex (aref (a64-sr c) +sr-far-el1+) 16)
                " x0 " (hex (aref (a64-x c) 0) 16) " x27 " (hex (aref (a64-x c) 27) 16) " lr " (hex (aref (a64-x c) 30) 10))
           ;; an FP/SIMD access trap (EC 07h) with x0 an address: the 64 bytes there (a message an abort builds,
           ;; its text in the words' bytes)
           (when (and (= (ash (aref (a64-sr c) +sr-esr-el1+) -26) #x07) (>= (aref (a64-x c) 0) #x10000))
             (ccplex-say-bytes c (aref (a64-x c) 0) 64))
           ;; at --log 3, every register of the thread and its TLS (TPIDRRO_EL0)
           (when (>= *fmt-verbose* 3)
             (dotimes (i 31)
               (say 3 "nx ccplex:   x" (udec i) " " (hex (aref (a64-x c) i) 16)))
             (say 3 "nx ccplex:   tpidrro " (hex (a64-tpidrro c) 16))
             ;; the data around the objects x0, x20 and x21 point at (16 words from 10h below each)
             (when (= (ash (aref (a64-sr c) +sr-esr-el1+) -26) #x24)
               (ccplex-say-around c 0) (ccplex-say-around c 20) (ccplex-say-around c 21))))
          ((and (= now 3) (= (ash (aref (a64-sr c) +sr-esr-el3+) -26) #x17))
           (say 2 "nx ccplex: core " (udec n) " smc from EL" (udec el) " x0 " (hex (aref (a64-x c) 0) 8)
                " x1 " (hex (aref (a64-x c) 1) 16) " x2 " (hex (aref (a64-x c) 2) 16)))))
  nil)

;; the watch's writes said (isa.a64's *A64-WATCH*, set by --watch and --watch-pa): how many were said
(declaim (type u64 *ccplex-watch-said*))
(defparameter *ccplex-watch-said* 0)

(defun ccplex-say-watch (n c)
  "the writes to the watched bytes core N (state C) made since the last said: pc, VA, PA, value, EL, ASID"
  (declare (type u32 n) (type a64 c))
  (loop while (/= *ccplex-watch-said* *a64-watch-n*) do
    (let ((i (* 5 (logand *ccplex-watch-said* 15))))
      (say 1 "nx ccplex: core " (udec n) " asid " (hex (ccplex-asid c) 4) " EL" (udec (a64-el c))
           " watch: pc " (hex (aref *a64-watch* i) 10) " va " (hex (aref *a64-watch* (1+ i)) 10)
           " pa " (hex (aref *a64-watch* (+ i 2)) 10) " <- " (hex (aref *a64-watch* (+ i 3)) 16)
           " (" (udec (aref *a64-watch* (+ i 4))) " bytes) lr " (hex (aref (a64-x c) 30) 10))
      (setq *ccplex-watch-said* (wrap 64 (+ *ccplex-watch-said* 1)))))
  nil)

(defun ccplex-event-mask ()
  "the cores' event registers, a bit each"
  (logior (a64-event (aref *ccplex* 0))
          (ash (a64-event (aref *ccplex* 1)) 1)
          (ash (a64-event (aref *ccplex* 2)) 2)
          (ash (a64-event (aref *ccplex* 3)) 3)))

(declaim (inline ccplex-quiet-p ccplex-same-p))
(defun ccplex-quiet-p (n)
  "true while core N is held, stopped or waiting"
  (declare (type u32 n))
  (or (logbitp n *ccplex-stopped*)
      (/= (a64-wait (aref *ccplex* n)) 0)
      (= (soc-cpu-running n) 0)))

(defun ccplex-quiet-mask ()
  "the cores that are held, stopped or waiting, a bit each"
  (let ((m 0))
    (declare (type u32 m))
    (dotimes (n +ccplex-cores+)
      (when (ccplex-quiet-p n) (setq m (logior m (ash 1 n)))))
    m))

(defun ccplex-same-p (n irq fiq)
  "true while all that quiet core N's last quiet turn depended on is as it was then"
  (declare (type u32 n irq fiq))
  (and (logbitp n *ccplex-core-valid*)
       (= (aref *ccplex-core-ctr-gen* n) (soc-counter-gen))
       (= (aref *ccplex-core-timer-gen* n) (a64-timer-gen))
       (= (aref *ccplex-core-touch-gen* n) *soc-touch-gen*)
       (= (aref *ccplex-core-irq* n) irq)
       (= (aref *ccplex-core-fiq* n) fiq)
       (= (aref *ccplex-core-event* n) (a64-event (aref *ccplex* n)))))

(declaim (notinline ccplex-on-wait))
(defun ccplex-on-wait (n c)
  "core N (C) entered WFI or WFE: handle a pending warm reset request or sync with the flow controller"
  (declare (type u32 n) (type a64 c))
  (when (= (a64-warm-req c) 1)
    (setf (a64-rvbar c) (soc-cpu-reset-vector))
    (a64-warm-reset c)
    (say 1 "nx ccplex: core " (udec n) " warm reset at "
         (hex (a64-pc c) 10)))
  (when (/= (a64-wait c) 0)
    (flow-cpu-sync n 0 0 0 (a64-wait c)))
  nil)

;; alone while nothing it does reaches an input of a core: the loop compares those that CCPLEX-STRETCH names
(defun ccplex-burst (n irq fiq most)
  "core N, which runs, steps up to MOST times (1 or more) with IRQ and FIQ on its inputs, to the step that changed an
   input of a core or after which it waits or was refused; what its new state asks for is done -> the steps done. A
   recompiled block, and those that it goes on to, may run past MOST by fewer steps than *CCPLEX-QUANTUM*, 63 at most:
   they are the first of the core's next turns, which it then has done already (*CCPLEX-AHEAD*). So another core sees
   it ahead by less than a turn, as by the turns themselves, and with a quantum of 1 by nothing. To stop after the
   block that MOST ends in has the same bound and twice the entries (8 % of the menu's frames). One that waits or was
   refused is ahead of nothing"
  (declare (type u32 n irq fiq most))
  (let ((c (aref *ccplex* n)) (el 0) (ran (aref *ccplex-ahead* n)) (on 1) (over (min 63 (- *ccplex-quantum* 1)))
        (touch *soc-touch-gen*) (tgen (a64-timer-gen))
        (irqout (gic-irq-out *gic*)) (fiqout (gic-fiq-out *gic*)))
    (declare (type u32 el ran on over irqout fiqout) (type u64 touch tgen))
    (when (>= ran most)
      (setf (aref *ccplex-ahead* n) (- ran most)
            (aref *ccplex-insns* n) (+ (aref *ccplex-insns* n) most))
      (return-from ccplex-burst most))
    (setq *soc-cpu* n)
    (setf (a64-irq c) irq (a64-fiq c) fiq)
    (loop while (= on 1) do
      (setq el (a64-el c) *ccplex-now* (+ *ccplex-go-ran* ran))
      (let ((w (if (and (= irq 0) (= fiq 0) (not (ccplex-in-a-go-p)) (>= (- most ran) 8))
                   (ccplex-wait-try n c (- most ran))
                   0)))
        (declare (type u32 w))
        (if (> w 0)
            (setq ran (+ ran w))
            ;; no block is one instruction but by chance: a single step has no look for one
            (let ((b (if (> (+ (- most ran) over) 1) (a64-rec-burst c (+ (- most ran) over)) 0)))
              (declare (type u32 b))
              (if (> b 0)
                  (setq ran (+ ran b))
                  (progn
                    ;; what no other can see runs with nothing compared in between; the last step of a turn is always one below
                    (when (> (- most ran) 1) (setq ran (+ ran (a64-run-plain c (- most ran 1)))))
                    (setq *ccplex-now* (+ *ccplex-go-ran* ran))
                    (a64-step c)
                    (setq ran (1+ ran)))))))
      (unless (= *ccplex-watch-said* *a64-watch-n*)
        (ccplex-say-watch n c))
      (unless (= (a64-el c) el)
        (ccplex-count-svc c el)
        ;; what is said reads the core's memory: not without --log 2
        (when (>= *fmt-verbose* 2)
          (when (> (a64-el c) el) (ccplex-note-entry n c el))
          (when (= (a64-el c) 0) (ccplex-note-return n c))))
      (unless (and (< ran most) (= (a64-wait c) 0) (= (a64-exc c) 0)
                   (= *soc-touch-gen* touch) (= (a64-timer-gen) tgen)
                   (= (gic-irq-out *gic*) irqout) (= (gic-fiq-out *gic*) fiqout))
        (setq on 0)))
    (setq *soc-cpu* 0)
    (setf (aref *ccplex-ahead* n) (if (and (> ran most) (= (a64-wait c) 0) (= (a64-exc c) 0)) (- ran most) 0))
    (when (> ran most) (setq ran most))
    (setf (aref *ccplex-insns* n) (+ (aref *ccplex-insns* n) ran))
    (when (/= (a64-wait c) 0) (ccplex-on-wait n c))
    (unless (= (a64-exc c) 0) (ccplex-refused n))
    ran))

(defun ccplex-insn (n irq fiq)
  "core N, which runs, steps once with IRQ and FIQ on its inputs"
  (declare (type u32 n irq fiq))
  (ccplex-burst n irq fiq 1)
  nil)

(defun ccplex-turn (n)
  "core N's turn in a step, all its inputs asked -> bit 0: its count rose, bit 1: it is quiet now, bit 2: it was
   quiet and the turn was skipped or changed nothing of it, so with the same inputs its next would be the same"
  (declare (type u32 n))
  (let* ((c (aref *ccplex* n))
         (bit (ash 1 n))
         (irq (gic-irq *gic* n))
         (fiq (gic-fiq *gic* n))
         (was-quiet (if (ccplex-quiet-p n) 1 0)))
    (declare (type u32 bit irq fiq was-quiet))
    (if (and (= was-quiet 1) (ccplex-same-p n irq fiq))
        (if (logbitp n *ccplex-core-raised*)
            (progn (setf (aref *ccplex-insns* n) (+ (aref *ccplex-insns* n) 1)) 7)
            6)
        (let ((cgen0 (soc-counter-gen)) (tgen0 (a64-timer-gen)) (touch0 *soc-touch-gen*)
              (event0 (a64-event c)) (irq0 irq) (fiq0 fiq) (raised 0)
              ;; a WFE that an interrupt held off by PSTATE.I ends may meet the next WFE in the same turn: it
              ;; waited before and waits after, and has gone on
              (pc0 (a64-pc c)) (wait0 (a64-wait c)) (pstate0 (isa.a64::a64-pstate c)) (exc0 (a64-exc c))
              (on0 (logand *ccplex-on* bit)) (stopped0 (logand *ccplex-stopped* bit)))
          (declare (type u64 cgen0 tgen0 touch0 pc0)
                   (type u32 event0 irq0 fiq0 raised wait0 pstate0 exc0 on0 stopped0))
          ;; one that FLOW_CTLR halts with its power on has its timers, and what they raise may end the halt
          (when (and (= (flow-cpu-halted-p n) 1) (= (soc-cpu-powered n) 1) (not (logbitp n *ccplex-stopped*))
                     (= (ccplex-timer-sync n c) 1))
            (setq irq (gic-irq *gic* n) fiq (gic-fiq *gic* n)))
          ;; a core held in its reset waits for nothing, whatever it did before
          (when (= (flow-cpu-sync n (logior irq (ash *lic-cpu-irq-line* 1)) (logior fiq (ash *lic-cpu-fiq-line* 1))
                                  (a64-event c) (if (logbitp n *ccplex-on*) (a64-wait c) 0))
                   1)
            (setq *ccplex-on* (logand *ccplex-on* (lognot bit))))
          (if (= (soc-cpu-running n) 0)
              (when (= (flow-cpu-halted-p n) 0)
                (setq *ccplex-on* (logand *ccplex-on* (lognot bit))))
              (progn
                (unless (logbitp n *ccplex-on*)
                  (setq *ccplex-on* (logior *ccplex-on* bit)
                        *ccplex-stopped* (logand *ccplex-stopped* (lognot bit)))
                  (ccplex-start n))
                (unless (logbitp n *ccplex-stopped*)
                  (when (= (ccplex-timer-sync n c) 1)
                    (setq irq (gic-irq *gic* n) fiq (gic-fiq *gic* n)))
                  (ccplex-insn n irq fiq)
                  (setq raised 1))))
          (if (and (= was-quiet 1) (ccplex-quiet-p n)
                   (= (a64-pc c) pc0) (= (a64-wait c) wait0) (= (isa.a64::a64-pstate c) pstate0)
                   (= (a64-exc c) exc0) (= (logand *ccplex-on* bit) on0)
                   (= (logand *ccplex-stopped* bit) stopped0))
              (progn
                (setf (aref *ccplex-core-ctr-gen* n) cgen0
                      (aref *ccplex-core-timer-gen* n) tgen0
                      (aref *ccplex-core-touch-gen* n) touch0
                      (aref *ccplex-core-irq* n) irq0
                      (aref *ccplex-core-fiq* n) fiq0
                      (aref *ccplex-core-event* n) event0)
                (setq *ccplex-core-valid* (logior *ccplex-core-valid* bit)
                      *ccplex-core-raised* (if (= raised 1)
                                               (logior *ccplex-core-raised* bit)
                                               (logand *ccplex-core-raised* (lognot bit))))
                (logior 6 raised))
              (progn
                (setq *ccplex-core-valid* (logand *ccplex-core-valid* (lognot bit))
                      *ccplex-core-raised* (logand *ccplex-core-raised* (lognot bit)))
                (if (ccplex-quiet-p n) (logior 2 raised) raised)))))))

(defun ccplex-step ()
  "an instruction of each core the SoC lets run; a core released starts at its reset, one held stops"
  (let* ((cgen (soc-counter-gen))
         (tgen (a64-timer-gen))
         (touch *soc-touch-gen*)
         (irqout (gic-irq-out *gic*))
         (fiqout (gic-fiq-out *gic*))
         (events (ccplex-event-mask)))
    (if (and (= *ccplex-cache-valid* 1)
             (= *ccplex-cache-ctr-gen* cgen)
             (= *ccplex-cache-timer-gen* tgen)
             (= *ccplex-cache-touch-gen* touch)
             (= *ccplex-cache-irq* irqout)
             (= *ccplex-cache-fiq* fiqout)
             (= *ccplex-cache-events* events))
        (dotimes (n +ccplex-cores+)
          (when (logbitp n *ccplex-cache-mask*)
            (setf (aref *ccplex-insns* n) (+ (aref *ccplex-insns* n) 1))))
        (let ((quiet-before (ccplex-quiet-mask))
              (quiet-after 0)
              (steady 0)                    ; the cores whose turn was skipped or changed nothing of them
              (raised 0))
          (declare (type u32 quiet-before quiet-after steady raised))
          (setq *ccplex-cache-valid* 0)
          (dotimes (n +ccplex-cores+)
            (let ((r (ccplex-turn n)))
              (declare (type u32 r))
              (setq raised (logior raised (ash (ldb (byte 1 0) r) n))
                    quiet-after (logior quiet-after (ash (ldb (byte 1 1) r) n))
                    steady (logior steady (ash (ldb (byte 1 2) r) n)))))
          (when (and (= quiet-before #xF) (= quiet-after #xF) (= steady #xF)
                     (= cgen (soc-counter-gen)) (= tgen (a64-timer-gen)) (= touch *soc-touch-gen*)
                     (= irqout (gic-irq-out *gic*)) (= fiqout (gic-fiq-out *gic*))
                     (= events (ccplex-event-mask)))
            (setq *ccplex-cache-valid* 1
                  *ccplex-cache-ctr-gen* cgen
                  *ccplex-cache-timer-gen* tgen
                  *ccplex-cache-touch-gen* touch
                  *ccplex-cache-irq* irqout
                  *ccplex-cache-fiq* fiqout
                  *ccplex-cache-events* events
                  *ccplex-cache-mask* raised)))))
  nil)

;;; ---- a stretch of steps ----------------------------------------------------------------------------
;;; Mostly one core works and the others sleep. While nothing a turn asks for changes, a full turn of a core
;;; at work comes down to CCPLEX-INSN, and that of a quiet core to its count. What a turn asks for:
;;; the counter, the SoC's registers (CAR, PMC, the flow controller: SOC-CPU-RUNNING, FLOW-CPU-SYNC), the
;;; LIC's lines to the CPUs and
;;; the event registers of the other cores: their writers change *SOC-TOUCH-GEN*; the timers' registers:
;;; A64-TIMER-GEN; the GIC's outputs, which a read (IAR) changes too: compared themselves.

(defun ccplex-awake ()
  "the cores at work, a bit each, when a stretch may start: the next turn of each other core would only
   raise its count, and that of each core at work only step it; else 0"
  (let ((awake 0))
    (declare (type u32 awake))
    (dotimes (n +ccplex-cores+)
      (if (ccplex-quiet-p n)
          (unless (ccplex-same-p n (gic-irq *gic* n) (gic-fiq *gic* n)) (return-from ccplex-awake 0))
          (progn
            ;; released and not yet started; its timers' outputs not yet told; FLOW-CPU-SYNC not idle:
            ;; it looks at the core's own event register while the power gate's bit is set
            (unless (and (logbitp n *ccplex-on*)
                         (= (aref *ccplex-timer-soc-gen* n) (soc-counter-gen))
                         (= (aref *ccplex-timer-a64-gen* n) (a64-timer-gen))
                         (not (logbitp n *flow-cpu-pwrgated*)))
              (return-from ccplex-awake 0))
            (setq awake (logior awake (ash 1 n))))))
    awake))

(defun ccplex-stretch (most)
  "up to MOST steps of the cores at work alone -> the steps done (0: none could be). The cores take turns of
   *CCPLEX-QUANTUM* steps. It ends with the step in which one of them changed an input of a core or *SOC-HALT-GEN*
   (SOC-HALT-BUMP), or stopped working. With others at work it and those after it first finish the turn, a CCPLEX-TURN
   for each step left, so that each core at work has had the same steps; a sleeper after it has one CCPLEX-TURN"
  (declare (type u32 most))
  (let ((awake (ccplex-awake))
        (touch *soc-touch-gen*) (tgen (a64-timer-gen))
        (irqout (gic-irq-out *gic*)) (fiqout (gic-fiq-out *gic*))
        (asleep 0) (ran 0) (turn 0) (did 0) (last +ccplex-cores+) (before *ccplex-go-ran*))
    (declare (type u32 awake irqout fiqout asleep ran turn did last before) (type u64 touch tgen))
    (when (= awake 0) (return-from ccplex-stretch 0))
    (setq asleep (logand *ccplex-core-raised* (lognot awake)))
    (loop while (and (< ran most) (= last +ccplex-cores+)) do
      ;; one core at work shares with none
      (setq turn (if (= (logand awake (1- awake)) 0) (- most ran) (min (- most ran) *ccplex-quantum*))
            *ccplex-go-ran* (+ before ran))
      (dotimes (n +ccplex-cores+)
        (when (logbitp n awake)
          (setq did (ccplex-burst n (ldb (byte 1 n) irqout) (ldb (byte 1 n) fiqout) turn))
          (unless (and (= *soc-touch-gen* touch) (= (a64-timer-gen) tgen)
                       (= (gic-irq-out *gic*) irqout) (= (gic-fiq-out *gic*) fiqout)
                       (= (a64-wait (aref *ccplex* n)) 0) (= (a64-exc (aref *ccplex* n)) 0))
            (setq last n)
            (when (= awake (ash 1 n)) (setq turn did))
            (return))))
      (setq ran (+ ran turn)))
    ;; the sleepers' counts: a step for each done, but the last for a core that has its full turn in it
    (dotimes (n +ccplex-cores+)
      (when (logbitp n asleep)
        (setf (aref *ccplex-insns* n) (+ (aref *ccplex-insns* n) (if (> n last) (1- ran) ran)))))
    (when (< last +ccplex-cores+)
      (dotimes (i (- turn did))
        (declare (ignore i))
        (when (= *soc-pmc-reset-req* 0) (ccplex-turn last)))
      (loop for n from (1+ last) below +ccplex-cores+ do
        (ccplex-turn n)
        (when (logbitp n awake)
          (dotimes (i (1- turn))
            (declare (ignore i))
            (when (= *soc-pmc-reset-req* 0) (ccplex-turn n))))))
    ran))

(defun ccplex-timer-us-left (ctl cval cnt max-us)
  "how many microseconds up to MAX-US may pass before the timer (CTL, CVAL, current count CNT)
   changes its output (ENABLE and not IMASK and CNT >= CVAL); returns at least 1 when current us is safe"
  (declare (type u64 ctl cval cnt max-us))
  (if (/= (logand ctl 3) 1)
      max-us
      (let ((need (if (< cnt cval)
                      (- cval cnt)
                      (let ((to-wrap (- #xFFFFFFFFFFFFFFFF cnt)))
                        (if (< to-wrap #x100000000) (1+ to-wrap) #x100000000)))))
        (declare (type u64 need))
        (when (> need #x100000000) (setq need #x100000000))
        ;; In d us, ctr-ticks(u + d) - ctr-ticks(u) <= floor((96*d + 4) / 5).
        ;; Choose safe so floor((96*safe + 4) / 5) <= need - 1: us 0 .. safe keep the output unchanged.
        (let ((d (if (< need 21)
                     1
                     (+ 1 (floor (- (* 5 (1- need)) 4) 96)))))
          (declare (type u64 d))
          (if (< d max-us) d max-us)))))

(defun ccplex-next-timer-us (max-us)
  "how many microseconds up to MAX-US may pass before any powered core's generic timer output changes, halted ones' too;
   returns at least 1 when MAX-US >= 1 (assuming the current microsecond was already checked)"
  (declare (type u64 max-us))
  (when (or (= max-us 0) (not (logbitp 0 (dev-reg *sysctr* 0))))
    (return-from ccplex-next-timer-us max-us))
  (let ((now (soc-counter))
        (best max-us))
    (declare (type u64 now best))
    (dotimes (n +ccplex-cores+)
      (when (and (/= (soc-cpu-powered n) 0) (not (logbitp n *ccplex-stopped*)))
        (let* ((sr (a64-sr (aref *ccplex* n)))
               (v (wrap 64 (- now (aref sr isa.a64::+sr-cntvoff-el2+)))))
          (declare (type u64 v))
          (setq best (ccplex-timer-us-left (aref sr isa.a64::+sr-cntps-ctl-el1+) (aref sr isa.a64::+sr-cntps-cval-el1+) now best))
          (setq best (ccplex-timer-us-left (aref sr isa.a64::+sr-cntp-ctl-el0+)  (aref sr isa.a64::+sr-cntp-cval-el0+)  now best))
          (setq best (ccplex-timer-us-left (aref sr isa.a64::+sr-cntv-ctl-el0+)  (aref sr isa.a64::+sr-cntv-cval-el0+)  v   best))
          (setq best (ccplex-timer-us-left (aref sr isa.a64::+sr-cnthp-ctl-el2+) (aref sr isa.a64::+sr-cnthp-cval-el2+) now best)))))
    best))

(defun ccplex-skip-quiet (n)
  "when the all-quiet cache holds, advance all quiet cores' counts by N and return 1; else 0"
  (declare (type u32 n))
  (if (and (= *ccplex-cache-valid* 1)
           (= *ccplex-cache-ctr-gen* (soc-counter-gen))
           (= *ccplex-cache-timer-gen* (a64-timer-gen))
           (= *ccplex-cache-touch-gen* *soc-touch-gen*)
           (= *ccplex-cache-irq* (gic-irq-out *gic*))
           (= *ccplex-cache-fiq* (gic-fiq-out *gic*))
           (= *ccplex-cache-events* (ccplex-event-mask)))
      (progn
        (dotimes (c +ccplex-cores+)
          (when (logbitp c *ccplex-cache-mask*)
            (setf (aref *ccplex-insns* c) (+ (aref *ccplex-insns* c) n))))
        1)
      0))

(defun ccplex-run (most)
  "CCPLEX-STEP up to MOST times, to the step in which *SOC-HALT-GEN* changes -> the steps done"
  (declare (type u32 most))
  (let ((hgen *soc-halt-gen*) (ran 0))
    (declare (type u64 hgen) (type u32 ran))
    (loop while (and (< ran most) (= *soc-halt-gen* hgen)) do
      (when (= (ccplex-skip-quiet (- most ran)) 1)
        (return-from ccplex-run most))
      (ccplex-step)
      (setq ran (1+ ran))
      (when (and (< ran most) (= *soc-halt-gen* hgen))
        (setq ran (+ ran (ccplex-stretch (- most ran))))))
    ran))

(defun ccplex-run-to-touch (most)
  "CCPLEX-RUN that ends also with the step in which *SOC-TOUCH-GEN* changes, which *SOC-HALT-GEN*'s change is too"
  (declare (type u32 most))
  (let ((touch *soc-touch-gen*) (ran 0))
    (declare (type u64 touch) (type u32 ran))
    (loop while (and (< ran most) (= *soc-touch-gen* touch)) do
      (when (= (ccplex-skip-quiet (- most ran)) 1)
        (return-from ccplex-run-to-touch most))
      (ccplex-step)
      (setq ran (1+ ran))
      (when (and (< ran most) (= *soc-touch-gen* touch))
        (setq ran (+ ran (ccplex-stretch (- most ran))))))
    ran))

(defun ccplex-run-span (most before)
  "CCPLEX-RUN-TO-TOUCH, BEFORE steps into a microsecond, that ends also where A64-TIMER-GEN changes: a core set a timer, whose deadline may come before
   MOST, or read the time as *CCPLEX-COUNT-LOOK* says"
  (declare (type u32 most before))
  (let ((touch *soc-touch-gen*) (tgen (a64-timer-gen)) (ran 0))
    (declare (type u64 touch tgen) (type u32 ran))
    (setq *ccplex-go-reads* +ccplex-go-reads+)
    (loop while (and (< ran most) (= *soc-touch-gen* touch) (= (a64-timer-gen) tgen)) do
      (setq *ccplex-go-ran* (+ before ran))
      (when (= (ccplex-skip-quiet (- most ran)) 1)
        (return-from ccplex-run-span most))
      (ccplex-step)
      (setq ran (1+ ran) *ccplex-go-ran* (+ before ran))
      (when (and (< ran most) (= *soc-touch-gen* touch) (= (a64-timer-gen) tgen))
        (setq ran (+ ran (ccplex-stretch (- most ran))))))
    ran))

(defun ccplex-run-tick (most)
  "CCPLEX-STEP up to MOST times, stopping at once if one asks for a PMC reset -> the steps done"
  (declare (type u32 most))
  (when (/= *soc-pmc-reset-req* 0)
    (ccplex-step)
    (return-from ccplex-run-tick 1))
  (let ((ran 0))
    (declare (type u32 ran))
    (loop while (< ran most) do
      (when (= (ccplex-skip-quiet (- most ran)) 1)
        (return-from ccplex-run-tick most))
      (ccplex-step)
      (setq ran (1+ ran))
      (when (/= *soc-pmc-reset-req* 0) (return))
      (when (< ran most)
        (setq ran (+ ran (ccplex-stretch (- most ran))))
        (when (/= *soc-pmc-reset-req* 0) (return))))
    ran))

(defun ccplex-say-summary ()
  (dotimes (n +ccplex-cores+)
    (when (> (aref *ccplex-insns* n) 0) (ccplex-say-core n)))
  (dotimes (i 256)
    (when (> (aref *ccplex-svcs* i) 0) (say 1 "nx ccplex: svc " (hex i 2) " from EL0 " (udec (aref *ccplex-svcs* i)) " times")))
  nil)
