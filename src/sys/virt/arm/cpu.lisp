;;;; cpu.lisp - ARM Virt / SBSA-Ref CPU boot, PSCI 1.0, timer PPIs and execution loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Drives either AArch64 (isa.a64 a57 model) or AArch32 (isa.a32 a9sys model)
;;;; selected at compile time (zero-cost) or run time via (with-machine-model (virt_arm) ...).
;;;; Handles Arm PSCI 1.0 calls [ARMPSCI] (VERSION, SYSTEM_OFF, SYSTEM_RESET, CPU_ON/OFF).

(in-package :sys.virt.arm)

;; Generic Timer PPIs ([ARMARM], QEMU virt *(unverified)* [QEMU])
(defconstant +ppi-cntps+ 29)
(defconstant +ppi-cntp+  30)
(defconstant +ppi-cntv+  27)
(defconstant +ppi-cnthp+ 26)

;; PSCI 1.0 function IDs ([ARMPSCI] 5.1)
(defconstant +psci-version+        #x84000000)
(defconstant +psci-cpu-off+        #x84000002)
(defconstant +psci-cpu-on-32+      #x84000003)
(defconstant +psci-cpu-on-64+      #xC4000003)
(defconstant +psci-affinity-info+  #x84000004)
(defconstant +psci-system-off+     #x84000008)
(defconstant +psci-system-reset+   #x84000009)
(defconstant +psci-features+       #x8400000A)

(defconstant +psci-ret-success+       0)
(defconstant +psci-ret-not-supported+ #xFFFFFFFF)

(defun psci-handle (fn)
  "Handle an Arm PSCI 1.0 call FN -> return value (u32), updating *STOP-WHY* on poweroff/reset."
  (declare (type u32 fn))
  (case fn
    (#.+psci-version+ #x00010000) ; PSCI 1.0
    (#.+psci-features+ +psci-ret-success+)
    (#.+psci-affinity-info+ 0)    ; ON
    (#.+psci-cpu-off+ (setq *stop-why* +stop-exit+ *exit-status* 0) +psci-ret-success+)
    ((#.+psci-cpu-on-32+ #.+psci-cpu-on-64+) +psci-ret-not-supported+)
    (#.+psci-system-off+
     (say 1 "virt-arm: PSCI SYSTEM_OFF")
     (setq *stop-why* +stop-exit+ *exit-status* 0)
     +psci-ret-success+)
    (#.+psci-system-reset+
     (say 1 "virt-arm: PSCI SYSTEM_RESET")
     (setq *stop-why* +stop-reset+)
     +psci-ret-success+)
    (t +psci-ret-not-supported+)))

(defun arm-sync-timer-ppis (cpu)
  (declare (type a64 cpu))
  (let* ((lines (a64-timer-lines cpu))
         (diff (logxor lines *timer-lines*)))
    (declare (type u8 lines diff))
    (when (/= diff 0)
      (setq *timer-lines* lines)
      (when (logbitp 0 diff) (gic-ppi *gic* 0 +ppi-cntps+ (ldb (byte 1 0) lines)))
      (when (logbitp 1 diff) (gic-ppi *gic* 0 +ppi-cntp+  (ldb (byte 1 1) lines)))
      (when (logbitp 2 diff) (gic-ppi *gic* 0 +ppi-cntv+  (ldb (byte 1 2) lines)))
      (when (logbitp 3 diff) (gic-ppi *gic* 0 +ppi-cnthp+ (ldb (byte 1 3) lines)))))
  nil)

(defun arm-virt-boot ()
  "Reset the CPU (AArch64 or AArch32 per subscribed model) and enter *ENTRY*."
  (arm-virt-reset)
  (with-machine-model (virt_arm)
    (feature-case
      (:arch32
       (let ((c *cpu32*))
         (isa.a32:arm-reset c)
         (setf (isa.a32:arm-pc c) (wrap 32 *entry*)
               (isa.a32:arm-npc c) (wrap 32 *entry*)
               (aref (isa.a32:arm-r c) 0) 0
               (aref (isa.a32:arm-r c) 1) #xFFFFFFFF
               (aref (isa.a32:arm-r c) 2) (wrap 32 *dtb-addr*))))
      (t
       (let ((c *cpu64*))
         (setf (a64-mpidr c) #x80000000
               (a64-rvbar c) *entry*)
         (a64-reset c)
         (when (= *start-el* 1)
           ;; Linux ARM64 boot protocol: Non-Secure EL1h, DAIF masked, MMU off, X0 = DTB PA, X1..X3 = 0
           (setf (aref (a64-sr c) isa.a64::+sr-scr-el3+) #x501
                 (aref (a64-sr c) isa.a64::+sr-hcr-el2+) (ash 1 31))
           (isa.a64::a64-set-pstate c #x3C5)
           (setf (a64-pc c) *entry*
                 (a64-npc c) *entry*
                 (aref (a64-x c) 0) *dtb-addr*
                 (aref (a64-x c) 1) 0
                 (aref (a64-x c) 2) 0
                 (aref (a64-x c) 3) 0))))))
  (setq *insns* 0 *cycles* 0 *ticks* 0 *lan-last-us* 0)
  nil)

(defun arm-virt-pc ()
  (with-machine-model (virt_arm)
    (feature-case
      (:arch32 (isa.a32:arm-pc *cpu32*))
      (t (a64-pc *cpu64*)))))

(defun arm-step-64 ()
  (let ((c *cpu64*))
    (arm-sync-timer-ppis c)
    (setf (a64-irq c) (if (/= (gic-irq *gic* 0) 0) 1 0)
          (a64-fiq c) (if (/= (gic-fiq *gic* 0) 0) 1 0))
    (a64-step c)
    (let ((exc (a64-exc c)))
      (declare (type u8 exc))
      (cond
        ((= exc +exc-none+) nil)
        ((= exc +exc-syscall+)
         (let ((fn (wrap 32 (aref (a64-x c) 0))))
           (declare (type u32 fn))
           (setf (a64-exc c) +exc-none+)
           (if (= (logand fn #xBFF00000) #x84000000)
               (setf (aref (a64-x c) 0) (psci-handle fn))
               (setf (aref (a64-x c) 0) +psci-ret-not-supported+))))
        ((= exc +exc-refused+)
         (say 0 "virt-arm: AArch64 refused at pc " (hex (a64-pc c) 16) " code " (udec (a64-refused c)))
         (setq *stop-why* +stop-fault+))
        (t
         (say 0 "virt-arm: AArch64 exception " (udec exc) " at pc " (hex (a64-pc c) 16))
         (setq *stop-why* +stop-fault+)))))
  nil)

(defun arm-step-32 ()
  (let ((c *cpu32*))
    (setf (isa.a32:arm-irq-line c) (if (/= (gic-irq *gic* 0) 0) 1 0)
          (isa.a32:arm-fiq-line c) (if (/= (gic-fiq *gic* 0) 0) 1 0))
    (isa.a32:arm-step c)
    (let ((exc (isa.a32:arm-exc c)))
      (declare (type u8 exc))
      (cond
        ((= exc isa.a32:+exc-none+) nil)
        ((= exc isa.a32:+exc-syscall+)
         (let ((fn (aref (isa.a32:arm-r c) 0)))
           (declare (type u32 fn))
           (if (= (logand fn #xBFF00000) #x84000000)
               (setf (isa.a32:arm-pc c) (isa.a32:arm-npc c)
                     (isa.a32:arm-cpsr c) (isa.a32:arm-cpsr-advance-it (isa.a32:arm-cpsr c))
                     (isa.a32:arm-exc c) isa.a32:+exc-none+
                     (aref (isa.a32:arm-r c) 0) (psci-handle fn))
               (isa.a32:arm-take-exception c))))
        (t
         (say 0 "virt-arm: AArch32 exception " (udec exc) " at pc " (hex (isa.a32:arm-pc c) 8))
         (setq *stop-why* +stop-fault+)))))
  nil)

(defun arm-virt-run-slice (budget)
  "Execute up to BUDGET instructions -> *STOP-WHY*."
  (declare (type u32 budget))
  (dotimes (i budget)
    (when (/= *stop-why* +stop-none+) (return))
    (with-machine-model (virt_arm)
      (feature-case
        (:arch32 (arm-step-32))
        (t (arm-step-64))))
    (setq *insns* (+ *insns* 1) *cycles* (+ *cycles* 1) *ticks* (+ *ticks* 1))
    (when (= (logand *ticks* #x3FF) 0)
      (let* ((now-us (floor *cycles* +arm-cycles-per-us+))
             (dt (if (>= now-us *lan-last-us*) (- now-us *lan-last-us*) 0)))
        (declare (type u64 now-us dt))
        (setq *lan-last-us* now-us)
        (lan-tick dt)
        (arm-sync-irqs)))
    (when (= (logand *ticks* #xFFFF) 0)
      (pl031-tick *rtc* 1)
      (arm-sync-irqs)))
  (when (= *stop-why* +stop-reset+)
    (arm-virt-boot))
  *stop-why*)
