;;;; board.lisp - ARM Virt / SBSA-Ref physical memory map, devices, FDT and image loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Model-parametric physical bus across virt (AArch64 GICv3), virtgic2 (AArch64 GICv2),
;;;; virt32 (AArch32 GICv2) and sbsaref (SBSA Reference with AHCI, xHCI, Bochs VBE).
;;;; Platform addresses and SPIs follow QEMU's hw/arm/virt.c and hw/arm/sbsa-ref.c
;;;; *(unverified)* [QEMU]. Guest RAM is backed inside 39-bit wide memory (wmem).

(in-package :sys.virt.arm)

(defconstant +stop-none+ 0)
(defconstant +stop-exit+ 1)
(defconstant +stop-fault+ 2)
(defconstant +stop-reset+ 3)

(defconstant +arm-cycles-per-us+ 62)         ; virtual clock rate matching define-machine-counters
(defconstant +ram-backing+ #x40000000)       ; base offset of guest RAM in 39-bit wmem
(defconstant +ram-max+ #x40000000)           ; 1 GiB max guest RAM window
(defconstant +arm64-magic+ #x644D5241)       ; "ARM\x64" Linux Image magic at +0x38
(defconstant +elf-magic+ #x464C457F)         ; "\x7FELF"
(defconstant +em-arm+ 40)
(defconstant +em-aarch64+ 183)

(declaim (type a64 *cpu64*)
         (type isa.a32:arm *cpu32*)
         (type gic *gic*)
         (type pl011 *uart*)
         (type pl031 *rtc*)
         (type pl061 *gpio*)
         (type fwcfg *fwcfg*)
         (type pflash *pflash0* *pflash1*)
         (type blk *blk0*)
         (type virtblk *vblk*)
         (type virtrng *vrng*)
         (type vio *vnet*)
         (type ahci *ahci*)
         (type xhci *xhci*)
         (type bochs-vbe *bochs*)
         (type u64 *ram-size* *insns* *cycles* *ticks* *lan-last-us* *entry* *dtb-addr*)
         (type u32 *exit-status* *gicr-waker* *gicr-isenabler0* *gicr-ispendr0*
                   *gicr-igroupr0* *gicd-ctlr-v3* *pflash0-ea* *pflash1-ea*)
         (type u8 *stop-why* *start-el* *image-linux* *timer-lines* *disk-present*))

(defvar *cpu64* (make-a64))
(defvar *cpu32* (isa.a32:make-arm))
(defvar *gic* (make-gic))
(defvar *uart* (make-pl011))
(defvar *rtc* (make-pl031))
(defvar *gpio* (make-pl061))
(defvar *fwcfg* (make-fwcfg))
(defvar *pflash0* (make-pflash))
(defvar *pflash1* (make-pflash))
(defvar *blk0* (make-blk))
(defvar *vblk* (make-virtblk))
(defvar *vrng* (make-virtrng))
(defvar *vnet* (make-vio))
(defvar *ahci* (make-ahci))
(defvar *xhci* (make-xhci))
(defvar *bochs* (make-bochs-vbe))

(defparameter *ram-size* #x08000000)         ; 128 MiB default
(defparameter *insns* 0)
(defparameter *cycles* 0)
(defparameter *ticks* 0)
(defparameter *lan-last-us* 0)
(defparameter *entry* #x40000000)
(defparameter *dtb-addr* #x44000000)
(defparameter *exit-status* 0)
(defparameter *stop-why* +stop-none+)
(defparameter *start-el* 3)
(defparameter *image-linux* 0)
(defparameter *timer-lines* 0)
(defparameter *disk-present* 0)
(defparameter *pflash0-ea* 0)
(defparameter *pflash1-ea* 0)

;; GICv3 Redistributor / Distributor extension registers (shared with dev.irq.gic core)
(defparameter *gicr-waker* 0)
(defparameter *gicr-isenabler0* 0)
(defparameter *gicr-ispendr0* 0)
(defparameter *gicr-igroupr0* #xFFFFFFFF)
(defparameter *gicd-ctlr-v3* 0)

;; PCIe ECAM host bridge minimal configuration space (bus 0 dev 0 fn 0: Red Hat / QEMU PCIe host 1B36:0008)
(declaim (type (simple-array u32 (64)) *ecam-host-cfg*))
(defvar *ecam-host-cfg* (make-array 64 :element-type 'u32 :initial-element 0))

;; Closed-by-default VNet bound to VirtIO-MMIO slot 2 (*vnet*)
(defvnet virt-arm-net
  (card :mac (#x02 #x58 #x53 0 0 1))
  (allow)
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))

(defnet-port lan :card virtnet :of *vnet* :vnet virt-arm-net)

;;; ---- RAM helpers -------------------------------------------------------------------------------

(defun arm-ram-base ()
  (with-machine-model (virt_arm) (model-value :ram-base)))

(defun arm-ram-p (pa size)
  (declare (type u64 pa) (type u32 size))
  (let ((base (arm-ram-base)))
    (declare (type u64 base))
    (and (>= pa base) (<= (+ (- pa base) size) *ram-size*))))

(defun arm-ram-wmem (pa)
  "Translate guest physical RAM address PA to its 39-bit wmem backing offset."
  (declare (type u64 pa))
  (+ +ram-backing+ (- pa (arm-ram-base))))

(defun arm-ram-rd (pa size)
  (declare (type u64 pa) (type u32 size))
  (let ((wa (arm-ram-wmem pa)))
    (declare (type u64 wa))
    (case size
      (1 (wmem-read 8 wa))
      (2 (wmem-read 16 wa))
      (4 (wmem-read 32 wa))
      (t (wmem-read 64 wa)))))

(defun arm-ram-wr (pa size val)
  (declare (type u64 pa val) (type u32 size))
  (let ((wa (arm-ram-wmem pa)))
    (declare (type u64 wa))
    (case size
      (1 (wmem-write 8 wa val))
      (2 (wmem-write 16 wa val))
      (4 (wmem-write 32 wa val))
      (t (wmem-write 64 wa val))))
  nil)

;;; ---- VirtIO DMA & IRQ hooks --------------------------------------------------------------------

(defun arm-sync-irqs ()
  "Synchronise peripheral interrupt lines into GIC SPIs."
  (with-machine-model (virt_arm)
    (feature-case
      (:pl011 (gic-spi *gic* (model-value :uart-spi) (if (/= (dev-irq *uart*) 0) 1 0)))
      (t nil))
    (feature-case
      (:pl031 (gic-spi *gic* (model-value :rtc-spi) (if (pl031-irq-p *rtc*) 1 0)))
      (t nil))
    (feature-case
      (:pl061 (gic-spi *gic* (model-value :gpio-spi) (if (/= (dev-irq *gpio*) 0) 1 0)))
      (t nil))
    (feature-case
      (:virtio-mmio
       (let ((sb (model-value :virtio-spi-base)))
         (declare (type u32 sb))
         (gic-spi *gic* sb (if (/= (vo-irq *vblk*) 0) 1 0))
         (gic-spi *gic* (1+ sb) (if (/= (vo-irq *vrng*) 0) 1 0))
         (gic-spi *gic* (+ sb 2) (if (/= (vo-irq *vnet*) 0) 1 0))))
      (t nil))
    (feature-case
      (:ahci (gic-spi *gic* (model-value :ahci-spi) (if (/= (ahci-line *ahci*) 0) 1 0)))
      (t nil))
    (feature-case
      (:xhci (gic-spi *gic* (model-value :xhci-spi) (if (/= (xhci-line *xhci*) 0) 1 0)))
      (t nil)))
  nil)

(defun dev.bus.virtio:vio-dma-read8 (d a)
  (declare (type vio d) (type u64 a) (ignore d))
  (if (arm-ram-p a 1) (arm-ram-rd a 1) 0))

(defun dev.bus.virtio:vio-dma-write8 (d a v)
  (declare (type vio d) (type u64 a) (type u8 v) (ignore d))
  (when (arm-ram-p a 1) (arm-ram-wr a 1 v))
  nil)

(defun dev.bus.virtio:vio-signal (d)
  (declare (type vio d) (ignore d))
  (arm-sync-irqs)
  nil)

;;; ---- UART stdout drain -------------------------------------------------------------------------

(defun arm-drain-uart ()
  (loop
    (let ((x (pl011-take-tx *uart*)))
      (declare (type u32 x))
      (when (= x 0) (return))
      (host-write-char (logand x #xFF))))
  nil)

;;; ---- GICv3 Redistributor minimal window (RD_base + SGI_base = 128 KiB) -------------------------

(defun gicr-read32 (off)
  (declare (type u32 off))
  (case off
    (#x00000 0)                            ; GICR_CTLR
    (#x00004 #x0100043B)                   ; GICR_IIDR (ARM implementer 0x43B)
    (#x00008 #x00000010)                   ; GICR_TYPER lo (Last=1, CPU 0)
    (#x0000C 0)                            ; GICR_TYPER hi
    (#x00014 *gicr-waker*)                 ; GICR_WAKER
    (#x0FFE8 #x30)                         ; GICR_PIDR2 (ArchRev = 3 = GICv3)
    (#x10080 *gicr-igroupr0*)              ; GICR_IGROUPR0
    (#x10100 *gicr-isenabler0*)            ; GICR_ISENABLER0
    (#x10180 *gicr-isenabler0*)            ; GICR_ICENABLER0
    (#x10200 *gicr-ispendr0*)              ; GICR_ISPENDR0
    (#x10280 *gicr-ispendr0*)              ; GICR_ICPENDR0
    (t 0)))

(defun gicr-write32 (off val)
  (declare (type u32 off val))
  (case off
    (#x00014
     ;; ProcessorSleep (bit 1) -> ChildrenAsleep (bit 2) mirrors it immediately
     (setq *gicr-waker* (logior (logand val #x2) (if (logbitp 1 val) #x4 0))))
    (#x10080 (setq *gicr-igroupr0* val))
    (#x10100 (setq *gicr-isenabler0* (logior *gicr-isenabler0* val)))
    (#x10180 (setq *gicr-isenabler0* (logandc2 *gicr-isenabler0* val)))
    (#x10200 (setq *gicr-ispendr0* (logior *gicr-ispendr0* val)))
    (#x10280 (setq *gicr-ispendr0* (logandc2 *gicr-ispendr0* val)))
    (t nil))
  nil)

;;; ---- PCIe ECAM configuration space -------------------------------------------------------------

(defun ecam-read32 (off)
  (declare (type u32 off))
  (let ((bdf (ash off -12))
        (reg (logand off #xFFC)))
    (declare (type u32 bdf reg))
    (cond ((and (= bdf 0) (< reg 256))
           (aref *ecam-host-cfg* (ash reg -2)))
          (t
           (with-machine-model (virt_arm)
             (feature-case
               (:bochs (if (and (= bdf 1) (< reg 256)) (bochs-pci-read *bochs* reg) #xFFFFFFFF))
               (t #xFFFFFFFF)))))))

(defun ecam-write32 (off val mask)
  (declare (type u32 off val mask))
  (let ((bdf (ash off -12))
        (reg (logand off #xFFC)))
    (declare (type u32 bdf reg))
    (cond ((and (= bdf 0) (< reg 256) (>= reg 4))
           (let ((idx (ash reg -2)))
             (setf (aref *ecam-host-cfg* idx) (dev-merge (aref *ecam-host-cfg* idx) val mask))))
          (t
           (with-machine-model (virt_arm)
             (feature-case
               (:bochs (when (and (= bdf 1) (< reg 256)) (bochs-pci-write *bochs* reg val mask)))
               (t nil))))))
  nil)

;;; ---- VirtIO-MMIO slots (32 slots, stride 0x200) ------------------------------------------------

(defun virtio-slot-read (slot off mask)
  (declare (type u32 slot off mask))
  (case slot
    (0 (vio-mmio-read *vblk* off mask))
    (1 (vio-mmio-read *vrng* off mask))
    (2 (vio-mmio-read *vnet* off mask))
    (t (if (= off 0) +vio-mmio-magic+ (if (= off 4) 2 0))))) ; empty slot: DeviceID = 0

(defun virtio-slot-write (slot off val mask)
  (declare (type u32 slot off val mask))
  (case slot
    (0 (let ((ev (vio-mmio-write *vblk* off val mask)))
         (when (/= ev +vio-ev-none+) (virtblk-event *vblk* ev))))
    (1 (let ((ev (vio-mmio-write *vrng* off val mask)))
         (when (/= ev +vio-ev-none+) (virtrng-event *vrng* ev))))
    (2 (let ((ev (vio-mmio-write *vnet* off val mask)))
         (when (/= ev +vio-ev-none+) (virtnet-event *vnet* ev))))
    (t nil))
  (arm-sync-irqs)
  nil)

;;; ---- fw_cfg MMIO (QEMU arm/virt: +0x00 data 8B, +0x08 selector BE16, +0x10 DMA BE64) -----------

(defun fwcfg-mmio-read (off size)
  (declare (type u32 off size))
  (cond ((= off 0)
         (let ((v 0))
           (declare (type u64 v))
           (dotimes (i size)
             (setq v (logior v (ash (fwcfg-data-read *fwcfg*) (* 8 i)))))
           v))
        ((= off #x10) (bswap 32 (fwcfg-dma-read *fwcfg* 1)))
        ((= off #x14) (bswap 32 (fwcfg-dma-read *fwcfg* 0)))
        (t 0)))

(defun fwcfg-mmio-write (off size val)
  (declare (type u32 off size) (type u64 val))
  (cond ((= off #x08)
         (let ((k (if (= size 2) (bswap 16 (logand val #xFFFF)) (logand val #xFFFF))))
           (fwcfg-select *fwcfg* k)))
        ((= off #x10)
         (if (= size 8)
             (progn
               (fwcfg-dma-write *fwcfg* 1 (bswap 32 (ldb (byte 32 0) val)))
               (fwcfg-dma-write *fwcfg* 0 (bswap 32 (ldb (byte 32 32) val))))
             (fwcfg-dma-write *fwcfg* 1 (bswap 32 (ldb (byte 32 0) val)))))
        ((= off #x14)
         (fwcfg-dma-write *fwcfg* 0 (bswap 32 (ldb (byte 32 0) val)))))
  nil)

;;; ---- Unified MMIO decode -----------------------------------------------------------------------

(defun arm-mmio-read (pa ns size)
  (declare (type u64 pa) (type u1 ns) (type u32 size))
  (with-machine-model (virt_arm)
    (let ((pfsz (model-value :pflash-size))
          (pf0 (model-value :pflash0-base))
          (pf1 (model-value :pflash1-base))
          (gicd (model-value :gicd-base))
          (gicc (model-value :gicc-base))
          (gicr (model-value :gicr-base))
          (uart (model-value :uart-base))
          (rtc (model-value :rtc-base))
          (fwc (model-value :fwcfg-base))
          (gpio (model-value :gpio-base))
          (vbase (model-value :virtio-base))
          (vstr (model-value :virtio-stride))
          (vcnt (model-value :virtio-count))
          (ecam (model-value :ecam-base))
          (esz (model-value :ecam-size))
          (ahcib (model-value :ahci-base))
          (xhcib (model-value :xhci-base))
          (bochsb (model-value :bochs-base)))
      (declare (type u64 pfsz pf0 pf1 gicd gicc gicr uart rtc fwc gpio vbase vstr vcnt ecam esz ahcib xhcib bochsb))
      (cond
        ;; CFI pflash 0 and 1
        ((and (> pfsz 0) (>= pa pf0) (< pa (+ pf0 pfsz)))
         (pflash-read *pflash0* (wrap 32 (- pa pf0)) size))
        ((and (> pfsz 0) (>= pa pf1) (< pa (+ pf1 pfsz)))
         (pflash-read *pflash1* (wrap 32 (- pa pf1)) size))
        ;; GIC Distributor
        ((and (>= pa gicd) (< pa (+ gicd #x10000)))
         (let ((off (wrap 32 (- pa gicd))))
           (if (and (model-has :gicv3) (= off #xFFE8))
               #x30 ; GICD_PIDR2 ArchRev = 3
               (gic-dist-read *gic* 0 ns off))))
        ;; GICv2 CPU interface
        ((and (> gicc 0) (>= pa gicc) (< pa (+ gicc #x10000)))
         (gic-cpu-read *gic* 0 ns (wrap 32 (- pa gicc))))
        ;; GICv3 Redistributor
        ((and (> gicr 0) (>= pa gicr) (< pa (+ gicr #x20000)))
         (gicr-read32 (wrap 32 (- pa gicr))))
        ;; PL011 UART
        ((and (>= pa uart) (< pa (+ uart #x1000)))
         (pl011-read *uart* (wrap 32 (- pa uart))))
        ;; PL031 RTC
        ((and (> rtc 0) (>= pa rtc) (< pa (+ rtc #x1000)))
         (pl031-read *rtc* (wrap 32 (- pa rtc))))
        ;; fw_cfg
        ((and (> fwc 0) (>= pa fwc) (< pa (+ fwc #x1000)))
         (fwcfg-mmio-read (wrap 32 (- pa fwc)) size))
        ;; PL061 GPIO
        ((and (> gpio 0) (>= pa gpio) (< pa (+ gpio #x1000)))
         (pl061-read *gpio* (wrap 32 (- pa gpio))))
        ;; VirtIO-MMIO slots
        ((and (> vcnt 0) (>= pa vbase) (< pa (+ vbase (* vcnt vstr))))
         (let* ((rel (wrap 32 (- pa vbase)))
                (slot (floor rel (wrap 32 vstr)))
                (off (mod rel (wrap 32 vstr))))
           (virtio-slot-read slot off (dev-lane-mask off size))))
        ;; PCIe ECAM
        ((and (> esz 0) (>= pa ecam) (< pa (+ ecam esz)))
         (let* ((off (wrap 32 (- pa ecam)))
                (w (ecam-read32 (logand off #xFFFFFFFC))))
           (ldb (byte (* 8 size) (* 8 (logand off 3))) w)))
        ;; SBSA AHCI / xHCI / Bochs VBE
        ((and (> ahcib 0) (>= pa ahcib) (< pa (+ ahcib #x10000)))
         (ahci-read *ahci* (wrap 32 (- pa ahcib))))
        ((and (> xhcib 0) (>= pa xhcib) (< pa (+ xhcib #x10000)))
         (xhci-read *xhci* (wrap 32 (- pa xhcib))))
        ((and (> bochsb 0) (>= pa bochsb) (< pa (+ bochsb #x1000)))
         (bochs-mmio-read *bochs* (wrap 32 (- pa bochsb))))
        (t 0)))))

(defun arm-mmio-write (pa ns size val)
  (declare (type u64 pa val) (type u1 ns) (type u32 size))
  (with-machine-model (virt_arm)
    (let ((pfsz (model-value :pflash-size))
          (pf0 (model-value :pflash0-base))
          (pf1 (model-value :pflash1-base))
          (gicd (model-value :gicd-base))
          (gicc (model-value :gicc-base))
          (gicr (model-value :gicr-base))
          (uart (model-value :uart-base))
          (rtc (model-value :rtc-base))
          (fwc (model-value :fwcfg-base))
          (gpio (model-value :gpio-base))
          (vbase (model-value :virtio-base))
          (vstr (model-value :virtio-stride))
          (vcnt (model-value :virtio-count))
          (ecam (model-value :ecam-base))
          (esz (model-value :ecam-size))
          (ahcib (model-value :ahci-base))
          (xhcib (model-value :xhci-base))
          (bochsb (model-value :bochs-base))
          (v32 (ldb (byte 32 0) val))
          (mask (case size (1 #xFF) (2 #xFFFF) (t #xFFFFFFFF))))
      (declare (type u64 pfsz pf0 pf1 gicd gicc gicr uart rtc fwc gpio vbase vstr vcnt ecam esz ahcib xhcib bochsb)
               (type u32 v32 mask))
      (cond
        ((and (> pfsz 0) (>= pa pf0) (< pa (+ pf0 pfsz)))
         (pflash-write *pflash0* (wrap 32 (- pa pf0)) size v32))
        ((and (> pfsz 0) (>= pa pf1) (< pa (+ pf1 pfsz)))
         (pflash-write *pflash1* (wrap 32 (- pa pf1)) size v32))
        ((and (>= pa gicd) (< pa (+ gicd #x10000)))
         (let ((off (wrap 32 (- pa gicd))))
           (when (and (model-has :gicv3) (= off 0)) (setq *gicd-ctlr-v3* v32))
           (gic-dist-write *gic* 0 ns off v32 mask)))
        ((and (> gicc 0) (>= pa gicc) (< pa (+ gicc #x10000)))
         (gic-cpu-write *gic* 0 ns (wrap 32 (- pa gicc)) v32 mask))
        ((and (> gicr 0) (>= pa gicr) (< pa (+ gicr #x20000)))
         (gicr-write32 (wrap 32 (- pa gicr)) v32))
        ((and (>= pa uart) (< pa (+ uart #x1000)))
         (pl011-write *uart* (wrap 32 (- pa uart)) v32 mask)
         (arm-drain-uart)
         (arm-sync-irqs))
        ((and (> rtc 0) (>= pa rtc) (< pa (+ rtc #x1000)))
         (pl031-write *rtc* (wrap 32 (- pa rtc)) v32 mask)
         (arm-sync-irqs))
        ((and (> fwc 0) (>= pa fwc) (< pa (+ fwc #x1000)))
         (fwcfg-mmio-write (wrap 32 (- pa fwc)) size val))
        ((and (> gpio 0) (>= pa gpio) (< pa (+ gpio #x1000)))
         (pl061-write *gpio* (wrap 32 (- pa gpio)) v32 mask)
         (arm-sync-irqs))
        ((and (> vcnt 0) (>= pa vbase) (< pa (+ vbase (* vcnt vstr))))
         (let* ((rel (wrap 32 (- pa vbase)))
                (slot (floor rel (wrap 32 vstr)))
                (off (mod rel (wrap 32 vstr))))
           (virtio-slot-write slot off v32 (dev-lane-mask off size))))
        ((and (> esz 0) (>= pa ecam) (< pa (+ ecam esz)))
         (let* ((off (wrap 32 (- pa ecam)))
                (sh (* 8 (logand off 3))))
           (ecam-write32 (logand off #xFFFFFFFC) (wrap 32 (ash v32 sh)) (wrap 32 (ash mask sh)))))
        ((and (> ahcib 0) (>= pa ahcib) (< pa (+ ahcib #x10000)))
         (ahci-write *ahci* (wrap 32 (- pa ahcib)) v32 mask)
         (arm-sync-irqs))
        ((and (> xhcib 0) (>= pa xhcib) (< pa (+ xhcib #x10000)))
         (xhci-write *xhci* (wrap 32 (- pa xhcib)) v32 mask)
         (arm-sync-irqs))
        ((and (> bochsb 0) (>= pa bochsb) (< pa (+ bochsb #x1000)))
         (bochs-mmio-write *bochs* (wrap 32 (- pa bochsb)) v32 mask))
        (t nil))))
  nil)

;;; ---- Physical bus entry points (AArch64 and AArch32) -------------------------------------------

(defun arm-phys-read (pa ns size)
  (declare (type u64 pa) (type u1 ns) (type u32 size))
  (cond ((arm-ram-p pa size) (arm-ram-rd pa size))
        ((= size 8)
         (logior (arm-mmio-read pa ns 4) (ash (arm-mmio-read (+ pa 4) ns 4) 32)))
        (t (arm-mmio-read pa ns size))))

(defun arm-phys-write (pa ns size val)
  (declare (type u64 pa val) (type u1 ns) (type u32 size))
  (cond ((arm-ram-p pa size) (arm-ram-wr pa size val))
        ((= size 8)
         (arm-mmio-write pa ns 4 (ldb (byte 32 0) val))
         (arm-mmio-write (+ pa 4) ns 4 (ldb (byte 32 32) val)))
        (t (arm-mmio-write pa ns size val)))
  nil)

(defun isa.a64:a64-bus-read8 (pa ns) (declare (type u64 pa) (type u1 ns)) (arm-phys-read pa ns 1))
(defun isa.a64:a64-bus-read16 (pa ns) (declare (type u64 pa) (type u1 ns)) (arm-phys-read pa ns 2))
(defun isa.a64:a64-bus-read32 (pa ns) (declare (type u64 pa) (type u1 ns)) (arm-phys-read pa ns 4))
(defun isa.a64:a64-bus-read64 (pa ns) (declare (type u64 pa) (type u1 ns)) (arm-phys-read pa ns 8))
(defun isa.a64:a64-bus-write8 (pa ns v) (declare (type u64 pa) (type u1 ns) (type u8 v)) (arm-phys-write pa ns 1 v))
(defun isa.a64:a64-bus-write16 (pa ns v) (declare (type u64 pa) (type u1 ns) (type u16 v)) (arm-phys-write pa ns 2 v))
(defun isa.a64:a64-bus-write32 (pa ns v) (declare (type u64 pa) (type u1 ns) (type u32 v)) (arm-phys-write pa ns 4 v))
(defun isa.a64:a64-bus-write64 (pa ns v) (declare (type u64 pa) (type u1 ns) (type u64 v)) (arm-phys-write pa ns 8 v))

(defun isa.a32:arm-bus-read8 (a) (declare (type u32 a)) (arm-phys-read a 1 1))
(defun isa.a32:arm-bus-read16 (a) (declare (type u32 a)) (arm-phys-read a 1 2))
(defun isa.a32:arm-bus-read32 (a) (declare (type u32 a)) (arm-phys-read a 1 4))
(defun isa.a32:arm-bus-read64 (a) (declare (type u32 a)) (arm-phys-read a 1 8))
(defun isa.a32:arm-bus-write8 (a v) (declare (type u32 a) (type u8 v)) (arm-phys-write a 1 1 v))
(defun isa.a32:arm-bus-write16 (a v) (declare (type u32 a) (type u16 v)) (arm-phys-write a 1 2 v))
(defun isa.a32:arm-bus-write32 (a v) (declare (type u32 a) (type u32 v)) (arm-phys-write a 1 4 v))
(defun isa.a32:arm-bus-write64 (a v) (declare (type u32 a) (type u64 v)) (arm-phys-write a 1 8 v))

;;; ---- Minimal Flattened Device Tree (FDT v17) & Image Loaders -----------------------------------

(defun arm-put-be32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (arm-ram-wr pa 4 (bswap 32 v))
  nil)

(defun arm-write-fdt (pa)
  "Write a minimal valid Flattened Device Tree (FDT v17, magic 0xD00DFEED) at guest PA."
  (declare (type u64 pa))
  (arm-put-be32 (+ pa #x00) #xD00DFEED)
  (arm-put-be32 (+ pa #x04) #x00000048)
  (arm-put-be32 (+ pa #x08) #x00000038)
  (arm-put-be32 (+ pa #x0C) #x00000048)
  (arm-put-be32 (+ pa #x10) #x00000028)
  (arm-put-be32 (+ pa #x14) 17)
  (arm-put-be32 (+ pa #x18) 16)
  (arm-put-be32 (+ pa #x1C) 0)
  (arm-put-be32 (+ pa #x20) 0)
  (arm-put-be32 (+ pa #x24) 16)
  (arm-ram-wr (+ pa #x28) 8 0)
  (arm-ram-wr (+ pa #x30) 8 0)
  (arm-put-be32 (+ pa #x38) 1)           ; FDT_BEGIN_NODE
  (arm-put-be32 (+ pa #x3C) 0)           ; ""
  (arm-put-be32 (+ pa #x40) 2)           ; FDT_END_NODE
  (arm-put-be32 (+ pa #x44) 9)           ; FDT_END
  nil)

(defun arm-load-elf64 (src size)
  (declare (type u32 src size))
  (let ((phoff (mem-read 64 (+ src 32) :le))
        (phent (le16 (+ src 54)))
        (phnum (le16 (+ src 56)))
        (entry (mem-read 64 (+ src 24) :le)))
    (declare (type u64 phoff entry) (type u32 phent phnum))
    (dotimes (i phnum)
      (let ((ph (+ src (wrap 32 phoff) (* i phent))))
        (declare (type u32 ph))
        (when (= (le32 ph) 1) ; PT_LOAD
          (let ((off (mem-read 64 (+ ph 8) :le))
                (pa (mem-read 64 (+ ph 24) :le))
                (fsz (mem-read 64 (+ ph 32) :le))
                (msz (mem-read 64 (+ ph 40) :le)))
            (declare (type u64 off pa fsz msz))
            (when (and (> msz 0) (<= (+ off fsz) size) (arm-ram-p pa (wrap 32 msz)))
              (dotimes (k (wrap 32 fsz))
                (arm-ram-wr (+ pa k) 1 (mem-read 8 (+ src (wrap 32 off) k))))
              (dotimes (k (wrap 32 (- msz fsz)))
                (arm-ram-wr (+ pa fsz k) 1 0)))))))
    (setq *entry* entry *start-el* 1 *image-linux* 0)
    fmt-ok))

(defun arm-load-elf32 (src size)
  (declare (type u32 src size))
  (let ((phoff (le32 (+ src 28)))
        (phent (le16 (+ src 42)))
        (phnum (le16 (+ src 44)))
        (entry (le32 (+ src 24))))
    (declare (type u32 phoff phent phnum entry))
    (dotimes (i phnum)
      (let ((ph (+ src phoff (* i phent))))
        (declare (type u32 ph))
        (when (= (le32 ph) 1)
          (let ((off (le32 (+ ph 4)))
                (pa (le32 (+ ph 12)))
                (fsz (le32 (+ ph 16)))
                (msz (le32 (+ ph 20))))
            (declare (type u32 off pa fsz msz))
            (when (and (> msz 0) (<= (+ off fsz) size) (arm-ram-p pa msz))
              (dotimes (k fsz) (arm-ram-wr (+ pa k) 1 (mem-read 8 (+ src off k))))
              (dotimes (k (- msz fsz)) (arm-ram-wr (+ pa fsz k) 1 0)))))))
    (setq *entry* entry *start-el* 1 *image-linux* 0)
    fmt-ok))

(defun arm-virt-load-image (path-ea path-len)
  "Load an ELF64, ELF32, Linux ARM64 Image, or raw firmware blob into guest RAM -> fmt-*."
  (declare (type u32 path-ea path-len))
  (let ((h (host-file-open path-ea path-len)))
    (declare (type s32 h))
    (when (< h 0) (say 0 "virt-arm: cannot open image") (return-from arm-virt-load-image fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz #x04000000))
        (host-file-close h)
        (say 0 "virt-arm: image size out of range")
        (return-from arm-virt-load-image fmt-e-io))
      (let ((src (stage-alloc (wrap 32 sz))))
        (declare (type u32 src))
        (when (/= (host-file-read h 0 src (wrap 32 sz)) sz)
          (host-file-close h)
          (say 0 "virt-arm: failed to read image")
          (return-from arm-virt-load-image fmt-e-io))
        (host-file-close h)
        (let ((u32sz (wrap 32 sz)))
          (declare (type u32 u32sz))
          (cond
            ((and (>= u32sz 64) (= (le32 src) +elf-magic+) (= (mem-read 8 (+ src 4)) 2) (= (le16 (+ src 18)) +em-aarch64+))
             (arm-load-elf64 src u32sz))
            ((and (>= u32sz 52) (= (le32 src) +elf-magic+) (= (mem-read 8 (+ src 4)) 1) (= (le16 (+ src 18)) +em-arm+))
             (arm-load-elf32 src u32sz))
            ((and (>= u32sz #x40) (= (le32 (+ src #x38)) +arm64-magic+))
             (let* ((toff (logand (mem-read 64 (+ src #x08) :le) #x0FFFFFFF))
                    (dst (+ (arm-ram-base) toff)))
               (declare (type u64 toff dst))
               (dotimes (k u32sz) (arm-ram-wr (+ dst k) 1 (mem-read 8 (+ src k))))
               (setq *entry* dst *start-el* 1 *image-linux* 1)
               fmt-ok))
            (t
             (let ((dst (arm-ram-base)))
               (declare (type u64 dst))
               (dotimes (k u32sz) (arm-ram-wr (+ dst k) 1 (mem-read 8 (+ src k))))
               (setq *entry* dst *start-el* 3 *image-linux* 0)
               fmt-ok))))))))

(defun arm-virt-load-pflash (slot path-ea path-len)
  "Load a firmware image into pflash0 (SLOT=0, read-only) or pflash1 (SLOT=1, RW)."
  (declare (type u32 slot path-ea path-len))
  (let ((h (host-file-open path-ea path-len)))
    (declare (type s32 h))
    (when (< h 0) (say 0 "virt-arm: cannot open pflash image") (return-from arm-virt-load-pflash fmt-e-io))
    (let ((sz (host-file-size h)))
      (declare (type s64 sz))
      (when (or (<= sz 0) (> sz #x04000000))
        (host-file-close h) (return-from arm-virt-load-pflash fmt-e-io))
      (let ((ea (stage-alloc (wrap 32 sz))))
        (declare (type u32 ea))
        (when (/= (host-file-read h 0 ea (wrap 32 sz)) sz)
          (host-file-close h) (return-from arm-virt-load-pflash fmt-e-io))
        (host-file-close h)
        (if (= slot 0)
            (progn (setq *pflash0-ea* ea) (pflash-attach *pflash0* ea (wrap 32 sz) 1))
            (progn (setq *pflash1-ea* ea) (pflash-attach *pflash1* ea (wrap 32 sz) 0)))
        fmt-ok))))

(defun arm-virt-attach-disk (path-ea path-len)
  "Attach raw disk image to VirtIO-blk (and SBSA AHCI port 0)."
  (declare (type u32 path-ea path-len))
  (when (= (blk-open *blk0* path-ea path-len 512) 0)
    (say 0 "virt-arm: cannot open disk image")
    (return-from arm-virt-attach-disk fmt-e-io))
  (setq *disk-present* 1)
  (virtblk-attach *vblk* *blk0*)
  (with-machine-model (virt_arm)
    (feature-case
      (:ahci (ahci-set-disk *ahci* 0 path-ea path-len))
      (t nil)))
  fmt-ok)

(defun arm-virt-reset ()
  "Reset all ARM Virt / SBSA-Ref devices and initialise PCIe/VirtIO transports."
  (gic-reset *gic*)
  (setq *gicr-waker* 0 *gicr-isenabler0* 0 *gicr-ispendr0* 0 *gicr-igroupr0* #xFFFFFFFF *gicd-ctlr-v3* 0)
  (pl011-reset *uart*)
  (pl031-reset *rtc*)
  (pl061-reset *gpio*)
  (fwcfg-reset *fwcfg*)
  (fwcfg-set-wide-memory *fwcfg* (+ +ram-backing+ *ram-size*))
  (pflash-configure *pflash0* #x40000 4 2)
  (pflash-configure *pflash1* #x40000 4 2)
  (pflash-reset *pflash0*)
  (pflash-reset *pflash1*)
  (virtblk-setup *vblk* +vio-rev-12+)
  (vio-mmio-init *vblk* 2)
  (vio-memory *vblk* (arm-ram-base) *ram-size*)
  (when (= *disk-present* 1) (virtblk-attach *vblk* *blk0*))
  (virtrng-setup *vrng* +vio-rev-12+)
  (vio-mmio-init *vrng* 2)
  (vio-memory *vrng* (arm-ram-base) *ram-size*)
  (virtnet-setup *vnet* +vio-rev-12+)
  (vio-mmio-init *vnet* 2)
  (vio-memory *vnet* (arm-ram-base) *ram-size*)
  (lan-reset)
  (setq *lan-last-us* 0)
  (dotimes (i 64) (setf (aref *ecam-host-cfg* i) 0))
  ;; Generic PCIe host bridge ID (1B36:0008, class 060000h) *(unverified)* [QEMU]
  (setf (aref *ecam-host-cfg* 0) #x00081B36
        (aref *ecam-host-cfg* 2) #x06000000)
  (with-machine-model (virt_arm)
    (feature-case
      (:ahci (ahci-reset *ahci*) (ahci-set-high-memory *ahci* (arm-ram-base) *ram-size*))
      (t nil))
    (feature-case
      (:xhci (xhci-reset *xhci*) (xhci-set-ports *xhci* 4 4))
      (t nil))
    (feature-case
      (:bochs (bochs-vbe-reset *bochs*))
      (t nil)))
  (setq *dtb-addr* (+ (arm-ram-base) (min #x04000000 (ash *ram-size* -1))))
  (with-machine-model (virt_arm)
    (feature-case
      (:fdt (arm-write-fdt *dtb-addr*))
      (t nil)))
  (setq *timer-lines* 0 *stop-why* +stop-none+ *exit-status* 0)
  nil)

(defun arm-virt-peek32 (addr)
  (declare (type u32 addr))
  (wrap 32 (arm-phys-read (+ (arm-ram-base) addr) 1 4)))
