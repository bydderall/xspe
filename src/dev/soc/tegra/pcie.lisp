;;;; pcie.lisp - Tegra X1's PCIe root complex: PADS, AFI and the two root ports' configuration spaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The four controller windows on the T210 ([LINUXPCIE] arch/arm64/boot/dts/nvidia/tegra210.dtsi):
;;;;
;;;;   0100_0000h  4 KiB   Root Port 0 configuration space (x4, PCI ID 0FAE_10DEh, [PCIIDS])
;;;;   0100_1000h  4 KiB   Root Port 1 configuration space (x1, PCI ID 0FAF_10DEh, [PCIIDS])
;;;;   0100_3000h  2 KiB   PADS (PHY / pad and reference clock registers)
;;;;   0100_3800h  2 KiB   AFI (AXI-to-FPCI bridge, power management and port control)
;;;;
;;;; The registers and their bits for the L2/L3 entry and resume sequence are [LINUXPCIE]'s
;;;; drivers/pci/controller/pci-tegra.c for tegra210 (tegra_pcie_pme_turnoff, tegra_pcie_port_disable,
;;;; tegra_pcie_pm_suspend, tegra_pcie_pm_resume, tegra_pcie_phy_enable, tegra_pcie_port_check_link):
;;;;
;;;;   * AFI_PCIE_PME (0F0h, PA 0100_38F0h): port 0 turn-off bit 0, ack bit 5; port 1 turn-off bit 8,
;;;;     ack bit 10 (tegra20_pcie_ports, shared with tegra210_pcie). On hardware, PME_Turn_Off is
;;;;     broadcast downstream and only a connected endpoint answers with PME_TO_Ack ([PCIE]); with no
;;;;     device on a root port no ack arrives over the link (tegra_pcie_pme_turnoff logs a timeout).
;;;;     This model mirrors each port's turn-off bit into its read-only ack bit so a driver waiting on
;;;;     PME_TO_Ack can complete L2/L3 entry *(a model's choice)*.
;;;;   * AFI_MSI_VEC(0..7) (06Ch-088h): write-one-to-clear pending MSI status (tegra_pcie_msi_irq).
;;;;   * PADS_PLL_CTL (0B4h, PADS_PLL_CTL_TEGRA30 on T210): LOCKDET (bit 8, read-only) follows
;;;;     RST_B4SM (bit 1), locking as soon as the PLL is taken out of reset (tegra_pcie_phy_enable,
;;;;     tegra_pcie_pll_wait).
;;;;   * Root ports (000h..FFFh): a PCI-to-PCI bridge's header and its capabilities; RP_LINK_CONTROL_STATUS
;;;;     (090h) clears Retrain Link (bit 5) at once and keeps Link Training (bit 27) and DL_LINK_ACTIVE
;;;;     (bit 29) 0 with no device attached; RP_VEND_XP (F00h) keeps DL_UP (bit 30) 0 with no device.
;;;;   * Every other register (AFI_PCIE_CONFIG 0F8h, AFI_PEX0_CTRL 110h, AFI_PEX1_CTRL 118h,
;;;;     AFI_CONFIGURATION 0ACh, AFI_INTR_MASK 0B4h, AFI_PLLE_CONTROL 160h, AFI_PEXBIAS_CTRL_0 168h,
;;;;     PADS_CTL_SEL 09Ch, PADS_CTL 0A0h, PADS_REFCLK_CFG0/1 0C8h/0CCh, RP vendor registers) holds
;;;;     what is written; reset values beyond 0 are not known from the sources read here.

(in-package :dev.soc.tegra)

(defstruct (tegra-pcie (:conc-name tpcie-))
  (pads (make-dev) :type dev)
  (afi  (make-dev) :type dev)
  (rp0  (make-dev) :type dev)
  (rp1  (make-dev) :type dev))

(defun tpcie-reset (p)
  "reset all four Tegra PCIe windows to zero (hardware reset values beyond 0 are not known here)"
  (declare (type tegra-pcie p))
  (dev-reset (tpcie-pads p))
  (dev-reset (tpcie-afi p))
  (dev-reset (tpcie-rp0 p))
  (dev-reset (tpcie-rp1 p))
  nil)

(defun tpcie-rp-dev (p port)
  (declare (type tegra-pcie p) (type u32 port))
  (if (zerop port) (tpcie-rp0 p) (tpcie-rp1 p)))

;;; ---- PADS (0100_3000h, 2 KiB) ----------------------------------------------------------------------

(defdevice tpcie-pads :size #x800 :width 32 :lanes t :aligned t :state (tegra-pcie p :declared t)
  :rest (dev-read (tpcie-pads p) off)
  :rest-write ((dev-store (tpcie-pads p) off v mask)))

;; PADS_PLL_CTL (0B4h on T210): LOCKDET (bit 8) follows RST_B4SM (bit 1) ([LINUXPCIE] tegra_pcie_phy_enable)
(defdevreg tpcie-pads pll-ctl #x0B4 :place (dev-reg (tpcie-pads p) #x0B4)
  :fields ((low 0 8)
           (lockdet 8 1 :is (ldb (byte 1 1) (dev-reg (tpcie-pads p) #x0B4)))
           (high 9 23)))

(define-device-access tpcie-pads :read tpcie-pads-read :write tpcie-pads-write)

;;; ---- AFI (0100_3800h, 2 KiB) -----------------------------------------------------------------------

(defdevice tpcie-afi :size #x800 :width 32 :lanes t :aligned t :state (tegra-pcie p :declared t)
  :rest (dev-read (tpcie-afi p) off)
  :rest-write ((dev-store (tpcie-afi p) off v mask)))

;; AFI_MSI_VEC(0..7) (06Ch..088h): write-one-to-clear ([LINUXPCIE] tegra_pcie_msi_irq)
(defdevreg tpcie-afi msi-vec (#x06C :count 8 :stride 4) :place (dev-reg (tpcie-afi p) (+ #x06C (* 4 i)))
  :fields ((pending 0 32 :w1c)))

;; AFI_PCIE_PME (0F0h): port 0 turn-off (0) -> ack (5), port 1 turn-off (8) -> ack (10)
;; ([LINUXPCIE] tegra20_pcie_ports, tegra_pcie_pme_turnoff; ack with no device is a model's choice)
(defdevreg tpcie-afi pcie-pme #x0F0 :place (dev-reg (tpcie-afi p) #x0F0)
  :fields ((turnoff-0 0 1)
           (rsvd-4-1 1 4)
           (ack-0 5 1 :is (ldb (byte 1 0) (dev-reg (tpcie-afi p) #x0F0)))
           (rsvd-7-6 6 2)
           (turnoff-1 8 1)
           (rsvd-9 9 1)
           (ack-1 10 1 :is (ldb (byte 1 8) (dev-reg (tpcie-afi p) #x0F0)))
           (rsvd-31-11 11 21)))

(define-device-access tpcie-afi :read tpcie-afi-read :write tpcie-afi-write)

;;; ---- Root Ports 0 and 1 (0100_0000h and 0100_1000h, 4 KiB each) ------------------------------------

(defdevice tpcie-rp :size #x1000 :width 32 :lanes t :aligned t :state (tegra-pcie p :declared t)
  :with ((port u32))
  :rest (dev-read (tpcie-rp-dev p port) off)
  :rest-write ((dev-store (tpcie-rp-dev p port) off v mask)))

;; What a root port says of itself without a link: a PCI-to-PCI bridge (class 0604h, header type 1, [PCIREGS]) whose
;; capabilities are chained 40h -> 48h -> 50h -> 60h -> 80h and 100h -> 140h: lspci of a Tegra X1 with something in
;; port 0 ([TX1LSPCI]). A row is (NAME OFFSET FIXED WRITTEN): the bits that read as they are, and the bits that hold what
;; is written. The widths of port 1's link (x1) are [LINUXPCIE]'s; its other words are port 0's, *unverified*.
(defmacro def-tpcie-rp-words (&rest rows)
  `(progn
     ,@(loop for (name off fixed written) in rows
             collect `(defdevreg tpcie-rp ,name ,off :place (dev-reg (tpcie-rp-dev p port) ,off) :keep ,written
                        :read (logior ,fixed (dev-reg (tpcie-rp-dev p port) ,off))))))

(def-tpcie-rp-words
  (id           #x000 (if (zerop port) #x0FAE10DE #x0FAF10DE) 0)   ; the IDs: [PCIIDS]
  (cmd-sts      #x004 #x00100000 #x00000547)   ; STS: a capabilities list; CMD: I/O, memory, master, parity, SERR, INTx off
  (class-rev    #x008 #x060400A1 0)            ; a PCI-to-PCI bridge, normal decode; revision A1h
  (header-type  #x00C #x00010000 #x000000FF)   ; header type 1; the cache line's size
  (bar-0        #x010 0 0)                     ; no window of its own, only those behind it
  (bar-1        #x014 0 0)
  (cap-pointer  #x034 #x00000040 0)
  (int-bridge   #x03C #x00000100 #xFFFF00FF)   ; INTA#; the line, the bridge's control
  (cap-ssvid    #x040 #x0000480D 0)            ; subsystem IDs: NVIDIA, device 0
  (ssvid        #x044 #x000010DE 0)
  (cap-pm       #x048 #x00035001 0)            ; power management, version 3; the states PME# comes from are not known here
  (cap-msi      #x050 #x00826005 #x00710000)   ; MSI: two messages, 64-bit addresses, off
  (cap-ht-msi   #x060 #xA8008008 #x00010000)   ; HyperTransport's MSI mapping, off
  (cap-express  #x080 #x01420010 0)            ; PCI Express, version 2: a root port with a slot
  (dev-cap      #x084 #x00008020 0)            ; payloads of 128 bytes, extended tags
  (link-cap     #x08C (if (zerop port) #x00113C42 #x00113C12) 0) ; 5 GT/s, x4 or x1, ASPM L0s and L1, DLActive told
  (dev-cap2     #x0A4 #x00000813 0)            ; completion timeout's ranges A and B, its disable, LTR
  (cap-aer      #x100 #x14010001 0)            ; advanced error reporting, version 1
  (cap-l1ss     #x140 #x0001001E 0))           ; L1 PM substates, version 1

;; RP_LINK_CONTROL_STATUS (090h): Retrain Link (5) self-clears; Link Training (27) and DL_LINK_ACTIVE (29)
;; read 0 with no endpoint attached ([LINUXPCIE] tegra_pcie_port_check_link, tegra_pcie_change_link_speed)
(defdevreg tpcie-rp link-ctl-sts #x090 :place (dev-reg (tpcie-rp-dev p port) #x090) :keep #xD7FFFFDF)

;; RP_VEND_XP (F00h): DL_UP (30) reads 0 with no endpoint attached ([LINUXPCIE] tegra_pcie_port_check_link)
(defdevreg tpcie-rp vend-xp #xF00 :place (dev-reg (tpcie-rp-dev p port) #xF00) :keep #xBFFFFFFF)

(define-device-access tpcie-rp :read tpcie-rp-read :write tpcie-rp-write)
