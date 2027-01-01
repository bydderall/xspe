;;;; pcie_sleep.lisp - tests of T210 PCIe L2/L3 suspend/resume sequence on the SoC bus (AFI, PADS, RP0/1, PMC, CAR, XUSB_PADCTL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)
(defconstant +pcie-rp0+  #x01000000)
(defconstant +pcie-rp1+  #x01001000)
(defconstant +pcie-pads+ #x01003000)
(defconstant +pcie-afi+  #x01003800)
(defconstant +car+       #x60006000)
(defconstant +pmc+       #x7000E400)
(defconstant +padctl+    #x7009F000)

(defun w32 (pa v) (soc-write32 pa v +all+))
(defun r32 (pa) (soc-read32 pa))

(defun pcie-pme-turnoff (turnoff-bit ack-bit)
  "tegra_pcie_pme_turnoff ([LINUXPCIE]): set turn-off, observe ack in AFI_PCIE_PME (0100_38F0h), clear turn-off"
  (let* ((pme (+ +pcie-afi+ #x0F0))
         (v0 (r32 pme)))
    (w32 pme (logior v0 (ash 1 turnoff-bit)))
    (let ((v1 (r32 pme)))
      (w32 pme (logand v1 (wrap 32 (lognot (ash 1 turnoff-bit)))))
      (list (ldb (byte 1 ack-bit) v1) (ldb (byte 1 ack-bit) (r32 pme))))))

(defun test-pcie-suspend-resume ()
  (soc-reset)
  ;; Bring PCIE power partition (PARTID 3) on as before suspend
  (w32 (+ +pmc+ #x030) (logior #x100 3))
  (check "PCIE partition (PARTID 3) powered on" (ldb (byte 1 3) (r32 (+ +pmc+ #x038))) 1)
  ;; ---- Suspend into L2/L3 (tegra_pcie_pm_suspend) ----
  ;; 1. PME_Turn_Off -> PME_TO_Ack on port 0 (bit 0 -> bit 5) and port 1 (bit 8 -> bit 10)
  (check "port 0 AFI_PCIE_PME turn-off sees ack and clears after"
         (pcie-pme-turnoff 0 5) '(1 0))
  (check "port 1 AFI_PCIE_PME turn-off sees ack and clears after"
         (pcie-pme-turnoff 8 10) '(1 0))
  ;; 2. tegra_pcie_disable_ports: assert pcie_xrst (CAR RST_DEV_U bit 10), disable ports 0 & 1 in AFI
  (w32 (+ +car+ #x310) (ash 1 10))
  (w32 (+ +pcie-afi+ #x110) 0)                         ; AFI_PEX0_CTRL: RST=0, CLKREQ_EN=0, REFCLK_EN=0
  (w32 (+ +pcie-afi+ #x118) 0)                         ; AFI_PEX1_CTRL
  (w32 (+ +pcie-afi+ #x0F8) (logior #x0E (ash #x7 29))) ; AFI_PCIE_CONFIG: PCIE_DISABLE_ALL | CLKREQ_GPIO_ALL
  (w32 (+ +pcie-afi+ #x0B4) 0)                         ; AFI_INTR_MASK: mask INT and MSI
  ;; 3. Disable pads and UPHY lanes: PADS_CTL IDDQ_1L, PADS_PLL_CTL RST_B4SM=0, XUSB_PADCTL_USB3_PAD_MUX
  (w32 (+ +pcie-pads+ #x0A0) 1)                        ; PADS_CTL: IDDQ_1L=1, TX/RX_DATA_EN=0
  (w32 (+ +pcie-pads+ #x0B4) 0)                        ; PADS_PLL_CTL: RST_B4SM=0
  (w32 (+ +padctl+ #x028) 0)                           ; XUSB_PADCTL_USB3_PAD_MUX: PCIE_IDDQ_DISABLE cleared
  ;; 4. Assert pex_rst (bit 6) and afi_rst (bit 8), disable pex/afi/PLLE/CML clocks
  (w32 (+ +car+ #x310) (logior (ash 1 6) (ash 1 8)))
  (w32 (+ +car+ #x334) (logior (ash 1 6) (ash 1 8)))
  (w32 (+ +car+ #x48C) 0)                              ; PLLE_AUX: CML0 off
  (w32 (+ +car+ #x0E8) 0)                              ; PLLE_BASE: disabled
  ;; 5. PMC IO DPD on for pex-bias (4), pex-clk1 (5), pex-clk2 (6) ([LINUXPMC] tegra210_io_pads)
  (let ((pex-pads (logior (ash 1 4) (ash 1 5) (ash 1 6))))
    (w32 (+ +pmc+ #x1B8) (logior (ash 2 30) pex-pads))
    (check "PMC IO_DPD_STATUS asserts pex-bias, pex-clk1, pex-clk2"
           (logand (r32 (+ +pmc+ #x1BC)) pex-pads) pex-pads)
    ;; 6. Power-gate PCIE partition (PARTID 3) off -> PWRGATE_STATUS bit 3=0, CLAMP_STATUS bit 3=1
    (w32 (+ +pmc+ #x030) (logior #x100 3))
    (check "PCIE power-gated off and clamped in PMC_CLAMP_STATUS bit 3"
           (list (ldb (byte 1 3) (r32 (+ +pmc+ #x038)))
                 (ldb (byte 1 3) (r32 (+ +pmc+ #x02C))))
           '(0 1))
    ;; ---- Resume from L2/L3 (tegra_pcie_pm_resume) ----
    ;; 1. Power-ungate PCIE (PARTID 3) and remove clamp via swapped bit 4 ([LINUXPMC] __tegra_powergate_remove_clamping)
    (w32 (+ +pmc+ #x030) (logior #x100 3))
    (w32 (+ +pmc+ #x034) (ash 1 4))
    (check "PCIE ungated and REMOVE_CLAMPING bit 4 clears CLAMP_STATUS bit 3"
           (list (ldb (byte 1 3) (r32 (+ +pmc+ #x038)))
                 (ldb (byte 1 3) (r32 (+ +pmc+ #x02C))))
           '(1 0))
    ;; Symmetric swap: PARTID 4 (VDEC) clamped, REMOVE_CLAMPING bit 3 clears CLAMP_STATUS bit 4
    (w32 (+ +pmc+ #x030) (logior #x100 4))
    (w32 (+ +pmc+ #x030) (logior #x100 4))
    (w32 (+ +pmc+ #x034) (ash 1 3))
    (check "REMOVE_CLAMPING bit 3 clears CLAMP_STATUS bit 4 (VDEC swap)"
           (ldb (byte 1 4) (r32 (+ +pmc+ #x02C))) 0)
    ;; 2. Enable AFI/CML/PLLE clocks, wait PLLE lock, deassert afi_rst, disable IO DPD
    (w32 (+ +car+ #x330) (logior (ash 1 6) (ash 1 8)))
    (w32 (+ +car+ #x48C) 1)
    (w32 (+ +car+ #x0E8) (ash 1 30))
    (check "PLLE_MISC reports PLLE_LOCK (bit 11)" (ldb (byte 1 11) (r32 (+ +car+ #x0EC))) 1)
    (w32 (+ +car+ #x314) (ash 1 8))
    (w32 (+ +pmc+ #x1B8) (logior (ash 1 30) pex-pads))
    (check "PMC IO_DPD_STATUS clears pex pads on resume"
           (logand (r32 (+ +pmc+ #x1BC)) pex-pads) 0))
  ;; 3. Re-enable controller, PADS PLL, UPHY and root ports
  (w32 (+ +pcie-afi+ #x0F8) #x00100000)                ; XBAR_CONFIG_X4_X1, ports 0 and 1 enabled
  (w32 (+ +pcie-afi+ #x0AC) (logior 1 (ash 1 31)))     ; AFI_CONFIGURATION: EN_FPCI | CLKEN_OVERRIDE
  (w32 (+ +pcie-afi+ #x0B4) 1)                         ; AFI_INTR_MASK: INT_MASK
  (w32 (+ +car+ #x314) (ash 1 6))                      ; deassert pex_rst
  (w32 (+ +pcie-pads+ #x0B4) (logior (ash 1 22) (ash 1 1))) ; PADS_PLL_CTL: TXCLKREF_BUF_EN | RST_B4SM
  (check "PADS_PLL_CTL locks (LOCKDET bit 8)" (ldb (byte 1 8) (r32 (+ +pcie-pads+ #x0B4))) 1)
  (w32 (+ +pcie-pads+ #x0C8) #x90B890B8)               ; PADS_REFCLK_CFG0
  (w32 (+ +pcie-afi+ #x110) #x1B)                      ; AFI_PEX0_CTRL: OVERRIDE | REFCLK | CLKREQ | RST
  (w32 (+ +pcie-afi+ #x118) #x1B)                      ; AFI_PEX1_CTRL
  (w32 (+ +car+ #x314) (ash 1 10))                     ; deassert pcie_xrst
  ;; 4. Check RP0/RP1 IDs and link-down status (no device attached)
  (check "RP0 and RP1 expose T210 PCIe RC IDs and report link down"
         (list (r32 +pcie-rp0+) (r32 +pcie-rp1+)
               (ldb (byte 1 30) (r32 (+ +pcie-rp0+ #xF00)))
               (ldb (byte 1 29) (r32 (+ +pcie-rp0+ #x090)))
               (ldb (byte 1 30) (r32 (+ +pcie-rp1+ #xF00)))
               (ldb (byte 1 29) (r32 (+ +pcie-rp1+ #x090))))
         '(#x0FAE10DE #x0FAF10DE 0 0 0 0))
  ;; 5. Device access tracking (*soc-touch-gen*, *soc-last-read*) and zero unmapped accesses
  (let ((t0 *soc-touch-gen*))
    (w32 (+ +pcie-afi+ #x0F0) 1)
    (r32 (+ +pcie-afi+ #x0F0))
    (w32 (+ +pcie-afi+ #x0F0) 0)
    (check "PCIe window updates *soc-touch-gen* and *soc-last-read*"
           (list (if (> *soc-touch-gen* t0) 1 0) *soc-last-read*)
           (list 1 (+ +pcie-afi+ #x0F0))))
  (check "PCIe suspend/resume has zero unmapped accesses" *soc-unmapped* 0)
  ;; Unused slot gap 0100_2000h (no port 2 on T210) stays unmapped
  (check "0100_2000h gap reads 0 and counts as unmapped"
         (list (r32 #x01002000) *soc-unmapped*) '(0 1)))

(test-pcie-suspend-resume)
(format t "nx_pcie_sleep: all passed~%")
