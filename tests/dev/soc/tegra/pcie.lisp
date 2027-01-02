;;;; pcie.lisp - unit tests of Tegra X1's PCIe root complex (PADS, AFI, RP0/RP1, L2/L3 PME turn-off).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.soc.tegra)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+ #xFFFFFFFF)

(defun test-pcie-pme-turnoff ()
  (let ((p (make-tegra-pcie)))
    (tpcie-reset p)
    (check "AFI_PCIE_PME is 0 at reset" (tpcie-afi-read p #x0F0) 0)
    ;; Ack bits (5 and 10) are RO: writing them directly does not set them
    (tpcie-afi-write p #x0F0 (logior (ash 1 5) (ash 1 10)) +all+)
    (check "AFI_PCIE_PME ack bits ignore direct writes" (tpcie-afi-read p #x0F0) 0)
    ;; Port 0: set turn-off (bit 0) -> ack (bit 5) asserts; clear bit 0 -> ack clears
    (tpcie-afi-write p #x0F0 1 +all+)
    (check "port 0 PME_Turn_Off asserts PME_TO_Ack (bit 5)" (tpcie-afi-read p #x0F0) #x21)
    (tpcie-afi-write p #x0F0 0 +all+)
    (check "port 0 clearing PME_Turn_Off clears PME_TO_Ack" (tpcie-afi-read p #x0F0) 0)
    ;; Port 1: set turn-off (bit 8) -> ack (bit 10) asserts; clear bit 8 -> ack clears
    (tpcie-afi-write p #x0F0 (ash 1 8) +all+)
    (check "port 1 PME_Turn_Off asserts PME_TO_Ack (bit 10)" (tpcie-afi-read p #x0F0) #x500)
    (tpcie-afi-write p #x0F0 0 +all+)
    (check "port 1 clearing PME_Turn_Off clears PME_TO_Ack" (tpcie-afi-read p #x0F0) 0)
    ;; Both ports independently via byte-lane writes
    (tpcie-afi-write p #x0F0 1 #x000000FF)
    (tpcie-afi-write p #x0F0 (ash 1 8) #x0000FF00)
    (check "both ports PME_Turn_Off via separate byte lanes assert both acks"
           (tpcie-afi-read p #x0F0) #x521)
    (tpcie-afi-write p #x0F0 0 #x000000FF)
    (check "clearing port 0 lane leaves port 1 turn-off and ack set"
           (tpcie-afi-read p #x0F0) #x500)
    (tpcie-afi-write p #x0F0 0 #x0000FF00)
    (check "clearing port 1 lane clears AFI_PCIE_PME" (tpcie-afi-read p #x0F0) 0)))

(defun test-pcie-pads-and-afi ()
  (let ((p (make-tegra-pcie)))
    (tpcie-reset p)
    ;; PADS_PLL_CTL (0B4h): LOCKDET (bit 8) follows RST_B4SM (bit 1)
    (tpcie-pads-write p #x0B4 (ash 1 8) +all+)
    (check "PADS_PLL_CTL LOCKDET is RO while RST_B4SM is 0" (tpcie-pads-read p #x0B4) 0)
    (tpcie-pads-write p #x0B4 (logior (ash 1 22) (ash 1 1)) +all+)
    (check "PADS_PLL_CTL RST_B4SM=1 sets LOCKDET (bit 8)"
           (tpcie-pads-read p #x0B4) #x00400102)
    (tpcie-pads-write p #x0B4 (ash 1 22) +all+)
    (check "PADS_PLL_CTL RST_B4SM=0 clears LOCKDET" (tpcie-pads-read p #x0B4) #x00400000)
    ;; PADS_CTL (0A0h) and PADS_REFCLK_CFG0 (0C8h) store what is written
    (tpcie-pads-write p #x0A0 #x440 +all+)
    (tpcie-pads-write p #x0C8 #x90B890B8 +all+)
    (check "PADS_CTL and PADS_REFCLK_CFG0 hold written values"
           (list (tpcie-pads-read p #x0A0) (tpcie-pads-read p #x0C8))
           '(#x440 #x90B890B8))
    ;; AFI_PCIE_CONFIG (0F8h), AFI_PEX0_CTRL (110h), AFI_PEX1_CTRL (118h)
    (tpcie-afi-write p #x0F8 #x6010000E +all+)
    (tpcie-afi-write p #x110 #x1B +all+)
    (tpcie-afi-write p #x118 #x1A +all+)
    (check "AFI_PCIE_CONFIG and AFI_PEX0/1_CTRL hold written values"
           (list (tpcie-afi-read p #x0F8) (tpcie-afi-read p #x110) (tpcie-afi-read p #x118))
           '(#x6010000E #x1B #x1A))
    ;; AFI_MSI_VEC0..7 (06Ch..088h) are W1C
    (setf (dev-reg (tpcie-afi p) #x06C) #x0000000F)
    (tpcie-afi-write p #x06C #x00000005 +all+)
    (check "AFI_MSI_VEC0 is W1C" (tpcie-afi-read p #x06C) #x0000000A)
    (tpcie-reset p)
    (check "tpcie-reset clears PADS and AFI registers"
           (list (tpcie-pads-read p #x0B4) (tpcie-pads-read p #x0C8)
                 (tpcie-afi-read p #x0F8) (tpcie-afi-read p #x06C))
           '(0 0 0 0))))

;; what the console's own driver does first with a port, and gives up the console without: its class, its header's type, then the capabilities' list up to the Express one
(defun rp-capabilities (p port)
  (let ((ids '()) (at (if (logbitp 20 (tpcie-rp-read p port #x004)) (logand (tpcie-rp-read p port #x034) #xFC) 0)))
    (loop until (= at 0)
          do (let ((w (tpcie-rp-read p port at)))
               (push (logand w #xFF) ids)
               (setq at (logand (ash w -8) #xFC))))
    (reverse ids)))

(defun test-pcie-root-port-bridge ()
  (let ((p (make-tegra-pcie)))
    (tpcie-reset p)
    (dotimes (port 2)
      (loop for off from 0 below #x100 by 4 do (tpcie-rp-write p port off 0 +all+))
      (check "a root port is a PCI-to-PCI bridge, whatever is written"
             (list (ash (tpcie-rp-read p port #x008) -8) (ldb (byte 8 16) (tpcie-rp-read p port #x00C)))
             '(#x060400 1))
      (check "its capabilities: subsystem, power, MSI, HyperTransport, Express" (rp-capabilities p port) '(#x0D #x01 #x05 #x08 #x10))
      (dolist (off '(#x010 #x014)) (tpcie-rp-write p port off #xFFFFFFFF +all+))
      (check "it asks for no window of its own" (list (tpcie-rp-read p port #x010) (tpcie-rp-read p port #x014)) '(0 0))
      (check "the Express one says a root port" (ldb (byte 4 20) (tpcie-rp-read p port #x080)) 4))
    (check "the links' widths: x4 and x1"
           (list (ldb (byte 6 4) (tpcie-rp-read p 0 #x08C)) (ldb (byte 6 4) (tpcie-rp-read p 1 #x08C)))
           '(4 1))
    (tpcie-rp-write p 0 #x004 #xFFFFFFFF +all+)
    (tpcie-rp-write p 0 #x018 #x00010100 +all+)
    (check "CMD takes its bits and the bus numbers are kept"
           (list (tpcie-rp-read p 0 #x004) (tpcie-rp-read p 0 #x018)) '(#x00100547 #x00010100))))

(defun test-pcie-root-ports ()
  (let ((p (make-tegra-pcie)))
    (tpcie-reset p)
    (tpcie-rp-write p 0 #x000 #xDEADBEEF +all+)
    (tpcie-rp-write p 1 #x000 #xDEADBEEF +all+)
    (check "RP0 and RP1 Vendor/Device IDs are RO"
           (list (tpcie-rp-read p 0 #x000) (tpcie-rp-read p 1 #x000))
           '(#x0FAE10DE #x0FAF10DE))
    ;; RP_LINK_CONTROL_STATUS (090h): RL (5) self-clears, LT (27) and DL_LINK_ACTIVE (29) stay 0
    (tpcie-rp-write p 0 #x090 #xFFFFFFFF +all+)
    (check "RP0 LINK_CONTROL_STATUS masks RL, LT and DL_LINK_ACTIVE"
           (tpcie-rp-read p 0 #x090) #xD7FFFFDF)
    ;; RP_VEND_XP (F00h): DL_UP (30) stays 0, other bits stored independently per port
    (tpcie-rp-write p 0 #xF00 #xFFFFFFFF +all+)
    (tpcie-rp-write p 1 #xF00 #x19800000 +all+)
    (check "RP0 and RP1 VEND_XP mask DL_UP and stay isolated"
           (list (tpcie-rp-read p 0 #xF00) (tpcie-rp-read p 1 #xF00))
           '(#xBFFFFFFF #x19800000))))

(test-pcie-pme-turnoff)
(test-pcie-pads-and-afi)
(test-pcie-root-ports)
(test-pcie-root-port-bridge)
(format t "dev_tegra_pcie: all passed~%")
