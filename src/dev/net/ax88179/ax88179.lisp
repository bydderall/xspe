;;;; ax88179.lisp - ASIX AX88179 USB 3.0 Gigabit Ethernet adapter (VID 0B95h, PID 1790h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Reusable USB Ethernet adapter declared both as a stateful DEFUSB-DEVICE (:dev.usb.core,
;;;; host-controller neutral: never names xHCI) and as a DEFINE-NET-CARD Ethernet NIC (:lib,
;;;; bound to a VNet through DEFNET-PORT).
;;;;
;;;; Sources (read for facts only, nothing copied; see docs/refs.md):
;;;;   [AX88179]      ASIX AX88179 public datasheet (VID 0B95h, PID 1790h, endpoints 81h/82h/03h,
;;;;                  BOS & FS/HS/SS descriptors, checksum offload, multicast hash, PHY/EEPROM/eFuse)
;;;;   [LINUXAX88179] Linux drivers/net/usb/ax88179_178a.c (vendor requests, MAC/PHY register map,
;;;;                  TX 8-byte header & 0x80008000 padding, RX multi-frame footer & per-packet
;;;;                  headers, AX_RX_CTL_IPE 2-byte alignment, 8-byte interrupt status packet)
;;;;   [FBSDAXGE]     FreeBSD sys/dev/usb/net/if_axge.c and if_axgereg.h (register names, TX DICF
;;;;                  per-frame checksum disable bit, multi-frame RX parsing)
;;;;   [USB20]/[USB32] USB 2.0 & 3.2 Chapter 9 descriptors and control requests.

(in-package :dev.net.ax88179)

;;; ---- USB identity, endpoints & vendor request codes ([AX88179], [LINUXAX88179]) --------------

(defconstant +ax-vid+ #x0B95)
(defconstant +ax-pid+ #x1790)

(defconstant +ax-ep-intr-in+  #x81)       ; EP1 IN: 8-byte link status interrupt ([AX88179])
(defconstant +ax-ep-bulk-in+  #x82)       ; EP2 IN: aggregated Ethernet RX frames ([AX88179])
(defconstant +ax-ep-bulk-out+ #x03)       ; EP3 OUT: Ethernet TX frames ([AX88179])

(defconstant +ax-phy-id+ #x03)            ; Internal Gigabit PHY MDIO address ([LINUXAX88179])

;; Vendor control bRequest codes (bmRequestType C0h IN / 40h OUT, [LINUXAX88179], [FBSDAXGE])
(defconstant +ax-cmd-access-mac+    #x01)
(defconstant +ax-cmd-access-phy+    #x02)
(defconstant +ax-cmd-access-eeprom+ #x04)
(defconstant +ax-cmd-access-efus+   #x05)
(defconstant +ax-cmd-reload-eeprom+ #x06)

;; MAC register offsets ([LINUXAX88179], [FBSDAXGE])
(defconstant +ax-mac-plsr+            #x02) ; AX_PHYSICAL_LINK_STATUS / AXGE_PLSR
(defconstant +ax-mac-gsr+             #x03) ; AX_GENERAL_STATUS / AXGE_GSR
(defconstant +ax-mac-srom-addr+       #x07) ; AX_SROM_ADDR
(defconstant +ax-mac-srom-data-lo+    #x08) ; AX_SROM_DATA_LOW
(defconstant +ax-mac-srom-data-hi+    #x09) ; AX_SROM_DATA_HIGH
(defconstant +ax-mac-srom-cmd+        #x0A) ; AX_SROM_CMD
(defconstant +ax-mac-rx-ctl+          #x0B) ; AX_RX_CTL / AXGE_RCR (16-bit LE: 0Bh..0Ch)
(defconstant +ax-mac-node-id+         #x10) ; AX_NODE_ID (6 bytes: 10h..15h)
(defconstant +ax-mac-mulfltary+       #x16) ; AX_MULFLTARY (8 bytes: 16h..1Dh)
(defconstant +ax-mac-msr+             #x22) ; AX_MEDIUM_STATUS_MODE / AXGE_MSR (16-bit LE: 22h..23h)
(defconstant +ax-mac-monitor-mod+     #x24) ; AX_MONITOR_MOD
(defconstant +ax-mac-gpio-ctrl+       #x25) ; AX_GPIO_CTRL
(defconstant +ax-mac-phypwr-rstctl+   #x26) ; AX_PHYPWR_RSTCTL / AXGE_EPPRCR (16-bit LE: 26h..27h)
(defconstant +ax-mac-rx-bulkin-qctrl+ #x2E) ; AX_RX_BULKIN_QCTRL (5 bytes: 2Eh..32h)
(defconstant +ax-mac-clk-select+      #x33) ; AX_CLK_SELECT / AXGE_CSCR
(defconstant +ax-mac-rxcoe-ctl+       #x34) ; AX_RXCOE_CTL
(defconstant +ax-mac-txcoe-ctl+       #x35) ; AX_TXCOE_CTL
(defconstant +ax-mac-pause-wl-lo+     #x54) ; AX_PAUSE_WATERLVL_LOW
(defconstant +ax-mac-pause-wl-hi+     #x55) ; AX_PAUSE_WATERLVL_HIGH

;; Physical Link Status (02h) USB speed bits ([LINUXAX88179])
(defconstant +ax-usb-fs+ #x01)
(defconstant +ax-usb-hs+ #x02)
(defconstant +ax-usb-ss+ #x04)

;; General Status (03h) bits ([LINUXAX88179])
(defconstant +ax-secld+ #x04)

;; SROM command (0Ah) bits ([LINUXAX88179])
(defconstant +ax-eep-rd+   #x04)
(defconstant +ax-eep-wr+   #x08)
(defconstant +ax-eep-busy+ #x10)

;; RX_CTL (0Bh..0Ch) bits ([LINUXAX88179], [FBSDAXGE])
(defconstant +ax-rx-ctl-pro+        #x0001)
(defconstant +ax-rx-ctl-amall+      #x0002)
(defconstant +ax-rx-ctl-ab+         #x0008)
(defconstant +ax-rx-ctl-am+         #x0010)
(defconstant +ax-rx-ctl-ap+         #x0020)
(defconstant +ax-rx-ctl-start+      #x0080)
(defconstant +ax-rx-ctl-dropcrcerr+ #x0100)
(defconstant +ax-rx-ctl-ipe+        #x0200)

;; Checksum offload control (34h, 35h) bits ([LINUXAX88179])
(defconstant +ax-coe-ip+  #x01)
(defconstant +ax-coe-tcp+ #x02)
(defconstant +ax-coe-udp+ #x04)

;; Interrupt IN 8-byte status packet: intdata1 bit 16 ([LINUXAX88179])
(defconstant +ax-int-ppls-link+ #x00010000)

;; Per-packet RX header flags ([LINUXAX88179])
(defconstant +ax-rxhdr-l4csum-err+  #x00000001)
(defconstant +ax-rxhdr-l3csum-err+  #x00000002)
(defconstant +ax-rxhdr-l4-type-udp+ #x00000004)
(defconstant +ax-rxhdr-l4-type-tcp+ #x00000010)

;; Per-packet TX header flags ([LINUXAX88179], [FBSDAXGE])
(defconstant +ax-txhdr-dicf+ #x20000000) ; tx_hdr1 bit 29: disable TX csum insertion ([FBSDAXGE])
(defconstant +ax-txhdr-pad+  #x80000000) ; tx_hdr2 bit 31 (0x80008000): MPS-multiple pad ([LINUXAX88179])

;; Internal PHY Specific Status Register (GMII_PHY_PHYSR, reg 11h, [LINUXAX88179])
(defconstant +ax-physr-link+ #x0400)
(defconstant +ax-physr-full+ #x2000)
(defconstant +ax-physr-100+  #x4000)
(defconstant +ax-physr-giga+ #x8000)

;; Internal RX queue and Bulk IN staging bounds
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +ax-rxq-slots+ 16)         ; power-of-two internal RX frame FIFO
  (defconstant +ax-rxq-mask+ 15)
  (defconstant +ax-rxq-bytes+ (* +ax-rxq-slots+ 2048))
  (defconstant +ax-bulkin-max+ 16384))    ; max assembled Bulk IN USB transfer (16 KiB)

;;; ---- Device state (all value types; completely captured in save states) ---------------------

(defstruct (ax88179 (:include dev))
  ;; Embedded USB attachment metadata (kind, port, speed) synced on attach/reset/detach for USB-DEV-WAKE
  (usb (make-usb-dev) :type usb-dev)
  ;; MAC register backing store (256 bytes: undocumented offsets read back last written value)
  (mac-regs (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  ;; Explicit named MAC register slots (bound by DEFDEVICE ax88179-mac)
  (srom-addr 0 :type u8)
  (srom-data-lo 0 :type u8)
  (srom-data-hi 0 :type u8)
  (srom-cmd 0 :type u8)
  (rx-ctl-lo 0 :type u8)
  (rx-ctl-hi 0 :type u8)
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (mulfltary (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (msr-lo 0 :type u8)
  (msr-hi 0 :type u8)
  (monitor-mod 0 :type u8)
  (gpio-ctrl 0 :type u8)
  (phypwr-lo 0 :type u8)
  (phypwr-hi 0 :type u8)
  (rx-bulkin-qctrl (make-array 5 :element-type 'u8 :initial-element 0) :type (simple-array u8 (5)))
  (clk-select 0 :type u8)
  (rxcoe-ctl 0 :type u8)
  (txcoe-ctl 0 :type u8)
  (pause-wl-lo 0 :type u8)
  (pause-wl-hi 0 :type u8)
  ;; Internal Gigabit PHY register backing store (32 x 16-bit, PHY ID 03h)
  (phy-regs (make-array 32 :element-type 'u16 :initial-element 0) :type (simple-array u16 (32)))
  (phy-bmcr #x1140 :type u16)
  (phy-anar #x01E1 :type u16)
  (phy-ctrl1000 #x0300 :type u16)
  ;; 256-byte EEPROM / eFuse backing store (bytes 0..5 = MAC address)
  (eeprom (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  ;; Link and Ethernet speed state (link: 0 down / 1 up; link-speed: 10 / 100 / 1000 Mbps)
  (link 1 :type u32)
  (link-speed 1000 :type u32)
  (intr-pending 1 :type u32)              ; 1: 8-byte Interrupt IN status report queued
  ;; Bulk OUT TX frame reassembly across arbitrary TRBs (header -> payload)
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-hdr (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (tx-state 0 :type u32)                  ; 0: reading 8-byte header, 1: reading frame bytes
  (tx-pos 0 :type u32)                    ; bytes collected in current state
  (tx-frame-len 0 :type u32)              ; validated Ethernet frame length (14..1522)
  (tx-hdr1 0 :type u32)
  (tx-hdr2 0 :type u32)
  (tx-pad-pend 0 :type u32)               ; 1: trailing 0..7B pad TRB (or ZLP) allowed after bit-31 padded frame
  ;; Internal RX frame FIFO (fed by AX88179-RECEIVE, packed into Bulk IN transfers)
  (rxq-data (make-array +ax-rxq-bytes+ :element-type 'u8 :initial-element 0)
            :type (simple-array u8 (#.+ax-rxq-bytes+)))
  (rxq-len (make-array +ax-rxq-slots+ :element-type 'u32 :initial-element 0)
           :type (simple-array u32 (#.+ax-rxq-slots+)))
  (rxq-head 0 :type u32)
  (rxq-tail 0 :type u32)
  (rxq-count 0 :type u32)
  ;; Assembled Bulk IN transfer staging buffer (multi-frame data + headers + 4-byte footer)
  (bulkin-buf (make-array +ax-bulkin-max+ :element-type 'u8 :initial-element 0)
              :type (simple-array u8 (#.+ax-bulkin-max+)))
  (bulkin-len 0 :type u32)
  (bulkin-pos 0 :type u32)
  (bulkin-hdrs (make-array +ax-rxq-slots+ :element-type 'u32 :initial-element 0)
               :type (simple-array u32 (#.+ax-rxq-slots+)))
  ;; Counters
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64)
  (rx-filtered 0 :type u64)
  (tx-bad-hdr 0 :type u64))

;;; ---- Network card declaration (ninth card of DEFINE-NET-CARD) -------------------------------

(define-net-card ax88179
  :tx (aref (ax88179-tx-buf c) i)
  :rx (ax88179-receive 2048)
  :mac ax88179-set-mac
  :link ax88179-set-link
  :tx-queue 64)

;;; ---- Helpers: wake, PHY reset, EEPROM/SROM, speed & link ------------------------------------

(defun ax-wake (a ep)
  "Wake USB endpoint EP via USB-DEV-WAKE when attached to a host controller."
  (declare (type ax88179 a) (type u32 ep))
  (when (/= (usb-dev-kind (ax88179-usb a)) 0)
    (usb-dev-wake (ax88179-usb a) ep))
  nil)

(defun ax-sync-usb (a d)
  "Record attached USB device metadata (kind, port, speed) from D onto A."
  (declare (type ax88179 a) (type usb-dev d))
  (let ((u (ax88179-usb a)))
    (setf (usb-dev-kind u) (usb-dev-kind d)
          (usb-dev-port u) (usb-dev-port d)
          (usb-dev-speed u) (usb-dev-speed d)))
  nil)

(defun ax-flush-rx (a)
  "Clear queued RX FIFO and staged Bulk IN buffer when MAC RX is disabled or stopped."
  (declare (type ax88179 a))
  (setf (ax88179-rxq-head a) 0 (ax88179-rxq-tail a) 0 (ax88179-rxq-count a) 0
        (ax88179-bulkin-len a) 0 (ax88179-bulkin-pos a) 0)
  nil)

(defun ax-phy-soft-reset (a)
  "Reset internal Gigabit PHY registers (PHY ID 03h) to IEEE 802.3 defaults."
  (declare (type ax88179 a))
  (dotimes (i 32) (setf (aref (ax88179-phy-regs a) i) 0))
  (ax88179-phy-regs-reset a)
  nil)

(defun ax-srom-exec (a cmd)
  "Execute SROM read/write command written to AX_SROM_CMD (0Ah) ([LINUXAX88179])."
  (declare (type ax88179 a) (type u32 cmd))
  (let ((idx (ash (logand (ax88179-srom-addr a) #x7F) 1)))
    (declare (type u32 idx))
    (cond
      ((/= (logand cmd +ax-eep-rd+) 0)
       (setf (ax88179-srom-data-lo a) (aref (ax88179-eeprom a) idx)
             (ax88179-srom-data-hi a) (aref (ax88179-eeprom a) (1+ idx))))
      ((/= (logand cmd +ax-eep-wr+) 0)
       (setf (aref (ax88179-eeprom a) idx) (ax88179-srom-data-lo a)
             (aref (ax88179-eeprom a) (1+ idx)) (ax88179-srom-data-hi a))))
    ;; EEP_BUSY (bit 4) clears immediately on completion
    (setf (ax88179-srom-cmd a) (logand cmd (lognot +ax-eep-busy+))))
  nil)

(defun ax-plsr-value (a)
  "AX_PHYSICAL_LINK_STATUS (02h): USB bus speed bits ([LINUXAX88179], [FBSDAXGE])."
  (declare (type ax88179 a))
  (let ((sp (usb-dev-speed (ax88179-usb a))))
    (declare (type u32 sp))
    (cond ((= sp +usb-speed-super+) +ax-usb-ss+)
          ((= sp +usb-speed-high+) +ax-usb-hs+)
          ((= sp +usb-speed-full+) +ax-usb-fs+)
          (t 0))))

(defun ax-physr-value (a)
  "GMII_PHY_PHYSR (PHY reg 11h): link up, full duplex and 10/100/1000M speed ([LINUXAX88179])."
  (declare (type ax88179 a))
  (if (= (ax88179-link a) 0)
      0
      (logior +ax-physr-link+ +ax-physr-full+
              (cond ((>= (ax88179-link-speed a) 1000) +ax-physr-giga+)
                    ((>= (ax88179-link-speed a) 100) +ax-physr-100+)
                    (t 0)))))

;;; ---- Declarative MAC & PHY register banks (DEFDEVICE / DEFDEVREG) ---------------------------

;; MAC register bank: 256 byte-addressed registers ([LINUXAX88179], [FBSDAXGE], [AX88179]).
;; Undocumented registers touched by drivers fall through to :REST / :REST-WRITE (read back last written).
(defdevice ax88179-mac :size 256 :width 8 :state (ax88179 a :declared t)
  :rest (aref (ax88179-mac-regs a) off)
  :rest-write ((setf (aref (ax88179-mac-regs a) off) v)))

;; 02h: AX_PHYSICAL_LINK_STATUS / AXGE_PLSR ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac plsr #x02 :access :ro :read (ax-plsr-value a))
;; 03h: AX_GENERAL_STATUS / AXGE_GSR: bit 2 AX_SECLD = EEPROM/eFuse loaded ([LINUXAX88179])
(defdevreg ax88179-mac gsr #x03 :access :ro :read +ax-secld+)
;; 07h..0Ah: SROM/EEPROM indirect interface ([LINUXAX88179])
(defdevreg ax88179-mac srom-addr    #x07 :place (ax88179-srom-addr a))
(defdevreg ax88179-mac srom-data-lo #x08 :place (ax88179-srom-data-lo a))
(defdevreg ax88179-mac srom-data-hi #x09 :place (ax88179-srom-data-hi a))
(defdevreg ax88179-mac srom-cmd     #x0A :place (ax88179-srom-cmd a)
  :write ((ax-srom-exec a v)))
;; 0Bh..0Ch: AX_RX_CTL / AXGE_RCR (16-bit LE: PRO/AMALL/AB/AM/AP/START/DROPCRCERR/IPE) ([LINUXAX88179])
(defdevreg ax88179-mac rx-ctl-lo #x0B :place (ax88179-rx-ctl-lo a)
  :write ((when (and (logbitp 7 old) (not (logbitp 7 v))) (ax-flush-rx a))))
(defdevreg ax88179-mac rx-ctl-hi #x0C :place (ax88179-rx-ctl-hi a))
;; 10h..15h: AX_NODE_ID (6-byte MAC address) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac node-id (#x10 :count 6) :place (aref (ax88179-mac a) i))
;; 16h..1Dh: AX_MULFLTARY (64-bit multicast CRC-32 hash filter) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac mulfltary (#x16 :count 8) :place (aref (ax88179-mulfltary a) i))
;; 22h..23h: AX_MEDIUM_STATUS_MODE / AXGE_MSR (16-bit LE) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac msr-lo #x22 :place (ax88179-msr-lo a))
(defdevreg ax88179-mac msr-hi #x23 :place (ax88179-msr-hi a)
  :write ((when (and (logbitp 0 old) (not (logbitp 0 v))) (ax-flush-rx a))))
;; 24h: AX_MONITOR_MOD (WoL / monitor mode) ([LINUXAX88179])
(defdevreg ax88179-mac monitor-mod #x24 :place (ax88179-monitor-mod a))
;; 25h: AX_GPIO_CTRL ([LINUXAX88179])
(defdevreg ax88179-mac gpio-ctrl #x25 :place (ax88179-gpio-ctrl a))
;; 26h..27h: AX_PHYPWR_RSTCTL / AXGE_EPPRCR (bit 4 BZ, bit 5 IPRL) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac phypwr-lo #x26 :place (ax88179-phypwr-lo a)
  :write ((when (and (not (logbitp 5 old)) (logbitp 5 v))
            (ax-phy-soft-reset a))))
(defdevreg ax88179-mac phypwr-hi #x27 :place (ax88179-phypwr-hi a))
;; 2Eh..32h: AX_RX_BULKIN_QCTRL (5 bytes: ctrl, timer_l, timer_h, size, ifg) ([LINUXAX88179])
(defdevreg ax88179-mac rx-bulkin-qctrl (#x2E :count 5) :place (aref (ax88179-rx-bulkin-qctrl a) i))
;; 33h: AX_CLK_SELECT / AXGE_CSCR (bit 0 BCS, bit 1 ACS, bit 3 ULR) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac clk-select #x33 :place (ax88179-clk-select a))
;; 34h: AX_RXCOE_CTL / AXGE_RXCOE (IP/TCP/UDP RX checksum offload) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac rxcoe-ctl #x34 :place (ax88179-rxcoe-ctl a))
;; 35h: AX_TXCOE_CTL / AXGE_TXCOE (IP/TCP/UDP TX checksum offload) ([LINUXAX88179], [FBSDAXGE])
(defdevreg ax88179-mac txcoe-ctl #x35 :place (ax88179-txcoe-ctl a))
;; 54h..55h: AX_PAUSE_WATERLVL_LOW / HIGH ([LINUXAX88179])
(defdevreg ax88179-mac pause-wl-lo #x54 :place (ax88179-pause-wl-lo a))
(defdevreg ax88179-mac pause-wl-hi #x55 :place (ax88179-pause-wl-hi a))

(define-device-access ax88179-mac :read ax88179-mac-read :write ax88179-mac-write :reset ax88179-mac-regs-reset)

;; Internal Gigabit PHY register bank: 32 x 16-bit registers at byte offsets 0..62 (PHY ID 03h).
;; IEEE 802.3 Clause 22 standard registers + GMII_PHY_PHYSR (reg 11h, [LINUXAX88179]).
(defdevice ax88179-phy :size 64 :width 16 :state (ax88179 a :declared t)
  :rest (aref (ax88179-phy-regs a) (logand (ash off -1) 31))
  :rest-write ((setf (aref (ax88179-phy-regs a) (logand (ash off -1) 31)) v)))

(defdevreg ax88179-phy bmcr #x00 :place (ax88179-phy-bmcr a) :reset #x1140
  :write ((when (logbitp 15 v) (ax-phy-soft-reset a))
          ;; Reset (bit 15) and Restart AN (bit 9) self-clear
          (setf (ax88179-phy-bmcr a) (logand (ax88179-phy-bmcr a) (lognot #x8200)))))
(defdevreg ax88179-phy bmsr     #x02 :access :ro :read (if (/= (ax88179-link a) 0) #x796D #x7949))
(defdevreg ax88179-phy phyid1   #x04 :access :ro :read #x003B) ; ASIX OUI *(unverified exact rev)*
(defdevreg ax88179-phy phyid2   #x06 :access :ro :read #x1881) ; *(unverified exact rev)*
(defdevreg ax88179-phy anar     #x08 :place (ax88179-phy-anar a) :reset #x01E1)
(defdevreg ax88179-phy anlpar   #x0A :access :ro :read (if (/= (ax88179-link a) 0) #x45E1 0))
(defdevreg ax88179-phy aner     #x0C :access :ro :read #x0007)
(defdevreg ax88179-phy ctrl1000 #x12 :place (ax88179-phy-ctrl1000 a) :reset #x0300)
(defdevreg ax88179-phy stat1000 #x14 :access :ro
  :read (if (and (/= (ax88179-link a) 0) (>= (ax88179-link-speed a) 1000)) #x3800 0))
(defdevreg ax88179-phy estatus  #x1E :access :ro :read #x3000)
(defdevreg ax88179-phy physr    #x22 :access :ro :read (ax-physr-value a))

(define-device-access ax88179-phy :read ax88179-phy-read :write ax88179-phy-write :reset ax88179-phy-regs-reset)

;;; ---- Card lifecycle: MAC, link, speed, reset ------------------------------------------------

(defun ax88179-set-mac (a b0 b1 b2 b3 b4 b5)
  "Set 6-byte Ethernet MAC address in both NODE_ID and EEPROM/eFuse bytes 0..5."
  (declare (type ax88179 a) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (ax88179-mac a))
        (ee (ax88179-eeprom a)))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)
          (aref ee 0) (logand b0 #xFF) (aref ee 1) (logand b1 #xFF)
          (aref ee 2) (logand b2 #xFF) (aref ee 3) (logand b3 #xFF)
          (aref ee 4) (logand b4 #xFF) (aref ee 5) (logand b5 #xFF)))
  nil)

(defun ax88179-set-link (a up)
  "Update Ethernet carrier state (UP /= 0 -> link up, 0 -> down), latch interrupt status and wake EP1 IN."
  (declare (type ax88179 a) (type u32 up))
  (let ((nlink (if (/= up 0) 1 0)))
    (declare (type u32 nlink))
    (setf (ax88179-link a) nlink
          (ax88179-intr-pending a) 1)
    (ax-wake a +ax-ep-intr-in+))
  nil)

(defun ax88179-set-speed (a mbps)
  "Set negotiated Ethernet PHY link speed (10, 100 or 1000 Mbps) and notify interrupt endpoint."
  (declare (type ax88179 a) (type u32 mbps))
  (setf (ax88179-link-speed a) (cond ((>= mbps 1000) 1000) ((>= mbps 100) 100) (t 10))
        (ax88179-intr-pending a) 1)
  (ax-wake a +ax-ep-intr-in+)
  nil)

(defun ax-reset-transfers (a)
  "Clear in-flight Bulk OUT reassembly, staged Bulk IN buffer and RX FIFO."
  (declare (type ax88179 a))
  (setf (ax88179-tx-state a) 0 (ax88179-tx-pos a) 0 (ax88179-tx-frame-len a) 0
        (ax88179-tx-hdr1 a) 0 (ax88179-tx-hdr2 a) 0 (ax88179-tx-pad-pend a) 0)
  (ax-flush-rx a)
  nil)

(defun ax88179-reset (a)
  "Full adapter reset: MAC/PHY registers, EEPROM header, transfer buffers and counters (preserves MAC if set)."
  (declare (type ax88179 a))
  (let* ((m (ax88179-mac a))
         (m0 (aref m 0)) (m1 (aref m 1)) (m2 (aref m 2))
         (m3 (aref m 3)) (m4 (aref m 4)) (m5 (aref m 5)))
    (declare (type u32 m0 m1 m2 m3 m4 m5))
    (dev-reset a)
    (dotimes (i 256) (setf (aref (ax88179-mac-regs a) i) 0 (aref (ax88179-eeprom a) i) 0))
    (ax88179-mac-regs-reset a)
    (setf (ax88179-link a) 1 (ax88179-link-speed a) 1000 (ax88179-intr-pending a) 1
          (ax88179-tx-frames a) 0 (ax88179-rx-frames a) 0
          (ax88179-rx-filtered a) 0 (ax88179-tx-bad-hdr a) 0)
    (ax-phy-soft-reset a)
    (ax-reset-transfers a)
    ;; Restore MAC or assign default locally-administered MAC, and set valid EEPROM checksum ([LINUXAX88179])
    (if (and (= m0 0) (= m1 0) (= m2 0) (= m3 0) (= m4 0) (= m5 0))
        (ax88179-set-mac a #x02 #x58 #x53 #x00 #x17 #x90)
        (ax88179-set-mac a m0 m1 m2 m3 m4 m5))
    ;; Linux ax88179_check_eeprom checks (fold(eeprom[6..9]) + eeprom[10]) == 0xFF
    (setf (aref (ax88179-eeprom a) 10) #xFF))
  nil)

;;; ---- USB Descriptors: Full-Speed, High-Speed, SuperSpeed & BOS ([AX88179], [USB32]) ---------

(defmacro ax-put-bytes (d &rest bytes)
  `(progn ,@(loop for b in bytes collect `(usb-dev-put ,d ,b))))

(defun ax88179-usb-describe (a d type index)
  "Emit USB descriptors for AX88179 (VID 0B95h, PID 1790h) adapted to attached USB speed ([AX88179], [USB32])."
  (declare (type ax88179 a) (type usb-dev d) (type u32 type index))
  (ax-sync-usb a d)
  (let ((sp (usb-dev-speed d)))
    (declare (type u32 sp))
    (cond
      ;; Device Descriptor (18 bytes, [USB20] 9.6.1, [USB32] 9.6.1): VID 0B95h, PID 1790h
      ((= type +usb-desc-device+)
       (if (= sp +usb-speed-super+)
           ;; USB 3.00, bMaxPacketSize0 = 9 (2^9 = 512 bytes)
           (ax-put-bytes d 18 1 #x00 #x03 #xFF #xFF #x00 #x09
                           #x95 #x0B #x90 #x17 #x00 #x01 1 2 3 1)
           ;; USB 2.10 (allows BOS fetch), bMaxPacketSize0 = 64
           (ax-put-bytes d 18 1 #x10 #x02 #xFF #xFF #x00 #x40
                           #x95 #x0B #x90 #x17 #x00 #x01 1 2 3 1)))
      ;; Configuration Descriptor ([AX88179], [USB32] 9.6.3 & 9.6.7)
      ((= type +usb-desc-config+)
       (cond
         ;; SuperSpeed: 9 + 9 + 3*(7+6) = 57 bytes (with SS Endpoint Companion descriptors)
         ((= sp +usb-speed-super+)
          (ax-put-bytes d 9 2 57 0 1 1 0 #xA0 #x3E
                          9 4 0 0 3 #xFF #xFF #x00 0
                          7 5 #x81 3 #x08 #x00 8
                          6 #x30 0 0 #x08 #x00
                          7 5 #x82 2 #x00 #x04 0
                          6 #x30 15 0 0 0
                          7 5 #x03 2 #x00 #x04 0
                          6 #x30 15 0 0 0))
         ;; High-Speed: 9 + 9 + 3*7 = 39 bytes (Bulk MPS 512)
         ((= sp +usb-speed-high+)
          (ax-put-bytes d 9 2 39 0 1 1 0 #xA0 #xFA
                          9 4 0 0 3 #xFF #xFF #x00 0
                          7 5 #x81 3 #x08 #x00 11
                          7 5 #x82 2 #x00 #x02 0
                          7 5 #x03 2 #x00 #x02 0))
         ;; Full-Speed: 9 + 9 + 3*7 = 39 bytes (Bulk MPS 64)
         (t
          (ax-put-bytes d 9 2 39 0 1 1 0 #xA0 #xFA
                          9 4 0 0 3 #xFF #xFF #x00 0
                          7 5 #x81 3 #x08 #x00 1
                          7 5 #x82 2 #x40 #x00 0
                          7 5 #x03 2 #x40 #x00 0))))
      ;; BOS Descriptor (22 bytes, [USB32] 9.6.2): BOS (5) + USB 2.0 Ext (7) + SS Device Cap (10)
      ((= type +usb-desc-bos+)
       (ax-put-bytes d 5 #x0F 22 0 2
                       7 #x10 2 #x02 0 0 0
                       10 #x10 3 0 #x0E 0 1 #x0A #xFF #x07))
      ;; Device Qualifier (10 bytes, [USB20] 9.6.2; valid at FS/HS, stalls at SS per [USB32] 9.6.1)
      ((and (= type +usb-desc-dev-qual+) (/= sp +usb-speed-super+))
       (ax-put-bytes d 10 #x06 #x10 #x02 #xFF #xFF #x00 #x40 1 0))
      ;; Other-Speed Configuration (39 bytes, FS/HS only)
      ((and (= type +usb-desc-other-speed+) (/= sp +usb-speed-super+))
       (let ((lo (if (= sp +usb-speed-high+) #x40 #x00))
             (hi (if (= sp +usb-speed-high+) #x00 #x02)))
         (declare (type u32 lo hi))
         (ax-put-bytes d 9 #x07 39 0 1 1 0 #xA0 #xFA
                         9 4 0 0 3 #xFF #xFF #x00 0
                         7 5 #x81 3 #x08 #x00 11
                         7 5 #x82 2 lo hi 0
                         7 5 #x03 2 lo hi 0)))
      ;; String Descriptors ([USB20] 9.6.7)
      ((and (= type +usb-desc-string+) (= index 0))
       (ax-put-bytes d 4 3 #x09 #x04))
      ((and (= type +usb-desc-string+) (= index 1)) ; "ASIX Elec. Corp."
       (ax-put-bytes d 34 3
                       #x41 0 #x53 0 #x49 0 #x58 0 #x20 0 #x45 0 #x6C 0 #x65 0
                       #x63 0 #x2E 0 #x20 0 #x43 0 #x6F 0 #x72 0 #x70 0 #x2E 0))
      ((and (= type +usb-desc-string+) (= index 2)) ; "AX88179"
       (ax-put-bytes d 16 3 #x41 0 #x58 0 #x38 0 #x38 0 #x31 0 #x37 0 #x39 0))
      ((and (= type +usb-desc-string+) (= index 3)) ; "000000000001"
       (ax-put-bytes d 26 3
                       #x30 0 #x30 0 #x30 0 #x30 0 #x30 0 #x30 0
                       #x30 0 #x30 0 #x30 0 #x30 0 #x30 0 #x31 0))))
  nil)

;;; ---- Vendor Control Requests (bmRequestType C0h IN / 40h OUT, [LINUXAX88179]) ---------------

(defun ax88179-usb-asked (a d lo hi)
  "Vendor Control IN request (bmRequestType = C0h): read MAC, PHY, EEPROM or eFuse."
  (declare (type ax88179 a) (type usb-dev d) (type u32 lo hi))
  (ax-sync-usb a d)
  (let ((bm (usb-setup-bmrequesttype lo))
        (req (usb-setup-brequest lo))
        (wval (usb-setup-wvalue lo))
        (widx (usb-setup-windex hi))
        (wlen (usb-setup-wlength hi)))
    (declare (type u32 bm req wval widx wlen))
    (when (/= bm #xC0)
      (setf (usb-dev-stall d) 1)
      (return-from ax88179-usb-asked nil))
    (cond
      ;; AX_ACCESS_MAC (01h): wValue = start register, wLength = bytes to read
      ((= req +ax-cmd-access-mac+)
       (let ((cnt (min wlen 256)))
         (declare (type u32 cnt))
         (dotimes (i cnt)
           (let ((reg (+ wval i)))
             (declare (type u32 reg))
             (usb-dev-put d (if (< reg 256) (ax88179-mac-read a reg) 0))))))
      ;; AX_ACCESS_PHY (02h): wValue = PHY ID (03h), wIndex = PHY reg (0..31) -> 2 bytes LE
      ((= req +ax-cmd-access-phy+)
       (let* ((reg (logand widx #x1F))
              (val (if (= wval +ax-phy-id+) (ax88179-phy-read a (ash reg 1)) #xFFFF)))
         (declare (type u32 reg val))
         (when (>= wlen 1) (usb-dev-put d (logand val #xFF)))
         (when (>= wlen 2) (usb-dev-put d (logand (ash val -8) #xFF)))))
      ;; AX_ACCESS_EEPROM (04h) / AX_ACCESS_EFUS (05h): wValue = word offset (0..127), wLength bytes
      ((or (= req +ax-cmd-access-eeprom+) (= req +ax-cmd-access-efus+))
       (let ((base (ash wval 1))
             (cnt (min wlen 256)))
         (declare (type u32 base cnt))
         (dotimes (i cnt)
           (let ((pos (+ base i)))
             (declare (type u32 pos))
             (usb-dev-put d (if (< pos 256) (aref (ax88179-eeprom a) pos) #xFF))))))
      (t
       (setf (usb-dev-stall d) 1))))
  nil)

(defun ax88179-usb-told (a hc d lo hi addr n)
  "Vendor Control OUT request (bmRequestType = 40h): write MAC, PHY, EEPROM/eFuse or reload."
  (declare (type ax88179 a) (type usb-hc hc) (type usb-dev d) (type u32 lo hi n) (type u64 addr))
  (ax-sync-usb a d)
  (let ((bm (usb-setup-bmrequesttype lo))
        (req (usb-setup-brequest lo))
        (wval (usb-setup-wvalue lo))
        (widx (usb-setup-windex hi)))
    (declare (type u32 bm req wval widx))
    (when (/= bm #x40)
      (setf (usb-dev-stall d) 1)
      (return-from ax88179-usb-told nil))
    (cond
      ;; AX_ACCESS_MAC (01h): write N bytes starting at MAC register wValue
      ((= req +ax-cmd-access-mac+)
       (let ((cnt (min n 256)))
         (declare (type u32 cnt))
         (dotimes (i cnt)
           (let ((reg (+ wval i))
                 (b (usb-hc-rd8 hc (+ addr i))))
             (declare (type u32 reg b))
             (when (< reg 256)
               (ax88179-mac-write a reg b))))))
      ;; AX_ACCESS_PHY (02h): write 16-bit LE value to PHY ID 03h, register wIndex
      ((= req +ax-cmd-access-phy+)
       (when (and (= wval +ax-phy-id+) (>= n 2))
         (let* ((reg (logand widx #x1F))
                (v (logior (usb-hc-rd8 hc addr) (ash (usb-hc-rd8 hc (+ addr 1)) 8))))
           (declare (type u32 reg v))
           (ax88179-phy-write a (ash reg 1) v))))
      ;; AX_ACCESS_EEPROM (04h) / AX_ACCESS_EFUS (05h): write bytes at word offset wValue
      ((or (= req +ax-cmd-access-eeprom+) (= req +ax-cmd-access-efus+))
       (let ((base (ash wval 1))
             (cnt (min n 256)))
         (declare (type u32 base cnt))
         (dotimes (i cnt)
           (let ((pos (+ base i))
                 (b (usb-hc-rd8 hc (+ addr i))))
             (declare (type u32 pos b))
             (when (< pos 256)
               (setf (aref (ax88179-eeprom a) pos) b))))))
      ;; AX_RELOAD_EEPROM_EFUSE (06h): reload NODE_ID from EEPROM bytes 0..5
      ((= req +ax-cmd-reload-eeprom+)
       (dotimes (i 6)
         (setf (aref (ax88179-mac a) i) (aref (ax88179-eeprom a) i))))
      (t
       (setf (usb-dev-stall d) 1))))
  nil)

(defun ax88179-usb-reset (a d)
  "USB attach, port reset or detach callback: sync port/speed, reset transfer state, latch interrupt."
  (declare (type ax88179 a) (type usb-dev d))
  (ax-sync-usb a d)
  (ax-reset-transfers a)
  (when (/= (usb-dev-kind d) 0)
    (setf (ax88179-intr-pending a) 1))
  nil)

;;; ---- Checksum Offload Engine using lib:inet-csum-* ([AX88179], [LINUXAX88179]) --------------

(defun ax-tx-apply-csum (a len)
  "Compute and insert IPv4 header / TCP / UDP checksums in TX-BUF[0..LEN) per AX_TXCOE_CTL."
  (declare (type ax88179 a) (type u32 len))
  (let ((coe (ax88179-txcoe-ctl a))
        (buf (ax88179-tx-buf a)))
    (declare (type u32 coe))
    (when (= (logand coe (logior +ax-coe-ip+ +ax-coe-tcp+ +ax-coe-udp+)) 0)
      (return-from ax-tx-apply-csum nil))
    (let ((eh (vnet-eth-hdr-len buf len))
          (etype (vnet-eth-type buf len)))
      (declare (type u32 eh etype))
      (when (or (= eh 0) (/= etype +eth-ipv4+) (< len (+ eh 20)))
        (return-from ax-tx-apply-csum nil))
      (let* ((ver (ash (aref buf eh) -4))
             (ihl (* (logand (aref buf eh) #x0F) 4))
             (tot (nbuf-be16 buf (+ eh 2)))
             (frag (logand (nbuf-be16 buf (+ eh 6)) #x3FFF))
             (proto (aref buf (+ eh 9)))
             (src-ip (nbuf-be32 buf (+ eh 12)))
             (dst-ip (nbuf-be32 buf (+ eh 16))))
        (declare (type u32 ver ihl tot frag proto src-ip dst-ip))
        (when (or (/= ver 4) (< ihl 20) (< tot ihl) (> (+ eh tot) len))
          (return-from ax-tx-apply-csum nil))
        ;; IPv4 header checksum
        (when (/= (logand coe +ax-coe-ip+) 0)
          (nbuf-put-be16 buf (+ eh 10) 0)
          (nbuf-put-be16 buf (+ eh 10) (inet-csum-add buf eh (+ eh ihl))))
        ;; L4 TCP/UDP checksum (non-fragmented IPv4 only)
        (when (= frag 0)
          (let ((l4 (+ eh ihl))
                (l4len (- tot ihl)))
            (declare (type u32 l4 l4len))
            (cond
              ((and (= proto +ip-proto-tcp+) (/= (logand coe +ax-coe-tcp+) 0) (>= l4len 20))
               (nbuf-put-be16 buf (+ l4 16) 0)
               (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-tcp+ l4len)))
                 (declare (type u32 psum))
                 (nbuf-put-be16 buf (+ l4 16) (inet-csum-fold (inet-csum-sum psum buf l4 (+ l4 l4len))))))
              ((and (= proto +ip-proto-udp+) (/= (logand coe +ax-coe-udp+) 0) (>= l4len 8))
               (nbuf-put-be16 buf (+ l4 6) 0)
               (let* ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-udp+ l4len))
                      (cs (inet-csum-fold (inet-csum-sum psum buf l4 (+ l4 l4len)))))
                 (declare (type u32 psum cs))
                 (nbuf-put-be16 buf (+ l4 6) (if (= cs 0) #xFFFF cs))))))))))
  nil)

(defmacro ax-be16 (buf off)
  `(logior (ash (aref ,buf ,off) 8) (aref ,buf (+ ,off 1))))

(defmacro ax-be32 (buf off)
  `(logior (ash (aref ,buf ,off) 24) (ash (aref ,buf (+ ,off 1)) 16)
           (ash (aref ,buf (+ ,off 2)) 8) (aref ,buf (+ ,off 3))))

(defun ax-rx-check-csum (a buf base len)
  "Inspect RX frame at BUF[BASE..BASE+LEN) and return AX_RXHDR L4 type and L3/L4 checksum error bits."
  (declare (type ax88179 a) (type (simple-array u8 (#.+ax-rxq-bytes+)) buf) (type u32 base len))
  (let ((flags 0)
        (coe (ax88179-rxcoe-ctl a)))
    (declare (type u32 flags coe))
    (when (< len 14) (return-from ax-rx-check-csum 0))
    (let* ((et0 (ax-be16 buf (+ base 12)))
           (eh (cond ((/= et0 +eth-vlan+) 14)
                     ((>= len 18) 18)
                     (t 0)))
           (etype (if (= eh 0) 0 (ax-be16 buf (+ base (- eh 2))))))
      (declare (type u32 et0 eh etype))
      (when (or (= eh 0) (/= etype +eth-ipv4+) (< len (+ eh 20)))
        (return-from ax-rx-check-csum 0))
      (let* ((ip (+ base eh))
             (ver (ash (aref buf ip) -4))
             (ihl (* (logand (aref buf ip) #x0F) 4))
             (tot (ax-be16 buf (+ ip 2)))
             (frag (logand (ax-be16 buf (+ ip 6)) #x3FFF))
             (proto (aref buf (+ ip 9)))
             (src-ip (ax-be32 buf (+ ip 12)))
             (dst-ip (ax-be32 buf (+ ip 16))))
        (declare (type u32 ip ver ihl tot frag proto src-ip dst-ip))
        (when (or (/= ver 4) (< ihl 20) (< tot ihl) (> (+ eh tot) len))
          (return-from ax-rx-check-csum 0))
        (when (and (/= (logand coe +ax-coe-ip+) 0)
                   (/= (inet-csum-add buf ip (+ ip ihl)) 0))
          (setq flags (logior flags +ax-rxhdr-l3csum-err+)))
        (when (= frag 0)
          (let ((l4 (+ ip ihl))
                (l4len (- tot ihl)))
            (declare (type u32 l4 l4len))
            (cond
              ((and (= proto +ip-proto-tcp+) (>= l4len 20))
               (setq flags (logior flags +ax-rxhdr-l4-type-tcp+))
               (when (/= (logand coe +ax-coe-tcp+) 0)
                 (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-tcp+ l4len)))
                   (declare (type u32 psum))
                   (when (/= (inet-csum-fold (inet-csum-sum psum buf l4 (+ l4 l4len))) 0)
                     (setq flags (logior flags +ax-rxhdr-l4csum-err+))))))
              ((and (= proto +ip-proto-udp+) (>= l4len 8))
               (setq flags (logior flags +ax-rxhdr-l4-type-udp+))
               (let ((ucsum (ax-be16 buf (+ l4 6))))
                 (declare (type u32 ucsum))
                 (when (and (/= (logand coe +ax-coe-udp+) 0) (/= ucsum 0))
                   (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-udp+ l4len)))
                     (declare (type u32 psum))
                     (when (/= (inet-csum-fold (inet-csum-sum psum buf l4 (+ l4 l4len))) 0)
                       (setq flags (logior flags +ax-rxhdr-l4csum-err+))))))))))))
    flags))

;;; ---- Receive filter & network-side AX88179-RECEIVE ([LINUXAX88179], [FBSDAXGE]) -------------

(defun ax-rx-accept-p (a buf len)
  "Evaluate AX_RX_CTL (PRO, AMALL, AB, AM + MULFLTARY CRC-32 hash, AP + NODE_ID) on BUF[0..LEN)."
  (declare (type ax88179 a) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (< len 6) (return-from ax-rx-accept-p nil))
  (let ((rctl (ax88179-rx-ctl-lo a)))
    (declare (type u32 rctl))
    ;; Promiscuous mode accepts everything
    (when (/= (logand rctl +ax-rx-ctl-pro+) 0)
      (return-from ax-rx-accept-p t))
    (let ((bcast (and (= (aref buf 0) #xFF) (= (aref buf 1) #xFF) (= (aref buf 2) #xFF)
                      (= (aref buf 3) #xFF) (= (aref buf 4) #xFF) (= (aref buf 5) #xFF)))
          (mcast (logbitp 0 (aref buf 0))))
      (cond
        (bcast (/= (logand rctl +ax-rx-ctl-ab+) 0))
        (mcast
         (cond ((/= (logand rctl +ax-rx-ctl-amall+) 0) t)
               ((/= (logand rctl +ax-rx-ctl-am+) 0)
                ;; Top 6 bits of MSB-first ether_crc(6, dst) = bitrev(6, bottom 6 bits of crc32_le)
                (let* ((h (bitrev 6 (logand (crc32-bytes-array #xFFFFFFFF buf 0 6) #x3F)))
                       (byte-idx (ash h -3))
                       (bit-idx (logand h 7)))
                  (declare (type u32 h byte-idx bit-idx))
                  (logbitp bit-idx (aref (ax88179-mulfltary a) byte-idx))))
               (t nil)))
        (t
         ;; Unicast: accept if destination matches NODE_ID and AP (bit 5) is set
         (let ((m (ax88179-mac a)))
           (and (/= (logand rctl +ax-rx-ctl-ap+) 0)
                (= (aref buf 0) (aref m 0)) (= (aref buf 1) (aref m 1))
                (= (aref buf 2) (aref m 2)) (= (aref buf 3) (aref m 3))
                (= (aref buf 4) (aref m 4)) (= (aref buf 5) (aref m 5)))))))))

(defun ax88179-receive (a buf len)
  "Accept inbound Ethernet frame BUF[0..LEN) from VNet -> 1 taken/dropped, 0 internal RX FIFO full."
  (declare (type ax88179 a) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (< len +vnet-frame-min+) (> len +vnet-frame-max+))
    (return-from ax88179-receive 1))
  ;; Drop when link down or MAC RX disabled (AX_RX_CTL.START or AX_MEDIUM_RECEIVE_EN clear)
  (when (or (= (ax88179-link a) 0)
            (= (logand (ax88179-rx-ctl-lo a) +ax-rx-ctl-start+) 0)
            (not (logbitp 0 (ax88179-msr-hi a))))
    (return-from ax88179-receive 1))
  (unless (ax-rx-accept-p a buf len)
    (setf (ax88179-rx-filtered a) (+ (ax88179-rx-filtered a) 1))
    (return-from ax88179-receive 1))
  ;; Backpressure to VNet RX queue if internal RX FIFO is full
  (when (>= (ax88179-rxq-count a) +ax-rxq-slots+)
    (return-from ax88179-receive 0))
  (let* ((tail (ax88179-rxq-tail a))
         (base (ash tail 11))
         (data (ax88179-rxq-data a)))
    (declare (type u32 tail base))
    (dotimes (i len)
      (setf (aref data (+ base i)) (aref buf i)))
    (setf (aref (ax88179-rxq-len a) tail) len
          (ax88179-rxq-tail a) (logand (+ tail 1) +ax-rxq-mask+)
          (ax88179-rxq-count a) (+ (ax88179-rxq-count a) 1)
          (ax88179-rx-frames a) (+ (ax88179-rx-frames a) 1)))
  (ax-wake a +ax-ep-bulk-in+)
  1)

;;; ---- Bulk IN multi-frame assembly & USB IN callback ([LINUXAX88179], [FBSDAXGE]) ------------

(defun ax-bulkin-put32 (buf off v)
  (declare (type (simple-array u8 (#.+ax-bulkin-max+)) buf) (type u32 off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)
        (aref buf (+ off 2)) (logand (ash v -16) #xFF)
        (aref buf (+ off 3)) (logand (ash v -24) #xFF))
  nil)

(defun ax-bulkin-pack (a)
  "Pack as many queued RX frames as fit into BULKIN-BUF with per-packet headers and 4-byte footer at end.
   Returns assembled transfer length (0 if RX FIFO is empty)."
  (declare (type ax88179 a))
  (when (= (ax88179-rxq-count a) 0) (return-from ax-bulkin-pack 0))
  (let* ((qsize (aref (ax88179-rx-bulkin-qctrl a) 3))
         (cap (if (= qsize 0) +ax-bulkin-max+ (min +ax-bulkin-max+ (max 2048 (* qsize 1024)))))
         (ipe (if (logbitp 1 (ax88179-rx-ctl-hi a)) 2 0)) ; AX_RX_CTL_IPE (0200h): 2-byte IP alignment prefix
         (out (ax88179-bulkin-buf a))
         (hdrs (ax88179-bulkin-hdrs a))
         (rxdata (ax88179-rxq-data a))
         (pos 0)
         (cnt 0))
    (declare (type u32 qsize cap ipe pos cnt))
    (loop while (and (> (ax88179-rxq-count a) 0) (< cnt +ax-rxq-slots+)) do
      (let* ((head (ax88179-rxq-head a))
             (flen (aref (ax88179-rxq-len a) head))
             (wlen (+ flen ipe))
             ;; Align each frame to an 8-byte boundary (proved equal to 8*ceil(wlen/8))
             (aligned (logand (+ wlen 7) #xFFF8))
             ;; Reserve space for (cnt+1) 4-byte packet headers + 4-byte footer
             (need (+ pos aligned (* 4 (1+ cnt)) 4)))
        (declare (type u32 head flen wlen aligned need))
        (when (> need cap) (return))
        (let ((base (ash head 11)))
          (declare (type u32 base))
          (when (= ipe 2)
            (setf (aref out pos) 0 (aref out (1+ pos)) 0))
          (dotimes (i flen)
            (setf (aref out (+ pos ipe i)) (aref rxdata (+ base i))))
          (loop for p from wlen below aligned do
            (setf (aref out (+ pos p)) 0))
          (let ((cflg (ax-rx-check-csum a rxdata base flen)))
            (declare (type u32 cflg))
            (setf (aref hdrs cnt) (logior (ash (logand wlen #x1FFF) 16) cflg)))
          (setq pos (+ pos aligned)
                cnt (1+ cnt))
          (setf (ax88179-rxq-head a) (logand (+ head 1) +ax-rxq-mask+)
                (ax88179-rxq-count a) (- (ax88179-rxq-count a) 1)))))
    (when (= cnt 0) (return-from ax-bulkin-pack 0))
    ;; Append per-packet 32-bit headers at HDR_OFF = POS, followed by 4-byte footer (hdr_off<<16 | pkt_cnt)
    (let ((hdr-off pos))
      (declare (type u32 hdr-off))
      (dotimes (k cnt)
        (ax-bulkin-put32 out pos (aref hdrs k))
        (setq pos (+ pos 4)))
      (ax-bulkin-put32 out pos (logior (ash hdr-off 16) cnt))
      (setq pos (+ pos 4)))
    (setf (ax88179-bulkin-len a) pos
          (ax88179-bulkin-pos a) 0)
    pos))

(defun ax88179-usb-in (a hc d ep addr max)
  "USB IN callback for Interrupt EP1 (81h) and Bulk EP2 (82h).
   ORs +USB-END+ when a transfer finishes at the exact TRB boundary so chained host TDs end cleanly."
  (declare (type ax88179 a) (type usb-hc hc) (type usb-dev d) (type u32 ep max) (type u64 addr))
  (ax-sync-usb a d)
  (cond
    ;; EP1 IN (81h): 8-byte Interrupt status packet (intdata1 bit 16 = AX_INT_PPLS_LINK)
    ((= ep 1)
     (if (= (ax88179-intr-pending a) 0)
         +usb-nak+
         (let ((got (min max 8))
               (b2 (if (/= (ax88179-link a) 0) 1 0)))
           (declare (type u32 got b2))
           (dotimes (i got)
             (usb-hc-wr8 hc (+ addr i) (if (= i 2) b2 0)))
           (setf (ax88179-intr-pending a) 0)
           (logior got +usb-end+))))
    ;; EP2 IN (82h): Aggregated Bulk IN Ethernet frames
    ((= ep 2)
     (when (>= (ax88179-bulkin-pos a) (ax88179-bulkin-len a))
       (ax-bulkin-pack a))
     (let ((rem (- (ax88179-bulkin-len a) (ax88179-bulkin-pos a))))
       (declare (type u32 rem))
       (if (= rem 0)
           +usb-nak+
           (let ((got (min max rem))
                 (pos (ax88179-bulkin-pos a))
                 (out (ax88179-bulkin-buf a)))
             (declare (type u32 got pos))
             (dotimes (i got)
               (usb-hc-wr8 hc (+ addr i) (aref out (+ pos i))))
             (setq pos (+ pos got))
             (setf (ax88179-bulkin-pos a) pos)
             (if (>= pos (ax88179-bulkin-len a))
                 (progn
                   (setf (ax88179-bulkin-pos a) 0 (ax88179-bulkin-len a) 0)
                   (logior got +usb-end+))
                 got)))))
    (t +usb-stall+)))

;;; ---- Bulk OUT TX reassembly & USB OUT callback ([LINUXAX88179], [FBSDAXGE]) -----------------

(defun ax-tx-abort (a)
  "Discard malformed/truncated Bulk OUT frame and record TX-BAD-HDR."
  (declare (type ax88179 a))
  (setf (ax88179-tx-state a) 0 (ax88179-tx-pos a) 0 (ax88179-tx-frame-len a) 0
        (ax88179-tx-pad-pend a) 0
        (ax88179-tx-bad-hdr a) (+ (ax88179-tx-bad-hdr a) 1))
  nil)

(defun ax88179-usb-out (a hc d ep addr n)
  "USB OUT callback for Bulk EP3 (03h). Reassembles 8-byte TX header + frame across chained TRBs,
   handles 0-byte ZLPs and bit-31 (0x80008000) MPS-multiple padding bytes, validates all lengths
   against 14..1522, applies TX checksum offload if enabled, and emits frames strictly through
   AX88179-TX-HOOK (port ring, never host sockets)."
  (declare (type ax88179 a) (type usb-hc hc) (type usb-dev d) (type u32 ep n) (type u64 addr))
  (ax-sync-usb a d)
  (when (/= ep 3) (return-from ax88179-usb-out +usb-stall+))
  ;; 0-byte ZLP TRB: clean terminator at frame boundary (or after padded frame); abort if mid-frame
  (when (= n 0)
    (setf (ax88179-tx-pad-pend a) 0)
    (unless (and (= (ax88179-tx-state a) 0) (= (ax88179-tx-pos a) 0))
      (ax-tx-abort a))
    (return-from ax88179-usb-out 1))
  ;; Trailing 1..7B padding TRB (e.g. Linux usbnet scatter-gather padding_pkt) after bit-31 padded frame
  (when (= (ax88179-tx-pad-pend a) 1)
    (setf (ax88179-tx-pad-pend a) 0)
    (when (< n 8)
      (return-from ax88179-usb-out 1)))
  (let ((i 0)
        (hdr (ax88179-tx-hdr a))
        (tbuf (ax88179-tx-buf a)))
    (declare (type u32 i))
    (loop while (< i n) do
      (if (= (ax88179-tx-state a) 0)
          ;; State 0: collect 8-byte little-endian TX header (tx_hdr1, tx_hdr2)
          (let* ((pos (ax88179-tx-pos a))
                 (take (min (- 8 pos) (- n i))))
            (declare (type u32 pos take))
            (dotimes (k take)
              (setf (aref hdr (+ pos k)) (usb-hc-rd8 hc (+ addr i k))))
            (setq i (+ i take) pos (+ pos take))
            (setf (ax88179-tx-pos a) pos)
            (when (= pos 8)
              (let* ((h1 (logior (aref hdr 0) (ash (aref hdr 1) 8)
                                 (ash (aref hdr 2) 16) (ash (aref hdr 3) 24)))
                     (h2 (logior (aref hdr 4) (ash (aref hdr 5) 8)
                                 (ash (aref hdr 6) 16) (ash (aref hdr 7) 24)))
                     (flen (logand h1 #x3FFF))
                     (mss (logand h2 #x7FFF)))
                (declare (type u32 h1 h2 flen mss))
                ;; Untrusted guest header: reject lengths outside 14..1522 or unsupported TSO MSS /= 0
                (if (or (< flen +vnet-frame-min+) (> flen +vnet-frame-max+) (/= mss 0))
                    (progn
                      (ax-tx-abort a)
                      (return-from ax88179-usb-out 1))
                    (setf (ax88179-tx-hdr1 a) h1
                          (ax88179-tx-hdr2 a) h2
                          (ax88179-tx-frame-len a) flen
                          (ax88179-tx-state a) 1
                          (ax88179-tx-pos a) 0)))))
          ;; State 1: collect TX-FRAME-LEN Ethernet payload bytes into TX-BUF[0..flen)
          (let* ((pos (ax88179-tx-pos a))
                 (flen (ax88179-tx-frame-len a))
                 (take (min (- flen pos) (- n i))))
            (declare (type u32 pos flen take))
            (dotimes (k take)
              (setf (aref tbuf (+ pos k)) (usb-hc-rd8 hc (+ addr i k))))
            (setq i (+ i take) pos (+ pos take))
            (setf (ax88179-tx-pos a) pos)
            (when (= pos flen)
              ;; Apply TX checksum offload unless disabled for this frame (DICF bit 29 of tx_hdr1)
              (when (and (= (logand (ax88179-tx-hdr1 a) +ax-txhdr-dicf+) 0)
                         (/= (ax88179-txcoe-ctl a) 0))
                (ax-tx-apply-csum a flen))
              (setf (ax88179-tx-frames a) (+ (ax88179-tx-frames a) 1)
                    (ax88179-tx-state a) 0
                    (ax88179-tx-pos a) 0
                    (ax88179-tx-frame-len a) 0)
              ;; If tx_hdr2 bit 31 (0x80008000) enabled MPS-multiple padding, absorb trailing 1..7B pad
              (when (/= (logand (ax88179-tx-hdr2 a) +ax-txhdr-pad+) 0)
                (cond ((= i n) (setf (ax88179-tx-pad-pend a) 1))
                      ((< (- n i) 8) (setq i n))))
              ;; Enqueue into port TX ring (O(1), syscall-free; never calls host sockets here)
              (ax88179-tx-hook a flen))))))
  1)

;;; ---- Declarative USB device registration (stateful, bound via (ax88179 :of EXPR)) ------------

(defusb-device ax88179
  :state ax88179
  :describe ax88179-usb-describe
  :asked ax88179-usb-asked
  :told ax88179-usb-told
  :in ax88179-usb-in
  :out ax88179-usb-out
  :reset ax88179-usb-reset)
