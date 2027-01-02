;;;; ax88179.lisp - end-to-end guest driver tests for ASIX AX88179 USB 3.0 Gigabit Ethernet adapter
;;;;                over xHCI, loopnet, and a closed VNet (High-Speed, SuperSpeed, Full-Speed,
;;;;                Linux probe-to-link-up, ARP, DHCP without DNS, ICMP ping, bidirectional forwarded
;;;;                TCP with multi-frame Bulk IN aggregation, checksum offload, RX filter, outside
;;;;                refusal with 0 host sockets, hostile headers, and save-state fields).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.ax88179
  (:use :cl :core :lib :dev :dev.usb.core :dev.usb.xhci :dev.net.ax88179))

(in-package :test.ax88179)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;;; ---- Machine wiring: xHCI + AX88179 + closed VNet + DEFNET-PORT -----------------------------

(declaim (type xhci *xhci*) (type ax88179 *lan*))
(defparameter *xhci* (make-xhci))
(defparameter *lan* (make-ax88179))

;; Closed-by-default VNet: no outbound allow rules, lease 10.0.2.15, gateway 10.0.2.2, NO DNS!
(defvnet ax-closed-net
  (card :mac (#x02 #x58 #x53 #x00 #x17 #x90))
  (allow)
  (stack :net (10 0 2 0 24) :gateway 2 :lease 15 :dns nil)
  (uplink))

;; Bind AX88179 as the ninth card of DEFINE-NET-CARD to the closed VNet
(defnet-port usblan :card ax88179 :of *lan* :vnet ax-closed-net)

;; Bind AX88179 declaratively as a stateful USB device (no singleton inside ax88179.lisp)
(define-usb-devices (ax88179 :of *lan*))

;; Machine-level endpoint wake hook (AX88179 calls USB-DEV-WAKE and never names xHCI)
(defun dev.usb.core:usb-dev-wake (d ep)
  (declare (type usb-dev d) (type u32 ep))
  (xhci-wake *xhci* (usb-dev-port d) ep)
  nil)

;;; ---- xHCI guest RAM layout & ring helpers ---------------------------------------------------

(defconstant +mem+        #x400000)
(defconstant +dcbaa+      #x00000)  ; 2 KiB
(defconstant +cmd-ring+   #x01000)  ; 4 KiB (256 TRBs)
(defconstant +erst+       #x02000)  ; 64 B
(defconstant +ev-ring+    #x03000)  ; 4 KiB (256 TRBs)
(defconstant +dev-ctx+    #x04000)  ; 2 KiB
(defconstant +in-ctx+     #x05000)  ; 2 KiB
(defconstant +ep0-ring+   #x06000)  ; 4 KiB (256 TRBs)
(defconstant +ep1-ring+   #x07000)  ; 4 KiB (256 TRBs, EP1 IN Interrupt #x81, DCI 3)
(defconstant +ep2-ring+   #x08000)  ; 4 KiB (256 TRBs, EP2 IN Bulk #x82, DCI 5)
(defconstant +ep3-ring+   #x09000)  ; 4 KiB (256 TRBs, EP3 OUT Bulk #x03, DCI 6)
(defconstant +ctrl-buf+   #x10000)  ; 4 KiB EP0 DMA buffer
(defconstant +intr-buf+   #x12000)  ; 256 B EP1 IN DMA buffer
(defconstant +rx-buf+     #x20000)  ; 32 KiB EP2 IN Bulk DMA buffer
(defconstant +tx-buf+     #x30000)  ; 32 KiB EP3 OUT Bulk DMA buffer
(defconstant +mem-size+   #x80000)

(defparameter *cmd-idx* 0)
(defparameter *ev-idx* 0)
(defparameter *ev-ccs* 1)
(defparameter *ep0-idx* 0)
(defparameter *ep1-idx* 0)
(defparameter *ep2-idx* 0)
(defparameter *ep3-idx* 0)
(defparameter *slot* 0)
(defparameter *port* 1)
(defparameter *mps* 512)            ; active Bulk MPS (64 FS / 512 HS / 1024 SS)

(defun r32 (off) (xhci-read *xhci* off))
(defun w32 (off v) (xhci-write *xhci* off v #xFFFFFFFF))
(defun m8 (a) (mem-read 8 (+ +mem+ a) :le))
(defun m16 (a) (mem-read 16 (+ +mem+ a) :le))
(defun m32 (a) (mem-read 32 (+ +mem+ a) :le))
(defun p8 (a v) (mem-write 8 (+ +mem+ a) v :le))
(defun p32 (a v) (mem-write 32 (+ +mem+ a) v :le))
(defun put32 (a &rest words) (loop for w in words for k from a by 4 do (p32 k w)))
(defun zero-mem (a words) (dotimes (k words) (p32 (+ a (* 4 k)) 0)))

(defun tick-xhci ()
  (xhci-advance *xhci* (xhci-to-event *xhci*)))

(defun init-xhci-and-attach (speed)
  "Reset xHCI, AX88179, VNet, loopnet and attach AX88179 on a matching USB3/USB2 root port at SPEED."
  (zero-mem 0 (ash +mem-size+ -2))
  (setq *cmd-idx* 0 *ev-idx* 0 *ev-ccs* 1
        *ep0-idx* 0 *ep1-idx* 0 *ep2-idx* 0 *ep3-idx* 0
        *slot* 0
        *port* (if (= speed +usb-speed-super+) 1 3)
        *mps* (cond ((= speed +usb-speed-super+) 1024)
                    ((= speed +usb-speed-high+) 512)
                    (t 64)))
  (loopnet-reset)
  (net-reset)
  (setq *net-mode* +net-mode-loop+)
  (vnet-stack-clear-forwards *ax-closed-net-stack*)
  (xhci-set-ports *xhci* 2 2)       ; ports 1-2 USB3, ports 3-4 USB2
  (xhci-set-memory *xhci* +mem+ #x7FFFF +mem-size+)
  (xhci-detach *xhci* 1) (xhci-detach *xhci* 3)
  (xhci-reset *xhci*)
  (ax88179-reset *lan*)
  (usblan-reset)
  ;; Program xHCI operational/runtime rings (CAPLENGTH=40h, RTSOFF=1000h, DBOFF=2000h)
  (w32 #x78 8)                      ; CONFIG.MaxSlotsEn = 8
  (w32 #x70 +dcbaa+)                ; DCBAAP
  (w32 #x74 0)
  (w32 #x58 (logior +cmd-ring+ 1))  ; CRCR (RCS=1)
  (w32 #x5C 0)
  (put32 +erst+ +ev-ring+ 0 256 0)
  (w32 #x1028 1)                    ; ERSTSZ = 1
  (w32 #x1030 +erst+)               ; ERSTBA
  (w32 #x1034 0)
  (w32 #x1038 +ev-ring+)            ; ERDP
  (w32 #x103C 0)
  (w32 #x1020 2)                    ; IMAN.IE = 1
  (w32 #x1024 0)                    ; IMOD = 0
  (w32 #x40 #xD)                    ; USBCMD = RUN | INTE | HSEE
  ;; Attach AX88179 on *port* at SPEED and reset port
  (xhci-attach *xhci* *port* speed (usb-device-id ax88179))
  (w32 (+ #x440 (* (1- *port*) #x10)) #x00000010) ; PORTSC.PR = 1 (port reset -> PED=1)
  ;; Drain Port Status Change events
  (loop (unless (pop-ev-maybe) (return))))

(defun pop-ev-maybe ()
  "Pop next xHCI Event TRB if cycle matches *ev-ccs*; return (type cc rem slot ep) or NIL."
  (let* ((a (+ +ev-ring+ (* *ev-idx* 16)))
         (dw3 (m32 (+ a 12))))
    (when (/= (logand dw3 1) *ev-ccs*)
      (return-from pop-ev-maybe nil))
    (let ((type (logand (ash dw3 -10) #x3F))
          (slot (logand (ash dw3 -24) #xFF))
          (ep   (logand (ash dw3 -16) #x1F))
          (dw2  (m32 (+ a 8))))
      (let ((cc  (logand (ash dw2 -24) #xFF))
            (rem (logand dw2 #xFFFFFF)))
        (setq *ev-idx* (1+ *ev-idx*))
        (when (= *ev-idx* 256)
          (setq *ev-idx* 0 *ev-ccs* (logxor *ev-ccs* 1)))
        (w32 #x1038 (logior (+ +ev-ring+ (* *ev-idx* 16)) 8)) ; advance ERDP + clear EHB
        (w32 #x103C 0)
        (w32 #x1020 3)
        (list type cc rem slot ep)))))

(defun pop-ev ()
  (or (pop-ev-maybe)
      (error "pop-ev: no event ready at index ~D" *ev-idx*)))

(defun run-cmd (d0 d1 d2 d3)
  (let ((a (+ +cmd-ring+ (* *cmd-idx* 16))))
    (put32 a d0 d1 d2 (logior d3 1))
    (setq *cmd-idx* (1+ *cmd-idx*))
    (w32 #x2000 0)                  ; Host Controller Doorbell 0
    (tick-xhci)
    (pop-ev)))

(defun ep-push (ring-base idx-var d0 d1 d2 d3)
  (let* ((idx (symbol-value idx-var))
         (a (+ ring-base (* idx 16))))
    (put32 a d0 d1 d2 (logior d3 1))
    (set idx-var (1+ idx))
    a))

(defun ring-db (dci)
  (w32 (+ #x2000 (* *slot* 4)) dci))

(defun ctrl-xfer (bm req wval widx wlen &optional out-bytes)
  "Execute USB Control transfer on EP0 (DCI 1). Returns (cc rem) where rem is unread Data Stage bytes."
  (let* ((setup-lo (logior (logand bm #xFF)
                           (ash (logand req #xFF) 8)
                           (ash (logand wval #xFFFF) 16)))
         (setup-hi (logior (logand widx #xFFFF)
                           (ash (logand wlen #xFFFF) 16)))
         (in-p (logbitp 7 bm))
         (trt (cond ((= wlen 0) 0) (in-p 3) (t 2))))
    ;; Stage 1: Setup Stage TRB (type 2, IDT=1)
    (ep-push +ep0-ring+ '*ep0-idx*
             setup-lo setup-hi 8 (logior (ash 2 10) (ash trt 16) #x40))
    ;; Stage 2: optional Data Stage TRB (type 3; ISP=1 on IN so short transfers report residual)
    (when (> wlen 0)
      (when (and (not in-p) out-bytes)
        (loop for b in out-bytes for k from 0 do (p8 (+ +ctrl-buf+ k) b)))
      (ep-push +ep0-ring+ '*ep0-idx*
               +ctrl-buf+ 0 wlen
               (logior (ash 3 10) (if in-p #x10004 0))))
    ;; Stage 3: Status Stage TRB (type 4, IOC=1)
    (let ((st-dir (if (or (= wlen 0) (not in-p)) #x10000 0)))
      (ep-push +ep0-ring+ '*ep0-idx*
               0 0 0 (logior (ash 4 10) st-dir #x20)))
    (ring-db 1)
    (tick-xhci)
    (let ((ev1 (pop-ev)))
      (cond
        ((= (second ev1) 13)
         ;; Short Packet on Data Stage (cc=13, rem=unread); Status Stage event follows (cc=1)
         (let ((ev2 (pop-ev)))
           (list (second ev2) (third ev1))))
        ((= (second ev1) 6)
         ;; EP0 halted on Stall: issue Reset Endpoint (cmd 14) + Set TR Dequeue Pointer (cmd 16)
         (run-cmd 0 0 0 (logior (ash 14 10) (ash 1 16) (ash *slot* 24)))
         (run-cmd (logior (+ +ep0-ring+ (* *ep0-idx* 16)) 1) 0 0
                  (logior (ash 16 10) (ash 1 16) (ash *slot* 24)))
         (list 6 (third ev1)))
        (t
         (list (second ev1) (third ev1)))))))

(defun ax-read-cmd (cmd wval widx wlen)
  "Vendor Control IN (bmRequestType = C0h) to AX88179; returns byte list on success."
  (let ((r (ctrl-xfer #xC0 cmd wval widx wlen)))
    (check (format nil "vendor IN cmd=~2,'0Xh wval=~4,'0Xh" cmd wval) (first r) 1)
    (let ((got (- wlen (second r))))
      (loop for k below got collect (m8 (+ +ctrl-buf+ k))))))

(defun ax-write-cmd (cmd wval widx bytes)
  "Vendor Control OUT (bmRequestType = 40h) to AX88179."
  (let ((r (ctrl-xfer #x40 cmd wval widx (length bytes) bytes)))
    (check (format nil "vendor OUT cmd=~2,'0Xh wval=~4,'0Xh" cmd wval) (first r) 1)))

(defun ax-read-u8 (reg) (first (ax-read-cmd +ax-cmd-access-mac+ reg 0 1)))
(defun ax-read-u16 (reg)
  (let ((bs (ax-read-cmd +ax-cmd-access-mac+ reg 0 2)))
    (logior (first bs) (ash (second bs) 8))))
(defun ax-write-u8 (reg v) (ax-write-cmd +ax-cmd-access-mac+ reg 0 (list (logand v #xFF))))
(defun ax-write-u16 (reg v)
  (ax-write-cmd +ax-cmd-access-mac+ reg 0 (list (logand v #xFF) (logand (ash v -8) #xFF))))
(defun ax-phy-rd (reg)
  (let ((bs (ax-read-cmd +ax-cmd-access-phy+ +ax-phy-id+ reg 2)))
    (logior (first bs) (ash (second bs) 8))))
(defun ax-phy-wr (reg v)
  (ax-write-cmd +ax-cmd-access-phy+ +ax-phy-id+ reg (list (logand v #xFF) (logand (ash v -8) #xFF))))

;;; ---- USB enumeration & Linux ax88179_178a.c probe-to-link-up sequence -----------------------

(defconstant +usb-req-get-descriptor+ #x06)
(defconstant +usb-req-set-config+     #x09)
(defconstant +usb-req-get-interface+  #x0A)
(defconstant +usb-req-set-interface+  #x0B)
(defconstant +usb-req-set-sel+        #x30)

(defun enumerate-and-probe (speed tag)
  "Enumerate AX88179 on xHCI at SPEED, verify descriptors, configure endpoints, and run Linux's init."
  (init-xhci-and-attach speed)
  ;; 1. Enable Slot (cmd 9)
  (let ((ev (run-cmd 0 0 0 (ash 9 10))))
    (check (format nil "~A Enable Slot" tag) (second ev) 1)
    (setq *slot* (fourth ev)))
  ;; Point DCBAA[slot] to Output Device Context
  (p32 (+ +dcbaa+ (* *slot* 8)) +dev-ctx+)
  ;; 2. Address Device (cmd 11): Input Control Context Add A0|A1, Slot Context RootHubPort=*port*, EP0 ring
  (zero-mem +in-ctx+ 128)
  (p32 (+ +in-ctx+ 4) #x03)         ; Add A0 (Slot) | A1 (EP0)
  (p32 (+ +in-ctx+ 32) (logior (ash 1 27) (ash speed 20))) ; Context Entries=1, Speed
  (p32 (+ +in-ctx+ 36) (ash *port* 16)) ; Root Hub Port Number
  (p32 (+ +in-ctx+ 68) (logior (ash 4 3) (ash (if (= speed +usb-speed-super+) 512 64) 16))) ; EP0 Control
  (p32 (+ +in-ctx+ 72) (logior +ep0-ring+ 1))
  (let ((ev (run-cmd +in-ctx+ 0 0 (logior (ash 11 10) (ash *slot* 24)))))
    (check (format nil "~A Address Device" tag) (second ev) 1))
  ;; 3. GET_DESCRIPTOR: Device (18 B), Config, BOS (22 B), Device Qualifier, Strings
  (let ((r (ctrl-xfer #x80 +usb-req-get-descriptor+ (ash +usb-desc-device+ 8) 0 18)))
    (check (format nil "~A GET_DESC Device" tag) r '(1 0))
    (check (format nil "~A VID=0B95h" tag) (m16 (+ +ctrl-buf+ 8)) +ax-vid+)
    (check (format nil "~A PID=1790h" tag) (m16 (+ +ctrl-buf+ 10)) +ax-pid+)
    (check (format nil "~A bcdUSB" tag) (m16 (+ +ctrl-buf+ 2))
           (if (= speed +usb-speed-super+) #x0300 #x0210))
    (check (format nil "~A bMaxPacketSize0" tag) (m8 (+ +ctrl-buf+ 7))
           (if (= speed +usb-speed-super+) 9 64)))
  (let* ((want-cfg-len (if (= speed +usb-speed-super+) 57 39))
         (r (ctrl-xfer #x80 +usb-req-get-descriptor+ (ash +usb-desc-config+ 8) 0 64)))
    (check (format nil "~A GET_DESC Config len" tag) (- 64 (second r)) want-cfg-len)
    (check (format nil "~A Config wTotalLength" tag) (m16 (+ +ctrl-buf+ 2)) want-cfg-len)
    (check (format nil "~A EP1 IN = 81h" tag) (m8 (+ +ctrl-buf+ 20)) +ax-ep-intr-in+)
    (let ((ep2-off (if (= speed +usb-speed-super+) 31 25)))
      (check (format nil "~A EP2 IN = 82h" tag) (m8 (+ +ctrl-buf+ ep2-off 2)) +ax-ep-bulk-in+)
      (check (format nil "~A EP2 Bulk MPS" tag) (m16 (+ +ctrl-buf+ ep2-off 4)) *mps*)))
  ;; BOS descriptor (0Fh, 22 bytes: BOS + USB 2.0 Ext + SS Dev Cap)
  (let ((r (ctrl-xfer #x80 +usb-req-get-descriptor+ (ash +usb-desc-bos+ 8) 0 32)))
    (check (format nil "~A GET_DESC BOS len" tag) (- 32 (second r)) 22)
    (check (format nil "~A BOS bDescriptorType=0Fh" tag) (m8 (+ +ctrl-buf+ 1)) +usb-desc-bos+)
    (check (format nil "~A BOS bNumDeviceCaps=2" tag) (m8 (+ +ctrl-buf+ 4)) 2))
  ;; Device Qualifier (06h): valid at HS/FS (10 B), STALL at SS ([USB32] 9.6.1)
  (let ((r (ctrl-xfer #x80 +usb-req-get-descriptor+ (ash +usb-desc-dev-qual+ 8) 0 10)))
    (if (= speed +usb-speed-super+)
        (check (format nil "~A DevQual stalls at SS" tag) (first r) 6)
        (check (format nil "~A DevQual 10B at HS/FS" tag) r '(1 0))))
  ;; String descriptors 0 (langID 0409h) and 2 ("AX88179")
  (let ((r (ctrl-xfer #x80 +usb-req-get-descriptor+ (logior (ash +usb-desc-string+ 8) 2) #x0409 32)))
    (check (format nil "~A String 2 len=16" tag) (- 32 (second r)) 16)
    (check (format nil "~A String 2 starts 'A','X'" tag)
           (list (m8 (+ +ctrl-buf+ 2)) (m8 (+ +ctrl-buf+ 4))) '(#x41 #x58)))
  ;; SET_SEL ([USB32] 9.4.12): succeeds at SS, stalls at HS/FS
  (let ((r (ctrl-xfer #x00 +usb-req-set-sel+ 0 0 6 '(#x0A #x00 #x14 #x00 #x28 #x00))))
    (check (format nil "~A SET_SEL" tag) (first r) (if (= speed +usb-speed-super+) 1 6)))
  ;; SET_CONFIGURATION 1 & SET_INTERFACE 0 / GET_INTERFACE
  (check (format nil "~A SET_CONFIGURATION 1" tag)
         (ctrl-xfer #x00 +usb-req-set-config+ 1 0 0) '(1 0))
  (check (format nil "~A SET_INTERFACE 0" tag)
         (ctrl-xfer #x01 +usb-req-set-interface+ 0 0 0) '(1 0))
  (let ((r (ctrl-xfer #x81 +usb-req-get-interface+ 0 0 1)))
    (check (format nil "~A GET_INTERFACE -> 0" tag) (list (first r) (m8 +ctrl-buf+)) '(1 0)))
  ;; 4. Configure Endpoint (cmd 12): EP1 IN Intr (DCI 3), EP2 IN Bulk (DCI 5), EP3 OUT Bulk (DCI 6)
  (zero-mem +in-ctx+ 128)
  (p32 (+ +in-ctx+ 4) (logior 1 (ash 1 3) (ash 1 5) (ash 1 6))) ; Add A0|A3|A5|A6
  (p32 (+ +in-ctx+ 32) (logior (ash 6 27) (ash speed 20)))      ; Context Entries = 6
  (p32 (+ +in-ctx+ 36) (ash *port* 16))
  ;; DCI 3 (EP1 IN Intr, type 7, MPS 8): ctx offset = 32*(1+3) = 128
  (p32 (+ +in-ctx+ 128 4) (logior (ash 7 3) (ash 8 16)))
  (p32 (+ +in-ctx+ 128 8) (logior +ep1-ring+ 1))
  ;; DCI 5 (EP2 IN Bulk, type 6, MPS *mps*): ctx offset = 32*(1+5) = 192
  (p32 (+ +in-ctx+ 192 4) (logior (ash 6 3) (ash *mps* 16)))
  (p32 (+ +in-ctx+ 192 8) (logior +ep2-ring+ 1))
  ;; DCI 6 (EP3 OUT Bulk, type 2, MPS *mps*): ctx offset = 32*(1+6) = 224
  (p32 (+ +in-ctx+ 224 4) (logior (ash 2 3) (ash *mps* 16)))
  (p32 (+ +in-ctx+ 224 8) (logior +ep3-ring+ 1))
  (let ((ev (run-cmd +in-ctx+ 0 0 (logior (ash 12 10) (ash *slot* 24)))))
    (check (format nil "~A Configure Endpoint" tag) (second ev) 1))
  ;; 5. Linux ax88179_reset / ax88179_bind vendor EP0 sequence
  (check (format nil "~A GSR AX_SECLD set" tag) (logand (ax-read-u8 +ax-mac-gsr+) #x04) #x04)
  (check (format nil "~A PLSR matches USB speed" tag)
         (ax-read-u8 +ax-mac-plsr+)
         (cond ((= speed +usb-speed-super+) #x04)
               ((= speed +usb-speed-high+) #x02)
               (t #x01)))
  ;; PHY power & reset sequence (AX_PHYPWR_RSTCTL 26h: 0 -> IPRL 0020h)
  (ax-write-u16 +ax-mac-phypwr-rstctl+ #x0000)
  (ax-write-u16 +ax-mac-phypwr-rstctl+ #x0020)
  ;; Clock select (BCS|ACS = 03h) & Pause waterlevels
  (ax-write-u8 +ax-mac-clk-select+ #x03)
  (ax-write-u8 +ax-mac-pause-wl-lo+ #x34)
  (ax-write-u8 +ax-mac-pause-wl-hi+ #x52)
  ;; RX/TX Checksum Offload enable (IP|TCP|UDP = 07h)
  (ax-write-u8 +ax-mac-rxcoe-ctl+ #x07)
  (ax-write-u8 +ax-mac-txcoe-ctl+ #x07)
  ;; Read MAC address from AX_NODE_ID (10h, 6 bytes) and verify EEPROM/eFuse match
  (check (format nil "~A MAC NODE_ID" tag)
         (ax-read-cmd +ax-cmd-access-mac+ +ax-mac-node-id+ 0 6)
         '(#x02 #x58 #x53 #x00 #x17 #x90))
  (check (format nil "~A EEPROM bytes 0..5" tag)
         (ax-read-cmd +ax-cmd-access-eeprom+ 0 0 6)
         '(#x02 #x58 #x53 #x00 #x17 #x90))
  (check (format nil "~A eFuse bytes 0..5" tag)
         (ax-read-cmd +ax-cmd-access-efus+ 0 0 6)
         '(#x02 #x58 #x53 #x00 #x17 #x90))
  ;; Undocumented MAC register (42h, 91h, 92h) reads back last written value (default 0)
  (check (format nil "~A unknown MAC 91h default 0" tag) (ax-read-u8 #x91) 0)
  (ax-write-u8 #x91 #x5A)
  (check (format nil "~A unknown MAC 91h readback" tag) (ax-read-u8 #x91) #x5A)
  ;; Internal PHY (ID 03h) BMCR/BMSR/PHYSR -> 1000M Full Duplex link up
  (check (format nil "~A PHY BMSR link up" tag) (logbitp 2 (ax-phy-rd #x01)) t)
  (check (format nil "~A PHY PHYSR 1000M FD link" tag) (ax-phy-rd #x11) #xA400)
  ;; Bulk IN queue control (2Eh: 5 bytes; size=16 KiB) & Medium Status Mode (GIGA|FD|RXFLOW|TXFLOW|RE|125M)
  (ax-write-cmd +ax-cmd-access-mac+ +ax-mac-rx-bulkin-qctrl+ 0 '(#x07 #x4F #x00 #x10 #xFF))
  (ax-write-u16 +ax-mac-msr+ #x013B)
  ;; RX_CTL = IPE (0200h) | DROPCRCERR (0100h) | START (0080h) | AP (0020h) | AM (0010h) | AB (0008h)
  (ax-write-u16 +ax-mac-rx-ctl+ #x03B8)
  ;; 6. Interrupt IN (#x81, DCI 3): verify initial link-up 8-byte status packet
  (ep-push +ep1-ring+ '*ep1-idx* +intr-buf+ 0 8 (logior (ash 1 10) #x20))
  (ring-db 3)
  (tick-xhci)
  (let ((ev (pop-ev)))
    (check (format nil "~A EP1 Intr IN initial link up" tag)
           (list (second ev) (third ev) (logand (m32 +intr-buf+) +ax-int-ppls-link+))
           (list 1 0 +ax-int-ppls-link+)))
  ;; Queue second Intr IN -> sleeps on NAK; toggle link down & up -> wakes via USB-DEV-WAKE!
  (ep-push +ep1-ring+ '*ep1-idx* +intr-buf+ 0 8 (logior (ash 1 10) #x20))
  (ring-db 3)
  (tick-xhci)
  (check (format nil "~A EP1 Intr IN sleeps when unchanged" tag) (pop-ev-maybe) nil)
  (ax88179-set-link *lan* 0)
  (tick-xhci)
  (let ((ev (pop-ev)))
    (check (format nil "~A EP1 Intr IN wakes on link down" tag)
           (list (second ev) (logand (m32 +intr-buf+) +ax-int-ppls-link+)) '(1 0)))
  (ep-push +ep1-ring+ '*ep1-idx* +intr-buf+ 0 8 (logior (ash 1 10) #x20))
  (ring-db 3)
  (tick-xhci)
  (ax88179-set-link *lan* 1)
  (tick-xhci)
  (let ((ev (pop-ev)))
    (check (format nil "~A EP1 Intr IN wakes on link up" tag)
           (list (second ev) (logand (m32 +intr-buf+) +ax-int-ppls-link+))
           (list 1 +ax-int-ppls-link+))))

;;; ---- Bulk OUT / Bulk IN helpers (AX88179 wire framing) --------------------------------------

(declaim (type (simple-array u8 (2048)) *pkt* *rx0* *rx1* *rx2*))
(defparameter *pkt* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *rx0* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *rx1* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *rx2* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *rx-lens* (make-array 4 :element-type 'u32 :initial-element 0))
(defparameter *rx-hdrs* (make-array 4 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array u8 (6)) *gmac* *gwmac* *bmac*))
(defparameter *gmac*  (make-array 6 :element-type 'u8 :initial-contents '(#x02 #x58 #x53 #x00 #x17 #x90)))
(defparameter *gwmac* (make-array 6 :element-type 'u8 :initial-contents '(#x02 #x58 #x53 #xFF #x00 #x02)))
(defparameter *bmac*  (make-array 6 :element-type 'u8 :initial-contents '(#xFF #xFF #xFF #xFF #xFF #xFF)))

(defun zero-pkt (n) (dotimes (i n) (setf (aref *pkt* i) 0)))

(defun send-bulk-out-frame (len &key (h1-flags 0) (h2 0) (send-zlp nil) (append-pad-byte nil))
  "Send Ethernet frame *PKT*[0..LEN) over Bulk OUT EP3 (DCI 6) with 8-byte AX88179 TX header."
  (let* ((hdr1 (logior len h1-flags))
         (hdr2 (if (= (mod (+ len 8) *mps*) 0) (logior h2 #x80008000) h2))
         (total (+ 8 len (if append-pad-byte 1 0))))
    (p32 +tx-buf+ hdr1)
    (p32 (+ +tx-buf+ 4) hdr2)
    (dotimes (i len) (p8 (+ +tx-buf+ 8 i) (aref *pkt* i)))
    (when append-pad-byte (p8 (+ +tx-buf+ 8 len) 0))
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 total (logior (ash 1 10) #x20))
    (when send-zlp
      (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 0 (logior (ash 1 10) #x20)))
    (ring-db 6)
    (tick-xhci)
    (let ((ev (pop-ev)))
      (when (/= (second ev) 1) (error "Bulk OUT failed: ~S" ev))
      (when send-zlp
        (let ((ev2 (pop-ev)))
          (when (/= (second ev2) 1) (error "Bulk OUT ZLP failed: ~S" ev2)))))))

(defun recv-bulk-in (&key (max 16384) (ipe t))
  "Submit one Bulk IN TRB on EP2 (DCI 5), parse trailing AX88179 multi-frame footer and per-packet
   headers into *RX0*/*RX1*/*RX2* and *RX-LENS*/*RX-HDRS*. Returns packet count (0 if NAK)."
  (ep-push +ep2-ring+ '*ep2-idx* +rx-buf+ 0 max (logior (ash 1 10) #x24)) ; IOC | ISP
  (ring-db 5)
  (tick-xhci)
  (let ((ev (pop-ev-maybe)))
    (unless ev (return-from recv-bulk-in 0))
    (let* ((cc (second ev))
           (rem (third ev))
           (actual (- max rem)))
      (unless (or (= cc 1) (= cc 13))
        (error "Bulk IN bad cc: ~S" ev))
      (when (< actual 8)
        (error "Bulk IN too short: ~D" actual))
      (let* ((footer (m32 (+ +rx-buf+ (- actual 4))))
             (pkt-cnt (logand footer #xFFFF))
             (hdr-off (ash footer -16))
             (pos 0))
        (unless (= (+ hdr-off (* pkt-cnt 4) 4) actual)
          (error "Bulk IN footer mismatch: hdr-off=~D pkt-cnt=~D actual=~D" hdr-off pkt-cnt actual))
        (dotimes (k pkt-cnt)
          (let* ((ph (m32 (+ +rx-buf+ hdr-off (* k 4))))
                 (wlen (logand (ash ph -16) #x1FFF))
                 (aligned (logand (+ wlen 7) #xFFF8))
                 (skip (if ipe 2 0))
                 (flen (- wlen skip))
                 (dst (case k (0 *rx0*) (1 *rx1*) (t *rx2*))))
            (when (< k 4)
              (setf (aref *rx-lens* k) flen
                    (aref *rx-hdrs* k) ph))
            (when (< k 3)
              (dotimes (j flen)
                (setf (aref dst j) (m8 (+ +rx-buf+ pos skip j)))))
            (setq pos (+ pos aligned))))
        (unless (= pos hdr-off)
          (error "Bulk IN aligned frames pos=~D /= hdr-off=~D" pos hdr-off))
        pkt-cnt))))

;;; ---- Ethernet/IP/ARP/DHCP/ICMP/TCP packet builders ------------------------------------------

(defun build-arp-req (spa tpa)
  (zero-pkt 60)
  (dotimes (i 6) (setf (aref *pkt* i) #xFF (aref *pkt* (+ 6 i)) (aref *gmac* i)))
  (nbuf-put-be16 *pkt* 12 +eth-arp+)
  (nbuf-put-be16 *pkt* 14 1)
  (nbuf-put-be16 *pkt* 16 +eth-ipv4+)
  (setf (aref *pkt* 18) 6 (aref *pkt* 19) 4)
  (nbuf-put-be16 *pkt* 20 1)
  (dotimes (i 6) (setf (aref *pkt* (+ 22 i)) (aref *gmac* i)))
  (nbuf-put-be32 *pkt* 28 spa)
  (nbuf-put-be32 *pkt* 38 tpa)
  60)

(defun build-dhcp (mtype xid req-ip)
  (zero-pkt 350)
  (let ((blen 256) (ulen 264))
    (vnet-write-eth-ipv4 *pkt* *bmac* *gmac* 2 +ip-proto-udp+ 0 #xFFFFFFFF ulen)
    (nbuf-put-be16 *pkt* 34 +dhcp-client-port+)
    (nbuf-put-be16 *pkt* 36 +dhcp-server-port+)
    (nbuf-put-be16 *pkt* 38 ulen)
    (nbuf-put-be16 *pkt* 40 0)
    (setf (aref *pkt* 42) 1 (aref *pkt* 43) 1 (aref *pkt* 44) 6 (aref *pkt* 45) 0)
    (nbuf-put-be32 *pkt* 46 xid)
    (nbuf-put-be16 *pkt* 52 #x8000)
    (dotimes (i 6) (setf (aref *pkt* (+ 70 i)) (aref *gmac* i)))
    (nbuf-put-be32 *pkt* (+ 42 236) +dhcp-magic+)
    (let ((o (+ 42 240)))
      (setf (aref *pkt* o) 53 (aref *pkt* (+ o 1)) 1 (aref *pkt* (+ o 2)) mtype)
      (setq o (+ o 3))
      (when (/= req-ip 0)
        (setf (aref *pkt* o) 50 (aref *pkt* (+ o 1)) 4)
        (nbuf-put-be32 *pkt* (+ o 2) req-ip)
        (setq o (+ o 6)))
      (setf (aref *pkt* o) 255))
    ;; Leave IP & UDP checksums ZERO to exercise AX88179 TX checksum offload!
    (nbuf-put-be16 *pkt* 24 0)
    (nbuf-put-be16 *pkt* 40 0)
    (+ 42 blen)))

(defun dhcp-option-byte (buf len opt)
  (let ((pos (+ 42 240)))
    (loop while (< pos len) do
      (let ((op (aref buf pos)))
        (cond ((= op 0) (setq pos (1+ pos)))
              ((= op 255) (return -1))
              ((>= (1+ pos) len) (return -1))
              ((and (= op opt) (< (+ pos 2) len)) (return (aref buf (+ pos 2))))
              (t (setq pos (+ pos 2 (aref buf (1+ pos))))))))))

(defun build-icmp-echo (src dst id seq)
  (zero-pkt 60)
  (vnet-write-eth-ipv4 *pkt* *gwmac* *gmac* 3 +ip-proto-icmp+ src dst 16)
  (setf (aref *pkt* 34) +icmp-echo-req+ (aref *pkt* 35) 0)
  (nbuf-put-be16 *pkt* 36 0)
  (nbuf-put-be16 *pkt* 38 id)
  (nbuf-put-be16 *pkt* 40 seq)
  (dotimes (i 8) (setf (aref *pkt* (+ 42 i)) (+ #x41 i)))
  (nbuf-put-be16 *pkt* 36 (inet-csum-add *pkt* 34 50))
  ;; Zero IPv4 header checksum -> AX88179 TXCOE computes it
  (nbuf-put-be16 *pkt* 24 0)
  50)

(defun build-tcp (src sport dst dport seq ack flags payload &key (offload-csum t))
  (let* ((plen (length payload))
         (tlen (+ 20 plen)))
    (zero-pkt (+ 34 tlen))
    (vnet-write-eth-ipv4 *pkt* *gwmac* *gmac* 4 +ip-proto-tcp+ src dst tlen)
    (nbuf-put-be16 *pkt* 34 sport)
    (nbuf-put-be16 *pkt* 36 dport)
    (nbuf-put-be32 *pkt* 38 seq)
    (nbuf-put-be32 *pkt* 42 ack)
    (setf (aref *pkt* 46) #x50 (aref *pkt* 47) flags)
    (nbuf-put-be16 *pkt* 48 8192)
    (nbuf-put-be16 *pkt* 50 0)
    (nbuf-put-be16 *pkt* 52 0)
    (loop for b in payload for k from 0 do (setf (aref *pkt* (+ 54 k)) b))
    (if offload-csum
        (progn
          (nbuf-put-be16 *pkt* 24 0) ; zero IP & TCP checksums -> AX88179 TXCOE inserts them
          (nbuf-put-be16 *pkt* 50 0))
        (let ((psum (inet-pseudo-sum src dst +ip-proto-tcp+ tlen)))
          (nbuf-put-be16 *pkt* 50 (inet-csum-fold (inet-csum-sum psum *pkt* 34 (+ 34 tlen))))))
    (+ 34 tlen)))

;;; ---- End-to-end network test at a given USB speed (HS and SS) -------------------------------

(defun run-full-net-suite (speed tag fwd-host-port)
  (enumerate-and-probe speed tag)
  ;; 1. Closed VNet outside address refusal BEFORE any forward is added:
  ;;    Guest sends TCP SYN to 1.1.1.1:443 -> refused at once with TCP RST, 0 host sockets!
  (let ((tlen (build-tcp #x0A00020F 45000 #x01010101 443 #x11223344 0 +tcp-syn+ nil)))
    (send-bulk-out-frame tlen)
    ;; Inside USB transfer, frame is ONLY in port ring (stack has NOT run yet!)
    (check (format nil "~A outside SYN queued in port ring only" tag) *usblan-tx-count* 1)
    (check (format nil "~A outside SYN 0 sockets before tick" tag)
           (vnet-uplink-opened (ax-closed-net-uplink)) 0)
    (usblan-tick 1000)
    (check (format nil "~A outside SYN refused count=1" tag)
           (vnet-allow-refused *ax-closed-net-allow*) 1)
    (check (format nil "~A outside SYN 0 host sockets opened" tag)
           (vnet-uplink-opened (ax-closed-net-uplink)) 0)
    (check (format nil "~A outside SYN 0 host socket calls" tag) *net-host-calls* 0)
    ;; Bulk IN delivers the immediate TCP RST+ACK with RXCOE TCP flag and 0 csum errors
    (check (format nil "~A outside SYN RST received" tag) (recv-bulk-in) 1)
    (check (format nil "~A outside RST flags=RST|ACK" tag)
           (aref *rx0* 47) (logior +tcp-rst+ +tcp-ack+))
    (check (format nil "~A outside RST ack=seq+1" tag) (nbuf-be32 *rx0* 42) #x11223345)
    (check (format nil "~A outside RST RXHDR TCP + no csum err" tag)
           (logand (aref *rx-hdrs* 0) #x1F) #x10))
  ;; 2. ARP for gateway 10.0.2.2 -> ARP Reply
  (let ((alen (build-arp-req #x0A00020F #x0A000202)))
    (send-bulk-out-frame alen)
    (usblan-tick 1000)
    (check (format nil "~A ARP reply pkt_cnt=1" tag) (recv-bulk-in) 1)
    (check (format nil "~A ARP reply opcode=2 SPA=10.0.2.2" tag)
           (list (nbuf-be16 *rx0* 12) (nbuf-be16 *rx0* 20) (nbuf-be32 *rx0* 28))
           (list +eth-arp+ 2 #x0A000202)))
  ;; 3. DHCP DISCOVER -> OFFER -> REQUEST -> ACK (with TX checksum offload, NO DNS Option 6!)
  (send-bulk-out-frame (build-dhcp +dhcp-discover+ #xABCDEF01 0))
  (usblan-tick 1000)
  (check (format nil "~A DHCP OFFER arrived" tag) (recv-bulk-in) 1)
  (check (format nil "~A DHCP OFFER YIADDR=10.0.2.15 no DNS" tag)
         (list (nbuf-be32 *rx0* (+ 42 16))
               (dhcp-option-byte *rx0* (aref *rx-lens* 0) 53)
               (dhcp-option-byte *rx0* (aref *rx-lens* 0) 6))
         (list #x0A00020F +dhcp-offer+ -1))
  (check (format nil "~A DHCP OFFER RXHDR UDP + no csum err" tag)
         (logand (aref *rx-hdrs* 0) #x1F) #x04)
  (send-bulk-out-frame (build-dhcp +dhcp-request+ #xABCDEF01 #x0A00020F))
  (usblan-tick 1000)
  (check (format nil "~A DHCP ACK arrived" tag) (recv-bulk-in) 1)
  (check (format nil "~A DHCP ACK lease=10.0.2.15 no DNS" tag)
         (list (nbuf-be32 *rx0* (+ 42 16))
               (dhcp-option-byte *rx0* (aref *rx-lens* 0) 53)
               (dhcp-option-byte *rx0* (aref *rx-lens* 0) 6)
               (vnet-stack-lease-active *ax-closed-net-stack*))
         (list #x0A00020F +dhcp-ack+ -1 1))
  ;; 4. Ping gateway 10.0.2.2 -> ICMP Echo Reply
  (send-bulk-out-frame (build-icmp-echo #x0A00020F #x0A000202 #x1790 1))
  (usblan-tick 1000)
  (check (format nil "~A ICMP echo reply arrived" tag) (recv-bulk-in) 1)
  (check (format nil "~A ICMP echo reply type=0 id=1790h seq=1" tag)
         (list (aref *rx0* 34) (nbuf-be16 *rx0* 38) (nbuf-be16 *rx0* 40)
               (inet-csum-add *rx0* 34 (aref *rx-lens* 0)))
         '(0 #x1790 1 0))
  ;; 5. TCP connection from host (loopnet) to named forwarded port with data BOTH ways,
  ;;    AND multiple frames packed into ONE Bulk IN transfer!
  (check (format nil "~A add TCP forward ~D->8080" tag fwd-host-port)
         (usblan-forward-add fwd-host-port 8080) 1)
  (usblan-tick 1000)
  (let ((cli (net-open +net-inet+ +net-stream+ 6))
        (ea (stage-alloc 2048)))
    (net-addr-v4 #x7F000001 fwd-host-port)
    (check (format nil "~A host TCP connect to forward" tag) (net-connect cli) 0)
    (usblan-tick 1000)
    ;; Inbound SYN arrives via Bulk IN (woke EP2 IN via USB-DEV-WAKE)
    (check (format nil "~A inbound TCP SYN arrived" tag) (recv-bulk-in) 1)
    (let ((gw-port (nbuf-be16 *rx0* 34))
          (g-port  (nbuf-be16 *rx0* 36))
          (gw-seq  (nbuf-be32 *rx0* 38))
          (g-seq   #x00010000))
      (check (format nil "~A inbound SYN dst=8080 flags=SYN" tag)
             (list g-port (aref *rx0* 47)) (list 8080 +tcp-syn+))
      ;; Guest sends SYN+ACK -> stack answers with ACK
      (send-bulk-out-frame (build-tcp #x0A00020F 8080 #x0A000202 gw-port g-seq (wrap 32 (+ gw-seq 1))
                                      (logior +tcp-syn+ +tcp-ack+) nil))
      (setq g-seq (wrap 32 (+ g-seq 1))
            gw-seq (wrap 32 (+ gw-seq 1)))
      (usblan-tick 1000)
      (check (format nil "~A inbound handshake ACK" tag) (recv-bulk-in) 1)
      (check (format nil "~A handshake ACK flags" tag) (aref *rx0* 47) +tcp-ack+)
      ;; Now queue TWO frames before Bulk IN so ONE Bulk IN transfer packs >= 2 frames:
      ;;   Frame 1: ICMP Echo Reply (from ping seq=2)
      ;;   Frame 2: Host->Guest TCP payload "HELLO-AX88179" (13 bytes)
      (send-bulk-out-frame (build-icmp-echo #x0A00020F #x0A000202 #x1790 2))
      (let ((msg "HELLO-AX88179"))
        (dotimes (k (length msg)) (mem-write 8 (+ ea k) (char-code (char msg k))))
        (check (format nil "~A host sends 13B TCP data" tag) (net-send cli ea 13 0 0) 13))
      ;; Tick port -> both ICMP reply AND host TCP data enter AX88179 RX FIFO
      (usblan-tick 1000)
      ;; ONE single Bulk IN transfer must deliver BOTH frames (pkt_cnt = 2)!
      (let ((cnt (recv-bulk-in)))
        (check (format nil "~A multi-frame Bulk IN pkt_cnt=2" tag) cnt 2)
        ;; Frame 0 = ICMP echo reply (seq=2), Frame 1 = TCP data "HELLO-AX88179"
        (check (format nil "~A multi-frame[0] ICMP seq=2" tag)
               (list (aref *rx0* 34) (nbuf-be16 *rx0* 40)) '(0 2))
        (let ((got-str (coerce (loop for k below 13 collect (code-char (aref *rx1* (+ 54 k)))) 'string)))
          (check (format nil "~A multi-frame[1] TCP data" tag) got-str "HELLO-AX88179"))
        (check (format nil "~A multi-frame[1] RXHDR TCP valid csum" tag)
               (logand (aref *rx-hdrs* 1) #x1F) #x10))
      (setq gw-seq (wrap 32 (+ gw-seq 13)))
      ;; Guest -> Host TCP data: test exact MPS-multiple frame + 0x80008000 1-byte usbnet padding!
      ;; At HS (MPS=512): frame len = 504 (8+504=512), TCP payload = 504-54 = 450 bytes.
      ;; At SS (MPS=1024): frame len = 1016 (8+1016=1024), TCP payload = 1016-54 = 962 bytes.
      (let* ((pay-len (- *mps* 8 54))
             (payload (loop for k below pay-len collect (logand (+ #x41 k) #xFF)))
             (flen (build-tcp #x0A00020F 8080 #x0A000202 gw-port g-seq gw-seq
                              (logior +tcp-psh+ +tcp-ack+) payload)))
        (check (format nil "~A exact MPS-multiple TX len" tag) (mod (+ flen 8) *mps*) 0)
        (send-bulk-out-frame flen :append-pad-byte t)
        (setq g-seq (wrap 32 (+ g-seq pay-len)))
        (usblan-tick 1000)
        ;; Drain TCP ACK
        (check (format nil "~A ACK for MPS-multiple TX" tag) (>= (recv-bulk-in) 1) t)
        ;; Verify host socket received all PAY-LEN bytes verbatim!
        (let ((rn (net-recv cli ea 2048 0))
              (bad 0))
          (check (format nil "~A host received MPS-multiple TCP payload" tag) rn pay-len)
          (dotimes (k pay-len)
            (when (/= (mem-read 8 (+ ea k)) (logand (+ #x41 k) #xFF))
              (setq bad (1+ bad))))
          (check (format nil "~A host TCP payload 0 mismatches" tag) bad 0)))
      ;; Also test 0-byte ZLP Bulk OUT after a short reply "BYE!"
      (let ((flen (build-tcp #x0A00020F 8080 #x0A000202 gw-port g-seq gw-seq
                             (logior +tcp-psh+ +tcp-ack+) '(66 89 69 33))))
        (send-bulk-out-frame flen :send-zlp t)
        (usblan-tick 1000)
        (recv-bulk-in)
        (check (format nil "~A host received 'BYE!' after ZLP" tag) (net-recv cli ea 64 0) 4)
        (check (format nil "~A 'BYE!' bytes" tag)
               (list (mem-read 8 ea) (mem-read 8 (+ ea 1)) (mem-read 8 (+ ea 2)) (mem-read 8 (+ ea 3)))
               '(66 89 69 33))))
    (net-close cli)))

;;; ---- Special feature tests: Full-Speed, Chained +USB-END+, Checksum errors, RX filter, Hostile ---

(defun run-feature-and-hostile-tests ()
  ;; 1. Full-Speed enumeration & descriptor check (Bulk MPS = 64, PLSR = 01h)
  (enumerate-and-probe +usb-speed-full+ "FS")
  ;; 2. Chained Bulk IN TRBs + +USB-END+ exact-boundary termination (2 TRBs of 72B each, frame = 72B)
  ;;    On TRB1 (got = 72 = max, CH=1), AX88179 returns (logior 72 +usb-end+), so xHCI ends the TD!
  (enumerate-and-probe +usb-speed-high+ "FEAT")
  (let ((alen (build-arp-req #x0A00020F #x0A000202)))
    (send-bulk-out-frame alen)
    (usblan-tick 1000)
    ;; ARP reply is 60B -> +2 IPE = 62 -> aligned8 = 64 + 4 pkt_hdr + 4 footer = 72 bytes exact!
    (ep-push +ep2-ring+ '*ep2-idx* +rx-buf+ 0 72 (logior (ash 1 10) #x14))        ; CH=1 | ISP=1
    (ep-push +ep2-ring+ '*ep2-idx* (+ +rx-buf+ 72) 0 72 (logior (ash 1 10) #x20)) ; CH=0 | IOC=1
    (ring-db 5)
    (tick-xhci)
    (let ((ev1 (pop-ev)) (ev2 (pop-ev)))
      (check "chained Bulk IN +USB-END+ TRB1 short event" (list (second ev1) (third ev1)) '(13 0))
      (check "chained Bulk IN +USB-END+ TRB2 tail event"  (list (second ev2) (third ev2)) '(13 0))))
  ;; 3. RX Checksum Offload error reporting (inject corrupted IPv4 + TCP checksums via AX88179-RECEIVE)
  (let ((flen (build-tcp #x0A000202 80 #x0A00020F 44444 1 1 +tcp-ack+ '(1 2 3 4) :offload-csum nil)))
    ;; Swap dst/src MAC so unicast AP filter accepts it
    (dotimes (i 6) (setf (aref *pkt* i) (aref *gmac* i) (aref *pkt* (+ 6 i)) (aref *gwmac* i)))
    ;; Corrupt IPv4 header checksum & TCP checksum
    (setf (aref *pkt* 24) (logxor (aref *pkt* 24) #xFF)
          (aref *pkt* 50) (logxor (aref *pkt* 50) #xFF))
    (check "inject bad-csum frame" (ax88179-receive *lan* *pkt* flen) 1)
    (check "bad-csum Bulk IN received" (recv-bulk-in) 1)
    (check "RXHDR reports TCP + L3CSUM_ERR + L4CSUM_ERR"
           (logand (aref *rx-hdrs* 0) #x1F) #x13))
  ;; 4. TX DICF (bit 29) disables TX checksum insertion
  (let ((flen (build-tcp #x0A00020F 45001 #x01010101 80 1 0 +tcp-syn+ nil :offload-csum t)))
    (send-bulk-out-frame flen :h1-flags #x20000000) ; DICF=1
    (check "DICF keeps IPv4 checksum zeroed in tx-buf"
           (nbuf-be16 (ax88179-tx-buf *lan*) 24) 0)
    (check "DICF keeps TCP checksum zeroed in tx-buf"
           (nbuf-be16 (ax88179-tx-buf *lan*) 50) 0)
    (usblan-tick 1000)
    (recv-bulk-in)) ; drain refused SYN RST from RX FIFO
  ;; 5. Receive filter: unicast mismatch dropped, multicast CRC-32 hash accepted when set in MULFLTARY
  (let ((f0 (ax88179-rx-filtered *lan*)))
    ;; Wrong unicast MAC -> filtered
    (zero-pkt 60)
    (setf (aref *pkt* 0) #x02 (aref *pkt* 5) #xEE)
    (ax88179-receive *lan* *pkt* 60)
    (check "wrong unicast MAC filtered" (ax88179-rx-filtered *lan*) (+ f0 1))
    ;; Multicast 01:00:5E:00:00:01 with empty MULFLTARY -> filtered
    (setf (aref *pkt* 0) #x01 (aref *pkt* 1) #x00 (aref *pkt* 2) #x5E
          (aref *pkt* 3) #x00 (aref *pkt* 4) #x00 (aref *pkt* 5) #x01)
    (ax88179-receive *lan* *pkt* 60)
    (check "unlisted multicast MAC filtered" (ax88179-rx-filtered *lan*) (+ f0 2))
    ;; Compute hash bit and program MULFLTARY (16h..1Dh) -> accepted!
    (let* ((h (bitrev 6 (logand (crc32-bytes-array #xFFFFFFFF *pkt* 0 6) #x3F)))
           (bidx (ash h -3))
           (bit (ash 1 (logand h 7))))
      (ax-write-u8 (+ +ax-mac-mulfltary+ bidx) bit)
      (ax88179-receive *lan* *pkt* 60)
      (check "multicast hash match accepted" (ax88179-rx-filtered *lan*) (+ f0 2))
      (check "multicast frame delivered via Bulk IN" (recv-bulk-in) 1)))
  ;; 6. Hostile guest headers & untrusted inputs: zero hangs, zero overruns, recovery on next valid frame!
  (let ((bad0 (ax88179-tx-bad-hdr *lan*))
        (tx0  (ax88179-tx-frames *lan*)))
    ;; (a) length = 0
    (p32 +tx-buf+ 0) (p32 (+ +tx-buf+ 4) 0)
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 8 (logior (ash 1 10) #x20))
    ;; (b) length = 13 (< 14)
    (p32 (+ +tx-buf+ 16) 13) (p32 (+ +tx-buf+ 20) 0)
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 16) 0 21 (logior (ash 1 10) #x20))
    ;; (c) length = 1523 (> 1522)
    (p32 (+ +tx-buf+ 64) 1523) (p32 (+ +tx-buf+ 68) 0)
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 64) 0 16 (logior (ash 1 10) #x20))
    ;; (d) length = 16383 (#x3FFF)
    (p32 (+ +tx-buf+ 96) #x3FFF) (p32 (+ +tx-buf+ 100) 0)
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 96) 0 16 (logior (ash 1 10) #x20))
    ;; (e) non-zero TSO MSS = 1460
    (p32 (+ +tx-buf+ 128) 60) (p32 (+ +tx-buf+ 132) 1460)
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 128) 0 68 (logior (ash 1 10) #x20))
    ;; (f) mid-header truncation (3 bytes) followed by 0-byte ZLP
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 3 (logior (ash 1 10) #x20))
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 0 (logior (ash 1 10) #x20))
    ;; (g) mid-payload truncation (valid 60B header + 20B) followed by 0-byte ZLP
    (p32 (+ +tx-buf+ 256) 60) (p32 (+ +tx-buf+ 260) 0)
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 256) 0 28 (logior (ash 1 10) #x20))
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 0 (logior (ash 1 10) #x20))
    (ring-db 6)
    (tick-xhci)
    (dotimes (k 9) (check (format nil "hostile TRB ~D completes without hang" k) (second (pop-ev)) 1))
    (check "hostile Bulk OUT counted 7 bad headers" (ax88179-tx-bad-hdr *lan*) (+ bad0 7))
    (check "hostile Bulk OUT transmitted 0 frames" (ax88179-tx-frames *lan*) tx0)
    ;; (h) Hostile vendor EP0 requests: wrong bmRequestType, oversized wLength=65535, bad PHY ID, out-of-range MAC
    (check "hostile vendor OUT wrong bmRequestType stalls"
           (first (ctrl-xfer #x41 +ax-cmd-access-mac+ #x10 0 1 '(#xAA))) 6)
    (let ((r (ctrl-xfer #xC0 +ax-cmd-access-mac+ #xF0 0 65535)))
      ;; Bounded to 256 bytes max (usb-dev-buf size), never overflows
      (check "oversized vendor IN bounded to 256B" (list (first r) (- 65535 (second r))) '(1 256)))
    (check "invalid PHY ID returns FFFFh"
           (ax-read-cmd +ax-cmd-access-phy+ 7 0 2) '(#xFF #xFF))
    (check "high-byte non-zero PHY ID 0103h returns FFFFh"
           (ax-read-cmd +ax-cmd-access-phy+ #x0103 0 2) '(#xFF #xFF))
    (check "hostile 0-len vendor IN wrong bmRequestType stalls"
           (first (ctrl-xfer #xC1 +ax-cmd-access-mac+ #x10 0 0)) 6)
    (check "hostile 0-len vendor IN unknown bRequest stalls"
           (first (ctrl-xfer #xC0 #x99 0 0 0)) 6)
    ;; (i) Recovery: valid ARP frame succeeds immediately after all hostile inputs!
    (send-bulk-out-frame (build-arp-req #x0A00020F #x0A000202))
    (usblan-tick 1000)
    (check "valid ARP recovers cleanly after hostile headers" (recv-bulk-in) 1)
    (check "recovered ARP reply opcode=2" (nbuf-be16 *rx0* 20) 2))
  ;; 7. EP2 Bulk IN sleeping on NAK wakes via USB-DEV-WAKE (no second doorbell) when frame arrives!
  (ep-push +ep2-ring+ '*ep2-idx* +rx-buf+ 0 16384 (logior (ash 1 10) #x24))
  (ring-db 5)
  (tick-xhci)
  (check "EP2 Bulk IN sleeps on NAK when RX FIFO empty" (pop-ev-maybe) nil)
  (send-bulk-out-frame (build-arp-req #x0A00020F #x0A000202))
  (usblan-tick 1000) ; AX88179-RECEIVE calls USB-DEV-WAKE(#x82)
  (tick-xhci)        ; no second doorbell needed!
  (let ((ev (pop-ev)))
    (check "EP2 Bulk IN woke via USB-DEV-WAKE without doorbell"
           (list (second ev) (- 16384 (third ev))) '(13 72)))
  ;; 8. Chained Bulk OUT TRBs (split 8B header 3+5, payload 20+40) + scatter-gather 1B pad TRB
  (let ((alen (build-arp-req #x0A00020F #x0A000202)))
    (p32 +tx-buf+ alen) (p32 (+ +tx-buf+ 4) #x80008000)
    (dotimes (i alen) (p8 (+ +tx-buf+ 8 i) (aref *pkt* i)))
    (p8 (+ +tx-buf+ 8 alen) 0)
    (ep-push +ep3-ring+ '*ep3-idx* +tx-buf+ 0 3 (logior (ash 1 10) #x10))         ; CH=1, 3B hdr
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 3) 0 5 (logior (ash 1 10) #x10))   ; CH=1, 5B hdr
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 8) 0 20 (logior (ash 1 10) #x10))  ; CH=1, 20B payload
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 28) 0 40 (logior (ash 1 10) #x10)) ; CH=1, 40B payload
    (ep-push +ep3-ring+ '*ep3-idx* (+ +tx-buf+ 68) 0 1 (logior (ash 1 10) #x20))  ; CH=0 IOC, 1B pad
    (ring-db 6)
    (tick-xhci)
    (check "chained Bulk OUT + 1B scatter-gather pad completes" (second (pop-ev)) 1)
    (usblan-tick 1000)
    (check "chained Bulk OUT ARP reply received" (recv-bulk-in) 1))
  ;; 9. EEPROM/SROM indirect read (07h..0Ah), eFuse reload (06h), PHY 100M/10M speed, IPE=0
  (ax-write-u8 +ax-mac-srom-addr+ 0)
  (ax-write-u8 +ax-mac-srom-cmd+ #x04) ; AX_EEP_RD
  (check "SROM indirect read word 0 matches MAC[0..1]"
         (list (ax-read-u8 +ax-mac-srom-data-lo+) (ax-read-u8 +ax-mac-srom-data-hi+))
         '(#x02 #x58))
  (ax-write-cmd +ax-cmd-access-eeprom+ 0 0 '(#x02 #xAA #xBB #xCC #xDD #xEE))
  (ax-write-cmd +ax-cmd-reload-eeprom+ 0 0 nil)
  (check "RELOAD_EEPROM updates NODE_ID"
         (ax-read-cmd +ax-cmd-access-mac+ +ax-mac-node-id+ 0 6)
         '(#x02 #xAA #xBB #xCC #xDD #xEE))
  (ax88179-set-mac *lan* #x02 #x58 #x53 #x00 #x17 #x90)
  (ax88179-set-speed *lan* 100)
  (check "PHY PHYSR 100M FD" (ax-phy-rd #x11) #x6400)
  (ax88179-set-speed *lan* 10)
  (check "PHY PHYSR 10M FD" (ax-phy-rd #x11) #x2400)
  (ax88179-set-speed *lan* 1000)
  ;; AX_RX_CTL.IPE = 0 (no 2-byte prefix) + PRO (promiscuous) accepts non-matching unicast
  (ax-write-u16 +ax-mac-rx-ctl+ #x0181) ; DROPCRCERR | START | PRO (IPE=0)
  (zero-pkt 60)
  (setf (aref *pkt* 0) #x02 (aref *pkt* 5) #x77 (aref *pkt* 12) #x08 (aref *pkt* 13) #x06)
  (ax88179-receive *lan* *pkt* 60)
  (check "IPE=0 + PRO delivers frame without 2B prefix"
         (list (recv-bulk-in :ipe nil) (aref *rx-lens* 0) (aref *rx0* 5))
         '(1 60 #x77))
  ;; 10. Linux ax88179_check_eeprom() checksum over SROM words 0..5 (bytes 0..11)
  (let ((ee (make-array 12 :element-type 'u8 :initial-element 0)))
    (dotimes (w 6)
      (ax-write-u8 +ax-mac-srom-addr+ w)
      (ax-write-u8 +ax-mac-srom-cmd+ #x04)
      (setf (aref ee (* w 2)) (ax-read-u8 +ax-mac-srom-data-lo+)
            (aref ee (+ (* w 2) 1)) (ax-read-u8 +ax-mac-srom-data-hi+)))
    (let* ((s (+ (aref ee 6) (aref ee 7) (aref ee 8) (aref ee 9)))
           (folded (+ (ash s -8) (logand s #xFF))))
      (check "Linux ax88179_check_eeprom valid checksum"
             (list (/= (aref ee 0) #xFF) (+ folded (aref ee 10)))
             '(t #xFF))))
  ;; 11. Linux ax88179_stop() clearing AX_MEDIUM_RECEIVE_EN flushes queued RX frames & stops RX
  (zero-pkt 60)
  (setf (aref *pkt* 0) #x02 (aref *pkt* 5) #x77 (aref *pkt* 12) #x08 (aref *pkt* 13) #x06)
  (ax88179-receive *lan* *pkt* 60)
  (ax-write-u16 +ax-mac-msr+ #x003B) ; clear AX_MEDIUM_RECEIVE_EN (0100h)
  (check "ax88179_stop clears queued RX FIFO (Bulk IN returns NAK)" (recv-bulk-in :ipe nil) 0)
  (ax88179-receive *lan* *pkt* 60)
  (check "RX stays stopped while RECEIVE_EN=0" (recv-bulk-in :ipe nil) 0))

;;; ---- Run all test suites --------------------------------------------------------------------

(stage-reset)
(host-wmem-reserve 36)
(run-full-net-suite +usb-speed-high+ "HS" 19179)
(run-full-net-suite +usb-speed-super+ "SS" 19180)
(run-feature-and-hostile-tests)
(format t "ALL AX88179 TESTS PASSED~%")
