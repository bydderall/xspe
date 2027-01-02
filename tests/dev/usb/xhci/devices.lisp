;;;; devices.lisp - guest driver test for USB devices on xHCI: enumeration, bulk/interrupt transfers, NAK/wake,
;;;;                stalls, chained TRBs, immediate data, Link TRBs, detach mid-transfer, Tegra layout, hostile rings.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each assertion names the Intel xHCI 1.2 section ([XHCI]) it verifies.

(in-package :dev.usb.xhci)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defvar *x* (make-xhci))
(defconstant +mem+ #x300000)

(defun r32 (off) (xhci-read *x* off))
(defun w32 (off v) (xhci-write *x* off v #xFFFFFFFF))
(defun m32 (a) (mem-read 32 (+ +mem+ a) :le))
(defun m8 (a) (mem-read 8 (+ +mem+ a) :le))
(defun p8 (a v) (mem-write 8 (+ +mem+ a) v :le))
(defun put (a &rest words) (loop for w in words for k from a by 4 do (mem-write 32 (+ +mem+ k) w :le)))
(defun zero (a words) (dotimes (k words) (mem-write 32 (+ +mem+ a (* 4 k)) 0 :le)))
(defun tick-uframe () (xhci-advance *x* (xhci-to-event *x*)))

;;; ---- Two distinct declarative USB devices (tests dense CASE dispatch in DEFINE-USB-DEVICES) ----

(defvar *alpha-rx* (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *alpha-rx-n* 0)
(defvar *alpha-tx* (make-array 64 :element-type 'u8 :initial-element 0))
(defvar *alpha-tx-pos* 0)
(defvar *alpha-tx-len* 0)
(defvar *alpha-irq* (make-array 16 :element-type 'u8 :initial-element 0))
(defvar *alpha-irq-len* 0)
(defvar *alpha-in-calls* 0)
(defvar *alpha-out-calls* 0)
(defvar *alpha-out-zlp* 0)
(defvar *alpha-out-lens* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *alpha-out-nak* 0)
(defvar *alpha-in-stall* 0)
(defvar *alpha-told-n* 0)
(defvar *alpha-told-b0* 0)
(defvar *alpha-told-b3* 0)
(defvar *alpha-resets* 0)
(defvar *alpha-last-speed* 0)

(defstruct (beta-state (:conc-name bs-))
  (ready 0 :type u32)
  (resets 0 :type u32)
  (last-speed 0 :type u32)
  (told-calls 0 :type u32))

(defvar *beta* (make-beta-state))

(defmacro put-bytes (d &rest bs) `(progn ,@(loop for b in bs collect `(usb-dev-put ,d ,b))))

(defun alpha-describe (d type index)
  (declare (type usb-dev d) (type u32 type index))
  (setq *alpha-last-speed* (usb-dev-speed d))
  (cond
    ;; Device descriptor (18 bytes): USB 2.0, VID 1234h, PID 0001h
    ((= type +usb-desc-device+)
     (put-bytes d 18 1 #x00 #x02 0 0 0 64 #x34 #x12 #x01 #x00 #x00 #x01 1 0 0 1))
    ;; Config (9) + Interface (9) + EP1 OUT Bulk (7) + EP1 IN Bulk (7) + EP2 IN Intr (7) = 39 bytes
    ((= type +usb-desc-config+)
     (put-bytes d 9 2 39 0 1 1 0 #x80 50
                  9 4 0 0 3 #xFF 0 0 0
                  7 5 #x01 2 64 0 0
                  7 5 #x81 2 64 0 0
                  7 5 #x82 3 16 0 1))
    ((and (= type +usb-desc-string+) (= index 1))
     (put-bytes d 12 3 #x41 0 #x6C 0 #x70 0 #x68 0 #x61 0)))
  nil)

(defun alpha-asked (d lo hi)
  (declare (type usb-dev d) (type u32 lo hi) (ignore hi))
  (when (= (usb-setup-brequest lo) #x55)
    (put-bytes d #xA1 #xA2 #xA3 #xA4))
  nil)

(defun alpha-told (hc d lo hi a n)
  (declare (type usb-hc hc) (type usb-dev d) (type u32 lo hi n) (type u64 a) (ignore d lo hi))
  (setq *alpha-told-n* n
        *alpha-told-b0* (if (> n 0) (usb-hc-rd8 hc a) 0)
        *alpha-told-b3* (if (>= n 4) (usb-hc-rd8 hc (+ a 3)) 0))
  nil)

(defun alpha-in (hc d ep a max)
  (declare (type usb-hc hc) (type usb-dev d) (type u32 ep max) (type u64 a) (ignore d))
  (cond
    ((= ep 1)
     (setq *alpha-in-calls* (1+ *alpha-in-calls*))
     (cond
       ((/= *alpha-in-stall* 0) +usb-stall+)
       ((>= *alpha-tx-pos* *alpha-tx-len*) +usb-nak+)
       (t (let ((n (min max (- *alpha-tx-len* *alpha-tx-pos*))))
            (declare (type u32 n))
            (dotimes (i n) (usb-hc-wr8 hc (+ a i) (aref *alpha-tx* (+ *alpha-tx-pos* i))))
            (setq *alpha-tx-pos* (+ *alpha-tx-pos* n))
            (if (= *alpha-tx-pos* *alpha-tx-len*) (logior n +usb-end+) n)))))
    ((= ep 2)
     (if (= *alpha-irq-len* 0)
         +usb-nak+
         (let ((n (min max *alpha-irq-len*)))
           (declare (type u32 n))
           (dotimes (i n) (usb-hc-wr8 hc (+ a i) (aref *alpha-irq* i)))
           (setq *alpha-irq-len* 0)
           n)))
    (t +usb-nak+)))

(defun alpha-out (hc d ep a n)
  (declare (type usb-hc hc) (type usb-dev d) (type u32 ep n) (type u64 a) (ignore d))
  (cond
    ((/= ep 1) 1)
    ((/= *alpha-out-nak* 0) 0)
    (t (when (< *alpha-out-calls* 8)
         (setf (aref *alpha-out-lens* *alpha-out-calls*) n))
       (setq *alpha-out-calls* (1+ *alpha-out-calls*))
       (when (= n 0) (setq *alpha-out-zlp* (1+ *alpha-out-zlp*)))
       (dotimes (i n)
         (when (< *alpha-rx-n* 64)
           (setf (aref *alpha-rx* *alpha-rx-n*) (usb-hc-rd8 hc (+ a i))
                 *alpha-rx-n* (1+ *alpha-rx-n*))))
       1)))

(defun alpha-reset (d)
  (declare (type usb-dev d))
  (setq *alpha-resets* (1+ *alpha-resets*)
        *alpha-last-speed* (usb-dev-speed d))
  nil)

;; Second device (beta): stateful (:state beta-state, bound via (dev-beta :of *beta*) in DEFINE-USB-DEVICES)
(defun beta-describe (st d type index)
  (declare (type beta-state st) (type usb-dev d) (type u32 type index) (ignore index))
  (setf (bs-last-speed st) (usb-dev-speed d))
  (cond
    ;; Device descriptor (18 bytes): USB 3.0, VID 5678h, PID 0002h
    ((= type +usb-desc-device+)
     (put-bytes d 18 1 #x00 #x03 0 0 0 9 #x78 #x56 #x02 #x00 #x00 #x01 0 0 0 1))
    ((= type +usb-desc-config+)
     (put-bytes d 9 2 25 0 1 1 0 #x80 10
                  9 4 0 0 1 #xFF 0 0 0
                  7 5 #x81 2 0 4 0)))
  nil)

(defun beta-told (st hc d lo hi a n)
  (declare (type beta-state st) (type usb-hc hc) (type usb-dev d) (type u32 lo hi n) (type u64 a)
           (ignore hc d lo hi a n))
  (setf (bs-told-calls st) (1+ (bs-told-calls st)))
  nil)

(defun beta-in (st hc d ep a max)
  (declare (type beta-state st) (type usb-hc hc) (type usb-dev d) (type u32 ep max) (type u64 a) (ignore d))
  (if (and (= ep 1) (= (bs-ready st) 1))
      (let ((n (min max 8)))
        (declare (type u32 n))
        (dotimes (i n) (usb-hc-wr8 hc (+ a i) (+ #xB0 i)))
        (setf (bs-ready st) 0)
        n)
      +usb-nak+))

(defun beta-reset (st d)
  (declare (type beta-state st) (type usb-dev d))
  (setf (bs-resets st) (1+ (bs-resets st))
        (bs-last-speed st) (usb-dev-speed d))
  nil)

(defusb-device dev-alpha
  :describe alpha-describe
  :asked alpha-asked
  :told alpha-told
  :in alpha-in
  :out alpha-out
  :reset alpha-reset)

(defusb-device dev-beta
  :state beta-state
  :describe beta-describe
  :told beta-told
  :in beta-in
  :reset beta-reset)

(define-usb-devices dev-alpha (dev-beta :of *beta*))

;;; ---- Tegra XUSB register layout ([T210TRM] 22.16.11: 20h, 800h, C00h, 610h) ----

(define-xhci-layout tegra-xhci :caplength #x20 :rtsoff #x800 :dboff #xC00 :xcap #x610)

;;; ---- Guest driver ring helpers --------------------------------------------------------------

(defvar *cmd-i* 0)
(defvar *cmd-c* 1)
(defvar *ev-i* 0)
(defvar *ev-c* 1)

;; Transfer ring cursors (array of 8 rings: index, cycle, base, usable-len)
(defvar *tr-base* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *tr-len*  (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *tr-idx*  (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *tr-cyc*  (make-array 8 :element-type 'u32 :initial-element 1))

(defun tr-init (id base count)
  (zero base (* 4 count))
  (setf (aref *tr-base* id) base
        (aref *tr-len* id) (1- count)
        (aref *tr-idx* id) 0
        (aref *tr-cyc* id) 1))

(defun tr-push (id d0 d1 d2 d3)
  "enqueue one TRB on transfer ring ID, inserting a Link TRB with TC at ring end; return TRB bus address"
  (let* ((base (aref *tr-base* id))
         (idx (aref *tr-idx* id))
         (cyc (aref *tr-cyc* id))
         (addr (+ base (* 16 idx))))
    (put addr d0 d1 d2 (logior d3 cyc))
    (setq idx (1+ idx))
    (when (= idx (aref *tr-len* id))
      (put (+ base (* 16 idx)) base 0 0 (logior (ash +trb-link+ 10) 2 cyc))
      (setq idx 0 cyc (logxor cyc 1)))
    (setf (aref *tr-idx* id) idx (aref *tr-cyc* id) cyc)
    addr))

(defun tr-cur-addr (id) (+ (aref *tr-base* id) (* 16 (aref *tr-idx* id))))
(defun tr-cur-cyc (id) (aref *tr-cyc* id))

(defun cmd-push (d0 d1 d2 d3)
  (let ((addr (+ #x2000 (* 16 *cmd-i*))))
    (put addr d0 d1 d2 (logior d3 *cmd-c*))
    (setq *cmd-i* (1+ *cmd-i*))
    (when (= *cmd-i* 15)
      (put #x20F0 #x2000 0 0 (logior (ash +trb-link+ 10) 2 *cmd-c*))
      (setq *cmd-i* 0 *cmd-c* (logxor *cmd-c* 1)))
    addr))

(defun ring-cmd () (w32 #x2000 0))
(defun ring-ep (slot dci) (w32 (+ #x2000 (* 4 slot)) dci))

(defun ev-ready-p ()
  (let ((a (+ #x4000 (* 16 *ev-i*))))
    (= (logand (m32 (+ a 12)) 1) *ev-c*)))

(defun pop-ev ()
  "pop next event from event ring (returning (d0 d1 d2 d3-no-cycle)), advancing ERDP with EHB/IP cleared"
  (let* ((a (+ #x4000 (* 16 *ev-i*)))
         (d3 (m32 (+ a 12))))
    (unless (= (logand d3 1) *ev-c*)
      (error "pop-ev: no event ready at index ~D (want cycle ~D)" *ev-i* *ev-c*))
    (let ((ev (list (m32 a) (m32 (+ a 4)) (m32 (+ a 8)) (logand d3 #xFFFFFFFE))))
      (setq *ev-i* (1+ *ev-i*))
      (when (= *ev-i* 64) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1)))
      (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8))
      (w32 #x103C 0)
      (w32 #x1020 3)
      ev)))

(defun ev-type (ev) (ldb (byte 6 10) (fourth ev)))
(defun ev-cc (ev) (ldb (byte 8 24) (third ev)))
(defun ev-len (ev) (logand (third ev) #xFFFFFF))
(defun ev-slot (ev) (ldb (byte 8 24) (fourth ev)))
(defun ev-ep (ev) (ldb (byte 5 16) (fourth ev)))

(defun driver-init ()
  "reset controller, set up DCBAA (1000h), Command Ring (2000h), Event Ring (4000h, 64 TRBs), run"
  (xhci-set-ports *x* 2 2)                ; ports 1-2 USB3, ports 3-4 USB2
  (xhci-set-memory *x* +mem+ #x1FFFF #x20000)
  (xhci-detach *x* 1) (xhci-detach *x* 2) (xhci-detach *x* 3) (xhci-detach *x* 4)
  (xhci-reset *x*)
  (zero #x1000 #x3000)
  (setq *cmd-i* 0 *cmd-c* 1 *ev-i* 0 *ev-c* 1)
  (w32 #x78 8)                            ; MaxSlotsEn = 8
  (w32 #x70 #x1000) (w32 #x74 0)          ; DCBAAP = 1000h
  (w32 #x58 #x2001) (w32 #x5C 0)          ; CRCR = 2000h | RCS=1
  (put #x3000 #x4000 0 64 0)              ; ERST[0] = 4000h, 64 TRBs
  (w32 #x1028 1) (w32 #x1030 #x3000) (w32 #x1034 0)
  (w32 #x1038 #x4000) (w32 #x103C 0)
  (w32 #x1020 2) (w32 #x1024 0)           ; IMAN.IE=1, IMOD=0
  (w32 #x40 #xD))                         ; USBCMD: RS | INTE | HSEE

(defun build-addr-ctx (port speed ep0-ring mps)
  (zero #x5000 64)
  (put #x5000 0 3)                        ; Drop=0, Add=A0|A1
  (put #x5020 (logior (ash 1 27) (ash speed 20)) (ash port 16) 0 0)
  (put #x5040 0 (logior (ash mps 16) (ash +ep-type-ctrl+ 3) (ash 3 1))
       (logior ep0-ring 1) 0 8))

(defun run-ep0-get (slot ring-id setup-lo setup-hi buf len isp)
  (tr-push ring-id setup-lo setup-hi 8 (logior (ash +trb-setup+ 10) (ash 3 16) #x40)) ; IDT=1, TRT=3 (IN)
  (let ((data-a (tr-push ring-id buf 0 len (logior (ash +trb-data+ 10) (ash 1 16) (if (= isp 1) 4 0)))))
    (let ((stat-a (tr-push ring-id 0 0 0 (logior (ash +trb-status+ 10) #x20)))) ; DIR=0 (OUT), IOC=1
      (ring-ep slot 1)
      (list data-a stat-a))))

(defun xhci-devices-main ()
  ;; ==== 1. Full guest driver walkthrough: attach two devices, enumerate, transfer, wake, stall, detach ====
  (driver-init)
  ;; Attach dev-alpha (High-Speed) on USB 2 port 3, and dev-beta (SuperSpeed) on USB 3 port 1
  (xhci-attach *x* 3 +xhci-speed-high+ (usb-device-id dev-alpha))
  (let ((ev (pop-ev)))
    (check "4.19.1, 6.4.2.3 attach dev-alpha on USB 2 port 3: PSCE Port ID=3, PORTSC CCS|PP|Polling|HS|CSC"
           (list (ev-type ev) (ev-cc ev) (ldb (byte 8 24) (first ev))
                 (r32 #x460) (logand (r32 #x44) +s-pcd+))
           (list +trb-event-psc+ +cc-success+ 3 #x20EE1 +s-pcd+)))
  (w32 #x44 +s-pcd+)                      ; clear USBSTS.PCD
  ;; Reset USB 2 port 3 (clearing CSC and setting PR): port becomes Enabled in U0 with PRC and PSCE
  (w32 #x460 (logior +p-csc+ +p-pr+))
  (let ((ev (pop-ev)))
    (check "4.19.1, 5.4.8 USB 2 port 3 reset: PED=1, PLS=U0, PRC=1, PSCE posted"
           (list (ev-type ev) (ldb (byte 8 24) (first ev)) (r32 #x460))
           (list +trb-event-psc+ 3 #x200E03)))
  (w32 #x460 +p-prc+)                     ; clear PRC

  ;; Attach second device dev-beta (SuperSpeed) on USB 3 port 1 -> auto-enabled in U0 ([XHCI] 4.19.1.2)
  (xhci-attach *x* 1 +xhci-speed-super+ (usb-device-id dev-beta))
  (let ((ev (pop-ev)))
    (check "4.19.1.2 attach dev-beta on USB 3 port 1: auto-enabled PED=1, PLS=U0, Speed=SS, PSCE Port ID=1"
           (list (ev-type ev) (ldb (byte 8 24) (first ev)) (r32 #x440))
           (list +trb-event-psc+ 1 #x21203)))
  (w32 #x440 +p-csc+)

  ;; Enable Slot 1 and Slot 2 ([XHCI] 4.6.3)
  (cmd-push 0 0 0 (ash 9 10))
  (cmd-push 0 0 0 (ash 9 10))
  (ring-cmd)
  (let ((e1 (pop-ev)) (e2 (pop-ev)))
    (check "4.6.3 Enable Slot: slots 1 and 2 allocated"
           (list (ev-cc e1) (ev-slot e1) (ev-cc e2) (ev-slot e2))
           (list +cc-success+ 1 +cc-success+ 2)))

  ;; Address Device for Slot 1 (port 3, alpha) and Slot 2 (port 1, beta) ([XHCI] 4.6.5)
  (put (+ #x1000 8) #x6000 0)              ; DCBAA[1] = 6000h
  (put (+ #x1000 16) #x6800 0)            ; DCBAA[2] = 6800h
  (tr-init 0 #x7000 16)                    ; Slot 1 EP0 ring
  (tr-init 4 #x8000 16)                    ; Slot 2 EP0 ring
  (build-addr-ctx 3 +xhci-speed-high+ #x7000 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (let ((ev (pop-ev)))
    (check "4.6.5 Address Device slot 1 (port 3): Success, Slot State=Addressed(2), Addr=1, EP0 State=Running(1)"
           (list (ev-cc ev) (ev-slot ev)
                 (ldb (byte 5 27) (m32 #x600C)) (logand (m32 #x600C) #xFF)
                 (logand (m32 #x6020) 7))
           (list +cc-success+ 1 2 1 1)))

  ;; Linux "new scheme" enumeration on Slot 2 (port 1, dev-beta): BSR=1 -> Default -> read 8B desc -> Evaluate -> BSR=0 ([XHCI] 4.6.5)
  (build-addr-ctx 1 +xhci-speed-super+ #x8000 512)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 11 10) (ash 1 9))) ; BSR=1
  (ring-cmd)
  (let ((ev (pop-ev)))
    (check "4.6.5 Address Device slot 2 BSR=1: Success, Slot State=Default(1), Addr=0, EP0 Running(1)"
           (list (ev-cc ev) (ev-slot ev)
                 (ldb (byte 5 27) (m32 #x680C)) (logand (m32 #x680C) #xFF)
                 (logand (m32 #x6820) 7))
           (list +cc-success+ 2 1 0 1)))
  ;; Read first 8 bytes of device descriptor while slot 2 is in Default state (addr 0)
  (zero #x9180 8)
  (run-ep0-get 2 4 #x01000680 #x00080000 #x9180 8 1)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "4.6.5 EP0 GET_DESCRIPTOR(8B) on dev-beta in Default state (BSR=1): bMaxPacketSize0=9"
           (list (ev-cc ev) (m32 #x9180) (m8 #x9187))
           (list +cc-success+ #x03000112 9)))
  ;; Evaluate Context in Default state + Reset Device & second BSR=1 in Default state -> Context State Error ([XHCI] 4.6.5, 4.6.7, 4.6.11)
  (zero #x5000 32)
  (put #x5000 0 2)
  (put #x5040 0 (logior (ash 512 16) (ash +ep-type-ctrl+ 3)) 0 0 0)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 13 10))) ; Evaluate Context in Default -> Success
  (cmd-push 0 0 0 (logior (ash 2 24) (ash 17 10)))     ; Reset Device in Default -> Context State Error (4.6.11)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 11 10) (ash 1 9))) ; BSR=1 again in Default -> Context State Error (4.6.5)
  (ring-cmd)
  (let ((e-eval (pop-ev)) (e-rst (pop-ev)) (e-bsr (pop-ev)))
    (check "4.6.7, 4.6.11, 4.6.5 Default state: Evaluate=Success, Reset Device=Context State Error(19), BSR=1=Context State Error(19)"
           (list (ev-cc e-eval) (ev-cc e-rst) (ev-cc e-bsr))
           (list +cc-success+ +cc-context-state+ +cc-context-state+)))
  ;; Complete Linux "new scheme": Address Device BSR=0 transitions Default -> Addressed, preserving EP0 ring position
  (build-addr-ctx 1 +xhci-speed-super+ #x8000 512)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 11 10))) ; BSR=0
  (ring-cmd)
  (let ((ev (pop-ev)))
    (check "4.6.5 Address Device slot 2 BSR=0 from Default: Success, Slot State=Addressed(2), Addr=2"
           (list (ev-cc ev) (ev-slot ev)
                 (ldb (byte 5 27) (m32 #x680C)) (logand (m32 #x680C) #xFF)
                 (logand (m32 #x6828) #xFFFFFFF0))
           (list +cc-success+ 2 2 2 (tr-cur-addr 4))))

  ;; Evaluate Context: update Slot 1 EP0 Max Packet Size to 64 ([XHCI] 4.6.7)
  (zero #x5000 32)
  (put #x5000 0 2)                        ; Add = A1 (EP0)
  (put #x5040 0 (logior (ash 64 16) (ash +ep-type-ctrl+ 3)) 0 0 0)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 13 10)))
  (ring-cmd)
  (let ((ev (pop-ev)))
    (check "4.6.7 Evaluate Context slot 1 EP0 MPS=64"
           (list (ev-cc ev) (ldb (byte 16 16) (m32 #x6024)))
           (list +cc-success+ 64)))

  ;; ==== 2. Control transfers on BOTH devices (verifying doorbell deferral + multi-device dispatch) ====
  ;; Read 18-byte Device Descriptor of dev-alpha (Slot 1)
  (zero #x9000 16)
  (let ((addrs (run-ep0-get 1 0 #x01000680 #x00120000 #x9000 18 1)))
    (check "4.7 doorbell only marks endpoint: NO Transfer Event before microframe boundary; xhci-to-event=500 (125 us)"
           (list (ev-ready-p) (xhci-to-event *x*))
           (list nil 500))
    (tick-uframe)
    (let ((ev (pop-ev)))
      (check "4.11.2.2 EP0 GET_DESCRIPTOR(Device) on dev-alpha: Success at microframe, VID=1234h PID=0001h"
             (list (ev-type ev) (ev-cc ev) (ev-slot ev) (ev-ep ev) (first ev)
                   (m32 #x9000) (m32 #x9008))
             (list +trb-event-transfer+ +cc-success+ 1 1 (second addrs) #x02000112 #x00011234))))

  ;; Read 18-byte Device Descriptor of dev-beta (Slot 2) — proves dense CASE picks device 2!
  (zero #x9100 16)
  (run-ep0-get 2 4 #x01000680 #x00120000 #x9100 18 1)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "dense CASE dispatch: EP0 GET_DESCRIPTOR(Device) on dev-beta (port 1): VID=5678h PID=0002h"
           (list (ev-cc ev) (ev-slot ev) (m32 #x9100) (m32 #x9108))
           (list +cc-success+ 2 #x03000112 #x00025678)))

  ;; Short descriptor read on dev-alpha: ask for 64 bytes of 39-byte Config descriptor (ISP=1)
  (zero #x9200 20)
  (let ((addrs (run-ep0-get 1 0 #x02000680 #x00400000 #x9200 64 1)))
    (tick-uframe)
    (let ((e-short (pop-ev)) (e-stat (pop-ev)))
      (check "4.10.1.1 EP0 short GET_DESCRIPTOR(Config, 64 -> 39 bytes): Short Packet (residual 25) + Status Success"
             (list (ev-cc e-short) (ev-len e-short) (first e-short)
                   (ev-cc e-stat) (first e-stat) (m8 #x9200) (m8 #x9202))
             (list +cc-short-packet+ 25 (first addrs) +cc-success+ (second addrs) 9 39))))

  ;; Vendor Control IN (asked) and Vendor Control OUT with Immediate Data (IDT=1)
  (zero #x9300 4)
  (run-ep0-get 1 0 #x000055C0 #x00040000 #x9300 4 1) ; bmReqType=C0h (Vendor IN), bReq=55h, wLen=4
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "defusb-device :asked (vendor IN 4 bytes)"
           (list (ev-cc ev) (m32 #x9300))
           (list +cc-success+ #xA4A3A2A1)))

  ;; Vendor Control OUT with IDT=1 (4 bytes immediate inside Data Stage TRB)
  (tr-push 0 #x00006640 #x00040000 8 (logior (ash +trb-setup+ 10) (ash 2 16) #x40)) ; TRT=2 (OUT)
  (tr-push 0 #xD4D3D2D1 0 4 (logior (ash +trb-data+ 10) #x40)) ; DIR=0 (OUT), IDT=1, len=4
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20)) ; DIR=1 (IN), IOC=1
  (ring-ep 1 1)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "6.4.1.2.2 EP0 OUT Data Stage with IDT=1: :told saw 4 immediate bytes D1..D4"
           (list (ev-cc ev) *alpha-told-n* *alpha-told-b0* *alpha-told-b3*)
           (list +cc-success+ 4 #xD1 #xD4)))

  ;; SET_CONFIGURATION(1) on Slot 1 and Slot 2
  (tr-push 0 #x00010900 0 8 (logior (ash +trb-setup+ 10) #x40))
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tr-push 4 #x00010900 0 8 (logior (ash +trb-setup+ 10) #x40))
  (tr-push 4 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 2 1)
  (tick-uframe)
  (let ((e1 (pop-ev)) (e2 (pop-ev)))
    (check "SET_CONFIGURATION(1) on both devices"
           (list (ev-cc e1) (ev-cc e2))
           (list +cc-success+ +cc-success+)))

  ;; ==== 3. Configure Endpoint: Slot 1 (EP1 OUT DCI2, EP1 IN DCI3, EP2 IN Intr DCI5) & Slot 2 (EP1 IN DCI3) ====
  (tr-init 1 #x7200 8)                    ; Slot 1 EP1 OUT (7 usable + Link TRB)
  (tr-init 2 #x7400 8)                    ; Slot 1 EP1 IN
  (tr-init 3 #x7600 8)                    ; Slot 1 EP2 IN (Interrupt)
  (tr-init 5 #x8200 8)                    ; Slot 2 EP1 IN
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 2) (ash 1 3) (ash 1 5))) ; A0 | A2 | A3 | A5
  (put #x5020 (logior (ash 5 27) (ash +xhci-speed-high+ 20)) (ash 3 16) 0 0)
  (put (+ #x5020 (* 32 2)) 0 (logior (ash 64 16) (ash +ep-type-bulk-out+ 3) (ash 3 1)) (logior #x7200 1) 0 64)
  (put (+ #x5020 (* 32 3)) 0 (logior (ash 64 16) (ash +ep-type-bulk-in+ 3) (ash 3 1)) (logior #x7400 1) 0 64)
  (put (+ #x5020 (* 32 5)) (ash 4 16) (logior (ash 16 16) (ash +ep-type-intr-in+ 3) (ash 3 1)) (logior #x7600 1) 0 16)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 12 10)))
  (ring-cmd)
  (let ((ev (pop-ev)))
    (check "4.6.6 Configure Endpoint slot 1 (Bulk OUT/IN + Intr IN): Success, Slot State=Configured(3)"
           (list (ev-cc ev) (ldb (byte 5 27) (m32 #x600C))
                 (logand (m32 (+ #x6000 (* 32 2))) 7)
                 (logand (m32 (+ #x6000 (* 32 3))) 7)
                 (logand (m32 (+ #x6000 (* 32 5))) 7))
           (list +cc-success+ 3 1 1 1)))

  ;; Configure Slot 2 EP1 IN (DCI 3)
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 3)))
  (put #x5020 (logior (ash 3 27) (ash +xhci-speed-super+ 20)) (ash 1 16) 0 0)
  (put (+ #x5020 (* 32 3)) 0 (logior (ash 1024 16) (ash +ep-type-bulk-in+ 3) (ash 3 1)) (logior #x8200 1) 0 512)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 12 10)))
  (ring-cmd)
  (check "4.6.6 Configure Endpoint slot 2 (Bulk IN): Success" (ev-cc (pop-ev)) +cc-success+)

  ;; ==== 4. Bulk OUT: Normal + Chained TRBs (CH=1) + Immediate Data (IDT=1) + Link TRB wrap ====
  (setq *alpha-rx-n* 0)
  (put #x9400 #x04030201 #x08070605)      ; 8 bytes at 9400h
  (put #x9500 #x0C0B0A09)                 ; 4 bytes at 9500h
  ;; Chained 2-TRB Bulk OUT TD: 8 bytes (CH=1) + 4 bytes (CH=0, IOC=1)
  (tr-push 1 #x9400 0 8 (logior (ash +trb-normal+ 10) #x10))       ; CH=1
  (tr-push 1 #x9500 0 4 (logior (ash +trb-normal+ 10) #x20))       ; IOC=1
  ;; Immediate Data Bulk OUT TRB: 4 bytes (IDT=1, IOC=1)
  (tr-push 1 #x100F0E0D 0 4 (logior (ash +trb-normal+ 10) #x60))   ; IDT=1 | IOC=1
  (ring-ep 1 2)
  (check "Bulk OUT doorbell does not run inline" (list *alpha-rx-n* (ev-ready-p)) '(0 nil))
  (tick-uframe)
  (let ((e1 (pop-ev)) (e2 (pop-ev)))
    (check "6.4.1.1 Bulk OUT chained (8+4) + IDT (4) = 16 bytes 01h..10h received in order"
           (list (ev-cc e1) (ev-cc e2) *alpha-rx-n*
                 (aref *alpha-rx* 0) (aref *alpha-rx* 7) (aref *alpha-rx* 8) (aref *alpha-rx* 12) (aref *alpha-rx* 15))
           (list +cc-success+ +cc-success+ 16 #x01 #x08 #x09 #x0D #x10)))

  ;; Push 6 more Bulk OUT IDT TRBs to force Transfer Ring Link TRB + cycle bit toggle (ring len = 7!)
  (dotimes (k 6)
    (tr-push 1 (+ #x20 k) 0 1 (logior (ash +trb-normal+ 10) #x60)))
  (ring-ep 1 2)
  (tick-uframe)
  (let ((ccs (loop repeat 6 collect (ev-cc (pop-ev)))))
    (check "4.9.2, 6.4.4.1 Bulk OUT Transfer Ring Link TRB wrap + cycle bit toggle (6 TRBs across wrap)"
           (list ccs (tr-cur-cyc 1) (aref *alpha-rx* 16) (aref *alpha-rx* 21))
           (list (list 1 1 1 1 1 1) 0 #x20 #x25)))

  ;; ==== 5. Bulk IN with NAK -> sleep -> XHCI-WAKE -> microframe completion (and second device Beta) ====
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 0)
  (zero #x9600 8)
  (let ((trb-a (tr-push 2 #x9600 0 16 (logior (ash +trb-normal+ 10) #x24)))) ; ISP=1 | IOC=1
    (ring-ep 1 3)
    (tick-uframe)
    (check "Bulk IN with NAK: no event, endpoint sleeps (dequeue pointer unchanged)"
           (list (ev-ready-p) (logand (m32 (+ #x6000 (* 32 3) 8)) #xFFFFFFF0))
           (list nil trb-a))
    ;; Advance 3 more microframes while sleeping: still NO polling / NO event
    (dotimes (k 3) (tick-uframe))
    (check "sleeping endpoint is NOT polled on idle microframes" (ev-ready-p) nil)
    ;; Prepare 10 bytes on dev-alpha and wake EP1 IN (#x81) via XHCI-WAKE
    (dotimes (i 10) (setf (aref *alpha-tx* i) (+ #x50 i)))
    (setq *alpha-tx-pos* 0 *alpha-tx-len* 10)
    (xhci-wake *x* 3 #x81)
    ;; Verify Aogo's condition: XHCI-WAKE does NOT post event or touch registers/rings before next microframe
    (check "XHCI-WAKE touches only wake marks: no event before next microframe; xhci-to-event=500 (125 us)"
           (list (ev-ready-p) (xhci-to-event *x*))
           (list nil 500))
    (tick-uframe)
    (let ((ev (pop-ev)))
      (check "4.10.1.1 XHCI-WAKE runs Bulk IN at next microframe: Short Packet (10 of 16, residual 6)"
             (list (ev-cc ev) (ev-len ev) (ev-slot ev) (ev-ep ev) (m32 #x9600) (m8 #x9609))
             (list +cc-short-packet+ 6 1 3 #x53525150 #x59))))

  ;; Second device (dev-beta on port 1) Bulk IN with NAK + XHCI-WAKE
  (setf (bs-ready *beta*) 0)
  (zero #x9700 8)
  (tr-push 5 #x9700 0 8 (logior (ash +trb-normal+ 10) #x20))
  (ring-ep 2 3)
  (tick-uframe)
  (check "dev-beta (port 1) Bulk IN NAK sleeps" (ev-ready-p) nil)
  (setf (bs-ready *beta*) 1)
  (xhci-wake *x* 1 #x81)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "dev-beta (port 1) Bulk IN after XHCI-WAKE: 8 bytes B0h..B7h"
           (list (ev-cc ev) (ev-slot ev) (ev-ep ev) (m32 #x9700) (m32 #x9704))
           (list +cc-success+ 2 3 #xB3B2B1B0 #xB7B6B5B4)))

  ;; ==== 6. Interrupt IN with Chained TD + Short Packet skip + Event Data TRB (ED=1) ====
  (dotimes (i 6) (setf (aref *alpha-irq* i) (+ #xC0 i)))
  (setq *alpha-irq-len* 6)
  (zero #x9800 16)
  ;; Chained TD: Normal (8B, CH=1, ISP=1) -> Normal (8B, CH=1) -> Event Data (0xCAFEBABE, IOC=1)
  ;; [XHCI] 4.10.1.1: ISP=1 on short TRB AND IOC=1 on Event Data TRB yields TWO Short Packet events.
  (let ((t1 (tr-push 3 #x9800 0 8 (logior (ash +trb-normal+ 10) #x14))))       ; CH=1 | ISP=1
    (tr-push 3 #x9820 0 8 (logior (ash +trb-normal+ 10) #x10))                ; CH=1 (must be skipped!)
    (tr-push 3 #xCAFEBABE #x00000001 0 (logior (ash +trb-event-data+ 10) #x20)) ; Event Data, IOC=1
    (ring-ep 1 5)
    (tick-uframe)
    (let ((e1 (pop-ev)) (e2 (pop-ev)))
      (check "4.10.1.1, 6.4.4.2 Intr IN chained short + Event Data: short (res 2) + ED (6B)"
             (list (ev-cc e1) (ev-len e1) (ldb (byte 1 2) (fourth e1)) (first e1)
                   (ev-cc e2) (ev-len e2) (ldb (byte 1 2) (fourth e2)) (first e2) (second e2)
                   (m32 #x9800) (m32 #x9820) (logand (m32 (+ #x6000 (* 32 5) 8)) #xFFFFFFF0))
             (list +cc-short-packet+ 2 0 t1
                   +cc-short-packet+ 6 1 #xCAFEBABE 1
                   #xC3C2C1C0 0 (tr-cur-addr 3)))))

  ;; ==== 6b. Chained IN & Chained OUT ending at an exact TRB boundary (+USB-END+ and ZLP) ====
  ;; Chained Bulk IN: device packet is exactly 8 bytes (= TRB1 length) and returns (logior 8 +usb-end+).
  ;; Case A (with Event Data): TRB1 (8B, CH=1, ISP=1) -> TRB2 (8B, CH=1) -> Event Data (IOC=1) -> two events.
  (dotimes (i 8) (setf (aref *alpha-tx* i) (+ #x40 i)))
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 8 *alpha-in-calls* 0)
  (zero #x9840 16)
  (let ((t1 (tr-push 2 #x9840 0 8 (logior (ash +trb-normal+ 10) #x14))))       ; CH=1 | ISP=1
    (tr-push 2 #x9860 0 8 (logior (ash +trb-normal+ 10) #x10))                ; CH=1 (skipped via +USB-END+)
    (tr-push 2 #x11223344 0 0 (logior (ash +trb-event-data+ 10) #x20))        ; Event Data, IOC=1
    (ring-ep 1 3)
    (tick-uframe)
    (let ((e1 (pop-ev)) (e2 (pop-ev)))
      (check "4.10.1.1 chained Bulk IN +USB-END+ + Event Data: short (res 0) + ED (8B), 1 :in"
             (list (ev-cc e1) (ev-len e1) (first e1)
                   (ev-cc e2) (ev-len e2) (ldb (byte 1 2) (fourth e2)) (first e2)
                   *alpha-in-calls* (m32 #x9840) (m32 #x9844) (m32 #x9860)
                   (logand (m32 (+ #x6000 (* 32 3) 8)) #xFFFFFFF0))
             (list +cc-short-packet+ 0 t1
                   +cc-short-packet+ 8 1 #x11223344
                   1 #x43424140 #x47464544 0 (tr-cur-addr 2)))))

  ;; Case B (without Event Data, ISP=0 on TRB1, IOC=1 on TRB2): TRB1 (8B, CH=1) -> TRB2 (8B, CH=0, IOC=1)
  (dotimes (i 8) (setf (aref *alpha-tx* i) (+ #x50 i)))
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 8 *alpha-in-calls* 0)
  (zero #x9880 16)
  (tr-push 2 #x9880 0 8 (logior (ash +trb-normal+ 10) #x10))       ; CH=1, ISP=0
  (let ((t2 (tr-push 2 #x98A0 0 8 (logior (ash +trb-normal+ 10) #x20)))) ; CH=0, IOC=1
    (ring-ep 1 3)
    (tick-uframe)
    (let ((ev (pop-ev)))
      (check "4.10.1.1 chained Bulk IN exact TRB boundary (+USB-END+) without Event Data: Short Packet residual=8, 1 :in call"
             (list (ev-cc ev) (ev-len ev) (first ev) *alpha-in-calls* (m32 #x9880) (m32 #x98A0))
             (list +cc-short-packet+ 8 t2 1 #x53525150 0))))

  ;; Case C (without Event Data, ISP=1 on TRB1 AND IOC=1 on last TRB2): two Short Packet events ([XHCI] 4.10.1.1.2)
  (dotimes (i 5) (setf (aref *alpha-tx* i) (+ #x70 i)))
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 5 *alpha-in-calls* 0)
  (zero #x9880 16)
  (let ((t1 (tr-push 2 #x9880 0 8 (logior (ash +trb-normal+ 10) #x14)))       ; CH=1, ISP=1
        (t2 (tr-push 2 #x98A0 0 8 (logior (ash +trb-normal+ 10) #x20))))      ; CH=0, IOC=1
    (ring-ep 1 3)
    (tick-uframe)
    (let ((e1 (pop-ev)) (e2 (pop-ev)))
      (check "4.10.1.1.2 chained Bulk IN short (ISP=1 TRB1, IOC=1 TRB2): two Short events (res 3)"
             (list (ev-cc e1) (ev-len e1) (first e1)
                   (ev-cc e2) (ev-len e2) (first e2)
                   *alpha-in-calls* (m32 #x9880) (m32 #x98A0))
             (list +cc-short-packet+ 3 t1
                   +cc-short-packet+ 3 t2
                   1 #x73727170 0))))

  ;; Chained Bulk OUT ending at exact TRB boundaries: 8B (CH=1) + 8B (CH=1) + 0B ZLP (CH=0, IOC=1)
  (setq *alpha-rx-n* 0 *alpha-out-calls* 0 *alpha-out-zlp* 0)
  (put #x98C0 #x64636261 #x68676665)
  (put #x98E0 #x6C6B6A69 #x706F6E6D)
  (tr-push 1 #x98C0 0 8 (logior (ash +trb-normal+ 10) #x10))       ; CH=1, 8B
  (tr-push 1 #x98E0 0 8 (logior (ash +trb-normal+ 10) #x10))       ; CH=1, 8B
  (tr-push 1 0 0 0 (logior (ash +trb-normal+ 10) #x20))            ; CH=0, 0B ZLP, IOC=1
  (ring-ep 1 2)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "4.10.1 chained Bulk OUT exact TRB boundaries + ZLP: 3 :out calls (8,8,0), 16B delivered in order"
           (list (ev-cc ev) *alpha-out-calls* *alpha-out-zlp*
                 (aref *alpha-out-lens* 0) (aref *alpha-out-lens* 1) (aref *alpha-out-lens* 2)
                 *alpha-rx-n* (aref *alpha-rx* 0) (aref *alpha-rx* 7) (aref *alpha-rx* 8) (aref *alpha-rx* 15))
           (list +cc-success+ 3 1 8 8 0 16 #x61 #x68 #x69 #x70)))

  ;; ==== 7. Stop Endpoint + Set TR Dequeue Pointer ([XHCI] 4.6.9, 4.6.10) ====
  ;; Queue a Bulk OUT that NAKs, stop the endpoint, skip the TRB with Set TR Dequeue, resume with a new TRB
  (setq *alpha-out-nak* 1)
  (let ((stuck-a (tr-push 1 #x000000EE 0 1 (logior (ash +trb-normal+ 10) #x60))))
    (ring-ep 1 2)
    (tick-uframe)
    (check "Bulk OUT NAK sleeps at stuck TRB" (ev-ready-p) nil)
    (cmd-push 0 0 0 (logior (ash 1 24) (ash 2 16) (ash 15 10))) ; Stop Endpoint slot 1 DCI 2
    (ring-cmd)
    (let ((e-stop (pop-ev)) (e-cmd (pop-ev)))
      (check "4.6.9 Stop Endpoint on sleeping Bulk OUT: Stopped-Len-Inv Transfer Event + Command Success, EP State=Stopped(3)"
             (list (ev-type e-stop) (ev-cc e-stop) (first e-stop)
                   (ev-type e-cmd) (ev-cc e-cmd) (logand (m32 (+ #x6000 (* 32 2))) 7))
             (list +trb-event-transfer+ +cc-stopped-len-inv+ stuck-a
                   +trb-event-command+ +cc-success+ 3)))
    ;; Advance TR dequeue past the stuck TRB using Set TR Dequeue Pointer
    (let ((next-a (tr-cur-addr 1)) (next-c (tr-cur-cyc 1)))
      (cmd-push (logior next-a next-c) 0 0 (logior (ash 1 24) (ash 2 16) (ash 16 10)))
      (ring-cmd)
      (check "4.6.10 Set TR Dequeue Pointer on Stopped endpoint: Success"
             (list (ev-cc (pop-ev)) (m32 (+ #x6000 (* 32 2) 8)))
             (list +cc-success+ (logior next-a next-c))))
    ;; Clear NAK, enqueue a good byte 77h, ring doorbell -> Stopped->Running and succeeds
    (setq *alpha-out-nak* 0)
    (let ((was-n *alpha-rx-n*))
      (tr-push 1 #x00000077 0 1 (logior (ash +trb-normal+ 10) #x60))
      (ring-ep 1 2)
      (tick-uframe)
      (check "4.8.3 doorbell resumes Stopped endpoint -> Running and delivers 77h (skipped EEh)"
             (list (ev-cc (pop-ev)) (logand (m32 (+ #x6000 (* 32 2))) 7) (aref *alpha-rx* was-n))
             (list +cc-success+ 1 #x77))))

  ;; ==== 8. Stall and recovery (Reset Endpoint + CLEAR_FEATURE + Set TR Dequeue) ([XHCI] 4.6.8, 4.10.2.1) ====
  (setq *alpha-in-stall* 1)
  (let ((stall-a (tr-push 2 #x9900 0 8 (logior (ash +trb-normal+ 10) #x20))))
    (ring-ep 1 3)
    (tick-uframe)
    (let ((ev (pop-ev)))
      (check "4.10.2.1 Bulk IN Stall: Stall Error(6), EP State=Halted(2), dequeue at stalled TRB"
             (list (ev-cc ev) (ev-len ev) (first ev) (logand (m32 (+ #x6000 (* 32 3))) 7))
             (list +cc-stall+ 8 stall-a 2)))
    ;; Set TR Dequeue while Halted MUST fail with Context State Error ([XHCI] 4.6.10)
    (cmd-push (logior (tr-cur-addr 2) (tr-cur-cyc 2)) 0 0 (logior (ash 1 24) (ash 3 16) (ash 16 10)))
    (ring-cmd)
    (check "4.6.10 Set TR Dequeue while Halted -> Context State Error(19)" (ev-cc (pop-ev)) +cc-context-state+)
    ;; Reset Endpoint transitions Halted(2) -> Stopped(3) ([XHCI] 4.6.8)
    (cmd-push 0 0 0 (logior (ash 1 24) (ash 3 16) (ash 14 10)))
    (ring-cmd)
    (check "4.6.8 Reset Endpoint: Halted -> Stopped(3)"
           (list (ev-cc (pop-ev)) (logand (m32 (+ #x6000 (* 32 3))) 7))
           (list +cc-success+ 3))
    ;; Send CLEAR_FEATURE(ENDPOINT_HALT) on EP0 for EP1 IN (#x81)
    (tr-push 0 #x00000102 #x00000081 8 (logior (ash +trb-setup+ 10) #x40))
    (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
    (ring-ep 1 1)
    (tick-uframe)
    (check "CLEAR_FEATURE(ENDPOINT_HALT) on EP0: Success" (ev-cc (pop-ev)) +cc-success+)
    ;; Set TR Dequeue past the stalled TRB, clear device stall, verify Bulk IN works again
    (cmd-push (logior (tr-cur-addr 2) (tr-cur-cyc 2)) 0 0 (logior (ash 1 24) (ash 3 16) (ash 16 10)))
    (ring-cmd)
    (check "Set TR Dequeue after Reset Endpoint: Success" (ev-cc (pop-ev)) +cc-success+)
    (setq *alpha-in-stall* 0)
    (dotimes (i 4) (setf (aref *alpha-tx* i) (+ #x30 i)))
    (setq *alpha-tx-pos* 0 *alpha-tx-len* 4)
    (zero #x9900 4)
    (tr-push 2 #x9900 0 4 (logior (ash +trb-normal+ 10) #x20))
    (ring-ep 1 3)
    (tick-uframe)
    (check "Bulk IN recovered after Stall + Reset Endpoint: 4 bytes 30h..33h"
           (list (ev-cc (pop-ev)) (m32 #x9900))
           (list +cc-success+ #x33323130)))

  ;; EP0 Stall on unsupported descriptor + recovery
  (let ((addrs (run-ep0-get 1 0 #x03630680 #x00080000 #x9920 8 1))) ; String index 99 (missing)
    (tick-uframe)
    (let ((ev (pop-ev)))
      (check "4.10.2.1 EP0 Stall on unknown descriptor: Stall Error(6), EP0 State=Halted(2)"
             (list (ev-cc ev) (first ev) (logand (m32 #x6020) 7))
             (list +cc-stall+ (first addrs) 2)))
    (cmd-push 0 0 0 (logior (ash 1 24) (ash 1 16) (ash 14 10)))
    (cmd-push (logior (tr-cur-addr 0) (tr-cur-cyc 0)) 0 0 (logior (ash 1 24) (ash 1 16) (ash 16 10)))
    (ring-cmd)
    (check "EP0 recovery via Reset Endpoint + Set TR Dequeue"
           (list (ev-cc (pop-ev)) (ev-cc (pop-ev)))
           (list +cc-success+ +cc-success+)))

  ;; ==== 9. Detach in the middle of a sleeping Bulk IN transfer ====
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 0)
  (let ((in-a (tr-push 2 #x9A00 0 16 (logior (ash +trb-normal+ 10) #x20))))
    (ring-ep 1 3)
    (tick-uframe)
    (check "Bulk IN sleeping before detach" (ev-ready-p) nil)
    (xhci-detach *x* 3)
    ;; Immediate Port Status Change Event for port 3 disconnect
    (let ((e-psc (pop-ev)))
      (check "4.19.3, 6.4.2.3 detach port 3 mid-transfer: PSCE Port ID=3, PORTSC CCS=0 PED=0 RxDetect CSC=1"
             (list (ev-type e-psc) (ldb (byte 8 24) (first e-psc)) (r32 #x460))
             (list +trb-event-psc+ 3 #x202A0)))
    ;; Next microframe: sleeping Bulk IN notices disconnect -> USB Transaction Error(4) and Halted(2)
    (tick-uframe)
    (let ((e-tx (pop-ev)))
      (check "4.10.2.3 in-flight Bulk IN after detach: USB Transaction Error(4), EP Halted(2)"
             (list (ev-type e-tx) (ev-cc e-tx) (first e-tx) (logand (m32 (+ #x6000 (* 32 3))) 7))
             (list +trb-event-transfer+ +cc-transaction+ in-a 2))))

  ;; Reset Device on Slot 2 -> Configured(3) -> Default(1), then re-Address Device -> Addressed(2)
  (cmd-push 0 0 0 (logior (ash 2 24) (ash 17 10)))
  (ring-cmd)
  (check "4.6.11 Reset Device slot 2: Success, Slot State=Default(1), Addr=0, DCI 3 Disabled(0)"
         (list (ev-cc (pop-ev)) (ldb (byte 5 27) (m32 #x680C))
               (logand (m32 #x680C) #xFF) (logand (m32 (+ #x6800 (* 32 3))) 7))
         (list +cc-success+ 1 0 0))

  ;; ==== 10. Unsupported features must return spec errors (never silently Success) ====
  ;; Isochronous endpoint in Configure Endpoint -> Parameter Error(17)
  (build-addr-ctx 1 +xhci-speed-super+ #x8000 512)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 11 10)))
  (ring-cmd)
  (pop-ev)
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 3)))
  (put #x5020 (logior (ash 3 27) (ash +xhci-speed-super+ 20)) (ash 1 16) 0 0)
  (put (+ #x5020 (* 32 3)) 0 (logior (ash 64 16) (ash +ep-type-isoch-in+ 3)) (logior #x8200 1) 0 64)
  (cmd-push #x5000 0 0 (logior (ash 2 24) (ash 12 10)))
  ;; Streams (MaxPStreams=2) in Configure Endpoint -> Parameter Error(17)
  (put #x5400 0 (logior 1 (ash 1 3)))
  (put #x5420 (logior (ash 3 27) (ash +xhci-speed-super+ 20)) (ash 1 16) 0 0)
  (put (+ #x5420 (* 32 3)) (ash 2 10) (logior (ash 64 16) (ash +ep-type-bulk-in+ 3)) (logior #x8200 1) 0 64)
  (cmd-push #x5400 0 0 (logior (ash 2 24) (ash 12 10)))
  ;; Interrupter Target=1 -> Parameter Error(17)
  (put #x5800 0 (logior 1 (ash 1 3)))
  (put #x5820 (logior (ash 3 27) (ash +xhci-speed-super+ 20)) (ash 1 16) (ash 1 22) 0)
  (put (+ #x5820 (* 32 3)) 0 (logior (ash 64 16) (ash +ep-type-bulk-in+ 3)) (logior #x8200 1) 0 64)
  (cmd-push #x5800 0 0 (logior (ash 2 24) (ash 12 10)))
  (ring-cmd)
  (check "4.6.6 unsupported Isoch EP, MaxPStreams>0, Interrupter!=0 all return Parameter Error(17)"
         (list (ev-cc (pop-ev)) (ev-cc (pop-ev)) (ev-cc (pop-ev)))
         (list +cc-parameter+ +cc-parameter+ +cc-parameter+))

  ;; ==== 11. Tegra XUSB build-time layout (20h, 800h, C00h, 610h) with live device transfer ====
  (let ((tx (make-xhci)))
    (xhci-set-ports tx 5 4)               ; Tegra X1: 4 USB3 (ports 1-4), 5 USB2 (ports 5-9)
    (xhci-set-memory tx +mem+ #x1FFFF #x20000)
    (xhci-reset tx)
    (check "Tegra XUSB layout caps: CAPLENGTH=20h, HCCPARAMS1 xECP=610h/4, DBOFF=C00h, RTSOFF=800h, xcap@610h"
           (list (tegra-xhci-read tx #x00) (tegra-xhci-read tx #x10)
                 (tegra-xhci-read tx #x14) (tegra-xhci-read tx #x18)
                 (tegra-xhci-read tx #x610) (tegra-xhci-read tx #x618)
                 (tegra-xhci-read tx #x620) (tegra-xhci-read tx #x628))
           (list #x01000020 #x01840001 #xC00 #x800 #x02000402 #x505 #x03000002 #x401))
    ;; Boot minimal Tegra controller and run Enable Slot + Address Device + EP0 GET_DESCRIPTOR on port 1
    (zero #x1000 #x3000)
    (tegra-xhci-write tx #x58 4 #xFFFFFFFF)           ; CONFIG @ 20h+38h = 58h
    (tegra-xhci-write tx #x50 #x1000 #xFFFFFFFF)      ; DCBAAP @ 20h+30h = 50h
    (tegra-xhci-write tx #x54 0 #xFFFFFFFF)
    (tegra-xhci-write tx #x38 #x2001 #xFFFFFFFF)      ; CRCR @ 20h+18h = 38h
    (tegra-xhci-write tx #x3C 0 #xFFFFFFFF)
    (put #x3000 #x4000 0 16 0)
    (tegra-xhci-write tx #x828 1 #xFFFFFFFF)          ; ERSTSZ @ 828h
    (tegra-xhci-write tx #x830 #x3000 #xFFFFFFFF)     ; ERSTBA @ 830h
    (tegra-xhci-write tx #x834 0 #xFFFFFFFF)
    (tegra-xhci-write tx #x838 #x4000 #xFFFFFFFF)     ; ERDP @ 838h
    (tegra-xhci-write tx #x83C 0 #xFFFFFFFF)
    (tegra-xhci-write tx #x820 2 #xFFFFFFFF)          ; IMAN @ 820h
    (tegra-xhci-write tx #x824 0 #xFFFFFFFF)          ; IMOD @ 824h
    (tegra-xhci-write tx #x20 #xD #xFFFFFFFF)         ; USBCMD @ 20h
    (xhci-attach tx 1 +xhci-speed-super+ (usb-device-id dev-beta))
    (check "Tegra XUSB PORTSC[0]@420h after attach on port 1" (tegra-xhci-read tx #x420) #x21203)
    (put (+ #x1000 8) #x6000 0)
    (put #x2000 0 0 0 (logior (ash 9 10) 1))          ; Enable Slot
    (build-addr-ctx 1 +xhci-speed-super+ #x7000 512)
    (put #x2010 #x5000 0 0 (logior (ash 1 24) (ash 11 10) 1)) ; Address Device slot 1
    (tegra-xhci-write tx #xC00 0 #xFFFFFFFF)          ; DB0 @ C00h
    (zero #x9B00 8)
    (put #x7000 #x01000680 #x00120000 8 (logior (ash +trb-setup+ 10) (ash 3 16) #x40 1))
    (put #x7010 #x9B00 0 18 (logior (ash +trb-data+ 10) (ash 1 16) 1))
    (put #x7020 0 0 0 (logior (ash +trb-status+ 10) #x20 1))
    (tegra-xhci-write tx #xC04 1 #xFFFFFFFF)          ; DB1 @ C04h (slot 1 EP0)
    (xhci-advance tx (xhci-to-event tx))
    (check "Tegra XUSB live EP0 GET_DESCRIPTOR through 20h/800h/C00h layout: VID=5678h PID=0002h"
           (list (m32 #x9B00) (m32 #x9B08))
           '(#x03000112 #x00025678)))

  ;; ==== 12. Hostile rings, invalid TRBs, out-of-bounds indices and DMA wraparound (Point 6) ====
  (driver-init)
  (xhci-attach *x* 1 +xhci-speed-super+ (usb-device-id dev-beta))
  (pop-ev)
  ;; Out-of-bounds port/slot/endpoint calls must be safe no-ops or return spec errors
  (xhci-attach *x* 0 +xhci-speed-full+ 1)
  (xhci-attach *x* 16 +xhci-speed-full+ 1)
  (xhci-attach *x* 255 +xhci-speed-full+ 1)
  (xhci-detach *x* 0)
  (xhci-detach *x* 99)
  (xhci-wake *x* 0 #x81)
  (xhci-wake *x* 99 #x81)
  (w32 #x2004 0)                          ; doorbell target 0 on slot 1 (invalid DCI)
  (w32 #x2004 32)                         ; doorbell target 32 (invalid DCI)
  (cmd-push 0 0 0 (logior (ash 0 24) (ash 14 10)))    ; Reset EP slot 0 -> Slot Not Enabled
  (cmd-push 0 0 0 (logior (ash 99 24) (ash 15 10)))   ; Stop EP slot 99 -> Slot Not Enabled
  (ring-cmd)
  (check "hostile indices: OOB port/slot/DCI never fault and return Slot Not Enabled(11)"
         (list (ev-cc (pop-ev)) (ev-cc (pop-ev)) (logand (r32 #x44) +s-hse+))
         (list +cc-slot-not-enabled+ +cc-slot-not-enabled+ 0))

  ;; Set up Slot 1 with Bulk IN (DCI 3) and Bulk OUT (DCI 2) for hostile ring tests
  (put (+ #x1000 8) #x6000 0)
  (cmd-push 0 0 0 (ash 9 10))
  (build-addr-ctx 1 +xhci-speed-super+ #x7000 512)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 2) (ash 1 3)))
  (put #x5020 (logior (ash 3 27) (ash +xhci-speed-super+ 20)) (ash 1 16) 0 0)
  (put (+ #x5020 (* 32 2)) 0 (logior (ash 64 16) (ash +ep-type-bulk-out+ 3)) (logior #xE000 1) 0 64)
  (put (+ #x5020 (* 32 3)) 0 (logior (ash 64 16) (ash +ep-type-bulk-in+ 3)) (logior #xE100 1) 0 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 12 10)))
  (ring-cmd)
  (pop-ev)

  ;; Hostile 1: self-linking Transfer Ring Link TRB (must terminate cleanly via visit bound)
  (put #xE000 #xE000 0 0 (logior (ash +trb-link+ 10) 1))
  (ring-ep 1 2)
  (tick-uframe)
  (check "hostile ring: self-linking Transfer Ring Link TRB bounded without hang"
         (list (ev-ready-p) (logand (r32 #x44) +s-hse+))
         '(nil 0))

  ;; Hostile 2: TRB length > 65536 -> TRB Error(5) and Halted(2)
  (put #xE100 #x9000 0 #x10001 (logior (ash +trb-normal+ 10) #x20 1)) ; len = 65537
  (ring-ep 1 3)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "hostile TRB: length 65537 (> 64 KiB) -> TRB Error(5), EP Halted(2)"
           (list (ev-cc ev) (logand (m32 (+ #x6000 (* 32 3))) 7))
           (list +cc-trb+ 2)))

  ;; Hostile 3: IDT=1 on IN transfer -> TRB Error(5); IDT=1 with length 9 on OUT -> TRB Error(5)
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 3 16) (ash 14 10)))
  (cmd-push (logior #xE110 1) 0 0 (logior (ash 1 24) (ash 3 16) (ash 16 10)))
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 2 16) (ash 15 10)))
  (cmd-push (logior #xE010 1) 0 0 (logior (ash 1 24) (ash 2 16) (ash 16 10)))
  (ring-cmd)
  (dotimes (k 4) (pop-ev))
  (put #xE110 0 0 4 (logior (ash +trb-normal+ 10) #x60 1))     ; IN with IDT=1
  (put #xE010 0 0 9 (logior (ash +trb-normal+ 10) #x60 1))     ; OUT with IDT=1, len=9
  (ring-ep 1 3) (ring-ep 1 2)
  (tick-uframe)
  (let ((e1 (pop-ev)) (e2 (pop-ev)))
    (check "hostile TRB: IDT on IN and IDT len=9 on OUT both -> TRB Error(5)"
           (list (ev-cc e1) (ev-cc e2))
           (list +cc-trb+ +cc-trb+)))

  ;; Hostile 4: Isoch TRB (type 5) on Bulk ring -> TRB Error(5)
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 2 16) (ash 14 10)))
  (cmd-push (logior #xE020 1) 0 0 (logior (ash 1 24) (ash 2 16) (ash 16 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (put #xE020 #x9000 0 8 (logior (ash +trb-isoch+ 10) #x20 1))
  (ring-ep 1 2)
  (tick-uframe)
  (check "hostile TRB: Isoch TRB on Bulk ring -> TRB Error(5)" (ev-cc (pop-ev)) +cc-trb+)

  ;; Hostile 5: Infinite CH=1 chain during short-packet skip (Link TRB cycle with CH=1)
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 3 16) (ash 14 10)))
  (cmd-push (logior #xE200 1) 0 0 (logior (ash 1 24) (ash 3 16) (ash 16 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (setf (bs-ready *beta*) 1)
  ;; TRB0: 16B IN (beta returns 8B -> short packet!), CH=1; TRB1: Normal CH=1; TRB2: Link back to TRB1 (infinite CH=1!)
  (put #xE200 #x9C00 0 16 (logior (ash +trb-normal+ 10) #x14 1))
  (put #xE210 #x9C20 0 16 (logior (ash +trb-normal+ 10) #x10 1))
  (put #xE220 #xE210 0 0 (logior (ash +trb-link+ 10) 1))
  (ring-ep 1 3)
  (tick-uframe)
  (check "hostile chain: infinite CH=1 loop during short-packet skip bounded without hang"
         (list (ev-cc (pop-ev)) (logand (r32 #x44) +s-hse+))
         (list +cc-short-packet+ 0))

  ;; Hostile 6: 64-bit DMA wraparound buffer address (0xFFFFFFFFFFFFFFF8 + 16) -> Host System Error (HSE), controller halts
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 2 16) (ash 14 10)))
  (cmd-push (logior #xE030 1) 0 0 (logior (ash 1 24) (ash 2 16) (ash 16 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (put #xE030 #xFFFFFFF8 #xFFFFFFFF 16 (logior (ash +trb-normal+ 10) #x20 1))
  (ring-ep 1 2)
  (tick-uframe)
  (check "hostile DMA: 64-bit wraparound buffer address raises HSE, clears RS and halts controller"
         (list (logand (r32 #x44) (logior +s-hse+ +s-hch+)) (logand (r32 #x40) 1) (xhci-to-event *x*))
         (list (logior +s-hse+ +s-hch+) 0 +xhci-never+))

  ;; Hostile 7: 64-bit wraparound Input Context pointer (0xFFFFFFFFFFFFFFF0) in Address Device -> HSE
  (driver-init)
  (xhci-attach *x* 1 +xhci-speed-super+ (usb-device-id dev-beta))
  (pop-ev)
  (cmd-push 0 0 0 (ash 9 10))
  (cmd-push #xFFFFFFF0 #xFFFFFFFF 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (pop-ev)
  (check "hostile context: 64-bit wraparound Input Context pointer raises HSE and halts"
         (list (logand (r32 #x44) (logior +s-hse+ +s-hch+)) (logand (r32 #x40) 1))
         (list (logior +s-hse+ +s-hch+) 0))

  ;; ==== 13. Full Event Ring pauses Transfer Ring without losing completions ([XHCI] 4.9.4, #7043) ====
  ;; Use a 16-TRB Event Ring: 14 events fill to the Event Ring Full slot; TRBs 15 and 16 must pause
  ;; (not execute or drop their completions) and finish once ERDP advances and the next microframe runs.
  (driver-init)
  (zero #x4000 64)
  (put #x3000 #x4000 0 16 0)              ; 16-TRB Event Ring at 4000h
  (w32 #x1030 #x3000) (w32 #x1034 0)
  (w32 #x1038 #x4000) (w32 #x103C 0)
  (setq *ev-i* 0 *ev-c* 1)
  (xhci-attach *x* 3 +xhci-speed-high+ (usb-device-id dev-alpha))
  (w32 #x460 (logior +p-csc+ +p-pr+))
  (w32 #x460 +p-prc+)
  ;; Drain the 2 Port Status Change Events on the 16-TRB ring manually
  (dotimes (k 2)
    (setq *ev-i* (mod (1+ *ev-i*) 16))
    (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3))
  (put (+ #x1000 8) #x6000 0)
  (tr-init 0 #x7000 16)
  (tr-init 1 #x7200 32)                    ; Bulk OUT ring (31 usable TRBs)
  (cmd-push 0 0 0 (ash 9 10))
  (build-addr-ctx 3 +xhci-speed-high+ #x7000 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (dotimes (k 2)
    (setq *ev-i* (mod (1+ *ev-i*) 16))
    (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3))
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 2)))
  (put #x5020 (logior (ash 2 27) (ash +xhci-speed-high+ 20)) (ash 3 16) 0 0)
  (put (+ #x5020 (* 32 2)) 0 (logior (ash 64 16) (ash +ep-type-bulk-out+ 3) (ash 3 1)) (logior #x7200 1) 0 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 12 10)))
  (ring-cmd)
  (setq *ev-i* (mod (1+ *ev-i*) 16))
  (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
  ;; Queue 16 1-byte Bulk OUT IDT TRBs (bytes A0h..AFh) without draining the 16-TRB Event Ring
  (setq *alpha-rx-n* 0 *alpha-out-nak* 0)
  (dotimes (k 16)
    (tr-push 1 (+ #xA0 k) 0 1 (logior (ash +trb-normal+ 10) #x60)))
  (ring-ep 1 2)
  (tick-uframe)
  (let ((before-n *alpha-rx-n*)
        (ev-ccs nil))
    ;; Guest never moves ERDP -> extra microframe stays paused, NO second Event Ring Full Error
    (tick-uframe)
    (check "4.9.4 never moving ERDP keeps pause" (list *alpha-rx-n* (xhci-er-full *x*)) '(14 1))
    ;; Guest moves ERDP by 1 entry only -> free=1 (< 2): stays paused, NO second Event Ring Full Error
    (let ((e0 (+ #x4000 (* 16 *ev-i*))))
      (push (list (ldb (byte 6 10) (m32 (+ e0 12))) (ldb (byte 8 24) (m32 (+ e0 8)))) ev-ccs))
    (setq *ev-i* (1+ *ev-i*))
    (when (= *ev-i* 16) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1)))
    (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
    (tick-uframe)
    (check "4.9.4 moving ERDP by 1 stays paused with no 2nd Ring Full"
           (list *alpha-rx-n* (xhci-er-full *x*)) '(14 1))
    ;; Drain the remaining 14 posted events (total 14 Transfer Success + 1 Event Ring Full Error)
    (dotimes (k 14)
      (let* ((a (+ #x4000 (* 16 *ev-i*)))
             (d2 (m32 (+ a 8)))
             (d3 (m32 (+ a 12))))
        (push (list (ldb (byte 6 10) d3) (ldb (byte 8 24) d2)) ev-ccs)
        (setq *ev-i* (1+ *ev-i*))
        (when (= *ev-i* 16) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1)))))
    (setq ev-ccs (nreverse ev-ccs))
    ;; Advance ERDP past all 15 events, then tick one microframe: paused TRBs 15 and 16 must finish!
    (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
    (tick-uframe)
    (let ((after-n *alpha-rx-n*)
          (res-ccs nil))
      (dotimes (k 2)
        (let* ((a (+ #x4000 (* 16 *ev-i*)))
               (d2 (m32 (+ a 8)))
               (d3 (m32 (+ a 12))))
          (when (= (logand d3 1) *ev-c*)
            (push (list (ldb (byte 6 10) d3) (ldb (byte 8 24) d2)) res-ccs)
            (setq *ev-i* (1+ *ev-i*))
            (when (= *ev-i* 16) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1))))))
      (setq res-ccs (nreverse res-ccs))
      (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
      (check "4.9.4 full event ring pauses transfer ring: 14 done + Ring Full, then 2 resumed"
             (list before-n (nth 13 ev-ccs) (nth 14 ev-ccs) after-n res-ccs
                   (aref *alpha-rx* 14) (aref *alpha-rx* 15))
             (list 14 (list +trb-event-transfer+ +cc-success+)
                   (list +trb-event-hc+ +cc-ring-full+)
                   16 (list (list +trb-event-transfer+ +cc-success+)
                            (list +trb-event-transfer+ +cc-success+))
                   #xAE #xAF))))
  ;; 13b. Stop Endpoint (needs 2 events) at free=2, Disable Slot, and deferred PSC while paused
  (let ((drain16 (lambda ()
                   (let ((out nil))
                     (loop
                       (let* ((a (+ #x4000 (* 16 *ev-i*)))
                              (d2 (m32 (+ a 8)))
                              (d3 (m32 (+ a 12))))
                         (unless (= (logand d3 1) *ev-c*) (return))
                         (push (list (ldb (byte 6 10) d3) (ldb (byte 8 24) d2)) out)
                         (setq *ev-i* (1+ *ev-i*))
                         (when (= *ev-i* 16) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1)))))
                     (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
                     (nreverse out)))))
    ;; Fill 13 of 16 slots via Bulk OUT (free=2 left) + leave 1 sleeping Bulk OUT TRB pending
    (setq *alpha-out-nak* 0)
    (dotimes (k 13) (tr-push 1 #xB0 0 1 (logior (ash +trb-normal+ 10) #x60)))
    (ring-ep 1 2)
    (tick-uframe)
    (setq *alpha-out-nak* 1)
    (tr-push 1 #xB1 0 1 (logior (ash +trb-normal+ 10) #x60))
    (ring-ep 1 2)
    (tick-uframe)
    ;; Queue Stop Endpoint (EP 2, needs 2 events) + Disable Slot (slot 1) at free=2 -> pauses!
    (cmd-push 0 0 0 (logior (ash 1 24) (ash 2 16) (ash 15 10))) ; Stop Endpoint
    (cmd-push 0 0 0 (logior (ash 1 24) (ash 10 10)))            ; Disable Slot
    (ring-cmd)
    ;; Trigger a Port Status Change on port 4 while paused -> sets PCD and defers PSC event
    (xhci-attach *x* 4 +xhci-speed-high+ (usb-device-id dev-alpha))
    (check "4.9.4 Stop EP at free=2 sets er-full=2 and defers PSC"
           (list (xhci-er-full *x*) (logbitp 4 (r32 #x44)) (logbitp 3 (xhci-psc-pending *x*)))
           '(2 t t))
    ;; Move ERDP by 1 entry only -> free=2 (< er-full+1 = 3): stays paused, NO 2nd Ring Full!
    (setq *ev-i* (1+ *ev-i*))
    (when (= *ev-i* 16) (setq *ev-i* 0 *ev-c* (logxor *ev-c* 1)))
    (w32 #x1038 (logior (+ #x4000 (* 16 *ev-i*)) 8)) (w32 #x103C 0) (w32 #x1020 3)
    (tick-uframe)
    (check "4.9.4 Stop EP stays paused after 1-entry ERDP move" (xhci-er-full *x*) 2)
    ;; Drain all 13 remaining posted events (12 Transfer + 1 single Event Ring Full Error)
    (let ((evs1 (funcall drain16)))
      (check "4.9.4 exactly 1 Event Ring Full Error posted while paused"
             (list (length evs1) (car (last evs1)))
             (list 13 (list +trb-event-hc+ +cc-ring-full+))))
    ;; Tick microframe -> deferred PSC + Stop Endpoint (Stopped-Len-Inv + Cmd) + Disable Slot (Cmd)
    (tick-uframe)
    (let ((evs2 (funcall drain16)))
      (check "4.9.4 resume delivers deferred PSC, Stop EP (2 events), Disable Slot"
             (list evs2 (logbitp 0 (xhci-slots *x*)))
             (list (list (list +trb-event-psc+ +cc-success+)
                         (list +trb-event-transfer+ +cc-stopped-len-inv+)
                         (list +trb-event-command+ +cc-success+)
                         (list +trb-event-command+ +cc-success+))
                   nil))))

  ;; ==== 14. More than 1024 ready TRBs resume on next microframe without a second doorbell (#7043) ====
  (driver-init)
  (xhci-attach *x* 3 +xhci-speed-high+ (usb-device-id dev-alpha))
  (pop-ev)
  (w32 #x460 (logior +p-csc+ +p-pr+))
  (w32 #x460 +p-prc+)
  (pop-ev)
  (put (+ #x1000 8) #x6000 0)
  (tr-init 0 #x7000 16)
  ;; Bulk OUT transfer ring at A000h with 1032 TRBs (1031 usable + Link; fits inside 20000h memory window)
  (tr-init 1 #xA000 1032)
  (cmd-push 0 0 0 (ash 9 10))
  (build-addr-ctx 3 +xhci-speed-high+ #x7000 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 2)))
  (put #x5020 (logior (ash 2 27) (ash +xhci-speed-high+ 20)) (ash 3 16) 0 0)
  (put (+ #x5020 (* 32 2)) 0 (logior (ash 64 16) (ash +ep-type-bulk-out+ 3) (ash 3 1)) (logior #xA000 1) 0 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 12 10)))
  (ring-cmd)
  (pop-ev)
  (setq *alpha-rx-n* 0 *alpha-out-calls* 0 *alpha-out-nak* 0)
  (dotimes (k 1030)
    (tr-push 1 (logand k #xFF) 0 1 (logior (ash +trb-normal+ 10) #x40 (if (= k 1029) #x20 0))))
  (ring-ep 1 2)
  (tick-uframe)
  (let ((after1 *alpha-out-calls*)
        (ev1 (ev-ready-p)))
    (tick-uframe)                         ; NO second doorbell!
    (let ((after2 *alpha-out-calls*)
          (ev2 (if (ev-ready-p) (ev-cc (pop-ev)) 0)))
      (check "1030 ready TRBs: 1024 on first microframe, remaining 6 finish on next microframe with no second doorbell"
             (list after1 ev1 after2 ev2)
             (list 1024 nil 1030 +cc-success+))))

  ;; ==== 15. Monotonic per-endpoint wake counters: multi-EP wake & xhci-wake-pending-p (#7043) ====
  (driver-init)
  (xhci-attach *x* 3 +xhci-speed-high+ (usb-device-id dev-alpha))
  (pop-ev)
  (w32 #x460 (logior +p-csc+ +p-pr+))
  (w32 #x460 +p-prc+)
  (pop-ev)
  (put (+ #x1000 8) #x6000 0)
  (tr-init 0 #x7000 16)
  (tr-init 2 #x7400 8)
  (tr-init 3 #x7600 8)
  (cmd-push 0 0 0 (ash 9 10))
  (build-addr-ctx 3 +xhci-speed-high+ #x7000 64)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (zero #x5000 128)
  (put #x5000 0 (logior 1 (ash 1 3) (ash 1 5)))
  (put #x5020 (logior (ash 5 27) (ash +xhci-speed-high+ 20)) (ash 3 16) 0 0)
  (put (+ #x5020 (* 32 3)) 0 (logior (ash 64 16) (ash +ep-type-bulk-in+ 3) (ash 3 1)) (logior #x7400 1) 0 64)
  (put (+ #x5020 (* 32 5)) (ash 4 16) (logior (ash 16 16) (ash +ep-type-intr-in+ 3) (ash 3 1)) (logior #x7600 1) 0 16)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 12 10)))
  (ring-cmd)
  (pop-ev)
  ;; Put both Bulk IN (DCI 3, #x81) and Intr IN (DCI 5, #x82) to sleep on NAK
  (setq *alpha-tx-pos* 0 *alpha-tx-len* 0 *alpha-irq-len* 0)
  (tr-push 2 #x9600 0 4 (logior (ash +trb-normal+ 10) #x20))
  (tr-push 3 #x9700 0 4 (logior (ash +trb-normal+ 10) #x20))
  (ring-ep 1 3) (ring-ep 1 5)
  (tick-uframe)
  (let ((pend0 (xhci-wake-pending-p *x*)))
    ;; Wake both endpoints before next microframe; counter increments must wake both without losing either
    (dotimes (i 4) (setf (aref *alpha-tx* i) (+ #xD0 i) (aref *alpha-irq* i) (+ #xE0 i)))
    (setq *alpha-tx-pos* 0 *alpha-tx-len* 4 *alpha-irq-len* 4)
    (xhci-wake *x* 3 #x81)
    (xhci-wake *x* 3 #x82)
    (let ((pend1 (xhci-wake-pending-p *x*))
          (te (xhci-to-event *x*)))
      (tick-uframe)
      (let ((e1 (pop-ev)) (e2 (pop-ev))
            (pend2 (xhci-wake-pending-p *x*)))
        (check "monotonic wake counters: pending nil->t->nil, xhci-to-event=500, both Bulk IN & Intr IN wake cleanly"
               (list pend0 pend1 te pend2 (ev-ep e1) (ev-cc e1) (ev-ep e2) (ev-cc e2) (m32 #x9600) (m32 #x9700))
               (list nil t 500 nil 3 +cc-success+ 5 +cc-success+ #xD3D2D1D0 #xE3E2E1E0)))))

  ;; ==== 16. USB speed, :reset, :state/:of, SET_INTERFACE ([USB20] 9.4.10) & SET_SEL ([USB32] 9.4.12) ====
  (driver-init)
  (setf (bs-resets *beta*) 0 (bs-told-calls *beta*) 0 (bs-last-speed *beta*) 0)
  (xhci-attach *x* 1 +xhci-speed-super+ (usb-device-id dev-beta))
  (pop-ev)
  (check "usb-dev-speed + :reset on attach (stateful dev-beta :of *beta*)"
         (list (bs-resets *beta*) (bs-last-speed *beta*))
         (list 1 +usb-speed-super+))
  (put (+ #x1000 8) #x6000 0)
  (tr-init 0 #x7000 16)
  (cmd-push 0 0 0 (ash 9 10))
  (build-addr-ctx 1 +xhci-speed-super+ #x7000 512)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10) (ash 1 9))) ; BSR=1 (Default state)
  (ring-cmd)
  (pop-ev) (pop-ev)
  ;; SET_SEL in Default state must STALL ([USB32] 9.4.12)
  (tr-push 0 #x00003000 #x00060000 8 (logior (ash +trb-setup+ 10) (ash 2 16) #x40))
  (tr-push 0 #x01020304 #x00000506 6 (logior (ash +trb-data+ 10) #x40))
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tick-uframe)
  (let ((ev (pop-ev)))
    (check "USB32 9.4.12 SET_SEL in Default state -> Stall(6), :told not called"
           (list (ev-cc ev) (bs-told-calls *beta*))
           (list +cc-stall+ 0)))
  ;; Recover EP0, transition Default -> Addressed (BSR=0)
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 1 16) (ash 14 10)))
  (cmd-push (logior (tr-cur-addr 0) (tr-cur-cyc 0)) 0 0 (logior (ash 1 24) (ash 1 16) (ash 16 10)))
  (build-addr-ctx 1 +xhci-speed-super+ (tr-cur-addr 0) 512)
  (cmd-push #x5000 0 0 (logior (ash 1 24) (ash 11 10))) ; BSR=0 -> Addressed
  (ring-cmd)
  (pop-ev) (pop-ev) (pop-ev)
  ;; SET_SEL in Addressed state on SuperSpeed (wLen=6) succeeds WITHOUT calling :told ([USB32] 9.4.12)
  (tr-push 0 #x00003000 #x00060000 8 (logior (ash +trb-setup+ 10) (ash 2 16) #x40))
  (tr-push 0 #x01020304 #x00000506 6 (logior (ash +trb-data+ 10) #x40))
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tick-uframe)
  (check "USB32 9.4.12 SET_SEL in Addressed state on SuperSpeed: Success, :told not invoked"
         (list (ev-cc (pop-ev)) (bs-told-calls *beta*))
         (list +cc-success+ 0))
  ;; SET_INTERFACE(alt 0) in Address state (unconfigured) must STALL ([USB20] 9.4.10)
  (tr-push 0 #x00000B01 0 8 (logior (ash +trb-setup+ 10) #x40))
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tick-uframe)
  (check "USB20 9.4.10 SET_INTERFACE while unconfigured -> Stall(6)"
         (ev-cc (pop-ev)) +cc-stall+)
  ;; Recover EP0, SET_CONFIGURATION(1), then SET_INTERFACE(alt 0) succeeds and SET_INTERFACE(alt 1) stalls
  (cmd-push 0 0 0 (logior (ash 1 24) (ash 1 16) (ash 14 10)))
  (cmd-push (logior (tr-cur-addr 0) (tr-cur-cyc 0)) 0 0 (logior (ash 1 24) (ash 1 16) (ash 16 10)))
  (ring-cmd)
  (pop-ev) (pop-ev)
  (tr-push 0 #x00010900 0 8 (logior (ash +trb-setup+ 10) #x40))
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (tr-push 0 #x00000B01 0 8 (logior (ash +trb-setup+ 10) #x40)) ; SET_INTERFACE(alt 0)
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tick-uframe)
  (check "USB20 9.4.10 SET_INTERFACE(alt 0) in Configured state -> Success"
         (list (ev-cc (pop-ev)) (ev-cc (pop-ev)))
         (list +cc-success+ +cc-success+))
  (tr-push 0 #x00010B01 0 8 (logior (ash +trb-setup+ 10) #x40)) ; SET_INTERFACE(alt 1) -> Stall
  (tr-push 0 0 0 0 (logior (ash +trb-status+ 10) (ash 1 16) #x20))
  (ring-ep 1 1)
  (tick-uframe)
  (check "USB20 9.4.10 SET_INTERFACE(alt 1) -> Stall(6)"
         (ev-cc (pop-ev)) +cc-stall+)

  nil)

(xhci-devices-main)
