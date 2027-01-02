;;;; xhci.lisp - an xHCI USB host controller: registers, root hub ports, slots, contexts, command/transfer/event rings and devices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [XHCI] eXtensible Host Controller Interface for Universal Serial Bus,
;;;; revision 1.2, the sections named below; its registers', TRBs' and
;;;; completion codes' bits checked against [FBSDUSB] (FreeBSD's xhcireg.h
;;;; and xhci.h). [QEMU] hw/usb/hcd-xhci.c (read, not copied) where the
;;;; specification leaves a value to the implementation, and named where this
;;;; description reads the specification another way.
;;;;
;;;; See src/dev/usb/xhci/README.md for the register layouts, supported
;;;; commands/TRBs, microframe completion model, per-TRB device transfer
;;;; contract, and the list of unsupported features with their error codes.

(in-package :dev.usb.xhci)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +xhci-slots+ 32)
  (defconstant +xhci-max-ports+ 15)
  (defconstant +xhci-eps+ 32)               ; DCIs 0..31 per slot (1..31 valid)
  (defconstant +xhci-ep-count+ (* +xhci-slots+ +xhci-eps+))
  (defconstant +xhci-port-ep-count+ (* +xhci-max-ports+ +xhci-eps+)))

(defconstant +xhci-never+ +usb-hc-never+)
(defconstant +xhci-uframe-ticks+ +usb-uframe-ticks+)
(defconstant +xhci-command-visits+ +usb-hc-visits+)
(defconstant +xhci-ep-visits+ 1024)       ; max TRBs walked per endpoint per microframe
(defconstant +xhci-max-td-trbs+ 256)      ; max chained TRBs in one TD
(defconstant +xhci-max-trb-len+ 65536)    ; [XHCI] 6.4.1.1: max 64 KiB per TRB
(defconstant +xhci-ctx-bytes+ 32)         ; HCCPARAMS1.CSZ = 0 -> 32-byte contexts ([XHCI] 6.2)

;; Port speed IDs ([XHCI] 7.2.2.1.1, Table 7-13; shared with dev.usb.core)
(defconstant +xhci-speed-full+  +usb-speed-full+)
(defconstant +xhci-speed-low+   +usb-speed-low+)
(defconstant +xhci-speed-high+  +usb-speed-high+)
(defconstant +xhci-speed-super+ +usb-speed-super+)

;; Canonical internal byte offsets in DEV-REGS for mutable operational/runtime state
(defconstant +r-cmd+ #x40)
(defconstant +r-sts+ #x44)
(defconstant +r-dnctrl+ #x54)
(defconstant +r-crcr+ #x58)
(defconstant +r-crcr-hi+ #x5C)
(defconstant +r-dcbaap+ #x70)
(defconstant +r-dcbaap-hi+ #x74)
(defconstant +r-config+ #x78)
(defconstant +r-port+ #x440)
(defconstant +r-mfindex+ #x1000)
(defconstant +r-iman+ #x1020)
(defconstant +r-imod+ #x1024)
(defconstant +r-erstsz+ #x1028)
(defconstant +r-erstba+ #x1030)
(defconstant +r-erstba-hi+ #x1034)
(defconstant +r-erdp+ #x1038)
(defconstant +r-erdp-hi+ #x103C)

;; USBCMD: what a write keeps (RS, INTE, HSEE, EWE, EU3S)
(defconstant +c-writable+ #xC0D)
;; USBSTS: HCHalted, HSE, EINT, PCD, SRE
(defconstant +s-hch+ #x1)
(defconstant +s-hse+ #x4)
(defconstant +s-eint+ #x8)
(defconstant +s-pcd+ #x10)
(defconstant +s-sre+ #x400)

;; PORTSC bits ([XHCI] 5.4.8, Table 5-27)
(defconstant +p-ccs+   #x00000001)        ; Current Connect Status (RO)
(defconstant +p-ped+   #x00000002)        ; Port Enabled/Disabled (RW1CS)
(defconstant +p-pr+    #x00000010)        ; Port Reset (RW1S)
(defconstant +p-pls-u0+       #x00000000) ; PLS = 0 (U0)
(defconstant +p-pls-u3+       #x00000060) ; PLS = 3 (U3)
(defconstant +p-pls-disabled+ #x00000080) ; PLS = 4 (Disabled)
(defconstant +p-pls-rxdetect+ #x000000A0) ; PLS = 5 (RxDetect)
(defconstant +p-pls-polling+  #x000000E0) ; PLS = 7 (Polling)
(defconstant +p-pls-mask+     #x000001E0)
(defconstant +p-pp+    #x00000200)        ; Port Power
(defconstant +p-reset+ #x000002A0)        ; PP | PLS=RxDetect
(defconstant +p-lws+   #x00010000)        ; Port Link State Write Strobe
(defconstant +p-csc+   #x00020000)        ; Connect Status Change
(defconstant +p-pec+   #x00040000)        ; Port Enabled/Disabled Change
(defconstant +p-wrc+   #x00080000)        ; Warm Port Reset Change
(defconstant +p-prc+   #x00200000)        ; Port Reset Change
(defconstant +p-plc+   #x00400000)        ; Port Link State Change
(defconstant +p-changes+ #x00FE0000)      ; CSC..CEC (bits 23:17, RW1CS)
(defconstant +p-wake+  #x0E000000)        ; WCE, WDE, WOE (bits 27:25)
(defconstant +p-wpr+   #x80000000)        ; Warm Port Reset (USB 3 only)

;; Slot and Endpoint states ([XHCI] 6.2.2, 6.2.3)
(defconstant +slot-enabled+    0)
(defconstant +slot-default+    1)
(defconstant +slot-addressed+  2)
(defconstant +slot-configured+ 3)

(defconstant +ep-disabled+ 0)
(defconstant +ep-running+  1)
(defconstant +ep-halted+   2)
(defconstant +ep-stopped+  3)
(defconstant +ep-error+    4)

;; Endpoint types ([XHCI] 6.2.3, Table 6-9)
(defconstant +ep-type-isoch-out+ 1)
(defconstant +ep-type-bulk-out+  2)
(defconstant +ep-type-intr-out+  3)
(defconstant +ep-type-ctrl+      4)
(defconstant +ep-type-isoch-in+  5)
(defconstant +ep-type-bulk-in+   6)
(defconstant +ep-type-intr-in+   7)

;; TRB types and completion codes ([XHCI] 6.4.6, 6.4.5)
(defconstant +trb-normal+ 1)
(defconstant +trb-setup+ 2)
(defconstant +trb-data+ 3)
(defconstant +trb-status+ 4)
(defconstant +trb-isoch+ 5)
(defconstant +trb-link+ 6)
(defconstant +trb-event-data+ 7)
(defconstant +trb-noop-xfer+ 8)
(defconstant +trb-cmd-stop-ep+ 15)
(defconstant +trb-event-transfer+ 32)
(defconstant +trb-event-command+ 33)
(defconstant +trb-event-psc+ 34)
(defconstant +trb-event-hc+ 37)
(defconstant +trb-event-mfwrap+ 39)

(defconstant +cc-success+ 1)
(defconstant +cc-transaction+ 4)
(defconstant +cc-trb+ 5)
(defconstant +cc-stall+ 6)
(defconstant +cc-no-slots+ 9)
(defconstant +cc-slot-not-enabled+ 11)
(defconstant +cc-ep-not-enabled+ 12)
(defconstant +cc-short-packet+ 13)
(defconstant +cc-parameter+ 17)
(defconstant +cc-context-state+ 19)
(defconstant +cc-ring-full+ 21)
(defconstant +cc-ring-stopped+ 24)
(defconstant +cc-stopped+ 26)
(defconstant +cc-stopped-len-inv+ 27)

;;; ---- declarative context, TRB and doorbell bitfields ([XHCI] 5.6, 6.2, 6.4) -----------------

(defcommands slot-ctx :width 32 :doc "Slot Context words 0-3 ([XHCI] 6.2.2, Table 6-4)")
(definsn slot-ctx w0 "ctx-ent:5 hub:1 mtt:1 - speed:4 route:20")
(definsn slot-ctx w1 "ports:8 rhport:8 latency:16")
(definsn slot-ctx w2 "intr:10 ----------------------")
(definsn slot-ctx w3 "state:5 ------------------- addr:8")

(defcommands ep-ctx :width 32 :doc "Endpoint Context words 0-2 ([XHCI] 6.2.3, Table 6-7)")
(definsn ep-ctx w0 "max-esit-hi:8 interval:8 lsa:1 streams:5 mult:2 ----- state:3")
(definsn ep-ctx w1 "mps:16 max-burst:8 hid:1 - ep-type:3 cerr:2 -")
(definsn ep-ctx w2 "dq-lo:28 --- dcs:1")

(defcommands trb-dw2 :width 32 :doc "TRB word 2 layouts ([XHCI] 6.4.1, 6.4.2)")
(definsn trb-dw2 xfer "intr:10 tdsize:5 len:17")
(definsn trb-dw2 ev   "cc:8 len:24")

(defcommands trb-dw3 :width 32 :doc "TRB word 3 layouts ([XHCI] 6.4.1, 6.4.2, 6.4.4)")
(definsn trb-dw3 xfer      "--------------- dir:1 ttype:6 --- idt:1 ioc:1 ch:1 ent:1 isp:1 tc:1 c:1")
(definsn trb-dw3 ev-xfer   "slot:8 --- ep:5 100000 ------- ed:1 - c:1")
(definsn trb-dw3 ev-cmd    "slot:8 -------- 100001 --------- c:1")
(definsn trb-dw3 ev-psc    "---------------- 100010 --------- c:1")
(definsn trb-dw3 ev-hc     "---------------- 100101 --------- c:1")
(definsn trb-dw3 ev-mfwrap "---------------- 100111 --------- c:1")

(defcommands trb-aux :width 32 :doc "Command / Event / Doorbell auxiliary word layouts ([XHCI] 5.6, 6.4)")
(definsn trb-aux set-dq-w0 "dq-lo:28 sct:3 dcs:1")
(definsn trb-aux set-dq-w2 "stream:16 ----------------")
(definsn trb-aux psc-w0    "port:8 ------------------------")
(definsn trb-aux db        "stream:16 -------- target:8")
(definsn trb-aux imod      "imodc:16 imodi:16")
(definsn trb-aux portsc    "---- wake:3 - changes:7 lws:1 -- speed:4 pp:1 pls:4 pr:1 -- ped:1 ccs:1")

(defmacro xhci-field (set form field word)
  "read FIELD of SET/FORM from 32-bit WORD using INSN-FIELD-BYTE"
  `(ldb ,(insn-field-byte set form field) ,word))

(defmacro xhci-set-field (set form field val word)
  "replace FIELD of SET/FORM in 32-bit WORD with VAL using INSN-FIELD-BYTE"
  `(dpb ,val ,(insn-field-byte set form field) ,word))

;;; ---- controller state -----------------------------------------------------------------------

(defstruct (xhci (:include usb-hc) (:conc-name xhci-))
  (usb2 1 :type u32)                      ; the USB 2 ports, after the USB 3 ones
  (usb3 1 :type u32)                      ; the USB 3 ports, from port 1
  (pending 0 :type u32)                   ; 1: the interrupter has an event to signal
  (slots 0 :type u32)                     ; the enabled slots, bit N - 1 for slot N
  (cmd-dq 0 :type u64)                    ; the command ring's dequeue pointer
  (rcs 0 :type u32)                       ; its consumer cycle state
  (crr 0 :type u32)                       ; 1: it runs
  (er-base 0 :type u64)                   ; the event ring's segment, 0 TRBs when there is none
  (er-size 0 :type u32)
  (er-enq 0 :type u32)                    ; the enqueue pointer's index in the segment
  (pcs 1 :type u32)                       ; the producer cycle state
  (er-full 0 :type u32)                   ; 0: running; 1..2: paused waiting for free >= er-full + 1
  (psc-pending 0 :type u32)               ; bit (port-1): Port Status Change Event deferred while ring full
  ;; Per-port attached devices (indexed by p = port - 1; usb-dev-kind = 0 when detached)
  (port-devs (let ((v (make-array +xhci-max-ports+)))
               (dotimes (i +xhci-max-ports+ v) (setf (aref v i) (make-usb-dev))))
             :type (simple-array usb-dev (#.+xhci-max-ports+)))
  (port-speed (make-array +xhci-max-ports+ :element-type 'u32 :initial-element 0)
              :type (simple-array u32 (#.+xhci-max-ports+)))
  ;; Monotonic wake counters: WAKE-GEN and PORT-WAKE-GEN are written ONLY by XHCI-WAKE (device side);
  ;; WAKE-SEEN and PORT-WAKE-SEEN are written ONLY by the controller at microframe boundaries / resets.
  (wake-gen (make-array +xhci-port-ep-count+ :element-type 'u32 :initial-element 0)
            :type (simple-array u32 (#.+xhci-port-ep-count+)))
  (wake-seen (make-array +xhci-port-ep-count+ :element-type 'u32 :initial-element 0)
             :type (simple-array u32 (#.+xhci-port-ep-count+)))
  (port-wake-gen (make-array +xhci-max-ports+ :element-type 'u32 :initial-element 0)
                 :type (simple-array u32 (#.+xhci-max-ports+)))
  (port-wake-seen (make-array +xhci-max-ports+ :element-type 'u32 :initial-element 0)
                  :type (simple-array u32 (#.+xhci-max-ports+)))
  ;; Per-slot state (indexed by si = slot - 1)
  (slot-state (make-array +xhci-slots+ :element-type 'u8 :initial-element 0)
              :type (simple-array u8 (#.+xhci-slots+)))
  (slot-port (make-array +xhci-slots+ :element-type 'u8 :initial-element 0)
             :type (simple-array u8 (#.+xhci-slots+)))
  (slot-ctx (make-array +xhci-slots+ :element-type 'u64 :initial-element 0)
            :type (simple-array u64 (#.+xhci-slots+)))
  (ep-marked (make-array +xhci-slots+ :element-type 'u32 :initial-element 0)
             :type (simple-array u32 (#.+xhci-slots+)))
  (ep-sleeping (make-array +xhci-slots+ :element-type 'u32 :initial-element 0)
               :type (simple-array u32 (#.+xhci-slots+)))
  (ep0-data-dir (make-array +xhci-slots+ :element-type 'u8 :initial-element 0)
                :type (simple-array u8 (#.+xhci-slots+)))
  ;; Per-endpoint state (+xhci-slots+ * +xhci-eps+, indexed by (ep-index slot dci))
  (ep-state (make-array +xhci-ep-count+ :element-type 'u8 :initial-element 0)
            :type (simple-array u8 (#.+xhci-ep-count+)))
  (ep-type (make-array +xhci-ep-count+ :element-type 'u8 :initial-element 0)
           :type (simple-array u8 (#.+xhci-ep-count+)))
  (ep-mps (make-array +xhci-ep-count+ :element-type 'u32 :initial-element 0)
          :type (simple-array u32 (#.+xhci-ep-count+)))
  (ep-dq (make-array +xhci-ep-count+ :element-type 'u64 :initial-element 0)
         :type (simple-array u64 (#.+xhci-ep-count+)))
  (ep-dcs (make-array +xhci-ep-count+ :element-type 'u8 :initial-element 0)
          :type (simple-array u8 (#.+xhci-ep-count+)))
  (ep-td-bytes (make-array +xhci-ep-count+ :element-type 'u32 :initial-element 0)
               :type (simple-array u32 (#.+xhci-ep-count+))))

(defmacro xhci-r (o off) `(dev-reg ,o ,off))

(defun xhci-ports (o) (declare (type xhci o)) (+ (xhci-usb2 o) (xhci-usb3 o)))

(defun port-dev (o p)
  "the USB-DEV struct embedded for 0-based root-hub port P (0..+XHCI-MAX-PORTS+-1)"
  (declare (type xhci o) (type u32 p))
  (aref (xhci-port-devs o) p))

(defun xhci-running-p (o)
  "microframes run and commands are served: RS set, and no host system error"
  (declare (type xhci o))
  (and (logbitp 0 (xhci-r o +r-cmd+)) (= (xhci-fault o) 0)))

(defun xhci-set-ports (o usb2 usb3)
  "USB2 USB 2 ports and USB3 USB 3 ones on the root hub, 15 at most in all; the next XHCI-RESET shows them"
  (declare (type xhci o) (type u32 usb2 usb3))
  (let* ((u3 (min usb3 +xhci-max-ports+))
         (u2 (min usb2 (- +xhci-max-ports+ u3))))
    (declare (type u32 u3 u2))
    (setf (xhci-usb2 o) u2 (xhci-usb3 o) u3))
  nil)

(defun ep-index (slot dci)
  "flat index into per-endpoint arrays for 1-based SLOT (1..32) and DCI (1..31)"
  (declare (type u32 slot dci))
  (logior (ash (logand (1- slot) 31) 5) (logand dci 31)))

(defun ep-addr-to-dci (ep)
  "convert USB bEndpointAddress (00h EP0, 01h-0Fh OUT, 81h-8Fh IN) to xHCI DCI (1..31) ([XHCI] 4.5.1)"
  (declare (type u32 ep))
  (let ((num (logand ep #xF)) (in (ldb (byte 1 7) ep)))
    (declare (type u32 num in))
    (if (= num 0) 1 (logior (ash num 1) in))))

;;; ---- memory, as the controller masters it: little-endian words ------------------------------

(defun xhci-set-memory (o flat mask limit)
  "the controller's memory: bus address A below LIMIT is the flat address FLAT + (A & MASK)"
  (declare (type xhci o) (type u32 flat mask) (type u64 limit))
  (usb-hc-set-memory o flat mask limit))

(defun xhci-set-wide-memory (o bus-base limit)
  "the controller's memory in the wide space: bus address A in [BUS-BASE, BUS-BASE + LIMIT) -> A - BUS-BASE"
  (declare (type xhci o) (type u64 bus-base limit))
  (usb-hc-set-wide-memory o bus-base limit))

(defmacro rd8 (o a) `(usb-hc-rd8 ,o ,a))
(defmacro wr8 (o a v) `(usb-hc-wr8 ,o ,a ,v))
(defmacro rd32 (o a) `(usb-hc-rd32 ,o ,a))
(defmacro wr32 (o a v) `(usb-hc-wr32 ,o ,a ,v))
(defmacro rd64 (o a) `(usb-hc-rd64 ,o ,a))
(defmacro reg64 (o off) `(usb-hc-reg64 ,o ,off))

;;; ---- the interrupt ----------------------------------------------------------------------------

(defun irq-update (o)
  "the line: IP, IE and INTE, or HSE and HSEE ([XHCI] 4.17, 5.4.2)"
  (declare (type xhci o))
  (let ((c (xhci-r o +r-cmd+)))
    (declare (type u32 c))
    (setf (dev-irq o)
          (if (or (and (= (logand (xhci-r o +r-iman+) 3) 3) (logbitp 2 c))
                  (and (logbitp 2 (xhci-r o +r-sts+)) (logbitp 3 c)))
              1 0)))
  nil)

(defun xhci-line (o)
  "the interrupt line: 1 while it is up"
  (declare (type xhci o))
  (usb-hc-line o))

(defun interrupter-update (o)
  "pending, EHB clear and IMODC 0: IP, EHB and EINT set, IMODC from IMODI ([XHCI] 4.17.2)"
  (declare (type xhci o))
  (let ((imod (xhci-r o +r-imod+)))
    (declare (type u32 imod))
    (when (and (= (xhci-pending o) 1)
               (not (logbitp 3 (xhci-r o +r-erdp+)))
               (= (xhci-field trb-aux imod imodc imod) 0))
      (setf (xhci-pending o) 0)
      (dev-set-bits o +r-iman+ 1)
      (dev-set-bits o +r-erdp+ 8)
      (dev-set-bits o +r-sts+ +s-eint+)
      (setf (xhci-r o +r-imod+) (xhci-set-field trb-aux imod imodc (xhci-field trb-aux imod imodi imod) imod))))
  (irq-update o))

;;; ---- the event ring -----------------------------------------------------------------------------

(defun event-write (o d0 d1 d2 d3)
  "the TRB at the enqueue pointer, with the producer cycle state; the pointer moves on"
  (declare (type xhci o) (type u32 d0 d1 d2 d3))
  (let ((a (+ (xhci-er-base o) (* 16 (xhci-er-enq o)))))
    (declare (type u64 a))
    (wr32 o a d0) (wr32 o (+ a 4) d1) (wr32 o (+ a 8) d2) (wr32 o (+ a 12) (logior d3 (xhci-pcs o))))
  (if (< (+ (xhci-er-enq o) 1) (xhci-er-size o))
      (setf (xhci-er-enq o) (+ (xhci-er-enq o) 1))
      (setf (xhci-er-enq o) 0 (xhci-pcs o) (logxor (xhci-pcs o) 1)))
  nil)

(defun event-ring-free (o dq base n)
  "writable TRB slots left before enqueue meets dequeue (0 = full, 1 = only Event Ring Full Error slot)"
  (declare (type xhci o) (type u64 dq base) (type u32 n))
  (let* ((di (wrap 32 (ash (- dq base) -4)))
         (enq (xhci-er-enq o))
         (used (if (>= enq di) (- enq di) (+ (- n di) enq))))
    (declare (type u32 di enq used))
    (- n 1 used)))

(defun event-ring-ensure-space (o need)
  "T when the primary event ring can take NEED events plus the reserved Event Ring Full Error slot ([XHCI] 4.9.4).
   When unconfigured or ERDP out of range, returns T so POST-EVENT refuses once.
   When full, posts Event Ring Full Error once, stores NEED in ER-FULL and returns NIL to pause rings."
  (declare (type xhci o) (type u32 need))
  (let ((n (xhci-er-size o)))
    (declare (type u32 n))
    (when (= n 0) (return-from event-ring-ensure-space t))
    (let ((dq (logand (reg64 o +r-erdp+) #xFFFFFFFFFFFFFFF0))
          (base (xhci-er-base o)))
      (declare (type u64 dq base))
      (when (or (< dq base) (>= dq (+ base (* 16 n))))
        (return-from event-ring-ensure-space t))
      (let ((free (event-ring-free o dq base n)))
        (declare (type u32 free))
        (cond ((and (= (xhci-er-full o) 0) (>= free (+ need 1))) t)
              (t
               (when (= (xhci-er-full o) 0)
                 (when (> free 0)
                   (event-write o 0 0 (command-word trb-dw2 ev (cc +cc-ring-full+))
                                (command-word trb-dw3 ev-hc)))
                 (setf (xhci-er-full o) need (xhci-pending o) 1)
                 (interrupter-update o))
               nil))))))

(defun post-event (o d0 d1 d2 d3)
  "an event (its words, D3 without the cycle bit) to the event ring ([XHCI] 4.9.4), the interrupter pending"
  (declare (type xhci o) (type u32 d0 d1 d2 d3))
  (let ((dq (logand (reg64 o +r-erdp+) #xFFFFFFFFFFFFFFF0)) (base (xhci-er-base o)) (n (xhci-er-size o)))
    (declare (type u64 dq base) (type u32 n))
    (cond ((= n 0) (dev-refuse o 0 "xhci: an event with no event ring is lost (ERSTBA not written, or its segment's size refused)"))
          ((or (< dq base) (>= dq (+ base (* 16 n))))
           (dev-refuse o 1 "xhci: an event with ERDP outside the event ring's segment is lost"))
          (t
           (let ((free (event-ring-free o dq base n)))
             (declare (type u32 free))
             (cond ((and (= (xhci-er-full o) 0) (>= free 2))
                    (event-write o d0 d1 d2 d3))
                   ((and (= (xhci-er-full o) 0) (= free 1))
                    (event-write o 0 0 (command-word trb-dw2 ev (cc +cc-ring-full+))
                                 (command-word trb-dw3 ev-hc))
                    (setf (xhci-er-full o) 1))
                   (t nil)))
           (setf (xhci-pending o) 1))))
  (interrupter-update o))

(defun post-xfer-event (o ptr cc len slot dci ed)
  "post a Transfer Event TRB ([XHCI] 6.4.2.1)"
  (declare (type xhci o) (type u64 ptr) (type u32 cc len slot dci ed))
  (post-event o (wrap 32 ptr) (wrap 32 (ash ptr -32))
              (command-word trb-dw2 ev (cc cc) (len len))
              (command-word trb-dw3 ev-xfer (slot slot) (ep dci) (ed (if (/= ed 0) 1 0)))))

(defun post-psc-event (o port)
  "post a Port Status Change Event TRB for 1-based PORT ([XHCI] 6.4.2.3) and set USBSTS.PCD.
   If the primary event ring is full, latches bit (PORT-1) in PSC-PENDING until ERDP frees space."
  (declare (type xhci o) (type u32 port))
  (dev-set-bits o +r-sts+ +s-pcd+)
  (when (and (xhci-running-p o) (> (xhci-er-size o) 0) (>= port 1) (<= port +xhci-max-ports+))
    (if (event-ring-ensure-space o 1)
        (post-event o (command-word trb-aux psc-w0 (port port)) 0
                    (command-word trb-dw2 ev (cc +cc-success+))
                    (command-word trb-dw3 ev-psc))
        (setf (xhci-psc-pending o) (logior (xhci-psc-pending o) (ash 1 (1- port))))))
  nil)

(defun drain-psc-pending (o)
  "post any deferred Port Status Change Events once primary event ring space is available"
  (declare (type xhci o))
  (when (/= (xhci-psc-pending o) 0)
    (dotimes (p +xhci-max-ports+)
      (when (logbitp p (xhci-psc-pending o))
        (if (event-ring-ensure-space o 1)
            (progn
              (setf (xhci-psc-pending o) (logand (xhci-psc-pending o) (lognot (ash 1 p))))
              (post-event o (command-word trb-aux psc-w0 (port (1+ p))) 0
                          (command-word trb-dw2 ev (cc +cc-success+))
                          (command-word trb-dw3 ev-psc)))
            (return)))))
  nil)

(defun event-ring-start (o)
  "ERSTBA written: the ring is the first entry's segment, the enqueue pointer at its start, the cycle state 1"
  (declare (type xhci o))
  (let ((t0 (logand (reg64 o +r-erstba+) #xFFFFFFFFFFFFFFC0)))
    (declare (type u64 t0))
    (if (not (usb-hc-range-ok-p o t0 16))
        (progn (when (= (xhci-fault o) 0) (setf (xhci-fault o) 1))
               (setf (xhci-er-size o) 0))
        (let ((base (logand (rd64 o t0) #xFFFFFFFFFFFFFFC0))
              (n (logand (rd32 o (+ t0 8)) #xFFFF)))
          (declare (type u64 base) (type u32 n))
          (cond ((or (< n 16) (> n 4096))
                 (dev-refuse o 3 "xhci: an event ring segment of fewer than 16 or more than 4096 TRBs is refused: no event ring")
                 (setf (xhci-er-size o) 0))
                ((not (usb-hc-range-ok-p o base (* 16 n)))
                 (when (= (xhci-fault o) 0) (setf (xhci-fault o) 1))
                 (setf (xhci-er-size o) 0))
                (t (setf (xhci-er-base o) base (xhci-er-size o) n)))))
    (setf (xhci-er-enq o) 0 (xhci-pcs o) 1 (xhci-er-full o) 0 (xhci-psc-pending o) 0))
  nil)

(defun erdp-moved (o)
  "ERDP written: clear ER-FULL once free >= ER-FULL + 1 ([XHCI] 4.9.4) and mark interrupter pending"
  (declare (type xhci o))
  (let ((dq (logand (reg64 o +r-erdp+) #xFFFFFFFFFFFFFFF0))
        (base (xhci-er-base o))
        (n (xhci-er-size o)))
    (declare (type u64 dq base) (type u32 n))
    (when (and (> n 0) (>= dq base) (< dq (+ base (* 16 n))))
      (when (and (/= (xhci-er-full o) 0)
                 (>= (event-ring-free o dq base n) (+ (xhci-er-full o) 1)))
        (setf (xhci-er-full o) 0))
      (when (and (not (logbitp 3 (xhci-r o +r-erdp+)))
                 (/= dq (+ base (* 16 (xhci-er-enq o)))))
        (setf (xhci-pending o) 1))))
  (interrupter-update o))

;;; ---- port helpers and device attach / detach / wake -----------------------------------------

(defun port-usb3-p (o p)
  "T when 0-based port P is a USB 3 SuperSpeed port (ports 1..USB3)"
  (declare (type xhci o) (type u32 p))
  (< p (xhci-usb3 o)))

(defun port-connect-word (o p speed)
  "PORTSC value for a freshly connected device of SPEED on 0-based port P ([XHCI] 4.19.1, 5.4.8)"
  (declare (type xhci o) (type u32 p speed))
  (let ((u3 (or (port-usb3-p o p) (= speed +xhci-speed-super+))))
    (logior +p-ccs+ +p-pp+ +p-csc+
            (xhci-set-field trb-aux portsc speed speed 0)
            (if u3 (logior +p-ped+ +p-pls-u0+) +p-pls-polling+))))

(defun port-wake-sync (o p)
  "advance controller's seen wake counters for 0-based port P without writing the device-owned gen counters"
  (declare (type xhci o) (type u32 p))
  (let ((wg (xhci-wake-gen o))
        (ws (xhci-wake-seen o))
        (pg (xhci-port-wake-gen o))
        (ps (xhci-port-wake-seen o)))
    (setf (aref ps p) (atomic-aref pg p))
    (dotimes (dci +xhci-eps+)
      (let ((idx (logior (ash p 5) dci)))
        (declare (type u32 idx))
        (setf (aref ws idx) (atomic-aref wg idx)))))
  nil)

(defun xhci-attach (o port speed device)
  "attach declarative USB device DEVICE (1-based ID from DEFINE-USB-DEVICES) at SPEED (1 FS, 2 LS, 3 HS, 4 SS)
   on 1-based root-hub PORT (1..PORTS). Sets PORTSC status/change bits and posts a Port Status Change Event."
  (declare (type xhci o) (type u32 port speed device))
  (when (and (>= port 1) (<= port (xhci-ports o)) (<= port +xhci-max-ports+)
             (>= speed 1) (<= speed 4) (/= device 0))
    (let* ((p (1- port))
           (off (+ +r-port+ (* 16 p)))
           (old (xhci-r o off))
           (had-chg (/= (logand old +p-changes+) 0))
           (d (port-dev o p)))
      (declare (type u32 p off old))
      (setf (usb-dev-kind d) device
            (usb-dev-port d) port
            (usb-dev-speed d) speed
            (aref (xhci-port-speed o) p) speed)
      (port-wake-sync o p)
      (usb-dev-reset d)
      (setf (xhci-r o off) (logior (logand old +p-wake+) (port-connect-word o p speed)))
      (unless had-chg (post-psc-event o port))))
  nil)

(defun xhci-detach (o port)
  "detach any device on 1-based root-hub PORT (1..PORTS); posts Port Status Change Event and wakes any
   sleeping endpoints on slots bound to PORT so in-flight transfers fail with USB Transaction Error."
  (declare (type xhci o) (type u32 port))
  (when (and (>= port 1) (<= port (xhci-ports o)) (<= port +xhci-max-ports+))
    (let* ((p (1- port))
           (off (+ +r-port+ (* 16 p)))
           (old (xhci-r o off))
           (d (port-dev o p)))
      (declare (type u32 p off old))
      (when (or (/= (usb-dev-kind d) 0) (logbitp 0 old))
        (let ((had-chg (/= (logand old +p-changes+) 0)))
          ;; Clear port/speed and call USB-DEV-RESET while KIND is set so :RESET sees detach, then clear KIND
          (setf (usb-dev-port d) 0
                (usb-dev-speed d) 0
                (aref (xhci-port-speed o) p) 0)
          (port-wake-sync o p)
          (usb-dev-reset d)
          (setf (usb-dev-kind d) 0)
          (setf (xhci-r o off) (logior (logand old +p-wake+) +p-reset+ +p-csc+))
          ;; Any slot bound to this port with sleeping endpoints must notice disconnect at next microframe
          (dotimes (si +xhci-slots+)
            (when (and (logbitp si (xhci-slots o)) (= (aref (xhci-slot-port o) si) port))
              (let ((slp (aref (xhci-ep-sleeping o) si)))
                (declare (type u32 slp))
                (unless (= slp 0)
                  (setf (aref (xhci-ep-marked o) si) (logior (aref (xhci-ep-marked o) si) slp)
                        (aref (xhci-ep-sleeping o) si) 0)))))
          (unless had-chg (post-psc-event o port))))))
  nil)

(defun xhci-wake (o port ep)
  "mark endpoint EP (USB bEndpointAddress: 00h EP0, 01h-0Fh OUT, 81h-8Fh IN) on 1-based PORT as ready.
   Increments the device-owned per-endpoint counter WAKE-GEN and then per-port counter PORT-WAKE-GEN
   via ATOMIC-SET-AREF; the controller compares against its own WAKE-SEEN / PORT-WAKE-SEEN copies at
   the microframe boundary, so no read-modify-write can lose a wake provided each device (port) has
   at most one thread that wakes it. Because core:atomic-aref / core:atomic-set-aref are relaxed
   (ctilrt.h; core/ctil currently lack acquire/release array atomics), this must still be called on
   the controller's thread on weakly-ordered hosts (ARM64, PowerPC) until release/acquire array
   atomics are added."
  (declare (type xhci o) (type u32 port ep))
  (when (and (>= port 1) (<= port +xhci-max-ports+))
    (let* ((p (1- port))
           (dci (ep-addr-to-dci ep))
           (idx (logior (ash p 5) dci))
           (wg (xhci-wake-gen o))
           (pg (xhci-port-wake-gen o)))
      (declare (type u32 p dci idx))
      (atomic-set-aref wg idx (wrap 32 (+ (atomic-aref wg idx) 1)))
      (atomic-set-aref pg p (wrap 32 (+ (atomic-aref pg p) 1)))))
  nil)

(defun port-write (o i written mask)
  "PORTSC[I] written ([XHCI] 4.19, 5.4.8): RW1C change bits, wake enables, PED disable, PR/WPR reset, LWS."
  (declare (type xhci o) (type u32 i written mask))
  (let* ((off (+ +r-port+ (* 16 i)))
         (old (xhci-r o off))
         ;; Clear change bits written as 1
         (p (logand old (lognot (logand written +p-changes+))))
         (post-psc 0))
    (declare (type u32 off old p post-psc))
    ;; Wake enables (bits 27:25)
    (setq p (logior (logand p (lognot (logand mask +p-wake+))) (logand written +p-wake+)))
    (when (logbitp 0 p)                   ; CCS = 1: device connected
      (let ((chg-before (logand p +p-changes+))
            (do-wpr (and (logbitp 31 written) (port-usb3-p o i)))
            (do-pr (logbitp 4 written)))
        (declare (type u32 chg-before))
        (cond
          ((or do-pr do-wpr)
           ;; Port Reset / Warm Port Reset completes immediately: device resets, PED=1, PLS=U0, PRC (+ WRC on WPR)
           (usb-dev-reset (port-dev o i))
           (setq p (logior (logand p (lognot +p-pls-mask+))
                           +p-ped+ +p-pls-u0+ +p-prc+
                           (if do-wpr +p-wrc+ 0)))
           (when (= chg-before 0) (setq post-psc 1)))
          (t
           ;; PED (bit 1, RW1CS): writing 1 disables enabled port ([XHCI] 5.4.8)
           (when (and (logbitp 1 written) (logbitp 1 p))
             (setq p (logior (logand p (lognot (logior +p-ped+ +p-pls-mask+))) +p-pls-disabled+)))
           ;; LWS (bit 16): write PLS (U0 or U3)
           (when (logbitp 16 written)
             (let ((req-pls (xhci-field trb-aux portsc pls written))
                   (cur-pls (xhci-field trb-aux portsc pls p)))
               (declare (type u32 req-pls cur-pls))
               (when (or (= req-pls 0) (= req-pls 3))
                 (setq p (xhci-set-field trb-aux portsc pls req-pls p))
                 (when (and (= req-pls 0) (/= cur-pls 0))
                   (setq p (logior p +p-plc+))
                   (when (= chg-before 0) (setq post-psc 1))))))))))
    (setf (xhci-r o off) p)
    (when (= post-psc 1) (post-psc-event o (1+ i))))
  nil)

;;; ---- output context and endpoint lifecycle helpers ([XHCI] 6.2) -----------------------------

(defun ep-check-buf (o buf len)
  "return T when [BUF, BUF+LEN) is within controller memory; otherwise note memory fault and return NIL"
  (declare (type xhci o) (type u64 buf) (type u32 len))
  (cond ((= len 0) t)
        ((usb-hc-range-ok-p o buf len) t)
        (t (when (= (xhci-fault o) 0) (setf (xhci-fault o) 1))
           nil)))

(defun ep-ctx-writeback (o slot dci)
  "write EP State and TR Dequeue Pointer | DCS back to Output EP Context ([XHCI] 6.2.3)"
  (declare (type xhci o) (type u32 slot dci))
  (let* ((si (1- slot))
         (ctx (aref (xhci-slot-ctx o) si)))
    (declare (type u32 si) (type u64 ctx))
    (when (and (/= ctx 0) (ep-check-buf o ctx (* +xhci-ctx-bytes+ (1+ dci))))
      (let* ((k (ep-index slot dci))
             (ep-a (+ ctx (* +xhci-ctx-bytes+ dci)))
             (dw0 (rd32 o ep-a))
             (dq (aref (xhci-ep-dq o) k))
             (dcs (aref (xhci-ep-dcs o) k)))
        (declare (type u32 k dw0 dcs) (type u64 ep-a dq))
        (wr32 o ep-a (xhci-set-field ep-ctx w0 state (aref (xhci-ep-state o) k) dw0))
        (wr32 o (+ ep-a 8) (logior (logand (wrap 32 dq) #xFFFFFFF0) (logand dcs 1)))
        (wr32 o (+ ep-a 12) (wrap 32 (ash dq -32))))))
  nil)

(defun ep-clear-marks (o slot dci)
  "clear pending mark and sleeping bits for endpoint (SLOT, DCI)"
  (declare (type xhci o) (type u32 slot dci))
  (let ((si (1- slot)) (m (lognot (ash 1 dci))))
    (declare (type u32 si m))
    (setf (aref (xhci-ep-marked o) si) (logand (aref (xhci-ep-marked o) si) m)
          (aref (xhci-ep-sleeping o) si) (logand (aref (xhci-ep-sleeping o) si) m)))
  nil)

(defun ep-clear-state (o slot dci)
  "clear all internal endpoint state and marks for (SLOT, DCI)"
  (declare (type xhci o) (type u32 slot dci))
  (let ((k (ep-index slot dci)))
    (declare (type u32 k))
    (setf (aref (xhci-ep-state o) k) +ep-disabled+
          (aref (xhci-ep-type o) k) 0
          (aref (xhci-ep-mps o) k) 0
          (aref (xhci-ep-dq o) k) 0
          (aref (xhci-ep-dcs o) k) 0
          (aref (xhci-ep-td-bytes o) k) 0)
    (ep-clear-marks o slot dci)
    (when (= dci 1) (setf (aref (xhci-ep0-data-dir o) (1- slot)) 0)))
  nil)

(defun ep-disable (o slot dci)
  "disable endpoint (SLOT, DCI), clearing its state and marks and updating Output EP Context if previously enabled"
  (declare (type xhci o) (type u32 slot dci))
  (let* ((si (1- slot))
         (prev (aref (xhci-ep-state o) (ep-index slot dci)))
         (ctx (aref (xhci-slot-ctx o) si)))
    (declare (type u32 si prev) (type u64 ctx))
    (ep-clear-state o slot dci)
    (when (and (/= prev +ep-disabled+) (/= ctx 0) (ep-check-buf o ctx (* +xhci-ctx-bytes+ (1+ dci))))
      (let ((ep-a (+ ctx (* +xhci-ctx-bytes+ dci))))
        (declare (type u64 ep-a))
        (wr32 o ep-a (xhci-set-field ep-ctx w0 state +ep-disabled+ (rd32 o ep-a))))))
  nil)

(defun ep-install (o slot dci et mps dq dcs)
  "install a Running endpoint (SLOT, DCI) with type ET, MPS, dequeue DQ and cycle DCS"
  (declare (type xhci o) (type u32 slot dci et mps dcs) (type u64 dq))
  (let ((k (ep-index slot dci)))
    (declare (type u32 k))
    (setf (aref (xhci-ep-state o) k) +ep-running+
          (aref (xhci-ep-type o) k) et
          (aref (xhci-ep-mps o) k) mps
          (aref (xhci-ep-dq o) k) dq
          (aref (xhci-ep-dcs o) k) dcs
          (aref (xhci-ep-td-bytes o) k) 0)
    (ep-clear-marks o slot dci)
    (when (= dci 1) (setf (aref (xhci-ep0-data-dir o) (1- slot)) 0)))
  nil)

(defun ep-set-state (o slot dci new-state)
  "transition endpoint (SLOT, DCI) to NEW-STATE, reset in-flight TD state and marks, and write back Output EP Context"
  (declare (type xhci o) (type u32 slot dci new-state))
  (let ((k (ep-index slot dci)))
    (declare (type u32 k))
    (setf (aref (xhci-ep-state o) k) new-state
          (aref (xhci-ep-td-bytes o) k) 0)
    (ep-clear-marks o slot dci)
    (when (= dci 1) (setf (aref (xhci-ep0-data-dir o) (1- slot)) 0))
    (ep-ctx-writeback o slot dci))
  nil)

(defun ep-halt (o slot dci)
  "transition endpoint (SLOT, DCI) to Halted state and write back its Output EP Context"
  (declare (type xhci o) (type u32 slot dci))
  (ep-set-state o slot dci +ep-halted+))

(defun copy-ctx-words (o dst src)
  "copy one 32-byte context (8 words) from SRC to DST in guest memory"
  (declare (type xhci o) (type u64 dst src))
  (dotimes (w 8) (wr32 o (+ dst (* 4 w)) (rd32 o (+ src (* 4 w)))))
  nil)

;;; ---- the reset ----------------------------------------------------------------------------------

(defun clear-slot-state (o si)
  "clear internal state for 0-based slot index SI (0..31)"
  (declare (type xhci o) (type u32 si))
  (let ((slot (1+ si)))
    (declare (type u32 slot))
    (setf (aref (xhci-slot-state o) si) 0
          (aref (xhci-slot-port o) si) 0
          (aref (xhci-slot-ctx o) si) 0
          (aref (xhci-ep-marked o) si) 0
          (aref (xhci-ep-sleeping o) si) 0
          (aref (xhci-ep0-data-dir o) si) 0)
    (dotimes (dci +xhci-eps+) (ep-clear-state o slot dci)))
  nil)

(defun xhci-reset (o)
  "a hardware reset, and HCRST ([XHCI] 5.4.1): every register at its reset value, no slot, no event ring;
   any physically attached devices stay plugged in and reset with their ports. Capability registers and
   PAGESIZE are answered directly by DEFINE-XHCI-LAYOUT."
  (declare (type xhci o))
  (dev-reset o)
  (setf (xhci-r o +r-sts+) +s-hch+ (xhci-r o +r-imod+) 4000
        (xhci-frame-left o) 0 (xhci-pending o) 0 (xhci-slots o) 0 (xhci-cmd-dq o) 0 (xhci-rcs o) 0
        (xhci-crr o) 0 (xhci-er-base o) 0 (xhci-er-size o) 0 (xhci-er-enq o) 0 (xhci-pcs o) 1
        (xhci-er-full o) 0 (xhci-psc-pending o) 0 (xhci-fault o) 0)
  (dotimes (si +xhci-slots+) (clear-slot-state o si))
  (dotimes (p +xhci-max-ports+)
    (port-wake-sync o p)
    (usb-dev-reset (port-dev o p)))
  (dotimes (i (xhci-ports o))
    (setf (xhci-r o (+ +r-port+ (* 16 i)))
          (if (= (usb-dev-kind (port-dev o i)) 0)
              +p-reset+
              (port-connect-word o i (aref (xhci-port-speed o) i)))))
  nil)

;;; ---- the commands ([XHCI] 4.6) --------------------------------------------------------------

(defun slot-on-p (o s)
  (declare (type xhci o) (type u32 s))
  (and (>= s 1) (<= s +xhci-slots+) (logbitp (1- s) (xhci-slots o))))

(defun cmd-cc (cc &optional (slot 0))
  "pack a Command Completion answer: CC + 256 * SLOT (0 when faulted or refused)"
  (declare (type u32 cc slot))
  (logior (logand cc #xFF) (ash (logand slot #xFF) 8)))

(defun enable-slot (o)
  "Enable Slot ([XHCI] 4.6.3): the lowest slot not enabled up to MaxSlotsEn -> its ID, or 0"
  (declare (type xhci o))
  (let ((s 0) (top (min +xhci-slots+ (logand (xhci-r o +r-config+) #xFF))))
    (declare (type u32 s top))
    (dotimes (j top)
      (when (and (= s 0) (not (logbitp j (xhci-slots o)))) (setq s (1+ j))))
    (unless (= s 0)
      (clear-slot-state o (1- s))
      (setf (xhci-slots o) (logior (xhci-slots o) (ash 1 (1- s)))))
    s))

(defun ep-type-valid-for-dci-p (dci et)
  "T when endpoint type ET is a supported non-isochronous type matching DCI direction ([XHCI] 4.5.1, 6.2.3)"
  (declare (type u32 dci et))
  (if (= (logand dci 1) 0)
      (or (= et +ep-type-bulk-out+) (= et +ep-type-intr-out+))
      (or (= et +ep-type-bulk-in+) (= et +ep-type-intr-in+))))

(defun cmd-address-device (o slot si st bsr cmd)
  "Address Device ([XHCI] 4.6.5): BSR=1 transitions Enabled->Default (no SET_ADDRESS);
   BSR=0 transitions Enabled or Default -> Addressed (assigns USB device address = SLOT)."
  (declare (type xhci o) (type u32 slot si st bsr) (type u64 cmd))
  ;; BSR=1 is valid only from Enabled ([XHCI] 4.6.5)
  (when (and (= bsr 1) (/= st +slot-enabled+))
    (return-from cmd-address-device +cc-context-state+))
  (let ((ic (logand (rd64 o cmd) #xFFFFFFFFFFFFFFF0)))
    (declare (type u64 ic))
    (when (or (/= (xhci-fault o) 0) (not (ep-check-buf o ic #x60)))
      (return-from cmd-address-device 0))
    (let* ((drop (rd32 o ic))
           (add (rd32 o (+ ic 4)))
           (s0 (rd32 o (+ ic #x20)))
           (s1 (rd32 o (+ ic #x24)))
           (s2 (rd32 o (+ ic #x28)))
           (rhport (xhci-field slot-ctx w1 rhport s1))
           (route (xhci-field slot-ctx w0 route s0))
           (hub (xhci-field slot-ctx w0 hub s0))
           (ctx-ent (xhci-field slot-ctx w0 ctx-ent s0))
           (intr (xhci-field slot-ctx w2 intr s2)))
      (declare (type u32 drop add s0 s1 s2 rhport route hub ctx-ent intr))
      (cond
        ((/= (xhci-fault o) 0) 0)
        ;; Check port has an attached and enabled device first (no-device -> Transaction Error)
        ((or (< rhport 1) (> rhport (xhci-ports o)) (> rhport +xhci-max-ports+)
             (/= route 0)
             (= (usb-dev-kind (port-dev o (1- rhport))) 0)
             (not (logbitp 1 (xhci-r o (+ +r-port+ (* 16 (1- rhport)))))))
         +cc-transaction+)
        ;; Validate Input Context flags & Slot Context fields ([XHCI] 4.6.5)
        ((or (/= drop 0) (/= add 3) (/= hub 0) (/= intr 0) (< ctx-ent 1))
         +cc-parameter+)
        (t
         (let* ((e1 (rd32 o (+ ic #x44)))
                (ep-type (xhci-field ep-ctx w1 ep-type e1))
                (mps (xhci-field ep-ctx w1 mps e1))
                (e2 (rd32 o (+ ic #x48)))
                (dq (logand (rd64 o (+ ic #x48)) #xFFFFFFFFFFFFFFF0))
                (dcs (xhci-field ep-ctx w2 dcs e2))
                (dcbaa (logand (reg64 o +r-dcbaap+) #xFFFFFFFFFFFFFFC0)))
           (declare (type u32 e1 ep-type mps e2 dcs) (type u64 dq dcbaa))
           (when (not (ep-check-buf o dcbaa (* 8 (1+ slot))))
             (return-from cmd-address-device 0))
           (let ((out-ctx (logand (rd64 o (+ dcbaa (* 8 slot))) #xFFFFFFFFFFFFFFC0)))
             (declare (type u64 out-ctx))
             (cond
               ((/= (xhci-fault o) 0) 0)
               ((or (= out-ctx 0) (/= ep-type +ep-type-ctrl+) (= mps 0)) +cc-parameter+)
               ((not (ep-check-buf o out-ctx #x40)) 0)
               (t
                (let ((nst (if (= bsr 1) +slot-default+ +slot-addressed+))
                      (addr (if (= bsr 1) 0 slot)))
                  (declare (type u32 nst addr))
                  ;; Copy Input Slot Context -> Output Slot Context
                  (copy-ctx-words o out-ctx (+ ic #x20))
                  (when (= (xhci-field slot-ctx w0 speed s0) 0)
                    (wr32 o out-ctx (xhci-set-field slot-ctx w0 speed (aref (xhci-port-speed o) (1- rhport)) s0)))
                  (wr32 o (+ out-ctx 12) (command-word slot-ctx w3 (state nst) (addr addr)))
                  (setf (aref (xhci-slot-state o) si) nst
                        (aref (xhci-slot-port o) si) rhport
                        (aref (xhci-slot-ctx o) si) out-ctx
                        (usb-dev-addr (port-dev o (1- rhport))) addr)
                  (if (= st +slot-enabled+)
                      ;; First entry from Enabled: copy Input EP0 Context and install EP0 ring
                      (progn
                        (copy-ctx-words o (+ out-ctx +xhci-ctx-bytes+) (+ ic #x40))
                        (wr32 o (+ out-ctx +xhci-ctx-bytes+)
                              (xhci-set-field ep-ctx w0 state +ep-running+ (rd32 o (+ out-ctx +xhci-ctx-bytes+))))
                        (ep-install o slot 1 +ep-type-ctrl+ mps dq dcs))
                      ;; Default -> Addressed (BSR=0): update MPS, preserve live EP0 ring position ([XHCI] 4.6.5)
                      (let ((ep0-a (+ out-ctx +xhci-ctx-bytes+)))
                        (declare (type u64 ep0-a))
                        (setf (aref (xhci-ep-mps o) (ep-index slot 1)) mps)
                        (wr32 o (+ ep0-a 4) (xhci-set-field ep-ctx w1 mps mps (rd32 o (+ ep0-a 4))))
                        (ep-ctx-writeback o slot 1)))
                  +cc-success+))))))))))

(defun cmd-configure-endpoint (o slot si ctx dc cmd)
  "Configure Endpoint ([XHCI] 4.6.6)"
  (declare (type xhci o) (type u32 slot si dc) (type u64 ctx cmd))
  (when (= dc 1)
    ;; Deconfigure: disable all DCI 2..31, Slot State -> Addressed (2), Context Entries = 1
    (loop for dci from 2 to 31 do (ep-disable o slot dci))
    (setf (aref (xhci-slot-state o) si) +slot-addressed+)
    (when (and (/= ctx 0) (ep-check-buf o ctx +xhci-ctx-bytes+))
      (wr32 o ctx (xhci-set-field slot-ctx w0 ctx-ent 1 (rd32 o ctx)))
      (wr32 o (+ ctx 12) (xhci-set-field slot-ctx w3 state +slot-addressed+ (rd32 o (+ ctx 12)))))
    (return-from cmd-configure-endpoint +cc-success+))
  (let ((ic (logand (rd64 o cmd) #xFFFFFFFFFFFFFFF0)))
    (declare (type u64 ic))
    (when (or (/= (xhci-fault o) 0) (not (ep-check-buf o ic #x40)))
      (return-from cmd-configure-endpoint 0))
    (let* ((drop (rd32 o ic))
           (add (rd32 o (+ ic 4)))
           (s0 (rd32 o (+ ic #x20)))
           (s2 (rd32 o (+ ic #x28)))
           (ctx-ent (xhci-field slot-ctx w0 ctx-ent s0))
           (intr (xhci-field slot-ctx w2 intr s2))
           (bad 0))
      (declare (type u32 drop add s0 s2 ctx-ent intr bad))
      (cond
        ((/= (xhci-fault o) 0) 0)
        ((or (= (logand add 1) 0) (/= (logand add 2) 0) (/= (logand drop 3) 0)
             (< ctx-ent 1) (/= intr 0))
         +cc-parameter+)
        (t
         ;; Validate every added endpoint first (atomic: fail with Parameter Error if any is invalid/unsupported)
         (loop for dci from 2 to 31 do
           (when (and (= bad 0) (= (xhci-fault o) 0) (logbitp dci add))
             (when (ep-check-buf o ic (+ #x40 (* +xhci-ctx-bytes+ dci)))
               (let* ((ea (+ ic #x20 (* +xhci-ctx-bytes+ dci)))
                      (e0 (rd32 o ea))
                      (e1 (rd32 o (+ ea 4)))
                      (streams (xhci-field ep-ctx w0 streams e0))
                      (et (xhci-field ep-ctx w1 ep-type e1))
                      (mps (xhci-field ep-ctx w1 mps e1)))
                 (declare (type u64 ea) (type u32 e0 e1 streams et mps))
                 (when (or (/= streams 0) (= mps 0) (not (ep-type-valid-for-dci-p dci et)))
                   (setq bad 1))))))
         (cond
           ((/= (xhci-fault o) 0) 0)
           ((/= bad 0) +cc-parameter+)
           (t
            ;; Apply drops (not re-added)
            (loop for dci from 2 to 31 do
              (when (and (logbitp dci drop) (not (logbitp dci add)))
                (ep-disable o slot dci)))
            ;; Apply adds
            (loop for dci from 2 to 31 do
              (when (and (= (xhci-fault o) 0) (logbitp dci add))
                (let* ((ea (+ ic #x20 (* +xhci-ctx-bytes+ dci)))
                       (e1 (rd32 o (+ ea 4)))
                       (e2 (rd32 o (+ ea 8)))
                       (et (xhci-field ep-ctx w1 ep-type e1))
                       (mps (xhci-field ep-ctx w1 mps e1))
                       (dq (logand (rd64 o (+ ea 8)) #xFFFFFFFFFFFFFFF0))
                       (dcs (xhci-field ep-ctx w2 dcs e2)))
                  (declare (type u64 ea dq) (type u32 e1 e2 et mps dcs))
                  (when (and (/= ctx 0) (ep-check-buf o ctx (* +xhci-ctx-bytes+ (1+ dci))))
                    (let ((ep-a (+ ctx (* +xhci-ctx-bytes+ dci))))
                      (declare (type u64 ep-a))
                      (copy-ctx-words o ep-a ea)
                      (wr32 o ep-a (xhci-set-field ep-ctx w0 state +ep-running+ (rd32 o ep-a)))))
                  (ep-install o slot dci et mps dq dcs))))
            ;; New Slot State: Configured if any DCI 2..31 is enabled, else Addressed
            (let ((any-ep 0))
              (declare (type u32 any-ep))
              (loop for dci from 2 to 31 do
                (when (/= (aref (xhci-ep-state o) (ep-index slot dci)) +ep-disabled+) (setq any-ep 1)))
              (let ((nst (if (= any-ep 1) +slot-configured+ +slot-addressed+)))
                (declare (type u32 nst))
                (setf (aref (xhci-slot-state o) si) nst)
                (when (and (/= ctx 0) (ep-check-buf o ctx +xhci-ctx-bytes+))
                  (wr32 o ctx (xhci-set-field slot-ctx w0 ctx-ent ctx-ent (rd32 o ctx)))
                  (wr32 o (+ ctx 12) (xhci-set-field slot-ctx w3 state nst (rd32 o (+ ctx 12)))))))
            +cc-success+)))))))

(defun cmd-evaluate-context (o slot ctx cmd)
  "Evaluate Context ([XHCI] 4.6.7): update Slot Max Exit Latency / Interrupter Target and EP0 MPS."
  (declare (type xhci o) (type u32 slot) (type u64 ctx cmd))
  (let ((ic (logand (rd64 o cmd) #xFFFFFFFFFFFFFFF0)))
    (declare (type u64 ic))
    (when (or (/= (xhci-fault o) 0) (not (ep-check-buf o ic #x60)))
      (return-from cmd-evaluate-context 0))
    (let ((drop (rd32 o ic))
          (add (rd32 o (+ ic 4)))
          (bad 0))
      (declare (type u32 drop add bad))
      (cond
        ((/= (xhci-fault o) 0) 0)
        ((/= drop 0) +cc-parameter+)
        (t
         (when (logbitp 0 add)
           (let ((s1 (rd32 o (+ ic #x24))) (s2 (rd32 o (+ ic #x28))))
             (declare (type u32 s1 s2))
             (if (/= (xhci-field slot-ctx w2 intr s2) 0)
                 (setq bad 1)
                 (when (and (/= ctx 0) (ep-check-buf o ctx +xhci-ctx-bytes+))
                   (wr32 o (+ ctx 4)
                         (xhci-set-field slot-ctx w1 latency (xhci-field slot-ctx w1 latency s1) (rd32 o (+ ctx 4))))
                   (wr32 o (+ ctx 8) (xhci-set-field slot-ctx w2 intr 0 (rd32 o (+ ctx 8))))))))
         (when (and (= bad 0) (logbitp 1 add))
           (let ((mps (xhci-field ep-ctx w1 mps (rd32 o (+ ic #x44)))))
             (declare (type u32 mps))
             (if (= mps 0)
                 (setq bad 1)
                 (progn
                   (setf (aref (xhci-ep-mps o) (ep-index slot 1)) mps)
                   (when (and (/= ctx 0) (ep-check-buf o ctx #x40))
                     (wr32 o (+ ctx +xhci-ctx-bytes+ 4)
                           (xhci-set-field ep-ctx w1 mps mps (rd32 o (+ ctx +xhci-ctx-bytes+ 4)))))))))
         (if (/= bad 0) +cc-parameter+ +cc-success+))))))

(defcommands trb
  :width 32 :state (xhci o) :with ((cmd u64)) :answers u32 :unknown (+cc-trb+)
  :doc "the command TRBs, by their fourth word ([XHCI] 6.4.3) -> the completion code + 256 x slot, 0 when it is
        refused or faulted. The Link TRB is the ring's (RING-COMMANDS)")

(defmacro defxhci-cmd (name encoding (&key slot-states ep-states) &body body)
  "Declare xHCI command TRB NAME with ENCODING and declarative slot/endpoint state preconditions.
   When :SLOT-STATES is non-nil, verifies SLOT-ON-P (else Slot Not Enabled) and slot state (else
   Context State Error), binding SI, ST and CTX. When :EP-STATES is also given, verifies EP in 1..31
   and endpoint state (else Context State Error), binding K and EST. Packs BODY's completion code with
   SLOT (returning 0 on fault/refusal)."
  (if (null slot-states)
      `(definsn trb ,name ,encoding ,@body)
      (let* ((slot-check (if (eq slot-states :any)
                             t
                             `(or ,@(mapcar (lambda (s) `(= st ,s)) slot-states))))
             (ep-body (if (null ep-states)
                          `(let ((cc (progn ,@body)))
                             (declare (type u32 cc))
                             (if (or (/= (xhci-fault o) 0) (= cc 0)) 0 (cmd-cc cc slot)))
                          `(if (or (< ep 1) (> ep 31))
                               (cmd-cc +cc-context-state+ slot)
                               (let* ((k (ep-index slot ep))
                                      (est (aref (xhci-ep-state o) k)))
                                 (declare (type u32 k est) (ignorable k est))
                                 (if (not (or ,@(mapcar (lambda (s) `(= est ,s)) ep-states)))
                                     (cmd-cc +cc-context-state+ slot)
                                     (let ((cc (progn ,@body)))
                                       (declare (type u32 cc))
                                       (if (or (/= (xhci-fault o) 0) (= cc 0)) 0 (cmd-cc cc slot)))))))))
        `(definsn trb ,name ,encoding
           (if (not (slot-on-p o slot))
               (cmd-cc +cc-slot-not-enabled+ slot)
               (let* ((si (1- slot))
                      (st (aref (xhci-slot-state o) si))
                      (ctx (aref (xhci-slot-ctx o) si)))
                 (declare (type u32 si st) (type u64 ctx) (ignorable si st ctx))
                 (if (not ,slot-check)
                     (cmd-cc +cc-context-state+ slot)
                     ,ep-body)))))))

(defxhci-cmd no-op "---------------- 010111 ----------" ()
  +cc-success+)

(defxhci-cmd enable-slot "---------------- 001001 ----------" ()
  (let ((k (enable-slot o)))
    (declare (type u32 k))
    (if (= k 0) +cc-no-slots+ (cmd-cc +cc-success+ k))))

(defxhci-cmd disable-slot "slot:8 -------- 001010 ----------" (:slot-states :any)
  (when (and (/= ctx 0) (> st +slot-enabled+) (ep-check-buf o ctx +xhci-ctx-bytes+))
    (wr32 o (+ ctx 12) (xhci-set-field slot-ctx w3 state 0 (rd32 o (+ ctx 12))))
    (loop for dci from 1 to 31 do (ep-disable o slot dci)))
  (clear-slot-state o si)
  (setf (xhci-slots o) (logand (xhci-slots o) (lognot (ash 1 si))))
  +cc-success+)

(defxhci-cmd address-device "slot:8 -------- 001011 bsr:1 ---------"
  (:slot-states (+slot-enabled+ +slot-default+))
  (cmd-address-device o slot si st bsr cmd))

(defxhci-cmd configure-endpoint "slot:8 -------- 001100 dc:1 ---------"
  (:slot-states (+slot-addressed+ +slot-configured+))
  (cmd-configure-endpoint o slot si ctx dc cmd))

(defxhci-cmd evaluate-context "slot:8 -------- 001101 ----------"
  (:slot-states (+slot-default+ +slot-addressed+ +slot-configured+))
  (cmd-evaluate-context o slot ctx cmd))

(defxhci-cmd reset-endpoint "slot:8 --- ep:5 001110 ----------"
  (:slot-states (+slot-default+ +slot-addressed+ +slot-configured+)
   :ep-states (+ep-halted+))
  (ep-set-state o slot ep +ep-stopped+)
  +cc-success+)

(defxhci-cmd stop-endpoint "slot:8 --- ep:5 001111 ----------"
  (:slot-states (+slot-default+ +slot-addressed+ +slot-configured+)
   :ep-states (+ep-running+))
  (let ((was-pending (or (logbitp ep (aref (xhci-ep-marked o) si))
                         (logbitp ep (aref (xhci-ep-sleeping o) si))))
        (dq (aref (xhci-ep-dq o) k))
        (dcs (aref (xhci-ep-dcs o) k)))
    (declare (type u64 dq) (type u32 dcs))
    (ep-set-state o slot ep +ep-stopped+)
    ;; [XHCI] 4.6.9: if a TRB was in progress/waiting on this ring, post Stopped Transfer Event before Command Completion
    (when (and was-pending (= (xhci-fault o) 0) (ep-check-buf o dq 16))
      (let ((d3 (rd32 o (+ dq 12))))
        (declare (type u32 d3))
        (when (and (= (xhci-fault o) 0) (= (xhci-field trb-dw3 xfer c d3) dcs))
          (post-xfer-event o dq +cc-stopped-len-inv+ 0 slot ep 0)))))
  +cc-success+)

(defxhci-cmd set-tr-dequeue-pointer "slot:8 --- ep:5 010000 ----------"
  (:slot-states (+slot-default+ +slot-addressed+ +slot-configured+)
   :ep-states (+ep-stopped+ +ep-error+))
  (let* ((w0 (rd32 o cmd))
         (w2 (rd32 o (+ cmd 8)))
         (sct (xhci-field trb-aux set-dq-w0 sct w0))
         (stream-id (xhci-field trb-aux set-dq-w2 stream w2))
         (new-dq (logand (rd64 o cmd) #xFFFFFFFFFFFFFFF0))
         (new-dcs (xhci-field trb-aux set-dq-w0 dcs w0)))
    (declare (type u32 w0 w2 sct stream-id new-dcs) (type u64 new-dq))
    (cond
      ((/= (xhci-fault o) 0) 0)
      ((or (/= sct 0) (/= stream-id 0)) +cc-trb+)
      (t
       (setf (aref (xhci-ep-dq o) k) new-dq
             (aref (xhci-ep-dcs o) k) new-dcs)
       (ep-set-state o slot ep est)
       +cc-success+))))

;; [XHCI] 4.6.11: Reset Device is valid only in Addressed or Configured state (Default -> Context State Error)
(defxhci-cmd reset-device "slot:8 -------- 010001 ----------"
  (:slot-states (+slot-addressed+ +slot-configured+))
  (let ((port (aref (xhci-slot-port o) si)))
    (declare (type u32 port))
    (loop for dci from 2 to 31 do (ep-disable o slot dci))
    (setf (aref (xhci-ep0-data-dir o) si) 0
          (aref (xhci-slot-state o) si) +slot-default+)
    (when (and (>= port 1) (<= port +xhci-max-ports+)) (usb-dev-reset (port-dev o (1- port))))
    (when (and (/= ctx 0) (ep-check-buf o ctx +xhci-ctx-bytes+))
      (wr32 o ctx (xhci-set-field slot-ctx w0 ctx-ent 1 (rd32 o ctx)))
      (wr32 o (+ ctx 12) (command-word slot-ctx w3 (state +slot-default+) (addr 0)))))
  +cc-success+)

(defxhci-cmd get-port-bandwidth "---------------- 010101 ----------" ()
  (dev-refuse o 5 "xhci: Get Port Bandwidth is refused (the ports' bandwidth is not described): the command ring stops there")
  0)

(define-commands trb :run command)

(defun ring-commands (o)
  "the command ring served from its dequeue pointer while the TRBs' cycle bit is RCS ([XHCI] 4.9.3)"
  (declare (type xhci o))
  (let ((go-on 1) (visits +xhci-command-visits+))
    (declare (type u32 go-on visits))
    (loop while (and (= go-on 1) (= (xhci-fault o) 0)) do
      (let ((a (xhci-cmd-dq o)))
        (declare (type u64 a))
        (if (not (usb-hc-range-ok-p o a 16))
            (progn (when (= (xhci-fault o) 0) (setf (xhci-fault o) 1)) (setq go-on 0))
            (let ((d3 (rd32 o (+ a 12))))
              (declare (type u32 d3))
              (cond ((or (/= (xhci-field trb-dw3 xfer c d3) (xhci-rcs o)) (= (xhci-fault o) 1)) (setq go-on 0))
                    ((= visits 0)
                     (dev-refuse o 6 "xhci: the command ring still has TRBs after 16384: its service stops there")
                     (setq go-on 0))
                    ((= (xhci-field trb-dw3 xfer ttype d3) +trb-link+)
                     (setq visits (1- visits))
                     (setf (xhci-cmd-dq o) (logand (rd64 o a) #xFFFFFFFFFFFFFFF0))
                     (when (= (xhci-field trb-dw3 xfer tc d3) 1) (setf (xhci-rcs o) (logxor (xhci-rcs o) 1))))
                    (t
                     ;; Stop Endpoint can post both Stopped-Len-Inv and Command Completion (2 events)
                     (let ((need (if (= (xhci-field trb-dw3 xfer ttype d3) +trb-cmd-stop-ep+) 2 1)))
                       (declare (type u32 need))
                       (if (not (event-ring-ensure-space o need))
                           (setq go-on 0)
                           (progn
                             (setq visits (1- visits))
                             (let ((r (command o a d3)))
                               (declare (type u32 r))
                               (if (= r 0)
                                   (setq go-on 0)
                                   (progn
                                     (setf (xhci-cmd-dq o) (+ a 16))
                                     (post-event o (wrap 32 a) (wrap 32 (ash a -32))
                                                 (command-word trb-dw2 ev (cc (logand r #xFF)))
                                                 (command-word trb-dw3 ev-cmd (slot (ldb (byte 8 8) r)))))))))))))))))
  nil)

;;; ---- transfer rings ([XHCI] 4.9.2, 4.10, 4.11, 6.4.1) --------------------------------------

(defun ep-advance-trb (o k)
  "advance endpoint K's dequeue pointer by one 16-byte TRB"
  (declare (type xhci o) (type u32 k))
  (setf (aref (xhci-ep-dq o) k) (+ (aref (xhci-ep-dq o) k) 16))
  nil)

(defun ep-skip-chained-td (o slot dci k short-trb short-rem short-ev-want)
  "skip remaining chained TRBs after a Short Packet ([XHCI] 4.10.1.1); handles Link TRBs, Event Data TRBs,
   and bounded walks so hostile chains cannot hang. Posts the short TRB's event (when ISP or IOC was set on it)
   AND the tail Event Data (ED=1, EDTLA) or last IOC TRB's event ([XHCI] 4.10.1.1.1, 4.10.1.1.2)."
  (declare (type xhci o) (type u32 slot dci k short-rem short-ev-want) (type u64 short-trb))
  (when (and (= (xhci-fault o) 0) (= short-ev-want 1))
    (post-xfer-event o short-trb +cc-short-packet+ short-rem slot dci 0))
  (let ((steps +xhci-max-td-trbs+) (go-on 1) (ed-ev-sent 0) (total-rem short-rem))
    (declare (type u32 steps go-on ed-ev-sent total-rem))
    (loop while (and (= go-on 1) (= (xhci-fault o) 0)) do
      (cond
        ((or (= steps 0) (= (xhci-visits o) 0))
         (dev-refuse o 7 "xhci: a transfer ring chain exceeded its visit bound: endpoint service stops there")
         (setq go-on 0))
        (t
         (let ((dq (aref (xhci-ep-dq o) k))
               (dcs (aref (xhci-ep-dcs o) k)))
           (declare (type u64 dq) (type u32 dcs))
           (if (not (ep-check-buf o dq 16))
               (setq go-on 0)
               (let ((d3 (rd32 o (+ dq 12))))
                 (declare (type u32 d3))
                 (if (or (/= (xhci-fault o) 0) (/= (xhci-field trb-dw3 xfer c d3) dcs))
                     (setq go-on 0)
                     (let ((ttype (xhci-field trb-dw3 xfer ttype d3))
                           (ch (xhci-field trb-dw3 xfer ch d3))
                           (ioc (xhci-field trb-dw3 xfer ioc d3)))
                       (declare (type u32 ttype ch ioc))
                       (setq steps (1- steps))
                       (setf (xhci-visits o) (1- (xhci-visits o)))
                       (cond
                         ((= ttype +trb-link+)
                          (setf (aref (xhci-ep-dq o) k) (logand (rd64 o dq) #xFFFFFFFFFFFFFFF0))
                          (when (= (xhci-field trb-dw3 xfer tc d3) 1)
                            (setf (aref (xhci-ep-dcs o) k) (logxor dcs 1))))
                         ((= ttype +trb-event-data+)
                          (let ((ed-ptr (rd64 o dq)))
                            (declare (type u64 ed-ptr))
                            (ep-advance-trb o k)
                            (when (and (= (xhci-fault o) 0) (= ioc 1) (= ed-ev-sent 0))
                              (post-xfer-event o ed-ptr +cc-short-packet+ (aref (xhci-ep-td-bytes o) k) slot dci 1)
                              (setq ed-ev-sent 1)))
                          (when (= ch 0) (setq go-on 0)))
                         (t
                          (let ((tlen (xhci-field trb-dw2 xfer len (rd32 o (+ dq 8)))))
                            (declare (type u32 tlen))
                            (setq total-rem (+ total-rem tlen))
                            (ep-advance-trb o k)
                            (when (and (= (xhci-fault o) 0) (= ioc 1) (= ch 0))
                              (post-xfer-event o dq +cc-short-packet+
                                               (if (= short-ev-want 1) short-rem total-rem)
                                               slot dci 0))
                            (when (= ch 0) (setq go-on 0)))))))))))))
    (setf (aref (xhci-ep-td-bytes o) k) 0))
  nil)

(defun service-ep0-trb (o slot p k dq d2 d3 ttype)
  "execute one TRB on Control EP0 (DCI 1) ([XHCI] 4.11.2.2, 6.4.1.2) -> 1 continue ring, 0 stop ring"
  (declare (type xhci o) (type u32 slot p k d2 d3 ttype) (type u64 dq))
  (let* ((si (1- slot))
         (d (port-dev o p))
         (len (xhci-field trb-dw2 xfer len d2))
         (isp (xhci-field trb-dw3 xfer isp d3))
         (ch (xhci-field trb-dw3 xfer ch d3))
         (ioc (xhci-field trb-dw3 xfer ioc d3))
         (idt (xhci-field trb-dw3 xfer idt d3))
         (dir-in (xhci-field trb-dw3 xfer dir d3)))
    (declare (type u32 si len isp ch ioc idt dir-in))
    (cond
      ;; Setup Stage TRB ([XHCI] 6.4.1.2.1): IDT must be 1, length must be 8
      ((= ttype +trb-setup+)
       (if (or (= idt 0) (/= len 8))
           (progn (ep-halt o slot 1) (post-xfer-event o dq +cc-trb+ 0 slot 1 0) 0)
           (let ((lo (rd32 o dq)) (hi (rd32 o (+ dq 4))))
             (declare (type u32 lo hi))
             (when (/= (xhci-fault o) 0) (return-from service-ep0-trb 0))
             (usb-dev-setup o d lo hi)
             (setf (aref (xhci-ep0-data-dir o) si) 0
                   (aref (xhci-ep-td-bytes o) k) 0)
             (ep-advance-trb o k)
             (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot 1 0))
             1)))
      ;; Data Stage TRB ([XHCI] 6.4.1.2.2) or chained Normal continuation
      ((or (= ttype +trb-data+) (and (= ttype +trb-normal+) (/= (aref (xhci-ep0-data-dir o) si) 0)))
       (let ((is-in (if (= ttype +trb-data+) dir-in (if (= (aref (xhci-ep0-data-dir o) si) 1) 1 0))))
         (declare (type u32 is-in))
         (cond
           ((or (> len +xhci-max-trb-len+) (and (= idt 1) (or (= is-in 1) (> len 8))))
            (ep-halt o slot 1) (post-xfer-event o dq +cc-trb+ 0 slot 1 0) 0)
           ((= (usb-dev-stall d) 1)
            (ep-halt o slot 1) (post-xfer-event o dq +cc-stall+ len slot 1 0) 0)
           (t
            (let ((buf (if (= idt 1) dq (rd64 o dq))))
              (declare (type u64 buf))
              (when (or (/= (xhci-fault o) 0) (not (ep-check-buf o buf len)))
                (return-from service-ep0-trb 0))
              (if (= is-in 1)
                  ;; EP0 IN Data Stage
                  (let* ((left (usb-dev-ep0-left d))
                         (got (min len left))
                         (rem (- len got)))
                    (declare (type u32 left got rem))
                    (dotimes (j got) (wr8 o (+ buf j) (usb-dev-ep0-take d)))
                    (setf (aref (xhci-ep-td-bytes o) k) (+ (aref (xhci-ep-td-bytes o) k) got))
                    (ep-advance-trb o k)
                    (cond
                      ((> rem 0)
                       (setf (aref (xhci-ep0-data-dir o) si) 0)
                       (if (= ch 1)
                           (ep-skip-chained-td o slot 1 k dq rem (logior isp ioc))
                           (progn
                             (when (or (= isp 1) (= ioc 1))
                               (post-xfer-event o dq +cc-short-packet+ rem slot 1 0))
                             (setf (aref (xhci-ep-td-bytes o) k) 0))))
                      (t
                       (setf (aref (xhci-ep0-data-dir o) si) (if (= ch 1) 1 0))
                       (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot 1 0))
                       (when (= ch 0) (setf (aref (xhci-ep-td-bytes o) k) 0))))
                    1)
                  ;; EP0 OUT Data Stage
                  (progn
                    (usb-dev-ep0-out o d buf len)
                    (if (= (usb-dev-stall d) 1)
                        (progn (ep-halt o slot 1) (post-xfer-event o dq +cc-stall+ len slot 1 0) 0)
                        (progn
                          (setf (aref (xhci-ep-td-bytes o) k) (+ (aref (xhci-ep-td-bytes o) k) len)
                                (aref (xhci-ep0-data-dir o) si) (if (= ch 1) 2 0))
                          (ep-advance-trb o k)
                          (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot 1 0))
                          (when (= ch 0) (setf (aref (xhci-ep-td-bytes o) k) 0))
                          1)))))))))
      ;; Status Stage TRB ([XHCI] 6.4.1.2.3)
      ((= ttype +trb-status+)
       (if (= (usb-dev-stall d) 1)
           (progn (ep-halt o slot 1) (post-xfer-event o dq +cc-stall+ 0 slot 1 0) 0)
           (progn
             (usb-dev-ep0-done d)
             (setf (aref (xhci-ep0-data-dir o) si) 0
                   (aref (xhci-ep-td-bytes o) k) 0)
             (ep-advance-trb o k)
             (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot 1 0))
             1)))
      ;; Any other TRB type on EP0 -> TRB Error
      (t
       (ep-halt o slot 1)
       (post-xfer-event o dq +cc-trb+ 0 slot 1 0)
       0))))

(defun service-data-trb (o slot dci p k dq d2 d3 ttype)
  "execute one Normal TRB on a Bulk or Interrupt endpoint (DCI 2..31) -> 1 continue ring, 0 stop/sleep"
  (declare (type xhci o) (type u32 slot dci p k d2 d3 ttype) (type u64 dq))
  (if (/= ttype +trb-normal+)
      (progn (ep-halt o slot dci) (post-xfer-event o dq +cc-trb+ 0 slot dci 0) 0)
      (let* ((si (1- slot))
             (d (port-dev o p))
             (len (xhci-field trb-dw2 xfer len d2))
             (isp (xhci-field trb-dw3 xfer isp d3))
             (ch (xhci-field trb-dw3 xfer ch d3))
             (ioc (xhci-field trb-dw3 xfer ioc d3))
             (idt (xhci-field trb-dw3 xfer idt d3))
             (ep-num (ash dci -1))
             (dir-in (logand dci 1)))
        (declare (type u32 si len isp ch ioc idt ep-num dir-in))
        (cond
          ((or (> len +xhci-max-trb-len+) (and (= idt 1) (or (= dir-in 1) (> len 8))))
           (ep-halt o slot dci) (post-xfer-event o dq +cc-trb+ 0 slot dci 0) 0)
          (t
           (let ((buf (if (= idt 1) dq (rd64 o dq))))
             (declare (type u64 buf))
             (when (or (/= (xhci-fault o) 0) (not (ep-check-buf o buf len)))
               (return-from service-data-trb 0))
             (if (usb-dev-halted-p d ep-num dir-in)
                 (progn (ep-halt o slot dci) (post-xfer-event o dq +cc-stall+ len slot dci 0) 0)
                 (if (= dir-in 1)
                     ;; Bulk / Interrupt IN (one call per TRB; +USB-END+ marks packet end at exact TRB boundary)
                     (let ((r (usb-dev-call-in o d ep-num buf len)))
                       (declare (type u32 r))
                       (cond
                         ((= r +usb-nak+)
                          ;; Endpoint sleeps until XHCI-WAKE or a new doorbell
                          (setf (aref (xhci-ep-sleeping o) si)
                                (logior (aref (xhci-ep-sleeping o) si) (ash 1 dci)))
                          0)
                         ((= r +usb-stall+)
                          (ep-halt o slot dci)
                          (post-xfer-event o dq +cc-stall+ len slot dci 0)
                          0)
                         (t
                          (let* ((end-p (logtest r +usb-end+))
                                 (got (min (logand r (lognot +usb-end+)) len))
                                 (rem (- len got)))
                            (declare (type u32 got rem))
                            (setf (aref (xhci-ep-td-bytes o) k) (+ (aref (xhci-ep-td-bytes o) k) got))
                            (ep-advance-trb o k)
                            (cond
                              ((or (> rem 0) (and end-p (= ch 1)))
                               (if (= ch 1)
                                   (ep-skip-chained-td o slot dci k dq rem (logior isp ioc))
                                   (progn
                                     (when (or (= isp 1) (= ioc 1))
                                       (post-xfer-event o dq +cc-short-packet+ rem slot dci 0))
                                     (setf (aref (xhci-ep-td-bytes o) k) 0))))
                              (t
                               (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot dci 0))
                               (when (= ch 0) (setf (aref (xhci-ep-td-bytes o) k) 0))))
                            1))))
                     ;; Bulk / Interrupt OUT (one call per TRB, including 0-byte ZLP TRBs)
                     (let ((r (usb-dev-call-out o d ep-num buf len)))
                       (declare (type u32 r))
                       (cond
                         ((= r 0)
                          (setf (aref (xhci-ep-sleeping o) si)
                                (logior (aref (xhci-ep-sleeping o) si) (ash 1 dci)))
                          0)
                         ((= r +usb-stall+)
                          (ep-halt o slot dci)
                          (post-xfer-event o dq +cc-stall+ len slot dci 0)
                          0)
                         (t
                          (setf (aref (xhci-ep-td-bytes o) k) (+ (aref (xhci-ep-td-bytes o) k) len))
                          (ep-advance-trb o k)
                          (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot dci 0))
                          (when (= ch 0) (setf (aref (xhci-ep-td-bytes o) k) 0))
                          1)))))))))))

(defun service-endpoint (o slot dci)
  "service Transfer Ring of (SLOT, DCI) from its dequeue pointer ([XHCI] 4.9.2, 4.10)"
  (declare (type xhci o) (type u32 slot dci))
  (when (or (not (slot-on-p o slot)) (< dci 1) (> dci 31))
    (return-from service-endpoint nil))
  (let* ((si (1- slot))
         (k (ep-index slot dci))
         (port (aref (xhci-slot-port o) si)))
    (declare (type u32 si k port))
    (when (/= (aref (xhci-ep-state o) k) +ep-running+)
      (return-from service-endpoint nil))
    ;; Device detached mid-transfer: fail any pending TRB with USB Transaction Error and halt endpoint
    (when (or (< port 1) (> port (xhci-ports o)) (> port +xhci-max-ports+)
              (= (usb-dev-kind (port-dev o (1- port))) 0))
      (let ((dq (aref (xhci-ep-dq o) k)))
        (declare (type u64 dq))
        (when (ep-check-buf o dq 16)
          (let ((d2 (rd32 o (+ dq 8)))
                (d3 (rd32 o (+ dq 12))))
            (declare (type u32 d2 d3))
            (when (and (= (xhci-fault o) 0) (= (xhci-field trb-dw3 xfer c d3) (aref (xhci-ep-dcs o) k)))
              (if (event-ring-ensure-space o 1)
                  (progn
                    (ep-halt o slot dci)
                    (post-xfer-event o dq +cc-transaction+ (xhci-field trb-dw2 xfer len d2) slot dci 0))
                  (setf (aref (xhci-ep-marked o) si) (logior (aref (xhci-ep-marked o) si) (ash 1 dci))))))))
      (return-from service-endpoint nil))
    (let ((p (1- port)) (go-on 1) (ep-steps +xhci-ep-visits+) (progress 0))
      (declare (type u32 p go-on ep-steps progress))
      (loop while (and (= go-on 1) (= (xhci-fault o) 0) (= (aref (xhci-ep-state o) k) +ep-running+)) do
        (cond
          ((or (= ep-steps 0) (= (xhci-visits o) 0))
           (if (> progress 0)
               ;; Real TRBs ran; carry the remaining ready TRBs to the next microframe without a new doorbell
               (setf (aref (xhci-ep-marked o) si) (logior (aref (xhci-ep-marked o) si) (ash 1 dci)))
               (dev-refuse o 8 "xhci: a transfer ring still has TRBs after its visit bound: its service stops there"))
           (setq go-on 0))
          (t
           (let ((dq (aref (xhci-ep-dq o) k))
                 (dcs (aref (xhci-ep-dcs o) k)))
             (declare (type u64 dq) (type u32 dcs))
             (if (not (ep-check-buf o dq 16))
                 (setq go-on 0)
                 (let ((d2 (rd32 o (+ dq 8)))
                       (d3 (rd32 o (+ dq 12))))
                   (declare (type u32 d2 d3))
                   (if (or (/= (xhci-fault o) 0) (/= (xhci-field trb-dw3 xfer c d3) dcs))
                       (setq go-on 0)
                       (let ((ttype (xhci-field trb-dw3 xfer ttype d3))
                             (ioc (xhci-field trb-dw3 xfer ioc d3))
                             (ch (xhci-field trb-dw3 xfer ch d3)))
                         (declare (type u32 ttype ioc ch))
                         ;; [XHCI] 4.9.4: pause transfer ring if primary Event Ring cannot take this TRB's event(s)
                         (let ((need (cond ((and (= ttype +trb-link+) (= ioc 0)) 0)
                                           ((and (/= ttype +trb-link+) (= ch 1)) 2)
                                           (t 1))))
                           (declare (type u32 need))
                           (if (and (> need 0) (not (event-ring-ensure-space o need)))
                               (progn
                                 (setf (aref (xhci-ep-marked o) si) (logior (aref (xhci-ep-marked o) si) (ash 1 dci)))
                                 (setq go-on 0))
                               (progn
                                 (setq ep-steps (1- ep-steps))
                                 (setf (xhci-visits o) (1- (xhci-visits o)))
                                 (when (/= ttype +trb-link+) (setq progress (1+ progress)))
                                 (cond
                                   ;; Link TRB ([XHCI] 6.4.4.1)
                                   ((= ttype +trb-link+)
                                    (let ((next (logand (rd64 o dq) #xFFFFFFFFFFFFFFF0)))
                                      (declare (type u64 next))
                                      (when (= (xhci-fault o) 0)
                                        (setf (aref (xhci-ep-dq o) k) next)
                                        (when (= (xhci-field trb-dw3 xfer tc d3) 1)
                                          (setf (aref (xhci-ep-dcs o) k) (logxor dcs 1)))
                                        (when (= ioc 1)
                                          (post-xfer-event o dq +cc-success+ 0 slot dci 0)))))
                                   ;; Transfer Ring No Op TRB ([XHCI] 6.4.1.4)
                                   ((= ttype +trb-noop-xfer+)
                                    (ep-advance-trb o k)
                                    (when (= ioc 1) (post-xfer-event o dq +cc-success+ 0 slot dci 0)))
                                   ;; Event Data TRB ([XHCI] 6.4.4.2)
                                   ((= ttype +trb-event-data+)
                                    (let ((ed-ptr (rd64 o dq)))
                                      (declare (type u64 ed-ptr))
                                      (ep-advance-trb o k)
                                      (when (and (= (xhci-fault o) 0) (= ioc 1))
                                        (post-xfer-event o ed-ptr +cc-success+
                                                         (aref (xhci-ep-td-bytes o) k) slot dci 1))
                                      (when (= ch 0) (setf (aref (xhci-ep-td-bytes o) k) 0))))
                                   ;; Control EP0 vs Bulk/Interrupt EP
                                   ((= dci 1)
                                    (setq go-on (service-ep0-trb o slot p k dq d2 d3 ttype)))
                                   (t
                                    (setq go-on (service-data-trb o slot dci p k dq d2 d3 ttype)))))))))))))))
      ;; Write updated dequeue pointer & cycle state back to Output EP Context
      (when (= (xhci-fault o) 0) (ep-ctx-writeback o slot dci))))
  nil)

(defun xhci-wake-pending-p (o)
  "T when any root-hub port has an unseen XHCI-WAKE counter increment"
  (declare (type xhci o))
  (let ((pg (xhci-port-wake-gen o))
        (ps (xhci-port-wake-seen o)))
    (dotimes (p +xhci-max-ports+)
      (when (/= (atomic-aref pg p) (aref ps p))
        (return-from xhci-wake-pending-p t))))
  nil)

(defun drain-wakes (o)
  "promote unseen XHCI-WAKE counter increments into EP-MARKED for matching running endpoints
   (called only at microframe boundary). Reads device-owned counters via ATOMIC-AREF and writes
   only controller-owned SEEN copies."
  (declare (type xhci o))
  (let ((wg (xhci-wake-gen o))
        (ws (xhci-wake-seen o))
        (pg (xhci-port-wake-gen o))
        (ps (xhci-port-wake-seen o)))
    (dotimes (p +xhci-max-ports+)
      (let ((pnow (atomic-aref pg p)))
        (declare (type u32 pnow))
        (when (/= pnow (aref ps p))
          (setf (aref ps p) pnow)
          (let ((port (1+ p)) (w 0))
            (declare (type u32 port w))
            (loop for dci from 1 to 31 do
              (let* ((idx (logior (ash p 5) dci))
                     (now (atomic-aref wg idx)))
                (declare (type u32 idx now))
                (when (/= now (aref ws idx))
                  (setf (aref ws idx) now
                        w (logior w (ash 1 dci))))))
            (unless (= w 0)
              (dotimes (si +xhci-slots+)
                (when (and (logbitp si (xhci-slots o)) (= (aref (xhci-slot-port o) si) port))
                  (let ((slot (1+ si)))
                    (declare (type u32 slot))
                    (loop for dci from 1 to 31 do
                      (when (and (logbitp dci w)
                                 (= (aref (xhci-ep-state o) (ep-index slot dci)) +ep-running+))
                        (setf (aref (xhci-ep-sleeping o) si)
                              (logand (aref (xhci-ep-sleeping o) si) (lognot (ash 1 dci)))
                              (aref (xhci-ep-marked o) si)
                              (logior (aref (xhci-ep-marked o) si) (ash 1 dci))))))))))))))
  nil)

(defun service-endpoints (o)
  "run all marked endpoints at the microframe boundary"
  (declare (type xhci o))
  (drain-wakes o)
  (setf (xhci-visits o) +xhci-command-visits+)
  (dotimes (si +xhci-slots+)
    (when (= (xhci-fault o) 0)
      (let ((m (aref (xhci-ep-marked o) si)))
        (declare (type u32 m))
        (unless (= m 0)
          (setf (aref (xhci-ep-marked o) si) 0)
          (let ((slot (1+ si)))
            (declare (type u32 slot))
            (loop for dci from 1 to 31 do
              (when (and (logbitp dci m) (= (xhci-fault o) 0))
                (service-endpoint o slot dci))))))))
  nil)

;;; ---- the registers ----------------------------------------------------------------------------

(defun halt (o)
  "HCHalted, the command ring stopped"
  (declare (type xhci o))
  (dev-set-bits o +r-sts+ +s-hch+)
  (setf (xhci-crr o) 0)
  nil)

(defun system-error (o)
  "an access outside the memory, noted, now signalled ([XHCI] 5.4.2): HSE, RS clear, halted"
  (declare (type xhci o))
  (setf (xhci-fault o) 2)
  (dev-set-bits o +r-sts+ +s-hse+)
  (dev-clear-bits o +r-cmd+ 1)
  (halt o)
  (irq-update o))

(defun command-write (o v was)
  "USBCMD written over WAS ([XHCI] 5.4.1)"
  (declare (type xhci o) (type u32 v was))
  (if (logbitp 1 v)
      (xhci-reset o)
      (progn
        (setf (xhci-r o +r-cmd+) (logand v +c-writable+))
        (when (logbitp 8 v) (dev-clear-bits o +r-sts+ +s-sre+))       ; CSS
        (when (logbitp 9 v) (dev-set-bits o +r-sts+ +s-sre+))         ; CRS: nothing saved
        (cond ((and (logbitp 0 v) (not (logbitp 0 was)) (= (xhci-fault o) 0))
               (dev-clear-bits o +r-sts+ +s-hch+)
               (setf (xhci-frame-left o) +xhci-uframe-ticks+))
              ((not (logbitp 0 v)) (halt o)))))
  (irq-update o))

(defun crcr-write-hi (o)
  "CRCR's high word written: CS or CA stop the running ring; a ring not running takes RCS and the pointer
   ([XHCI] 5.4.5)"
  (declare (type xhci o))
  (let ((lo (xhci-r o +r-crcr+)))
    (declare (type u32 lo))
    (cond ((= (xhci-crr o) 1)
           (unless (= (logand lo 6) 0)
             (setf (xhci-crr o) 0)
             (let ((a (xhci-cmd-dq o)))
               (declare (type u64 a))
               (post-event o (wrap 32 a) (wrap 32 (ash a -32))
                           (command-word trb-dw2 ev (cc +cc-ring-stopped+))
                           (command-word trb-dw3 ev-cmd)))))
          (t (setf (xhci-cmd-dq o) (logand (reg64 o +r-crcr+) #xFFFFFFFFFFFFFFC0) (xhci-rcs o) (logand lo 1))))
    (setf (xhci-r o +r-crcr+) 0 (xhci-r o +r-crcr-hi+) 0))
  nil)

(defun doorbell0-write (o written)
  "Host Controller Doorbell 0 written ([XHCI] 5.6): target 0 while running starts the command ring"
  (declare (type xhci o) (type u32 written))
  (when (and (= (xhci-field trb-aux db target written) 0) (xhci-running-p o))
    (setf (xhci-crr o) 1)
    (ring-commands o))
  nil)

(defun slot-doorbell-write (o slot written)
  "Slot doorbell SLOT (1..32) written ([XHCI] 4.7, 5.6): ONLY marks endpoint DCI for next microframe boundary.
   Transitions Stopped -> Running if needed; never runs the transfer synchronously inside the MMIO write."
  (declare (type xhci o) (type u32 slot written))
  (let ((dci (xhci-field trb-aux db target written))
        (stream (xhci-field trb-aux db stream written)))
    (declare (type u32 dci stream))
    (when (and (xhci-running-p o) (slot-on-p o slot)
               (>= dci 1) (<= dci 31) (= stream 0))
      (let* ((si (1- slot))
             (k (ep-index slot dci))
             (est (aref (xhci-ep-state o) k)))
        (declare (type u32 si k est))
        (when (= est +ep-stopped+)
          (setf (aref (xhci-ep-state o) k) +ep-running+)
          (ep-ctx-writeback o slot dci)
          (setq est +ep-running+))
        (when (= est +ep-running+)
          (setf (aref (xhci-ep-sleeping o) si) (logand (aref (xhci-ep-sleeping o) si) (lognot (ash 1 dci)))
                (aref (xhci-ep-marked o) si) (logior (aref (xhci-ep-marked o) si) (ash 1 dci)))))))
  nil)

(defun xhci-check-fault (o)
  "signal a noted memory fault ([XHCI] 5.4.2)"
  (declare (type xhci o))
  (when (= (xhci-fault o) 1) (system-error o))
  nil)

;;; Build-time register layout declaration ([XHCI] 5.3-5.6, 7.2). Every MMIO offset is a constant in DEFDEVICE so
;;; range checks fold at build time; capability registers and PAGESIZE are answered directly by the layout and
;;; mutable registers map onto canonical DEV-REGS places. Default layout matches [QEMU] (CAPLENGTH 40h, RTSOFF
;;; 1000h, DBOFF 2000h, xcap 20h); Tegra XUSB uses (20h, 800h, C00h, 610h) ([T210TRM] 22.16.11).
(defmacro define-xhci-layout (name &key (caplength #x40) (rtsoff #x1000) (dboff #x2000) (xcap #x20) (size #x4000)
                                        read write)
  "Declare an xHCI register bank NAME with build-time CAPLENGTH, RTSOFF, DBOFF and extended-capability offset XCAP."
  (unless (and (integerp caplength) (>= caplength #x20) (= (logand caplength 3) 0))
    (error "DEFINE-XHCI-LAYOUT ~S: :caplength ~X must be a 4-byte-aligned integer >= #x20" name caplength))
  (unless (and (integerp rtsoff) (>= rtsoff (+ caplength #x4F0)) (= (logand rtsoff 31) 0))
    (error "DEFINE-XHCI-LAYOUT ~S: :rtsoff ~X must be 32-byte-aligned and past the port registers" name rtsoff))
  (unless (and (integerp dboff) (>= dboff (+ rtsoff #x40)) (= (logand dboff 3) 0))
    (error "DEFINE-XHCI-LAYOUT ~S: :dboff ~X must be 4-byte-aligned and past interrupter 0" name dboff))
  (unless (and (integerp xcap) (>= xcap 0) (= (logand xcap 3) 0))
    (error "DEFINE-XHCI-LAYOUT ~S: :xcap ~X must be 0 or 4-byte-aligned" name xcap))
  (unless (and (integerp size) (> size 0) (<= size #x4000) (= (logcount size) 1) (<= (+ dboff #x84) size))
    (error "DEFINE-XHCI-LAYOUT ~S: :size ~X must be a power of two <= #x4000 covering doorbells" name size))
  (when (> xcap 0)
    (let ((xend (+ xcap #x20)))
      (when (or (< xcap #x20)
                (and (< xcap (+ caplength #x4F0)) (> xend caplength))
                (and (< xcap (+ rtsoff #x40)) (> xend rtsoff))
                (and (< xcap (+ dboff #x84)) (> xend dboff))
                (> xend size))
        (error "DEFINE-XHCI-LAYOUT ~S: :xcap ~X..~X overlaps another register region" name xcap xend))))
  (let* ((pkg (symbol-package name))
         (o (intern "O" pkg))
         (off (intern "OFF" pkg))
         (v (intern "V" pkg))
         (old (intern "OLD" pkg))
         (written (intern "WRITTEN" pkg))
         (i (intern "I" pkg))
         (mask (intern "MASK" pkg))
         (raw-r (intern (format nil "~A-RAW-READ" (symbol-name name)) pkg))
         (raw-w (intern (format nil "~A-RAW-WRITE" (symbol-name name)) pkg))
         (pub-r (or read (intern (format nil "~A-READ" (symbol-name name)) pkg)))
         (pub-w (or write (intern (format nil "~A-WRITE" (symbol-name name)) pkg)))
         (caps-word (logior #x01000000 caplength))
         (hcc1-word (logior (ash (ash xcap -2) 16) 1))
         (op caplength)
         (rts rtsoff)
         (db dboff))
    `(progn
       (defdevice ,name :size ,size :lanes t :aligned t :state (xhci ,o :declared t)
         :rest (xhci-r ,o ,off))
       ;; Capability registers ([XHCI] 5.3)
       (defdevreg ,name caps       #x00 :access :ro :read ,caps-word)
       (defdevreg ,name hcsparams1 #x04 :access :ro :read (logior (ash (xhci-ports ,o) 24) (ash 1 8) +xhci-slots+))
       (defdevreg ,name hcsparams2 #x08 :access :ro :read #xF)
       (defdevreg ,name hcsparams3 #x0C :access :ro :read 0)
       (defdevreg ,name hccparams1 #x10 :access :ro :read ,hcc1-word)
       (defdevreg ,name dboff      #x14 :access :ro :read ,db)
       (defdevreg ,name rtsoff     #x18 :access :ro :read ,rts)
       (defdevreg ,name hccparams2 #x1C :access :ro :read 0)
       ;; Extended capabilities: Supported Protocol USB 2.0 and USB 3.0 ([XHCI] 7.2)
       ,@(when (> xcap 0)
           `((defdevreg ,name xcap-u2-hdr   ,(+ xcap #x00) :access :ro :read #x02000402)
             (defdevreg ,name xcap-u2-sig   ,(+ xcap #x04) :access :ro :read #x20425355)
             (defdevreg ,name xcap-u2-ports ,(+ xcap #x08) :access :ro
               :read (logior (ash (xhci-usb2 ,o) 8) (+ (xhci-usb3 ,o) 1)))
             (defdevreg ,name xcap-u2-slot  ,(+ xcap #x0C) :access :ro :read 0)
             (defdevreg ,name xcap-u3-hdr   ,(+ xcap #x10) :access :ro :read #x03000002)
             (defdevreg ,name xcap-u3-sig   ,(+ xcap #x14) :access :ro :read #x20425355)
             (defdevreg ,name xcap-u3-ports ,(+ xcap #x18) :access :ro :read (logior (ash (xhci-usb3 ,o) 8) 1))
             (defdevreg ,name xcap-u3-slot  ,(+ xcap #x1C) :access :ro :read 0)))
       ;; Operational registers ([XHCI] 5.4)
       (defdevreg ,name usbcmd      ,(+ op #x00) :place (xhci-r ,o +r-cmd+) :write ((command-write ,o ,v ,old)))
       (defdevreg ,name usbsts      ,(+ op #x04) :place (xhci-r ,o +r-sts+)
         :fields ((halted 0 2 :ro) (hse 2 1 :w1c) (eint 3 1 :w1c) (pcd 4 1 :w1c) (state 5 5 :ro) (sre 10 1 :w1c) (other 11 21 :ro))
         :write ((irq-update ,o)))
       (defdevreg ,name pagesize    ,(+ op #x08) :access :ro :read 1)
       (defdevreg ,name dnctrl      ,(+ op #x14) :place (xhci-r ,o +r-dnctrl+) :fields ((notify 0 16) (other 16 16 :ro)))
       (defdevreg ,name crcr-low    ,(+ op #x18) :place (xhci-r ,o +r-crcr+) :read (if (= (xhci-crr ,o) 1) 8 0))
       (defdevreg ,name crcr-high   ,(+ op #x1C) :place (xhci-r ,o +r-crcr-hi+) :read 0 :write ((crcr-write-hi ,o)))
       (defdevreg ,name dcbaap-low  ,(+ op #x30) :place (xhci-r ,o +r-dcbaap+) :fields ((low 0 6 :ro) (base 6 26)))
       (defdevreg ,name dcbaap-high ,(+ op #x34) :place (xhci-r ,o +r-dcbaap-hi+))
       (defdevreg ,name config      ,(+ op #x38) :place (xhci-r ,o +r-config+) :fields ((slots 0 8) (other 8 24 :ro)))
       ;; Port register sets ([XHCI] 5.4.8)
       (defdevreg ,name portsc (,(+ op #x400) :count ,+xhci-max-ports+ :stride 16) :access :ro
         :read (xhci-r ,o (+ +r-port+ (* ,i 16)))
         :write ((port-write ,o ,i ,written ,mask))
         :when (< ,i (xhci-ports ,o)))
       (defdevreg ,name portpmsc  (,(+ op #x404) :count ,+xhci-max-ports+ :stride 16) :access :ro :read 0 :when (< ,i (xhci-ports ,o)))
       (defdevreg ,name portli    (,(+ op #x408) :count ,+xhci-max-ports+ :stride 16) :access :ro :read 0 :when (< ,i (xhci-ports ,o)))
       (defdevreg ,name porthlpmc (,(+ op #x40C) :count ,+xhci-max-ports+ :stride 16) :access :ro :read 0 :when (< ,i (xhci-ports ,o)))
       ;; Runtime registers & interrupter 0 ([XHCI] 5.5)
       (defdevreg ,name mfindex     ,(+ rts #x00) :access :ro :place (xhci-r ,o +r-mfindex+))
       (defdevreg ,name iman        ,(+ rts #x20) :place (xhci-r ,o +r-iman+)
         :fields ((ip 0 1 :w1c) (ie 1 1) (other 2 30 :ro)) :write ((irq-update ,o)))
       (defdevreg ,name imod        ,(+ rts #x24) :place (xhci-r ,o +r-imod+) :write ((interrupter-update ,o)))
       (defdevreg ,name erstsz      ,(+ rts #x28) :place (xhci-r ,o +r-erstsz+) :fields ((size 0 16) (other 16 16 :ro)))
       (defdevreg ,name erstba-low  ,(+ rts #x30) :place (xhci-r ,o +r-erstba+) :fields ((low 0 6 :ro) (base 6 26)))
       (defdevreg ,name erstba-high ,(+ rts #x34) :place (xhci-r ,o +r-erstba-hi+) :write ((event-ring-start ,o)))
       (defdevreg ,name erdp-low    ,(+ rts #x38) :place (xhci-r ,o +r-erdp+)
         :fields ((desi 0 3) (ehb 3 1 :w1c) (pointer 4 28)) :write ((erdp-moved ,o)))
       (defdevreg ,name erdp-high   ,(+ rts #x3C) :place (xhci-r ,o +r-erdp-hi+) :write ((erdp-moved ,o)))
       ;; Doorbells ([XHCI] 5.6)
       (defdevreg ,name doorbell0 ,db :keep 0 :read 0 :write ((doorbell0-write ,o ,written)))
       (defdevreg ,name doorbells (,(+ db 4) :count ,+xhci-slots+) :keep 0 :read 0 :write ((slot-doorbell-write ,o (1+ ,i) ,written)))
       (define-device-access ,name :read ,raw-r :write ,raw-w)
       (defun ,pub-r (,o ,off)
         "the register word at byte offset OFF"
         (declare (type xhci ,o) (type u32 ,off))
         (,raw-r ,o ,off))
       (defun ,pub-w (,o ,off ,v ,mask)
         "the lanes MASK selects of V to the register word at byte offset OFF"
         (declare (type xhci ,o) (type u32 ,off ,v ,mask))
         (,raw-w ,o ,off ,v ,mask)
         (xhci-check-fault ,o)
         nil))))

(define-xhci-layout xhci-regs :caplength #x40 :rtsoff #x1000 :dboff #x2000 :xcap #x20
  :read xhci-read :write xhci-write)

;;; ---- time ----------------------------------------------------------------------------------------

(defun uframe-boundary (o)
  "a microframe's start: MFINDEX, MFINDEX Wrap Event with EWE ([XHCI] 5.5.1, 6.4.2.8), and marked transfers"
  (declare (type xhci o))
  (let ((now (logand (+ (xhci-r o +r-mfindex+) 1) #x3FFF)))
    (declare (type u32 now))
    (setf (xhci-r o +r-mfindex+) now)
    (when (and (= now 0) (logbitp 10 (xhci-r o +r-cmd+)))
      (post-event o 0 0 (command-word trb-dw2 ev (cc +cc-success+)) (command-word trb-dw3 ev-mfwrap)))
    (when (and (= (xhci-fault o) 0) (= (xhci-er-full o) 0))
      (drain-psc-pending o))
    (when (and (= (xhci-fault o) 0) (= (xhci-crr o) 1) (= (xhci-er-full o) 0))
      (ring-commands o))
    (when (= (xhci-fault o) 0) (service-endpoints o))
    (when (= (xhci-fault o) 1) (system-error o)))
  nil)

(defun xhci-advance (o ticks)
  "TICKS ticks of 250 ns pass: the microframe boundaries they cross, IMODC counting down"
  (declare (type xhci o) (type u32 ticks))
  (let ((n ticks))
    (declare (type u32 n))
    (loop while (and (xhci-running-p o) (/= n 0)) do
      (let* ((c (xhci-field trb-aux imod imodc (xhci-r o +r-imod+)))
             (step (min n (min (xhci-frame-left o) (if (= c 0) #xFFFFFFFF c)))))
        (declare (type u32 c step))
        (setq n (- n step))
        (unless (= c 0)
          (setf (xhci-r o +r-imod+) (xhci-set-field trb-aux imod imodc (- c step) (xhci-r o +r-imod+)))
          (when (= c step) (interrupter-update o)))
        (setf (xhci-frame-left o) (- (xhci-frame-left o) step))
        (when (= (xhci-frame-left o) 0)
          (setf (xhci-frame-left o) +xhci-uframe-ticks+)
          (uframe-boundary o)))))
  nil)

(defun xhci-to-event (o)
  "the ticks to the next microframe boundary (125 us = 500 ticks) or to the end of interrupt moderation with
   an event pending, or +XHCI-NEVER+ when the controller is halted. Checks pending wakes via the monotonic
   per-port wake counters."
  (declare (type xhci o))
  (let ((c (xhci-field trb-aux imod imodc (xhci-r o +r-imod+))))
    (declare (type u32 c))
    (cond ((not (xhci-running-p o)) +xhci-never+)
          ((and (= (xhci-pending o) 1) (/= c 0)) (min c (xhci-frame-left o)))
          ((xhci-wake-pending-p o) (xhci-frame-left o))
          (t (xhci-frame-left o)))))
