;;;; deuna.lisp - DEC DEUNA / DELUA UNIBUS Ethernet controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-DEUNA] (EK-DEUNA-UG), [DEC-DELUA] (EK-DELUA-UG), and [SIMH]
;;;; (PDP11/pdp11_xu.c):
;;;;   - 8-byte UNIBUS register window: PCSR0 (+00), PCSR1 (+02), PCSR2 (+04), PCSR3 (+06).
;;;;   - Port commands (PCSR0[3:0]): NOOP (0), GETPCBB (1), GETCMD (2), SELFTEST (3),
;;;;     START (4), BOOT (5), PDMD (8), HALT (14), STOP (15).
;;;;   - PCB functions: RDPA (2), WTPA (4), RDMAL (5), WTMAL (6), RDRING (7),
;;;;     WTRING (8), RDCTR (9), RDCLRCTR (10), RDMODE (11), WTMODE (12).
;;;;   - 4-word TX/RX descriptor rings, multicast table (up to 10 MACs), loopback, stats.

(in-package :dev.net.deuna)

(defconstant +xu-max-pkt+ 2048)
(defconstant +xu-max-mcast+ 10)

;; PCSR0 bits ([DEC-DEUNA])
(defconstant +p0-inte+ #x0040)           ; Interrupt enable
(defconstant +p0-intr+ #x0080)           ; Interrupt summary
(defconstant +p0-rxi+  #x0100)           ; Receive interrupt (W1C)
(defconstant +p0-txi+  #x0200)           ; Transmit interrupt (W1C)
(defconstant +p0-dni+  #x0400)           ; Done interrupt (W1C)
(defconstant +p0-rci+  #x0800)           ; Ready state change intr (W1C)
(defconstant +p0-pcei+ #x4000)           ; Port command error intr (W1C)
(defconstant +p0-seri+ #x8000)           ; Status error intr (W1C)

;; PCSR0 port commands (bits 3:0)
(defconstant +pcmd-noop+     #x0)
(defconstant +pcmd-getpcbb+  #x1)
(defconstant +pcmd-getcmd+   #x2)
(defconstant +pcmd-selftest+ #x3)
(defconstant +pcmd-start+    #x4)
(defconstant +pcmd-pdmd+     #x8)
(defconstant +pcmd-halt+     #xE)
(defconstant +pcmd-stop+     #xF)

;; PCSR1 states
(defconstant +st-reset+ 0)
(defconstant +st-ready+ 2)
(defconstant +st-run+   3)
(defconstant +st-uhalt+ 5)

;; PCB function codes
(defconstant +fc-noop+     0)
(defconstant +fc-rdpa+     2)
(defconstant +fc-wtpa+     4)
(defconstant +fc-rdmal+    5)
(defconstant +fc-wtmal+    6)
(defconstant +fc-rdring+   7)
(defconstant +fc-wtring+   8)
(defconstant +fc-rdctr+    9)
(defconstant +fc-rdclrctr+ 10)
(defconstant +fc-rdmode+   11)
(defconstant +fc-wtmode+   12)

;; Mode register bits
(defconstant +mode-prom+ #x8000)
(defconstant +mode-loop+ #x0004)
(defconstant +mode-allm+ #x0800)

(defstruct (deuna (:include dev))
  (delua 1 :type u32)                    ; 1=DELUA, 0=DEUNA
  (pcsr0 0 :type u16)
  (pcsr1 #x0012 :type u16)               ; ID=1 (DELUA), STATE=READY
  (pcsr2 0 :type u16)
  (pcsr3 0 :type u16)
  (pcbb 0 :type u32)
  (state +st-ready+ :type u32)
  (mode 0 :type u16)
  ;; TX & RX rings
  (tdrb 0 :type u32)
  (tdre-len 4 :type u32)
  (tdr-len 0 :type u32)
  (tdr-idx 0 :type u32)
  (rdrb 0 :type u32)
  (rdre-len 4 :type u32)
  (rdr-len 0 :type u32)
  (rdr-idx 0 :type u32)
  ;; Station MAC & multicast filter table (10 * 6 = 60 bytes)
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (mcast (make-array 60 :element-type 'u8 :initial-element 0) :type (simple-array u8 (60)))
  (mcast-cnt 0 :type u32)
  ;; TX buffer & stats counters
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64)
  (tx-bytes 0 :type u64)
  (rx-bytes 0 :type u64))

;;; ---- DMA & TX Hooks -------------------------------------------------------------------------

(declaim (notinline deuna-dma-read8 deuna-dma-write8))

(defun deuna-dma-read8 (u pa)
  (declare (type deuna u) (type u64 pa) (ignore u))
  (dev-dma-read8 pa))

(defun deuna-dma-write8 (u pa v)
  (declare (type deuna u) (type u64 pa) (type u32 v) (ignore u))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(define-net-card deuna
  :tx (aref (deuna-tx-buf c) i)
  :rx (deuna-receive 2048)
  :mac deuna-set-mac
  :link nil
  :tx-queue 32)

(defun xu-rd16 (u pa)
  (declare (type deuna u) (type u64 pa))
  (logior (deuna-dma-read8 u pa) (ash (deuna-dma-read8 u (1+ pa)) 8)))

(defun xu-wr16 (u pa v)
  (declare (type deuna u) (type u64 pa) (type u32 v))
  (deuna-dma-write8 u pa (logand v #xFF))
  (deuna-dma-write8 u (1+ pa) (ldb (byte 8 8) v))
  nil)

(defun deuna-set-delua (u en)
  (declare (type deuna u) (type u32 en))
  (setf (deuna-delua u) (if (/= en 0) 1 0))
  nil)

(defun deuna-set-mac (u b0 b1 b2 b3 b4 b5)
  (declare (type deuna u) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (deuna-mac u)))
    (declare (type (simple-array u8 (6)) m))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)))
  nil)

(defun xu-update-irq (u)
  (declare (type deuna u))
  (let* ((p0 (deuna-pcsr0 u))
         (any (/= (logand p0 #xFF00) 0))
         (np0 (if any (logior p0 +p0-intr+) (logand p0 (lognot +p0-intr+)))))
    (declare (type u32 p0 np0))
    (setf (deuna-pcsr0 u) (logand np0 #xFFFF)
          (dev-irq u) (if (and any (logbitp 6 np0)) 1 0)))
  nil)

(defun deuna-irq-p (u)
  (declare (type deuna u))
  (if (/= (dev-irq u) 0) 1 0))

;;; ---- Receive & Multicast Filtering ----------------------------------------------------------

(defun xu-match-p (u buf)
  (declare (type deuna u) (type (simple-array u8 (2048)) buf))
  (when (/= (logand (deuna-mode u) +mode-prom+) 0) (return-from xu-match-p 1))
  (let ((bcast (and (= (aref buf 0) #xFF) (= (aref buf 1) #xFF) (= (aref buf 2) #xFF)
                    (= (aref buf 3) #xFF) (= (aref buf 4) #xFF) (= (aref buf 5) #xFF)))
        (mcast (logbitp 0 (aref buf 0))))
    (when bcast (return-from xu-match-p 1))
    (when (and mcast (/= (logand (deuna-mode u) +mode-allm+) 0)) (return-from xu-match-p 1))
    (let ((m (deuna-mac u)))
      (declare (type (simple-array u8 (6)) m))
      (when (and (= (aref buf 0) (aref m 0)) (= (aref buf 1) (aref m 1))
                 (= (aref buf 2) (aref m 2)) (= (aref buf 3) (aref m 3))
                 (= (aref buf 4) (aref m 4)) (= (aref buf 5) (aref m 5)))
        (return-from xu-match-p 1)))
    (let ((mc (deuna-mcast u)) (cnt (deuna-mcast-cnt u)))
      (declare (type (simple-array u8 (60)) mc) (type u32 cnt))
      (dotimes (k cnt)
        (let ((o (* k 6)))
          (declare (type u32 o))
          (when (and (= (aref buf 0) (aref mc o)) (= (aref buf 1) (aref mc (1+ o)))
                     (= (aref buf 2) (aref mc (+ o 2))) (= (aref buf 3) (aref mc (+ o 3)))
                     (= (aref buf 4) (aref mc (+ o 4))) (= (aref buf 5) (aref mc (+ o 5))))
            (return-from xu-match-p 1))))))
  0)

(defun deuna-receive (u buf len)
  "Deliver incoming Ethernet frame BUF[0..LEN) into DEUNA RX ring -> 1 taken/dropped, 0 busy."
  (declare (type deuna u) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (< len 6) (> len +xu-max-pkt+))
    (return-from deuna-receive 1))
  (when (or (/= (deuna-state u) +st-run+) (= (deuna-rdr-len u) 0))
    (return-from deuna-receive 0))
  (when (= (xu-match-p u buf) 0) (return-from deuna-receive 1))
  (let* ((idx (deuna-rdr-idx u))
         (stride (* (max (deuna-rdre-len u) 4) 2))
         (dpa (+ (deuna-rdrb u) (* idx stride)))
         (slen (xu-rd16 u dpa))
         (segb-lo (xu-rd16 u (+ dpa 2)))
         (flags (xu-rd16 u (+ dpa 4))))
    (declare (type u32 idx stride slen segb-lo flags) (type u64 dpa))
    (unless (logbitp 15 flags) (return-from deuna-receive 0)) ; OWN=0
    (let* ((bpa (logior (ash (logand flags 3) 16) segb-lo))
           (pkt-len (max len 60))
           (copy (min pkt-len slen)))
      (declare (type u64 bpa) (type u32 pkt-len copy))
      (dotimes (i copy)
        (deuna-dma-write8 u (+ bpa i) (if (< i len) (aref buf i) 0)))
      ;; Clear OWN(15), set STP(9) | ENP(8), write received length (+4 FCS) in word 3
      (xu-wr16 u (+ dpa 4) (logior (logand flags #x7FFF) #x0300))
      (xu-wr16 u (+ dpa 6) (logand (+ pkt-len 4) #x0FFF))
      (setf (deuna-rdr-idx u) (if (< (1+ idx) (deuna-rdr-len u)) (1+ idx) 0)
            (deuna-rx-frames u) (+ (deuna-rx-frames u) 1)
            (deuna-rx-bytes u) (+ (deuna-rx-bytes u) pkt-len)
            (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-rxi+))
      (xu-update-irq u)
      1)))

;;; ---- Transmit Ring Polling ------------------------------------------------------------------

(defun xu-poll-tx (u)
  (declare (type deuna u))
  (when (or (/= (deuna-state u) +st-run+) (= (deuna-tdr-len u) 0))
    (return-from xu-poll-tx nil))
  (let ((stride (* (max (deuna-tdre-len u) 4) 2))
        (tbuf (deuna-tx-buf u))
        (tlen 0)
        (budget (deuna-tdr-len u)))
    (declare (type u32 stride tlen budget) (type (simple-array u8 (2048)) tbuf))
    (dotimes (step budget)
      (let* ((idx (deuna-tdr-idx u))
             (dpa (+ (deuna-tdrb u) (* idx stride)))
             (slen (xu-rd16 u dpa))
             (segb-lo (xu-rd16 u (+ dpa 2)))
             (flags (xu-rd16 u (+ dpa 4))))
        (declare (type u32 idx slen segb-lo flags) (type u64 dpa))
        (unless (logbitp 15 flags) (return))
        (when (logbitp 9 flags) (setq tlen 0)) ; STP
        (let ((bpa (logior (ash (logand flags 3) 16) segb-lo)))
          (declare (type u64 bpa))
          (dotimes (i slen)
            (when (< tlen +xu-max-pkt+)
              (setf (aref tbuf tlen) (deuna-dma-read8 u (+ bpa i))
                    tlen (1+ tlen)))))
        ;; Clear OWN(15), clear error word
        (xu-wr16 u (+ dpa 4) (logand flags #x7FFF))
        (xu-wr16 u (+ dpa 6) 0)
        (setf (deuna-tdr-idx u) (if (< (1+ idx) (deuna-tdr-len u)) (1+ idx) 0))
        (when (logbitp 8 flags)          ; ENP
          (when (> tlen 0)
            (setf (deuna-tx-frames u) (+ (deuna-tx-frames u) 1)
                  (deuna-tx-bytes u) (+ (deuna-tx-bytes u) tlen))
            (deuna-tx-hook u tlen)
            (when (/= (logand (deuna-mode u) +mode-loop+) 0)
              (deuna-receive u tbuf tlen)))
          (setq tlen 0)
          (setf (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-txi+))
          (xu-update-irq u)))))
  nil)

;;; ---- PCB Command Execution ([DEC-DEUNA]) ----------------------------------------------------

(defun xu-exec-pcb (u)
  (declare (type deuna u))
  (let* ((pa (deuna-pcbb u))
         (w0 (xu-rd16 u pa))
         (w1 (xu-rd16 u (+ pa 2)))
         (w2 (xu-rd16 u (+ pa 4)))
         (w3 (xu-rd16 u (+ pa 6)))
         (fc (logand w0 #xFF)))
    (declare (type u64 pa) (type u32 w0 w1 w2 w3 fc))
    (cond
      ((= fc +fc-noop+) nil)
      ((= fc +fc-rdpa+)
       (let ((m (deuna-mac u)))
         (declare (type (simple-array u8 (6)) m))
         (xu-wr16 u (+ pa 2) (logior (aref m 0) (ash (aref m 1) 8)))
         (xu-wr16 u (+ pa 4) (logior (aref m 2) (ash (aref m 3) 8)))
         (xu-wr16 u (+ pa 6) (logior (aref m 4) (ash (aref m 5) 8)))))
      ((= fc +fc-wtpa+)
       (deuna-set-mac u (logand w1 #xFF) (ldb (byte 8 8) w1)
                        (logand w2 #xFF) (ldb (byte 8 8) w2)
                        (logand w3 #xFF) (ldb (byte 8 8) w3)))
      ((= fc +fc-wtmal+)
       (let ((udba (logior (ash (logand w2 #x3) 16) w1))
             (cnt (min (ldb (byte 8 8) w2) +xu-max-mcast+))
             (mc (deuna-mcast u)))
         (declare (type u64 udba) (type u32 cnt) (type (simple-array u8 (60)) mc))
         (dotimes (i (* cnt 6))
           (setf (aref mc i) (deuna-dma-read8 u (+ udba i))))
         (setf (deuna-mcast-cnt u) cnt)))
      ((= fc +fc-rdmal+)
       (let ((udba (logior (ash (logand w2 #x3) 16) w1))
             (cnt (deuna-mcast-cnt u))
             (mc (deuna-mcast u)))
         (declare (type u64 udba) (type u32 cnt) (type (simple-array u8 (60)) mc))
         (dotimes (i (* cnt 6))
           (deuna-dma-write8 u (+ udba i) (aref mc i)))))
      ((= fc +fc-wtring+)
       (let ((udba (logior (ash (logand w2 #x3) 16) w1)))
         (declare (type u64 udba))
         (let ((tlo (xu-rd16 u udba))
               (thi (xu-rd16 u (+ udba 2)))
               (tln (xu-rd16 u (+ udba 4)))
               (rlo (xu-rd16 u (+ udba 6)))
               (rhi (xu-rd16 u (+ udba 8)))
               (rln (xu-rd16 u (+ udba 10))))
           (declare (type u32 tlo thi tln rlo rhi rln))
           (setf (deuna-tdrb u) (logior (ash (logand thi #x3) 16) tlo)
                 (deuna-tdre-len u) (max 4 (logand tln #xFF))
                 (deuna-tdr-len u) (ldb (byte 8 8) tln)
                 (deuna-tdr-idx u) 0
                 (deuna-rdrb u) (logior (ash (logand rhi #x3) 16) rlo)
                 (deuna-rdre-len u) (max 4 (logand rln #xFF))
                 (deuna-rdr-len u) (ldb (byte 8 8) rln)
                 (deuna-rdr-idx u) 0))))
      ((= fc +fc-rdring+)
       (let ((udba (logior (ash (logand w2 #x3) 16) w1)))
         (declare (type u64 udba))
         (xu-wr16 u udba (logand (deuna-tdrb u) #xFFFF))
         (xu-wr16 u (+ udba 2) (logand (ash (deuna-tdrb u) -16) 3))
         (xu-wr16 u (+ udba 4) (logior (deuna-tdre-len u) (ash (deuna-tdr-len u) 8)))
         (xu-wr16 u (+ udba 6) (logand (deuna-rdrb u) #xFFFF))
         (xu-wr16 u (+ udba 8) (logand (ash (deuna-rdrb u) -16) 3))
         (xu-wr16 u (+ udba 10) (logior (deuna-rdre-len u) (ash (deuna-rdr-len u) 8)))))
      ((or (= fc +fc-rdctr+) (= fc +fc-rdclrctr+))
       (let ((udba (logior (ash (logand w2 #x3) 16) w1)))
         (declare (type u64 udba))
         (dotimes (i 34) (xu-wr16 u (+ udba (* i 2)) 0))
         (xu-wr16 u (+ udba 2) (logand (deuna-rx-frames u) #xFFFF))
         (xu-wr16 u (+ udba 4) (logand (ash (deuna-rx-frames u) -16) #xFFFF))
         (xu-wr16 u (+ udba 10) (logand (deuna-rx-bytes u) #xFFFF))
         (xu-wr16 u (+ udba 12) (logand (ash (deuna-rx-bytes u) -16) #xFFFF))
         (xu-wr16 u (+ udba 26) (logand (deuna-tx-frames u) #xFFFF))
         (xu-wr16 u (+ udba 28) (logand (ash (deuna-tx-frames u) -16) #xFFFF))
         (xu-wr16 u (+ udba 34) (logand (deuna-tx-bytes u) #xFFFF))
         (xu-wr16 u (+ udba 36) (logand (ash (deuna-tx-bytes u) -16) #xFFFF))
         (when (= fc +fc-rdclrctr+)
           (setf (deuna-tx-frames u) 0 (deuna-rx-frames u) 0
                 (deuna-tx-bytes u) 0 (deuna-rx-bytes u) 0))))
      ((= fc +fc-rdmode+) (xu-wr16 u (+ pa 2) (deuna-mode u)))
      ((= fc +fc-wtmode+) (setf (deuna-mode u) (logand w1 #xFFFF))))
    (setf (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-dni+))
    (xu-update-irq u))
  nil)

(defun xu-exec-pcmd (u pcmd)
  (declare (type deuna u) (type u32 pcmd))
  (cond
    ((= pcmd +pcmd-noop+) nil)
    ((= pcmd +pcmd-getpcbb+)
     (setf (deuna-pcbb u) (logior (ash (logand (deuna-pcsr3 u) 3) 16) (logand (deuna-pcsr2 u) #xFFFE))
           (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-dni+))
     (xu-update-irq u))
    ((= pcmd +pcmd-getcmd+) (xu-exec-pcb u))
    ((= pcmd +pcmd-selftest+)
     (setf (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-dni+))
     (xu-update-irq u))
    ((= pcmd +pcmd-start+)
     (setf (deuna-state u) +st-run+
           (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-rci+))
     (xu-update-irq u))
    ((= pcmd +pcmd-pdmd+)
     (xu-poll-tx u))
    ((or (= pcmd +pcmd-halt+) (= pcmd +pcmd-stop+))
     (setf (deuna-state u) (if (= pcmd +pcmd-stop+) +st-ready+ +st-uhalt+)
           (deuna-pcsr0 u) (logior (deuna-pcsr0 u) +p0-rci+))
     (xu-update-irq u)))
  nil)

;;; ---- Declarative 16-bit Register Map --------------------------------------------------------

(defdevice deuna :size 8 :width 16 :order :le :lanes t :state (deuna u :declared t)
  :rest 0)

(defdevreg deuna pcsr0 #x00 :place (deuna-pcsr0 u) :access :ro
  :write ((let ((nv (logior (logand (deuna-pcsr0 u) (lognot mask)) (logand v mask))))
            (declare (type u32 nv))
            ;; W1C bits 15:8
            (setf (deuna-pcsr0 u) (logand (deuna-pcsr0 u) (lognot (logand written #xFF00))))
            ;; Store INTE(6) and PCMD(3:0)
            (setf (deuna-pcsr0 u) (logior (logand (deuna-pcsr0 u) #xFF80) (logand nv #x004F)))
            (when (/= (logand mask #x00FF) 0)
              (let ((pcmd (logand nv #x0F)))
                (declare (type u32 pcmd))
                (when (/= pcmd 0) (xu-exec-pcmd u pcmd))))
            (xu-update-irq u))))
(defdevreg deuna pcsr1 #x02 :access :ro
  :read (logand (logior (deuna-state u) (if (/= (deuna-delua u) 0) #x0010 0)) #xFFFF))
(defdevreg deuna pcsr2 #x04 :place (deuna-pcsr2 u))
(defdevreg deuna pcsr3 #x06 :place (deuna-pcsr3 u) :keep #x0003)

(define-device-access deuna :read deuna-read :write deuna-write
  :parts (deuna-read-part deuna-write-part))

(defun deuna-tick (u)
  (declare (type deuna u))
  (xu-poll-tx u)
  nil)

(defun deuna-reset (u)
  (declare (type deuna u))
  (dev-reset u)
  (setf (deuna-pcsr0 u) +p0-rci+
        (deuna-pcsr2 u) 0 (deuna-pcsr3 u) 0
        (deuna-pcbb u) 0 (deuna-state u) +st-ready+
        (deuna-mode u) 0 (deuna-tdrb u) 0 (deuna-tdr-len u) 0 (deuna-tdr-idx u) 0
        (deuna-rdrb u) 0 (deuna-rdr-len u) 0 (deuna-rdr-idx u) 0
        (deuna-mcast-cnt u) 0)
  (when (and (= (aref (deuna-mac u) 0) 0) (= (aref (deuna-mac u) 1) 0)
             (= (aref (deuna-mac u) 2) 0) (= (aref (deuna-mac u) 3) 0)
             (= (aref (deuna-mac u) 4) 0) (= (aref (deuna-mac u) 5) 0))
    (deuna-set-mac u #x08 #x00 #x2B #x11 #x22 #x33))
  (xu-update-irq u)
  nil)
