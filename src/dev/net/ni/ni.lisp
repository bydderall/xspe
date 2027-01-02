;;;; ni.lisp - DEC SGEC (MicroVAX/VAX 4000 NICSR0..15) and DEBNA/DEBNI VAXBI Ethernet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-SGEC], [DEC-DEBNA], and [SIMH] (VAX/vax_xs.c):
;;;;   - SGEC (ni): 16x 32-bit registers NICSR0..NICSR15 (+00..+3C), 16-byte
;;;;     TX/RX descriptor rings with chaining, 128-byte setup frame (16 MACs),
;;;;     internal/external loopback, promiscuous/all-multicast filtering.
;;;;   - DEBNA/DEBNI (debna): VAXBI Ethernet port registers *(unverified)*
;;;;     exact BIIC register offsets outside standard port control/status/queue
;;;;     registers, modelled for VAXBI host integration.

(in-package :dev.net.ni)

(defconstant +ni-max-pkt+ 2048)

;;; =============================================================================================
;;; Part 1: SGEC (Second Generation Ethernet Controller, NICSR0..NICSR15)
;;; =============================================================================================

;; NICSR5 (Status) bits ([DEC-SGEC])
(defconstant +csr5-is+ #x00000001)       ; Interrupt summary (W1C)
(defconstant +csr5-tw+ #x00000002)       ; TX watchdog
(defconstant +csr5-ru+ #x00000008)       ; RX buffer unavailable
(defconstant +csr5-ri+ #x00000010)       ; RX interrupt (W1C)
(defconstant +csr5-ti+ #x00000020)       ; TX interrupt (W1C)
(defconstant +csr5-dn+ #x00000080)       ; Setup done (W1C)
(defconstant +csr5-id+ #x00000100)       ; Init done

;; NICSR6 (Command/Mode) bits ([DEC-SGEC])
(defconstant +csr6-sr+ #x00000400)       ; Start RX
(defconstant +csr6-st+ #x00000800)       ; Start TX
(defconstant +csr6-re+ #x00100000)       ; Reset
(defconstant +csr6-ie+ #x40000000)       ; Interrupt enable

(defstruct (ni (:include dev))
  (csr (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (rx-cur 0 :type u32)
  (tx-cur 0 :type u32)
  (missed 0 :type u32)
  ;; Station MAC & 16-entry SGEC setup filter table (16 * 6 = 96 bytes)
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (filters (make-array 96 :element-type 'u8 :initial-element 0) :type (simple-array u8 (96)))
  (filter-cnt 0 :type u32)
  ;; TX staging buffer & counters
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64))

(declaim (notinline ni-dma-read8 ni-dma-write8))

(defun ni-dma-read8 (n pa)
  (declare (type ni n) (type u64 pa) (ignore n))
  (dev-dma-read8 pa))

(defun ni-dma-write8 (n pa v)
  (declare (type ni n) (type u64 pa) (type u32 v) (ignore n))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(define-net-card ni
  :tx (aref (ni-tx-buf c) i)
  :rx (ni-receive 2048)
  :mac ni-set-mac
  :link nil
  :tx-queue 32)

(defun ni-rd32 (n pa)
  (declare (type ni n) (type u64 pa))
  (logior (ni-dma-read8 n pa)
          (ash (ni-dma-read8 n (1+ pa)) 8)
          (ash (ni-dma-read8 n (+ pa 2)) 16)
          (ash (ni-dma-read8 n (+ pa 3)) 24)))

(defun ni-wr32 (n pa v)
  (declare (type ni n) (type u64 pa) (type u32 v))
  (ni-dma-write8 n pa (logand v #xFF))
  (ni-dma-write8 n (1+ pa) (ldb (byte 8 8) v))
  (ni-dma-write8 n (+ pa 2) (ldb (byte 8 16) v))
  (ni-dma-write8 n (+ pa 3) (ldb (byte 8 24) v))
  nil)

(defun ni-set-mac (n b0 b1 b2 b3 b4 b5)
  (declare (type ni n) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (ni-mac n)))
    (declare (type (simple-array u8 (6)) m))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)))
  nil)

(defun ni-update-irq (n)
  (declare (type ni n))
  (let* ((c5 (aref (ni-csr n) 5))
         (c6 (aref (ni-csr n) 6))
         (any (/= (logand c5 (logior +csr5-ri+ +csr5-ti+ +csr5-dn+ +csr5-ru+)) 0)))
    (declare (type u32 c5 c6))
    (setf (aref (ni-csr n) 5) (if any (logior c5 +csr5-is+) (logand c5 (lognot +csr5-is+)))
          (dev-irq n) (if (and any (logbitp 30 c6)) 1 0)))
  nil)

(defun ni-irq-p (n)
  (declare (type ni n))
  (if (/= (dev-irq n) 0) 1 0))

(defun ni-irq-vec (n)
  (declare (type ni n))
  (logand (aref (ni-csr n) 0) #xFFFC))

(defun ni-parse-setup (n buf len)
  "Decode 128-byte SGEC setup frame: 16x 8-byte slots (first 6 bytes each = MAC)."
  (declare (type ni n) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((flt (ni-filters n))
        (cnt (min 16 (floor len 8))))
    (declare (type (simple-array u8 (96)) flt) (type u32 cnt))
    (dotimes (i cnt)
      (dotimes (b 6)
        (setf (aref flt (+ (* i 6) b)) (aref buf (+ (* i 8) b)))))
    (setf (ni-filter-cnt n) cnt))
  nil)

(defun ni-match-p (n buf)
  (declare (type ni n) (type (simple-array u8 (2048)) buf))
  (let ((af (ldb (byte 2 1) (aref (ni-csr n) 6))))
    (declare (type u32 af))
    (when (= af 1) (return-from ni-match-p 1)) ; Promiscuous
    (let ((bcast (and (= (aref buf 0) #xFF) (= (aref buf 1) #xFF) (= (aref buf 2) #xFF)
                      (= (aref buf 3) #xFF) (= (aref buf 4) #xFF) (= (aref buf 5) #xFF)))
          (mcast (logbitp 0 (aref buf 0))))
      (when bcast (return-from ni-match-p 1))
      (when (and mcast (= af 2)) (return-from ni-match-p 1)) ; All multicast
      (let ((m (ni-mac n)))
        (declare (type (simple-array u8 (6)) m))
        (when (and (= (aref buf 0) (aref m 0)) (= (aref buf 1) (aref m 1))
                   (= (aref buf 2) (aref m 2)) (= (aref buf 3) (aref m 3))
                   (= (aref buf 4) (aref m 4)) (= (aref buf 5) (aref m 5)))
          (return-from ni-match-p 1)))
      (let ((flt (ni-filters n)) (cnt (ni-filter-cnt n)))
        (declare (type (simple-array u8 (96)) flt) (type u32 cnt))
        (dotimes (k cnt)
          (let ((o (* k 6)))
            (declare (type u32 o))
            (when (and (= (aref buf 0) (aref flt o)) (= (aref buf 1) (aref flt (1+ o)))
                       (= (aref buf 2) (aref flt (+ o 2))) (= (aref buf 3) (aref flt (+ o 3)))
                       (= (aref buf 4) (aref flt (+ o 4))) (= (aref buf 5) (aref flt (+ o 5))))
              (return-from ni-match-p 1)))))))
  0)

(defun ni-receive (n buf len)
  "Deliver incoming Ethernet frame BUF[0..LEN) into SGEC RX descriptor ring -> 1 taken/dropped, 0 busy."
  (declare (type ni n) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (< len 6) (> len +ni-max-pkt+))
    (return-from ni-receive 1))
  (when (or (not (logbitp 10 (aref (ni-csr n) 6))) ; SR=0
            (= (ni-rx-cur n) 0))
    (return-from ni-receive 0))
  (when (= (ni-match-p n buf) 0) (return-from ni-receive 1))
  (let ((dpa (ni-rx-cur n)) (steps 0))
    (declare (type u32 dpa steps))
    (loop while (< steps 64) do
      (let ((w0 (ni-rd32 n dpa))
            (w1 (ni-rd32 n (+ dpa 4)))
            (w2 (ni-rd32 n (+ dpa 8))))
        (declare (type u32 w0 w1 w2))
        (unless (logbitp 31 w0)          ; OWN=0
          (setf (ni-missed n) (+ (ni-missed n) 1)
                (aref (ni-csr n) 5) (logior (aref (ni-csr n) 5) +csr5-ru+))
          (ni-update-irq n)
          (return-from ni-receive 0))
        (if (logbitp 31 w1)              ; CA chain descriptor
            (setq dpa (logand w2 #xFFFFFFFC) steps (1+ steps))
            (let* ((blen (logand w1 #xFFFF))
                   (pkt-len (max len 60))
                   (copy (min pkt-len blen)))
              (declare (type u32 blen pkt-len copy))
              (dotimes (i copy)
                (ni-dma-write8 n (+ w2 i) (if (< i len) (aref buf i) 0)))
              ;; Clear OWN(31), set FS(9)|LS(8) in high flags + frame len (+4 FCS)
              (ni-wr32 n dpa (logior #x00000300 (logand (+ pkt-len 4) #x3FFF)))
              (setf (ni-rx-cur n) (wrap 32 (+ dpa 16))
                    (ni-rx-frames n) (+ (ni-rx-frames n) 1)
                    (aref (ni-csr n) 5) (logior (aref (ni-csr n) 5) +csr5-ri+))
              (ni-update-irq n)
              (return-from ni-receive 1))))))
  0)

(defun ni-poll-tx (n)
  (declare (type ni n))
  (when (or (not (logbitp 11 (aref (ni-csr n) 6))) (= (ni-tx-cur n) 0))
    (return-from ni-poll-tx nil))
  (let ((dpa (ni-tx-cur n))
        (tbuf (ni-tx-buf n))
        (tlen 0)
        (steps 0))
    (declare (type u32 dpa tlen steps) (type (simple-array u8 (2048)) tbuf))
    (loop while (< steps 128) do
      (let ((w0 (ni-rd32 n dpa))
            (w1 (ni-rd32 n (+ dpa 4)))
            (w2 (ni-rd32 n (+ dpa 8))))
        (declare (type u32 w0 w1 w2))
        (unless (logbitp 31 w0) (return))
        (if (logbitp 31 w1)              ; CA chain descriptor
            (setq dpa (logand w2 #xFFFFFFFC) steps (1+ steps))
            (let ((blen (min (logand w1 #xFFFF) +ni-max-pkt+)))
              (declare (type u32 blen))
              (when (logbitp 30 w1) (setq tlen 0)) ; FS
              (dotimes (i blen)
                (when (< tlen +ni-max-pkt+)
                  (setf (aref tbuf tlen) (ni-dma-read8 n (+ w2 i))
                        tlen (1+ tlen))))
              ;; Clear OWN(31)
              (ni-wr32 n dpa 0)
              (setq dpa (wrap 32 (+ dpa 16)) steps (1+ steps))
              (cond
                ((logbitp 27 w1)         ; Setup frame
                 (ni-parse-setup n tbuf tlen)
                 (setq tlen 0)
                 (setf (aref (ni-csr n) 5) (logior (aref (ni-csr n) 5) +csr5-dn+))
                 (ni-update-irq n))
                ((logbitp 29 w1)         ; LS last segment
                 (when (> tlen 0)
                   (setf (ni-tx-frames n) (+ (ni-tx-frames n) 1))
                   (ni-tx-hook n tlen)
                   (let ((om (ldb (byte 2 3) (aref (ni-csr n) 6))))
                     (declare (type u32 om))
                     (when (or (= om 1) (= om 2)) ; Internal/external loopback
                       (ni-receive n tbuf tlen))))
                 (setq tlen 0)
                 (when (logbitp 28 w1)   ; IC interrupt on completion
                   (setf (aref (ni-csr n) 5) (logior (aref (ni-csr n) 5) +csr5-ti+))
                   (ni-update-irq n))))))))
    (setf (ni-tx-cur n) dpa))
  nil)

(defdevice ni :size 64 :width 32 :order :le :lanes t :state (ni n :declared t)
  :rest 0)

(defdevreg ni nicsr0 #x00 :place (aref (ni-csr n) 0))
(defdevreg ni nicsr1 #x04 :place (aref (ni-csr n) 1) :write ((ni-poll-tx n)))
(defdevreg ni nicsr2 #x08 :place (aref (ni-csr n) 2))
(defdevreg ni nicsr3 #x0C :place (aref (ni-csr n) 3)
  :write ((setf (ni-rx-cur n) (logand (aref (ni-csr n) 3) #xFFFFFFFC))))
(defdevreg ni nicsr4 #x10 :place (aref (ni-csr n) 4)
  :write ((setf (ni-tx-cur n) (logand (aref (ni-csr n) 4) #xFFFFFFFC))))
(defdevreg ni nicsr5 #x14 :place (aref (ni-csr n) 5) :access :ro
  :write ((setf (aref (ni-csr n) 5)
                (logand (aref (ni-csr n) 5) (wrap 32 (lognot (logand written #x000000FF)))))
          (ni-update-irq n)))
(defdevreg ni nicsr6 #x18 :place (aref (ni-csr n) 6)
  :write ((when (logbitp 20 written) (ni-reset n))
          (ni-update-irq n)
          (when (logbitp 11 (aref (ni-csr n) 6)) (ni-poll-tx n))))
(defdevreg ni nicsr7  #x1C :place (aref (ni-csr n) 7))
(defdevreg ni nicsr8  #x20 :place (aref (ni-csr n) 8))
(defdevreg ni nicsr9  #x24 :place (aref (ni-csr n) 9))
(defdevreg ni nicsr10 #x28 :access :ro :read (ni-missed n))
(defdevreg ni nicsr11 #x2C :place (aref (ni-csr n) 11))
(defdevreg ni nicsr12 #x30 :place (aref (ni-csr n) 12))
(defdevreg ni nicsr13 #x34 :place (aref (ni-csr n) 13))
(defdevreg ni nicsr14 #x38 :place (aref (ni-csr n) 14))
(defdevreg ni nicsr15 #x3C :access :ro :read (ni-rx-cur n))

(define-device-access ni :read ni-read :write ni-write
  :parts (ni-read-part ni-write-part))

(defun ni-tick (n)
  (declare (type ni n))
  (ni-poll-tx n)
  nil)

(defun ni-reset (n)
  (declare (type ni n))
  (dev-reset n)
  (dotimes (i 16) (setf (aref (ni-csr n) i) 0))
  (setf (aref (ni-csr n) 5) +csr5-id+
        (ni-rx-cur n) 0 (ni-tx-cur n) 0 (ni-missed n) 0 (ni-filter-cnt n) 0)
  (when (and (= (aref (ni-mac n) 0) 0) (= (aref (ni-mac n) 1) 0)
             (= (aref (ni-mac n) 2) 0) (= (aref (ni-mac n) 3) 0)
             (= (aref (ni-mac n) 4) 0) (= (aref (ni-mac n) 5) 0))
    (ni-set-mac n #x08 #x00 #x2B #x40 #x00 #x01))
  (ni-update-irq n)
  nil)

;;; =============================================================================================
;;; Part 2: DEBNA / DEBNI VAXBI Ethernet Controller
;;; =============================================================================================

;; PSR bits ([DEC-DEBNA] *(unverified)*)
(defconstant +bi-psr-uninit+ #x0001)
(defconstant +bi-psr-init+   #x0002)
(defconstant +bi-psr-run+    #x0004)
(defconstant +bi-psr-own+    #x80000000)

(defstruct (debna (:include dev))
  (pcr 0 :type u32)
  (psr +bi-psr-uninit+ :type u32)
  (pdr 0 :type u32)
  (pqb 0 :type u32)
  (intr 0 :type u32)
  (rxq 0 :type u32)
  (txq 0 :type u32)
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64))

(declaim (notinline debna-dma-read8 debna-dma-write8))

(defun debna-dma-read8 (b pa)
  (declare (type debna b) (type u64 pa) (ignore b))
  (dev-dma-read8 pa))

(defun debna-dma-write8 (b pa v)
  (declare (type debna b) (type u64 pa) (type u32 v) (ignore b))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(define-net-card debna
  :tx (aref (debna-tx-buf c) i)
  :rx (debna-receive 2048)
  :mac debna-set-mac
  :link nil
  :tx-queue 16)

(defun debna-set-mac (b b0 b1 b2 b3 b4 b5)
  (declare (type debna b) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (debna-mac b)))
    (declare (type (simple-array u8 (6)) m))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)))
  nil)

(defun debna-irq-p (b)
  (declare (type debna b))
  (if (/= (dev-irq b) 0) 1 0))

(defun debna-irq-vec (b)
  (declare (type debna b))
  (logand (debna-intr b) #x03FC))

(defun debna-receive (b buf len)
  "Deliver incoming Ethernet frame BUF[0..LEN) into DEBNA RX queue -> 1 taken/dropped, 0 busy."
  (declare (type debna b) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (< len 6) (> len +ni-max-pkt+))
    (return-from debna-receive 1))
  (when (or (= (logand (debna-psr b) +bi-psr-run+) 0) (= (debna-rxq b) 0))
    (return-from debna-receive 0))
  (let ((pa (debna-rxq b)))
    (declare (type u64 pa))
    (dotimes (i len) (debna-dma-write8 b (+ pa i) (aref buf i)))
    (setf (debna-rx-frames b) (+ (debna-rx-frames b) 1)
          (debna-pdr b) len
          (dev-irq b) 1)
    1))

(defun debna-exec-pcr (b)
  (declare (type debna b))
  (let ((cmd (logand (debna-pcr b) #xFF)))
    (declare (type u32 cmd))
    (cond
      ((= cmd #x01)                      ; INIT
       (setf (debna-psr b) +bi-psr-init+ (dev-irq b) 1))
      ((= cmd #x02)                      ; ENABLE / RUN
       (setf (debna-psr b) +bi-psr-run+ (dev-irq b) 1))
      ((= cmd #x03)                      ; TRANSMIT from TXQ of length PDR
       (let ((len (min (debna-pdr b) +ni-max-pkt+))
             (pa (debna-txq b))
             (tbuf (debna-tx-buf b)))
         (declare (type u32 len) (type u64 pa) (type (simple-array u8 (2048)) tbuf))
         (when (and (> len 0) (/= pa 0))
           (dotimes (i len) (setf (aref tbuf i) (debna-dma-read8 b (+ pa i))))
           (setf (debna-tx-frames b) (+ (debna-tx-frames b) 1))
           (debna-tx-hook b len)
           (setf (dev-irq b) 1))))
      ((= cmd #xFF)                      ; RESET
       (debna-reset b))))
  nil)

(defdevice debna :size 64 :width 32 :order :le :lanes t :state (debna b :declared t)
  :rest 0)

(defdevreg debna pcr #x00 :place (debna-pcr b)
  :write ((debna-exec-pcr b)))
(defdevreg debna psr #x04 :place (debna-psr b) :reset #x0001 :access :ro
  :write ((setf (dev-irq b) 0)))
(defdevreg debna pdr #x08 :place (debna-pdr b))
(defdevreg debna pqb #x0C :place (debna-pqb b))
(defdevreg debna intr #x10 :place (debna-intr b))
(defdevreg debna maclo #x14 :access :ro
  :read (let ((m (debna-mac b)))
          (logior (aref m 0) (ash (aref m 1) 8) (ash (aref m 2) 16) (ash (aref m 3) 24))))
(defdevreg debna machi #x18 :access :ro
  :read (let ((m (debna-mac b)))
          (logior (aref m 4) (ash (aref m 5) 8))))
(defdevreg debna rxq #x1C :place (debna-rxq b))
(defdevreg debna txq #x20 :place (debna-txq b))

(define-device-access debna :read debna-read :write debna-write
  :parts (debna-read-part debna-write-part))

(defun debna-tick (b)
  (declare (type debna b) (ignore b))
  nil)

(defun debna-reset (b)
  (declare (type debna b))
  (dev-reset b)
  (debna-registers-reset b)
  (when (and (= (aref (debna-mac b) 0) 0) (= (aref (debna-mac b) 1) 0)
             (= (aref (debna-mac b) 2) 0) (= (aref (debna-mac b) 3) 0)
             (= (aref (debna-mac b) 4) 0) (= (aref (debna-mac b) 5) 0))
    (debna-set-mac b #x08 #x00 #x2B #xB1 #x00 #x01))
  nil)
