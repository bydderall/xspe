;;;; deqna.lisp - DEC DEQNA / DELQA Q-bus Ethernet controller.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DEC-DEQNA] (EK-DEQNA-UG), [DEC-DELQA] (EK-DELQA-UG), and [SIMH]
;;;; (PDP11/pdp11_xq.c):
;;;;   - 16-byte Q-bus register window: SA0..5 (+00..+0A RO), RBDL (+04..+06 WO),
;;;;     XBDL (+08..+0A WO), VAR (+0C RW), CSR (+0E RW).
;;;;   - 6-word (12-byte) BDL descriptors for RX and TX with 22-bit DMA,
;;;;     chaining, EOM, and odd-byte/high-byte alignment flags.
;;;;   - 128-byte setup packet configuring up to 14 6-byte Ethernet MAC /
;;;;     multicast filter addresses, promiscuous mode, and all-multicast mode.

(in-package :dev.net.deqna)

(defconstant +xq-max-pkt+ 2048)
(defconstant +xq-max-filters+ 14)

;; CSR bits ([DEC-DEQNA])
(defconstant +csr-re+   #x0001)          ; Receiver enable
(defconstant +csr-sr+   #x0002)          ; Software reset
(defconstant +csr-ni+   #x0004)          ; Non-existent memory intr
(defconstant +csr-bd+   #x0008)          ; Boot/diagnostic ROM load
(defconstant +csr-xl+   #x0010)          ; XMT list invalid
(defconstant +csr-rl+   #x0020)          ; RCV list invalid
(defconstant +csr-ie+   #x0040)          ; Interrupt enable
(defconstant +csr-xi+   #x0080)          ; Transmit interrupt (W1C)
(defconstant +csr-il+   #x0100)          ; Internal loopback (0=loopback, 1=normal)
(defconstant +csr-el+   #x0200)          ; External loopback
(defconstant +csr-se+   #x0400)          ; Sanity timer enable
(defconstant +csr-ok+   #x1000)          ; Fuse/transceiver OK
(defconstant +csr-ri+   #x8000)          ; Receive interrupt (W1C)

;; BDL word 1 flags
(defconstant +bdl-valid+ #x8000)
(defconstant +bdl-chain+ #x4000)
(defconstant +bdl-eom+   #x2000)
(defconstant +bdl-setup+ #x1000)
(defconstant +bdl-oddlo+ #x0080)
(defconstant +bdl-oddhi+ #x0040)

(defstruct (deqna (:include dev))
  (delqa 1 :type u32)                    ; 1=DELQA, 0=DEQNA
  (csr #x1130 :type u16)                 ; OK | IL(normal) | RL | XL
  (var 0 :type u16)
  (rbdl-lo 0 :type u16)
  (rbdl-hi 0 :type u16)
  (xbdl-lo 0 :type u16)
  (xbdl-hi 0 :type u16)
  (rbdl-cur 0 :type u32)
  (xbdl-cur 0 :type u32)
  ;; Station MAC & 14-slot setup packet filter table (14 * 6 = 84 bytes)
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (filters (make-array 84 :element-type 'u8 :initial-element 0) :type (simple-array u8 (84)))
  (filter-cnt 0 :type u32)
  (promisc 0 :type u32)
  (allmulti 0 :type u32)
  (setup-done 0 :type u32)
  ;; TX staging buffer & counters
  (tx-buf (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64))

;;; ---- DMA & TX Hooks -------------------------------------------------------------------------

(declaim (notinline deqna-dma-read8 deqna-dma-write8))

(defun deqna-dma-read8 (d pa)
  (declare (type deqna d) (type u64 pa) (ignore d))
  (dev-dma-read8 pa))

(defun deqna-dma-write8 (d pa v)
  (declare (type deqna d) (type u64 pa) (type u32 v) (ignore d))
  (dev-dma-write8 pa (logand v #xFF))
  nil)

(define-net-card deqna
  :tx (aref (deqna-tx-buf c) i)
  :rx (deqna-receive 2048)
  :mac deqna-set-mac
  :link nil
  :tx-queue 32)

(defun xq-rd16 (d pa)
  (declare (type deqna d) (type u64 pa))
  (logior (deqna-dma-read8 d pa) (ash (deqna-dma-read8 d (1+ pa)) 8)))

(defun xq-wr16 (d pa v)
  (declare (type deqna d) (type u64 pa) (type u32 v))
  (deqna-dma-write8 d pa (logand v #xFF))
  (deqna-dma-write8 d (1+ pa) (ldb (byte 8 8) v))
  nil)

;;; ---- Configuration & Interrupts -------------------------------------------------------------

(defun deqna-set-delqa (d en)
  (declare (type deqna d) (type u32 en))
  (setf (deqna-delqa d) (if (/= en 0) 1 0))
  nil)

(defun deqna-set-mac (d b0 b1 b2 b3 b4 b5)
  (declare (type deqna d) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (deqna-mac d)))
    (declare (type (simple-array u8 (6)) m))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)))
  nil)

(defun xq-update-irq (d)
  (declare (type deqna d))
  (let ((c (deqna-csr d)))
    (declare (type u32 c))
    (setf (dev-irq d) (if (and (logbitp 6 c) (/= (logand c (logior +csr-xi+ +csr-ri+)) 0)) 1 0)))
  nil)

(defun deqna-irq-p (d)
  (declare (type deqna d))
  (if (/= (dev-irq d) 0) 1 0))

(defun deqna-irq-vec (d)
  (declare (type deqna d))
  (logand (deqna-var d) #x03FC))

;;; ---- Setup Packet Filter & Reception --------------------------------------------------------

(defun xq-parse-setup (d buf len)
  "Decode 128-byte DEQNA setup packet (2 halves of 7 transposed 6-byte MACs) ([DEC-DEQNA])."
  (declare (type deqna d) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((flt (deqna-filters d)) (cnt 0))
    (declare (type (simple-array u8 (84)) flt) (type u32 cnt))
    (dotimes (i 84) (setf (aref flt i) 0))
    (when (>= len 128)
      (dotimes (half 2)
        (let ((base (* half 64)))
          (declare (type u32 base))
          (dotimes (col 7)
            (let ((off (* cnt 6)))
              (declare (type u32 off))
              (dotimes (row 6)
                (setf (aref flt (+ off row)) (aref buf (+ base (* row 8) (1+ col)))))
              (setq cnt (1+ cnt)))))))
    (setf (deqna-filter-cnt d) cnt
          (deqna-promisc d) (if (and (> len 128) (logbitp 0 len)) 1 0)
          (deqna-allmulti d) (if (and (> len 128) (logbitp 1 len)) 1 0)
          (deqna-setup-done d) 1))
  nil)

(defun xq-addr-match-p (d buf)
  (declare (type deqna d) (type (simple-array u8 (2048)) buf))
  (when (/= (deqna-promisc d) 0) (return-from xq-addr-match-p 1))
  (let ((bcast (and (= (aref buf 0) #xFF) (= (aref buf 1) #xFF) (= (aref buf 2) #xFF)
                    (= (aref buf 3) #xFF) (= (aref buf 4) #xFF) (= (aref buf 5) #xFF)))
        (mcast (logbitp 0 (aref buf 0))))
    (when bcast (return-from xq-addr-match-p 1))
    (when (and mcast (/= (deqna-allmulti d) 0)) (return-from xq-addr-match-p 1))
    ;; Check station MAC
    (let ((m (deqna-mac d)))
      (declare (type (simple-array u8 (6)) m))
      (when (and (= (aref buf 0) (aref m 0)) (= (aref buf 1) (aref m 1))
                 (= (aref buf 2) (aref m 2)) (= (aref buf 3) (aref m 3))
                 (= (aref buf 4) (aref m 4)) (= (aref buf 5) (aref m 5)))
        (return-from xq-addr-match-p 1)))
    ;; Check setup filter table
    (let ((flt (deqna-filters d)) (cnt (deqna-filter-cnt d)))
      (declare (type (simple-array u8 (84)) flt) (type u32 cnt))
      (dotimes (k cnt)
        (let ((o (* k 6)))
          (declare (type u32 o))
          (when (and (= (aref buf 0) (aref flt o)) (= (aref buf 1) (aref flt (1+ o)))
                     (= (aref buf 2) (aref flt (+ o 2))) (= (aref buf 3) (aref flt (+ o 3)))
                     (= (aref buf 4) (aref flt (+ o 4))) (= (aref buf 5) (aref flt (+ o 5))))
            (return-from xq-addr-match-p 1))))))
  0)

(defun deqna-receive (d buf len)
  "Deliver incoming Ethernet frame BUF[0..LEN) into DEQNA RBDL -> 1 taken/dropped, 0 busy."
  (declare (type deqna d) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (< len 6) (> len +xq-max-pkt+))
    (return-from deqna-receive 1))
  (when (or (not (logbitp 0 (deqna-csr d))) ; RE=0
            (logbitp 5 (deqna-csr d)))      ; RL=1 (invalid)
    (return-from deqna-receive 0))
  (when (= (xq-addr-match-p d buf) 0) (return-from deqna-receive 1))
  (let ((bdl (deqna-rbdl-cur d))
        (steps 0))
    (declare (type u32 bdl steps))
    (loop while (< steps 64) do
      (let* ((w1 (xq-rd16 d (+ bdl 2)))
             (w2 (xq-rd16 d (+ bdl 4)))
             (w3 (xq-rd16 d (+ bdl 6))))
        (declare (type u32 w1 w2 w3))
        (unless (logbitp 15 w1)          ; VALID=0 -> end of list
          (setf (deqna-csr d) (logior (deqna-csr d) +csr-rl+ +csr-ri+))
          (xq-update-irq d)
          (return-from deqna-receive 0))
        (let ((pa (logior (ash (logand w1 #x3F) 16) w2)))
          (declare (type u64 pa))
          (if (logbitp 14 w1)            ; CHAIN
              (setq bdl (logand pa #x3FFFFE) steps (1+ steps))
              (let* ((blen (* (logand (- #x10000 w3) #xFFFF) 2))
                     (pkt-len (max len 60))
                     (copy (min pkt-len blen)))
                (declare (type u32 blen pkt-len copy))
                (dotimes (i copy)
                  (deqna-dma-write8 d (+ pa i) (if (< i len) (aref buf i) 0)))
                ;; Write status words: status1 = 0x0000 | (rbl_hi << 8), status2 = rbl_lo | (rbl_lo << 8)
                (let ((rbl (max 0 (- pkt-len 60)))
                      (st1 (logand (ash pkt-len 0) #x0700)))
                  (declare (type u32 rbl st1) (ignore rbl))
                  (xq-wr16 d bdl #x0000)
                  (xq-wr16 d (+ bdl 8) (logior st1 (ldb (byte 3 8) pkt-len)))
                  (xq-wr16 d (+ bdl 10) (logior (logand pkt-len #xFF) (ash (logand pkt-len #xFF) 8))))
                (setf (deqna-rbdl-cur d) (+ bdl 12)
                      (deqna-rx-frames d) (+ (deqna-rx-frames d) 1)
                      (deqna-csr d) (logior (deqna-csr d) +csr-ri+))
                (xq-update-irq d)
                (return-from deqna-receive 1)))))))
  0)

;;; ---- Transmit BDL Processing ----------------------------------------------------------------

(defun xq-process-tx (d)
  (declare (type deqna d))
  (let ((bdl (deqna-xbdl-cur d))
        (tbuf (deqna-tx-buf d))
        (tlen 0)
        (is-setup 0)
        (steps 0))
    (declare (type u32 bdl tlen is-setup steps) (type (simple-array u8 (2048)) tbuf))
    (loop while (< steps 128) do
      (let* ((w1 (xq-rd16 d (+ bdl 2)))
             (w2 (xq-rd16 d (+ bdl 4)))
             (w3 (xq-rd16 d (+ bdl 6))))
        (declare (type u32 w1 w2 w3))
        (unless (logbitp 15 w1)
          (setf (deqna-csr d) (logior (deqna-csr d) +csr-xl+ +csr-xi+))
          (xq-update-irq d)
          (return))
        (let ((pa (logior (ash (logand w1 #x3F) 16) w2)))
          (declare (type u64 pa))
          (if (logbitp 14 w1)            ; CHAIN
              (setq bdl (logand pa #x3FFFFE) steps (1+ steps))
              (let* ((raw-words (logand (- #x10000 w3) #xFFFF))
                     (nbytes (* raw-words 2)))
                (declare (type u32 raw-words nbytes))
                (when (logbitp 7 w1) (setq pa (1+ pa) nbytes (if (> nbytes 0) (1- nbytes) 0)))
                (when (logbitp 6 w1) (setq nbytes (if (> nbytes 0) (1- nbytes) 0)))
                (when (logbitp 12 w1) (setq is-setup 1))
                (dotimes (i nbytes)
                  (when (< tlen +xq-max-pkt+)
                    (setf (aref tbuf tlen) (deqna-dma-read8 d (+ pa i))
                          tlen (1+ tlen))))
                ;; Mark descriptor transmitted
                (xq-wr16 d bdl #x0000)
                (xq-wr16 d (+ bdl 8) #x0000)
                (xq-wr16 d (+ bdl 10) #x0000)
                (setq bdl (+ bdl 12) steps (1+ steps))
                (when (logbitp 13 w1)    ; EOM
                  (if (/= is-setup 0)
                      (progn
                        (xq-parse-setup d tbuf tlen)
                        ;; DEQNA echoes setup packet back to receiver if internal loopback or RE=1
                        (when (not (logbitp 8 (deqna-csr d)))
                          (deqna-receive d tbuf tlen)))
                      (when (> tlen 0)
                        (setf (deqna-tx-frames d) (+ (deqna-tx-frames d) 1))
                        (deqna-tx-hook d tlen)
                        (when (or (not (logbitp 8 (deqna-csr d))) (logbitp 9 (deqna-csr d)))
                          (deqna-receive d tbuf tlen))))
                  (setq tlen 0 is-setup 0)
                  (setf (deqna-csr d) (logior (deqna-csr d) +csr-xi+))
                  (xq-update-irq d)))))))
    (setf (deqna-xbdl-cur d) bdl))
  nil)

;;; ---- Declarative 16-bit Register Map --------------------------------------------------------

(defdevice deqna :size 16 :width 16 :order :le :lanes t :state (deqna d :declared t)
  :rest 0)

(defdevreg deqna sa0 #x00 :access :ro :read (logior #xFF00 (aref (deqna-mac d) 0)))
(defdevreg deqna sa1 #x02 :access :ro :read (logior #xFF00 (aref (deqna-mac d) 1)))
(defdevreg deqna sa2-rbdl-lo #x04 :access :ro :read (logior #xFF00 (aref (deqna-mac d) 2))
  :write ((setf (deqna-rbdl-lo d) (logand v #xFFFE))))
(defdevreg deqna sa3-rbdl-hi #x06 :access :ro :read (logior #xFF00 (aref (deqna-mac d) 3))
  :write ((setf (deqna-rbdl-hi d) (logand v #x003F)
                (deqna-rbdl-cur d) (logior (ash (logand v #x003F) 16) (deqna-rbdl-lo d))
                (deqna-csr d) (logand (deqna-csr d) (lognot +csr-rl+)))))
(defdevreg deqna sa4-xbdl-lo #x08 :access :ro :read (logior #xFF00 (aref (deqna-mac d) 4))
  :write ((setf (deqna-xbdl-lo d) (logand v #xFFFE))))
(defdevreg deqna sa5-xbdl-hi #x0A :access :ro :read (logior #xFF00 (aref (deqna-mac d) 5))
  :write ((setf (deqna-xbdl-hi d) (logand v #x003F)
                (deqna-xbdl-cur d) (logior (ash (logand v #x003F) 16) (deqna-xbdl-lo d))
                (deqna-csr d) (logand (deqna-csr d) (lognot +csr-xl+)))
          (xq-process-tx d)))
(defdevreg deqna var #x0C :place (deqna-var d)
  :read (logand (logior (deqna-var d) (if (/= (deqna-delqa d) 0) #x8002 0)) #xFFFF))
(defdevreg deqna csr #x0E :place (deqna-csr d) :reset #x1130 :access :ro
  :write ((let ((nv (logior (logand (deqna-csr d) (lognot mask)) (logand v mask))))
            (declare (type u32 nv))
            ;; W1C XI(7) and RI(15)
            (when (logbitp 7 written) (setf (deqna-csr d) (logand (deqna-csr d) (lognot +csr-xi+))))
            (when (logbitp 15 written) (setf (deqna-csr d) (logand (deqna-csr d) (lognot +csr-ri+))))
            ;; Store RW bits: RE(0), SR(1), IE(6), IL(8), EL(9), SE(10)
            (setf (deqna-csr d) (logior (logand (deqna-csr d) #x98B8)
                                        (logand nv #x0743) +csr-ok+))
            (when (logbitp 1 written) (deqna-reset d))
            (xq-update-irq d))))

(define-device-access deqna :read deqna-read :write deqna-write
  :parts (deqna-read-part deqna-write-part))

(defun deqna-tick (d)
  (declare (type deqna d) (ignore d))
  nil)

(defun deqna-reset (d)
  (declare (type deqna d))
  (dev-reset d)
  (setf (deqna-csr d) (logior +csr-ok+ +csr-il+ +csr-rl+ +csr-xl+)
        (deqna-var d) 0 (deqna-rbdl-lo d) 0 (deqna-rbdl-hi d) 0
        (deqna-xbdl-lo d) 0 (deqna-xbdl-hi d) 0
        (deqna-rbdl-cur d) 0 (deqna-xbdl-cur d) 0
        (deqna-filter-cnt d) 0 (deqna-promisc d) 0 (deqna-allmulti d) 0
        (deqna-setup-done d) 0)
  (when (and (= (aref (deqna-mac d) 0) 0) (= (aref (deqna-mac d) 1) 0)
             (= (aref (deqna-mac d) 2) 0) (= (aref (deqna-mac d) 3) 0)
             (= (aref (deqna-mac d) 4) 0) (= (aref (deqna-mac d) 5) 0))
    (deqna-set-mac d #x08 #x00 #x2B #xAA #xBB #xCC))
  (xq-update-irq d)
  nil)
