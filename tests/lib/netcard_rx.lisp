;;;; netcard_rx.lisp - uniform RX return contract across all 8 Ethernet card areas (9 cards):
;;;;   1 = taken or permanently dropped by card (runt, oversize, address filter reject)
;;;;   0 = no buffer / RX disabled now (keep at head of port queue)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :test.netcard.rx
  (:use :cl :core :lib :dev :dev.bus.pci :dev.bus.virtio
        :dev.net.e1000 :dev.net.rtl8139 :dev.net.pcnet :dev.net.ne2000
        :dev.net.virtnet :dev.net.deqna :dev.net.deuna :dev.net.ni))

(in-package :test.netcard.rx)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(declaim (type (simple-array u8 (2048)) *b2048*)
         (type (simple-array u8 (4096)) *b4096*)
         (type (simple-array u8 (16384)) *b16384*))
(defparameter *b2048* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *b4096* (make-array 4096 :element-type 'u8 :initial-element 0))
(defparameter *b16384* (make-array 16384 :element-type 'u8 :initial-element 0))

(defun fill-wrong-mac (buf)
  ;; Unicast frame addressed to 02:99:99:99:99:99 (not any card's MAC)
  (setf (aref buf 0) #x02 (aref buf 1) #x99 (aref buf 2) #x99
        (aref buf 3) #x99 (aref buf 4) #x99 (aref buf 5) #x99
        (aref buf 12) #x08 (aref buf 13) #x00))

(defun run-all-card-rx-tests ()
  (host-wmem-reserve 36)
  (fill-wrong-mac *b2048*)
  (fill-wrong-mac *b4096*)
  (fill-wrong-mac *b16384*)
  ;; Verify all 9 Ethernet cards registered via DEFINE-NET-CARD
  (check "all 9 cards registered" (= (length (net-card-list)) 9) t)
  ;; 1. E1000
  (let ((e (make-e1000)))
    (e1000-reset e)
    (e1000-set-mac e #x02 #x58 #x53 0 0 1)
    (check "e1000 runt -> 1 (drop)" (e1000-receive e *b16384* 4) 1)
    (check "e1000 RX off -> 0 (keep)" (e1000-receive e *b16384* 60) 0)
    (e1000-write e #x2808 128 #xFFFFFFFF) ; RDLEN = 128
    (e1000-write e #x0100 #x02 #xFFFFFFFF) ; RCTL.EN = 1
    (check "e1000 wrong MAC -> 1 (drop)" (e1000-receive e *b16384* 60) 1))
  ;; 2. RTL8139
  (let ((r (make-rtl8139)))
    (rtl8139-reset r)
    (rtl8139-set-mac r #x02 #x58 #x53 0 0 1)
    (check "rtl8139 runt -> 1 (drop)" (rtl8139-receive r *b4096* 4) 1)
    (check "rtl8139 RX off -> 0 (keep)" (rtl8139-receive r *b4096* 60) 0)
    (rtl8139-write r #x44 #x0A #xFFFFFFFF) ; RCR = APM | AB
    (rtl8139-write-part r #x37 1 #x08)     ; CR.RE = 1
    (check "rtl8139 wrong MAC -> 1 (drop)" (rtl8139-receive r *b4096* 60) 1))
  ;; 3. PCnet
  (let ((p (make-pcnet)))
    (pcnet-reset p)
    (pcnet-set-mac p #x02 #x58 #x53 0 0 1)
    (check "pcnet runt -> 1 (drop)" (pcnet-receive p *b4096* 4) 1)
    (check "pcnet RX off -> 0 (keep)" (pcnet-receive p *b4096* 60) 0)
    (setf (aref (dev.net.pcnet::pcnet-csr p) 0) #x20 (dev.net.pcnet::pcnet-rlen p) 4) ; RXON=1, rlen=4
    (check "pcnet wrong MAC -> 1 (drop)" (pcnet-receive p *b4096* 60) 1))
  ;; 4. NE2000
  (let ((n (make-ne2000)))
    (ne2000-reset n)
    (ne2000-set-mac n #x02 #x58 #x53 0 0 1)
    (check "ne2000 runt -> 1 (drop)" (ne2000-receive n *b2048* 4) 1)
    (check "ne2000 RX off -> 0 (keep)" (ne2000-receive n *b2048* 60) 0)
    (setf (dev.net.ne2000::ne2000-cr n) #x02 (dev.net.ne2000::ne2000-rcr n) #x04) ; CR.STA=1, RCR.AB=1
    (check "ne2000 wrong MAC -> 1 (drop)" (ne2000-receive n *b2048* 60) 1)
    (setf (dev.net.ne2000::ne2000-rcr n) #x20) ; RCR.MON monitor mode
    (check "ne2000 monitor mode -> 1 (drop)" (ne2000-receive n *b2048* 60) 1))
  ;; 5. VirtIO-net
  (let ((v (make-vio)))
    (virtnet-setup v +vio-rev-12+)
    (vio-mmio-init v 2)
    (vio-memory v #x10000 #x40000)
    (virtnet-set-mac v #x02 #x58 #x53 0 0 1)
    (check "virtnet runt -> 1 (drop)" (virtnet-receive v *b4096* 4) 1)
    (check "virtnet not live -> 0 (keep)" (virtnet-receive v *b4096* 60) 0)
    ;; Bring up VERSION_1 + queue 0 ready (with 0 avail descriptors)
    (vio-mmio-write v #x70 3 #xFFFFFFFF)
    (vio-mmio-write v #x24 1 #xFFFFFFFF)
    (vio-mmio-write v #x20 1 #xFFFFFFFF)
    (vio-mmio-write v #x70 11 #xFFFFFFFF)
    (vio-mmio-write v #x30 0 #xFFFFFFFF)
    (vio-mmio-write v #x38 16 #xFFFFFFFF)
    (vio-mmio-write v #x80 #x10000 #xFFFFFFFF)
    (vio-mmio-write v #x90 #x10200 #xFFFFFFFF)
    (vio-mmio-write v #xA0 #x10400 #xFFFFFFFF)
    (vio-mmio-write v #x44 1 #xFFFFFFFF)
    (vio-mmio-write v #x70 15 #xFFFFFFFF)
    (check "virtnet wrong MAC -> 1 (drop)" (virtnet-receive v *b4096* 60) 1)
    ;; Matching MAC with empty RX avail ring -> 0 (no buffer now, keep!)
    (setf (aref *b4096* 0) #x02 (aref *b4096* 1) #x58 (aref *b4096* 2) #x53
          (aref *b4096* 3) 0 (aref *b4096* 4) 0 (aref *b4096* 5) 1)
    (check "virtnet empty RX ring -> 0 (keep)" (virtnet-receive v *b4096* 60) 0))
  ;; 6. DEQNA
  (let ((q (make-deqna)))
    (deqna-reset q)
    (deqna-set-mac q #x02 #x58 #x53 0 0 1)
    (check "deqna runt -> 1 (drop)" (deqna-receive q *b2048* 4) 1)
    (check "deqna RX off -> 0 (keep)" (deqna-receive q *b2048* 60) 0)
    (setf (dev.net.deqna::deqna-csr q) #x01) ; RE=1, RL=0
    (check "deqna wrong MAC -> 1 (drop)" (deqna-receive q *b2048* 60) 1))
  ;; 7. DEUNA
  (let ((u (make-deuna)))
    (deuna-reset u)
    (deuna-set-mac u #x02 #x58 #x53 0 0 1)
    (check "deuna runt -> 1 (drop)" (deuna-receive u *b2048* 4) 1)
    (check "deuna RX off -> 0 (keep)" (deuna-receive u *b2048* 60) 0)
    (setf (dev.net.deuna::deuna-state u) dev.net.deuna::+st-run+ (dev.net.deuna::deuna-rdr-len u) 4)
    (check "deuna wrong MAC -> 1 (drop)" (deuna-receive u *b2048* 60) 1))
  ;; 8. NI (SGEC) & DEBNA
  (let ((ni (make-ni))
        (db (make-debna)))
    (ni-reset ni)
    (ni-set-mac ni #x02 #x58 #x53 0 0 1)
    (check "ni runt -> 1 (drop)" (ni-receive ni *b2048* 4) 1)
    (check "ni RX off -> 0 (keep)" (ni-receive ni *b2048* 60) 0)
    (setf (aref (dev.net.ni::ni-csr ni) 6) #x400 (dev.net.ni::ni-rx-cur ni) #x1000) ; SR=1
    (check "ni wrong MAC -> 1 (drop)" (ni-receive ni *b2048* 60) 1)
    (debna-reset db)
    (debna-set-mac db #x02 #x58 #x53 0 0 1)
    (check "debna runt -> 1 (drop)" (debna-receive db *b2048* 4) 1)
    (check "debna RX off -> 0 (keep)" (debna-receive db *b2048* 60) 0)))

(run-all-card-rx-tests)
