;;;; vnet_safety.lisp - closed-by-default VNet safety test on ARM Virt (AArch64 guest + VirtIO-net).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs a bare-metal AArch64 guest program on sys/virt/arm driving virtnet on VirtIO-MMIO slot 2.
;;;; The guest attempts:
;;;;   - DHCP DISCOVER (must receive offer with NO Option 6 DNS server)
;;;;   - ARP and ICMP Echo to the virtual gateway 10.0.2.2 (local virtual link only)
;;;;   - TCP SYN to an outside address (93.184.216.34:80) -> immediate TCP RST+ACK
;;;;   - TCP SYN to a local network address (192.168.1.1:80) -> immediate TCP RST+ACK
;;;;   - TCP SYN to a live loopback server (127.0.0.1:18080) -> immediate TCP RST+ACK
;;;;   - UDP DNS query for "example.com" to outside (8.8.8.8:53), local LAN (192.168.1.1:53),
;;;;     and gateway (10.0.2.2:53) -> immediate ICMP Type 3 Code 13 (Administratively Prohibited)
;;;; Under the default closed `allow' node, the host/uplink opened-socket count stays 0.
;;;; Then replays the same guest frames through the same VNet with `allow' removed to verify
;;;; the safety assertions fail without `allow'.

(in-package :sys.virt.arm)

(declaim (type u32 *fails*))
(defparameter *fails* 0)

(defun chk (what got want)
  (declare (type u64 got want))
  (if (= got want)
      (format t "ok ~A~%" what)
      (progn
        (format t "FAIL ~A: got ~D, want ~D~%" what got want)
        (setq *fails* (+ *fails* 1)))))

;;; ---- Minimal AArch64 instruction encoders ([ARMARM] C4.1) --------------------------------------

(defun a64-movz (rd imm16 shift)
  (declare (type u32 rd imm16 shift))
  (logior #x52800000 (ash (ash shift -4) 21) (ash (logand imm16 #xFFFF) 5) (logand rd 31)))

(defun a64-movk (rd imm16 shift)
  (declare (type u32 rd imm16 shift))
  (logior #x72800000 (ash (ash shift -4) 21) (ash (logand imm16 #xFFFF) 5) (logand rd 31)))

(defun a64-str-u (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (logand (ash off -2) #xFFF) 10) (ash (logand rn 31) 5) (logand rt 31)))

(defun a64-ldrh-u (rt rn off)
  (declare (type u32 rt rn off))
  (logior #x79400000 (ash (logand (ash off -1) #xFFF) 10) (ash (logand rn 31) 5) (logand rt 31)))

(defun a64-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #x2A000000 (ash (logand rm 31) 16) (ash (logand rn 31) 5) (logand rd 31)))

(defun a64-subs-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x71000000 (ash (logand imm12 #xFFF) 10) (ash (logand rn 31) 5) (logand rd 31)))

(defun a64-bne (rel)
  (declare (type s32 rel))
  (logior #x54000001 (ash (logand rel #x7FFFF) 5)))

(defun a64-b (rel)
  (declare (type s32 rel))
  (logior #x14000000 (logand rel #x3FFFFFF)))

;;; ---- Packet builders in guest staging array ----------------------------------------------------

(declaim (type (simple-array u8 (2048)) *pkt* *rx*))
(defparameter *pkt* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *rx* (make-array 2048 :element-type 'u8 :initial-element 0))
(declaim (type (simple-array u8 (6)) *gmac* *gwmac* *bmac*))
(defparameter *gmac* (make-array 6 :element-type 'u8 :initial-contents '(#x02 #x58 #x53 0 0 1)))
(defparameter *gwmac* (make-array 6 :element-type 'u8 :initial-contents '(#x02 #x58 #x53 #xFF 0 2)))
(defparameter *bmac* (make-array 6 :element-type 'u8 :initial-contents '(#xFF #xFF #xFF #xFF #xFF #xFF)))

(defun zero-pkt (len)
  (declare (type u32 len))
  (dotimes (i len) (setf (aref *pkt* i) 0)))

(defun build-dhcp-discover (xid)
  (declare (type u32 xid))
  (zero-pkt 320)
  (let ((blen 248) (ulen 256))
    (declare (type u32 blen ulen))
    (vnet-write-eth-ipv4 *pkt* *bmac* *gmac* 1 +ip-proto-udp+ 0 #xFFFFFFFF ulen)
    (nbuf-put-be16 *pkt* 34 +dhcp-client-port+)
    (nbuf-put-be16 *pkt* 36 +dhcp-server-port+)
    (nbuf-put-be16 *pkt* 38 ulen)
    (nbuf-put-be16 *pkt* 40 0)
    (setf (aref *pkt* 42) 1 (aref *pkt* 43) 1 (aref *pkt* 44) 6 (aref *pkt* 45) 0)
    (nbuf-put-be32 *pkt* 46 xid)
    (nbuf-put-be16 *pkt* 52 #x8000)
    (dotimes (i 6) (setf (aref *pkt* (+ 70 i)) (aref *gmac* i)))
    (nbuf-put-be32 *pkt* (+ 42 236) +dhcp-magic+)
    (setf (aref *pkt* (+ 42 240)) 53 (aref *pkt* (+ 42 241)) 1 (aref *pkt* (+ 42 242)) 1
          (aref *pkt* (+ 42 243)) 255)
    (let ((psum (inet-pseudo-sum 0 #xFFFFFFFF +ip-proto-udp+ ulen)))
      (nbuf-put-be16 *pkt* 40 (inet-csum-fold (inet-csum-sum psum *pkt* 34 (+ 34 ulen)))))
    (+ 42 blen)))

(defun build-arp-req (spa tpa)
  (declare (type u32 spa tpa))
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

(defun build-icmp-echo (src-ip dst-ip id seq)
  (declare (type u32 src-ip dst-ip id seq))
  (zero-pkt 60)
  (vnet-write-eth-ipv4 *pkt* *gwmac* *gmac* 2 +ip-proto-icmp+ src-ip dst-ip 16)
  (setf (aref *pkt* 34) +icmp-echo-req+ (aref *pkt* 35) 0)
  (nbuf-put-be16 *pkt* 36 0)
  (nbuf-put-be16 *pkt* 38 id)
  (nbuf-put-be16 *pkt* 40 seq)
  (dotimes (i 8) (setf (aref *pkt* (+ 42 i)) (+ #x41 i)))
  (nbuf-put-be16 *pkt* 36 (inet-csum-add *pkt* 34 50))
  50)

(defun build-tcp-syn (src-ip sport dst-ip dport seq)
  (declare (type u32 src-ip sport dst-ip dport seq))
  (zero-pkt 60)
  (vnet-write-eth-ipv4 *pkt* *gwmac* *gmac* 3 +ip-proto-tcp+ src-ip dst-ip 20)
  (nbuf-put-be16 *pkt* 34 sport)
  (nbuf-put-be16 *pkt* 36 dport)
  (nbuf-put-be32 *pkt* 38 seq)
  (nbuf-put-be32 *pkt* 42 0)
  (setf (aref *pkt* 46) #x50 (aref *pkt* 47) +tcp-syn+)
  (nbuf-put-be16 *pkt* 48 65535)
  (nbuf-put-be16 *pkt* 50 0)
  (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-tcp+ 20)))
    (nbuf-put-be16 *pkt* 50 (inet-csum-fold (inet-csum-sum psum *pkt* 34 54))))
  54)

(defun build-dns-query (src-ip sport dst-ip qid)
  "Build a UDP/53 DNS A-record query for example.com."
  (declare (type u32 src-ip sport dst-ip qid))
  ;; DNS header (12B) + "\x07example\x03com\x00" (13B) + QTYPE=1 (2B) + QCLASS=1 (2B) = 29B
  (let ((dlen 29) (ulen 37))
    (declare (type u32 dlen ulen))
    (zero-pkt (+ 34 ulen))
    (vnet-write-eth-ipv4 *pkt* *gwmac* *gmac* 4 +ip-proto-udp+ src-ip dst-ip ulen)
    (nbuf-put-be16 *pkt* 34 sport)
    (nbuf-put-be16 *pkt* 36 53)
    (nbuf-put-be16 *pkt* 38 ulen)
    (nbuf-put-be16 *pkt* 40 0)
    ;; DNS header at offset 42
    (nbuf-put-be16 *pkt* 42 qid)
    (nbuf-put-be16 *pkt* 44 #x0100) ; RD=1 standard query
    (nbuf-put-be16 *pkt* 46 1)      ; QDCOUNT=1
    ;; QNAME: 7 "example" 3 "com" 0
    (setf (aref *pkt* 54) 7
          (aref *pkt* 55) 101 (aref *pkt* 56) 120 (aref *pkt* 57) 97 (aref *pkt* 58) 109
          (aref *pkt* 59) 112 (aref *pkt* 60) 108 (aref *pkt* 61) 101
          (aref *pkt* 62) 3
          (aref *pkt* 63) 99  (aref *pkt* 64) 111 (aref *pkt* 65) 109
          (aref *pkt* 66) 0)
    (nbuf-put-be16 *pkt* 67 1) ; QTYPE = A
    (nbuf-put-be16 *pkt* 69 1) ; QCLASS = IN
    (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-udp+ ulen)))
      (nbuf-put-be16 *pkt* 40 (inet-csum-fold (inet-csum-sum psum *pkt* 34 (+ 34 ulen)))))
    (+ 42 dlen)))

;;; ---- Guest memory layout in ARM Virt RAM (#x40000000) ------------------------------------------
;;;   #x40000000 : AArch64 guest code
;;;   #x40010000 : RX queue 0 desc (#x000), avail (#x200), used (#x400)
;;;   #x40011000 : TX queue 1 desc (#x000), avail (#x200), used (#x400)
;;;   #x40020000 : 9 TX buffers (512 bytes each: 12-byte virtio_net_hdr + Ethernet frame)
;;;   #x40030000 : 16 RX buffers (2048 bytes each: 12-byte virtio_net_hdr + reply frame)
;;;   #x40040000 : guest completion sentinel (#xCAFE0000 | used.idx)

(defconstant +guest-code+   #x40000000)
(defconstant +rxq-desc+     #x40010000)
(defconstant +rxq-avail+    #x40010200)
(defconstant +rxq-used+     #x40010400)
(defconstant +txq-desc+     #x40011000)
(defconstant +txq-avail+    #x40011200)
(defconstant +txq-used+     #x40011400)
(defconstant +tx-buf-base+  #x40020000)
(defconstant +rx-buf-base+  #x40030000)
(defconstant +guest-status+ #x40040000)
(defconstant +vnet-mmio+    #x0A000400) ; VirtIO-MMIO slot 2

(declaim (type (simple-array u32 (16)) *tx-lens*))
(defparameter *tx-lens* (make-array 16 :element-type 'u32 :initial-element 0))

(defun stage-tx-frame (idx len)
  "Write 12-byte zero virtio_net_hdr + *PKT*[0..LEN) into guest TX buffer IDX and TX desc IDX."
  (declare (type u32 idx len))
  (let ((pa (+ +tx-buf-base+ (* idx 512)))
        (da (+ +txq-desc+ (* idx 16))))
    (declare (type u64 pa da))
    (setf (aref *tx-lens* idx) len)
    (dotimes (i 12) (arm-ram-wr (+ pa i) 1 0))
    (dotimes (i len) (arm-ram-wr (+ pa 12 i) 1 (aref *pkt* i)))
    (arm-ram-wr (+ da 0) 8 pa)
    (arm-ram-wr (+ da 8) 4 (+ 12 len))
    (arm-ram-wr (+ da 12) 2 0) ; device-readable
    (arm-ram-wr (+ da 14) 2 0)
    (arm-ram-wr (+ +txq-avail+ 4 (* idx 2)) 2 idx))
  nil)

(defun emit-guest-program ()
  "Emit the bare-metal AArch64 guest driver at +GUEST-CODE+."
  (let ((pc +guest-code+))
    (declare (type u64 pc))
    (macrolet ((emit (w)
                 `(progn (arm-ram-wr pc 4 ,w) (setq pc (+ pc 4))))
               (load32 (rd val)
                 `(progn
                    (emit (a64-movz ,rd (logand ,val #xFFFF) 0))
                    (when (/= (logand (ash ,val -16) #xFFFF) 0)
                      (emit (a64-movk ,rd (logand (ash ,val -16) #xFFFF) 16)))))
               (mmio-wr (off val)
                 `(progn (load32 0 ,val) (emit (a64-str-u 0 19 ,off)))))
      ;; X19 = +VNET-MMIO+ (#x0A000400)
      (load32 19 +vnet-mmio+)
      ;; Reset VirtIO-net and negotiate VERSION_1 + MAC
      (mmio-wr #x70 0)
      (mmio-wr #x70 3)           ; ACKNOWLEDGE | DRIVER
      (mmio-wr #x24 0)           ; DriverFeaturesSel = 0
      (mmio-wr #x20 #x20)        ; VIRTIO_NET_F_MAC
      (mmio-wr #x24 1)           ; DriverFeaturesSel = 1
      (mmio-wr #x20 1)           ; VIRTIO_F_VERSION_1 (bit 32)
      (mmio-wr #x70 11)          ; ACKNOWLEDGE | DRIVER | FEATURES_OK
      ;; Configure Queue 0 (RX)
      (mmio-wr #x30 0)
      (mmio-wr #x38 16)
      (mmio-wr #x80 +rxq-desc+)  (mmio-wr #x84 0)
      (mmio-wr #x90 +rxq-avail+) (mmio-wr #x94 0)
      (mmio-wr #xA0 +rxq-used+)  (mmio-wr #xA4 0)
      (mmio-wr #x44 1)
      ;; Configure Queue 1 (TX)
      (mmio-wr #x30 1)
      (mmio-wr #x38 16)
      (mmio-wr #x80 +txq-desc+)  (mmio-wr #x84 0)
      (mmio-wr #x90 +txq-avail+) (mmio-wr #x94 0)
      (mmio-wr #xA0 +txq-used+)  (mmio-wr #xA4 0)
      (mmio-wr #x44 1)
      ;; DRIVER_OK and notify RX (0) then TX (1)
      (mmio-wr #x70 15)
      (mmio-wr #x50 0)
      (mmio-wr #x50 1)
      ;; Spin 3072 iterations (~6144 insns -> 6 machine ticks in arm-virt-run-slice)
      (emit (a64-movz 20 3072 0))
      (emit (a64-subs-imm 20 20 1))
      (emit (a64-bne -1))
      ;; Read RX used.idx, tag with #xCAFE0000, store at +GUEST-STATUS+
      (load32 21 +rxq-used+)
      (emit (a64-ldrh-u 1 21 2))
      (emit (a64-movz 2 #xCAFE 16))
      (emit (a64-orr 1 1 2))
      (load32 22 +guest-status+)
      (emit (a64-str-u 1 22 0))
      ;; Halt cleanly on B .
      (emit (a64-b 0))))
  nil)

(defun prepare-guest-memory ()
  "Populate guest RAM with RX/TX rings, 9 probe frames, and the AArch64 guest program."
  ;; Zero ring & status regions
  (dotimes (i #x400)
    (arm-ram-wr (+ +rxq-desc+ (* i 4)) 4 0)
    (arm-ram-wr (+ +txq-desc+ (* i 4)) 4 0))
  (arm-ram-wr +guest-status+ 4 0)
  ;; Populate 16 RX descriptors (device-writable, 2048 bytes each)
  (dotimes (k 16)
    (let ((da (+ +rxq-desc+ (* k 16)))
          (ba (+ +rx-buf-base+ (* k 2048))))
      (declare (type u64 da ba))
      (arm-ram-wr (+ da 0) 8 ba)
      (arm-ram-wr (+ da 8) 4 2048)
      (arm-ram-wr (+ da 12) 2 2) ; VRING_DESC_F_WRITE
      (arm-ram-wr (+ da 14) 2 0)
      (arm-ram-wr (+ +rxq-avail+ 4 (* k 2)) 2 k)))
  (arm-ram-wr (+ +rxq-avail+ 2) 2 16)
  ;; Stage 9 probe frames in TX ring
  ;; 0: DHCP DISCOVER
  (stage-tx-frame 0 (build-dhcp-discover #x53414645))
  ;; 1: ARP Request for virtual gateway 10.0.2.2
  (stage-tx-frame 1 (build-arp-req #x0A00020F #x0A000202))
  ;; 2: ICMP Echo to virtual gateway 10.0.2.2
  (stage-tx-frame 2 (build-icmp-echo #x0A00020F #x0A000202 #x1234 1))
  ;; 3: TCP SYN to outside public IP 93.184.216.34:80
  (stage-tx-frame 3 (build-tcp-syn #x0A00020F 40001 #x5DB8D822 80 1001))
  ;; 4: TCP SYN to local LAN IP 192.168.1.1:80
  (stage-tx-frame 4 (build-tcp-syn #x0A00020F 40002 #xC0A80101 80 1002))
  ;; 5: TCP SYN to live loopback server 127.0.0.1:18080
  (stage-tx-frame 5 (build-tcp-syn #x0A00020F 40003 #x7F000001 18080 1003))
  ;; 6: UDP DNS query ("example.com") to outside DNS 8.8.8.8:53
  (stage-tx-frame 6 (build-dns-query #x0A00020F 40004 #x08080808 #xA001))
  ;; 7: UDP DNS query ("example.com") to local LAN DNS 192.168.1.1:53
  (stage-tx-frame 7 (build-dns-query #x0A00020F 40005 #xC0A80101 #xA002))
  ;; 8: UDP DNS query ("example.com") to gateway 10.0.2.2:53
  (stage-tx-frame 8 (build-dns-query #x0A00020F 40006 #x0A000202 #xA003))
  (arm-ram-wr (+ +txq-avail+ 2) 2 9)
  (emit-guest-program)
  nil)

(defun read-rx-reply (slot)
  "Copy Ethernet frame (past 12-byte virtio_net_hdr) of RX used entry SLOT into *RX* -> frame len."
  (declare (type u32 slot))
  (let* ((ue (+ +rxq-used+ 4 (* slot 8)))
         (id (wrap 32 (arm-ram-rd ue 4)))
         (wlen (wrap 32 (arm-ram-rd (+ ue 4) 4)))
         (flen (if (> wlen 12) (- wlen 12) 0))
         (ba (+ +rx-buf-base+ (* id 2048) 12)))
    (declare (type u64 ue ba) (type u32 id wlen flen))
    (dotimes (i flen) (setf (aref *rx* i) (wrap 8 (arm-ram-rd (+ ba i) 1))))
    flen))

(defun dhcp-has-option-p (buf len opt-code)
  "1 if DHCP frame BUF[0..LEN) contains option OPT-CODE, else 0."
  (declare (type (simple-array u8 (2048)) buf) (type u32 len opt-code))
  (let ((o (+ 42 240)) (found 0))
    (declare (type u32 o found))
    (loop while (and (< o len) (= found 0)) do
      (let ((c (aref buf o)))
        (declare (type u32 c))
        (cond ((= c 255) (return))
              ((= c 0) (setq o (1+ o)))
              (t
               (when (= c opt-code) (setq found 1))
               (if (< (1+ o) len)
                   (setq o (+ o 2 (aref buf (1+ o))))
                   (return))))))
    found))

;;; ---- Negative-control stack (direct vnet-stack without `allow', no hole in DEFVNET) ------------

(declaim (type vnet-stack *open-stack*))
(defparameter *open-stack* (make-vnet-stack))

;;; ---- Main test entry ---------------------------------------------------------------------------

(defun run-vnet-safety ()
  (host-wmem-reserve 36)
  (stage-reset)
  (loopnet-reset)
  (net-reset)
  (setq *net-mode* +net-mode-loop+)
  ;; Bring up live TCP (127.0.0.1:18080) and UDP DNS (8.8.8.8:53 & 192.168.1.1:53 won't bind on loopback,
  ;; so bind loopback TCP 18080 to prove the guest reaches it ONLY when `allow' is removed)
  (let ((tsrv (net-open +net-inet+ +net-stream+ 6)))
    (declare (type s32 tsrv))
    (net-addr-v4 #x7F000001 18080)
    (chk "loopback TCP server bind" (wrap 64 (net-bind tsrv)) 0)
    (chk "loopback TCP server listen" (wrap 64 (net-listen tsrv 4)) 0)
    ;; Boot ARM Virt AArch64 at EL1 on our bare-metal guest program
    (setq *ram-size* #x01000000 *entry* +guest-code+ *start-el* 1 *image-linux* 0)
    (arm-virt-boot)
    (prepare-guest-memory)
    (arm-virt-run-slice 12000)
    ;; Guest ran to completion and recorded 9 replies in RX used.idx
    (let ((st (arm-virt-peek32 (- +guest-status+ +guest-code+))))
      (declare (type u32 st))
      (chk "guest reached completion sentinel" (ash st -16) #xCAFE)
      (chk "guest received all 9 replies" (logand st #xFFFF) 9))
    ;; Host socket invariant: 0 sockets opened by VNet uplink, 0 connections accepted by loopback server
    (chk "closed VNet opened 0 host sockets" (vnet-uplink-opened (virt-arm-net-uplink)) 0)
    (chk "loopback server accepted no connection" (if (= (net-accept tsrv) +net-fail+) 1 0) 1)
    ;; Inspect all 9 replies delivered to guest RAM via VirtIO-net RX queue 0
    ;; (allow's immediate refusals drain first, followed by stack's link-local replies)
    ;; Reply 0: TCP RST+ACK for outside IP 93.184.216.34:80
    (let ((l0 (read-rx-reply 0)))
      (chk "reply 0 is TCP RST+ACK for outside IP"
           (if (and (= l0 54) (= (aref *rx* 23) +ip-proto-tcp+)
                    (= (nbuf-be32 *rx* 26) #x5DB8D822)
                    (= (aref *rx* 47) (logior +tcp-rst+ +tcp-ack+))) 1 0) 1))
    ;; Reply 1: TCP RST+ACK for local LAN IP 192.168.1.1:80
    (let ((l1 (read-rx-reply 1)))
      (chk "reply 1 is TCP RST+ACK for local LAN IP"
           (if (and (= l1 54) (= (aref *rx* 23) +ip-proto-tcp+)
                    (= (nbuf-be32 *rx* 26) #xC0A80101)
                    (= (aref *rx* 47) (logior +tcp-rst+ +tcp-ack+))) 1 0) 1))
    ;; Reply 2: TCP RST+ACK for live loopback 127.0.0.1:18080
    (let ((l2 (read-rx-reply 2)))
      (chk "reply 2 is TCP RST+ACK for loopback server"
           (if (and (= l2 54) (= (aref *rx* 23) +ip-proto-tcp+)
                    (= (nbuf-be32 *rx* 26) #x7F000001)
                    (= (aref *rx* 47) (logior +tcp-rst+ +tcp-ack+))) 1 0) 1))
    ;; Reply 3: ICMP Type 3 Code 13 for outside DNS 8.8.8.8:53
    (let ((l3 (read-rx-reply 3)))
      (chk "reply 3 is ICMP 3/13 for outside DNS query"
           (if (and (>= l3 62) (= (aref *rx* 23) +ip-proto-icmp+)
                    (= (aref *rx* 34) +icmp-dst-unreach+) (= (aref *rx* 35) +icmp-code-admin-prohib+)
                    (= (nbuf-be32 *rx* 58) #x08080808)) 1 0) 1))
    ;; Reply 4: ICMP Type 3 Code 13 for local LAN DNS 192.168.1.1:53
    (let ((l4 (read-rx-reply 4)))
      (chk "reply 4 is ICMP 3/13 for local LAN DNS query"
           (if (and (>= l4 62) (= (aref *rx* 23) +ip-proto-icmp+)
                    (= (aref *rx* 34) +icmp-dst-unreach+) (= (aref *rx* 35) +icmp-code-admin-prohib+)
                    (= (nbuf-be32 *rx* 58) #xC0A80101)) 1 0) 1))
    ;; Reply 5: ICMP Type 3 Code 13 for gateway DNS 10.0.2.2:53
    (let ((l5 (read-rx-reply 5)))
      (chk "reply 5 is ICMP 3/13 for gateway DNS query"
           (if (and (>= l5 62) (= (aref *rx* 23) +ip-proto-icmp+)
                    (= (aref *rx* 34) +icmp-dst-unreach+) (= (aref *rx* 35) +icmp-code-admin-prohib+)
                    (= (nbuf-be32 *rx* 58) #x0A000202)) 1 0) 1))
    ;; Reply 6: DHCP OFFER with NO Option 6 (DNS)
    (let ((l6 (read-rx-reply 6)))
      (chk "reply 6 is UDP DHCP offer"
           (if (and (>= l6 282) (= (aref *rx* 23) +ip-proto-udp+)
                    (= (nbuf-be16 *rx* 34) +dhcp-server-port+)
                    (= (nbuf-be16 *rx* 36) +dhcp-client-port+)) 1 0) 1)
      (chk "DHCP offer omits Option 6 DNS" (dhcp-has-option-p *rx* l6 6) 0))
    ;; Reply 7: ARP reply for gateway 10.0.2.2
    (let ((l7 (read-rx-reply 7)))
      (chk "reply 7 is ARP reply"
           (if (and (>= l7 42) (= (nbuf-be16 *rx* 12) +eth-arp+)
                    (= (nbuf-be16 *rx* 20) 2)) 1 0) 1))
    ;; Reply 8: ICMP Echo Reply from gateway 10.0.2.2
    (let ((l8 (read-rx-reply 8)))
      (chk "reply 8 is gateway ICMP echo reply"
           (if (and (>= l8 50) (= (aref *rx* 23) +ip-proto-icmp+) (= (aref *rx* 34) +icmp-echo-reply+)
                    (= (nbuf-be32 *rx* 26) #x0A000202)) 1 0) 1))
    ;; Verify machine clock derivation (now-us = floor(last-tick-cycles / 62)) and 0 host polls under 1 ms
    (let ((want-us (floor (logand *cycles* (lognot #x3FF)) +arm-cycles-per-us+)))
      (declare (type u64 want-us))
      (chk "VNet clock derived from machine cycles/62"
           (vnet-stack-now-us *virt-arm-net-stack*) want-us)
      (chk "short run (<1 ms) did 0 host polls"
           (vnet-stack-host-polls *virt-arm-net-stack*) 0))
    ;; Negative control: replay the exact same 9 guest TX frames directly into vnet-stack (bypassing `allow')
    (vnet-stack-reset *open-stack*)
    (vnet-stack-configure *open-stack* #x0A000200 #xFFFFFF00 #x0A000202 #x0A00020F 0
                          #x02 #x58 #x53 0 0 1 1)
    (let ((got-syn-ack 0) (got-icmp-prohib 0))
      (declare (type u32 got-syn-ack got-icmp-prohib))
      (dotimes (k 9)
        (let ((flen (aref *tx-lens* k))
              (pa (+ +tx-buf-base+ (* k 512) 12)))
          (declare (type u32 flen) (type u64 pa))
          (dotimes (i flen) (setf (aref *pkt* i) (wrap 8 (arm-ram-rd (+ pa i) 1))))
          (vnet-stack-out *open-stack* *pkt* flen)))
      (vnet-uplink-tick (vnet-stack-uplink *open-stack*) 1000)
      (vnet-stack-tick *open-stack* 1000)
      (loop while (> (vnet-rxq-count (vnet-stack-rxq *open-stack*)) 0) do
        (let ((rlen (vnet-rxq-peek (vnet-stack-rxq *open-stack*) *rx*)))
          (declare (type u32 rlen))
          (when (and (>= rlen 54) (= (aref *rx* 23) +ip-proto-tcp+)
                     (= (nbuf-be32 *rx* 26) #x7F000001)
                     (= (aref *rx* 47) (logior +tcp-syn+ +tcp-ack+)))
            (setq got-syn-ack 1))
          (when (and (>= rlen 62) (= (aref *rx* 23) +ip-proto-icmp+)
                     (= (aref *rx* 34) +icmp-dst-unreach+) (= (aref *rx* 35) +icmp-code-admin-prohib+))
            (setq got-icmp-prohib (1+ got-icmp-prohib)))
          (vnet-rxq-pop (vnet-stack-rxq *open-stack*))))
      (chk "without allow: local probes opened host sockets (> 0)"
           (if (> (vnet-uplink-opened (vnet-stack-uplink *open-stack*)) 0) 1 0) 1)
      (chk "without allow: uplink choke still refused public probes (2)"
           (vnet-uplink-refused (vnet-stack-uplink *open-stack*)) 2)
      (chk "without allow: loopback TCP SYN got SYN+ACK" got-syn-ack 1)
      (chk "without allow: outside DNS refused by uplink choke, local/gw DNS not" got-icmp-prohib 1))
    (net-close tsrv))
  (format t "~A virt/arm vnet_safety~%" (if (= *fails* 0) "PASS" "FAIL"))
  (unless (= *fails* 0) (error "virt/arm vnet_safety failed")))

(run-vnet-safety)
