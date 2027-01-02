;;;; netstack.lisp - emulated L2/IPv4 TCP/IP stack node and uplink node over lib:net.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements the `stack' and `uplink' nodes of a VNet (docs/systems/vnet.md,
;;;; issue #6913):
;;;;   - Shared Internet one's-complement checksum (INET-CSUM-FOLD / INET-CSUM-ADD,
;;;;     lifted from src/dev/net/e1000/e1000.lisp).
;;;;   - Ethernet II framing with optional 802.1Q VLAN tag (up to 1522 bytes inside
;;;;     2048-byte frame buffers).
;;;;   - Shared refusal frame builders: TCP RST (RFC 9293 §3.5.2) and ICMP Type 3
;;;;     Code 13 Administratively Prohibited (RFC 1812 §5.2.7.1).
;;;;   - ARP for the virtual gateway (RFC 826).
;;;;   - ICMP Echo to the virtual gateway only (RFC 792).
;;;;   - DHCP server giving an IPv4 lease, subnet mask and gateway, and NO DNS
;;;;     server by default (RFC 2131 / RFC 2132).
;;;;   - UDP flows and TCP connections terminated on the console's side, bridged to
;;;;     lib:net sockets (loopnet or nethost) through the `uplink' node.
;;;;   - Named inbound TCP forwards bound strictly on 127.0.0.1:HOSTPORT.
;;;;
;;;; Every node exposes the same three-step signature:
;;;;   (NODE-out n buf len)  -> 1 pass / 0 consumed or refused
;;;;   (NODE-in  n buf len)  -> 1 taken / 0 not now
;;;;   (NODE-tick n us)      -> nil (called once per machine tick, never in MMIO)

(in-package :lib)

;;; ---- Frame & protocol constants ----------------------------------------------------------------

(defconstant +vnet-buf-size+  2048)
(defconstant +vnet-frame-min+ 14)
(defconstant +vnet-frame-max+ 1522)        ; Ethernet II + optional 802.1Q tag
(defconstant +vnet-rxq-slots+ 32)          ; power-of-two node RX queue depth
(defconstant +vnet-rxq-mask+  31)
(defconstant +vnet-rxq-bytes+ (* +vnet-rxq-slots+ +vnet-buf-size+))

(defconstant +eth-ipv4+ #x0800)
(defconstant +eth-arp+  #x0806)
(defconstant +eth-vlan+ #x8100)

(defconstant +ip-proto-icmp+ 1)
(defconstant +ip-proto-tcp+  6)
(defconstant +ip-proto-udp+  17)

(defconstant +icmp-echo-reply+        0)
(defconstant +icmp-dst-unreach+       3)
(defconstant +icmp-echo-req+          8)
(defconstant +icmp-code-admin-prohib+ 13)

(defconstant +tcp-fin+ #x01)
(defconstant +tcp-syn+ #x02)
(defconstant +tcp-rst+ #x04)
(defconstant +tcp-psh+ #x08)
(defconstant +tcp-ack+ #x10)

(defconstant +dhcp-server-port+ 67)
(defconstant +dhcp-client-port+ 68)
(defconstant +dhcp-magic+       #x63825363)
(defconstant +dhcp-discover+    1)
(defconstant +dhcp-offer+       2)
(defconstant +dhcp-request+     3)
(defconstant +dhcp-ack+         5)
(defconstant +dhcp-nak+         6)
(defconstant +dhcp-release+     7)

(defconstant +stack-max-tcp+        16)
(defconstant +stack-max-udp+        16)
(defconstant +stack-max-fwd+        8)
(defconstant +stack-stage-size+     2048)
(defconstant +stack-mss+            1460)
(defconstant +stack-rx-wnd+         16384)
(defconstant +stack-tx-win+         16384)          ; per-TCP unacked send window (power of two)
(defconstant +stack-tx-win-mask+    16383)
(defconstant +stack-tx-buf-bytes+   (* +stack-max-tcp+ +stack-tx-win+))
(defconstant +vnet-host-poll-us+    1000)           ; at most 1 host poll per 1 ms of guest time
(defconstant +stack-fwd-retry-us+   1000000)        ; retry failed forward bind at most once per 1 s
(defconstant +stack-rto-init-us+    200000)         ; initial TCP data retransmit timeout (200 ms)
(defconstant +stack-rto-max-us+     3200000)        ; max TCP data retransmit timeout (3.2 s)
(defconstant +stack-rtx-max+        6)              ; max TCP data retransmits before RST
(defconstant +stack-syn-rtx-base-us+ 1000000)       ; SYN / SYN+ACK retries at 1 s, 2 s, 4 s
(defconstant +stack-syn-rtx-max+    3)
(defconstant +stack-conn-timeout-us+ 15000000)      ; async connect timeout (15 s)
(defconstant +stack-idle-wait-us+   30000000)       ; idle limit for FIN-WAIT / CLOSE-WAIT (30 s)
(defconstant +stack-udp-idle-us+    60000000)       ; idle limit for UDP flows (60 s)

;; TCP connection states
(defconstant +tcp-st-free+        0)
(defconstant +tcp-st-connecting+  1)
(defconstant +tcp-st-syn-rcvd+    2)
(defconstant +tcp-st-syn-sent+    3)
(defconstant +tcp-st-established+ 4)
(defconstant +tcp-st-fin-wait+    5)
(defconstant +tcp-st-close-wait+  6)

;;; ---- Big-endian byte helpers & Internet checksum (RFC 1071) ------------------------------------

(defun nbuf-be16 (buf off)
  (declare (type (simple-array u8 (2048)) buf) (type u32 off))
  (logior (ash (aref buf off) 8) (aref buf (1+ off))))

(defun nbuf-be32 (buf off)
  (declare (type (simple-array u8 (2048)) buf) (type u32 off))
  (logior (ash (aref buf off) 24)
          (ash (aref buf (1+ off)) 16)
          (ash (aref buf (+ off 2)) 8)
          (aref buf (+ off 3))))

(defun nbuf-put-be16 (buf off v)
  (declare (type (simple-array u8 (2048)) buf) (type u32 off v))
  (setf (aref buf off) (logand (ash v -8) #xFF)
        (aref buf (1+ off)) (logand v #xFF))
  nil)

(defun nbuf-put-be32 (buf off v)
  (declare (type (simple-array u8 (2048)) buf) (type u32 off v))
  (setf (aref buf off) (logand (ash v -24) #xFF)
        (aref buf (1+ off)) (logand (ash v -16) #xFF)
        (aref buf (+ off 2)) (logand (ash v -8) #xFF)
        (aref buf (+ off 3)) (logand v #xFF))
  nil)

(defun inet-csum-fold (sum)
  "Fold 32-bit one's-complement accumulator SUM into a 16-bit Internet checksum (RFC 1071).
   Two carry folds reach the fixed point on all u32 inputs (proved with ucas)."
  (declare (type u32 sum))
  (let* ((s1 (+ (logand sum #xFFFF) (ash sum -16)))
         (s2 (+ (logand s1 #xFFFF) (ash s1 -16))))
    (declare (type u32 s1 s2))
    (logand (lognot s2) #xFFFF)))

(defmacro inet-csum-sum (init buf start end)
  "Accumulate big-endian 16-bit words of BUF[START..END) onto u32 INIT (unfolded)."
  (let ((s (gensym "SUM")) (i (gensym "I")) (e (gensym "END")) (b (gensym "BUF")))
    `(let ((,s ,init) (,i ,start) (,e ,end) (,b ,buf))
       (declare (type u32 ,s ,i ,e))
       (loop while (< (1+ ,i) ,e) do
         (setq ,s (wrap 32 (+ ,s (logior (ash (aref ,b ,i) 8) (aref ,b (1+ ,i)))))
               ,i (+ ,i 2)))
       (when (< ,i ,e)
         (setq ,s (wrap 32 (+ ,s (ash (aref ,b ,i) 8)))))
       ,s)))

(defmacro inet-csum-add (buf start end)
  "16-bit one's-complement Internet checksum of BUF[START..END) in big-endian 16-bit words."
  `(inet-csum-fold (inet-csum-sum 0 ,buf ,start ,end)))

(defun inet-pseudo-sum (src-ip dst-ip proto len)
  "Unfolded IPv4 pseudo-header 16-bit word sum for TCP/UDP checksums."
  (declare (type u32 src-ip dst-ip proto len))
  (+ (ash src-ip -16) (logand src-ip #xFFFF)
     (ash dst-ip -16) (logand dst-ip #xFFFF)
     proto len))

(defun vnet-cidr-mask (prefix)
  "32-bit IPv4 subnet mask for CIDR PREFIX in 0..32 (proved with ucas)."
  (declare (type u32 prefix))
  (cond ((= prefix 0) 0)
        ((>= prefix 32) #xFFFFFFFF)
        (t (wrap 32 (ash #xFFFFFFFF (- 32 prefix))))))

(defun vnet-eth-hdr-len (buf len)
  "Ethernet header length (14, or 18 with an 802.1Q VLAN tag), or 0 if truncated."
  (declare (type (simple-array u8 (2048)) buf) (type u32 len))
  (cond ((< len +vnet-frame-min+) 0)
        ((= (nbuf-be16 buf 12) +eth-vlan+)
         (if (>= len 18) 18 0))
        (t 14)))

(defun vnet-eth-type (buf len)
  "Inner EtherType of Ethernet frame BUF[0..LEN), stripping a single 802.1Q tag if present."
  (declare (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((hlen (vnet-eth-hdr-len buf len)))
    (declare (type u32 hlen))
    (if (= hlen 0) 0 (nbuf-be16 buf (- hlen 2)))))

;;; ---- Shared node RX frame queue (frames headed toward the card) --------------------------------

(defstruct (vnet-rxq (:conc-name vnet-rxq-))
  (data (make-array +vnet-rxq-bytes+ :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (65536)))
  (lens (make-array +vnet-rxq-slots+ :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (32)))
  (head 0 :type u32)
  (tail 0 :type u32)
  (count 0 :type u32)
  (dropped 0 :type u64))

(defun vnet-rxq-reset (q)
  (declare (type vnet-rxq q))
  (setf (vnet-rxq-head q) 0 (vnet-rxq-tail q) 0 (vnet-rxq-count q) 0 (vnet-rxq-dropped q) 0)
  nil)

(defun vnet-rxq-push (q buf len)
  "Enqueue frame BUF[0..LEN) into RX queue Q -> 1 queued, 0 dropped."
  (declare (type vnet-rxq q) (type (simple-array u8 (2048)) buf) (type u32 len))
  (when (or (= len 0) (> len +vnet-frame-max+) (>= (vnet-rxq-count q) +vnet-rxq-slots+))
    (setf (vnet-rxq-dropped q) (+ (vnet-rxq-dropped q) 1))
    (return-from vnet-rxq-push 0))
  (let ((base (ash (vnet-rxq-tail q) 11))
        (data (vnet-rxq-data q)))
    (declare (type u32 base) (type (simple-array u8 (65536)) data))
    (dotimes (i len)
      (setf (aref data (+ base i)) (aref buf i)))
    (setf (aref (vnet-rxq-lens q) (vnet-rxq-tail q)) len
          (vnet-rxq-tail q) (logand (+ (vnet-rxq-tail q) 1) +vnet-rxq-mask+)
          (vnet-rxq-count q) (+ (vnet-rxq-count q) 1)))
  1)

(defun vnet-rxq-peek (q dst)
  "Copy head frame of Q into DST without removing it -> frame length, or 0 if empty."
  (declare (type vnet-rxq q) (type (simple-array u8 (2048)) dst))
  (when (= (vnet-rxq-count q) 0) (return-from vnet-rxq-peek 0))
  (let* ((head (vnet-rxq-head q))
         (len (aref (vnet-rxq-lens q) head))
         (base (ash head 11))
         (data (vnet-rxq-data q)))
    (declare (type u32 head len base) (type (simple-array u8 (65536)) data))
    (dotimes (i len)
      (setf (aref dst i) (aref data (+ base i))))
    len))

(defun vnet-rxq-pop (q)
  "Discard head frame of Q after delivery."
  (declare (type vnet-rxq q))
  (when (> (vnet-rxq-count q) 0)
    (setf (vnet-rxq-head q) (logand (+ (vnet-rxq-head q) 1) +vnet-rxq-mask+)
          (vnet-rxq-count q) (- (vnet-rxq-count q) 1)))
  nil)

;;; ---- Shared IPv4 / TCP RST / ICMP Administratively Prohibited builders -------------------------

(defun vnet-write-eth-ipv4 (out dst-mac src-mac ip-id proto src-ip dst-ip payload-len)
  "Write 14-byte Ethernet + 20-byte IPv4 header into OUT, returning IP header offset (14)."
  (declare (type (simple-array u8 (2048)) out)
           (type (simple-array u8 (6)) dst-mac src-mac)
           (type u32 ip-id proto src-ip dst-ip payload-len))
  (dotimes (i 6)
    (setf (aref out i) (aref dst-mac i)
          (aref out (+ 6 i)) (aref src-mac i)))
  (nbuf-put-be16 out 12 +eth-ipv4+)
  ;; IPv4 header at offset 14 (20 bytes)
  (let ((total (+ 20 payload-len)))
    (declare (type u32 total))
    (setf (aref out 14) #x45
          (aref out 15) 0)
    (nbuf-put-be16 out 16 total)
    (nbuf-put-be16 out 18 ip-id)
    (nbuf-put-be16 out 20 #x4000)          ; DF
    (setf (aref out 22) 64                 ; TTL
          (aref out 23) (logand proto #xFF))
    (nbuf-put-be16 out 24 0)
    (nbuf-put-be32 out 26 src-ip)
    (nbuf-put-be32 out 30 dst-ip)
    (nbuf-put-be16 out 24 (inet-csum-add out 14 34)))
  14)

(defun vnet-build-tcp-rst (in-buf in-len out-buf gw-mac)
  "Build an immediate Ethernet/IPv4/TCP RST reply to an incoming TCP segment (RFC 9293 §3.5.2).
   Returns frame length (54), or 0 if the incoming frame already has RST set or is malformed."
  (declare (type (simple-array u8 (2048)) in-buf out-buf)
           (type (simple-array u8 (6)) gw-mac)
           (type u32 in-len))
  (let ((eh (vnet-eth-hdr-len in-buf in-len)))
    (declare (type u32 eh))
    (when (or (= eh 0) (< in-len (+ eh 20))) (return-from vnet-build-tcp-rst 0))
    (let* ((ihl (* (logand (aref in-buf eh) #x0F) 4))
           (tot (nbuf-be16 in-buf (+ eh 2)))
           (proto (aref in-buf (+ eh 9))))
      (declare (type u32 ihl tot proto))
      (when (or (/= (ash (aref in-buf eh) -4) 4) (/= proto +ip-proto-tcp+)
                (< ihl 20) (> (+ eh tot) in-len) (< tot (+ ihl 20)))
        (return-from vnet-build-tcp-rst 0))
      (let* ((toff (+ eh ihl))
             (src-ip (nbuf-be32 in-buf (+ eh 12)))
             (dst-ip (nbuf-be32 in-buf (+ eh 16)))
             (sport (nbuf-be16 in-buf toff))
             (dport (nbuf-be16 in-buf (+ toff 2)))
             (seq (nbuf-be32 in-buf (+ toff 4)))
             (ack (nbuf-be32 in-buf (+ toff 8)))
             (doff (* (ash (aref in-buf (+ toff 12)) -4) 4))
             (flags (aref in-buf (+ toff 13))))
        (declare (type u32 toff src-ip dst-ip sport dport seq ack doff flags))
        ;; Never reply to RST with RST
        (when (/= (logand flags +tcp-rst+) 0) (return-from vnet-build-tcp-rst 0))
        (when (or (< doff 20) (< tot (+ ihl doff))) (return-from vnet-build-tcp-rst 0))
        (let* ((seg-data (- tot (+ ihl doff)))
               (seg-len (+ seg-data
                           (if (/= (logand flags +tcp-syn+) 0) 1 0)
                           (if (/= (logand flags +tcp-fin+) 0) 1 0)))
               (has-ack (/= (logand flags +tcp-ack+) 0))
               (r-seq (if has-ack ack 0))
               (r-ack (if has-ack 0 (wrap 32 (+ seq (max 1 seg-len)))))
               (r-flags (if has-ack +tcp-rst+ (logior +tcp-rst+ +tcp-ack+))))
          (declare (type u32 seg-data seg-len r-seq r-ack r-flags))
          ;; Ethernet header: dst = guest src MAC (in-buf[6..11]), src = gw-mac
          (dotimes (i 6)
            (setf (aref out-buf i) (aref in-buf (+ 6 i))
                  (aref out-buf (+ 6 i)) (aref gw-mac i)))
          (nbuf-put-be16 out-buf 12 +eth-ipv4+)
          ;; IPv4 header: src = original dst-ip, dst = original src-ip, total = 40
          (setf (aref out-buf 14) #x45 (aref out-buf 15) 0)
          (nbuf-put-be16 out-buf 16 40)
          (nbuf-put-be16 out-buf 18 0)
          (nbuf-put-be16 out-buf 20 #x4000)
          (setf (aref out-buf 22) 64 (aref out-buf 23) +ip-proto-tcp+)
          (nbuf-put-be16 out-buf 24 0)
          (nbuf-put-be32 out-buf 26 dst-ip)
          (nbuf-put-be32 out-buf 30 src-ip)
          (nbuf-put-be16 out-buf 24 (inet-csum-add out-buf 14 34))
          ;; TCP header at offset 34 (20 bytes)
          (nbuf-put-be16 out-buf 34 dport)
          (nbuf-put-be16 out-buf 36 sport)
          (nbuf-put-be32 out-buf 38 r-seq)
          (nbuf-put-be32 out-buf 42 r-ack)
          (setf (aref out-buf 46) #x50     ; data offset = 5 (20 bytes)
                (aref out-buf 47) r-flags)
          (nbuf-put-be16 out-buf 48 0)     ; window = 0
          (nbuf-put-be16 out-buf 50 0)     ; checksum placeholder
          (nbuf-put-be16 out-buf 52 0)     ; urgent pointer = 0
          (let ((psum (inet-pseudo-sum dst-ip src-ip +ip-proto-tcp+ 20)))
            (declare (type u32 psum))
            (nbuf-put-be16 out-buf 50 (inet-csum-fold (inet-csum-sum psum out-buf 34 54))))
          54)))))

(defun vnet-build-icmp-prohib (in-buf in-len out-buf gw-mac gw-ip)
  "Build an ICMP Type 3 Code 13 (Communication Administratively Prohibited, RFC 1812 §5.2.7.1)
   frame replying to a refused IPv4 packet. Returns frame length, or 0 if suppressed."
  (declare (type (simple-array u8 (2048)) in-buf out-buf)
           (type (simple-array u8 (6)) gw-mac)
           (type u32 in-len gw-ip))
  (let ((eh (vnet-eth-hdr-len in-buf in-len)))
    (declare (type u32 eh))
    (when (or (= eh 0) (< in-len (+ eh 20))) (return-from vnet-build-icmp-prohib 0))
    (let* ((ihl (* (logand (aref in-buf eh) #x0F) 4))
           (tot (nbuf-be16 in-buf (+ eh 2)))
           (proto (aref in-buf (+ eh 9)))
           (src-ip (nbuf-be32 in-buf (+ eh 12))))
      (declare (type u32 ihl tot proto src-ip))
      (when (or (/= (ash (aref in-buf eh) -4) 4) (< ihl 20)
                (> (+ eh tot) in-len) (< tot ihl)
                (= src-ip 0) (= src-ip #xFFFFFFFF))
        (return-from vnet-build-icmp-prohib 0))
      ;; Never send an ICMP error about an ICMP error (types 3, 4, 5, 11, 12; first fragment only)
      (when (and (= proto +ip-proto-icmp+)
                 (= (logand (nbuf-be16 in-buf (+ eh 6)) #x1FFF) 0)
                 (>= tot (+ ihl 1)))
        (let ((it (aref in-buf (+ eh ihl))))
          (declare (type u32 it))
          (when (or (= it 3) (= it 4) (= it 5) (= it 11) (= it 12))
            (return-from vnet-build-icmp-prohib 0))))
      (let* ((quote-len (min tot (+ ihl 8)))
             (icmp-len (+ 8 quote-len))
             (frame-len (+ 14 20 icmp-len)))
        (declare (type u32 quote-len icmp-len frame-len))
        (when (> frame-len +vnet-frame-max+) (return-from vnet-build-icmp-prohib 0))
        ;; Ethernet header: dst = guest src MAC, src = gw-mac
        (dotimes (i 6)
          (setf (aref out-buf i) (aref in-buf (+ 6 i))
                (aref out-buf (+ 6 i)) (aref gw-mac i)))
        (nbuf-put-be16 out-buf 12 +eth-ipv4+)
        ;; IPv4 header at 14: src = gw-ip, dst = original src-ip
        (setf (aref out-buf 14) #x45 (aref out-buf 15) 0)
        (nbuf-put-be16 out-buf 16 (+ 20 icmp-len))
        (nbuf-put-be16 out-buf 18 0)
        (nbuf-put-be16 out-buf 20 #x4000)
        (setf (aref out-buf 22) 64 (aref out-buf 23) +ip-proto-icmp+)
        (nbuf-put-be16 out-buf 24 0)
        (nbuf-put-be32 out-buf 26 gw-ip)
        (nbuf-put-be32 out-buf 30 src-ip)
        (nbuf-put-be16 out-buf 24 (inet-csum-add out-buf 14 34))
        ;; ICMP header at 34: type=3, code=13, csum=0, unused=0
        (setf (aref out-buf 34) +icmp-dst-unreach+
              (aref out-buf 35) +icmp-code-admin-prohib+)
        (nbuf-put-be16 out-buf 36 0)
        (nbuf-put-be32 out-buf 38 0)
        ;; Quote original IP header + first 8 bytes of payload
        (dotimes (i quote-len)
          (setf (aref out-buf (+ 42 i)) (aref in-buf (+ eh i))))
        (nbuf-put-be16 out-buf 36 (inet-csum-add out-buf 34 (+ 34 icmp-len)))
        frame-len))))

;;; ---- Local/loopback IPv4 destination gate & Uplink node (`uplink') -----------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vnet-local-ip-p (ip)
    "T iff IPv4 address IP lies in loopback (127/8), RFC 1918 (10/8, 172.16/12, 192.168/16),
     or link-local (169.254/16). Every outbound uplink destination must satisfy this."
    (declare (type u32 ip))
    (or (= (logand ip #xFF000000) #x7F000000) ; 127.0.0.0/8
        (= (logand ip #xFF000000) #x0A000000) ; 10.0.0.0/8
        (= (logand ip #xFFF00000) #xAC100000) ; 172.16.0.0/12
        (= (logand ip #xFFFF0000) #xC0A80000) ; 192.168.0.0/16
        (= (logand ip #xFFFF0000) #xA9FE0000))) ; 169.254.0.0/16

  (defun vnet-local-cidr-p (base mask)
    "T iff every IPv4 address in CIDR (BASE & MASK)/MASK lies within one of the local/loopback networks."
    (declare (type u32 base mask))
    (let ((b (logand base mask)))
      (declare (type u32 b))
      (or (and (= (logand mask #xFF000000) #xFF000000) (= (logand b #xFF000000) #x7F000000))
          (and (= (logand mask #xFF000000) #xFF000000) (= (logand b #xFF000000) #x0A000000))
          (and (= (logand mask #xFFF00000) #xFFF00000) (= (logand b #xFFF00000) #xAC100000))
          (and (= (logand mask #xFFFF0000) #xFFFF0000) (= (logand b #xFFFF0000) #xC0A80000))
          (and (= (logand mask #xFFFF0000) #xFFFF0000) (= (logand b #xFFFF0000) #xA9FE0000))))))

(defstruct (vnet-uplink (:conc-name vnet-uplink-))
  (opened 0 :type u64)                     ; sockets opened via net-open / net-accept
  (closed 0 :type u64)                     ; sockets closed via net-close
  (active 0 :type u32)                     ; currently open sockets
  (refused 0 :type u64)                    ; destinations refused by the local-network choke point
  (last-refused 0 :type u32)               ; 1 if the last VNET-UPLINK-REACH was refused by policy
  (last-connected 0 :type u32)             ; 1 if the last TCP reach completed immediately (rc=0)
  (poll-acc-us 0 :type u64)                ; accumulated guest microseconds since last net-tick
  (polls 0 :type u64)                      ; host net-tick calls performed
  (tx-dropped 0 :type u64)                 ; raw L2 frames dropped (raw backend not in step 1)
  (rx-frames 0 :type u64))

(defun vnet-uplink-reset (u)
  (declare (type vnet-uplink u))
  (setf (vnet-uplink-opened u) 0 (vnet-uplink-closed u) 0 (vnet-uplink-active u) 0
        (vnet-uplink-refused u) 0 (vnet-uplink-last-refused u) 0 (vnet-uplink-last-connected u) 0
        (vnet-uplink-poll-acc-us u) 0 (vnet-uplink-polls u) 0
        (vnet-uplink-tx-dropped u) 0 (vnet-uplink-rx-frames u) 0)
  nil)

(defun vnet-uplink-open (u domain type proto)
  "Internal: open a socket on lib:net through uplink U, counting every socket opened."
  (declare (type vnet-uplink u) (type u32 domain type proto))
  (let ((s (net-open domain type proto)))
    (declare (type u32 s))
    (unless (= s +net-fail+)
      (setf (vnet-uplink-opened u) (+ (vnet-uplink-opened u) 1)
            (vnet-uplink-active u) (+ (vnet-uplink-active u) 1)))
    s))

(defun vnet-uplink-close (u s)
  "Close socket S through uplink U."
  (declare (type vnet-uplink u) (type u32 s))
  (when (/= s +net-fail+)
    (net-close s)
    (setf (vnet-uplink-closed u) (+ (vnet-uplink-closed u) 1))
    (when (> (vnet-uplink-active u) 0)
      (setf (vnet-uplink-active u) (- (vnet-uplink-active u) 1))))
  0)

(defun vnet-uplink-reach (u proto sock dst-ip dst-port ea len)
  "Single choke point for every outbound TCP connect and UDP datagram send.
   Refuses any DST-IP outside loopback, 10/8, 172.16/12, 192.168/16 and 169.254/16
   before touching lib:net. Returns socket handle on success, or +NET-FAIL+ on refusal/error."
  (declare (type vnet-uplink u) (type u32 proto sock dst-ip dst-port ea len))
  (setf (vnet-uplink-last-refused u) 0
        (vnet-uplink-last-connected u) 0)
  (unless (vnet-local-ip-p dst-ip)
    (setf (vnet-uplink-refused u) (+ (vnet-uplink-refused u) 1)
          (vnet-uplink-last-refused u) 1)
    (return-from vnet-uplink-reach +net-fail+))
  (cond
    ((= proto +ip-proto-tcp+)
     (let ((s (vnet-uplink-open u +net-inet+ +net-stream+ 6)))
       (declare (type u32 s))
       (when (= s +net-fail+) (return-from vnet-uplink-reach +net-fail+))
       (net-set-nonblock s 1)
       (net-addr-v4 dst-ip dst-port)
       (let ((rc (net-connect s)))
         (declare (type u32 rc))
         (cond
           ((= rc 0)
            (setf (vnet-uplink-last-connected u) 1)
            s)
           ((or (= *net-error* +e-inprogress+) (= *net-error* +e-again+))
            s)
           (t
            (vnet-uplink-close u s)
            +net-fail+)))))
    ((= proto +ip-proto-udp+)
     (let ((s sock))
       (declare (type u32 s))
       (when (= s +net-fail+)
         (setq s (vnet-uplink-open u +net-inet+ +net-dgram+ 17))
         (when (= s +net-fail+) (return-from vnet-uplink-reach +net-fail+))
         (net-set-nonblock s 1))
       (net-addr-v4 dst-ip dst-port)
       (net-send s ea len 0 1)
       s))
    (t +net-fail+)))

(defun vnet-uplink-listen-loopback (u host-port)
  "Open and bind an inbound TCP listener STRICTLY on 127.0.0.1:HOST-PORT -> socket or +NET-FAIL+."
  (declare (type vnet-uplink u) (type u32 host-port))
  (let ((ns (vnet-uplink-open u +net-inet+ +net-stream+ 6)))
    (declare (type u32 ns))
    (when (= ns +net-fail+) (return-from vnet-uplink-listen-loopback +net-fail+))
    (net-set-nonblock ns 1)
    (net-setopt ns +net-sol-socket+ 2 1) ; SO_REUSEADDR
    (net-addr-v4 #x7F000001 host-port)
    (if (and (= (net-bind ns) 0) (= (net-listen ns 4) 0))
        ns
        (progn (vnet-uplink-close u ns) +net-fail+))))

(defun vnet-uplink-accept (u lsock)
  "Accept one nonblocking connection from loopback listener LSOCK -> socket or +NET-FAIL+."
  (declare (type vnet-uplink u) (type u32 lsock))
  (let ((csock (net-accept lsock)))
    (declare (type u32 csock))
    (unless (= csock +net-fail+)
      (setf (vnet-uplink-opened u) (+ (vnet-uplink-opened u) 1)
            (vnet-uplink-active u) (+ (vnet-uplink-active u) 1))
      (net-set-nonblock csock 1))
    csock))

(defun vnet-uplink-send-stream (u sock ea len)
  "Write LEN bytes from flat EA to already-connected TCP stream socket SOCK."
  (declare (type vnet-uplink u) (type u32 sock ea len) (ignore u))
  (net-send sock ea len 0 0))

;; Uniform VNet node steps for `uplink'
(defun vnet-uplink-out (u buf len)
  "Raw L2 uplink output (step 6 of vnet.md; step 1 terminates L2 in `stack')."
  (declare (type vnet-uplink u) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore buf len))
  (setf (vnet-uplink-tx-dropped u) (+ (vnet-uplink-tx-dropped u) 1))
  0)

(defun vnet-uplink-in (u buf len)
  "Raw L2 uplink input."
  (declare (type vnet-uplink u) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore u buf len))
  0)

(defun vnet-uplink-tick (u us)
  "Advance uplink poll accumulator by US microseconds; poll host at most once per 1 ms."
  (declare (type vnet-uplink u) (type u64 us))
  (let ((acc (+ (vnet-uplink-poll-acc-us u) us)))
    (declare (type u64 acc))
    (if (>= acc +vnet-host-poll-us+)
        (progn
          (setf (vnet-uplink-poll-acc-us u) 0
                (vnet-uplink-polls u) (+ (vnet-uplink-polls u) 1))
          (net-tick))
        (setf (vnet-uplink-poll-acc-us u) acc)))
  nil)

;;; ---- Stack node (`stack') ----------------------------------------------------------------------

(defstruct (vnet-stack (:conc-name vnet-stack-))
  ;; Subnet configuration
  (net-ip #x0A000200 :type u32)            ; 10.0.2.0
  (netmask #xFFFFFF00 :type u32)           ; /24
  (gw-ip #x0A000202 :type u32)             ; 10.0.2.2
  (lease-ip #x0A00020F :type u32)          ; 10.0.2.15
  (dns-ip 0 :type u32)                     ; 0 = NO DNS server (default!)
  (gw-mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (guest-mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (guest-mac-valid 0 :type u32)
  (lease-active 0 :type u32)
  ;; Embedded uplink node (when this VNet includes an `uplink')
  (has-uplink 1 :type u32)
  (uplink (make-vnet-uplink) :type vnet-uplink)
  ;; Staging scratch in guest flat space (allocated lazily on first socket I/O)
  (stage-ea 0 :type u32)
  ;; Outbound-to-card RX queue & temporary frame build buffer
  (rxq (make-vnet-rxq) :type vnet-rxq)
  (tmp (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  ;; Monotonic IDs & clock
  (ip-id 1 :type u32)
  (next-port 49152 :type u32)
  (now-us 0 :type u64)
  (last-poll-us 0 :type u64)
  (host-polls 0 :type u64)
  ;; Counters
  (arp-replies 0 :type u64)
  (icmp-replies 0 :type u64)
  (dhcp-offers 0 :type u64)
  (dhcp-acks 0 :type u64)
  (dhcp-naks 0 :type u64)
  (tcp-opened 0 :type u64)
  (tcp-retransmits 0 :type u64)
  (udp-opened 0 :type u64)
  (fwd-accepted 0 :type u64)
  (dropped 0 :type u64)
  ;; TCP connection table (+STACK-MAX-TCP+ = 16)
  (tcp-st (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-sock (make-array 16 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (16)))
  (tcp-inbound (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-gip (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-gport (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-rip (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-rport (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-snd-una (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-snd-nxt (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-rcv-nxt (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-snd-wnd (make-array 16 :element-type 'u32 :initial-element 4096) :type (simple-array u32 (16)))
  (tcp-ts (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (tcp-rtx-us (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  (tcp-rto-us (make-array 16 :element-type 'u64 :initial-element 200000) :type (simple-array u64 (16)))
  (tcp-rtx-cnt (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (tcp-fin-sent (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  (tcp-guest-fin (make-array 16 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16)))
  ;; Unacknowledged host->guest send window (+STACK-MAX-TCP+ * +STACK-TX-WIN+ = 262144 bytes)
  (tcp-tx-buf (make-array 262144 :element-type 'u8 :initial-element 0) :type (simple-array u8 (262144)))
  ;; UDP flow table (+STACK-MAX-UDP+ = 16)
  (udp-used (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (udp-sock (make-array 16 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (16)))
  (udp-gip (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (udp-gport (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (udp-rip (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (udp-rport (make-array 16 :element-type 'u32 :initial-element 0) :type (simple-array u32 (16)))
  (udp-ts (make-array 16 :element-type 'u64 :initial-element 0) :type (simple-array u64 (16)))
  ;; Inbound loopback-only TCP forward table (+STACK-MAX-FWD+ = 8)
  (fwd-used (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (fwd-hport (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (fwd-gport (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8)))
  (fwd-sock (make-array 8 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (8)))
  (fwd-retry-us (make-array 8 :element-type 'u64 :initial-element 0) :type (simple-array u64 (8)))
  (fwd-warned (make-array 8 :element-type 'u8 :initial-element 0) :type (simple-array u8 (8)))
  (fwd-bind-tries (make-array 8 :element-type 'u32 :initial-element 0) :type (simple-array u32 (8))))

(defun stack-next-ip-id (s)
  (declare (type vnet-stack s))
  (let ((id (vnet-stack-ip-id s)))
    (declare (type u32 id))
    (setf (vnet-stack-ip-id s) (logand (+ id 1) #xFFFF))
    id))

(defun stack-next-ephemeral (s)
  (declare (type vnet-stack s))
  (let ((p (vnet-stack-next-port s)))
    (declare (type u32 p))
    (setf (vnet-stack-next-port s) (if (>= p 65534) 49152 (1+ p)))
    p))

(defun stack-stage (s)
  "Lazily allocate a 2048-byte flat staging area for lib:net socket sends/recvs."
  (declare (type vnet-stack s))
  (when (= (vnet-stack-stage-ea s) 0)
    (setf (vnet-stack-stage-ea s) (stage-alloc +stack-stage-size+)))
  (vnet-stack-stage-ea s))

(defun stack-learn-guest-mac (s buf)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf))
  (let ((gm (vnet-stack-guest-mac s)))
    (declare (type (simple-array u8 (6)) gm))
    (dotimes (i 6) (setf (aref gm i) (aref buf (+ 6 i))))
    (setf (vnet-stack-guest-mac-valid s) 1))
  nil)

(defun vnet-stack-configure (s net-ip netmask gw-ip lease-ip dns-ip b0 b1 b2 b3 b4 b5 has-uplink)
  "Configure stack subnet, gateway, lease, DNS (0 for none), guest MAC and uplink presence."
  (declare (type vnet-stack s)
           (type u32 net-ip netmask gw-ip lease-ip dns-ip b0 b1 b2 b3 b4 b5 has-uplink))
  (setf (vnet-stack-net-ip s) net-ip
        (vnet-stack-netmask s) netmask
        (vnet-stack-gw-ip s) gw-ip
        (vnet-stack-lease-ip s) lease-ip
        (vnet-stack-dns-ip s) dns-ip
        (vnet-stack-has-uplink s) has-uplink)
  (let ((gm (vnet-stack-gw-mac s))
        (cm (vnet-stack-guest-mac s)))
    (declare (type (simple-array u8 (6)) gm cm))
    ;; Deterministic locally-administered gateway MAC: 02:58:53:FF:00:<gw-host>
    (setf (aref gm 0) #x02 (aref gm 1) #x58 (aref gm 2) #x53
          (aref gm 3) #xFF (aref gm 4) #x00 (aref gm 5) (logand gw-ip #xFF))
    (setf (aref cm 0) (logand b0 #xFF) (aref cm 1) (logand b1 #xFF)
          (aref cm 2) (logand b2 #xFF) (aref cm 3) (logand b3 #xFF)
          (aref cm 4) (logand b4 #xFF) (aref cm 5) (logand b5 #xFF))
    (setf (vnet-stack-guest-mac-valid s) 1))
  nil)

(defun stack-close-all-sockets (s)
  "Close all active TCP, UDP and forward listener sockets on S."
  (declare (type vnet-stack s))
  (let ((u (vnet-stack-uplink s)))
    (declare (type vnet-uplink u))
    (dotimes (i +stack-max-tcp+)
      (let ((sock (aref (vnet-stack-tcp-sock s) i)))
        (declare (type u32 sock))
        (when (/= sock +net-fail+)
          (vnet-uplink-close u sock)
          (setf (aref (vnet-stack-tcp-sock s) i) +net-fail+))
        (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-free+)))
    (dotimes (i +stack-max-udp+)
      (let ((sock (aref (vnet-stack-udp-sock s) i)))
        (declare (type u32 sock))
        (when (/= sock +net-fail+)
          (vnet-uplink-close u sock)
          (setf (aref (vnet-stack-udp-sock s) i) +net-fail+))
        (setf (aref (vnet-stack-udp-used s) i) 0)))
    (dotimes (i +stack-max-fwd+)
      (let ((sock (aref (vnet-stack-fwd-sock s) i)))
        (declare (type u32 sock))
        (when (/= sock +net-fail+)
          (vnet-uplink-close u sock)
          (setf (aref (vnet-stack-fwd-sock s) i) +net-fail+)))))
  nil)

(defun vnet-stack-reset (s)
  "Reset stack connections, leases, queues and counters (keeping subnet config and forward rules)."
  (declare (type vnet-stack s))
  (stack-close-all-sockets s)
  (vnet-uplink-reset (vnet-stack-uplink s))
  (vnet-rxq-reset (vnet-stack-rxq s))
  (dotimes (i +stack-max-fwd+)
    (setf (aref (vnet-stack-fwd-retry-us s) i) 0
          (aref (vnet-stack-fwd-warned s) i) 0
          (aref (vnet-stack-fwd-bind-tries s) i) 0))
  (setf (vnet-stack-stage-ea s) 0
        (vnet-stack-lease-active s) 0
        (vnet-stack-ip-id s) 1
        (vnet-stack-next-port s) 49152
        (vnet-stack-now-us s) 0
        (vnet-stack-last-poll-us s) 0
        (vnet-stack-host-polls s) 0
        (vnet-stack-arp-replies s) 0
        (vnet-stack-icmp-replies s) 0
        (vnet-stack-dhcp-offers s) 0
        (vnet-stack-dhcp-acks s) 0
        (vnet-stack-dhcp-naks s) 0
        (vnet-stack-tcp-opened s) 0
        (vnet-stack-tcp-retransmits s) 0
        (vnet-stack-udp-opened s) 0
        (vnet-stack-fwd-accepted s) 0
        (vnet-stack-dropped s) 0)
  nil)

(defun vnet-stack-clear-forwards (s)
  "Remove all configured inbound TCP forward entries on S."
  (declare (type vnet-stack s))
  (let ((u (vnet-stack-uplink s)))
    (declare (type vnet-uplink u))
    (dotimes (i +stack-max-fwd+)
      (let ((sock (aref (vnet-stack-fwd-sock s) i)))
        (declare (type u32 sock))
        (when (/= sock +net-fail+)
          (vnet-uplink-close u sock)))
      (setf (aref (vnet-stack-fwd-used s) i) 0
            (aref (vnet-stack-fwd-hport s) i) 0
            (aref (vnet-stack-fwd-gport s) i) 0
            (aref (vnet-stack-fwd-sock s) i) +net-fail+
            (aref (vnet-stack-fwd-retry-us s) i) 0
            (aref (vnet-stack-fwd-warned s) i) 0
            (aref (vnet-stack-fwd-bind-tries s) i) 0)))
  nil)

(defun vnet-stack-forward-add (s host-port guest-port)
  "Register an inbound TCP forward 127.0.0.1:HOST-PORT -> guest:GUEST-PORT -> 1 added, 0 full/invalid."
  (declare (type vnet-stack s) (type u32 host-port guest-port))
  (when (or (= host-port 0) (> host-port 65535) (= guest-port 0) (> guest-port 65535))
    (return-from vnet-stack-forward-add 0))
  (dotimes (i +stack-max-fwd+)
    (when (= (aref (vnet-stack-fwd-used s) i) 0)
      (setf (aref (vnet-stack-fwd-used s) i) 1
            (aref (vnet-stack-fwd-hport s) i) host-port
            (aref (vnet-stack-fwd-gport s) i) guest-port
            (aref (vnet-stack-fwd-sock s) i) +net-fail+
            (aref (vnet-stack-fwd-retry-us s) i) 0
            (aref (vnet-stack-fwd-warned s) i) 0
            (aref (vnet-stack-fwd-bind-tries s) i) 0)
      (return-from vnet-stack-forward-add 1)))
  0)

;;; ---- ARP (RFC 826) -----------------------------------------------------------------------------

(defun stack-handle-arp (s buf len eh)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len eh))
  (when (< len (+ eh 28)) (return-from stack-handle-arp nil))
  (let ((htype (nbuf-be16 buf eh))
        (ptype (nbuf-be16 buf (+ eh 2)))
        (hlen (aref buf (+ eh 4)))
        (plen (aref buf (+ eh 5)))
        (oper (nbuf-be16 buf (+ eh 6)))
        (spa (nbuf-be32 buf (+ eh 14)))
        (tpa (nbuf-be32 buf (+ eh 24))))
    (declare (type u32 htype ptype hlen plen oper spa tpa))
    (when (and (= htype 1) (= ptype +eth-ipv4+) (= hlen 6) (= plen 4))
      (when (/= spa 0) (stack-learn-guest-mac s buf))
      (when (and (= oper 1) (= tpa (vnet-stack-gw-ip s)))
        (let ((out (vnet-stack-tmp s))
              (gm (vnet-stack-gw-mac s)))
          (declare (type (simple-array u8 (2048)) out) (type (simple-array u8 (6)) gm))
          ;; Ethernet header
          (dotimes (i 6)
            (setf (aref out i) (aref buf (+ eh 8 i))
                  (aref out (+ 6 i)) (aref gm i)))
          (nbuf-put-be16 out 12 +eth-arp+)
          ;; ARP reply (28 bytes at offset 14)
          (nbuf-put-be16 out 14 1)         ; Ethernet
          (nbuf-put-be16 out 16 +eth-ipv4+)
          (setf (aref out 18) 6 (aref out 19) 4)
          (nbuf-put-be16 out 20 2)         ; Reply
          (dotimes (i 6) (setf (aref out (+ 22 i)) (aref gm i)))
          (nbuf-put-be32 out 28 (vnet-stack-gw-ip s))
          (dotimes (i 6) (setf (aref out (+ 32 i)) (aref buf (+ eh 8 i))))
          (nbuf-put-be32 out 38 spa)
          ;; Pad to 60 bytes minimum Ethernet payload
          (loop for k from 42 below 60 do (setf (aref out k) 0))
          (vnet-rxq-push (vnet-stack-rxq s) out 60)
          (setf (vnet-stack-arp-replies s) (+ (vnet-stack-arp-replies s) 1))))))
  nil)

;;; ---- ICMP Echo to gateway (RFC 792) ------------------------------------------------------------

(defun stack-handle-icmp (s buf len eh ihl tot src-ip dst-ip)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf)
           (type u32 len eh ihl tot src-ip dst-ip) (ignore len))
  (let ((ioff (+ eh ihl))
        (ilen (- tot ihl)))
    (declare (type u32 ioff ilen))
    (when (and (= dst-ip (vnet-stack-gw-ip s))
               (>= ilen 8)
               (<= (+ 34 ilen) +vnet-frame-max+)
               (= (aref buf ioff) +icmp-echo-req+)
               (= (aref buf (1+ ioff)) 0))
      (let ((out (vnet-stack-tmp s)))
        (declare (type (simple-array u8 (2048)) out))
        (vnet-write-eth-ipv4 out (vnet-stack-guest-mac s) (vnet-stack-gw-mac s)
                             (stack-next-ip-id s) +ip-proto-icmp+
                             (vnet-stack-gw-ip s) src-ip ilen)
        (dotimes (i ilen) (setf (aref out (+ 34 i)) (aref buf (+ ioff i))))
        (setf (aref out 34) +icmp-echo-reply+
              (aref out 35) 0)
        (nbuf-put-be16 out 36 0)
        (nbuf-put-be16 out 36 (inet-csum-add out 34 (+ 34 ilen)))
        (vnet-rxq-push (vnet-stack-rxq s) out (+ 34 ilen))
        (setf (vnet-stack-icmp-replies s) (+ (vnet-stack-icmp-replies s) 1)))))
  nil)

;;; ---- DHCP Server (RFC 2131 / RFC 2132) — NO DNS server by default ------------------------------

(declaim (type (simple-array u8 (6)) *vnet-bcast-mac*))
(defparameter *vnet-bcast-mac*
  (make-array 6 :element-type 'u8 :initial-element #xFF))

(defun stack-send-udp-frame (s dst-mac src-ip src-port dst-ip dst-port payload-len)
  "Finalize and enqueue Ethernet/IPv4/UDP frame already having payload at out[42..42+PAYLOAD-LEN)."
  (declare (type vnet-stack s) (type (simple-array u8 (6)) dst-mac)
           (type u32 src-ip src-port dst-ip dst-port payload-len))
  (let ((out (vnet-stack-tmp s))
        (ulen (+ 8 payload-len)))
    (declare (type (simple-array u8 (2048)) out) (type u32 ulen))
    (when (> (+ 34 ulen) +vnet-frame-max+) (return-from stack-send-udp-frame 0))
    (vnet-write-eth-ipv4 out dst-mac (vnet-stack-gw-mac s)
                         (stack-next-ip-id s) +ip-proto-udp+ src-ip dst-ip ulen)
    (nbuf-put-be16 out 34 src-port)
    (nbuf-put-be16 out 36 dst-port)
    (nbuf-put-be16 out 38 ulen)
    (nbuf-put-be16 out 40 0)
    (let* ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-udp+ ulen))
           (cs (inet-csum-fold (inet-csum-sum psum out 34 (+ 34 ulen)))))
      (declare (type u32 psum cs))
      (nbuf-put-be16 out 40 (if (= cs 0) #xFFFF cs)))
    (vnet-rxq-push (vnet-stack-rxq s) out (+ 34 ulen))))

(defun stack-handle-dhcp (s buf uoff ulen)
  "Process a DHCP client request (BOOTREQUEST) and reply with OFFER/ACK/NAK (no Option 6 DNS when dns-ip=0)."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 uoff ulen))
  (let ((boff (+ uoff 8))
        (blen (- ulen 8)))
    (declare (type u32 boff blen))
    (when (or (< blen 240) (/= (aref buf boff) 1)
              (/= (nbuf-be32 buf (+ boff 236)) +dhcp-magic+))
      (return-from stack-handle-dhcp nil))
    ;; Scan DHCP options for Option 53 (Message Type), Option 50 (Requested IP), Option 54 (Server ID)
    (let ((pos (+ boff 240))
          (end (+ boff blen))
          (mtype 0)
          (req-ip 0)
          (srv-id 0))
      (declare (type u32 pos end mtype req-ip srv-id))
      (loop while (< pos end) do
        (let ((opt (aref buf pos)))
          (declare (type u32 opt))
          (cond ((= opt 0) (setq pos (1+ pos)))
                ((= opt 255) (return))
                ((>= (1+ pos) end) (return))
                (t (let ((olen (aref buf (1+ pos))))
                     (declare (type u32 olen))
                     (cond
                       ((and (= opt 53) (>= olen 1) (< (+ pos 2) end))
                        (setq mtype (aref buf (+ pos 2))))
                       ((and (= opt 50) (= olen 4) (<= (+ pos 6) end))
                        (setq req-ip (nbuf-be32 buf (+ pos 2))))
                       ((and (= opt 54) (= olen 4) (<= (+ pos 6) end))
                        (setq srv-id (nbuf-be32 buf (+ pos 2)))))
                     (setq pos (+ pos 2 olen)))))))
      (when (= mtype +dhcp-release+)
        (setf (vnet-stack-lease-active s) 0)
        (return-from stack-handle-dhcp nil))
      (unless (or (= mtype +dhcp-discover+) (= mtype +dhcp-request+))
        (return-from stack-handle-dhcp nil))
      ;; RFC 2131 §4.3.2: ignore DHCPREQUEST directed at another server
      (when (and (= mtype +dhcp-request+) (/= srv-id 0) (/= srv-id (vnet-stack-gw-ip s)))
        (return-from stack-handle-dhcp nil))
      (let* ((ciaddr (nbuf-be32 buf (+ boff 12)))
             (want-ip (if (/= req-ip 0) req-ip ciaddr))
             (nak-p (and (= mtype +dhcp-request+)
                         (/= want-ip 0)
                         (/= want-ip (vnet-stack-lease-ip s))))
             (reply-type (cond ((= mtype +dhcp-discover+) +dhcp-offer+)
                               (nak-p +dhcp-nak+)
                               (t +dhcp-ack+)))
             (out (vnet-stack-tmp s))
             (p 42)
             (flags (nbuf-be16 buf (+ boff 10))))
        (declare (type u32 ciaddr want-ip reply-type p flags)
                 (type (simple-array u8 (2048)) out))
        ;; Zero BOOTP fixed header (240 bytes)
        (dotimes (i 240) (setf (aref out (+ p i)) 0))
        (setf (aref out p) 2               ; BOOTREPLY
              (aref out (+ p 1)) 1         ; Ethernet
              (aref out (+ p 2)) 6         ; HLEN
              (aref out (+ p 3)) 0)        ; HOPS
        ;; Copy XID and flags
        (dotimes (i 4) (setf (aref out (+ p 4 i)) (aref buf (+ boff 4 i))))
        (nbuf-put-be16 out (+ p 10) flags)
        ;; YIADDR & SIADDR (0 on DHCPNAK per RFC 2131 §4.3.2)
        (unless nak-p
          (nbuf-put-be32 out (+ p 16) (vnet-stack-lease-ip s))
          (nbuf-put-be32 out (+ p 20) (vnet-stack-gw-ip s)))
        ;; Copy CHADDR (16 bytes) & learn guest MAC
        (dotimes (i 16) (setf (aref out (+ p 28 i)) (aref buf (+ boff 28 i))))
        (dotimes (i 6) (setf (aref (vnet-stack-guest-mac s) i) (aref buf (+ boff 28 i))))
        (setf (vnet-stack-guest-mac-valid s) 1)
        ;; Magic cookie
        (nbuf-put-be32 out (+ p 236) +dhcp-magic+)
        (let ((o (+ p 240)))
          (declare (type u32 o))
          ;; Option 53: DHCP Message Type
          (setf (aref out o) 53 (aref out (+ o 1)) 1 (aref out (+ o 2)) reply-type)
          (setq o (+ o 3))
          ;; Option 54: Server Identifier (gw-ip)
          (setf (aref out o) 54 (aref out (+ o 1)) 4)
          (nbuf-put-be32 out (+ o 2) (vnet-stack-gw-ip s))
          (setq o (+ o 6))
          (unless nak-p
            ;; Option 51: Lease Time (86400 s)
            (setf (aref out o) 51 (aref out (+ o 1)) 4)
            (nbuf-put-be32 out (+ o 2) 86400)
            (setq o (+ o 6))
            ;; Option 1: Subnet Mask
            (setf (aref out o) 1 (aref out (+ o 1)) 4)
            (nbuf-put-be32 out (+ o 2) (vnet-stack-netmask s))
            (setq o (+ o 6))
            ;; Option 3: Router / Gateway
            (setf (aref out o) 3 (aref out (+ o 1)) 4)
            (nbuf-put-be32 out (+ o 2) (vnet-stack-gw-ip s))
            (setq o (+ o 6))
            ;; Option 6: DNS Server ONLY when dns-ip /= 0 (default is 0 -> omitted!)
            (when (/= (vnet-stack-dns-ip s) 0)
              (setf (aref out o) 6 (aref out (+ o 1)) 4)
              (nbuf-put-be32 out (+ o 2) (vnet-stack-dns-ip s))
              (setq o (+ o 6))))
          ;; Option 255: End
          (setf (aref out o) 255)
          (setq o (1+ o))
          ;; Pad BOOTP reply to at least 300 bytes
          (loop while (< (- o p) 300) do (setf (aref out o) 0) (setq o (1+ o)))
          (let ((use-bcast (or nak-p (logbitp 15 flags) (= ciaddr 0))))
            (stack-send-udp-frame s
                                  (if use-bcast *vnet-bcast-mac* (vnet-stack-guest-mac s))
                                  (vnet-stack-gw-ip s) +dhcp-server-port+
                                  (if use-bcast #xFFFFFFFF (vnet-stack-lease-ip s))
                                  +dhcp-client-port+
                                  (- o p))))
        (cond
          ((= reply-type +dhcp-offer+)
           (setf (vnet-stack-dhcp-offers s) (+ (vnet-stack-dhcp-offers s) 1)))
          (nak-p
           (setf (vnet-stack-dhcp-naks s) (+ (vnet-stack-dhcp-naks s) 1)))
          (t
           (setf (vnet-stack-lease-active s) 1
                 (vnet-stack-dhcp-acks s) (+ (vnet-stack-dhcp-acks s) 1)))))))
  nil)

;;; ---- UDP Flows (RFC 768) -----------------------------------------------------------------------

(defun stack-send-icmp-prohib-in (s buf len)
  "Synthesize and enqueue an ICMP Type 3 Code 13 refusal replying to incoming frame BUF[0..LEN)."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((rlen (vnet-build-icmp-prohib buf len (vnet-stack-tmp s)
                                      (vnet-stack-gw-mac s) (vnet-stack-gw-ip s))))
    (declare (type u32 rlen))
    (when (> rlen 0)
      (vnet-rxq-push (vnet-stack-rxq s) (vnet-stack-tmp s) rlen)))
  nil)

(defun stack-find-udp-slot (s gport rip rport)
  "Find existing UDP flow slot, or reserve a free/evicted slot (without opening a socket yet)."
  (declare (type vnet-stack s) (type u32 gport rip rport))
  (dotimes (i +stack-max-udp+)
    (when (and (= (aref (vnet-stack-udp-used s) i) 1)
               (= (aref (vnet-stack-udp-gport s) i) gport)
               (= (aref (vnet-stack-udp-rip s) i) rip)
               (= (aref (vnet-stack-udp-rport s) i) rport))
      (return-from stack-find-udp-slot i)))
  (let ((slot +stack-max-udp+) (oldest 0))
    (declare (type u32 slot oldest))
    (dotimes (i +stack-max-udp+)
      (when (and (= slot +stack-max-udp+) (= (aref (vnet-stack-udp-used s) i) 0))
        (setq slot i)))
    (when (= slot +stack-max-udp+)
      (dotimes (i +stack-max-udp+)
        (when (< (aref (vnet-stack-udp-ts s) i) (aref (vnet-stack-udp-ts s) oldest))
          (setq oldest i)))
      (vnet-uplink-close (vnet-stack-uplink s) (aref (vnet-stack-udp-sock s) oldest))
      (setf (aref (vnet-stack-udp-used s) oldest) 0
            (aref (vnet-stack-udp-sock s) oldest) +net-fail+)
      (setq slot oldest))
    slot))

(defun stack-handle-udp (s buf len eh ihl tot src-ip dst-ip)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf)
           (type u32 len eh ihl tot src-ip dst-ip))
  (let ((uoff (+ eh ihl))
        (avail (- tot ihl)))
    (declare (type u32 uoff avail))
    (when (< avail 8) (return-from stack-handle-udp nil))
    (let ((sport (nbuf-be16 buf uoff))
          (dport (nbuf-be16 buf (+ uoff 2)))
          (ulen (nbuf-be16 buf (+ uoff 4))))
      (declare (type u32 sport dport ulen))
      (when (or (< ulen 8) (> ulen avail)) (return-from stack-handle-udp nil))
      (when (and (= dport +dhcp-server-port+) (= sport +dhcp-client-port+)
                 (or (= dst-ip #xFFFFFFFF) (= dst-ip (vnet-stack-gw-ip s))))
        (stack-handle-dhcp s buf uoff ulen)
        (return-from stack-handle-udp nil))
      (when (= (vnet-stack-has-uplink s) 0)
        (stack-send-icmp-prohib-in s buf len)
        (return-from stack-handle-udp nil))
      ;; Forward UDP datagram through the single uplink destination choke point
      (let* ((slot (stack-find-udp-slot s sport dst-ip dport))
             (was-used (aref (vnet-stack-udp-used s) slot))
             (cur-sock (if (= was-used 1) (aref (vnet-stack-udp-sock s) slot) +net-fail+))
             (ea (stack-stage s))
             (plen (- ulen 8)))
        (declare (type u32 slot was-used cur-sock ea plen))
        (when (= ea 0) (return-from stack-handle-udp nil))
        (dotimes (i plen) (mem-write 8 (+ ea i) (aref buf (+ uoff 8 i))))
        (let* ((u (vnet-stack-uplink s))
               (sock (vnet-uplink-reach u +ip-proto-udp+ cur-sock dst-ip dport ea plen)))
          (declare (type vnet-uplink u) (type u32 sock))
          (cond
            ((= sock +net-fail+)
             (if (= (vnet-uplink-last-refused u) 1)
                 (stack-send-icmp-prohib-in s buf len)
                 (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1))))
            (t
             (when (= was-used 0)
               (setf (aref (vnet-stack-udp-used s) slot) 1
                     (aref (vnet-stack-udp-sock s) slot) sock
                     (aref (vnet-stack-udp-gip s) slot) src-ip
                     (aref (vnet-stack-udp-gport s) slot) sport
                     (aref (vnet-stack-udp-rip s) slot) dst-ip
                     (aref (vnet-stack-udp-rport s) slot) dport
                     (vnet-stack-udp-opened s) (+ (vnet-stack-udp-opened s) 1)))
             (setf (aref (vnet-stack-udp-ts s) slot) (vnet-stack-now-us s))))))))
  nil)

;;; ---- TCP Engine (RFC 9293) ---------------------------------------------------------------------

(defun stack-send-tcp-seg (s dst-ip dst-port src-ip src-port seq ack flags wnd payload-ea payload-len)
  "Build and enqueue a TCP segment to the guest (optionally reading PAYLOAD-LEN bytes from flat PAYLOAD-EA)."
  (declare (type vnet-stack s)
           (type u32 dst-ip dst-port src-ip src-port seq ack flags wnd payload-ea payload-len))
  (let* ((syn-p (/= (logand flags +tcp-syn+) 0))
         (thlen (if syn-p 24 20))
         (tlen (+ thlen payload-len))
         (out (vnet-stack-tmp s)))
    (declare (type u32 thlen tlen) (type (simple-array u8 (2048)) out))
    (when (> (+ 34 tlen) +vnet-frame-max+) (return-from stack-send-tcp-seg 0))
    (vnet-write-eth-ipv4 out (vnet-stack-guest-mac s) (vnet-stack-gw-mac s)
                         (stack-next-ip-id s) +ip-proto-tcp+ src-ip dst-ip tlen)
    (nbuf-put-be16 out 34 src-port)
    (nbuf-put-be16 out 36 dst-port)
    (nbuf-put-be32 out 38 seq)
    (nbuf-put-be32 out 42 ack)
    (setf (aref out 46) (ash (ash thlen -2) 4)
          (aref out 47) (logand flags #xFF))
    (nbuf-put-be16 out 48 (min wnd #xFFFF))
    (nbuf-put-be16 out 50 0)
    (nbuf-put-be16 out 52 0)
    (when syn-p
      ;; MSS option: kind=2, len=4, value=+stack-mss+
      (setf (aref out 54) 2 (aref out 55) 4)
      (nbuf-put-be16 out 56 +stack-mss+))
    (when (> payload-len 0)
      (dotimes (i payload-len)
        (setf (aref out (+ 34 thlen i)) (mem-read 8 (+ payload-ea i)))))
    (let ((psum (inet-pseudo-sum src-ip dst-ip +ip-proto-tcp+ tlen)))
      (declare (type u32 psum))
      (nbuf-put-be16 out 50 (inet-csum-fold (inet-csum-sum psum out 34 (+ 34 tlen)))))
    (vnet-rxq-push (vnet-stack-rxq s) out (+ 34 tlen))))

(defun stack-send-tcp-from-buf (s slot seq payload-len flags)
  "Send a TCP data segment for SLOT reading PAYLOAD-LEN bytes from circular tcp-tx-buf at SEQ."
  (declare (type vnet-stack s) (type u32 slot seq payload-len flags))
  (let* ((tlen (+ 20 payload-len))
         (out (vnet-stack-tmp s))
         (tbuf (vnet-stack-tcp-tx-buf s))
         (base (ash slot 14))
         (gip (aref (vnet-stack-tcp-gip s) slot))
         (gport (aref (vnet-stack-tcp-gport s) slot))
         (rip (aref (vnet-stack-tcp-rip s) slot))
         (rport (aref (vnet-stack-tcp-rport s) slot))
         (ack (aref (vnet-stack-tcp-rcv-nxt s) slot)))
    (declare (type u32 tlen base gip gport rip rport ack)
             (type (simple-array u8 (2048)) out)
             (type (simple-array u8 (262144)) tbuf))
    (when (> (+ 34 tlen) +vnet-frame-max+) (return-from stack-send-tcp-from-buf 0))
    (vnet-write-eth-ipv4 out (vnet-stack-guest-mac s) (vnet-stack-gw-mac s)
                         (stack-next-ip-id s) +ip-proto-tcp+ rip gip tlen)
    (nbuf-put-be16 out 34 rport)
    (nbuf-put-be16 out 36 gport)
    (nbuf-put-be32 out 38 seq)
    (nbuf-put-be32 out 42 ack)
    (setf (aref out 46) #x50
          (aref out 47) (logand flags #xFF))
    (nbuf-put-be16 out 48 +stack-rx-wnd+)
    (nbuf-put-be16 out 50 0)
    (nbuf-put-be16 out 52 0)
    (dotimes (i payload-len)
      (setf (aref out (+ 54 i))
            (aref tbuf (+ base (logand (wrap 32 (+ seq i)) +stack-tx-win-mask+)))))
    (let ((psum (inet-pseudo-sum rip gip +ip-proto-tcp+ tlen)))
      (declare (type u32 psum))
      (nbuf-put-be16 out 50 (inet-csum-fold (inet-csum-sum psum out 34 (+ 34 tlen)))))
    (vnet-rxq-push (vnet-stack-rxq s) out (+ 34 tlen))))

(defun stack-tcp-open-slot (s slot st sock inbound gip gport rip rport iss rcv-nxt wnd)
  "Initialise TCP table entry SLOT (shared across immediate outbound, async outbound and inbound forward)."
  (declare (type vnet-stack s)
           (type u32 slot st sock inbound gip gport rip rport iss rcv-nxt wnd))
  (let ((now (vnet-stack-now-us s)))
    (declare (type u64 now))
    (setf (aref (vnet-stack-tcp-st s) slot) st
          (aref (vnet-stack-tcp-sock s) slot) sock
          (aref (vnet-stack-tcp-inbound s) slot) inbound
          (aref (vnet-stack-tcp-gip s) slot) gip
          (aref (vnet-stack-tcp-gport s) slot) gport
          (aref (vnet-stack-tcp-rip s) slot) rip
          (aref (vnet-stack-tcp-rport s) slot) rport
          (aref (vnet-stack-tcp-snd-una s) slot) iss
          (aref (vnet-stack-tcp-snd-nxt s) slot) (wrap 32 (+ iss 1))
          (aref (vnet-stack-tcp-rcv-nxt s) slot) rcv-nxt
          (aref (vnet-stack-tcp-snd-wnd s) slot) wnd
          (aref (vnet-stack-tcp-ts s) slot) now
          (aref (vnet-stack-tcp-rtx-us s) slot) now
          (aref (vnet-stack-tcp-rto-us s) slot) +stack-rto-init-us+
          (aref (vnet-stack-tcp-rtx-cnt s) slot) 0
          (aref (vnet-stack-tcp-fin-sent s) slot) 0
          (aref (vnet-stack-tcp-guest-fin s) slot) 0))
  nil)

(defun stack-tcp-free (s idx)
  (declare (type vnet-stack s) (type u32 idx))
  (let ((sock (aref (vnet-stack-tcp-sock s) idx)))
    (declare (type u32 sock))
    (when (/= sock +net-fail+)
      (vnet-uplink-close (vnet-stack-uplink s) sock)
      (setf (aref (vnet-stack-tcp-sock s) idx) +net-fail+)))
  (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-free+
        (aref (vnet-stack-tcp-inbound s) idx) 0
        (aref (vnet-stack-tcp-fin-sent s) idx) 0
        (aref (vnet-stack-tcp-guest-fin s) idx) 0
        (aref (vnet-stack-tcp-rtx-cnt s) idx) 0)
  nil)

(defun stack-tcp-find (s gip gport rip rport)
  (declare (type vnet-stack s) (type u32 gip gport rip rport))
  (dotimes (i +stack-max-tcp+)
    (when (and (/= (aref (vnet-stack-tcp-st s) i) +tcp-st-free+)
               (= (aref (vnet-stack-tcp-gip s) i) gip)
               (= (aref (vnet-stack-tcp-gport s) i) gport)
               (= (aref (vnet-stack-tcp-rip s) i) rip)
               (= (aref (vnet-stack-tcp-rport s) i) rport))
      (return-from stack-tcp-find i)))
  +stack-max-tcp+)

(defun stack-tcp-alloc (s)
  (declare (type vnet-stack s))
  (dotimes (i +stack-max-tcp+)
    (when (= (aref (vnet-stack-tcp-st s) i) +tcp-st-free+)
      (return-from stack-tcp-alloc i)))
  +stack-max-tcp+)

(defun stack-tcp-send-rst-in (s buf len)
  "Synthesize and enqueue a TCP RST replying to incoming frame BUF[0..LEN)."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((rlen (vnet-build-tcp-rst buf len (vnet-stack-tmp s) (vnet-stack-gw-mac s))))
    (declare (type u32 rlen))
    (when (> rlen 0)
      (vnet-rxq-push (vnet-stack-rxq s) (vnet-stack-tmp s) rlen)))
  nil)

(defun stack-handle-tcp (s buf len eh ihl tot src-ip dst-ip)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf)
           (type u32 len eh ihl tot src-ip dst-ip))
  (let ((toff (+ eh ihl))
        (avail (- tot ihl)))
    (declare (type u32 toff avail))
    (when (< avail 20) (return-from stack-handle-tcp nil))
    (let* ((sport (nbuf-be16 buf toff))
           (dport (nbuf-be16 buf (+ toff 2)))
           (seq (nbuf-be32 buf (+ toff 4)))
           (ack (nbuf-be32 buf (+ toff 8)))
           (doff (* (ash (aref buf (+ toff 12)) -4) 4))
           (flags (aref buf (+ toff 13)))
           (wnd (nbuf-be16 buf (+ toff 14))))
      (declare (type u32 sport dport seq ack doff flags wnd))
      (when (or (< doff 20) (> doff avail)) (return-from stack-handle-tcp nil))
      (let* ((dlen (- avail doff))
             (doff-abs (+ toff doff))
             (idx (stack-tcp-find s src-ip sport dst-ip dport)))
        (declare (type u32 dlen doff-abs idx))
        ;; Reset on existing connection
        (when (/= (logand flags +tcp-rst+) 0)
          (when (< idx +stack-max-tcp+) (stack-tcp-free s idx))
          (return-from stack-handle-tcp nil))
        ;; Existing TCB?
        (when (< idx +stack-max-tcp+)
          (let* ((st (aref (vnet-stack-tcp-st s) idx))
                 (sock (aref (vnet-stack-tcp-sock s) idx))
                 (una (aref (vnet-stack-tcp-snd-una s) idx))
                 (nxt (aref (vnet-stack-tcp-snd-nxt s) idx))
                 (flight (wrap 32 (- nxt una)))
                 (has-ack (/= (logand flags +tcp-ack+) 0))
                 (ack-delta (wrap 32 (- ack una)))
                 (ack-ok (and has-ack (<= ack-delta flight))))
            (declare (type u32 st sock una nxt flight ack-delta))
            (setf (aref (vnet-stack-tcp-ts s) idx) (vnet-stack-now-us s))
            ;; Accept advertised window verbatim (including 0) on ACK or SYN
            (when (or has-ack (/= (logand flags +tcp-syn+) 0))
              (setf (aref (vnet-stack-tcp-snd-wnd s) idx) wnd))
            ;; Accept ACK strictly within [snd-una, snd-nxt] modulo 2^32
            (when (and ack-ok (> ack-delta 0))
              (setf (aref (vnet-stack-tcp-snd-una s) idx) ack
                    (aref (vnet-stack-tcp-rtx-cnt s) idx) 0
                    (aref (vnet-stack-tcp-rto-us s) idx) +stack-rto-init-us+
                    (aref (vnet-stack-tcp-rtx-us s) idx) (vnet-stack-now-us s)))
            (cond
              ;; Inbound forward: guest answered our SYN with SYN+ACK
              ((= st +tcp-st-syn-sent+)
               (when (and (/= (logand flags +tcp-syn+) 0) ack-ok
                          (= ack (aref (vnet-stack-tcp-snd-nxt s) idx)))
                 (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq 1))
                       (aref (vnet-stack-tcp-st s) idx) +tcp-st-established+)
                 (stack-send-tcp-seg s src-ip sport dst-ip dport
                                     (aref (vnet-stack-tcp-snd-nxt s) idx)
                                     (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                     +tcp-ack+ +stack-rx-wnd+ 0 0)))
              ;; Outbound: guest answered our SYN+ACK with ACK
              ((= st +tcp-st-syn-rcvd+)
               (when (and ack-ok (= ack (aref (vnet-stack-tcp-snd-nxt s) idx)))
                 (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-established+)
                 (when (> dlen 0)
                   (let ((ea (stack-stage s)))
                     (declare (type u32 ea))
                     (when (and (/= ea 0) (= seq (aref (vnet-stack-tcp-rcv-nxt s) idx)))
                       (dotimes (i dlen) (mem-write 8 (+ ea i) (aref buf (+ doff-abs i))))
                       (let ((sent (vnet-uplink-send-stream (vnet-stack-uplink s) sock ea dlen)))
                         (declare (type u32 sent))
                         (when (and (/= sent +net-fail+) (> sent 0))
                           (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq sent)))
                           (stack-send-tcp-seg s src-ip sport dst-ip dport
                                               (aref (vnet-stack-tcp-snd-nxt s) idx)
                                               (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                               +tcp-ack+ +stack-rx-wnd+ 0 0))))))))
              ;; Established, CLOSE-WAIT or FIN-WAIT
              ((or (= st +tcp-st-established+) (= st +tcp-st-fin-wait+) (= st +tcp-st-close-wait+))
               (let ((need-ack 0))
                 (declare (type u32 need-ack))
                 (when (and (or (= st +tcp-st-established+) (= st +tcp-st-fin-wait+))
                            (> dlen 0))
                   (if (= seq (aref (vnet-stack-tcp-rcv-nxt s) idx))
                       (let ((ea (stack-stage s)))
                         (declare (type u32 ea))
                         (when (/= ea 0)
                           (dotimes (i dlen) (mem-write 8 (+ ea i) (aref buf (+ doff-abs i))))
                           (let ((sent (vnet-uplink-send-stream (vnet-stack-uplink s) sock ea dlen)))
                             (declare (type u32 sent))
                             (cond ((/= sent +net-fail+)
                                    (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq sent)))
                                    (setq need-ack 1))
                                   ((= *net-error* +e-again+)
                                    (setq need-ack 1))
                                   (t
                                    (stack-tcp-send-rst-in s buf len)
                                    (stack-tcp-free s idx)
                                    (return-from stack-handle-tcp nil))))))
                       (setq need-ack 1)))
                 (when (and (/= (logand flags +tcp-fin+) 0)
                            (= (aref (vnet-stack-tcp-guest-fin s) idx) 0)
                            (= (wrap 32 (+ seq dlen)) (aref (vnet-stack-tcp-rcv-nxt s) idx)))
                   (setf (aref (vnet-stack-tcp-rcv-nxt s) idx)
                         (wrap 32 (+ (aref (vnet-stack-tcp-rcv-nxt s) idx) 1))
                         (aref (vnet-stack-tcp-guest-fin s) idx) 1)
                   (setq need-ack 1)
                   (net-shutdown sock 1)
                   (when (= st +tcp-st-established+)
                     (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-close-wait+)))
                 (when (= need-ack 1)
                   (stack-send-tcp-seg s src-ip sport dst-ip dport
                                       (aref (vnet-stack-tcp-snd-nxt s) idx)
                                       (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                       +tcp-ack+ +stack-rx-wnd+ 0 0))
                 ;; Close once both FINs are exchanged and our FIN is acknowledged
                 (when (and (= (aref (vnet-stack-tcp-fin-sent s) idx) 1)
                            (= (aref (vnet-stack-tcp-guest-fin s) idx) 1)
                            (= (aref (vnet-stack-tcp-snd-una s) idx)
                               (aref (vnet-stack-tcp-snd-nxt s) idx)))
                   (stack-tcp-free s idx))))
              (t nil)))
          (return-from stack-handle-tcp nil))
        ;; No existing TCB: only a fresh SYN (SYN=1, ACK=0) to a non-gateway IP may open an outbound socket
        (unless (and (/= (logand flags +tcp-syn+) 0) (= (logand flags +tcp-ack+) 0)
                     (/= dst-ip (vnet-stack-gw-ip s))
                     (= (vnet-stack-has-uplink s) 1))
          (stack-tcp-send-rst-in s buf len)
          (return-from stack-handle-tcp nil))
        (let ((slot (stack-tcp-alloc s)))
          (declare (type u32 slot))
          (when (= slot +stack-max-tcp+)
            (stack-tcp-send-rst-in s buf len)
            (return-from stack-handle-tcp nil))
          ;; Route outbound TCP connect through the single uplink choke point
          (let* ((u (vnet-stack-uplink s))
                 (sock (vnet-uplink-reach u +ip-proto-tcp+ +net-fail+ dst-ip dport 0 0)))
            (declare (type vnet-uplink u) (type u32 sock))
            (when (= sock +net-fail+)
              (stack-tcp-send-rst-in s buf len)
              (return-from stack-handle-tcp nil))
            (let ((iss (wrap 32 (+ #x10000000 (* slot #x10000) (wrap 32 (vnet-stack-now-us s)))))
                  (immed (= (vnet-uplink-last-connected u) 1)))
              (declare (type u32 iss))
              (stack-tcp-open-slot s slot
                                   (if immed +tcp-st-syn-rcvd+ +tcp-st-connecting+)
                                   sock 0 src-ip sport dst-ip dport
                                   iss (wrap 32 (+ seq 1)) wnd)
              (setf (vnet-stack-tcp-opened s) (+ (vnet-stack-tcp-opened s) 1))
              (when immed
                (stack-send-tcp-seg s src-ip sport dst-ip dport
                                    iss (wrap 32 (+ seq 1))
                                    (logior +tcp-syn+ +tcp-ack+) +stack-rx-wnd+ 0 0))))))))
  nil)

;;; ---- Stack Tick: inbound loopback forwards, TCP/UDP socket polling -----------------------------

(defun stack-poll-forwards (s)
  "Bind any unstarted inbound TCP forward listeners strictly on 127.0.0.1 and accept connections."
  (declare (type vnet-stack s))
  (when (= (vnet-stack-has-uplink s) 0) (return-from stack-poll-forwards nil))
  (let ((u (vnet-stack-uplink s))
        (now (vnet-stack-now-us s)))
    (declare (type vnet-uplink u) (type u64 now))
    (dotimes (i +stack-max-fwd+)
      (when (= (aref (vnet-stack-fwd-used s) i) 1)
        (let ((lsock (aref (vnet-stack-fwd-sock s) i)))
          (declare (type u32 lsock))
          ;; Lazily open & bind strictly on 127.0.0.1:hport; retry failed bind at most once per 1 s
          (when (and (= lsock +net-fail+)
                     (>= now (aref (vnet-stack-fwd-retry-us s) i)))
            (let ((hport (aref (vnet-stack-fwd-hport s) i))
                  (gport (aref (vnet-stack-fwd-gport s) i)))
              (declare (type u32 hport gport))
              (setf (aref (vnet-stack-fwd-bind-tries s) i)
                    (+ (aref (vnet-stack-fwd-bind-tries s) i) 1))
              (let ((ns (vnet-uplink-listen-loopback u hport)))
                (declare (type u32 ns))
                (if (/= ns +net-fail+)
                    (progn
                      (setf (aref (vnet-stack-fwd-sock s) i) ns
                            (aref (vnet-stack-fwd-warned s) i) 0
                            (aref (vnet-stack-fwd-retry-us s) i) 0)
                      (setq lsock ns))
                    (progn
                      (setf (aref (vnet-stack-fwd-retry-us s) i) (+ now +stack-fwd-retry-us+))
                      (when (= (aref (vnet-stack-fwd-warned s) i) 0)
                        (setf (aref (vnet-stack-fwd-warned s) i) 1)
                        (say 0 "vnet: forward 127.0.0.1:" (udec hport) " -> " (udec gport)
                             " bind failed (retrying every 1s)")))))))
          (when (/= lsock +net-fail+)
            (let ((csock (vnet-uplink-accept u lsock)))
              (declare (type u32 csock))
              (when (/= csock +net-fail+)
                (let ((slot (stack-tcp-alloc s)))
                  (declare (type u32 slot))
                  (if (= slot +stack-max-tcp+)
                      (vnet-uplink-close u csock)
                      (let ((iss (wrap 32 (+ #x20000000 (* slot #x10000) (wrap 32 now))))
                            (rport (stack-next-ephemeral s)))
                        (declare (type u32 iss rport))
                        (stack-tcp-open-slot s slot +tcp-st-syn-sent+ csock 1
                                             (vnet-stack-lease-ip s) (aref (vnet-stack-fwd-gport s) i)
                                             (vnet-stack-gw-ip s) rport iss 0 4096)
                        (setf (vnet-stack-fwd-accepted s) (+ (vnet-stack-fwd-accepted s) 1))
                        (stack-send-tcp-seg s
                                            (vnet-stack-lease-ip s) (aref (vnet-stack-fwd-gport s) i)
                                            (vnet-stack-gw-ip s) rport
                                            iss 0 +tcp-syn+ +stack-rx-wnd+ 0 0)))))))))))
  nil)

(defun stack-poll-tcp (s)
  (declare (type vnet-stack s))
  (let ((now (vnet-stack-now-us s))
        (rxq (vnet-stack-rxq s))
        (tbuf (vnet-stack-tcp-tx-buf s)))
    (declare (type u64 now) (type vnet-rxq rxq) (type (simple-array u8 (262144)) tbuf))
    (dotimes (i +stack-max-tcp+)
      (let ((st (aref (vnet-stack-tcp-st s) i))
            (sock (aref (vnet-stack-tcp-sock s) i)))
        (declare (type u32 st sock))
        (when (and (/= st +tcp-st-free+) (/= sock +net-fail+))
          (let ((ts (aref (vnet-stack-tcp-ts s) i))
                (gip (aref (vnet-stack-tcp-gip s) i))
                (gport (aref (vnet-stack-tcp-gport s) i))
                (rip (aref (vnet-stack-tcp-rip s) i))
                (rport (aref (vnet-stack-tcp-rport s) i)))
            (declare (type u64 ts) (type u32 gip gport rip rport))
            (cond
              ;; Async outbound connect waiting for host completion
              ((= st +tcp-st-connecting+)
               (let ((ev (net-events sock)))
                 (declare (type u32 ev))
                 (cond
                   ((or (/= (logand ev (logior +net-pollerr+ +net-pollhup+ +net-pollnval+)) 0)
                        (>= (- now ts) +stack-conn-timeout-us+))
                    (stack-send-tcp-seg s gip gport rip rport
                                        0 (aref (vnet-stack-tcp-rcv-nxt s) i)
                                        (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                    (stack-tcp-free s i))
                   ((/= (logand ev +net-pollout+) 0)
                    (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-syn-rcvd+
                          (aref (vnet-stack-tcp-ts s) i) now
                          (aref (vnet-stack-tcp-rtx-us s) i) now
                          (aref (vnet-stack-tcp-rtx-cnt s) i) 0)
                    (stack-send-tcp-seg s gip gport rip rport
                                        (aref (vnet-stack-tcp-snd-una s) i)
                                        (aref (vnet-stack-tcp-rcv-nxt s) i)
                                        (logior +tcp-syn+ +tcp-ack+) +stack-rx-wnd+ 0 0)))))
              ;; Waiting for guest SYN+ACK (inbound) or final ACK (outbound): retry at 1 s, 2 s, 4 s then give up
              ((or (= st +tcp-st-syn-sent+) (= st +tcp-st-syn-rcvd+))
               (let* ((cnt (aref (vnet-stack-tcp-rtx-cnt s) i))
                      (rtx-us (aref (vnet-stack-tcp-rtx-us s) i))
                      (delay (ash +stack-syn-rtx-base-us+ (min cnt 2))))
                 (declare (type u32 cnt) (type u64 rtx-us delay))
                 (when (>= (- now rtx-us) delay)
                   (if (>= cnt +stack-syn-rtx-max+)
                       (stack-tcp-free s i)
                       (progn
                         (setf (aref (vnet-stack-tcp-rtx-cnt s) i) (1+ cnt)
                               (aref (vnet-stack-tcp-rtx-us s) i) now
                               (vnet-stack-tcp-retransmits s) (+ (vnet-stack-tcp-retransmits s) 1))
                         (stack-send-tcp-seg s gip gport rip rport
                                             (aref (vnet-stack-tcp-snd-una s) i)
                                             (aref (vnet-stack-tcp-rcv-nxt s) i)
                                             (if (= st +tcp-st-syn-sent+) +tcp-syn+ (logior +tcp-syn+ +tcp-ack+))
                                             +stack-rx-wnd+ 0 0))))))
              ;; Established, CLOSE-WAIT, or FIN-WAIT: timeouts, retransmissions, windowed host->guest send
              ((or (= st +tcp-st-established+) (= st +tcp-st-close-wait+) (= st +tcp-st-fin-wait+))
               ;; Idle timeout for waiting close states
               (when (and (or (= st +tcp-st-fin-wait+) (= st +tcp-st-close-wait+))
                          (>= (- now ts) +stack-idle-wait-us+))
                 (when (= st +tcp-st-close-wait+)
                   (stack-send-tcp-seg s gip gport rip rport
                                       (aref (vnet-stack-tcp-snd-nxt s) i)
                                       (aref (vnet-stack-tcp-rcv-nxt s) i)
                                       (logior +tcp-rst+ +tcp-ack+) 0 0 0))
                 (stack-tcp-free s i)
                 (setq st +tcp-st-free+))
               ;; Retransmit oldest unacknowledged data / FIN on RTO
               (when (/= st +tcp-st-free+)
                 (let* ((una (aref (vnet-stack-tcp-snd-una s) i))
                        (nxt (aref (vnet-stack-tcp-snd-nxt s) i))
                        (flight (wrap 32 (- nxt una)))
                        (rtx-us (aref (vnet-stack-tcp-rtx-us s) i))
                        (rto (aref (vnet-stack-tcp-rto-us s) i)))
                   (declare (type u32 una nxt flight) (type u64 rtx-us rto))
                   (when (and (> flight 0) (>= (- now rtx-us) rto)
                              (< (vnet-rxq-count rxq) (- +vnet-rxq-slots+ 2)))
                     (let ((cnt (aref (vnet-stack-tcp-rtx-cnt s) i)))
                       (declare (type u32 cnt))
                       (if (>= cnt +stack-rtx-max+)
                           (progn
                             (stack-send-tcp-seg s gip gport rip rport
                                                 nxt (aref (vnet-stack-tcp-rcv-nxt s) i)
                                                 (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                             (stack-tcp-free s i)
                             (setq st +tcp-st-free+))
                           (let* ((fin-p (= (aref (vnet-stack-tcp-fin-sent s) i) 1))
                                  (data-flight (if (and fin-p (> flight 0)) (1- flight) flight)))
                             (declare (type u32 data-flight))
                             (setf (aref (vnet-stack-tcp-rtx-cnt s) i) (1+ cnt)
                                   (aref (vnet-stack-tcp-rtx-us s) i) now
                                   (aref (vnet-stack-tcp-rto-us s) i) (min (* rto 2) +stack-rto-max-us+)
                                   (vnet-stack-tcp-retransmits s) (+ (vnet-stack-tcp-retransmits s) 1))
                             (if (> data-flight 0)
                                 (stack-send-tcp-from-buf s i una (min +stack-mss+ data-flight)
                                                          (logior +tcp-psh+ +tcp-ack+))
                                 (stack-send-tcp-seg s gip gport rip rport
                                                     una (aref (vnet-stack-tcp-rcv-nxt s) i)
                                                     (logior +tcp-fin+ +tcp-ack+) +stack-rx-wnd+ 0 0))))))))
               ;; Send new host data strictly within (min snd-wnd +stack-tx-win+) - flight (0 at window 0)
               (when (or (= st +tcp-st-established+) (= st +tcp-st-close-wait+))
                 (let ((ev (net-events sock)))
                   (declare (type u32 ev))
                   (cond
                     ((/= (logand ev (logior +net-pollerr+ +net-pollnval+)) 0)
                      (stack-send-tcp-seg s gip gport rip rport
                                          (aref (vnet-stack-tcp-snd-nxt s) i)
                                          (aref (vnet-stack-tcp-rcv-nxt s) i)
                                          (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                      (stack-tcp-free s i))
                     ((/= (logand ev (logior +net-pollin+ +net-pollhup+)) 0)
                      (let ((ea (stack-stage s))
                            (segs 0))
                        (declare (type u32 ea segs))
                        (when (/= ea 0)
                          (loop while (and (< segs 8)
                                           (< (vnet-rxq-count rxq) (- +vnet-rxq-slots+ 2))) do
                            (let* ((una (aref (vnet-stack-tcp-snd-una s) i))
                                   (nxt (aref (vnet-stack-tcp-snd-nxt s) i))
                                   (flight (wrap 32 (- nxt una)))
                                   (eff-wnd (min (aref (vnet-stack-tcp-snd-wnd s) i) +stack-tx-win+))
                                   (avail (if (> eff-wnd flight) (- eff-wnd flight) 0)))
                              (declare (type u32 una nxt flight eff-wnd avail))
                              (when (= avail 0) (return))
                              (let ((n (net-recv sock ea (min +stack-mss+ avail) 0)))
                                (declare (type u32 n))
                                (cond
                                  ((= n +net-fail+)
                                   (unless (= *net-error* +e-again+)
                                     (stack-send-tcp-seg s gip gport rip rport
                                                         nxt (aref (vnet-stack-tcp-rcv-nxt s) i)
                                                         (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                                     (stack-tcp-free s i))
                                   (return))
                                  ((= n 0)
                                   ;; Host EOF -> send FIN+ACK
                                   (setf (aref (vnet-stack-tcp-snd-nxt s) i) (wrap 32 (+ nxt 1))
                                         (aref (vnet-stack-tcp-fin-sent s) i) 1
                                         (aref (vnet-stack-tcp-ts s) i) now)
                                   (when (= flight 0)
                                     (setf (aref (vnet-stack-tcp-rtx-us s) i) now
                                           (aref (vnet-stack-tcp-rto-us s) i) +stack-rto-init-us+
                                           (aref (vnet-stack-tcp-rtx-cnt s) i) 0))
                                   (stack-send-tcp-seg s gip gport rip rport
                                                       nxt (aref (vnet-stack-tcp-rcv-nxt s) i)
                                                       (logior +tcp-fin+ +tcp-ack+) +stack-rx-wnd+ 0 0)
                                   (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-fin-wait+)
                                   (return))
                                  (t
                                   (let ((base (ash i 14)))
                                     (declare (type u32 base))
                                     (dotimes (k n)
                                       (setf (aref tbuf (+ base (logand (wrap 32 (+ nxt k)) +stack-tx-win-mask+)))
                                             (mem-read 8 (+ ea k)))))
                                   (setf (aref (vnet-stack-tcp-snd-nxt s) i) (wrap 32 (+ nxt n))
                                         (aref (vnet-stack-tcp-ts s) i) now)
                                   (when (= flight 0)
                                     (setf (aref (vnet-stack-tcp-rtx-us s) i) now
                                           (aref (vnet-stack-tcp-rto-us s) i) +stack-rto-init-us+
                                           (aref (vnet-stack-tcp-rtx-cnt s) i) 0))
                                   (stack-send-tcp-from-buf s i nxt n (logior +tcp-psh+ +tcp-ack+))
                                   (setq segs (1+ segs))))))))))))))
              (t nil)))))))
  nil)

(defun stack-poll-udp (s)
  (declare (type vnet-stack s))
  (let ((now (vnet-stack-now-us s)))
    (declare (type u64 now))
    (dotimes (i +stack-max-udp+)
      (when (= (aref (vnet-stack-udp-used s) i) 1)
        (let ((sock (aref (vnet-stack-udp-sock s) i)))
          (declare (type u32 sock))
          (cond
            ((>= (- now (aref (vnet-stack-udp-ts s) i)) +stack-udp-idle-us+)
             (vnet-uplink-close (vnet-stack-uplink s) sock)
             (setf (aref (vnet-stack-udp-used s) i) 0
                   (aref (vnet-stack-udp-sock s) i) +net-fail+))
            ((and (/= sock +net-fail+) (/= (logand (net-events sock) +net-pollin+) 0))
             (let ((ea (stack-stage s))
                   (rip (aref (vnet-stack-udp-rip s) i))
                   (rport (aref (vnet-stack-udp-rport s) i)))
               (declare (type u32 ea rip rport))
               (when (/= ea 0)
                 (let ((lim 0))
                   (declare (type u32 lim))
                   (loop while (and (< lim 8)
                                    (< (vnet-rxq-count (vnet-stack-rxq s)) (- +vnet-rxq-slots+ 1))) do
                     (let ((n (net-recv sock ea 1472 0)))
                       (declare (type u32 n))
                       (when (= n +net-fail+) (return))
                       ;; Pass reply on ONLY when source matches this flow's remote IP and port
                       (if (and (= *net-a4* rip) (= *net-port* rport) (<= (+ 42 n) +vnet-frame-max+))
                           (let ((out (vnet-stack-tmp s)))
                             (declare (type (simple-array u8 (2048)) out))
                             (dotimes (k n) (setf (aref out (+ 42 k)) (mem-read 8 (+ ea k))))
                             (setf (aref (vnet-stack-udp-ts s) i) now)
                             (stack-send-udp-frame s (vnet-stack-guest-mac s)
                                                   rip rport
                                                   (aref (vnet-stack-udp-gip s) i)
                                                   (aref (vnet-stack-udp-gport s) i)
                                                   n))
                           (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1)))
                       (setq lim (1+ lim)))))))))))))
  nil)

(defun vnet-stack-loaded (s)
  "After a state load: reset active guest TCP connections whose host sockets are gone,
   and mark forward listeners to re-bind on the next tick."
  (declare (type vnet-stack s))
  (dotimes (i +stack-max-tcp+)
    (when (/= (aref (vnet-stack-tcp-st s) i) +tcp-st-free+)
      (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                          (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                          (aref (vnet-stack-tcp-snd-nxt s) i)
                          (aref (vnet-stack-tcp-rcv-nxt s) i)
                          (logior +tcp-rst+ +tcp-ack+) 0 0 0)
      (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-free+
            (aref (vnet-stack-tcp-sock s) i) +net-fail+
            (aref (vnet-stack-tcp-fin-sent s) i) 0
            (aref (vnet-stack-tcp-guest-fin s) i) 0
            (aref (vnet-stack-tcp-rtx-cnt s) i) 0)))
  (dotimes (i +stack-max-udp+)
    (setf (aref (vnet-stack-udp-used s) i) 0
          (aref (vnet-stack-udp-sock s) i) +net-fail+))
  (dotimes (i +stack-max-fwd+)
    (setf (aref (vnet-stack-fwd-sock s) i) +net-fail+
          (aref (vnet-stack-fwd-retry-us s) i) 0
          (aref (vnet-stack-fwd-warned s) i) 0))
  nil)

;;; ---- Uniform VNet node steps for `stack' -------------------------------------------------------

(defun vnet-stack-out (s buf len)
  "Handle an L2 frame BUF[0..LEN) from the card's side -> 0 (terminated in stack)."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((eh (vnet-eth-hdr-len buf len))
        (etype (vnet-eth-type buf len)))
    (declare (type u32 eh etype))
    (when (= eh 0)
      (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1))
      (return-from vnet-stack-out 0))
    (cond
      ((= etype +eth-arp+) (stack-handle-arp s buf len eh))
      ((= etype +eth-ipv4+)
       (when (>= len (+ eh 20))
         (let* ((ver (ash (aref buf eh) -4))
                (ihl (* (logand (aref buf eh) #x0F) 4))
                (tot (nbuf-be16 buf (+ eh 2)))
                (frag (logand (nbuf-be16 buf (+ eh 6)) #x3FFF))
                (proto (aref buf (+ eh 9)))
                (src-ip (nbuf-be32 buf (+ eh 12)))
                (dst-ip (nbuf-be32 buf (+ eh 16))))
           (declare (type u32 ver ihl tot frag proto src-ip dst-ip))
           (when (and (= ver 4) (>= ihl 20) (>= tot ihl) (<= (+ eh tot) len) (= frag 0))
             (when (/= src-ip 0) (stack-learn-guest-mac s buf))
             (cond
               ((= proto +ip-proto-icmp+) (stack-handle-icmp s buf len eh ihl tot src-ip dst-ip))
               ((= proto +ip-proto-udp+)  (stack-handle-udp s buf len eh ihl tot src-ip dst-ip))
               ((= proto +ip-proto-tcp+)  (stack-handle-tcp s buf len eh ihl tot src-ip dst-ip))
               (t (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1))))))))
      (t (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1)))))
  0)

(defun vnet-stack-in (s buf len)
  "Pass an inbound L2 frame through stack -> 1."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore s buf len))
  1)

(defun vnet-stack-tick (s us)
  "Advance stack clock by US microseconds; poll host forwards/TCP/UDP at most once per 1 ms."
  (declare (type vnet-stack s) (type u64 us))
  (let ((now (+ (vnet-stack-now-us s) us)))
    (declare (type u64 now))
    (setf (vnet-stack-now-us s) now)
    (when (>= (- now (vnet-stack-last-poll-us s)) +vnet-host-poll-us+)
      (setf (vnet-stack-last-poll-us s) now
            (vnet-stack-host-polls s) (+ (vnet-stack-host-polls s) 1))
      (stack-poll-forwards s)
      (stack-poll-tcp s)
      (stack-poll-udp s)))
  nil)
