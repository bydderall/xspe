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
(defconstant +dhcp-release+     7)

(defconstant +stack-max-tcp+    16)
(defconstant +stack-max-udp+    16)
(defconstant +stack-max-fwd+    8)
(defconstant +stack-stage-size+ 2048)
(defconstant +stack-mss+        1460)
(defconstant +stack-rx-wnd+     16384)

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
      ;; Never send an ICMP error about an ICMP error (types 3, 4, 5, 11, 12)
      (when (and (= proto +ip-proto-icmp+) (>= tot (+ ihl 1)))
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

;;; ---- Uplink node (`uplink') --------------------------------------------------------------------

(defstruct (vnet-uplink (:conc-name vnet-uplink-))
  (opened 0 :type u64)                     ; sockets opened via net-open
  (closed 0 :type u64)                     ; sockets closed via net-close
  (active 0 :type u32)                     ; currently open sockets
  (tx-dropped 0 :type u64)                 ; raw L2 frames dropped (raw backend not in step 1)
  (rx-frames 0 :type u64))

(defun vnet-uplink-reset (u)
  (declare (type vnet-uplink u))
  (setf (vnet-uplink-opened u) 0 (vnet-uplink-closed u) 0 (vnet-uplink-active u) 0
        (vnet-uplink-tx-dropped u) 0 (vnet-uplink-rx-frames u) 0)
  nil)

(defun vnet-uplink-open (u domain type proto)
  "Open a socket on lib:net through uplink U, counting every socket opened."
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
  "Poll host sockets once per machine tick."
  (declare (type vnet-uplink u) (type u64 us) (ignore u us))
  (net-tick)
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
  ;; Counters
  (arp-replies 0 :type u64)
  (icmp-replies 0 :type u64)
  (dhcp-offers 0 :type u64)
  (dhcp-acks 0 :type u64)
  (tcp-opened 0 :type u64)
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
  (fwd-sock (make-array 8 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (8))))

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
  (setf (vnet-stack-stage-ea s) 0
        (vnet-stack-lease-active s) 0
        (vnet-stack-ip-id s) 1
        (vnet-stack-next-port s) 49152
        (vnet-stack-now-us s) 0
        (vnet-stack-arp-replies s) 0
        (vnet-stack-icmp-replies s) 0
        (vnet-stack-dhcp-offers s) 0
        (vnet-stack-dhcp-acks s) 0
        (vnet-stack-tcp-opened s) 0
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
            (aref (vnet-stack-fwd-sock s) i) +net-fail+)))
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
            (aref (vnet-stack-fwd-sock s) i) +net-fail+)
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
  "Process a DHCP client request (BOOTREQUEST) and reply with OFFER/ACK (no Option 6 DNS when dns-ip=0)."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 uoff ulen))
  (let ((boff (+ uoff 8))
        (blen (- ulen 8)))
    (declare (type u32 boff blen))
    (when (or (< blen 240) (/= (aref buf boff) 1)
              (/= (nbuf-be32 buf (+ boff 236)) +dhcp-magic+))
      (return-from stack-handle-dhcp nil))
    ;; Scan DHCP options for Option 53 (DHCP Message Type)
    (let ((pos (+ boff 240))
          (end (+ boff blen))
          (mtype 0))
      (declare (type u32 pos end mtype))
      (loop while (< pos end) do
        (let ((opt (aref buf pos)))
          (declare (type u32 opt))
          (cond ((= opt 0) (setq pos (1+ pos)))
                ((= opt 255) (return))
                ((>= (1+ pos) end) (return))
                (t (let ((olen (aref buf (1+ pos))))
                     (declare (type u32 olen))
                     (when (and (= opt 53) (>= olen 1) (< (+ pos 2) end))
                       (setq mtype (aref buf (+ pos 2))))
                     (setq pos (+ pos 2 olen)))))))
      (when (= mtype +dhcp-release+)
        (setf (vnet-stack-lease-active s) 0)
        (return-from stack-handle-dhcp nil))
      (unless (or (= mtype +dhcp-discover+) (= mtype +dhcp-request+))
        (return-from stack-handle-dhcp nil))
      (let* ((reply-type (if (= mtype +dhcp-discover+) +dhcp-offer+ +dhcp-ack+))
             (out (vnet-stack-tmp s))
             (p 42)
             (flags (nbuf-be16 buf (+ boff 10))))
        (declare (type u32 reply-type p flags)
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
        ;; YIADDR = lease-ip, SIADDR = gw-ip
        (nbuf-put-be32 out (+ p 16) (vnet-stack-lease-ip s))
        (nbuf-put-be32 out (+ p 20) (vnet-stack-gw-ip s))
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
            (setq o (+ o 6)))
          ;; Option 255: End
          (setf (aref out o) 255)
          (setq o (1+ o))
          ;; Pad BOOTP reply to at least 300 bytes
          (loop while (< (- o p) 300) do (setf (aref out o) 0) (setq o (1+ o)))
          (let ((use-bcast (or (logbitp 15 flags) (= (nbuf-be32 buf (+ boff 12)) 0))))
            (stack-send-udp-frame s
                                  (if use-bcast *vnet-bcast-mac* (vnet-stack-guest-mac s))
                                  (vnet-stack-gw-ip s) +dhcp-server-port+
                                  (if use-bcast #xFFFFFFFF (vnet-stack-lease-ip s))
                                  +dhcp-client-port+
                                  (- o p))))
        (if (= reply-type +dhcp-offer+)
            (setf (vnet-stack-dhcp-offers s) (+ (vnet-stack-dhcp-offers s) 1))
            (setf (vnet-stack-lease-active s) 1
                  (vnet-stack-dhcp-acks s) (+ (vnet-stack-dhcp-acks s) 1))))))
  nil)

;;; ---- UDP Flows (RFC 768) -----------------------------------------------------------------------

(defun stack-find-or-alloc-udp (s gip gport rip rport)
  "Find existing UDP flow or open a new lib:net datagram socket -> slot index, or +STACK-MAX-UDP+."
  (declare (type vnet-stack s) (type u32 gip gport rip rport))
  (dotimes (i +stack-max-udp+)
    (when (and (= (aref (vnet-stack-udp-used s) i) 1)
               (= (aref (vnet-stack-udp-gport s) i) gport)
               (= (aref (vnet-stack-udp-rip s) i) rip)
               (= (aref (vnet-stack-udp-rport s) i) rport))
      (setf (aref (vnet-stack-udp-ts s) i) (vnet-stack-now-us s))
      (return-from stack-find-or-alloc-udp i)))
  (when (= (vnet-stack-has-uplink s) 0) (return-from stack-find-or-alloc-udp +stack-max-udp+))
  ;; Find free slot (or evict oldest)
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
    (let ((sock (vnet-uplink-open (vnet-stack-uplink s) +net-inet+ +net-dgram+ 17)))
      (declare (type u32 sock))
      (when (= sock +net-fail+) (return-from stack-find-or-alloc-udp +stack-max-udp+))
      (net-set-nonblock sock 1)
      (setf (aref (vnet-stack-udp-used s) slot) 1
            (aref (vnet-stack-udp-sock s) slot) sock
            (aref (vnet-stack-udp-gip s) slot) gip
            (aref (vnet-stack-udp-gport s) slot) gport
            (aref (vnet-stack-udp-rip s) slot) rip
            (aref (vnet-stack-udp-rport s) slot) rport
            (aref (vnet-stack-udp-ts s) slot) (vnet-stack-now-us s)
            (vnet-stack-udp-opened s) (+ (vnet-stack-udp-opened s) 1))
      slot)))

(defun stack-handle-udp (s buf eh ihl tot src-ip dst-ip)
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf)
           (type u32 eh ihl tot src-ip dst-ip))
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
      ;; Forward UDP datagram through uplink socket
      (let ((slot (stack-find-or-alloc-udp s src-ip sport dst-ip dport)))
        (declare (type u32 slot))
        (when (= slot +stack-max-udp+)
          (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1))
          (return-from stack-handle-udp nil))
        (let ((ea (stack-stage s))
              (plen (- ulen 8))
              (sock (aref (vnet-stack-udp-sock s) slot)))
          (declare (type u32 ea plen sock))
          (when (= ea 0) (return-from stack-handle-udp nil))
          (dotimes (i plen) (mem-write 8 (+ ea i) (aref buf (+ uoff 8 i))))
          (net-addr-v4 dst-ip dport)
          (net-send sock ea plen 0 1)))))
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

(defun stack-tcp-free (s idx)
  (declare (type vnet-stack s) (type u32 idx))
  (let ((sock (aref (vnet-stack-tcp-sock s) idx)))
    (declare (type u32 sock))
    (when (/= sock +net-fail+)
      (vnet-uplink-close (vnet-stack-uplink s) sock)
      (setf (aref (vnet-stack-tcp-sock s) idx) +net-fail+)))
  (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-free+
        (aref (vnet-stack-tcp-inbound s) idx) 0)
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
          (let ((st (aref (vnet-stack-tcp-st s) idx))
                (sock (aref (vnet-stack-tcp-sock s) idx)))
            (declare (type u32 st sock))
            (setf (aref (vnet-stack-tcp-ts s) idx) (vnet-stack-now-us s)
                  (aref (vnet-stack-tcp-snd-wnd s) idx) (max wnd 1))
            (when (/= (logand flags +tcp-ack+) 0)
              (setf (aref (vnet-stack-tcp-snd-una s) idx) ack))
            (cond
              ;; Inbound forward: guest answered our SYN with SYN+ACK
              ((= st +tcp-st-syn-sent+)
               (when (and (/= (logand flags +tcp-syn+) 0) (/= (logand flags +tcp-ack+) 0)
                          (= ack (aref (vnet-stack-tcp-snd-nxt s) idx)))
                 (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq 1))
                       (aref (vnet-stack-tcp-st s) idx) +tcp-st-established+)
                 (stack-send-tcp-seg s src-ip sport dst-ip dport
                                     (aref (vnet-stack-tcp-snd-nxt s) idx)
                                     (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                     +tcp-ack+ +stack-rx-wnd+ 0 0)))
              ;; Outbound: guest answered our SYN+ACK with ACK
              ((= st +tcp-st-syn-rcvd+)
               (when (and (/= (logand flags +tcp-ack+) 0)
                          (= ack (aref (vnet-stack-tcp-snd-nxt s) idx)))
                 (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-established+)
                 (when (> dlen 0)
                   (let ((ea (stack-stage s)))
                     (declare (type u32 ea))
                     (when (and (/= ea 0) (= seq (aref (vnet-stack-tcp-rcv-nxt s) idx)))
                       (dotimes (i dlen) (mem-write 8 (+ ea i) (aref buf (+ doff-abs i))))
                       (let ((sent (net-send sock ea dlen 0 0)))
                         (declare (type u32 sent))
                         (when (and (/= sent +net-fail+) (> sent 0))
                           (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq sent)))
                           (stack-send-tcp-seg s src-ip sport dst-ip dport
                                               (aref (vnet-stack-tcp-snd-nxt s) idx)
                                               (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                               +tcp-ack+ +stack-rx-wnd+ 0 0))))))))
              ;; Established or FIN-WAIT: deliver in-order guest payload to host socket
              ((or (= st +tcp-st-established+) (= st +tcp-st-fin-wait+))
               (let ((need-ack 0))
                 (declare (type u32 need-ack))
                 (when (and (> dlen 0) (= seq (aref (vnet-stack-tcp-rcv-nxt s) idx)))
                   (let ((ea (stack-stage s)))
                     (declare (type u32 ea))
                     (when (/= ea 0)
                       (dotimes (i dlen) (mem-write 8 (+ ea i) (aref buf (+ doff-abs i))))
                       (let ((sent (net-send sock ea dlen 0 0)))
                         (declare (type u32 sent))
                         (cond ((/= sent +net-fail+)
                                (setf (aref (vnet-stack-tcp-rcv-nxt s) idx) (wrap 32 (+ seq sent)))
                                (setq need-ack 1))
                               ((= *net-error* +e-again+)
                                (setq need-ack 1))
                               (t
                                (stack-tcp-send-rst-in s buf len)
                                (stack-tcp-free s idx)
                                (return-from stack-handle-tcp nil)))))))
                 (when (and (/= (logand flags +tcp-fin+) 0)
                            (= (wrap 32 (+ seq dlen)) (aref (vnet-stack-tcp-rcv-nxt s) idx)))
                   (setf (aref (vnet-stack-tcp-rcv-nxt s) idx)
                         (wrap 32 (+ (aref (vnet-stack-tcp-rcv-nxt s) idx) 1)))
                   (setq need-ack 1)
                   (net-shutdown sock 1)
                   (if (= st +tcp-st-fin-wait+)
                       (progn
                         (stack-send-tcp-seg s src-ip sport dst-ip dport
                                             (aref (vnet-stack-tcp-snd-nxt s) idx)
                                             (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                             +tcp-ack+ +stack-rx-wnd+ 0 0)
                         (stack-tcp-free s idx)
                         (return-from stack-handle-tcp nil))
                       (setf (aref (vnet-stack-tcp-st s) idx) +tcp-st-close-wait+)))
                 (when (= need-ack 1)
                   (stack-send-tcp-seg s src-ip sport dst-ip dport
                                       (aref (vnet-stack-tcp-snd-nxt s) idx)
                                       (aref (vnet-stack-tcp-rcv-nxt s) idx)
                                       +tcp-ack+ +stack-rx-wnd+ 0 0))))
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
          (let ((sock (vnet-uplink-open (vnet-stack-uplink s) +net-inet+ +net-stream+ 6)))
            (declare (type u32 sock))
            (when (= sock +net-fail+)
              (stack-tcp-send-rst-in s buf len)
              (return-from stack-handle-tcp nil))
            (net-set-nonblock sock 1)
            (net-addr-v4 dst-ip dport)
            (let ((rc (net-connect sock))
                  (iss (wrap 32 (+ #x10000000 (* slot #x10000) (wrap 32 (vnet-stack-now-us s))))))
              (declare (type u32 rc iss))
              (cond
                ((= rc 0)
                 ;; Connected immediately (e.g. loopnet)
                 (setf (aref (vnet-stack-tcp-st s) slot) +tcp-st-syn-rcvd+
                       (aref (vnet-stack-tcp-sock s) slot) sock
                       (aref (vnet-stack-tcp-inbound s) slot) 0
                       (aref (vnet-stack-tcp-gip s) slot) src-ip
                       (aref (vnet-stack-tcp-gport s) slot) sport
                       (aref (vnet-stack-tcp-rip s) slot) dst-ip
                       (aref (vnet-stack-tcp-rport s) slot) dport
                       (aref (vnet-stack-tcp-snd-una s) slot) iss
                       (aref (vnet-stack-tcp-snd-nxt s) slot) (wrap 32 (+ iss 1))
                       (aref (vnet-stack-tcp-rcv-nxt s) slot) (wrap 32 (+ seq 1))
                       (aref (vnet-stack-tcp-snd-wnd s) slot) (max wnd 1)
                       (aref (vnet-stack-tcp-ts s) slot) (vnet-stack-now-us s)
                       (vnet-stack-tcp-opened s) (+ (vnet-stack-tcp-opened s) 1))
                 (stack-send-tcp-seg s src-ip sport dst-ip dport
                                     iss (wrap 32 (+ seq 1))
                                     (logior +tcp-syn+ +tcp-ack+) +stack-rx-wnd+ 0 0))
                ((or (= *net-error* +e-inprogress+) (= *net-error* +e-again+))
                 ;; Async connect in progress; finish in vnet-stack-tick
                 (setf (aref (vnet-stack-tcp-st s) slot) +tcp-st-connecting+
                       (aref (vnet-stack-tcp-sock s) slot) sock
                       (aref (vnet-stack-tcp-inbound s) slot) 0
                       (aref (vnet-stack-tcp-gip s) slot) src-ip
                       (aref (vnet-stack-tcp-gport s) slot) sport
                       (aref (vnet-stack-tcp-rip s) slot) dst-ip
                       (aref (vnet-stack-tcp-rport s) slot) dport
                       (aref (vnet-stack-tcp-snd-una s) slot) iss
                       (aref (vnet-stack-tcp-snd-nxt s) slot) (wrap 32 (+ iss 1))
                       (aref (vnet-stack-tcp-rcv-nxt s) slot) (wrap 32 (+ seq 1))
                       (aref (vnet-stack-tcp-snd-wnd s) slot) (max wnd 1)
                       (aref (vnet-stack-tcp-ts s) slot) (vnet-stack-now-us s)
                       (vnet-stack-tcp-opened s) (+ (vnet-stack-tcp-opened s) 1)))
                (t
                 (vnet-uplink-close (vnet-stack-uplink s) sock)
                 (stack-tcp-send-rst-in s buf len)))))))))
  nil)

;;; ---- Stack Tick: inbound loopback forwards, TCP/UDP socket polling -----------------------------

(defun stack-poll-forwards (s)
  "Bind any unstarted inbound TCP forward listeners strictly on 127.0.0.1 and accept connections."
  (declare (type vnet-stack s))
  (when (= (vnet-stack-has-uplink s) 0) (return-from stack-poll-forwards nil))
  (dotimes (i +stack-max-fwd+)
    (when (= (aref (vnet-stack-fwd-used s) i) 1)
      (let ((lsock (aref (vnet-stack-fwd-sock s) i)))
        (declare (type u32 lsock))
        ;; Lazily open & bind strictly on 127.0.0.1:hport
        (when (= lsock +net-fail+)
          (let ((ns (vnet-uplink-open (vnet-stack-uplink s) +net-inet+ +net-stream+ 6)))
            (declare (type u32 ns))
            (when (/= ns +net-fail+)
              (net-set-nonblock ns 1)
              (net-setopt ns +net-sol-socket+ 2 1) ; SO_REUSEADDR
              ;; Bind STRICTLY to loopback 127.0.0.1 (#x7F000001) — never 0.0.0.0!
              (net-addr-v4 #x7F000001 (aref (vnet-stack-fwd-hport s) i))
              (if (and (= (net-bind ns) 0) (= (net-listen ns 4) 0))
                  (progn (setf (aref (vnet-stack-fwd-sock s) i) ns)
                         (setq lsock ns))
                  (vnet-uplink-close (vnet-stack-uplink s) ns)))))
        (when (/= lsock +net-fail+)
          (let ((csock (net-accept lsock)))
            (declare (type u32 csock))
            (when (/= csock +net-fail+)
              ;; Count the accepted socket on uplink
              (setf (vnet-uplink-opened (vnet-stack-uplink s))
                    (+ (vnet-uplink-opened (vnet-stack-uplink s)) 1)
                    (vnet-uplink-active (vnet-stack-uplink s))
                    (+ (vnet-uplink-active (vnet-stack-uplink s)) 1))
              (net-set-nonblock csock 1)
              (let ((slot (stack-tcp-alloc s)))
                (declare (type u32 slot))
                (if (= slot +stack-max-tcp+)
                    (vnet-uplink-close (vnet-stack-uplink s) csock)
                    (let ((iss (wrap 32 (+ #x20000000 (* slot #x10000) (wrap 32 (vnet-stack-now-us s)))))
                          (rport (stack-next-ephemeral s)))
                      (declare (type u32 iss rport))
                      (setf (aref (vnet-stack-tcp-st s) slot) +tcp-st-syn-sent+
                            (aref (vnet-stack-tcp-sock s) slot) csock
                            (aref (vnet-stack-tcp-inbound s) slot) 1
                            (aref (vnet-stack-tcp-gip s) slot) (vnet-stack-lease-ip s)
                            (aref (vnet-stack-tcp-gport s) slot) (aref (vnet-stack-fwd-gport s) i)
                            (aref (vnet-stack-tcp-rip s) slot) (vnet-stack-gw-ip s)
                            (aref (vnet-stack-tcp-rport s) slot) rport
                            (aref (vnet-stack-tcp-snd-una s) slot) iss
                            (aref (vnet-stack-tcp-snd-nxt s) slot) (wrap 32 (+ iss 1))
                            (aref (vnet-stack-tcp-rcv-nxt s) slot) 0
                            (aref (vnet-stack-tcp-snd-wnd s) slot) 4096
                            (aref (vnet-stack-tcp-ts s) slot) (vnet-stack-now-us s)
                            (vnet-stack-fwd-accepted s) (+ (vnet-stack-fwd-accepted s) 1))
                      (stack-send-tcp-seg s
                                          (vnet-stack-lease-ip s) (aref (vnet-stack-fwd-gport s) i)
                                          (vnet-stack-gw-ip s) rport
                                          iss 0 +tcp-syn+ +stack-rx-wnd+ 0 0))))))))))
  nil)

(defun stack-poll-tcp (s)
  (declare (type vnet-stack s))
  (dotimes (i +stack-max-tcp+)
    (let ((st (aref (vnet-stack-tcp-st s) i))
          (sock (aref (vnet-stack-tcp-sock s) i)))
      (declare (type u32 st sock))
      (when (and (/= st +tcp-st-free+) (/= sock +net-fail+))
        (cond
          ((= st +tcp-st-connecting+)
           (let ((ev (net-events sock)))
             (declare (type u32 ev))
             (cond
               ((/= (logand ev (logior +net-pollerr+ +net-pollhup+ +net-pollnval+)) 0)
                (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                    (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                    0 (aref (vnet-stack-tcp-rcv-nxt s) i)
                                    (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                (stack-tcp-free s i))
               ((/= (logand ev +net-pollout+) 0)
                (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-syn-rcvd+)
                (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                    (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                    (aref (vnet-stack-tcp-snd-una s) i)
                                    (aref (vnet-stack-tcp-rcv-nxt s) i)
                                    (logior +tcp-syn+ +tcp-ack+) +stack-rx-wnd+ 0 0)))))
          ((or (= st +tcp-st-established+) (= st +tcp-st-close-wait+))
           ;; Poll for incoming data from host socket
           (let ((ev (net-events sock)))
             (declare (type u32 ev))
             (cond
               ((/= (logand ev (logior +net-pollerr+ +net-pollnval+)) 0)
                (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                    (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                    (aref (vnet-stack-tcp-snd-nxt s) i)
                                    (aref (vnet-stack-tcp-rcv-nxt s) i)
                                    (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                (stack-tcp-free s i))
               ((/= (logand ev +net-pollin+) 0)
                (let ((ea (stack-stage s)))
                  (declare (type u32 ea))
                  (when (and (/= ea 0) (< (vnet-rxq-count (vnet-stack-rxq s)) (- +vnet-rxq-slots+ 2)))
                    (let ((n (net-recv sock ea (min +stack-mss+ (aref (vnet-stack-tcp-snd-wnd s) i)) 0)))
                      (declare (type u32 n))
                      (cond
                        ((= n +net-fail+)
                         (unless (= *net-error* +e-again+)
                           (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                               (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                               (aref (vnet-stack-tcp-snd-nxt s) i)
                                               (aref (vnet-stack-tcp-rcv-nxt s) i)
                                               (logior +tcp-rst+ +tcp-ack+) 0 0 0)
                           (stack-tcp-free s i)))
                        ((= n 0)
                         ;; Host EOF -> send FIN+ACK
                         (let ((seq (aref (vnet-stack-tcp-snd-nxt s) i)))
                           (declare (type u32 seq))
                           (setf (aref (vnet-stack-tcp-snd-nxt s) i) (wrap 32 (+ seq 1)))
                           (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                               (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                               seq (aref (vnet-stack-tcp-rcv-nxt s) i)
                                               (logior +tcp-fin+ +tcp-ack+) +stack-rx-wnd+ 0 0)
                           (if (= st +tcp-st-close-wait+)
                               (stack-tcp-free s i)
                               (setf (aref (vnet-stack-tcp-st s) i) +tcp-st-fin-wait+))))
                        (t
                         (let ((seq (aref (vnet-stack-tcp-snd-nxt s) i)))
                           (declare (type u32 seq))
                           (setf (aref (vnet-stack-tcp-snd-nxt s) i) (wrap 32 (+ seq n)))
                           (stack-send-tcp-seg s (aref (vnet-stack-tcp-gip s) i) (aref (vnet-stack-tcp-gport s) i)
                                               (aref (vnet-stack-tcp-rip s) i) (aref (vnet-stack-tcp-rport s) i)
                                               seq (aref (vnet-stack-tcp-rcv-nxt s) i)
                                               (logior +tcp-psh+ +tcp-ack+) +stack-rx-wnd+ ea n)))))))))))
          (t nil)))))
  nil)

(defun stack-poll-udp (s)
  (declare (type vnet-stack s))
  (dotimes (i +stack-max-udp+)
    (when (= (aref (vnet-stack-udp-used s) i) 1)
      (let ((sock (aref (vnet-stack-udp-sock s) i)))
        (declare (type u32 sock))
        (when (and (/= sock +net-fail+) (/= (logand (net-events sock) +net-pollin+) 0))
          (let ((ea (stack-stage s)))
            (declare (type u32 ea))
            (when (/= ea 0)
              (let ((n (net-recv sock ea 1472 0)))
                (declare (type u32 n))
                (when (and (/= n +net-fail+) (<= (+ 42 n) +vnet-frame-max+))
                  (let ((out (vnet-stack-tmp s)))
                    (declare (type (simple-array u8 (2048)) out))
                    (dotimes (k n) (setf (aref out (+ 42 k)) (mem-read 8 (+ ea k))))
                    (stack-send-udp-frame s (vnet-stack-guest-mac s)
                                          (if (/= *net-a4* 0) *net-a4* (aref (vnet-stack-udp-rip s) i))
                                          (if (/= *net-port* 0) *net-port* (aref (vnet-stack-udp-rport s) i))
                                          (aref (vnet-stack-udp-gip s) i)
                                          (aref (vnet-stack-udp-gport s) i)
                                          n))))))))))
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
            (aref (vnet-stack-tcp-sock s) i) +net-fail+)))
  (dotimes (i +stack-max-udp+)
    (setf (aref (vnet-stack-udp-used s) i) 0
          (aref (vnet-stack-udp-sock s) i) +net-fail+))
  (dotimes (i +stack-max-fwd+)
    (setf (aref (vnet-stack-fwd-sock s) i) +net-fail+))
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
               ((= proto +ip-proto-udp+)  (stack-handle-udp s buf eh ihl tot src-ip dst-ip))
               ((= proto +ip-proto-tcp+)  (stack-handle-tcp s buf len eh ihl tot src-ip dst-ip))
               (t (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1))))))))
      (t (setf (vnet-stack-dropped s) (+ (vnet-stack-dropped s) 1)))))
  0)

(defun vnet-stack-in (s buf len)
  "Pass an inbound L2 frame through stack -> 1."
  (declare (type vnet-stack s) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore s buf len))
  1)

(defun vnet-stack-tick (s us)
  "Advance stack clock by US microseconds and poll forwards, TCP and UDP sockets."
  (declare (type vnet-stack s) (type u64 us))
  (setf (vnet-stack-now-us s) (+ (vnet-stack-now-us s) us))
  (stack-poll-forwards s)
  (stack-poll-tcp s)
  (stack-poll-udp s)
  nil)
