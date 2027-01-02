;;;; vnet.lisp - static VNet nodes (card, allow, stack, uplink), DEFVNET and DEFNET-PORT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Implements step 1 of issue #6913 and the static straight-line form of
;;;; docs/systems/vnet.md:
;;;;   - Uniform node step interface for `card', `allow', `stack', `uplink':
;;;;       (NODE-out n buf len) -> 1 pass / 0 consumed or refused
;;;;       (NODE-in  n buf len) -> 1 taken / 0 not now (sender keeps frame)
;;;;       (NODE-tick n us)     -> nil (called once per machine tick)
;;;;   - `allow' is closed by default: empty rule list refuses every guest-
;;;;     initiated connection (outside, local network, DNS) immediately with
;;;;     TCP RST or ICMP Type 3 Code 13 (Administratively Prohibited), opening
;;;;     zero host sockets.
;;;;   - DEFVNET composes the declared straight-line nodes at build time; any
;;;;     node omitted from DEFVNET is not called.
;;;;   - DEFNET-PORT binds a DEFINE-NET-CARD card instance to a DEFVNET with a
;;;;     power-of-two TX ring sized from the card's declared :TX-QUEUE depth.
;;;;     <CARD>-TX-HOOK only copies into the ring (O(1), syscall-free, no
;;;;     re-entrancy); <PORT>-TICK is the sole place that drains TX and RX.
;;;;   - A machine without DEFNET-PORT pays nothing.

(in-package :lib)

(defconstant +allow-max-rules+ 32)
(defconstant +allow-proto-any+ 0)

;;; ---- Card node (`card') ------------------------------------------------------------------------

(defstruct (vnet-card (:conc-name vnet-card-))
  (mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  (link 1 :type u32)
  (tx-frames 0 :type u64)
  (rx-frames 0 :type u64)
  (tx-dropped 0 :type u64)
  (rx-dropped 0 :type u64))

(defun vnet-card-configure (c b0 b1 b2 b3 b4 b5)
  (declare (type vnet-card c) (type u32 b0 b1 b2 b3 b4 b5))
  (let ((m (vnet-card-mac c)))
    (declare (type (simple-array u8 (6)) m))
    (setf (aref m 0) (logand b0 #xFF) (aref m 1) (logand b1 #xFF)
          (aref m 2) (logand b2 #xFF) (aref m 3) (logand b3 #xFF)
          (aref m 4) (logand b4 #xFF) (aref m 5) (logand b5 #xFF)))
  nil)

(defun vnet-card-reset (c)
  (declare (type vnet-card c))
  (setf (vnet-card-link c) 1
        (vnet-card-tx-frames c) 0 (vnet-card-rx-frames c) 0
        (vnet-card-tx-dropped c) 0 (vnet-card-rx-dropped c) 0)
  nil)

;; Uniform VNet node steps for `card'
(defun vnet-card-out (c buf len)
  "Validate frame size (14..1522) and link state from the NIC -> 1 pass, 0 drop."
  (declare (type vnet-card c) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore buf))
  (when (or (= (vnet-card-link c) 0) (< len +vnet-frame-min+) (> len +vnet-frame-max+))
    (setf (vnet-card-tx-dropped c) (+ (vnet-card-tx-dropped c) 1))
    (return-from vnet-card-out 0))
  (setf (vnet-card-tx-frames c) (+ (vnet-card-tx-frames c) 1))
  1)

(defun vnet-card-in (c buf len)
  "Validate inbound frame size and link state toward the NIC -> 1 pass, 0 drop."
  (declare (type vnet-card c) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore buf))
  (when (or (= (vnet-card-link c) 0) (< len +vnet-frame-min+) (> len +vnet-frame-max+))
    (setf (vnet-card-rx-dropped c) (+ (vnet-card-rx-dropped c) 1))
    (return-from vnet-card-in 0))
  (setf (vnet-card-rx-frames c) (+ (vnet-card-rx-frames c) 1))
  1)

(defun vnet-card-tick (c us)
  (declare (type vnet-card c) (type u64 us) (ignore c us))
  nil)

;;; ---- Allow node (`allow') ----------------------------------------------------------------------

(defstruct (vnet-allow (:conc-name vnet-allow-))
  (rule-count 0 :type u32)
  (rule-proto (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (rule-ip (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (rule-mask (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (rule-plo (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  (rule-phi (make-array 32 :element-type 'u32 :initial-element 0) :type (simple-array u32 (32)))
  ;; Gateway identity for synthesizing immediate ICMP Administratively Prohibited / TCP RST replies
  (gw-ip #x0A000202 :type u32)
  (gw-mac (make-array 6 :element-type 'u8 :initial-element 0) :type (simple-array u8 (6)))
  ;; Queue of synthesized refusal frames headed back to the card
  (rxq (make-vnet-rxq) :type vnet-rxq)
  (tmp (make-array 2048 :element-type 'u8 :initial-element 0) :type (simple-array u8 (2048)))
  ;; Counters
  (allowed 0 :type u64)
  (refused 0 :type u64)
  (rst-sent 0 :type u64)
  (icmp-prohib-sent 0 :type u64)
  (rx-frames 0 :type u64))

(defun vnet-allow-configure (a gw-ip)
  (declare (type vnet-allow a) (type u32 gw-ip))
  (setf (vnet-allow-gw-ip a) gw-ip)
  (let ((gm (vnet-allow-gw-mac a)))
    (declare (type (simple-array u8 (6)) gm))
    (setf (aref gm 0) #x02 (aref gm 1) #x58 (aref gm 2) #x53
          (aref gm 3) #xFF (aref gm 4) #x00 (aref gm 5) (logand gw-ip #xFF)))
  nil)

(defun vnet-allow-clear-rules (a)
  (declare (type vnet-allow a))
  (setf (vnet-allow-rule-count a) 0)
  nil)

(defun vnet-allow-add-rule (a proto ip mask port-lo port-hi)
  "Append one allow rule (PROTO: 0 any, 1 icmp, 6 tcp, 17 udp; IP/MASK; PORT-LO..PORT-HI)."
  (declare (type vnet-allow a) (type u32 proto ip mask port-lo port-hi))
  (let ((n (vnet-allow-rule-count a)))
    (declare (type u32 n))
    (when (< n +allow-max-rules+)
      (setf (aref (vnet-allow-rule-proto a) n) proto
            (aref (vnet-allow-rule-ip a) n) (logand ip mask)
            (aref (vnet-allow-rule-mask a) n) mask
            (aref (vnet-allow-rule-plo a) n) port-lo
            (aref (vnet-allow-rule-phi a) n) port-hi
            (vnet-allow-rule-count a) (1+ n))))
  nil)

(defun vnet-allow-reset (a)
  (declare (type vnet-allow a))
  (vnet-rxq-reset (vnet-allow-rxq a))
  (setf (vnet-allow-allowed a) 0 (vnet-allow-refused a) 0
        (vnet-allow-rst-sent a) 0 (vnet-allow-icmp-prohib-sent a) 0
        (vnet-allow-rx-frames a) 0)
  nil)

(defun vnet-allow-match-p (a proto dst-ip dst-port)
  "T if (PROTO, DST-IP, DST-PORT) matches an explicit rule in A."
  (declare (type vnet-allow a) (type u32 proto dst-ip dst-port))
  (let ((cnt (vnet-allow-rule-count a)))
    (declare (type u32 cnt))
    (dotimes (i cnt)
      (let ((rp (aref (vnet-allow-rule-proto a) i))
            (rip (aref (vnet-allow-rule-ip a) i))
            (rm (aref (vnet-allow-rule-mask a) i))
            (plo (aref (vnet-allow-rule-plo a) i))
            (phi (aref (vnet-allow-rule-phi a) i)))
        (declare (type u32 rp rip rm plo phi))
        (when (and (or (= rp +allow-proto-any+) (= rp proto))
                   (= (logand dst-ip rm) rip)
                   (>= dst-port plo) (<= dst-port phi))
          (return-from vnet-allow-match-p t)))))
  nil)

(defun vnet-allow-refuse-ipv4 (a buf len proto)
  "Record refusal and enqueue immediate TCP RST (for TCP) or ICMP Type 3 Code 13 reply.
   A refused TCP segment that is itself a RST or has a cut-off TCP header gets no answer."
  (declare (type vnet-allow a) (type (simple-array u8 (2048)) buf) (type u32 len proto))
  (setf (vnet-allow-refused a) (+ (vnet-allow-refused a) 1))
  (if (= proto +ip-proto-tcp+)
      (let ((rlen (vnet-build-tcp-rst buf len (vnet-allow-tmp a) (vnet-allow-gw-mac a))))
        (declare (type u32 rlen))
        (when (> rlen 0)
          (vnet-rxq-push (vnet-allow-rxq a) (vnet-allow-tmp a) rlen)
          (setf (vnet-allow-rst-sent a) (+ (vnet-allow-rst-sent a) 1))))
      (let ((rlen (vnet-build-icmp-prohib buf len (vnet-allow-tmp a)
                                          (vnet-allow-gw-mac a) (vnet-allow-gw-ip a))))
        (declare (type u32 rlen))
        (when (> rlen 0)
          (vnet-rxq-push (vnet-allow-rxq a) (vnet-allow-tmp a) rlen)
          (setf (vnet-allow-icmp-prohib-sent a) (+ (vnet-allow-icmp-prohib-sent a) 1)))))
  0)

;; Uniform VNet node steps for `allow'
(defun vnet-allow-out (a buf len)
  "Filter outgoing L2 frame BUF[0..LEN) -> 1 allowed to pass, 0 refused (with immediate RST/ICMP)."
  (declare (type vnet-allow a) (type (simple-array u8 (2048)) buf) (type u32 len))
  (let ((eh (vnet-eth-hdr-len buf len))
        (etype (vnet-eth-type buf len)))
    (declare (type u32 eh etype))
    (when (= eh 0)
      (setf (vnet-allow-refused a) (+ (vnet-allow-refused a) 1))
      (return-from vnet-allow-out 0))
    ;; ARP is link-local to the virtual gateway; opens no host socket
    (when (= etype +eth-arp+)
      (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1))
      (return-from vnet-allow-out 1))
    ;; Refuse non-IPv4 EtherTypes (IPv6, etc.)
    (unless (= etype +eth-ipv4+)
      (setf (vnet-allow-refused a) (+ (vnet-allow-refused a) 1))
      (return-from vnet-allow-out 0))
    ;; Parse IPv4 header
    (when (< len (+ eh 20))
      (setf (vnet-allow-refused a) (+ (vnet-allow-refused a) 1))
      (return-from vnet-allow-out 0))
    (let* ((ver (ash (aref buf eh) -4))
           (ihl (* (logand (aref buf eh) #x0F) 4))
           (tot (nbuf-be16 buf (+ eh 2)))
           (frag (logand (nbuf-be16 buf (+ eh 6)) #x3FFF))
           (proto (aref buf (+ eh 9)))
           (dst-ip (nbuf-be32 buf (+ eh 16))))
      (declare (type u32 ver ihl tot frag proto dst-ip))
      (when (or (/= ver 4) (< ihl 20) (< tot ihl) (> (+ eh tot) len))
        (setf (vnet-allow-refused a) (+ (vnet-allow-refused a) 1))
        (return-from vnet-allow-out 0))
      ;; Refuse IPv4 fragments (MF=1 or non-zero fragment offset) with an immediate answer
      (when (/= frag 0)
        (return-from vnet-allow-out
          (vnet-allow-refuse-ipv4 a buf len
                                  (if (= (logand frag #x1FFF) 0) proto 0))))
      (let ((l4 (+ eh ihl))
            (l4len (- tot ihl)))
        (declare (type u32 l4 l4len))
        (cond
          ;; UDP: allow DHCP (client 68 -> server 67, broadcast or gateway only); check rules for all else
          ((= proto +ip-proto-udp+)
           (if (< l4len 8)
               (vnet-allow-refuse-ipv4 a buf len proto)
               (let ((sport (nbuf-be16 buf l4))
                     (dport (nbuf-be16 buf (+ l4 2))))
                 (declare (type u32 sport dport))
                 (if (or (and (= sport +dhcp-client-port+) (= dport +dhcp-server-port+)
                              (or (= dst-ip #xFFFFFFFF) (= dst-ip (vnet-allow-gw-ip a))))
                         (vnet-allow-match-p a +ip-proto-udp+ dst-ip dport))
                     (progn (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1)) 1)
                     (vnet-allow-refuse-ipv4 a buf len proto)))))
          ;; ICMP: allow echo request to gateway IP only; check explicit rules for all else
          ((= proto +ip-proto-icmp+)
           (if (and (>= l4len 8)
                    (= dst-ip (vnet-allow-gw-ip a))
                    (= (aref buf l4) +icmp-echo-req+)
                    (= (aref buf (1+ l4)) 0))
               (progn (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1)) 1)
               (if (vnet-allow-match-p a +ip-proto-icmp+ dst-ip 0)
                   (progn (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1)) 1)
                   (vnet-allow-refuse-ipv4 a buf len proto))))
          ;; TCP: allow replies (not fresh SYN) to gateway IP (inbound loopback forwards) or explicit rules
          ((= proto +ip-proto-tcp+)
           (if (< l4len 20)
               (vnet-allow-refuse-ipv4 a buf len proto)
               (let ((dport (nbuf-be16 buf (+ l4 2)))
                     (flags (aref buf (+ l4 13))))
                 (declare (type u32 dport flags))
                 (let ((is-fresh-syn (and (/= (logand flags +tcp-syn+) 0)
                                          (= (logand flags +tcp-ack+) 0))))
                   (if (or (and (= dst-ip (vnet-allow-gw-ip a)) (not is-fresh-syn))
                           (vnet-allow-match-p a +ip-proto-tcp+ dst-ip dport))
                       (progn (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1)) 1)
                       (vnet-allow-refuse-ipv4 a buf len proto))))))
          ;; Any other IPv4 protocol
          (t
           (if (vnet-allow-match-p a proto dst-ip 0)
               (progn (setf (vnet-allow-allowed a) (+ (vnet-allow-allowed a) 1)) 1)
               (vnet-allow-refuse-ipv4 a buf len proto))))))))

(defun vnet-allow-in (a buf len)
  (declare (type vnet-allow a) (type (simple-array u8 (2048)) buf) (type u32 len) (ignore buf len))
  (setf (vnet-allow-rx-frames a) (+ (vnet-allow-rx-frames a) 1))
  1)

(defun vnet-allow-tick (a us)
  (declare (type vnet-allow a) (type u64 us) (ignore a us))
  nil)

;;; ---- --net-forward tcp:HOSTPORT:PORT parser ----------------------------------------------------

(defun vnet-parse-forward (ea len)
  "Parse \"tcp:HOSTPORT:PORT\" at flat guest address EA of length LEN -> (host-port << 16) | guest-port,
   or 0 on invalid syntax or out-of-range port (1..65535). Forward always binds 127.0.0.1."
  (declare (type u32 ea len))
  (when (< len 7) (return-from vnet-parse-forward 0))
  ;; Require literal prefix "tcp:"
  (unless (and (= (mem-read 8 ea) 116)
               (= (mem-read 8 (+ ea 1)) 99)
               (= (mem-read 8 (+ ea 2)) 112)
               (= (mem-read 8 (+ ea 3)) 58))
    (return-from vnet-parse-forward 0))
  (let ((i 4) (hp 0) (hd 0) (gp 0) (gd 0))
    (declare (type u32 i hp hd gp gd))
    (loop while (and (< i len) (/= (mem-read 8 (+ ea i)) 58)) do
      (let ((c (mem-read 8 (+ ea i))))
        (declare (type u32 c))
        (when (or (< c 48) (> c 57)) (return-from vnet-parse-forward 0))
        (setq hp (+ (* hp 10) (- c 48)) hd (1+ hd) i (1+ i))
        (when (> hp 65535) (return-from vnet-parse-forward 0))))
    (when (or (= hd 0) (= hp 0) (>= i len) (/= (mem-read 8 (+ ea i)) 58))
      (return-from vnet-parse-forward 0))
    (setq i (1+ i))
    (loop while (< i len) do
      (let ((c (mem-read 8 (+ ea i))))
        (declare (type u32 c))
        (when (or (< c 48) (> c 57)) (return-from vnet-parse-forward 0))
        (setq gp (+ (* gp 10) (- c 48)) gd (1+ gd) i (1+ i))
        (when (> gp 65535) (return-from vnet-parse-forward 0))))
    (when (or (= gd 0) (= gp 0)) (return-from vnet-parse-forward 0))
    (logior (ash hp 16) gp)))

;;; ---- Compile-time registries and DEFVNET / DEFNET-PORT macros ----------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vnets* nil "Alist of (NAME . plist) recorded by DEFVNET.")
  (defparameter *net-ports* nil "Alist of (NAME . plist) recorded by DEFNET-PORT.")

  (defun net-ports-present-p ()
    "T when the current build declared at least one DEFNET-PORT."
    (not (null *net-ports*)))

  (defun vnet-info (name)
    (let ((hit (or (assoc name *vnets*)
                   (assoc (symbol-name name) *vnets* :key #'symbol-name :test #'string=))))
      (unless hit
        (error "no VNet ~S (DEFVNET); known: ~{~A~^, ~}" name (mapcar #'car *vnets*)))
      (cdr hit)))

  (defun vnet-pack-ipv4 (a b c d)
    (unless (and (integerp a) (<= 0 a 255) (integerp b) (<= 0 b 255)
                 (integerp c) (<= 0 c 255) (integerp d) (<= 0 d 255))
      (error "invalid IPv4 octets ~S" (list a b c d)))
    (logior (ash a 24) (ash b 16) (ash c 8) d))

  (defun vnet-parse-cidr (spec)
    "Parse (a b c d prefix) or (a b c d) -> (values ip mask)."
    (unless (and (consp spec) (or (= (length spec) 4) (= (length spec) 5)))
      (error "DEFVNET: expected IPv4 (a b c d [prefix]), got ~S" spec))
    (let ((ip (vnet-pack-ipv4 (first spec) (second spec) (third spec) (fourth spec)))
          (pfx (if (= (length spec) 5) (fifth spec) 32)))
      (unless (and (integerp pfx) (<= 0 pfx 32))
        (error "DEFVNET: CIDR prefix must be 0..32, got ~S" pfx))
      (values ip (vnet-cidr-mask pfx))))

  (defun vnet-parse-proto (p)
    (let ((s (if (symbolp p) (symbol-name p) "")))
      (cond ((or (string= s "ANY") (string= s "*")) 0)
            ((string= s "ICMP") 1)
            ((string= s "TCP") 6)
            ((string= s "UDP") 17)
            ((integerp p) p)
            (t (error "DEFVNET allow: unknown protocol ~S" p)))))

  (defun vnet-parse-port-range (pr)
    (cond ((and (symbolp pr) (or (string= (symbol-name pr) "ANY") (string= (symbol-name pr) "*")))
           (values 0 65535))
          ((and (integerp pr) (<= 0 pr 65535))
           (values pr pr))
          ((and (consp pr) (= (length pr) 2)
                (integerp (first pr)) (integerp (second pr))
                (<= 0 (first pr) (second pr) 65535))
           (values (first pr) (second pr)))
          (t (error "DEFVNET allow: invalid port range ~S" pr))))

  (defun vnet-parse-allow-rules (rules)
    "Parse, enforce max count and local/loopback CIDR containment, and deterministically sort static allow rules."
    (when (> (length rules) +allow-max-rules+)
      (error "DEFVNET allow: ~D rules exceed +ALLOW-MAX-RULES+ (~D)"
             (length rules) +allow-max-rules+))
    (let ((parsed
            (mapcar (lambda (r)
                      (unless (and (consp r) (= (length r) 3))
                        (error "DEFVNET allow: rule must be (proto addr-range port-range), got ~S" r))
                      (let ((proto (vnet-parse-proto (first r))))
                        (multiple-value-bind (ip mask) (vnet-parse-cidr (second r))
                          (let ((base (logand ip mask)))
                            (unless (vnet-local-cidr-p base mask)
                              (error "DEFVNET allow: address range ~S leaves local/loopback networks (127/8, 10/8, 172.16/12, 192.168/16, 169.254/16)"
                                     (second r)))
                            (multiple-value-bind (plo phi) (vnet-parse-port-range (third r))
                              (list proto base mask plo phi))))))
                    rules)))
      (sort parsed (lambda (a b)
                     (cond ((/= (first a) (first b)) (< (first a) (first b)))
                           ((/= (second a) (second b)) (< (second a) (second b)))
                           ((/= (third a) (third b)) (< (third a) (third b)))
                           ((/= (fourth a) (fourth b)) (< (fourth a) (fourth b)))
                           (t (< (fifth a) (fifth b))))))))

  (defun vnet-node-rxq-fn (kind)
    "Return the RX queue accessor for VNet node KIND, or NIL if KIND has no RX queue."
    (case kind
      (:allow 'vnet-allow-rxq)
      (:stack 'vnet-stack-rxq)
      (t nil)))

  (defun vnet-node-in-fn (kind)
    "Return the inbound step function for VNet node KIND."
    (case kind
      (:card 'vnet-card-in)
      (:allow 'vnet-allow-in)
      (:stack 'vnet-stack-in)
      (:uplink 'vnet-uplink-in)))

  (defun vnet-node-state-expr (vinfo kind)
    "Return the state expression for VNet node KIND in VINFO."
    (case kind
      (:card (getf vinfo :card-var))
      (:allow (getf vinfo :allow-var))
      (:stack (getf vinfo :stack-var))
      (:uplink (getf vinfo :uplink-expr))))

  (defun vnet-emit-rx-drains (vinfo deliver-fn scratch rx-deferred)
    "Derive RX queue drain loops from all nodes in VINFO that own an RX queue."
    (let ((nodes (getf vinfo :nodes))
          (has-card (getf vinfo :has-card))
          (card-var (getf vinfo :card-var))
          (forms nil)
          (upstream nil))
      (dolist (k nodes)
        (let ((rxq-fn (vnet-node-rxq-fn k)))
          (when rxq-fn
            (let ((qexpr `(,rxq-fn ,(vnet-node-state-expr vinfo k)))
                  (in-calls (mapcar (lambda (uk)
                                      `(,(vnet-node-in-fn uk) ,(vnet-node-state-expr vinfo uk) ,scratch rlen))
                                    upstream)))
              (push `(let ((lim 0))
                       (declare (type u32 lim))
                       (loop while (< lim +vnet-rxq-slots+) do
                         (let ((rlen (vnet-rxq-peek ,qexpr ,scratch)))
                           (declare (type u32 rlen))
                           (when (= rlen 0) (return))
                           (if (and ,@(when has-card `((= (vnet-card-link ,card-var) 1)))
                                    (= (,deliver-fn ,scratch rlen) 1))
                               (progn ,@in-calls
                                      (vnet-rxq-pop ,qexpr)
                                      (setq lim (1+ lim)))
                               (progn (setq ,rx-deferred (+ ,rx-deferred 1))
                                      (return))))))
                    forms))))
        (push k upstream))
      (nreverse forms)))

  (defun vnet-resolve-host-ip (net-ip mask val)
    (cond ((integerp val) (logior (logand net-ip mask) val))
          ((and (consp val) (= (length val) 4))
           (vnet-pack-ipv4 (first val) (second val) (third val) (fourth val)))
          (t (error "DEFVNET stack: invalid host/IP ~S" val))))

  (defun vnet-sym (pkg fmt &rest args)
    (intern (apply #'format nil fmt args) pkg)))

(defmacro defvnet (name &body nodes)
  "Declare static straight-line VNet NAME composed of nodes (`card', `allow', `stack', `uplink').
   Generates zero-overhead straight-line <NAME>-OUT, <NAME>-IN, <NAME>-TICK, <NAME>-RESET,
   <NAME>-LOADED and <NAME>-FORWARD-ADD functions in the current package."
  (unless (symbolp name) (error "DEFVNET: name ~S must be a symbol" name))
  (let* ((pkg (symbol-package name))
         (sname (symbol-name name))
         (node-kinds nil)
         (mac '(#x02 #x58 #x53 0 0 1))
         (has-card nil)
         (has-allow nil)
         (allow-rules nil)
         (has-stack nil)
         (net-ip #x0A000200)
         (netmask #xFFFFFF00)
         (gw-ip #x0A000202)
         (lease-ip #x0A00020F)
         (dns-ip 0)
         (forwards nil)
         (has-uplink nil))
    ;; Validate and parse each node in declared straight-line order
    (dolist (node nodes)
      (unless (and (consp node) (symbolp (first node)))
        (error "DEFVNET ~S: invalid node form ~S" name node))
      (let ((k (intern (symbol-name (first node)) :keyword))
            (args (rest node)))
        (when (member k node-kinds)
          (error "DEFVNET ~S: duplicate node ~S" name k))
        (push k node-kinds)
        (case k
          (:card
           (setq has-card t)
           (let ((m (getf args :mac)))
             (when m
               (unless (and (consp m) (= (length m) 6)
                            (every (lambda (b) (and (integerp b) (<= 0 b 255))) m))
                 (error "DEFVNET ~S card: :mac must be 6 bytes, got ~S" name m))
               (setq mac m))))
          (:allow
           (setq has-allow t
                 allow-rules (vnet-parse-allow-rules args)))
          (:stack
           (setq has-stack t)
           (let ((net (getf args :net '(10 0 2 0 24)))
                 (gw (getf args :gateway 2))
                 (lease (getf args :lease 15))
                 (dns (getf args :dns nil))
                 (fwds (getf args :forward nil)))
             (multiple-value-bind (nip mask) (vnet-parse-cidr net)
               (setq net-ip nip netmask mask
                     gw-ip (vnet-resolve-host-ip nip mask gw)
                     lease-ip (vnet-resolve-host-ip nip mask lease)
                     dns-ip (if dns (vnet-resolve-host-ip nip mask dns) 0)))
             (when (> (length fwds) +stack-max-fwd+)
               (error "DEFVNET ~S stack: ~D forwards exceed +STACK-MAX-FWD+ (~D)"
                      name (length fwds) +stack-max-fwd+))
             (dolist (fw fwds)
               (unless (and (consp fw) (= (length fw) 3)
                            (string= (symbol-name (first fw)) "TCP")
                            (integerp (second fw)) (<= 1 (second fw) 65535)
                            (integerp (third fw)) (<= 1 (third fw) 65535))
                 (error "DEFVNET ~S stack: invalid forward ~S (expected (tcp host-port guest-port))" name fw))
               (push (list (second fw) (third fw)) forwards))
             (setq forwards (nreverse forwards))))
          (:uplink
           (setq has-uplink t))
          (t (error "DEFVNET ~S: unknown node ~S (expected card, allow, stack, uplink)" name (first node))))))
    (setq node-kinds (nreverse node-kinds))
    (when has-uplink
      (let ((ap (position :allow node-kinds))
            (up (position :uplink node-kinds)))
        (unless (and ap up (< ap up))
          (error "DEFVNET ~S: uplink requires an allow node before it" name))))
    (let* ((card-var (vnet-sym pkg "*~A-CARD*" sname))
           (allow-var (vnet-sym pkg "*~A-ALLOW*" sname))
           (stack-var (vnet-sym pkg "*~A-STACK*" sname))
           (uplink-var (vnet-sym pkg "*~A-UPLINK*" sname))
           (host-id-var (vnet-sym pkg "*~A-HOST-ID*" sname))
           (bind-host-fn (vnet-sym pkg "~A-BIND-HOST" sname))
           (uplink-acc (vnet-sym pkg "~A-UPLINK" sname))
           (out-fn (vnet-sym pkg "~A-OUT" sname))
           (in-fn (vnet-sym pkg "~A-IN" sname))
           (tick-fn (vnet-sym pkg "~A-TICK" sname))
           (reset-fn (vnet-sym pkg "~A-RESET" sname))
           (declare-fn (vnet-sym pkg "~A-DECLARE" sname))
           (before-load-fn (vnet-sym pkg "~A-BEFORE-LOAD" sname))
           (loaded-fn (vnet-sym pkg "~A-LOADED" sname))
           (fwd-fn (vnet-sym pkg "~A-FORWARD-ADD" sname))
           (has-host (or has-stack has-uplink))
           (uplink-expr (when has-uplink uplink-var))
           ;; Build straight-line -out chain from declared node order
           (out-body
             (labels ((chain (ks)
                        (if (null ks)
                            1
                            (let* ((k (first ks))
                                   (call (case k
                                           (:card `(vnet-card-out ,card-var buf len))
                                           (:allow `(vnet-allow-out ,allow-var buf len))
                                           (:stack `(vnet-stack-out ,stack-var buf len))
                                           (:uplink `(vnet-uplink-out ,uplink-expr buf len)))))
                              (if (null (rest ks))
                                  call
                                  `(if (= ,call 1) ,(chain (rest ks)) 0))))))
               (chain node-kinds)))
           ;; Build straight-line -in chain in reverse order
           (in-body
             (labels ((chain (ks)
                        (if (null ks)
                            1
                            (let* ((k (first ks))
                                   (call (case k
                                           (:card `(vnet-card-in ,card-var buf len))
                                           (:allow `(vnet-allow-in ,allow-var buf len))
                                           (:stack `(vnet-stack-in ,stack-var buf len))
                                           (:uplink `(vnet-uplink-in ,uplink-expr buf len)))))
                              (if (null (rest ks))
                                  call
                                  `(if (= ,call 1) ,(chain (rest ks)) 0))))))
               (chain (reverse node-kinds))))
           (spec (list :name name
                       :package (package-name pkg)
                       :nodes node-kinds
                       :mac mac
                       :has-card has-card :card-var card-var
                       :has-allow has-allow :allow-var allow-var
                       :has-stack has-stack :stack-var stack-var
                       :has-uplink has-uplink :uplink-expr uplink-expr :uplink-acc uplink-acc
                       :out-fn out-fn :in-fn in-fn :tick-fn tick-fn
                       :reset-fn reset-fn :before-load-fn before-load-fn :loaded-fn loaded-fn
                       :fwd-fn fwd-fn)))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (let ((hit (assoc ',name *vnets*)))
             (if hit (setf (cdr hit) ',spec) (push (cons ',name ',spec) *vnets*))
             ;; each has a place of its own in the tables of host sockets
             (when (> (length *vnets*) +vnet-max-hosts+)
               (error "DEFVNET ~S: more than ~D networks (+VNET-MAX-HOSTS+)" ',name +vnet-max-hosts+))))
         ,@(when has-card
             `((declaim (type vnet-card ,card-var))
               (defparameter ,card-var (make-vnet-card))))
         ;; What may be reached is the build's, never a state file's: the node with the rules is in no state
         ,@(when has-allow
             `((declaim (type vnet-allow ,allow-var))
               (defparameter ,allow-var (make-vnet-allow))
               (define-run-variables ,allow-var)))
         ,@(when has-stack
             `((declaim (type vnet-stack ,stack-var))
               (defparameter ,stack-var (make-vnet-stack))))
         ,@(when has-host
             `((declaim (type u32 ,host-id-var))
               (defparameter ,host-id-var +vnet-no-host+)
               (define-run-variables ,host-id-var)))
         ,@(when has-uplink
             `((declaim (type vnet-uplink ,uplink-var))
               (defparameter ,uplink-var (make-vnet-uplink))
               (define-run-variables ,uplink-var)))
         ,@(when has-host
             `((defun ,bind-host-fn ()
                 (when (= ,host-id-var +vnet-no-host+)
                   (setq ,host-id-var (vnet-host-alloc)))
                 ,@(when has-uplink `((setf (vnet-uplink-id ,uplink-var) ,host-id-var)))
                 ,@(when has-stack `((setf (vnet-stack-host-id ,stack-var) ,host-id-var)))
                 ,host-id-var)))
         ,@(when has-uplink
             `((defun ,uplink-acc ()
                 (,bind-host-fn)
                 ,uplink-var)))
         (defun ,declare-fn ()
           "set what the build declares of the network: at a reset, and again after a load"
           ,@(when has-host `((,bind-host-fn)))
           ,@(when has-allow
               `((vnet-allow-reset ,allow-var)
                 (vnet-allow-configure ,allow-var ,gw-ip)
                 (vnet-allow-clear-rules ,allow-var)
                 ,@(mapcar (lambda (r)
                             `(vnet-allow-add-rule ,allow-var ,(first r) ,(second r) ,(third r)
                                                   ,(fourth r) ,(fifth r)))
                           allow-rules)))
           ,@(when has-stack
               `((vnet-stack-declare ,stack-var ,net-ip ,netmask ,gw-ip ,lease-ip ,dns-ip ,(if has-uplink 1 0))))
           nil)
         (defun ,reset-fn ()
           (,declare-fn)
           ,@(when has-card
               `((vnet-card-reset ,card-var)
                 (vnet-card-configure ,card-var ,@mac)))
           ,@(when has-stack
               `((vnet-stack-reset ,stack-var)
                 (vnet-stack-configure ,stack-var ,net-ip ,netmask ,gw-ip ,lease-ip ,dns-ip
                                       ,@mac ,(if has-uplink 1 0))
                 ,@(when forwards
                     `((vnet-stack-clear-forwards ,stack-var)
                       ,@(mapcar (lambda (fw)
                                   `(vnet-stack-forward-add ,stack-var ,(first fw) ,(second fw)))
                                 forwards)))))
           ,@(when (and has-uplink (not has-stack))
               `((vnet-uplink-reset ,uplink-var)))
           nil)
         (defun ,before-load-fn ()
           ,@(when has-host
               `((when (< ,host-id-var +vnet-max-hosts+)
                   (vnet-host-close-all ,host-id-var))))
           nil)
         (defun ,loaded-fn ()
           (,declare-fn)
           ,@(when has-stack `((vnet-stack-loaded ,stack-var)))
           nil)
         (defun ,fwd-fn (host-port guest-port)
           (declare (type u32 host-port guest-port) (ignorable host-port guest-port))
           ,(if has-stack
                `(progn (,bind-host-fn)
                        (vnet-stack-forward-add ,stack-var host-port guest-port))
                0))
         (defun ,out-fn (buf len)
           (declare (type (simple-array u8 (2048)) buf) (type u32 len) (ignorable buf len))
           ,out-body)
         (defun ,in-fn (buf len)
           (declare (type (simple-array u8 (2048)) buf) (type u32 len) (ignorable buf len))
           ,in-body)
         (defun ,tick-fn (us)
           (declare (type u64 us) (ignorable us))
           ,@(when has-uplink `((vnet-uplink-tick ,uplink-expr us)))
           ,@(when has-stack `((vnet-stack-tick ,stack-var us)))
           ,@(when has-allow `((vnet-allow-tick ,allow-var us)))
           ,@(when has-card `((vnet-card-tick ,card-var us)))
           nil)))))

(defmacro defnet-port (name &key card of vnet)
  "Bind Ethernet card CARD (declared with DEFINE-NET-CARD) instance OF to VNet VNET.
   Overrides <CARD>-TX-HOOK with an O(1) enqueue into a TX ring sized to the card's
   declared :TX-QUEUE depth, and defines <NAME>-RESET, <NAME>-TICK, <NAME>-SET-LINK,
   <NAME>-FORWARD-ADD and <NAME>-LOADED."
  (unless (symbolp name) (error "DEFNET-PORT: name ~S must be a symbol" name))
  (unless card (error "DEFNET-PORT ~S: :card is required" name))
  (unless of (error "DEFNET-PORT ~S: :of card instance expression is required" name))
  (unless vnet (error "DEFNET-PORT ~S: :vnet is required" name))
  (let* ((pkg (symbol-package name))
         (sname (symbol-name name))
         (cinfo (net-card-info card))
         (vinfo (vnet-info vnet))
         (ctype (getf cinfo :type))
         (c-sym (getf cinfo :c-sym))
         (i-sym (getf cinfo :i-sym))
         (tx-expr (getf cinfo :tx))
         (tx-hook (getf cinfo :tx-hook))
         (rx-fn (getf cinfo :rx-fn))
         (rx-size (getf cinfo :rx-size))
         (mac-fn (getf cinfo :mac))
         (link-fn (getf cinfo :link))
         (qdepth (getf cinfo :tx-queue))
         (qmask (1- qdepth))
         (qbytes (* qdepth +vnet-buf-size+))
         (mac (getf vinfo :mac))
         (has-card (getf vinfo :has-card))
         (card-var (getf vinfo :card-var))
         (v-out (getf vinfo :out-fn))
         (v-tick (getf vinfo :tick-fn))
         (v-reset (getf vinfo :reset-fn))
         (v-before-load (getf vinfo :before-load-fn))
         (v-loaded (getf vinfo :loaded-fn))
         (v-fwd (getf vinfo :fwd-fn))
         ;; Port state variables & functions
         (tx-data (vnet-sym pkg "*~A-TX-DATA*" sname))
         (tx-len (vnet-sym pkg "*~A-TX-LEN*" sname))
         (tx-head (vnet-sym pkg "*~A-TX-HEAD*" sname))
         (tx-tail (vnet-sym pkg "*~A-TX-TAIL*" sname))
         (tx-count (vnet-sym pkg "*~A-TX-COUNT*" sname))
         (tx-dropped (vnet-sym pkg "*~A-TX-DROPPED*" sname))
         (tx-oversize (vnet-sym pkg "*~A-TX-OVERSIZE*" sname))
         (rx-deferred (vnet-sym pkg "*~A-RX-DEFERRED*" sname))
         (scratch (vnet-sym pkg "*~A-SCRATCH*" sname))
         (rx-wide (vnet-sym pkg "*~A-RX-WIDE*" sname))
         (deliver-fn (vnet-sym pkg "~A-DELIVER" sname))
         (reset-fn (vnet-sym pkg "~A-RESET" sname))
         (tick-fn (vnet-sym pkg "~A-TICK" sname))
         (link-set-fn (vnet-sym pkg "~A-SET-LINK" sname))
         (fwd-fn (vnet-sym pkg "~A-FORWARD-ADD" sname))
         (before-load-fn (vnet-sym pkg "~A-BEFORE-LOAD" sname))
         (loaded-fn (vnet-sym pkg "~A-LOADED" sname))
         (wide-rx-p (> rx-size +vnet-buf-size+))
         (rx-drains (vnet-emit-rx-drains vinfo deliver-fn scratch rx-deferred))
         (pspec (list :name name :card card :tx-hook tx-hook :vnet vnet :tx-queue qdepth
                      :reset-fn reset-fn :tick-fn tick-fn :fwd-fn fwd-fn
                      :before-load-fn before-load-fn :loaded-fn loaded-fn)))
    (let ((dup (find tx-hook *net-ports* :key (lambda (p) (getf (cdr p) :tx-hook)))))
      (when dup
        (error "DEFNET-PORT ~S: card ~S (~S) is already bound to port ~S"
               name card tx-hook (car dup))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (let ((hit (assoc ',name *net-ports*)))
           (if hit (setf (cdr hit) ',pspec) (push (cons ',name ',pspec) *net-ports*))))
       (declaim (type (simple-array u8 (,qbytes)) ,tx-data)
                (type (simple-array u32 (,qdepth)) ,tx-len)
                (type (simple-array u8 (2048)) ,scratch)
                ,@(when wide-rx-p `((type (simple-array u8 (,rx-size)) ,rx-wide)))
                (type u32 ,tx-head ,tx-tail ,tx-count)
                (type u64 ,tx-dropped ,tx-oversize ,rx-deferred))
       (defparameter ,tx-data (make-array ,qbytes :element-type 'u8 :initial-element 0))
       (defparameter ,tx-len (make-array ,qdepth :element-type 'u32 :initial-element 0))
       (defparameter ,scratch (make-array 2048 :element-type 'u8 :initial-element 0))
       ,@(when wide-rx-p
           `((defparameter ,rx-wide (make-array ,rx-size :element-type 'u8 :initial-element 0))))
       (defparameter ,tx-head 0)
       (defparameter ,tx-tail 0)
       (defparameter ,tx-count 0)
       (defparameter ,tx-dropped 0)
       (defparameter ,tx-oversize 0)
       (defparameter ,rx-deferred 0)
       ;; Override the card's notinline TX hook: copy into ring only, never touch host or RX
       (defun ,tx-hook (,c-sym len)
         (declare (type ,ctype ,c-sym) (type u32 len))
         (cond
           ((or (= len 0) (> len +vnet-frame-max+))
            (setq ,tx-oversize (+ ,tx-oversize 1)
                  ,tx-dropped (+ ,tx-dropped 1)))
           ((>= ,tx-count ,qdepth)
            (setq ,tx-dropped (+ ,tx-dropped 1)))
           (t
            (let ((base (ash ,tx-tail 11)))
              (declare (type u32 base))
              (dotimes (,i-sym len)
                (setf (aref ,tx-data (+ base ,i-sym)) ,tx-expr))
              (setf (aref ,tx-len ,tx-tail) len)
              (setq ,tx-tail (logand (+ ,tx-tail 1) ,qmask)
                    ,tx-count (+ ,tx-count 1)))))
         nil)
       ;; Deliver one 2048-byte RX frame into the card (widening buffer when rx-size > 2048)
       (defun ,deliver-fn (buf len)
         (declare (type (simple-array u8 (2048)) buf) (type u32 len))
         ,(if wide-rx-p
              `(progn
                 (dotimes (i len) (setf (aref ,rx-wide i) (aref buf i)))
                 (,rx-fn ,of ,rx-wide len))
              `(,rx-fn ,of buf len)))
       (defun ,reset-fn ()
         (setq ,tx-head 0 ,tx-tail 0 ,tx-count 0
               ,tx-dropped 0 ,tx-oversize 0 ,rx-deferred 0)
         (,v-reset)
         (,mac-fn ,of ,@mac)
         ,@(when link-fn `((,link-fn ,of 1)))
         nil)
       (defun ,link-set-fn (up)
         (declare (type u32 up) (ignorable up))
         ,@(when has-card `((setf (vnet-card-link ,card-var) (if (/= up 0) 1 0))))
         ,@(when link-fn `((,link-fn ,of up)))
         nil)
       (defun ,fwd-fn (host-port guest-port)
         (declare (type u32 host-port guest-port))
         (,v-fwd host-port guest-port))
       (defun ,before-load-fn ()
         (,v-before-load)
         nil)
       (defun ,loaded-fn ()
         (,v-loaded)
         nil)
       (defun ,tick-fn (us)
         (declare (type u64 us))
         ;; 1. Drain TX ring into the VNet straight-line -out pipeline
         (let ((drained 0))
           (declare (type u32 drained))
           (loop while (and (> ,tx-count 0) (< drained ,qdepth)) do
             (let ((flen (aref ,tx-len ,tx-head))
                   (base (ash ,tx-head 11)))
               (declare (type u32 flen base))
               (dotimes (i flen) (setf (aref ,scratch i) (aref ,tx-data (+ base i))))
               (setq ,tx-head (logand (+ ,tx-head 1) ,qmask)
                     ,tx-count (- ,tx-count 1)
                     drained (1+ drained))
               (,v-out ,scratch flen))))
         ;; 2. Advance every node's tick (host poll / stack socket poll)
         (,v-tick us)
         ;; 3. Drain queued RX frames back toward the card (derived from nodes with an RX queue)
         ,@rx-drains
         nil))))
