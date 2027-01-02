;;;; irdata.lisp - the shared IR: static data, its layout and the image's other parts
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; lower.c's image: the code, the data, the thread blocks' initial values, then bytes that start as zeros. A
;;;; front end says what an object is (a size, an alignment, whether something initialises it) and what its
;;;; bytes are (integers, the bits of floats, addresses). Where an object goes, how an address is formed, the
;;;; constructors' table and the host table are here. The image is absolute: an address is a number in it, so
;;;; there are no relocations. The second pass writes the addresses that the first could not know.

(in-package :xcc)

;;; ---- bytes ----------------------------------------------------------------------------------------------

(defun round-up (v al)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) al))
  (* (floor (+ v al -1) al) al))

(defun ir-drel-at (at to-tls)
  "the bit of DREL for the byte at AT of the data, or of the thread copies when TO-TLS is 1"
  (declare (type (unsigned-byte 32) at to-tls))
  (if (= to-tls 1) (+ +data-cap+ at) at))

(defun ir-drel-p (bit)
  (declare (type (unsigned-byte 32) bit))
  (and (< (ash bit -5) +drel-cap+) (logbitp (logand bit 31) (lw drel (ash bit -5)))))

(defun ir-drel-clear (at n to-tls)
  "N bytes at AT are written: an address that one of them was a byte of is none any more"
  (declare (type (unsigned-byte 32) at n to-tls))
  (when (/= (lw ndrel) 0)
    (loop for p of-type (unsigned-byte 32) from (if (< at 7) 0 (- at 7)) below (+ at n)
          do (let ((bit (ir-drel-at p to-tls)))
               (declare (type (unsigned-byte 32) bit))
               (when (ir-drel-p bit)
                 (setf (lw drel (ash bit -5)) (logxor (lw drel (ash bit -5)) (ash 1 (logand bit 31)))
                       (lw ndrel) (- (lw ndrel) 1))))))
  0)

(defun ir-data-put (v n at to-tls)
  "the N low bytes of V, in the target's byte order, at AT in the data, or in the thread copies when TO-TLS is 1"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) n at to-tls))
  (ir-drel-clear at n to-tls)
  (dotimes (i n)
    (let ((b (logand (ash v (- (* 8 i))) 255))
          (p (+ at (if (= (tg-big-endian (lw tg)) 1) (- n 1 i) i))))
      (declare (type (unsigned-byte 32) b p))
      (if (= to-tls 1)
          (when (< p +tls-cap+) (setf (lw tls p) b))
          (when (< p +data-cap+) (setf (lw data p) b))))))

(defun ir-data-bits (v w at shift to-tls)
  "the W low bits of V, from bit SHIFT of the byte at AT up, in the data or (TO-TLS 1) the thread copies; the
   other bits of those bytes stay. A big-endian target counts bits from a byte's most significant one, and V's
   most significant bit comes first"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) w at shift to-tls))
  (ir-drel-clear at (ceiling (+ shift w) 8) to-tls)
  (dotimes (i w)
    (let* ((be (tg-big-endian (lw tg)))
           (bit (+ shift (if (= be 1) (- w 1 i) i))) (p (+ at (ash bit -3)))
           (m (ash 1 (if (= be 1) (- 7 (logand bit 7)) (logand bit 7))))
           (on (logbitp i v)))
      (declare (type (unsigned-byte 32) be bit p m))
      (if (= to-tls 1)
          (when (< p +tls-cap+)
            (setf (lw tls p) (if on (logior (lw tls p) m) (logand (lw tls p) (logxor m 255)))))
          (when (< p +data-cap+)
            (setf (lw data p) (if on (logior (lw data p) m) (logand (lw data p) (logxor m 255)))))))))

(defun ir-data-get32 (at)
  "the low 32 bits of the 8-byte word at AT of the data, in the target's byte order"
  (declare (type (unsigned-byte 32) at))
  (if (= (tg-big-endian (lw tg)) 1)
      (logior (ash (lw data (+ at 4)) 24) (ash (lw data (+ at 5)) 16) (ash (lw data (+ at 6)) 8) (lw data (+ at 7)))
      (logior (lw data at) (ash (lw data (+ at 1)) 8) (ash (lw data (+ at 2)) 16) (ash (lw data (+ at 3)) 24))))

(defun ir-data-room (size al)
  "SIZE bytes of the data, aligned to AL -> their place"
  (declare (type (unsigned-byte 32) size al))
  (if (not (lw-ok))
      0
      (let ((at (round-up (lw ndata) al)))
        (declare (type (unsigned-byte 64) at))
        (when (> al +image-align+)
          (lrefuse "aligned to " (:udec al) " bytes, above the 4096 of a page")
          (return-from ir-data-room 0))
        (when (> al (lw dataalign)) (setf (lw dataalign) al))
        (if (> (+ at size) +data-cap+)
            (progn (lw-full-k 3) 0)
            (progn (setf (lw ndata) (+ at size)) at)))))

(defun ir-data-place (size al zeroed name)
  "the place of an object with static storage, SIZE bytes aligned to AL: in the zeroed data when ZEROED
   (nothing initialises it), else in the data. NAME is the object's, for a refusal"
  (declare (type (unsigned-byte 32) size al name))
  (if zeroed
      (let ((at (round-up (lw nbss) al)))
        (declare (type (unsigned-byte 64) at))
        (when (> al +image-align+)
          (lrefuse "the object " (:name name) ", aligned to " (:udec al)
                  " bytes: zeroed data supports alignment up to " (:udec +image-align+))
          (return-from ir-data-place 0))
        (when (> (+ at size) #xFFFFFFFF)
          (lrefuse "the zeroed data past 4 GiB with " (:name name))
          (return-from ir-data-place 0))
        (setf (lw nbss) (+ at size) (lw bssalign) (max (lw bssalign) al))
        at)
      (ir-data-room size al)))

(defun ir-data-copy (from len al)
  "a place in the data with the LEN bytes of the scratch at FROM, aligned to AL"
  (declare (type (unsigned-byte 32) from len al))
  (let ((at (ir-data-room len al)))
    (declare (type (unsigned-byte 32) at))
    (when (lw-ok) (dotimes (i len) (setf (lw data (+ at i)) (tx scr (+ from i)))))
    at))

(defun ir-data-put-address (v n at to-tls)
  "as ir-data-put, V the address of something in the image: where the image is not at its base, whoever places it
   adds the difference to these N bytes (CBCDREL1)"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) n at to-tls))
  (ir-data-put v n at to-tls)
  (let ((bit (ir-drel-at at to-tls)))
    (declare (type (unsigned-byte 32) bit))
    (when (and (= (lw pass) 2) (= (lw emit-rel) 1) (< (ash bit -5) +drel-cap+) (lw-ok))
      (setf (lw drel (ash bit -5)) (logior (lw drel (ash bit -5)) (ash 1 (logand bit 31)))
            (lw ndrel) (+ (lw ndrel) 1))))
  0)

;;; ---- addresses ------------------------------------------------------------------------------------------

(defun ir-zeroed-base ()
  "where the zeroed data starts: after the image's words (the code, the data the first pass left, the thread
   copies), aligned for the strictest zeroed object. The first pass collects the alignments before the second
   writes addresses, including address constants in initialised data"
  (round-up (+ (lw base) (* 8 (+ (lw codewords) (ceiling (lw ndata-fixed) 8) (ceiling (lw ntinit) 8))))
            (lw bssalign)))

(defun ir-code-address (l)
  "the address of the code at label L (the second pass's)"
  (declare (type (unsigned-byte 32) l))
  (+ (lw base) (* 8 (lw lab l))))

(defun ir-data-address (at)
  "the address of the data's place AT, after the code"
  (declare (type (unsigned-byte 32) at))
  (+ (lw base) (* 8 (lw codewords)) at))

(defun ir-zeroed-address (at)
  "the address of the zeroed data's place AT"
  (declare (type (unsigned-byte 32) at))
  (+ (ir-zeroed-base) at))

(defun ir-no-address ()
  "what stands for the address of a name that nothing defines, where the run only lists it (-k)"
  (lw base))

;;; ---- thread storage -------------------------------------------------------------------------------------
;;; A thread's block: the objects with an initialiser, then those that start at zero.

(defun ir-tls-begin ()
  (setf (lw tlsalign) 1))

(defun ir-tls-place (size al)
  "the place of a thread-local object of SIZE bytes aligned to AL in a thread's block"
  (declare (type (unsigned-byte 32) size al))
  (when (> al 64)
    (lrefuse "aligned to " (:udec al) " bytes, above the 64 of a thread's block")
    (return-from ir-tls-place 0))
  (when (> al (lw tlsalign)) (setf (lw tlsalign) al))
  (let ((at (round-up (lw ntls) al)))
    (declare (type (unsigned-byte 32) at))
    (setf (lw ntls) (+ at size))
    at))

(defun ir-tls-initialised-end ()
  "the objects placed so far are those with initial values"
  (setf (lw ntinit) (lw ntls)))

(defun ir-tls-clear ()
  "the initial values start as zeros"
  (if (>= (lw ntinit) +tls-cap+)
      (lw-full)
      (dotimes (i (+ (lw ntinit) 1)) (setf (lw tls i) 0)))
  0)

;;; ---- constructors ---------------------------------------------------------------------------------------
;;; A front end names a constructor by a handle of its own, and says the handle's code address when the labels
;;; are known.

(defun ir-ctor-add (fn prio)
  "FN is a constructor of priority PRIO (0 for none). The table's order is that of the priorities, those
   without one last, then that of the calls here"
  (declare (type (unsigned-byte 32) fn prio))
  (if (>= (lw nctor) +ctors-cap+)
      (lw-full)
      ;; insertion, stable: after every one of a priority not above
      (let ((i (lw nctor)))
        (declare (type (unsigned-byte 32) i))
        (loop while (and (> i 0) (> (lw ctor-prio (- i 1)) prio))
              do (setf (lw ctor-prio i) (lw ctor-prio (- i 1)) (lw ctor-fn i) (lw ctor-fn (- i 1)))
                 (setq i (- i 1)))
        (setf (lw ctor-prio i) prio (lw ctor-fn i) fn (lw nctor) (+ (lw nctor) 1))))
  0)

(defun ir-ctor-add-once (fn prio)
  "add FN at priority PRIO if it is not already in the constructors' table"
  (declare (type (unsigned-byte 32) fn prio))
  (dotimes (i (lw nctor))
    (when (= (lw ctor-fn i) fn) (return-from ir-ctor-add-once 0)))
  (ir-ctor-add fn prio))

(defun ir-ctors-off ()
  "the place of __xcc_ctors in the data, which the lowering defines: the address of each constructor in the
   order they run, then 0, for the start of the program to call (tools/xcc/README.md, \"Constructors\")"
  (when (and (= (lw ctoroff) 0) (lw-ok))
    (let* ((ps (tg-size-ptr (lw tg))) (at (ir-data-room (* (+ (lw nctor) 1) ps) ps)))
      (declare (type (unsigned-byte 32) ps at))
      (when (lw-ok) (setf (lw ctoroff) (+ at 1)))))
  (if (= (lw ctoroff) 0) 0 (- (lw ctoroff) 1)))

(defun ir-ctor-entry (i value)
  "the entry I of __xcc_ctors, where it has a place"
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) value))
  (let* ((ps (tg-size-ptr (lw tg))) (at (+ (- (lw ctoroff) 1) (* i ps))))
    (declare (type (unsigned-byte 32) ps at))
    (if (= value 0) (ir-data-put 0 ps at 0) (ir-data-put-address value ps at 0)))
  0)

(defmacro ir-ctors-fill ((fn) address)
  "__xcc_ctors' entries, once the code's labels are known: ADDRESS is the code address of the constructor whose
   handle is FN"
  `(progn
     ;; a relocatable object's constructors are its linker's (isy-add-ctors): the array is there for who names it
     (when (and (or (and (/= (lw nctor) 0) (= (lw emit-rel) 0)) (/= (lw ctors-used) 0)) (= (lw big-new) 0))
       (ir-ctors-off))
     (when (/= (lw ctoroff) 0)
       (dotimes (i (lw nctor))
         (let ((,fn (lw ctor-fn i)))
           (declare (type (unsigned-byte 32) ,fn))
           (ir-ctor-entry i ,address)))
       (ir-ctor-entry (lw nctor) 0))))

(defun ir-ctors-address ()
  "the address of __xcc_ctors, 0 where the image has none"
  (if (= (lw ctoroff) 0) 0 (ir-data-address (- (lw ctoroff) 1))))

(defun ir-ctors-used-p ()
  "true when __xcc_ctors was referenced by a unit"
  (/= (lw ctors-used) 0))

(defun ir-ctor-count ()
  "how many constructors are in the constructors' table"
  (lw nctor))

(defun ir-ctor-at (i)
  "the handle of constructor I in the order they run"
  (declare (type (unsigned-byte 32) i))
  (lw ctor-fn i))

(defun ir-ctors-ref-address ()
  "mark __xcc_ctors as referenced and return its address, or (LW BASE) before it is placed at pass end"
  (setf (lw ctors-used) 1)
  (if (= (lw ctoroff) 0) (lw base) (ir-data-address (- (lw ctoroff) 1))))

;;; ---- the host table (CC_LOWER_HOST, --native) -----------------------------------------------------------

(defun ir-sig-same (a b)
  "are the signatures at A and B in (LW SIGS) the same"
  (declare (type (unsigned-byte 32) a b))
  (loop for k from 0
        do (when (/= (lw sigs (+ a k)) (lw sigs (+ b k))) (return-from ir-sig-same nil))
           (when (= (lw sigs (+ a k)) 0) (return-from ir-sig-same t)))
  t)

(defun ir-sig-len (a)
  (declare (type (unsigned-byte 32) a))
  (let ((k 0)) (declare (type (unsigned-byte 32) k)) (loop while (/= (lw sigs (+ a k)) 0) do (setq k (+ k 1))) k))

(defun ir-host-add (name star)
  "a new entry of the host table: NAME, the signature fn-sig left at (LW NSIGS), \"*\" for STAR 1 (object), \"&\" for STAR 2 (function address), or \"T\" for STAR 3 (external thread_local)"
  (declare (type (unsigned-byte 32) name star))
  (when (or (>= (lw nhost) +hosts-cap+) (> (+ (lw nsigs) 4 +host-va-maxarg+) +sigs-cap+))
    (lw-full)
    (return-from ir-host-add 0))
  (case star
    (1 (setf (lw sigs (lw nsigs)) 42 (lw sigs (+ (lw nsigs) 1)) 0))
    (2 (setf (lw sigs (lw nsigs)) 38 (lw sigs (+ (lw nsigs) 1)) 0))
    (3 (setf (lw sigs (lw nsigs)) 84 (lw sigs (+ (lw nsigs) 1)) 0)))
  (setf (lw hostname (lw nhost)) name (lw hostsig (lw nhost)) (lw nsigs)
        (lw hostval (lw nhost)) 0
        (lw nsigs) (+ (lw nsigs) (ir-sig-len (lw nsigs)) 1))
  (setf (lw nhost) (+ (lw nhost) 1))
  (- (lw nhost) 1))

(defun ir-host-slot (k)
  "the address of the word of host entry K that holds a host object's address (the base in the first pass,
   before the table has its place)"
  (declare (type (unsigned-byte 32) k))
  (if (= (lw hostoff) +nooff+)
      (lw base)
      (+ (lw base) (* 8 (lw codewords)) (lw hostoff) (* 24 k) 16)))

(defun ir-host-layout ()
  "the host table in the data, at the end of the first pass: the entries, then each name's and signature's
   bytes, which the entries point at once the code's size is known (host-fill)"
  (let ((off (ir-data-room (* 24 (lw nhost)) 8)))
    (declare (type (unsigned-byte 32) off))
    (unless (lw-ok) (return-from ir-host-layout 0))
    (setf (lw hostoff) off)
    (dotimes (i (lw nhost))
      (let* ((n (lw hostname i)) (nl (if (= n +nooff+) 0 (name-len n))) (a (ir-data-room (+ nl 1) 1))
             (sg (lw hostsig i)) (sl (ir-sig-len sg)) (b (ir-data-room (+ sl 1) 1)))
        (declare (type (unsigned-byte 32) n nl a sg sl b))
        (unless (lw-ok) (return-from ir-host-layout 0))
        (dotimes (j nl) (setf (lw data (+ a j)) (name-byte n j)))
        (setf (lw data (+ a nl)) 0)
        (dotimes (j sl) (setf (lw data (+ b j)) (lw sigs (+ sg j))))
        (setf (lw data (+ b sl)) 0)
        ;; the strings' offsets, kept in the entries until ir-host-fill (8-byte words matching ir-data-get32)
        (ir-data-put a 8 (+ off (* 24 i)) 0)
        (ir-data-put b 8 (+ off (* 24 i) 8) 0))))
  0)

(defun ir-host-end-pass ()
  "the host table takes its place in the data after the first pass over the whole program (not one that is run
   again for big frames)"
  (when (and (/= (lw nhost) 0) (= (lw hostoff) +nooff+) (= (lw big-new) 0)) (ir-host-layout)))

(defun ir-host-fill ()
  (let ((at (+ (lw base) (* 8 (lw codewords)))))
    (declare (type (unsigned-byte 64) at))
    (dotimes (i (lw nhost))
      (let* ((e (+ (lw hostoff) (* 24 i))) (a (ir-data-get32 e)) (b (ir-data-get32 (+ e 8))))
        (declare (type (unsigned-byte 32) e a b))
        (ir-data-put (+ at a) 8 e 0)
        (ir-data-put (+ at b) 8 (+ e 8) 0)
        (ir-data-put (lw hostval i) 8 (+ e 16) 0)))))

(defun ir-host-function (name at variadic)
  "the host table's entry of the function NAME with the signature at (LW SIGS AT), made at its first call. A
   function with variable arguments (VARIADIC 1) has an entry for each signature it is called with, all of them
   the one host symbol"
  (declare (type (unsigned-byte 32) name at variadic))
  (dotimes (i (lw nhost))
    (let ((s0 (lw sigs (lw hostsig i))))
      (declare (type (unsigned-byte 32) s0))
      (when (and (= (lw hostname i) name) (/= s0 42) (/= s0 38) (/= s0 84)
                 (or (= variadic 0) (ir-sig-same (lw hostsig i) at)))
        (unless (ir-sig-same (lw hostsig i) at)
          (lrefuse "the host function " (:name name) " is called as " (:sig at) " here and as "
                  (:sig (lw hostsig i)) " before: one host function, one signature")
          (return-from ir-host-function 0))
        (return-from ir-host-function i))))
  (when (/= (lw hostoff) +nooff+)
    (lrefuse "the host function " (:name name) ", first called in the second pass")
    (return-from ir-host-function 0))
  (ir-host-add name 0))

(defun ir-host-sig (at)
  "1-based host table index of a signature-only entry for the signature at (LW SIGS AT), or 0"
  (declare (type (unsigned-byte 32) at))
  (dotimes (i (lw nhost))
    (when (and (= (lw hostname i) +nooff+) (ir-sig-same (lw hostsig i) at))
      (return-from ir-host-sig (+ i 1))))
  (when (/= (lw hostoff) +nooff+) (return-from ir-host-sig 0))
  (+ (ir-host-add +nooff+ 0) 1))

(defun ir-host-func-addr (name)
  "the host table's address-slot entry of the external function NAME: its signature \"&\", its third word filled by the link"
  (declare (type (unsigned-byte 32) name))
  (dotimes (i (lw nhost))
    (when (and (= (lw hostname i) name) (= (lw sigs (lw hostsig i)) 38) (= (lw sigs (+ (lw hostsig i) 1)) 0))
      (return-from ir-host-func-addr i)))
  (when (/= (lw hostoff) +nooff+)
    (lrefuse "the host function address " (:name name) ", first used in the second pass")
    (return-from ir-host-func-addr 0))
  (ir-host-add name 2))

(defun ir-host-tls (name at)
  "the host table's entry of thread_local variable NAME (signature \"T\"): called via hcall to load its address. AT, the
   entry's third word, is 0 for one of another file, else 1 + its place in the thread's block: two functions of a file
   may each have a static one of the same name"
  (declare (type (unsigned-byte 32) name at))
  (dotimes (i (lw nhost))
    (when (and (= (lw hostname i) name) (= (lw hostval i) at) (= (lw sigs (lw hostsig i)) 84) (= (lw sigs (+ (lw hostsig i) 1)) 0))
      (return-from ir-host-tls i)))
  (when (/= (lw hostoff) +nooff+)
    (lrefuse "the host thread_local variable " (:name name) ", first used in the second pass")
    (return-from ir-host-tls 0))
  (let ((k (ir-host-add name 3)))
    (declare (type (unsigned-byte 32) k))
    (setf (lw hostval k) at)
    k))

(defun ir-host-object (name)
  "the host table's entry of the object NAME, made at its first use: its signature \"*\", its third word the
   object's address, which an ahead-of-time object's link fills; the code reads the address there"
  (declare (type (unsigned-byte 32) name))
  (dotimes (i (lw nhost))
    (when (= (lw hostname i) name)
      (unless (and (= (lw sigs (lw hostsig i)) 42) (= (lw sigs (+ (lw hostsig i) 1)) 0))
        (lrefuse "the host name " (:name name) ", a function called as " (:sig (lw hostsig i))
                ", used as an object")
        (return-from ir-host-object 0))
      (return-from ir-host-object i)))
  (when (/= (lw hostoff) +nooff+)
    (lrefuse "the host object " (:name name) ", first used in the second pass")
    (return-from ir-host-object 0))
  (ir-host-add name 1))

;;; ---- the image ------------------------------------------------------------------------------------------
;;; Two passes: the first sizes the code, so that the second knows where the data is. A front end sets (LW PASS)
;;; to 1 and, while it is at most 2: IR-PASS-BEGIN, its functions, its objects' initialisers, IR-PASS-END.

(defun ir-image-reset ()
  "no data, thread block, constructor or host entry"
  (ir-unwind-reset)
  (when (/= (lw ndrel) 0)                 ; the last file's, where one run compiles several
    (dotimes (i +drel-cap+) (setf (lw drel i) 0))
    (setf (lw ndrel) 0))
  (setf (lw hostoff) +nooff+ (lw nhost) 0 (lw nsigs) 0 (lw codewords) 0 (lw ndata) 0 (lw ndata-fixed) 0
        (lw dataalign) 1 (lw nbss) 0 (lw bssalign) 64
        (lw ntinit) 0 (lw ntls) 0 (lw tlsalign) 1 (lw in-tls) 0 (lw nctor) 0
        (lw ctoroff) 0 (lw ctors-used) 0))

(defun ir-pass-begin ()
  "a pass over the program starts: no word, label or function yet"
  (setf (lw nw) 0 (lw nlab) 0 (lw fi) 0 (lw nfstart) 0 (lw ndbgf) 0 (lw dbgf-last-id) 0 (lw ndbg) 0 (lw nvol) 0 (lw nrel) 0)
  (ir-unwind-pass-begin))

(defun ir-next-pass ()
  "the first pass again when something found in it changes what it writes (a big frame, unwinding), else the next"
  (if (and (= (lw pass) 1) (= (lw big-new) 1))
      (setf (lw big-new) 0)
      (progn (when (= (lw pass) 1) (ir-code-sized))
             (setf (lw pass) (+ (lw pass) 1)))))

(defmacro ir-pass-end ((fn) address)
  "a pass's end: the constructors' table (ADDRESS as IR-CTORS-FILL has it), the host table, the unwinder; then
   the next pass"
  `(progn
     (ir-ctors-fill (,fn) ,address)
     (ir-host-end-pass)
     (ir-unwind-end-pass)
     ;; the address one past the last object of the data stays the data's: in an object the zeroed bytes are
     ;; another section, and their first address would be a place somewhere else. The second pass has the first's data
     (when (and (= (lw emit-rel) 1) (= (lw pass) 1)) (ir-data-room 1 1))
     (when (lw-ok) (ir-next-pass))))

(defun ir-code-sized ()
  "the first pass is over: the code's words, padded, and the data it left. With --native and in the link the
   data starts on the page after the code's last (16 KiB on macOS arm64, 4 KiB elsewhere), so that an
   ahead-of-time runtime can make the code's pages executable apart from the data's (tools/cbcaot/runtime.c);
   otherwise round up only when an object asks for alignment > 8"
  (let* ((aw (if (> (lw dataalign) 8) (ceiling (lw dataalign) 8) 1))
         (pw (if (= (lw tg) +tg-aarch64-darwin+) 2048 512))
         (step (max aw pw)))
    (declare (type (unsigned-byte 32) aw pw step))
    (setf (lw codewords) (if (= (lw code-page) 1) (* (ceiling (lw nw) step) step) (* (ceiling (lw nw) aw) aw))
          (lw ndata-fixed) (lw ndata))))

(defun ir-image-check ()
  "the second pass left code and data where the first put them"
  (when (/= (lw ndata) (lw ndata-fixed))
    (lrefuse "the data grew in the second pass: " (:udec (lw ndata)) " bytes, " (:udec (lw ndata-fixed))
             " in the first")
    (return-from ir-image-check nil))
  (when (> (lw nw) (lw codewords))
    (lrefuse "the code grew in the second pass: " (:udec (lw nw)) " words, past the " (:udec (lw codewords))
             " the first left it")
    (return-from ir-image-check nil))
  t)

(defun ir-image-layout ()
  "the image's parts: the code, the data, then the thread-local objects' initial values"
  (let ((j (+ (lw codewords) (ceiling (lw ndata) 8))))
    (declare (type (unsigned-byte 32) j))
    (setf (lw img-ncode) (lw nw)
          (lw img-nword) (+ j (ceiling (lw ntinit) 8))
          (lw img-tls-init) (if (/= (lw ntinit) 0) (+ (lw base) (* 8 j)) 0)
          (lw img-tls-init-size) (lw ntinit)
          (lw img-tls-size) (round-up (lw ntls) (lw tlsalign))
          (lw img-tls-align) (lw tlsalign)
          (lw img-bss) (if (/= (lw nbss) 0) (- (ir-zeroed-address (lw nbss)) (+ (lw base) (* 8 (lw img-nword)))) 0)
          (lw img-hosts) (if (/= (lw nhost) 0) (ir-data-address (lw hostoff)) 0))))

(defun img-word (i)
  "the image's word I: the code, the data as little-endian 64-bit words, then the thread copies"
  (declare (type (unsigned-byte 32) i))
  (let ((cw (lw codewords)) (dw (ceiling (lw ndata) 8)))
    (declare (type (unsigned-byte 32) cw dw))
    (cond ((< i (lw nw)) (lw w i))
          ((< i cw) 0)
          (t (let ((v 0) (bytes (if (< i (+ cw dw)) (lw ndata) (lw ntinit)))
                   (at (* 8 (if (< i (+ cw dw)) (- i cw) (- i cw dw)))))
               (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) bytes at))
               (dotimes (k 8)
                 (when (< (+ at k) bytes)
                   (setq v (logior v (ash (if (< i (+ cw dw)) (lw data (+ at k)) (lw tls (+ at k))) (* 8 k))))))
               v)))))
