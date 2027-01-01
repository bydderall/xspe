;;;; com.lisp - COM both ways: an interface pointer as a managed object, a managed object as an interface pointer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An interface of the program with ComImport or a Guid is COM's. Its methods are the slots of the pointer's virtual
;;;; table after IUnknown's three, or after IDispatch's seven for a dual interface, in the order of their declaration
;;;; ([MSDOCS] "Runtime Callable Wrapper", "COM Callable Wrapper", InterfaceTypeAttribute; a base interface's methods
;;;; are declared again in the derived one, as .NET asks).
;;;;
;;;; In: a pointer is an object of the one type System.__ComObject, with the pointers that QueryInterface gave it. Its
;;;; type's interface table grows by each interface that some object was asked for; its methods are stubs
;;;; (+MM-COM-SLOT+) that fetch the object's pointer and call the slot. So src/os/win32/d3d's objects, and any other
;;;; DLL's, are called with nothing of their own here.
;;;;
;;;; Out: a block for an (object, interface) pair: its virtual table, the object's root, a reference count, the
;;;; interface. The table's slots are thunks of reverse.lisp, one a method of the interface for all objects.

(in-package :os.win32)

(declaim (type u32 *mc-rcw-type* *mc-rcw-room* *mc-pair-free* *mc-ccws* *mc-ccw-free* *mc-vts* *mc-rv-unknown*))
(defparameter *mc-rcw-type* 0)                    ; System.__ComObject's record
(defparameter *mc-rcw-room* 0)                    ; the pairs its interface table has room for
(defparameter *mc-pair-free* 0)                   ; free +PR-*+ records
(defparameter *mc-ccws* 0)                        ; the blocks in use, newest first
(defparameter *mc-ccw-free* 0)
(defparameter *mc-vts* 0)                         ; the virtual tables made, one an interface
(defparameter *mc-rv-unknown* 0)                  ; the thunks of IUnknown's three and of a slot with no method: 4 words

;; the data of an object that wraps a pointer
(defconstant +rcw-identity+ 8)                    ; the pointer it was made from, 64 bits
(defconstant +rcw-pairs+ 16)                      ; the first +PR-*+ record
(defconstant +rcw-bytes+ 24)
(defconstant +pr-iface+ 0)
(defconstant +pr-next+ 4)
(defconstant +pr-pointer+ 8)                      ; 64 bits

(defconstant +ccw-vtable+ 0)                      ; a pointer's width; 64 bits are kept
(defconstant +ccw-object+ 8)                      ; the object's root slot, 64 bits
(defconstant +ccw-count+ 16)
(defconstant +ccw-iface+ 20)
(defconstant +ccw-next+ 24)
(defconstant +ccw-bytes+ 32)

;;; ---- interfaces of COM ---------------------------------------------------------------------------------

(defun mc-type-attribute (type kind)
  "the CustomAttribute row of KIND on the module's TYPE, 0 none"
  (declare (type u32 type kind))
  (mc-attribute (mc-w type +typ-module+) (cli-coded-of has-custom-attribute typedef (mc-row (mc-w type +typ-token+))) kind))

(defun mc-com-interface-p (type)
  "1 for an interface that COM knows by an interface ID"
  (declare (type u32 type))
  (if (and (mc-flag-p (mc-w type +typ-flags+) +typf-interface+) (not (mc-lib-p type)) (= (mc-w type +typ-inst+) 0)
           (/= (mc-type-attribute type +attr-guid+) 0))
      1 0))

(defun mc-hex-digit (c)
  (declare (type u32 c))
  (cond ((and (>= c 48) (<= c 57)) (- c 48)) ((and (>= c 97) (<= c 102)) (- c 87)) ((and (>= c 65) (<= c 70)) (- c 55)) (t 0)))

(defun mc-iid (iface to)
  "the 16 bytes of the interface's GuidAttribute at TO: a SerString (II.23.3) of 36 characters, 8-4-4-4-12"
  (declare (type u32 iface) (type u64 to))
  (let* ((k (mc-type-attribute iface +attr-guid+)) (md (mc-w iface +typ-module+))
         (b (if (= k 0) 0 (cli-blob md (cli-ref md customattribute value k)))) (i 0) (at 0))
    (declare (type u32 k md b i at))
    (when (or (= b 0) (< *cli-len* 39) (/= (mem-read 8 (+ b 2)) 36))
      (return-from mc-iid (mc-refuse "the Guid of " (mc-name-text (mc-w iface +typ-name+)))))
    (setq b (+ b 3))
    (loop while (and (< at 16) (< i 35))
          do (if (= (mem-read 8 (+ b i)) 45)
                 (setq i (+ i 1))
                 (let ((v (+ (* 16 (mc-hex-digit (mem-read 8 (+ b i)))) (mc-hex-digit (mem-read 8 (+ b i 1))))))
                   (declare (type u32 v))
                   ;; the first three groups are little-endian integers of 4, 2 and 2 bytes
                   (mem-write 8 (+ to (cond ((< at 4) (- 3 at)) ((< at 6) (- 9 at)) ((< at 8) (- 13 at)) (t at))) v)
                   (setq at (+ at 1) i (+ i 2)))))
    1))

(defun mc-com-base (iface)
  "how many slots come before the interface's own -> 3 or 7, 0 (said) for one with no slots of its own.
   InterfaceTypeAttribute's argument: 0 dual, which it is without one, 1 IUnknown, 2 IDispatch only"
  (declare (type u32 iface))
  (let* ((k (mc-type-attribute iface +attr-interface-type+)) (md (mc-w iface +typ-module+))
         (b (if (= k 0) 0 (cli-blob md (cli-ref md customattribute value k)))) (v (if (= b 0) 0 (mem-read 16 (+ b 2) :le))))
    (declare (type u32 k md b v))
    (cond ((= v 0) 7)
          ((= v 1) 3)
          (t (mc-refuse "the interface " (mc-name-text (mc-w iface +typ-name+)) " of the kind " (udec v) " (IDispatch's Invoke, or the Windows Runtime's)")))))

;;; ---- pointers to objects -------------------------------------------------------------------------------

(defun mc-pointer-call (p slot a b)
  "slot SLOT of the interface pointer P called with A and B -> its result; 0 when the process ended"
  (declare (type u64 p a b) (type u32 slot))
  (let ((r (guest-call (nt-ptr (+ (nt-ptr p) (* (mc-word-bytes) slot))) p a b 0)))
    (declare (type u64 r))
    (when (/= *cpu-stopped* 0) (mc-failed))
    (wrap 32 r)))

(defun mc-com-addref (p) (declare (type u64 p)) (mc-pointer-call p 1 0 0) nil)
(defun mc-com-release (p) (declare (type u64 p)) (mc-pointer-call p 2 0 0) nil)

(defmacro mc-rcw-p (ref) `(and (/= *mc-rcw-type* 0) (= (mc-w ,ref +obj-type+) *mc-rcw-type*)))

(defun mc-rcw-type-make ()
  "System.__ComObject: Object's record with a size, a finalizer and an interface table that grows -> 1, or 0"
  (let* ((object (mc-prim +et-object+)) (at (mc-new (+ 16 +typ-record-size+))) (type (+ at 16)) (n (mc-w object +typ-n-vtable+))
         (vt (mc-new (* 4 n))) (names (mc-new 32)) (fin (mc-new +mm-stride+)) (pairs (mc-new (* 8 64))))
    (declare (type u32 object at type n vt names fin pairs))
    (when (or (= at 0) (= vt 0) (= names 0) (= fin 0) (= pairs 0)) (return-from mc-rcw-type-make 0))
    (guest-move type object +typ-record-size+)
    (guest-move vt (mc-w object +typ-vtable+) (* 4 n))
    (setq fin (+ fin 16))
    (guest-move fin (mc-nth vt +vs-finalize+) +mth-size+)
    (mc-set fin +mm-name+ (literal-at (+ names 16) "Finalize"))
    (mc-set fin +mm-state+ +mm-com-end+)
    (mc-set fin +mth-module+ 0)                     ; not the library's: CIL-NATIVE-CALL reads its state
    (mc-set fin +mth-flags+ (logior +mthf-virtual+ +mthf-pinvoke+))
    (mc-set-nth vt +vs-finalize+ fin)
    (mc-set type +typ-parent+ object)
    (mc-set type +typ-name+ (literal-at names "__ComObject"))
    (mc-set type +typ-vtable+ vt)
    (mc-set type +typ-flags+ (logior +typf-finalizer+ +typf-sealed+))
    (mc-set type +typ-size+ +rcw-bytes+)
    (mc-set type +typ-ifaces+ pairs)
    (mc-set type +typ-n-ifaces+ 0)
    (setq *mc-rcw-type* type *mc-rcw-room* 64)
    1))

(defun mc-rcw-table (iface)
  "the methods of IFACE as stubs of its slots -> the table, 0 after a refusal"
  (declare (type u32 iface))
  (let* ((n (mc-w iface +typ-n-vtable+)) (base (mc-com-base iface)) (table (mc-new (* 4 (+ n 1)))))
    (declare (type u32 n base table))
    (when (or (= base 0) (= table 0)) (return-from mc-rcw-table 0))
    (dotimes (i n)
      (let ((im (mc-nth (mc-w iface +typ-vtable+) i)) (at (mc-new +mm-stride+)))
        (declare (type u32 im at))
        (when (or (= at 0) (= im 0) (= (mc-types-of im) 0)) (return-from mc-rcw-table 0))
        (setq at (+ at 16))
        (guest-move at im +mth-size+)
        (mc-set at +mm-name+ (mc-w im +mm-name+))
        (mc-set at +mm-state+ +mm-com-slot+)
        (mc-set at +mth-flags+ (logior (logand (mc-w im +mth-flags+) #x3) +mthf-virtual+ +mthf-pinvoke+))
        (mc-set at +mth-native+ (+ base i))
        (mc-set-nth table i at)))
    table))

(defun mc-rcw-knows (iface)
  "IFACE and the interfaces that it requires are in the type's table -> 1, or 0 after a refusal"
  (declare (type u32 iface))
  (let ((type *mc-rcw-type*) (n (mc-w *mc-rcw-type* +typ-n-ifaces+)))
    (declare (type u32 type n))
    (dotimes (i n) (when (= (mc-nth (mc-w type +typ-ifaces+) (* 2 i)) iface) (return-from mc-rcw-knows 1)))
    (when (= (mc-settle iface) 0) (return-from mc-rcw-knows 0))
    (when (= n *mc-rcw-room*)
      (let ((new (mc-new (* 16 n))))
        (declare (type u32 new))
        (when (= new 0) (return-from mc-rcw-knows 0))
        (guest-move new (mc-w type +typ-ifaces+) (* 8 n))
        (mc-set type +typ-ifaces+ new)
        (setq *mc-rcw-room* (* 2 n))))
    (let ((table (mc-rcw-table iface)))
      (declare (type u32 table))
      (when (= table 0) (return-from mc-rcw-knows 0))
      (mc-set-nth (mc-w type +typ-ifaces+) (* 2 n) iface)
      (mc-set-nth (mc-w type +typ-ifaces+) (+ 1 (* 2 n)) table)
      (mc-set type +typ-n-ifaces+ (+ n 1)))
    (dotimes (i (mc-w iface +typ-n-ifaces+))
      (let ((b (mc-nth (mc-w iface +typ-ifaces+) (* 2 i))))
        (declare (type u32 b))
        (when (and (= (mc-com-interface-p b) 1) (= (mc-rcw-knows b) 0)) (return-from mc-rcw-knows 0))))
    1))

(defun mc-rcw-keep (ref iface p)
  "the object REF has P as its pointer for IFACE -> 1, or 0"
  (declare (type u32 ref iface) (type u64 p))
  (let ((e *mc-pair-free*))
    (declare (type u32 e))
    (if (= e 0) (setq e (mc-new 16)) (setq *mc-pair-free* (mc-w e +pr-next+)))
    (when (= e 0) (return-from mc-rcw-keep 0))
    (mc-set e +pr-iface+ iface)
    (mc-set e +pr-next+ (mc-w ref +rcw-pairs+))
    (mem-write 64 (+ e +pr-pointer+) p :le)
    (mc-set ref +rcw-pairs+ e)
    1))

(defun mc-rcw-pointer (ref iface)
  "the pointer of the object REF for IFACE, asked for with QueryInterface once -> it, lent; 0 when it has none"
  (declare (type u32 ref iface))
  (let ((e (mc-w ref +rcw-pairs+)) (identity (mem-read 64 (+ ref +rcw-identity+) :le)))
    (declare (type u32 e) (type u64 identity))
    (when (= (mc-com-interface-p iface) 0) (return-from mc-rcw-pointer identity))
    (loop while (/= e 0)
          do (when (= (mc-w e +pr-iface+) iface) (return-from mc-rcw-pointer (mem-read 64 (+ e +pr-pointer+) :le)))
             (setq e (mc-w e +pr-next+)))
    (when (= identity 0) (return-from mc-rcw-pointer 0))
    (let* ((sp (cpu-sp)) (at (mc-stack-room 32)) (hr 0) (p 0))
      (declare (type u64 sp at p) (type u32 hr))
      (when (= (mc-iid iface at) 1)
        (setq hr (mc-pointer-call identity 0 at (+ at 16)) p (nt-ptr (+ at 16))))
      (cpu-set-sp sp)
      (when (or (/= *mc-bad* 0) (mc-pending-p) (/= (logand hr #x80000000) 0) (= p 0)) (return-from mc-rcw-pointer 0))
      (if (and (= (mc-rcw-knows iface) 1) (= (mc-rcw-keep ref iface p) 1)) p 0))))

(defun mc-com-object (p iface own)
  "the object for the interface pointer P, which a signature gives the type IFACE: the managed object behind a pointer
   that came from here, else a new wrapper -> its reference, 0 for a null pointer or after a refusal. OWN is 1 when the
   reference that came with P is the object's now"
  (declare (type u64 p) (type u32 iface own))
  (when (= p 0) (return-from mc-com-object 0))
  (when (and (/= *mc-rv-unknown* 0) (= (nt-ptr (nt-ptr p)) (mc-nth *mc-rv-unknown* 0)))
    (let ((o (mc-ccw-object p)))
      (declare (type u32 o))
      (when (= own 1) (mc-ccw-release (wrap 32 p)))
      (return-from mc-com-object o)))
  (when (and (= *mc-rcw-type* 0) (= (mc-rcw-type-make) 0)) (return-from mc-com-object 0))
  (let ((ref (wrap 32 (isa.cil:cil-alloc-object *mc-cpu* *mc-rcw-type* +rcw-bytes+ 0))) (sp (mc-cpu-sp)))
    (declare (type u32 ref sp))
    (when (= ref 0) (return-from mc-com-object 0))
    ;; on the stack for the collector, while the pointer's own code may run
    (mc-push ref +k-ref+)
    (when (= own 0) (mc-com-addref p))
    (mem-write 64 (+ ref +rcw-identity+) p :le)
    (when (= (mc-com-interface-p iface) 1)
      ;; the pair has a reference of its own, which the finalizer gives back
      (mc-com-addref p)
      (when (or (= (mc-rcw-knows iface) 0) (= (mc-rcw-keep ref iface p) 0)) (setq ref 0)))
    (setf (mc-cpu-sp) (wrap 16 sp))
    ref))

(defun mc-rcw-end (ref)
  "the finalizer of a wrapper: each pointer given back"
  (declare (type u32 ref))
  (let ((e (mc-w ref +rcw-pairs+)) (identity (mem-read 64 (+ ref +rcw-identity+) :le)))
    (declare (type u32 e) (type u64 identity))
    (mc-set ref +rcw-pairs+ 0)
    (mem-write 64 (+ ref +rcw-identity+) 0 :le)
    (loop while (/= e 0)
          do (let ((next (mc-w e +pr-next+)))
               (declare (type u32 next))
               (mc-com-release (mem-read 64 (+ e +pr-pointer+) :le))
               (mc-set e +pr-next+ *mc-pair-free*)
               (setq *mc-pair-free* e e next)))
    (when (/= identity 0) (mc-com-release identity)))
  nil)

(defun mc-com-call (m state)
  "a stub's call (CIL-NATIVE-CALL) -> 1, or 0"
  (declare (type u32 m state))
  (let* ((n (mc-w m +mth-nargs+)) (base (- (mc-cpu-sp) n)) (ref (wrap 32 (mc-slot base))) (p 0) (r 0))
    (declare (type u32 n base ref r) (type u64 p))
    (when (= state +mm-com-end+)
      (mc-rcw-end ref)
      (setf (mc-cpu-sp) (wrap 16 base))
      (return-from mc-com-call (if (mc-pending-p) 0 1)))
    (setq p (mc-rcw-pointer ref (mc-w m +mth-owner+)))
    (when (or (/= *mc-bad* 0) (mc-pending-p)) (return-from mc-com-call 0))
    (when (= p 0) (return-from mc-com-call (mc-throw-new "System" "InvalidCastException")))
    (os.clr::with-pins
      (os.clr::gc-pin ref)
      (setf (mc-slot base) p (mc-kind base) +k-i+)
      (setq r (mc-call (nt-ptr (+ (nt-ptr p) (* (mc-word-bytes) (mc-w m +mth-native+)))) m n (mc-w m +mth-locals-sig+) (mc-mth-type m n) 1 0
                       (if (= (logand (cli-ref (mc-w m +mth-module+) methoddef implflags (mc-row (mc-w m +mth-token+))) +mi-preservesig+) 0) 2 1))))
    r))

(defun isa.cil:cil-cast-p (cpu obj type)
  "1 when OBJ is an instance of TYPE: src/os/clr's answer, but a wrapper is asked with QueryInterface (III.4.3)"
  (declare (type isa.cil:cil cpu) (type (unsigned-byte 64) obj) (type (unsigned-byte 32) type) (ignore cpu))
  (let ((ref (wrap 32 obj)))
    (declare (type u32 ref))
    (if (and (mc-rcw-p ref) (= (mc-com-interface-p type) 1))
        (progn (setq *mc-bad* 0)
               (let ((p (mc-rcw-pointer ref type)))
                 (declare (type u64 p))
                 (when (/= *mc-bad* 0) (mc-failed))
                 (if (= p 0) 0 1)))
        (os.clr::type-fits (mc-w ref +obj-type+) type))))

;;; ---- objects to pointers -------------------------------------------------------------------------------

(defun mc-ccw-object (p) "the object of the block at P" (declare (type u64 p)) (mc-w (wrap 32 p) +ccw-object+))

(defun mc-ccw-vtable (iface)
  "the virtual table for IFACE, 0 for IUnknown alone -> its address, 0 after a refusal"
  (declare (type u32 iface))
  (let ((e *mc-vts*))
    (declare (type u32 e))
    (loop while (/= e 0)
          do (when (= (mc-w e 0) iface) (return-from mc-ccw-vtable (+ e 16)))
             (setq e (mc-w e 4)))
    (when (= *mc-rv-unknown* 0)
      (let ((u (mc-new 16)))
        (declare (type u32 u))
        (when (= u 0) (return-from mc-ccw-vtable 0))
        (dotimes (i 4)
          (let ((a (mc-rv-new (+ +rv-query+ i) 0 0)))
            (declare (type u32 a))
            (when (= a 0) (return-from mc-ccw-vtable 0))
            (mc-set-nth u i a)))
        (setq *mc-rv-unknown* u)))
    (let* ((n (if (= iface 0) 0 (mc-w iface +typ-n-vtable+))) (base (if (= iface 0) 3 (mc-com-base iface)))
           (e (mc-new (+ 16 (* (mc-word-bytes) (+ base n))))) (vt (+ e 16)))
      (declare (type u32 n base e vt))
      (when (or (= base 0) (= e 0)) (return-from mc-ccw-vtable 0))
      (dotimes (i base) (nt-set-ptr (+ vt (* (mc-word-bytes) i)) (mc-nth *mc-rv-unknown* (min i 3))))
      (dotimes (i n)
        (let* ((im (mc-nth (mc-w iface +typ-vtable+) i)) (a (mc-rv-new +rv-com+ im 0)))
          (declare (type u32 im a))
          (when (= a 0) (return-from mc-ccw-vtable 0))
          (nt-set-ptr (+ vt (* (mc-word-bytes) (+ base i))) a)))
      (mc-set e 0 iface)
      (mc-set e 4 *mc-vts*)
      (setq *mc-vts* e)
      vt)))

(defun mc-ccw (ref iface)
  "the block of the object REF for IFACE, its count one higher -> its address, 0 after a refusal"
  (declare (type u32 ref iface))
  (let ((b *mc-ccws*))
    (declare (type u32 b))
    (loop while (/= b 0)
          do (when (and (= (mc-ccw-object b) ref) (= (mc-w b +ccw-iface+) iface))
               (mc-set b +ccw-count+ (+ (mc-w b +ccw-count+) 1))
               (return-from mc-ccw b))
             (setq b (mc-w b +ccw-next+)))
    (let ((vt (mc-ccw-vtable iface)))
      (declare (type u32 vt))
      (when (= vt 0) (return-from mc-ccw 0))
      (setq b *mc-ccw-free*)
      (if (= b 0) (setq b (mc-new +ccw-bytes+)) (setq *mc-ccw-free* (mc-w b +ccw-next+)))
      (when (= b 0) (return-from mc-ccw 0))
      (mem-write 64 (+ b +ccw-vtable+) vt :le)
      (mem-write 64 (+ b +ccw-object+) ref :le)
      (mc-set b +ccw-count+ 1)
      (mc-set b +ccw-iface+ iface)
      (when (= (os.clr:clr-root-add (+ b +ccw-object+)) 0) (return-from mc-ccw (mc-refuse "no root left for an object given to COM")))
      (mc-set b +ccw-next+ *mc-ccws*)
      (setq *mc-ccws* b)
      b)))

(defun mc-ccw-addref (b)
  (declare (type u32 b))
  (mc-set b +ccw-count+ (+ (mc-w b +ccw-count+) 1))
  (mc-w b +ccw-count+))

(defun mc-ccw-release (b)
  "one reference less; with none the block holds the object no more"
  (declare (type u32 b))
  (let ((n (mc-w b +ccw-count+)) (at *mc-ccws*) (before 0))
    (declare (type u32 n at before))
    (when (= n 0) (return-from mc-ccw-release 0))
    (mc-set b +ccw-count+ (- n 1))
    (when (= n 1)
      (loop while (and (/= at 0) (/= at b)) do (setq before at at (mc-w at +ccw-next+)))
      (when (= at b)
        (if (= before 0) (setq *mc-ccws* (mc-w b +ccw-next+)) (mc-set before +ccw-next+ (mc-w b +ccw-next+))))
      (os.clr:clr-root-remove (+ b +ccw-object+))
      (mem-write 64 (+ b +ccw-object+) 0 :le)
      (mc-set b +ccw-next+ *mc-ccw-free*)
      (setq *mc-ccw-free* b))
    (- n 1)))

(defun mc-auto-drop (mark)
  "the blocks made for a call since MARK lose the call's reference"
  (declare (type u32 mark))
  (loop while (> *mc-auto-n* mark)
        do (setq *mc-auto-n* (- *mc-auto-n* 1))
           (mc-ccw-release (aref *mc-auto* *mc-auto-n*)))
  nil)

(defun mc-com-pointer (ref iface)
  "an interface pointer for the object REF, lent until MC-AUTO-DROP; 0 for null or after a refusal"
  (declare (type u32 ref iface))
  (cond ((= ref 0) 0)
        ((mc-rcw-p ref)
         (let ((p (mc-rcw-pointer ref iface)))
           (declare (type u64 p))
           (when (and (= p 0) (= *mc-bad* 0) (not (mc-pending-p))) (mc-throw-new "System" "InvalidCastException"))
           p))
        ((>= *mc-auto-n* 256) (mc-refuse "more than 256 objects given to COM at once"))
        (t (let ((b (mc-ccw ref (if (= (mc-com-interface-p iface) 1) iface 0))))
             (declare (type u32 b))
             (when (/= b 0)
               (setf (aref *mc-auto* *mc-auto-n*) b)
               (setq *mc-auto-n* (+ *mc-auto-n* 1)))
             b))))

(defun mc-ccw-query (this iid out)
  "IUnknown::QueryInterface of a managed object ([MSDOCS]): IUnknown itself, or a COM interface that its type has"
  (declare (type u64 this iid out))
  (when (or (= out 0) (= iid 0)) (return-from mc-ccw-query +hr-e-pointer+))
  (nt-set-ptr out 0)
  (let* ((ref (mc-ccw-object this)) (type (mc-w ref +obj-type+)) (b 0) (at (+ *mc-scratch* +mc-s-value+ 16)))
    (declare (type u32 ref type b at))
    ;; 00000000-0000-0000-C000-000000000046: one block for all, so that two objects compare (IUnknown's rule)
    (if (and (= (mem-read 64 iid :le) 0) (= (mem-read 64 (+ iid 8) :le) #x46000000000000C0))
        (setq b (mc-ccw ref 0))
        (loop while (and (/= type 0) (= b 0))
              do (dotimes (i (mc-w type +typ-n-ifaces+))
                   (let ((f (mc-nth (mc-w type +typ-ifaces+) (* 2 i))))
                     (declare (type u32 f))
                     (when (and (= b 0) (= (mc-com-interface-p f) 1) (= (mc-iid f at) 1)
                                (= (mem-read 64 at :le) (mem-read 64 iid :le)) (= (mem-read 64 (+ at 8) :le) (mem-read 64 (+ iid 8) :le)))
                       (setq b (mc-ccw ref f)))))
                 (setq type (mc-w type +typ-parent+))))
    (when (/= *mc-bad* 0) (return-from mc-ccw-query +hr-e-fail+))
    (when (= b 0) (return-from mc-ccw-query +hr-e-nointerface+))
    (nt-set-ptr out b)
    0))

(defun mc-com-reset ()
  (setq *mc-rcw-type* 0 *mc-rcw-room* 0 *mc-pair-free* 0 *mc-ccws* 0 *mc-ccw-free* 0 *mc-vts* 0 *mc-auto-n* 0 *mc-rv-unknown* 0)
  nil)
