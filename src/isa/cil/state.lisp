;;;; state.lisp - .NET CIL machine state: 64-bit evaluation slots, frame pointers, heap, exceptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

;;; Halt codes
(defconstant +halt-run+      0)
(defconstant +halt-return+   1)
(defconstant +halt-uncaught+ 2)
(defconstant +halt-break+    3)

;;; Exception codes
(defconstant +exc-none+       0)
(defconstant +exc-illegal+    1)
(defconstant +exc-null-ref+   2)
(defconstant +exc-bounds+     3)
(defconstant +exc-div-zero+   4)
(defconstant +exc-overflow+   5)
(defconstant +exc-unresolved+ 6)
(defconstant +exc-refused+    7)

;;; What the exception codes above do not say of a managed exception (ECMA-335 III.1.7.5)
(defconstant +exc-stack+       8)   ; StackOverflowException
(defconstant +exc-thrown+      9)   ; CIL-EXO holds the exception object
(defconstant +exc-cast+        10)  ; InvalidCastException
(defconstant +exc-array-store+ 11)  ; ArrayTypeMismatchException
(defconstant +exc-not-finite+  12)  ; ArithmeticException (ckfinite)

;;; What a slot of the evaluation stack, an argument or a local holds (ECMA-335 III.1.1). A 32-bit integer, and a
;;; native int of a 32-bit model, is kept sign-extended to the slot's 64 bits; an address zero-extended; a float32
;;; as its 32 bits; a struct as a reference to a private box of it. The CIL itself never sees the kinds: they are
;;; the types that III.1.8 has a verifier compute, one for each slot at each instruction.
(defconstant +k-i8+     0)   ; int64; also a slot that nobody gave a type
(defconstant +k-i4+     1)
(defconstant +k-i+      2)   ; native int, unmanaged pointer, method pointer
(defconstant +k-r4+     3)
(defconstant +k-r8+     4)
(defconstant +k-ref+    5)   ; O
(defconstant +k-byref+  6)   ; &
(defconstant +k-struct+ 7)   ; reference to a box that no other slot shares
(defconstant +k-home+   8)   ; a local or argument that lives in memory: reference to a vector of one element
;; of a place (a field, an element, a declared local) and never of the evaluation stack (I.12.1.2)
(defconstant +k-i1+     9)
(defconstant +k-u1+     10)
(defconstant +k-i2+     11)
(defconstant +k-u2+     12)
(defconstant +k-declared+ #x80)  ; added to a local's or an argument's kind: its type is known and stores convert to it

;;; Prefixes in effect for the next instruction (ECMA-335 III.2)
(defconstant +pfx-volatile+    1)
(defconstant +pfx-tail+        2)
(defconstant +pfx-readonly+    4)
(defconstant +pfx-constrained+ 8)

;;; Frame link: u64 slots at lp + nlocals. After them one slot for each exception clause of the method, which holds
;;; the exception that its handler caught (rethrow); then the evaluation stack.
(defconstant +frame-pc+         0)
(defconstant +frame-ap+         1)
(defconstant +frame-lp+         2)
(defconstant +frame-sp+         3)
(defconstant +frame-fp+         4)
(defconstant +frame-cb+         5)
(defconstant +frame-mth+        6)
(defconstant +frame-how+        7)   ; +how-*+
(defconstant +frame-lo+         8)   ; a handler's frame: its first byte and the byte after it, from the
(defconstant +frame-hi+         9)   ;   method's first instruction
(defconstant +frame-lmem+       10)  ; the caller's CIL-LMEM (localloc)
(defconstant +frame-link-words+ 11)

(defconstant +how-call+    0)
(defconstant +how-invoke+  1)  ; entered by CIL-INVOKE: no exception passes it by itself
(defconstant +how-filter+  2)  ; a filter at work, above the frames that the exception may still unwind
(defconstant +how-finally+ 3)  ; a finally or fault handler at work

;;; Records (low guest memory, 32-bit little-endian fields). A metadata token names one through
;;; CIL-RESOLVE-TOKEN (hooks.lisp); the loader writes them from the tables of ECMA-335 II.22.

;;; Method record
(defconstant +mth-code+       0)  ; address of the first instruction
(defconstant +mth-nlocals+    4)
(defconstant +mth-nargs+      8)  ; the receiver counted
(defconstant +mth-max-stack+  12)
(defconstant +mth-ret-kind+   16)  ; +ret-void+ or +ret-val+
(defconstant +mth-flags+      20)  ; +mthf-*+
(defconstant +mth-owner+      24)  ; type record, 0: none
(defconstant +mth-vslot+      28)  ; index in the vtable, +vslot-none+: none
(defconstant +mth-eh+         32)  ; table of +mth-n-eh+ clauses (+ehc-*+), 0: none
(defconstant +mth-n-eh+       36)
(defconstant +mth-sig+        40)  ; signature blob (II.23.2.1)
(defconstant +mth-native+     44)  ; thunk, or number of the internal call
(defconstant +mth-token+      48)
(defconstant +mth-module+     52)
(defconstant +mth-inst+       56)  ; table of the instantiation's type records, 0: none
(defconstant +mth-locals-sig+ 60)  ; table of slot types, 0: none (CIL-SLOT-TYPE)
(defconstant +mth-size+       64)  ; bytes of the record
(defconstant +vslot-none+ #xFFFFFFFF)
(defconstant +ret-void+ 0)
(defconstant +ret-val+  1)

(defconstant +mthf-static+       1)
(defconstant +mthf-virtual+      2)
(defconstant +mthf-pinvoke+      4)  ; body behind CIL-NATIVE-CALL
(defconstant +mthf-internal+     8)  ; body behind CIL-INTERNAL-CALL
(defconstant +mthf-synchronized+ 16)
(defconstant +mthf-no-body+      32)  ; abstract
(defconstant +mthf-init-locals+  64)  ; II.25.4.4 CorILMethod_InitLocals
(defconstant +mthf-unmanaged+    128)  ; UnmanagedCallersOnly

;;; Type record
(defconstant +typ-size+        0)  ; instance bytes, the header in
(defconstant +typ-flags+       4)  ; +typf-*+
(defconstant +typ-kind+        8)  ; element type (+et-*+, II.23.1.16)
(defconstant +typ-parent+      12)
(defconstant +typ-vtable+      16)  ; array of method records
(defconstant +typ-n-vtable+    20)
(defconstant +typ-ifaces+      24)  ; pairs: interface type, its first slot's table
(defconstant +typ-n-ifaces+    28)
(defconstant +typ-elem+        32)  ; an array's element type; an enum's underlying type
(defconstant +typ-elem-size+   36)  ; bytes of an element in an array
(defconstant +typ-refmap+      40)  ; a bit for each pointer-sized word, 0: no references
(defconstant +typ-statics+     44)  ; storage of the static fields
(defconstant +typ-cctor+       48)  ; method record, 0: none
(defconstant +typ-cctor-state+ 52)  ; 0: not run
(defconstant +typ-token+       56)
(defconstant +typ-module+      60)
(defconstant +typ-inst+        64)
(defconstant +typ-name+        68)  ; UTF-8, NUL-ended
(defconstant +typ-namespace+   72)
(defconstant +typ-fields+      76)
(defconstant +typ-n-fields+    80)
(defconstant +typ-methods+     84)
(defconstant +typ-n-methods+   88)
(defconstant +typ-align+       92)
(defconstant +typ-record-size+ 96)  ; bytes of the record

(defconstant +typf-value+      1)
(defconstant +typf-interface+  2)
(defconstant +typf-abstract+   4)
(defconstant +typf-sealed+     8)
(defconstant +typf-array+      16)
(defconstant +typf-enum+       32)
(defconstant +typf-delegate+   64)
(defconstant +typf-finalizer+  128)
(defconstant +typf-byref-like+ 256)
(defconstant +typf-nullable+   512)  ; System.Nullable`1: its fields are hasValue and value, in this order

;;; Element types [ECMA-335 II.23.1.16]
(defconstant +et-end+         #x00)
(defconstant +et-void+        #x01)
(defconstant +et-boolean+     #x02)
(defconstant +et-char+        #x03)
(defconstant +et-i1+          #x04)
(defconstant +et-u1+          #x05)
(defconstant +et-i2+          #x06)
(defconstant +et-u2+          #x07)
(defconstant +et-i4+          #x08)
(defconstant +et-u4+          #x09)
(defconstant +et-i8+          #x0A)
(defconstant +et-u8+          #x0B)
(defconstant +et-r4+          #x0C)
(defconstant +et-r8+          #x0D)
(defconstant +et-string+      #x0E)
(defconstant +et-ptr+         #x0F)
(defconstant +et-byref+       #x10)
(defconstant +et-valuetype+   #x11)
(defconstant +et-class+       #x12)
(defconstant +et-var+         #x13)
(defconstant +et-array+       #x14)
(defconstant +et-genericinst+ #x15)
(defconstant +et-typedbyref+  #x16)
(defconstant +et-i+           #x18)
(defconstant +et-u+           #x19)
(defconstant +et-fnptr+       #x1B)
(defconstant +et-object+      #x1C)
(defconstant +et-szarray+     #x1D)
(defconstant +et-mvar+        #x1E)

;;; Exception clause: the fat form of II.25.4.6, 24 bytes, whatever form the image has. Offsets are bytes
;;; from the method's first instruction.
(defconstant +ehc-flags+       0)  ; +eh-*+
(defconstant +ehc-try+         4)
(defconstant +ehc-try-len+     8)
(defconstant +ehc-handler+     12)
(defconstant +ehc-handler-len+ 16)
(defconstant +ehc-class+       20)  ; class token, or the offset of the filter
(defconstant +ehc-size+        24)
(defconstant +eh-catch+   0)
(defconstant +eh-filter+  1)
(defconstant +eh-finally+ 2)
(defconstant +eh-fault+   4)

;;; Object / array header layout (bytes; 32-bit fields)
(defconstant +obj-type+   0)
(defconstant +obj-len+    4)
(defconstant +obj-header+ 8)

;;; Field record
(defconstant +fld-off+   0)  ; from the object's address, or from the owner's statics
(defconstant +fld-kind+  4)  ; 1, 2, 4 or 8 signed bytes, where the type is 0
(defconstant +fld-type+  8)  ; type record, 0: +fld-kind+ says it
(defconstant +fld-flags+ 12)  ; +fldf-*+
(defconstant +fld-token+ 16)
(defconstant +fld-owner+ 20)
(defconstant +fld-size+  24)  ; bytes of the record
(defconstant +fldf-static+  1)
(defconstant +fldf-literal+ 2)
(defconstant +fldf-thread+  4)  ; thread static

(defstruct (cil (:conc-name cil-) (:predicate cil-state-p))
  (slots (make-array 65536 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (65536)))
  (kinds (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (65536)))
  (ap 0 :type (unsigned-byte 16))
  (lp 0 :type (unsigned-byte 16))
  (sp 0 :type (unsigned-byte 16))
  (fp 0 :type (unsigned-byte 16))
  (depth 0 :type (unsigned-byte 16))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (cb 0 :type (unsigned-byte 32))
  (mth 0 :type (unsigned-byte 32))
  (heap 0 :type (unsigned-byte 32))
  (hend 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 8))
  (xarg 0 :type (unsigned-byte 32))
  (halt 0 :type (unsigned-byte 8))
  (steps 0 :type (unsigned-byte 32))
  ;; the exception object in flight (+EXC-THROWN+): a root of the collector, as the slots below SP are
  (exo 0 :type (unsigned-byte 64))
  ;; the prefixes read, and the type of constrained.
  (pfx 0 :type (unsigned-byte 8))
  (ctype 0 :type (unsigned-byte 32))
  ;; where the search for a handler ended: the frame's depth and the clause
  (hit-depth 0 :type (unsigned-byte 16))
  (hit-clause 0 :type (unsigned-byte 32))
  (verdict 0 :type (unsigned-byte 32))
  ;; memory for localloc: the next free byte and the end
  (lmem 0 :type (unsigned-byte 64))
  (lend 0 :type (unsigned-byte 64)))

(defregs cil
  (slot :count 65536 :width 64 :role :gpr :slot cil-slots)
  (kind :count 65536 :width 8 :slot cil-kinds)
  (ap   :width 16)
  (lp   :width 16)
  (sp   :width 16)
  (fp   :width 16))

(defcontrol cil
  :pc (cil-pc cpu)
  :npc (cil-npc cpu)
  :addr-width 32
  :insn-bytes :variable
  :rel-base :npc
  ;; rec.lisp
  :decoded (:fetch cil-rec-fetch :decode cil-rec-form :len cil-rec-len :outside cil-rec-outside-p
            :run cil-rec-run :invalidate cil-rec-invalidate :fields ((offset cil-rec-offset))))

(defexceptions cil
  :place (cil-exc cpu)
  :record ((:address (cil-xarg cpu) 32))
  :kinds ((:illegal    +exc-illegal+)
          (:null-ref   +exc-null-ref+)
          (:bounds     +exc-bounds+)
          (:div-zero   +exc-div-zero+)
          (:overflow   +exc-overflow+)
          (:unresolved +exc-unresolved+)
          (:refused    +exc-refused+)
          (:stack-overflow +exc-stack+)
          (:thrown     +exc-thrown+)
          (:cast       +exc-cast+)
          (:array-store +exc-array-store+)
          (:not-finite +exc-not-finite+)))

;; Little-endian whatever the machine (ECMA-335 I.12.6.3 leaves it open; every NT target here is little-endian), with
;; the model's addresses. Under the build's wide guest memory a 64-bit model reaches all of it (src/core/mem.lisp).
(defmacro define-cil-mem ()
  (cond ((= (cil-model-ptr-bytes) 4) '(defmem cil :order :le :addr-width 32))
        ((mem-wide-p) `(defmem cil :order :le :addr-width 64 :space ,+mem-wide-bits+))
        (t '(defmem cil :order :le :addr-width 64))))
(define-cil-mem)

(defun cil-reset (cpu)
  "Reset all CIL machine state registers and clear the 64-bit slot file."
  (declare (type cil cpu))
  (setf (cil-ap cpu)    0
        (cil-lp cpu)    0
        (cil-sp cpu)    0
        (cil-fp cpu)    0
        (cil-depth cpu) 0
        (cil-pc cpu)    0
        (cil-npc cpu)   0
        (cil-cb cpu)    0
        (cil-mth cpu)   0
        (cil-heap cpu)  0
        (cil-hend cpu)  0
        (cil-exc cpu)   +exc-none+
        (cil-xarg cpu)  0
        (cil-halt cpu)  +halt-run+
        (cil-steps cpu) 0
        (cil-exo cpu)   0
        (cil-pfx cpu)   0
        (cil-ctype cpu) 0
        (cil-lmem cpu)  0
        (cil-lend cpu)  0)
  (let ((slots (cil-slots cpu)))
    (declare (type (simple-array (unsigned-byte 64) (65536)) slots))
    (dotimes (i 65536)
      (setf (aref slots i) 0)))
  (let ((kinds (cil-kinds cpu)))
    (declare (type (simple-array (unsigned-byte 8) (65536)) kinds))
    (dotimes (i 65536)
      (setf (aref kinds i) 0)))
  nil)
