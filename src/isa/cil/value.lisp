;;;; value.lisp - what the CIL instructions with a type or a field token do: fields, elements, boxes, casts, tokens.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each function is the body of the instruction it is named for (object.lisp). It reads its operands from the
;;;; evaluation stack, leaves them there until nothing can raise any more (so that the collector sees them and a
;;;; class constructor may run in between), and writes the result's kind with the result.

(in-package :isa.cil)

(defmacro with-token ((record token) &body body)
  "BODY with RECORD what TOKEN names in the current method's module; nothing after a raise"
  `(let ((,record (cil-resolve-token cpu (cil-mth cpu) ,token)))
     (declare (type (unsigned-byte 32) ,record))
     (when (/= ,record 0) ,@body)))

(defmacro result-typed (pops k type at)
  "load the value of the kind K and TYPE at the address AT, then take POPS slots off and push it"
  (let ((v (gensym "V")) (kind (gensym "K")))
    `(let* ((,kind ,k) (,v (cil-load-value cpu ,kind ,type ,at)))
       (declare (type (unsigned-byte 64) ,v))
       (unless (raised-p)
         (move-sp ,(- pops))
         (push-typed ,v (cil-stack-kind ,kind))))))

;;; ---- fields (III.4.10, 11, 14, 15, 28, 30) -------------------------------------------------------

(defun cil-field-kind (cpu fld)
  (declare (type cil cpu) (type (unsigned-byte 32) fld))
  (with-isa (cil)
    (let ((type (mem 32 (+ fld +fld-type+))) (bytes (mem 32 (+ fld +fld-kind+))))
      (declare (type (unsigned-byte 32) type bytes))
      (cond ((/= type 0) (cil-type-kind cpu type))
            ((= bytes 1) +k-i1+)
            ((= bytes 2) +k-i2+)
            ((= bytes 4) +k-i4+)
            (t +k-i8+)))))

(defun cil-static-address (cpu fld)
  "address of the static field FLD, its class constructor run first (II.10.5.3); 0 when the instruction ends here"
  (declare (type cil cpu) (type (unsigned-byte 32) fld))
  (with-isa (cil)
    (let ((owner (mem 32 (+ fld +fld-owner+))) (off (mem 32 (+ fld +fld-off+))))
      (declare (type (unsigned-byte 32) owner off))
      (cond ((flag-p (mem 32 (+ fld +fld-flags+)) +fldf-literal+)   ; a literal has no storage (II.16.1.2)
             (raise :illegal :address fld)
             0)
            ((and (/= owner 0) (= (cil-run-cctor cpu owner) 0)) 0)
            ((flag-p (mem 32 (+ fld +fld-flags+)) +fldf-thread+) (cil-thread-static cpu fld))
            ((= owner 0) off)
            (t (wrap 64 (+ (mem 32 (+ owner +typ-statics+)) off)))))))

(defun cil-instance-address (cpu fld n)
  "address of the field FLD in what slot N holds: an object, a struct (by its box), or a pointer to a struct's data,
which has no header before it; 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) fld) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((v (reg slot n)) (k (slot-kind n)) (off (mem 32 (+ fld +fld-off+))))
      (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) k) (type (unsigned-byte 32) off))
      (cond ((= v 0) (raise :null-ref) 0)
            ((or (= k +k-byref+) (= k +k-i+)) (wrap 64 (- (+ v off) +obj-header+)))
            (t (wrap 64 (+ v off)))))))

(defmacro static-p (fld) `(flag-p (mem 32 (+ ,fld +fld-flags+)) +fldf-static+))

(defun cil-field-address (cpu fld n)
  "address of FLD for an instruction whose object is in slot N, which a static field leaves unread"
  (declare (type cil cpu) (type (unsigned-byte 32) fld) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (if (static-p fld) (cil-static-address cpu fld) (cil-instance-address cpu fld n))))

(defun cil-do-ldfld (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-field-address cpu fld (top-slot -1))))
        (declare (type (unsigned-byte 64) at))
        (when (/= at 0)
          (result-typed 1 (cil-field-kind cpu fld) (mem 32 (+ fld +fld-type+)) at)))))
  nil)

(defun cil-do-stfld (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-field-address cpu fld (top-slot -2))) (k (cil-field-kind cpu fld)))
        (declare (type (unsigned-byte 64) at) (type (unsigned-byte 8) k))
        (when (/= at 0)
          (cil-coerce cpu (top-slot -1) k)
          (cil-store-value cpu k (mem 32 (+ fld +fld-type+)) at (stack-u64 -1))
          (move-sp -2)))))
  nil)

(defun cil-do-ldflda (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-field-address cpu fld (top-slot -1))) (k (kind-at -1)))
        (declare (type (unsigned-byte 64) at) (type (unsigned-byte 8) k))
        (when (/= at 0)
          (move-sp -1)
          ;; an unmanaged pointer gives an unmanaged pointer (III.4.11)
          (push-typed (ptr-value at) (if (= k +k-i+) +k-i+ +k-byref+))))))
  nil)

(defun cil-do-ldsfld (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-static-address cpu fld)))
        (declare (type (unsigned-byte 64) at))
        (when (/= at 0)
          (result-typed 0 (cil-field-kind cpu fld) (mem 32 (+ fld +fld-type+)) at)))))
  nil)

(defun cil-do-stsfld (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-static-address cpu fld)) (k (cil-field-kind cpu fld)))
        (declare (type (unsigned-byte 64) at) (type (unsigned-byte 8) k))
        (when (/= at 0)
          (cil-coerce cpu (top-slot -1) k)
          (cil-store-value cpu k (mem 32 (+ fld +fld-type+)) at (stack-u64 -1))
          (move-sp -1)))))
  nil)

(defun cil-do-ldsflda (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (fld tok)
      (let ((at (cil-static-address cpu fld)))
        (declare (type (unsigned-byte 64) at))
        (when (/= at 0) (push-typed (ptr-value at) +k-byref+)))))
  nil)

;;; ---- arrays --------------------------------------------------------------------------------------

(defun cil-do-newarr (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (elem tok)
      (let ((n (stack-u64 -1)))
        (declare (type (unsigned-byte 64) n))
        (cond ((= (bit-at n 63) 1) (raise :overflow))       ; III.4.20: OverflowException
              ((> n #x7FFFFFFF) (raise :refused :address elem)) ; no heap here holds one
              (t
               (let ((ref (cil-new-vector cpu elem (wrap 32 n))))
                 (declare (type (unsigned-byte 64) ref))
                 (when (/= ref 0)
                   (move-sp -1)
                   (push-typed ref +k-ref+))))))))
  nil)

(defun cil-element-address (cpu a i)
  "address of the element whose vector is in slot A and index in slot I; 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 16) a i))
  (with-isa (cil)
    (let ((ref (reg slot a)) (index (reg slot i)))
      (declare (type (unsigned-byte 64) ref index))
      (cond ((= ref 0) (raise :null-ref) 0)
            ((>= index (mem 32 (+ ref +obj-len+))) (raise :bounds) 0)
            (t (let ((type (mem 32 (+ ref +obj-type+))))
                 (declare (type (unsigned-byte 32) type))
                 (wrap 64 (+ ref +obj-header+
                             (* (wrap 32 index) (cil-elem-bytes cpu type (cil-vector-elem cpu ref)))))))))))

(defun cil-do-ldelem (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((at (cil-element-address cpu (top-slot -2) (top-slot -1))))
        (declare (type (unsigned-byte 64) at))
        (when (/= at 0)
          (result-typed 2 (cil-type-kind cpu type) type at)))))
  nil)

(defun cil-do-stelem (cpu tok)
  "stelem, and stelem.ref with TOK 0: an object is stored where the vector's element type admits it (III.4.26, 27)"
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (let ((type (if (= tok 0) 0 (cil-resolve-token cpu (cil-mth cpu) tok))))
      (declare (type (unsigned-byte 32) type))
      (unless (raised-p)
        (let ((at (cil-element-address cpu (top-slot -3) (top-slot -2))) (v (stack-u64 -1)))
          (declare (type (unsigned-byte 64) at v))
          (when (/= at 0)
            (let* ((elem (cil-vector-elem cpu (stack-u64 -3)))
                   (k (if (= type 0) +k-ref+ (cil-type-kind cpu type))))
              (declare (type (unsigned-byte 32) elem) (type (unsigned-byte 8) k))
              (cond ((and (= k +k-ref+) (/= v 0) (/= elem 0) (= (cil-cast-p cpu v elem) 0))
                     (unless (raised-p) (raise :array-store)))
                    (t
                     (cil-coerce cpu (top-slot -1) k)
                     (cil-store-value cpu k type at (stack-u64 -1))
                     (move-sp -3)))))))))
  nil)

(defun cil-do-ldelema (cpu tok)
  "the address of an element; without readonly. the element type is exactly the token's (III.4.9)"
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((at (cil-element-address cpu (top-slot -2) (top-slot -1))))
        (declare (type (unsigned-byte 64) at))
        (when (/= at 0)
          (if (and (not (flag-p (cil-pfx cpu) +pfx-readonly+))
                   (= (cil-type-kind cpu type) +k-ref+)
                   (/= (cil-vector-elem cpu (stack-u64 -2)) type))
              (raise :array-store)
              (progn
                (move-sp -2)
                (push-typed (ptr-value at) +k-byref+)))))))
  nil)

;;; ---- values behind a pointer (III.4.13, 4, 5, 29) --------------------------------------------------

(defun cil-do-ldobj (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (if (= (stack-u64 -1) 0)
          (raise :null-ref)
          (result-typed 1 (cil-type-kind cpu type) type (stack-u64 -1)))))
  nil)

(defun cil-do-stobj (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((k (cil-type-kind cpu type)))
        (declare (type (unsigned-byte 8) k))
        (if (= (stack-u64 -2) 0)
            (raise :null-ref)
            (progn
              (cil-coerce cpu (top-slot -1) k)
              (cil-store-value cpu k type (stack-u64 -2) (stack-u64 -1))
              (move-sp -2))))))
  nil)

(defun cil-do-cpobj (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (if (or (= (stack-u64 -2) 0) (= (stack-u64 -1) 0))
          (raise :null-ref)
          (progn
            (cil-copy-block cpu (stack-u64 -2) (stack-u64 -1) (cil-type-bytes cpu type))
            (move-sp -2)))))
  nil)

(defun cil-do-initobj (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (if (= (stack-u64 -1) 0)
          (raise :null-ref)
          (progn
            (cil-fill-block cpu (stack-u64 -1) 0 (cil-type-bytes cpu type))
            (move-sp -1)))))
  nil)

(defun cil-do-sizeof (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (push-typed (cil-type-bytes cpu type) +k-i4+)))
  nil)

;;; ---- boxes and casts (III.4.1, 32, 33, 3, 6) ------------------------------------------------------
;;; A box has the type's record and its data after the header, the same as a struct on the evaluation stack; so box
;;; of a struct keeps the box that the stack has, which nothing else refers to. System.Nullable`1 is never boxed as
;;; itself: its box is that of its value, or null (I.8.2.4).

(defmacro nullable-p (type) `(flag-p (mem 32 (+ ,type +typ-flags+)) +typf-nullable+))

(defun cil-nullable-field (cpu type i)
  "field record I of the Nullable TYPE: 0 hasValue, 1 value"
  (declare (type cil cpu) (type (unsigned-byte 32) type i) (ignorable cpu))
  (with-isa (cil) (mem 32 (+ (mem 32 (+ type +typ-fields+)) (* 4 i)))))

(defun cil-box-value (cpu type n)
  "reference to a box of TYPE, a value type but not a struct, with the value of slot N; 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) type) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((ref (cil-box-data cpu type 0)) (k (cil-type-kind cpu type)))
      (declare (type (unsigned-byte 64) ref) (type (unsigned-byte 8) k))
      (when (/= ref 0)
        (cil-coerce cpu n k)
        (cil-store-value cpu k type (+ ref +obj-header+) (reg slot n)))
      ref)))

(defun cil-box-nullable (cpu type box)
  "what the box of a Nullable TYPE, the struct BOX, is: null or a box of its value; the caller looks at CIL-EXC"
  (declare (type cil cpu) (type (unsigned-byte 32) type) (type (unsigned-byte 64) box))
  (with-isa (cil)
    (let* ((has (cil-nullable-field cpu type 0)) (value (cil-nullable-field cpu type 1))
           (inner (mem 32 (+ value +fld-type+))) (from (wrap 64 (+ box (mem 32 (+ value +fld-off+))))))
      (declare (type (unsigned-byte 32) has value inner) (type (unsigned-byte 64) from))
      (if (= (mem 8 (+ box (mem 32 (+ has +fld-off+)))) 0)
          0
          (let ((ref (cil-box-data cpu inner 0)))
            (declare (type (unsigned-byte 64) ref))
            (when (/= ref 0)
              (cil-copy-block cpu (+ ref +obj-header+) from (cil-type-bytes cpu inner)))
            ref)))))

(defun cil-do-box (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((k (cil-type-kind cpu type)))
        (declare (type (unsigned-byte 8) k))
        (cond ((= k +k-ref+) nil)                      ; a reference type: nothing to do
              ((= k +k-struct+)
               (let ((ref (if (nullable-p type) (cil-box-nullable cpu type (stack-u64 -1)) (stack-u64 -1))))
                 (declare (type (unsigned-byte 64) ref))
                 (unless (raised-p)
                   (set-stack-u64 -1 ref)
                   (set-kind-at -1 +k-ref+))))
              (t
               (let ((ref (cil-box-value cpu type (top-slot -1))))
                 (declare (type (unsigned-byte 64) ref))
                 (when (/= ref 0)
                   (set-stack-u64 -1 ref)
                   (set-kind-at -1 +k-ref+))))))))
  nil)

(defun cil-box-of-p (cpu ref type)
  "is the object REF a box of TYPE? An enumeration and its underlying type are each other's (III.4.32, I.8.7)"
  (declare (type cil cpu) (type (unsigned-byte 64) ref) (type (unsigned-byte 32) type))
  (with-isa (cil)
    (let ((of (mem 32 (+ ref +obj-type+))))
      (declare (type (unsigned-byte 32) of))
      (b2i (or (= of type) (= (cil-plain-type cpu of) (cil-plain-type cpu type)))))))

(defun cil-unbox-nullable (cpu type ref)
  "a struct of the Nullable TYPE from REF, a box of its value or null; 0 after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) type) (type (unsigned-byte 64) ref))
  (with-isa (cil)
    (let* ((value (cil-nullable-field cpu type 1)) (inner (mem 32 (+ value +fld-type+))))
      (declare (type (unsigned-byte 32) value inner))
      (if (and (/= ref 0) (= (cil-box-of-p cpu ref inner) 0))
          (progn (raise :cast) 0)
          (let ((box (cil-box-data cpu type 0)))
            (declare (type (unsigned-byte 64) box))
            (when (and (/= box 0) (/= ref 0))
              (set-mem 8 (+ box (mem 32 (+ (cil-nullable-field cpu type 0) +fld-off+))) 1)
              (cil-copy-block cpu (+ box (mem 32 (+ value +fld-off+))) (+ ref +obj-header+) (cil-type-bytes cpu inner)))
            box)))))

(defun cil-do-cast (cpu tok throws)
  "castclass (THROWS 1) and isinst (0)"
  (declare (type cil cpu) (type (unsigned-byte 32) tok) (type (unsigned-byte 8) throws))
  (with-isa (cil)
    (with-token (type tok)
      (let ((ref (stack-u64 -1)))
        (declare (type (unsigned-byte 64) ref))
        ;; a Nullable stands for the type of its value (III.4.3, III.4.6)
        (when (nullable-p type) (setq type (mem 32 (+ (cil-nullable-field cpu type 1) +fld-type+))))
        (when (and (/= ref 0) (= (cil-cast-p cpu ref type) 0))
          (unless (raised-p)
            (if (= throws 1)
                (raise :cast)
                (set-stack-u64 -1 0))))
        (unless (raised-p) (set-kind-at -1 +k-ref+)))))
  nil)

(defun cil-do-unbox (cpu tok)
  "a managed pointer to the value in the box; of a Nullable, to a new one (III.4.32)"
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((ref (stack-u64 -1)))
        (declare (type (unsigned-byte 64) ref))
        (cond ((nullable-p type) (setq ref (cil-unbox-nullable cpu type ref)))
              ((= ref 0) (raise :null-ref))
              ((= (cil-box-of-p cpu ref type) 0) (raise :cast)))
        (unless (raised-p)
          (move-sp -1)
          (push-typed (ptr-value (+ ref +obj-header+)) +k-byref+)))))
  nil)

(defun cil-do-unbox-any (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((k (cil-type-kind cpu type)) (ref (stack-u64 -1)))
        (declare (type (unsigned-byte 8) k) (type (unsigned-byte 64) ref))
        (cond ((= k +k-ref+) (cil-do-cast cpu tok 1))
              ((nullable-p type)
               (let ((box (cil-unbox-nullable cpu type ref)))
                 (declare (type (unsigned-byte 64) box))
                 (when (/= box 0)
                   (move-sp -1)
                   (push-typed box +k-struct+))))
              ((= ref 0) (raise :null-ref))
              ((= (cil-box-of-p cpu ref type) 0) (raise :cast))
              (t (result-typed 1 k type (+ ref +obj-header+)))))))
  nil)

;;; ---- tokens, strings, typed references (III.4.16, 17, 19, 22, 23) -----------------------------------

(defun cil-do-ldstr (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-token (us tok)
    (let ((ref (cil-load-string cpu us)))
      (declare (type (unsigned-byte 64) ref))
      (when (/= ref 0) (with-isa (cil) (push-typed ref +k-ref+)))))
  nil)

(defun cil-do-ldtoken (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (record tok)
      (let* ((table (ldb (byte 8 24) tok))
             ;; a MemberRef is of a field or a method (II.22.25): a field's record has a token where a method's
             ;; has its +MTH-RET-KIND+, 0 or 1
             (sort (cond ((or (= table #x04) (and (= table #x0A) (> (mem 32 (+ record +fld-token+)) 1))) 4)
                         ((or (= table #x06) (= table #x0A) (= table #x2B)) 6)
                         (t 1)))
             (box (cil-load-handle cpu record sort)))
        (declare (type (unsigned-byte 32) table) (type (unsigned-byte 8) sort) (type (unsigned-byte 64) box))
        (when (/= box 0) (push-typed box +k-struct+)))))
  nil)

;;; A typed reference is a struct of two pointers, the address and the type record, in this order. Its layout is no
;;; program's business (I.8.2.1.1 gives it no fields), but the library's ToObject and the like read it.
(defun cil-do-mkrefany (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let* ((of (cil-typedref-type cpu)) (box (if (= of 0) 0 (cil-box-data cpu of 0))))
        (declare (type (unsigned-byte 32) of) (type (unsigned-byte 64) box))
        (when (/= box 0)
          (set-mem-ptr (+ box +obj-header+) (stack-u64 -1))
          (set-mem-ptr (+ box +obj-header+ (cil-ptr-bytes)) type)
          (move-sp -1)
          (push-typed box +k-struct+)))))
  nil)

(defun cil-do-refanyval (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (type tok)
      (let ((box (stack-u64 -1)))
        (declare (type (unsigned-byte 64) box))
        (if (/= (mem-ptr (+ box +obj-header+ (cil-ptr-bytes))) type)
            (raise :cast)
            (progn
              (move-sp -1)
              (push-typed (mem-ptr (+ box +obj-header+)) +k-byref+))))))
  nil)

(defun cil-do-refanytype (cpu)
  (declare (type cil cpu))
  (with-isa (cil)
    (let ((box (cil-load-handle cpu (wrap 32 (mem-ptr (+ (stack-u64 -1) +obj-header+ (cil-ptr-bytes)))) 1)))
      (declare (type (unsigned-byte 64) box))
      (when (/= box 0)
        (move-sp -1)
        (push-typed box +k-struct+))))
  nil)

;;; ---- addresses of locals and arguments, localloc (III.3.39, 44, 47) ---------------------------------

(defun cil-do-ldloca (cpu index)
  (declare (type cil cpu) (type (unsigned-byte 16) index))
  (with-isa (cil)
    (cil-slot-address cpu (wrap 16 (+ (reg lp) index)) (cil-slot-type cpu (cil-mth cpu) index)))
  nil)

(defun cil-do-ldarga (cpu index)
  (declare (type cil cpu) (type (unsigned-byte 16) index))
  (with-isa (cil)
    (cil-slot-address cpu (wrap 16 (+ (reg ap) index))
                      (cil-slot-type cpu (cil-mth cpu) (wrap 32 (+ (mem 32 (+ (cil-mth cpu) +mth-nlocals+)) index)))))
  nil)

(defun cil-do-localloc (cpu)
  "memory until the method returns (frame.lisp gives it back), 16-aligned and always zeroed. It comes from the
thread's own block, CIL-LMEM to CIL-LEND"
  (declare (type cil cpu))
  (with-isa (cil)
    (let* ((n (if (= (cil-ptr-bytes) 4) (wrap 32 (stack-u64 -1)) (stack-u64 -1)))
           (at (logandc2 (wrap 64 (+ (cil-lmem cpu) 15)) 15))
           (room (if (> (cil-lend cpu) at) (- (cil-lend cpu) at) 0)))
      (declare (type (unsigned-byte 64) n at room))
      (cond ((= (cil-lend cpu) 0) (raise :refused :address (insn-pc)))  ; the thread has no block
            ((> n room) (raise :stack-overflow))                        ; III.3.47
            (t
             (cil-fill-block cpu at 0 n)
             (setf (cil-lmem cpu) (wrap 64 (+ at n)))
             (move-sp -1)
             (push-typed (if (= n 0) 0 (int-value at)) +k-i+)))))
  nil)
