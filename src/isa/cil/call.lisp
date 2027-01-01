;;;; call.lisp - .NET CIL calls: direct, virtual, constrained, through a pointer, tail calls, and constructors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defun cil-note-result (cpu mth)
  "the slot that a hook pushed as the result of MTH holds a value of the method's result type: it gets that kind"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let ((k (cil-result-kind cpu mth)) (n (top-slot -1)))
      (declare (type (unsigned-byte 8) k) (type (unsigned-byte 16) n))
      (when (/= k +p-none+)
        (set-reg kind n (cil-stack-kind k))    ; its own format already: a float32 is no float64 to convert
        (cil-coerce cpu n k))))
  nil)

(defun cil-call-as (cpu mth how)
  "run MTH on the arguments on the stack: enter its frame (HOW), or let the area that has its body run it"
  (declare (type cil cpu) (type (unsigned-byte 32) mth) (type (unsigned-byte 8) how))
  (with-isa (cil)
    (let ((flags (mem 32 (+ mth +mth-flags+))) (d (cil-depth cpu)))
      (declare (type (unsigned-byte 32) flags) (type (unsigned-byte 16) d))
      (cond ((flag-p flags (logior +mthf-internal+ +mthf-pinvoke+))
             (cil-coerce-args cpu mth)
             (if (flag-p flags +mthf-internal+) (cil-internal-call cpu mth) (cil-native-call cpu mth))
             ;; unless the hook entered a managed frame, whose ret does this
             (when (and (not (raised-p)) (= (cil-depth cpu) d))
               (if (= (mem 32 (+ mth +mth-ret-kind+)) +ret-val+)
                   (cil-note-result cpu mth)
                   (cil-settle-new cpu))))
            ((flag-p flags +mthf-no-body+) (raise :unresolved :address mth))
            (t (cil-enter-as cpu mth how)))))
  nil)

(defun cil-enter (cpu mth)
  "enter MTH as the instruction call does, its arguments on the evaluation stack. For a method whose body is an
internal or a native call, that call is made"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (cil-call-as cpu mth +how-call+)
  nil)

(defun cil-invoke (cpu mth)
  "call MTH, its arguments on the evaluation stack, and run until it returns -> 1, with its result, if it has one,
on the evaluation stack; 0 when an exception left it, which is pending (+EXC-THROWN+, the object in CIL-EXO), or the
machine stopped"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (let ((d (cil-depth cpu)) (pc (cil-pc cpu)) (npc (cil-npc cpu)) (pfx (cil-pfx cpu)) (ctype (cil-ctype cpu)))
    (declare (type (unsigned-byte 16) d) (type (unsigned-byte 32) pc npc ctype) (type (unsigned-byte 8) pfx))
    (setf (cil-pfx cpu) 0
          (cil-ctype cpu) 0)
    (cil-call-as cpu mth +how-invoke+)
    (when (and (= (cil-exc cpu) 0) (/= (cil-depth cpu) d))
      (setf (cil-pc cpu) (cil-npc cpu))
      (cil-run-until cpu d))
    (setf (cil-pc cpu) pc
          (cil-npc cpu) npc
          (cil-pfx cpu) pfx
          (cil-ctype cpu) ctype)
    (b2i (and (= (cil-exc cpu) 0) (= (cil-halt cpu) +halt-run+) (= (cil-depth cpu) d)))))

;;; ---- tail calls (III.2.4) and jmp (III.3.37) ------------------------------------------------------------

(defun cil-replace-frame (cpu nargs)
  "the current frame ends, and the NARGS slots on top of its stack take the place of its arguments"
  (declare (type cil cpu) (type (unsigned-byte 32) nargs))
  (with-isa (cil)
    (let ((from (wrap 16 (- (reg sp) nargs))) (to (reg ap)) (i 0))
      (declare (type (unsigned-byte 16) from to) (type (unsigned-byte 32) i))
      (cil-unlink-frame cpu)
      (loop
        (when (>= i nargs) (return))
        (push-typed (reg slot (wrap 16 (+ from i))) (slot-kind (wrap 16 (+ from i))))
        (setq i (+ i 1)))
      ;; the slots moved down to where the frame began
      (unless (= (wrap 16 (- (reg sp) nargs)) to) (raise :illegal))))
  nil)

(defun cil-tail-p (cpu mth)
  "1 when the current frame can end before the call of MTH that tail. marks: it was entered by a call, no lock is its
own, and nothing but the arguments is on its stack. Else the call is a plain one, as III.2.4 allows"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (b2i (and (flag-p (cil-pfx cpu) +pfx-tail+)
              (/= (cil-depth cpu) 0)
              (= (frame-word (reg fp) +frame-how+) +how-call+)
              (not (flag-p (mem 32 (+ (cil-mth cpu) +mth-flags+)) +mthf-synchronized+))
              (not (flag-p (mem 32 (+ mth +mth-flags+)) (logior +mthf-internal+ +mthf-pinvoke+ +mthf-no-body+)))
              ;; its localloc memory may be what an argument points to (III.2.4)
              (= (frame-word (reg fp) +frame-lmem+) (cil-lmem cpu))
              (= (wrap 16 (- (reg sp) (mem 32 (+ mth +mth-nargs+)))) (cil-eval-base cpu))))))

(defun cil-call-here (cpu mth)
  "the call of MTH by the instruction at PC, with its tail. prefix"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (when (and (= (cil-tail-p cpu mth) 1) (= (cil-room-p cpu mth) 1))
      (cil-replace-frame cpu (mem 32 (+ mth +mth-nargs+)))))
  (when (= (cil-exc cpu) 0) (cil-call-as cpu mth +how-call+))
  nil)

(defun cil-do-jmp (cpu tok)
  "the current arguments, as they are now, go to a method of the same signature in the place of this one"
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (m tok)
      (let* ((nargs (mem 32 (+ m +mth-nargs+))) (i 0) (here (cil-mth cpu)))
        (declare (type (unsigned-byte 32) nargs i here))
        (if (or (/= nargs (mem 32 (+ here +mth-nargs+))) (/= (reg sp) (cil-eval-base cpu)))
            (raise :illegal)
            (progn
              (loop
                (when (or (>= i nargs) (raised-p)) (return))
                (let* ((n (wrap 16 (+ (reg ap) i))) (p (cil-read-slot cpu n)))
                  (declare (type (unsigned-byte 16) n p))
                  (unless (flag-p p +p-done+) (push-typed (reg slot n) (wrap 8 p))))
                (setq i (+ i 1)))
              (unless (raised-p)
                (if (and (/= (cil-depth cpu) 0)
                         (= (frame-word (reg fp) +frame-how+) +how-call+)
                         (not (flag-p (mem 32 (+ here +mth-flags+)) +mthf-synchronized+)))
                    (progn
                      (cil-replace-frame cpu nargs)
                      (unless (raised-p) (cil-call-as cpu m +how-call+)))
                    ;; the frame that the machine or CIL-INVOKE made ends with its own ret: refused
                    (raise :refused :address m))))))))
  nil)

;;; ---- call and callvirt (III.3.19, III.4.2) ----------------------------------------------------------------

(defun cil-static-ready-p (cpu mth)
  "1 when a static method MTH may run: its type's constructor has (II.10.5.3.1)"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let ((owner (mem 32 (+ mth +mth-owner+))))
      (declare (type (unsigned-byte 32) owner))
      (if (and (/= owner 0) (flag-p (mem 32 (+ mth +mth-flags+)) +mthf-static+))
          (cil-run-cctor cpu owner)
          1))))

(defun cil-do-call (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (m tok)
      (cond ((/= (cil-ctype cpu) 0) (raise :refused :address m))   ; a static virtual method of an interface (.NET 7)
            ((= (cil-static-ready-p cpu m) 1) (cil-call-here cpu m)))))
  nil)

(defun cil-do-constrained (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-token (type tok)
    (setf (cil-ctype cpu) type
          (cil-pfx cpu) (logior (cil-pfx cpu) +pfx-constrained+)))
  nil)

(defmacro value-owner-p (mth) "is MTH a method of a value type?"
  `(let ((owner (mem 32 (+ ,mth +mth-owner+))))
     (and (/= owner 0) (flag-p (mem 32 (+ owner +typ-flags+)) +typf-value+))))

(defun cil-virtual-target (cpu mth n)
  "the method that a virtual call of MTH runs on the object in slot N, 0 after a raise. A method of a value type
takes the address of the data, not the box (II.13.3), and the slot then has that"
  (declare (type cil cpu) (type (unsigned-byte 32) mth) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((ref (reg slot n)))
      (declare (type (unsigned-byte 64) ref))
      (if (= ref 0)
          (progn (raise :null-ref) 0)
          (let ((m (if (flag-p (mem 32 (+ mth +mth-flags+)) +mthf-virtual+) (cil-find-virtual cpu ref mth) mth)))
            (declare (type (unsigned-byte 32) m))
            (when (and (/= m 0) (= (slot-kind n) +k-ref+) (value-owner-p m))
              (set-reg slot n (ptr-value (+ ref +obj-header+)))
              (set-reg kind n +k-byref+))
            m)))))

(defun cil-constrained-target (cpu mth n type)
  "the same with constrained. TYPE, the slot N then a pointer to a TYPE (III.2.1)"
  (declare (type cil cpu) (type (unsigned-byte 32) mth type) (type (unsigned-byte 16) n))
  (with-isa (cil)
    (let ((at (reg slot n)) (k (cil-type-kind cpu type)))
      (declare (type (unsigned-byte 64) at) (type (unsigned-byte 8) k))
      (cond ((= at 0) (raise :null-ref) 0)
            ((= k +k-ref+)
             (set-reg slot n (mem-ptr at))
             (set-reg kind n +k-ref+)
             (cil-virtual-target cpu mth n))
            (t
             ;; a box of the value finds the method. Where TYPE has it itself, it runs on the value in place; where
             ;; it is inherited from Object, ValueType or Enum, on the box
             (let ((box (cil-box-data cpu type 0)) (m 0))
               (declare (type (unsigned-byte 64) box) (type (unsigned-byte 32) m))
               (when (= box 0) (return-from cil-constrained-target 0))
               (cil-copy-block cpu (+ box +obj-header+) at (cil-type-bytes cpu type))
               (push-typed box +k-ref+)
               (setq m (cil-find-virtual cpu box mth))
               (move-sp -1)
               (when (and (/= m 0) (not (value-owner-p m)))
                 (if (nullable-p type)
                     (progn (raise :refused :address mth) (setq m 0))   ; its box is its value's: III.4.1, III.2.1
                     (progn (set-reg slot n box)
                            (set-reg kind n +k-ref+))))
               m))))))

(defun cil-do-callvirt (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (mth tok)
      (let* ((n (wrap 16 (- (reg sp) (mem 32 (+ mth +mth-nargs+))))) (type (cil-ctype cpu))
             (m (if (= type 0) (cil-virtual-target cpu mth n) (cil-constrained-target cpu mth n type))))
        (declare (type (unsigned-byte 16) n) (type (unsigned-byte 32) type m))
        (when (/= m 0) (cil-call-here cpu m)))))
  nil)

;;; ---- method pointers (III.4.18, III.3.41, III.3.20) ---------------------------------------------------------
;;; A managed method's pointer is its record. A method that only native code calls ([UnmanagedCallersOnly]) gives the
;;; native code that enters it, +MTH-NATIVE+.

(defun cil-do-ldftn (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (m tok)
      (cond ((/= (cil-ctype cpu) 0) (raise :refused :address m))
            ((flag-p (mem 32 (+ m +mth-flags+)) +mthf-unmanaged+)
             (if (= (mem 32 (+ m +mth-native+)) 0)
                 (raise :unresolved :address m)
                 (push-typed (int-value (mem 32 (+ m +mth-native+))) +k-i+)))
            (t (push-typed (int-value m) +k-i+)))))
  nil)

(defun cil-do-ldvirtftn (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (mth tok)
      (let* ((ref (stack-u64 -1))
             (m (cond ((= ref 0) (raise :null-ref) 0)
                      ((flag-p (mem 32 (+ mth +mth-flags+)) +mthf-virtual+) (cil-find-virtual cpu ref mth))
                      (t mth))))
        (declare (type (unsigned-byte 64) ref) (type (unsigned-byte 32) m))
        (when (/= m 0)
          (move-sp -1)
          (push-typed (int-value m) +k-i+)))))
  nil)

(defun cil-do-calli (cpu tok)
  "the signature's first byte says how (II.23.2.1, II.23.2.3): 0 a managed method, 1 to 4 and 9 (unmanaged, its
convention in the signature's modifiers) native code, 5 a managed vararg call"
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (sig tok)
      (let ((how (logand (mem 8 sig) #x0F)) (fn (stack-u64 -1)))
        (declare (type (unsigned-byte 8) how) (type (unsigned-byte 64) fn))
        (cond ((= fn 0) (raise :null-ref))
              ((= how 0)
               (move-sp -1)
               (cil-call-here cpu (wrap 32 fn)))
              ((or (<= how 4) (= how 9))
               (move-sp -1)
               (cil-native-calli cpu (cil-mth cpu) sig fn))
              (t (raise :refused :address sig))))))
  nil)

;;; ---- newobj (III.4.21) ---------------------------------------------------------------------------------------

(defun cil-open-slots (cpu n count)
  "make COUNT slots below the N slots on top of the stack"
  (declare (type cil cpu) (type (unsigned-byte 32) n count))
  (with-isa (cil)
    (let ((i 1))
      (declare (type (unsigned-byte 32) i))
      (loop
        (when (> i n) (return))
        (let* ((from (wrap 16 (- (reg sp) i))) (to (wrap 16 (+ from count))))
          (declare (type (unsigned-byte 16) from to))
          (set-reg slot to (reg slot from))
          (set-reg kind to (reg kind from)))
        (setq i (+ i 1)))
      (move-sp count)))
  nil)

(defun cil-do-newobj (cpu tok)
  (declare (type cil cpu) (type (unsigned-byte 32) tok))
  (with-isa (cil)
    (with-token (m tok)
      (let* ((owner (mem 32 (+ m +mth-owner+))) (nargs (mem 32 (+ m +mth-nargs+))) (n (if (= nargs 0) 0 (- nargs 1))))
        (declare (type (unsigned-byte 32) owner nargs n))
        (cond ((= owner 0)
               ;; no method but a type's record: an object without a constructor (the default CIL-RESOLVE-TOKEN)
               (let ((ref (cil-alloc-object cpu m (mem 32 (+ m +typ-size+)) 0)))
                 (declare (type (unsigned-byte 64) ref))
                 (when (/= ref 0) (push-typed ref +k-ref+))))
              ((= (cil-run-cctor cpu owner) 0) nil)
              ((or (= (mem 32 (+ owner +typ-kind+)) +et-string+) (flag-p (mem 32 (+ owner +typ-flags+)) +typf-array+))
               ;; an object whose size its constructor's arguments say: the constructor makes it, and gives it as its
               ;; result, its receiver null
               (if (not (flag-p (mem 32 (+ m +mth-flags+)) +mthf-internal+))
                   (raise :refused :address m)
                   (let ((at (wrap 16 (- (reg sp) n))))
                     (declare (type (unsigned-byte 16) at))
                     (cil-open-slots cpu n 1)
                     (set-reg slot at 0)
                     (set-reg kind at +k-ref+)
                     (cil-internal-call cpu m)
                     (unless (raised-p) (set-kind-at -1 +k-ref+)))))
              (t
               (let* ((k (cil-type-kind cpu owner)) (at (wrap 16 (- (reg sp) n)))
                      (ref (if (or (= k +k-ref+) (= k +k-struct+))
                               (cil-box-data cpu owner 0)
                               (cil-new-vector cpu owner 1))))
                 (declare (type (unsigned-byte 8) k) (type (unsigned-byte 16) at) (type (unsigned-byte 64) ref))
                 (when (/= ref 0)
                   ;; under the constructor's arguments the new object stays, for the result. The receiver of a value
                   ;; type's constructor is the address of its data
                   (cil-open-slots cpu n 2)
                   (set-reg slot at ref)
                   (set-reg kind at (cond ((or (= k +k-ref+) (= k +k-struct+)) k) (t +k-home+)))
                   (let ((this (wrap 16 (+ at 1))))
                     (declare (type (unsigned-byte 16) this))
                     (set-reg slot this (if (= k +k-ref+) ref (ptr-value (+ ref +obj-header+))))
                     (set-reg kind this (if (= k +k-ref+) +k-ref+ +k-byref+)))
                   (cil-call-as cpu m +how-call+))))))))
  nil)
