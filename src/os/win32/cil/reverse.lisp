;;;; reverse.lisp - native code calls managed code: delegates, UnmanagedCallersOnly, VTable fixups, COM methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What native code gets is the address of a thunk: one of +MC-THUNKS+ private functions of the virtual mscoree.dll
;;;; (dll/mscoree.lisp), each of which calls CIL-REVERSE-ENTER with its number. The number's row here says what stands
;;;; behind it. The arguments are read where the build's convention has them (native.lisp, MC-PLACED), by the types of
;;;; the managed signature. A row is never given back: native code may keep the address.
;;;;
;;;; An exception that leaves the managed method: a COM method returns its HRESULT; any other ends the process, as .NET
;;;; does for UnmanagedCallersOnly. .NET on Windows lets it pass through the native frames to an outer managed handler
;;;; as an SEH exception; here that is refused (README.md).

(in-package :os.win32)

(defconstant +rv-free+ 0)
(defconstant +rv-static+ 1)                       ; a static method with a signature that native code has as it is
(defconstant +rv-delegate+ 2)                     ; a delegate, whose types cross as a P/Invoke's do
(defconstant +rv-com+ 3)                          ; a method of a COM interface; the object is the first argument's
(defconstant +rv-query+ 4)                        ; IUnknown's three
(defconstant +rv-addref+ 5)
(defconstant +rv-release+ 6)
(defconstant +rv-notimpl+ 7)                      ; a slot with no method: E_NOTIMPL

(declaim (type (simple-array u32 (#.+mc-thunks+)) *mc-rv-kind* *mc-rv-mth* *mc-rv-root*) (type u32 *mc-rv-n*))
(defparameter *mc-rv-kind* (make-array +mc-thunks+ :element-type 'u32 :initial-element 0))
(defparameter *mc-rv-mth* (make-array +mc-thunks+ :element-type 'u32 :initial-element 0))   ; the method's record
(defparameter *mc-rv-root* (make-array +mc-thunks+ :element-type 'u32 :initial-element 0))  ; the delegate's root slot
(defparameter *mc-rv-n* 0)

(defmacro define-mc-thunk-address ()
  "the address of thunk J: the indexes of the private functions are the dispatch's, one by one"
  `(defun mc-thunk-address (j)
     (declare (type u32 j))
     (case j
       ,@(loop for j below +mc-thunks+
               collect `(,j (wrap 32 (mc-thunk "mscoree.dll" ,(format nil "$cil$~D" j)))))
       (t 0))))
(define-mc-thunk-address)

(defun mc-rv-new (kind mth root)
  "a thunk of KIND for the method MTH -> its address, 0 when none is left"
  (declare (type u32 kind mth root))
  (if (>= *mc-rv-n* +mc-thunks+)
      (mc-refuse "more than " (udec +mc-thunks+) " managed functions given to native code")
      (let ((j *mc-rv-n*))
        (declare (type u32 j))
        (setf (aref *mc-rv-kind* j) kind (aref *mc-rv-mth* j) mth (aref *mc-rv-root* j) root)
        (setq *mc-rv-n* (+ j 1))
        (mc-thunk-address j))))

(defun mc-rv-find (kind mth)
  "the thunk made for KIND and MTH -> its address, 0 none"
  (declare (type u32 kind mth))
  (dotimes (j *mc-rv-n*)
    (when (and (= (aref *mc-rv-kind* j) kind) (= (aref *mc-rv-mth* j) mth)) (return-from mc-rv-find (mc-thunk-address j))))
  0)

(defun mc-reverse-of (m)
  "the native code that calls the static method M -> its address, 0 after a refusal"
  (declare (type u32 m))
  (if (not (mc-flag-p (mc-w m +mth-flags+) +mthf-static+))
      (mc-refuse "native code for the instance method " (mc-name-text (mc-w m +mm-name+)))
      (let ((r (mc-rv-find +rv-static+ m)))
        (declare (type u32 r))
        (if (= r 0) (mc-rv-new +rv-static+ m 0) r))))

(defun mc-delegate-pointer (ref)
  "the native code that calls the delegate REF (II.14.6.3), made once for the object, which then stays"
  (declare (type u32 ref))
  (dotimes (j *mc-rv-n*)
    (when (and (= (aref *mc-rv-kind* j) +rv-delegate+) (= (mc-w (aref *mc-rv-root* j) 0) ref))
      (return-from mc-delegate-pointer (mc-thunk-address j))))
  (let* ((type (mc-w ref +obj-type+)) (name (literal-at (+ *mc-scratch* +mc-s-name+) "Invoke"))
         (m (mc-find-method type name 0 0 0)) (root (mc-new 16)))
    (declare (type u32 type name m root))
    (cond ((or (= m 0) (= root 0)) (mc-refuse "a delegate with no Invoke"))
          ;; [MSDOCS] "Default Marshalling for Delegates": generic types cannot be marshalled
          ((or (mc-lib-p type) (/= (mc-w type +typ-inst+) 0))
           (mc-refuse "native code for the delegate type " (mc-name-text (mc-w type +typ-name+)) ", which is generic or the library's"))
          ((= (mc-types-of m) 0) 0)
          (t (mem-write 64 root ref :le)
             (if (= (os.clr:clr-root-add root) 0)
                 (mc-refuse "no root left for a delegate")
                 (mc-rv-new +rv-delegate+ m root))))))

(defun os.clr:clr-os-native-thunk (delegate)
  (declare (type u32 delegate))
  (let ((r (mc-delegate-pointer delegate)))
    (declare (type u32 r))
    (setq *mc-bad* 0)
    r))

(defun mc-delegate-unicode (type)
  "1 when the delegate TYPE's UnmanagedFunctionPointerAttribute says CharSet.Unicode or Auto (II.23.3: after the fixed
   argument of 4 bytes the named ones: FIELD 53h, ENUM 55h, the enumeration's name, the field's name, the value)"
  (declare (type u32 type))
  (let* ((md (mc-w type +typ-module+))
         (k (mc-attribute md (cli-coded-of has-custom-attribute typedef (mc-row (mc-w type +typ-token+))) +attr-unmanaged-pointer+))
         (b (if (= k 0) 0 (cli-blob md (cli-ref md customattribute value k)))) (len (if (= b 0) 0 *cli-len*)) (r 0))
    (declare (type u32 md k b len r))
    (when (< len 20) (return-from mc-delegate-unicode 0))
    (loop for i from 8 to (- len 12)
          do (when (and (= (mem-read 8 (+ b i)) 7) (bytes= (+ b i 1) "CharSet"))
               ;; System.Runtime.InteropServices.CharSet: Ansi 2, Unicode 3, Auto 4
               (setq r (if (>= (mem-read 8 (+ b i 8)) 3) 1 0))))
    r))

;;; ---- the entry ---------------------------------------------------------------------------------------

(defun mc-stop ()
  "native code called managed code and there is nothing to return: the process ends"
  (when (= *cpu-stopped* 0)
    (say 0 "cil: native code's call of managed code cannot go on: the process ends")
    (w32-exit 1))
  nil)

(defun mc-uncaught ()
  "the exception that left the outermost managed method ends the process: its text on the standard error, its code
   EXCEPTION_COMPLUS (CoreCLR src/coreclr/inc/corexcep.h)"
  (let* ((cpu *mc-cpu*) (o (wrap 32 (isa.cil:cil-exo cpu))))
    (declare (type isa.cil:cil cpu) (type u32 o))
    (when (or (/= (isa.cil:cil-exc cpu) isa.cil:+exc-thrown+) (= o 0))
      ;; the machine stopped for another reason, which was said
      (say 0 "cil: managed code stopped: trap " (udec (isa.cil:cil-exc cpu)) " at " (hex (isa.cil:cil-xarg cpu) 8))
      (when (= *cpu-stopped* 0) (w32-exit 1))
      (return-from mc-uncaught nil))
    (setf (isa.cil:cil-exc cpu) isa.cil:+exc-none+ (isa.cil:cil-exo cpu) 0)
    (say 0 "cil: unhandled exception " (mc-name-text (mc-w (mc-w o +obj-type+) +typ-namespace+)) "."
         (mc-name-text (mc-w (mc-w o +obj-type+) +typ-name+)))
    (mc-push o +k-ref+)
    (let ((s (os.clr::to-string cpu o)) (at (+ *mc-scratch* +mc-s-text+)))
      (declare (type u32 s at))
      (when (and (/= s 0) (= (isa.cil:cil-exc cpu) isa.cil:+exc-none+))
        (let ((n (min (mc-w s +obj-len+) 8000)))
          (declare (type u32 n))
          (os.clr:clr-os-write 2 (literal-at at "Unhandled exception. ") 21)
          (os.clr:clr-os-write 2 at (wrap 32 (os.clr::utf8-encode (+ s +obj-header+) n at)))
          (mem-write 8 at 10)
          (os.clr:clr-os-write 2 at 1))))
    (setf (isa.cil:cil-exc cpu) isa.cil:+exc-none+ (isa.cil:cil-exo cpu) 0 (mc-cpu-sp) (wrap 16 (- (mc-cpu-sp) 1)))
    (w32-exit #xE0434352))
  nil)

(defun mc-hresult ()
  "the pending exception taken, its HRESULT (Exception.HResult; COR_E_EXCEPTION 80131500h where none is set)"
  (let* ((cpu *mc-cpu*) (o (wrap 32 (isa.cil:cil-exo cpu))) (r +hr-e-fail+))
    (declare (type isa.cil:cil cpu) (type u32 o r))
    (when (and (= (isa.cil:cil-exc cpu) isa.cil:+exc-thrown+) (/= o 0))
      (let ((f (os.clr:clr-find-field (mc-w o +obj-type+) (literal-at (+ *mc-scratch* +mc-s-name+) "_hresult"))))
        (declare (type u32 f))
        (setq r (if (= f 0) 0 (mc-w o (mc-w f +fld-off+))))
        (when (= r 0) (setq r #x80131500))))
    (setf (isa.cil:cil-exc cpu) isa.cil:+exc-none+ (isa.cil:cil-exo cpu) 0)
    r))

(declaim (type u32 *mc-in*) (type u64 *mc-in-sp*))
(defparameter *mc-in* 0)                          ; the next argument word to read
(defparameter *mc-in-sp* 0)                       ; the stack pointer at the entry

(defun mc-word-in (class)
  (declare (type u32 class))
  (let ((v (mc-placed *mc-in-sp* *mc-in* class)))
    (declare (type u64 v))
    (setq *mc-in* (+ *mc-in* 1))
    v))

(defun mc-arg-in (type nt unicode raw)
  "push the next argument, of TYPE, as managed code has it -> 1, or 0 after a refusal"
  (declare (type u32 type nt unicode raw))
  (let* ((way (mc-way type nt unicode raw)) (k (isa.cil:cil-type-kind *mc-cpu* type)) (at (+ *mc-scratch* +mc-s-value+))
         (bytes (isa.cil:cil-type-bytes *mc-cpu* type)) (v 0))
    (declare (type u32 way at bytes) (type (unsigned-byte 8) k) (type u64 v))
    (cond
      ((and (= way +way-struct+) (/= (mc-struct-words bytes) 1))
       ;; the caller's copy: behind an address, or on the stack where its words are
       (let ((from (if (= (mc-struct-words bytes) 0) (mc-word-in 0) (+ *mc-in-sp* (* (mc-word-bytes) (+ 1 *mc-in*))))))
         (declare (type u64 from))
         (when (= (mc-struct-words bytes) 2) (setq *mc-in* (+ *mc-in* (floor (+ bytes 3) 4))))
         (setq v (isa.cil:cil-load-value *mc-cpu* k type from))))
      ((or (= way +way-plain+) (= way +way-struct+))
       (mem-write 64 at (mc-word-in (mc-float-class type)) :le)
       (when (and (= (mc-word-bytes) 4) (> bytes 4)) (mem-write 32 (+ at 4) (wrap 32 (mc-word-in 0)) :le))
       (setq v (isa.cil:cil-load-value *mc-cpu* k type at)))
      ((= way +way-bool+) (setq v (if (= (wrap 32 (mc-word-in 0)) 0) 0 1)))
      ((= way +way-variant-bool+) (setq v (if (= (wrap 16 (mc-word-in 0)) 0) 0 1)))
      ((= way +way-char+) (setq v (logand (mc-word-in 0) #xFF)))
      ((or (= way +way-ansi+) (= way +way-wide+) (= way +way-bstr+))
       (setq v (mc-string-in (mc-word-in 0) way (if (= nt +nt-utf8+) 1 0))))
      ((= way +way-com+) (setq v (mc-com-object (mc-word-in 0) type 0)))
      (t (mc-refuse "an argument of the type " (mc-name-text (mc-w type +typ-name+)) " from native code")))
    (if (or (/= *mc-bad* 0) (mc-pending-p))
        0
        (progn (mc-push v (isa.cil:cil-stack-kind k)) 1))))

(defun mc-result-out (type nt unicode raw to)
  "the result on the evaluation stack, of TYPE, written at TO as native code has it -> 1, or 0"
  (declare (type u32 type nt unicode raw) (type u64 to))
  (let* ((way (mc-way type nt unicode raw)) (v (mc-slot (- (mc-cpu-sp) 1))) (k (isa.cil:cil-type-kind *mc-cpu* type)) (p 0))
    (declare (type u32 way) (type u64 v p) (type (unsigned-byte 8) k))
    (cond
      ((or (= way +way-plain+) (= way +way-struct+)) (isa.cil:cil-store-value *mc-cpu* k type to v) (return-from mc-result-out 1))
      ((= way +way-bool+) (setq p (if (= (logand v #xFF) 0) 0 1)))
      ((= way +way-variant-bool+)
       (mem-write 16 to (if (= (logand v #xFF) 0) 0 #xFFFF) :le)
       (return-from mc-result-out 1))
      ((= way +way-com+)
       (setq p (mc-com-pointer (wrap 32 v) type))
       (when (and (/= p 0) (= *mc-bad* 0) (not (mc-pending-p))) (mc-com-addref p)))
      ((= way +way-delegate+) (setq p (if (= (wrap 32 v) 0) 0 (mc-delegate-pointer (wrap 32 v)))))
      (t (mc-refuse "a result of the type " (mc-name-text (mc-w type +typ-name+)) " to native code")))
    (when (or (/= *mc-bad* 0) (mc-pending-p)) (return-from mc-result-out 0))
    (if (= way +way-bool+) (mem-write 32 to p :le) (nt-set-ptr to p))
    1))

(defun mc-reverse-call (kind m root)
  "the method M runs on the arguments of the native call that *MC-IN-SP* tells of -> 1 with the result set, or 0"
  (declare (type u32 kind m root))
  (let* ((cpu *mc-cpu*) (base (mc-cpu-sp)) (n (mc-w m +mth-nargs+)) (raw (if (= kind +rv-static+) 1 0))
         (com (cond ((/= kind +rv-com+) 0)
                    ((= (logand (cli-ref (mc-w m +mth-module+) methoddef implflags (mc-row (mc-w m +mth-token+))) +mi-preservesig+) 0) 2)
                    (t 1)))
         (first (if (= kind +rv-static+) 0 1)) (rsp (cpu-sp)) (rtype 0) (rnt 0) (rway 0) (hidden 0) (buf 0) (r 1) (run m)
         (unicode (cond ((= kind +rv-com+) 1) ((= kind +rv-delegate+) (mc-delegate-unicode (mc-w m +mth-owner+))) (t 0)))
         (auto *mc-auto-n*))
    (declare (type isa.cil:cil cpu) (type u32 base n raw com first rtype rnt rway r run unicode auto) (type u64 rsp hidden buf))
    (when (or (= (mc-prepare m) 0) (= (mc-types-of m) 0) (= (mc-settle-all) 0)) (return-from mc-reverse-call 0))
    (setq rtype (mc-mth-type m n))
    (cond ((= kind +rv-delegate+) (mc-push (mc-w root 0) +k-ref+))
          ((= kind +rv-com+) (mc-push (mc-ccw-object (mc-word-in 0)) +k-ref+)))
    (when (/= rtype 0)
      (mc-param m 0 rtype com)
      (setq rnt *mc-nt* rway (mc-way rtype rnt unicode raw))
      (let ((bytes (isa.cil:cil-type-bytes cpu rtype)))
        (declare (type u32 bytes))
        (when (and (= rway +way-struct+) (/= com 2)
                   (or (= com 1) (not (or (= bytes 1) (= bytes 2) (= bytes 4) (= bytes 8)))))
          (setq hidden (mc-word-in 0)))))
    (loop for i from first below n
          do (when (= r 1)
               (let ((type (mc-mth-type m i)))
                 (declare (type u32 type))
                 (mc-param m (- (+ i 1) first) type com)
                 (setq r (mc-arg-in type *mc-nt* unicode raw)))))
    (when (and (= r 1) (= com 2) (/= rtype 0)) (setq hidden (mc-word-in 0)))
    (when (and (= r 1) (= kind +rv-com+))
      (setq run (isa.cil:cil-find-virtual cpu (mc-slot base) m))
      (when (or (= run 0) (mc-pending-p)) (setq r 0)))
    (when (= r 1) (setq r (isa.cil:cil-invoke cpu run)))
    (when (and (= r 1) (/= rtype 0))
      (cond ((/= hidden 0) (setq r (mc-result-out rtype rnt unicode raw hidden)))
            ((= com 2) nil)                          ; the caller wants no result
            (t (setq buf (mc-stack-room 16) r (mc-result-out rtype rnt unicode raw buf))))
      (when (and (= r 1) (/= com 2))
        (setq r (mc-set-result (if (/= hidden 0) hidden (mem-read 64 buf :le)) (if (/= hidden 0) 0 (mc-float-class rtype))))))
    (setf (isa.cil:cil-sp cpu) base)
    (cpu-set-sp rsp)
    (mc-auto-drop auto)
    (when (= com 2)
      (cond ((= r 1) (cpu-set-ret 0))
            ((and (= *mc-bad* 0) (= (isa.cil:cil-exc cpu) isa.cil:+exc-thrown+)) (cpu-set-ret (mc-hresult)) (setq r 1))))
    r))

(defmacro mc-leave (words)
  "return to the native caller. On IA-32 the callee takes its WORDS arguments off the stack (stdcall, the default of a
   delegate, of UnmanagedCallersOnly and of COM), which a private function's own form cannot say"
  (if (eq (mc-abi-shape) :stack)
      `(progn (cpu-set-pc (mem-read 32 *mc-in-sp* :le))
              (cpu-set-sp (+ *mc-in-sp* 4 (* 4 ,words)))
              (setq *cpu-rip-set* 1)
              nil)
      `(progn ,words nil)))

(defun cil-reverse-enter (j)
  "the thunk J was called"
  (declare (type u32 j))
  (let ((kind (if (< j *mc-rv-n*) (aref *mc-rv-kind* j) +rv-free+)) (sp (cpu-sp)) (in *mc-in*) (in-sp *mc-in-sp*) (r 1))
    (declare (type u32 kind in r) (type u64 sp in-sp))
    (setq *mc-bad* 0 *mc-in* 0 *mc-in-sp* sp)
    (cond
      ((= kind +rv-free+) (setq r 0))
      ((= (mc-enter) 0) (setq r 0))
      ((= kind +rv-query+)
       (let* ((this (mc-word-in 0)) (iid (mc-word-in 0)) (out (mc-word-in 0)))
         (declare (type u64 this iid out))
         (cpu-set-ret (mc-ccw-query this iid out))))
      ((= kind +rv-addref+) (cpu-set-ret (mc-ccw-addref (wrap 32 (mc-word-in 0)))))
      ((= kind +rv-release+) (cpu-set-ret (mc-ccw-release (wrap 32 (mc-word-in 0)))))
      ;; what it would take off an IA-32 stack is not known
      ((= kind +rv-notimpl+) (if (= (mc-word-bytes) 4) (setq r 0) (cpu-set-ret +hr-e-notimpl+)))
      (t (setq r (mc-reverse-call kind (aref *mc-rv-mth* j) (aref *mc-rv-root* j)))))
    (cond ((/= *cpu-stopped* 0) nil)
          ((= r 1) (mc-leave *mc-in*))
          ((mc-pending-p) (mc-uncaught))
          (t (mc-stop)))
    (setq *mc-in* in *mc-in-sp* in-sp))
  nil)

;;; ---- VTable fixups (II.25.3.3.3) -----------------------------------------------------------------------

(defun mc-fixups (md)
  "the slots of the image's VTable fixups, each of which holds a method's token, get the code to call -> 1, or 0"
  (declare (type u32 md))
  (when (= (mc-w md +md-fixed+) 1) (return-from mc-fixups 1))
  (mc-set md +md-fixed+ 1)
  (let* ((cor (cli-word md +cli-ix-cor+)) (rva (guest-ref cor20 vtfixups-rva cor)) (size (guest-ref cor20 vtfixups-size cor))
         (n (floor size (guest-sizeof vtfixup))) (at (if (= n 0) 0 (cli-rva md rva size))))
    (declare (type u32 cor rva size n at))
    (when (= n 0) (return-from mc-fixups 1))
    (when (= at 0) (return-from mc-fixups (mc-refuse "VTable fixups outside the image")))
    (dotimes (i n)
      (let* ((e (+ at (* i (guest-sizeof vtfixup)))) (count (guest-ref vtfixup count e)) (type (guest-ref vtfixup type e))
             (w (if (mc-flag-p type +vtf-64bit+) 8 4)) (slots (cli-rva md (guest-ref vtfixup rva e) (* w count))))
        (declare (type u32 e count type w slots))
        (when (or (= slots 0) (/= w (mc-word-bytes)))
          (return-from mc-fixups (mc-refuse "a VTable fixup of " (udec w) "-byte slots")))
        (when (mc-flag-p type +vtf-most-derived+) (return-from mc-fixups (mc-refuse "a VTable fixup that calls the most derived method")))
        (dotimes (k count)
          (let* ((slot (+ slots (* w k))) (m (mc-method-token md (mem-read 32 slot :le) 0 0)) (code 0))
            (declare (type u32 slot m code))
            (when (or (= m 0) (= (mc-settle-all) 0)) (return-from mc-fixups 0))
            ;; with no FROM_UNMANAGED only managed code calls through the slot: what ldftn gives
            (setq code (if (mc-flag-p type +vtf-from-unmanaged+) (mc-reverse-of m) m))
            (when (= code 0) (return-from mc-fixups 0))
            (if (= w 8) (mem-write 64 slot code :le) (mem-write 32 slot code :le))))))
    1))
