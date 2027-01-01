;;;; native.lisp - managed code calls native code: P/Invoke, unmanaged calli, and what an argument becomes on the way.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One path for every call. The types of the arguments and of the result say how each crosses (MC-WAY, II.15.5.4 and
;;;; the table of II.23.4); the crossed words are put where the build's calling convention says (MC-GUEST-RUN, made from
;;;; the facts of src/core/abi.lisp); the native code, virtual or the guest's own, runs until it returns. What a type
;;;; needs that is not here is refused by name when it is asked for.
;;;;
;;;; The words, the strings' copies and the cells of out parameters live on the thread's own stack, below its pointer,
;;;; which MC-CALL moves and gives back: a call that calls managed code, which calls again, nests.

(in-package :os.win32)

;; II.23.4, NativeType; 19h to 1Ch and 30h from CoreCLR's corhdr.h, CorNativeType (facts)
(defconstant +nt-boolean+ 2)
(defconstant +nt-i1+ 3)
(defconstant +nt-u1+ 4)
(defconstant +nt-u2+ 6)
(defconstant +nt-bstr+ #x13)
(defconstant +nt-lpstr+ #x14)
(defconstant +nt-lpwstr+ #x15)
(defconstant +nt-lptstr+ #x16)
(defconstant +nt-iunknown+ #x19)
(defconstant +nt-intf+ #x1C)
(defconstant +nt-safearray+ #x1D)
(defconstant +nt-variantbool+ #x25)
(defconstant +nt-lpstruct+ #x2B)
(defconstant +nt-utf8+ #x30)

;; II.23.1.8, PInvokeAttributes
(defconstant +pi-nomangle+ 1)
(defconstant +pi-charset+ 6)
(defconstant +pi-unicode+ 4)
(defconstant +pi-lasterror+ #x40)
(defconstant +pi-convention+ #x700)
(defconstant +pi-thiscall+ #x400)
(defconstant +pi-fastcall+ #x500)
;; II.23.1.13, ParamAttributes
(defconstant +pa-in+ 1)
(defconstant +pa-out+ 2)

;; how a value crosses
(defconstant +way-none+ 0)                        ; refused
(defconstant +way-plain+ 1)                       ; its own bits
(defconstant +way-bool+ 2)                        ; a BOOL of 32 bits
(defconstant +way-variant-bool+ 3)                ; 16 bits, true all ones
(defconstant +way-struct+ 4)
(defconstant +way-ansi+ 5)                        ; a copy of a string, 8-bit characters
(defconstant +way-wide+ 6)                        ; a copy of a string, UTF-16
(defconstant +way-bstr+ 7)                        ; the same with its length in the word before it
(defconstant +way-data+ 8)                        ; the address of an object's data
(defconstant +way-delegate+ 9)                    ; native code that calls it (reverse.lisp)
(defconstant +way-com+ 10)                        ; an interface pointer (com.lisp)
(defconstant +way-ref-com+ 11)                    ; the address of an interface pointer
(defconstant +way-ref-bool+ 12)                   ; the address of a BOOL
(defconstant +way-char+ 13)                       ; an 8-bit character

;; +MM-STATE+ of the methods that com.lisp makes
(defconstant +mm-com-slot+ 2)                     ; a method of an interface pointer
(defconstant +mm-com-end+ 3)                      ; the finalizer of an object that wraps one

;;; ---- the convention (src/core/abi.lisp) -------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mc-abi-shape ()
    "how the build's convention places words: :positional, argument N in the Nth register of its class or the Nth stack
     slot; :stack, all on the stack; :other, a shape that this file does not know"
    (cond ((eq (core::abi *x64-abi* :arg-slots) :positional) :positional)
          ((and (null (core::abi-args *x64-abi* :int)) (eq (core::abi *x64-abi* :link) :stack)) :stack)
          (t :other)))
  (defun mc-abi-word () (floor (core::abi *x64-abi* :word-bits) 8))
  (defun mc-abi-floats ()
    "the numbers of the registers of the floating-point arguments (XMM0 is 0)"
    (mapcar (lambda (r) (parse-integer r :start 3)) (core::abi-args *x64-abi* :float))))

(defmacro mc-word-bytes () (mc-abi-word))
(defmacro mc-align-sp (sp) `(logand ,sp (lognot ,(- (core::abi *x64-abi* :align) 1))))

;; an entry of the list of words: the word, then its class: 0 an integer or an address, 1 a float, 2 a double
(defconstant +na-bytes+ 16)
(defconstant +na-max+ 64)

(defmacro define-mc-place ()
  (case (mc-abi-shape)
    (:positional
     (let ((ints (core::abi-arg-numbers *x64-abi* :int)) (floats (mc-abi-floats)) (w (mc-abi-word)))
       `(progn
          (defun mc-place (area n)
            "the N words at AREA where the convention has the arguments of a call; the stack pointer at the first slot"
            (declare (type u64 area) (type u32 n))
            (cpu-set-sp (mc-align-sp (wrap 64 (- (cpu-sp) (* ,w (max n ,(length ints)))))))
            (dotimes (i n) (mem-write 64 (+ (cpu-sp) (* ,w i)) (mem-read 64 (+ area (* +na-bytes+ i)) :le) :le))
            ,@(loop for r in ints for f in floats for i from 0
                    collect `(when (> n ,i)
                               (let ((v (mem-read 64 (+ area ,(* 16 i)) :le)))
                                 (declare (type u64 v))
                                 ;; an integer register has a copy of a float for a callee with no prototype
                                 (cpu-set-reg ,r v)
                                 (when (/= (mem-read 64 (+ area ,(+ 8 (* 16 i))) :le) 0) (setf (xmm ,f) v)))))
            1)
          (defun mc-placed (sp i float)
            "the word of argument I of the function that was just entered with the stack pointer SP; FLOAT: of its class"
            (declare (type u64 sp) (type u32 i float))
            (cond ,@(loop for r in ints for f in floats for i from 0
                          collect `((= i ,i) (if (= float 0) (cpu-reg ,r) (wrap 64 (xmm ,f)))))
                  (t (mem-read 64 (+ sp ,w (* ,w i)) :le)))))))
    (:stack
     (let ((w (mc-abi-word)))
       `(progn
          (defun mc-place (area n)
            (declare (type u64 area) (type u32 n))
            (cpu-set-sp (mc-align-sp (wrap 64 (- (cpu-sp) (* ,w n)))))
            (dotimes (i n) (mem-write ,(* 8 w) (+ (cpu-sp) (* ,w i)) (mem-read ,(* 8 w) (+ area (* +na-bytes+ i)) :le) :le))
            1)
          (defun mc-placed (sp i float)
            (declare (type u64 sp) (type u32 i float) (ignore float))
            (mem-read ,(* 8 w) (+ sp ,w (* ,w i)) :le)))))
    (t
     `(progn
        (defun mc-place (area n)
          (declare (type u64 area) (type u32 n) (ignore area n))
          (mc-refuse ,(format nil "a call between managed and native code in the convention ~(~A~)" *x64-abi*)))
        (defun mc-placed (sp i float)
          (declare (type u64 sp) (type u32 i float) (ignore sp i float))
          0)))))
(define-mc-place)

(defmacro mc-struct-words (bytes)
  "a struct argument of BYTES: 1, its bytes in one word; 0, the address of a copy; 2, its words on the stack itself"
  (if (eq (mc-abi-shape) :stack)
      `(progn ,bytes 2)
      ;; [MSX64ABI] "Parameter passing": structs of 8, 16, 32 or 64 bits as integers of that size, others by address
      `(let ((b ,bytes)) (declare (type u32 b)) (if (or (= b 1) (= b 2) (= b 4) (= b 8)) 1 0))))

(defmacro mc-push-return ()
  "the return address, where MC-PLACE left the stack; no convention that keeps it in a register gets this far"
  (if (eq (mc-abi-shape) :other) nil `(cpu-push +return-thunk+)))

(defun mc-guest-run (addr area n)
  "call the native code at ADDR with the N words at AREA and run until it returns -> 1, or 0 when it did not: the
   process ended, or the run stopped. The stack pointer is as it was"
  (declare (type u64 addr area) (type u32 n))
  (let* ((pc (cpu-pc)) (rsp (cpu-sp)) (r +cpu-go+) (thread *thr-cur*) (set *cpu-rip-set*))
    (declare (type u64 pc rsp) (type u32 r thread set))
    (when (= (mc-place area n) 0) (return-from mc-guest-run 0))
    (setq *cpu-nested* (+ *cpu-nested* 1) *cpu-rip-set* 0)
    (mc-push-return)
    (cpu-set-pc addr)
    (loop while (= r +cpu-go+) do (setq r (cpu-run 1000000)))
    (setq *cpu-nested* (- *cpu-nested* 1))
    (cond ((/= r +cpu-returned+) 0)
          ((/= *thr-cur* thread) (mc-refuse "another thread returned from a native call of managed code"))
          (t (cpu-set-pc pc)
             (cpu-set-sp rsp)
             (setq *cpu-rip-set* set)
             1))))

(defmacro mc-result-bits (float)
  "the result's bits. IA-32's floating-point results are on the x87 stack, which is refused"
  (ecase (mc-abi-shape)
    (:stack
     (let ((hi (second (core::abi-result-numbers *x64-abi* :int))))
       `(if (= ,float 0)
            (logior (wrap 32 (cpu-ret)) (ash (wrap 32 (cpu-reg ,hi)) 32))
            (mc-refuse "a floating-point result on the x87 stack"))))
    (:positional `(if (= ,float 0) (cpu-ret) (wrap 64 (xmm 0))))
    (:other `(if (= ,float 0) (cpu-ret) (mc-refuse "a floating-point result in this convention")))))
(defmacro mc-set-result (bits float)
  "give the native caller the result BITS"
  (ecase (mc-abi-shape)
    (:stack
     (let ((hi (second (core::abi-result-numbers *x64-abi* :int))))
       `(if (= ,float 0)
            (progn (cpu-set-ret (wrap 32 ,bits)) (cpu-set-reg ,hi (ash ,bits -32)) 1)
            (mc-refuse "a floating-point result on the x87 stack"))))
    (:positional `(progn (if (= ,float 0) (cpu-set-ret ,bits) (setf (xmm 0) ,bits)) 1))
    (:other `(progn ,bits ,float (mc-refuse "a result to native code in this convention")))))

;;; ---- how a type crosses -----------------------------------------------------------------------------

(defun mc-plain-p (type raw)
  "1 when a value of TYPE has the same bytes in native code. A bool is 4 bytes there and a char may be one, but for a
   call of RAW types (calli, UnmanagedCallersOnly), which converts nothing"
  (declare (type u32 type raw))
  (let* ((flags (mc-w type +typ-flags+)) (e (if (mc-flag-p flags +typf-enum+) (mc-w type +typ-elem+) type)) (k (mc-w e +typ-kind+)))
    (declare (type u32 flags e k))
    (cond ((or (= k +et-boolean+) (= k +et-char+)) raw)
          ((or (and (>= k +et-i1+) (<= k +et-r8+)) (= k +et-i+) (= k +et-u+) (= k +et-ptr+) (= k +et-fnptr+)) 1)
          ((= k +et-valuetype+)
           (let ((r 1))
             (declare (type u32 r))
             (dotimes (i (mc-w e +typ-n-fields+))
               (let ((f (mc-nth (mc-w e +typ-fields+) i)))
                 (declare (type u32 f))
                 (when (and (= r 1) (not (mc-flag-p (mc-w f +fld-flags+) +fldf-static+)))
                   (setq r (mc-plain-p (mc-w f +fld-type+) raw)))))
             r))
          (t 0))))

(defun mc-formatted-p (type)
  "1 for a class whose layout its program chose (II.10.1.2, sequential 8 or explicit 10h) and whose fields have the same
   bytes in native code"
  (declare (type u32 type))
  (let ((r (if (= (logand (cli-ref (mc-w type +typ-module+) typedef flags (mc-row (mc-w type +typ-token+))) #x18) 0) 0 1)))
    (declare (type u32 r))
    (dotimes (i (mc-w type +typ-n-fields+))
      (let ((f (mc-nth (mc-w type +typ-fields+) i)))
        (declare (type u32 f))
        (when (and (not (mc-flag-p (mc-w f +fld-flags+) +fldf-static+)) (= (mc-plain-p (mc-w f +fld-type+) 0) 0)) (setq r 0))))
    r))

(defun mc-way (type nt unicode raw)
  "+WAY-*+ for an argument or a result of TYPE whose MarshalAs is NT (0: none), with the call's character set"
  (declare (type u32 type nt unicode raw))
  (let* ((flags (mc-w type +typ-flags+)) (k (mc-w type +typ-kind+)) (elem (mc-w type +typ-elem+)))
    (declare (type u32 flags k elem))
    (cond
      ((= raw 1) (cond ((= (mc-plain-p type 1) 1) (if (os.clr::struct-type-p type) +way-struct+ +way-plain+))
                       ((= k +et-byref+) +way-plain+)
                       (t +way-none+)))
      ((= k +et-boolean+) (cond ((or (= nt 0) (= nt +nt-boolean+)) +way-bool+)
                                ((or (= nt +nt-i1+) (= nt +nt-u1+)) +way-plain+)
                                ((= nt +nt-variantbool+) +way-variant-bool+)
                                (t +way-none+)))
      ((= k +et-char+) (if (and (= unicode 0) (/= nt +nt-u2+)) +way-char+ +way-plain+))
      ((= k +et-string+) (cond ((or (= nt +nt-lpstr+) (= nt +nt-utf8+) (and (= nt 0) (= unicode 0))) +way-ansi+)
                               ;; LPTStr is UTF-16 on Windows NT
                               ((or (= nt 0) (= nt +nt-lpwstr+) (= nt +nt-lptstr+)) +way-wide+)
                               ((= nt +nt-bstr+) +way-bstr+)
                               (t +way-none+)))
      ((= k +et-byref+)
       (cond ((= (mc-plain-p elem 0) 1) +way-plain+)
             ((and (= (mc-w elem +typ-kind+) +et-char+) (= unicode 1)) +way-plain+)
             ((= (mc-w elem +typ-kind+) +et-boolean+) (if (or (= nt 0) (= nt +nt-boolean+)) +way-ref-bool+ +way-none+))
             ((or (= (mc-com-interface-p elem) 1) (= nt +nt-iunknown+) (= nt +nt-intf+)) +way-ref-com+)
             (t +way-none+)))
      ((mc-flag-p flags +typf-array+)
       (if (and (/= nt +nt-safearray+) (or (= (mc-plain-p elem 0) 1) (and (= (mc-w elem +typ-kind+) +et-char+) (= unicode 1))))
           +way-data+
           +way-none+))
      ((mc-flag-p flags +typf-delegate+) +way-delegate+)
      ((= (mc-plain-p type 0) 1) (cond ((not (os.clr::struct-type-p type)) +way-plain+)
                                       ((= nt +nt-lpstruct+) +way-data+)        ; a Guid by address
                                       (t +way-struct+)))
      ((or (= (mc-com-interface-p type) 1) (= nt +nt-iunknown+) (= nt +nt-intf+)) +way-com+)
      ((and (= k +et-class+) (not (mc-lib-p type)) (/= (mc-w type +typ-n-fields+) 0) (= (mc-formatted-p type) 1)) +way-data+)
      (t +way-none+))))

(declaim (type u32 *mc-nt* *mc-pa*))
(defparameter *mc-nt* 0)                          ; what MC-PARAM found: the NativeType and the ParamAttributes
(defparameter *mc-pa* 0)

(defun mc-param (m seq type com)
  "*MC-NT* and *MC-PA* for the parameter SEQ, of TYPE, of the method M, from 1; 0 is its result (II.22.33, II.22.17).
   M 0: none. In a method of a COM interface (COM not 0) a string is a BSTR, a bool a VARIANT_BOOL and an array a
   SAFEARRAY where nothing else is said ([MSDOCS] \"Default Marshalling Behavior\")"
  (declare (type u32 m seq type com))
  (setq *mc-nt* 0 *mc-pa* 0)
  (when (and (/= m 0) (/= (mc-w m +mth-module+) #xFFFFFFFF))
    (let* ((md (mc-w m +mth-module+)) (row (mc-row (mc-w m +mth-token+))) (p (cli-ref md methoddef params row))
           (end (cli-range-end md methoddef params param row)))
      (declare (type u32 md row p end))
      (loop while (< p end)
            do (let ((r (cli-member md param p)))
                 (declare (type u32 r))
                 (when (= (cli-ref md param sequence r) seq)
                   (setq *mc-pa* (cli-ref md param flags r))
                   (let ((f (cli-find md fieldmarshal parent (cli-coded-of has-field-marshal param r))))
                     (declare (type u32 f))
                     (when (/= f 0) (setq *mc-nt* (mem-read 8 (cli-blob md (cli-ref md fieldmarshal native f))))))))
               (setq p (+ p 1)))))
  (when (and (/= com 0) (= *mc-nt* 0))
    (let* ((x (if (= (mc-w type +typ-kind+) +et-byref+) (mc-w type +typ-elem+) type)) (k (mc-w x +typ-kind+)))
      (declare (type u32 x k))
      (setq *mc-nt* (cond ((= k +et-string+) +nt-bstr+)
                          ((= k +et-boolean+) +nt-variantbool+)
                          ((mc-flag-p (mc-w x +typ-flags+) +typf-array+) +nt-safearray+)
                          (t 0)))))
  nil)

;;; ---- the call ---------------------------------------------------------------------------------------

(declaim (type u32 *mc-na-n*) (type u64 *mc-na*))
(defparameter *mc-na* 0)                          ; the list of words being made, and how many it has
(defparameter *mc-na-n* 0)

(defun mc-word (v class)
  "V is the next word of the call"
  (declare (type u64 v) (type u32 class))
  (if (>= *mc-na-n* +na-max+)
      (mc-refuse "a native call of more than " (udec +na-max+) " words")
      (let ((at (+ *mc-na* (* +na-bytes+ *mc-na-n*))))
        (mem-write 64 at v :le)
        (mem-write 64 (+ at 8) class :le)
        (setq *mc-na-n* (+ *mc-na-n* 1))
        1)))

(defun mc-stack-room (n)
  "N zeroed bytes on the thread's stack, 16-aligned"
  (declare (type u32 n))
  (cpu-set-sp (wrap 64 (- (logand (cpu-sp) (lognot 15)) (logand (+ n 15) #xFFFFFFF0))))
  (guest-zero (cpu-sp) (logand (+ n 15) #xFFFFFFF0))
  (cpu-sp))

(defun mc-float-class (type)
  (declare (type u32 type))
  (let ((k (mc-w type +typ-kind+))) (cond ((= k +et-r4+) 1) ((= k +et-r8+) 2) (t 0))))

(defun mc-plain-word (v type)
  "the slot V of the scalar TYPE as the next word, or two where a word is half of it"
  (declare (type u64 v) (type u32 type))
  (let ((at (+ *mc-scratch* +mc-s-value+)))
    (declare (type u32 at))
    (mem-write 64 at 0 :le)
    (isa.cil:cil-store-value *mc-cpu* (isa.cil:cil-type-kind *mc-cpu* type) type at v)
    (if (and (= (mc-word-bytes) 4) (> (isa.cil:cil-type-bytes *mc-cpu* type) 4))
        (if (= (mc-word (mem-read 32 at :le) (mc-float-class type)) 0) 0 (mc-word (mem-read 32 (+ at 4) :le) 0))
        (mc-word (mem-read 64 at :le) (mc-float-class type)))))

(defun mc-struct-word (ref type)
  "the struct in the box REF as the convention passes one"
  (declare (type u32 ref type))
  (let* ((n (isa.cil:cil-type-bytes *mc-cpu* type)) (how (mc-struct-words n)) (from (+ ref +obj-header+)) (r 1))
    (declare (type u32 n how from r))
    (cond ((= how 1)
           (let ((v 0))
             (declare (type u64 v))
             (dotimes (i n) (setq v (logior v (ash (mem-read 8 (+ from i)) (* 8 i)))))
             (mc-word v 0)))
          ((= how 0)
           (let ((at (mc-stack-room n)))
             (declare (type u64 at))
             (guest-move at from n)
             (mc-word at 0)))
          (t (dotimes (i (floor (+ n 3) 4))
               (let ((v 0))
                 (declare (type u32 v))
                 (dotimes (j 4) (when (< (+ (* 4 i) j) n) (setq v (logior v (ash (mem-read 8 (+ from (* 4 i) j)) (* 8 j))))))
                 (when (= r 1) (setq r (mc-word v 0)))))
             r))))

(defun mc-string-out (ref way utf8)
  "a copy of the String REF on the stack, its address; 0 for a null one"
  (declare (type u32 ref way utf8))
  (if (= ref 0)
      0
      (let ((n (mc-w ref +obj-len+)) (from (+ ref +obj-header+)))
        (declare (type u32 n from))
        (when (> n #x40000) (return-from mc-string-out (mc-refuse "a string of " (udec n) " characters as an argument")))
        (cond ((= way +way-ansi+)
               (let ((at (mc-stack-room (+ (* 3 n) 1))))
                 (declare (type u64 at))
                 (if (= utf8 1)
                     (os.clr::utf8-encode from n (wrap 32 at))
                     ;; BY HAND (#N): the ANSI code page is Latin-1 here, as kernelbase's KB-W-TO-A has it. Wanted: the
                     ;; process's code page tables
                     (dotimes (i n)
                       (let ((c (mem-read 16 (+ from (* 2 i)) :le))) (mem-write 8 (+ at i) (if (< c 256) c 63)))))
                 at))
              (t (let ((at (mc-stack-room (+ (* 2 n) 18))))
                   (declare (type u64 at))
                   ;; a BSTR has its bytes' count in the 4 bytes before it ([MSDOCS] "BSTR")
                   (mem-write 32 (+ at 12) (* 2 n) :le)
                   (guest-move (+ at 16) from (* 2 n))
                   (+ at 16)))))))

(defun mc-string-in (at way utf8)
  "a new String of the NUL-ended text at AT, which the native code keeps -> its reference; 0 for a null one"
  (declare (type u64 at) (type u32 way utf8))
  (cond ((= at 0) 0)
        ((> at #xFFFFFFFF) (mc-refuse "a string above 4 GiB as a result"))
        ((= way +way-ansi+)
         (let ((n (w32-alen at #x40000)))
           (declare (type u32 n))
           (if (= utf8 1)
               (os.clr::string-of-utf8 *mc-cpu* (wrap 32 at) n)
               (let ((rsp (cpu-sp)) (to (mc-stack-room (* 2 (+ n 1)))) (r 0))
                 (declare (type u64 rsp to) (type u32 r))
                 (dotimes (i n) (mem-write 16 (+ to (* 2 i)) (mem-read 8 (+ at i)) :le))
                 (setq r (os.clr:clr-string-new *mc-cpu* (wrap 32 to) n))
                 (cpu-set-sp rsp)
                 r))))
        (t (os.clr:clr-string-new *mc-cpu* (wrap 32 at) (w32-wlen at #x40000)))))

(defmacro mc-pending-p () "an exception is on its way, or the machine stops" `(/= (isa.cil:cil-exc *mc-cpu*) isa.cil:+exc-none+))

(defmacro mc-throw-new (ns name)
  "the library's exception NS.NAME (literals) is pending -> 0"
  `(let ((type (mc-library ,ns ,name)))
     (declare (type u32 type))
     (if (= type 0)
         (mc-refuse ,(concatenate 'string "an exception that the class library does not have: " ns "." name))
         (progn (os.clr:clr-throw-type *mc-cpu* type 0) 0))))

(defun mc-throw-hresult (hr)
  "a COMException with the code HR is pending -> 0"
  (declare (type u32 hr))
  (mc-throw-new "System.Runtime.InteropServices" "COMException")
  (let* ((o (wrap 32 (isa.cil:cil-exo *mc-cpu*)))
         (f (if (= o 0) 0 (os.clr:clr-find-field (mc-w o +obj-type+) (literal-at (+ *mc-scratch* +mc-s-name+) "_hresult")))))
    (declare (type u32 o f))
    (when (/= f 0) (mc-set o (mc-w f +fld-off+) hr)))
  0)

(defun mc-arg-cross (i v type m seq unicode raw com cells)
  "the argument I of a call, V of TYPE, becomes the next word. CELLS has a word an argument for what is read back"
  (declare (type u32 i type m seq unicode raw com) (type u64 v cells))
  (mc-param m seq type com)
  (let* ((nt *mc-nt*) (pa *mc-pa*) (way (mc-way type nt unicode raw)) (ref (wrap 32 v)))
    (declare (type u32 nt pa way ref))
    (cond
      ((= way +way-plain+) (mc-plain-word v type))
      ((= way +way-bool+) (mc-word (if (= (logand v #xFF) 0) 0 1) 0))
      ((= way +way-variant-bool+) (mc-word (if (= (logand v #xFF) 0) 0 #xFFFF) 0))
      ((= way +way-char+) (mc-word (if (< (logand v #xFFFF) 256) (logand v #xFF) 63) 0))
      ((= way +way-struct+) (mc-struct-word ref type))
      ((or (= way +way-ansi+) (= way +way-wide+) (= way +way-bstr+))
       (let ((at (mc-string-out ref way (if (= nt +nt-utf8+) 1 0))))
         (declare (type u64 at))
         (if (/= *mc-bad* 0) 0 (mc-word at 0))))
      ;; the collector moves nothing: the data's address holds while the argument is on the evaluation stack
      ((= way +way-data+) (mc-word (if (= ref 0) 0 (+ ref +obj-header+)) 0))
      ((= way +way-delegate+)
       (let ((at (if (= ref 0) 0 (mc-delegate-pointer ref))))
         (declare (type u64 at))
         (if (/= *mc-bad* 0) 0 (mc-word at 0))))
      ((= way +way-com+)
       (let ((at (mc-com-pointer ref type)))
         (declare (type u64 at))
         (if (or (/= *mc-bad* 0) (mc-pending-p)) 0 (mc-word at 0))))
      ((or (= way +way-ref-bool+) (= way +way-ref-com+))
       (if (= v 0)
           (mc-word 0 0)
           (let ((cell (mc-stack-room 16)) (elem (mc-w type +typ-elem+)))
             (declare (type u64 cell) (type u32 elem))
             (mem-write 64 (+ cells (* 8 i)) cell :le)
             (when (/= (logand pa (logior +pa-in+ +pa-out+)) +pa-out+)
               (if (= way +way-ref-bool+)
                   (mem-write 32 cell (if (= (mem-read 8 v) 0) 0 1) :le)
                   (let ((at (mc-com-pointer (mem-read 32 v :le) elem)))
                     (declare (type u64 at))
                     (when (or (/= *mc-bad* 0) (mc-pending-p)) (return-from mc-arg-cross 0))
                     (mem-write 64 cell at :le))))
             (mc-word cell 0))))
      (t (mc-refuse "an argument of the type " (mc-name-text (mc-w type +typ-name+)) " (MarshalAs " (udec nt)
                    ") in a call of native code")))))

(defun mc-args-back (base n table m com unicode cells)
  "what the call wrote in the cells of its out parameters, stored where the managed pointers say -> 1, or 0"
  (declare (type u32 base n table m com unicode) (type u64 cells))
  (dotimes (i n)
    (let ((cell (mem-read 64 (+ cells (* 8 i)) :le)) (v (mc-slot (+ base i))))
      (declare (type u64 cell v))
      (when (/= cell 0)
        (mc-param m (- (+ i 1) (if (= com 0) 0 1)) (mc-nth table i) com)
        (let* ((type (mc-nth table i)) (elem (mc-w type +typ-elem+)) (way (mc-way type *mc-nt* unicode 0)))
          (declare (type u32 type elem way))
          (if (= way +way-ref-bool+)
              (mem-write 8 v (if (= (mem-read 32 cell :le) 0) 0 1))
              ;; BY HAND (#N): a pointer that the callee left as it was is taken for one it gave. Wanted: the cell's
              ;; first value kept beside it, for AddRef when they are the same
              (let ((o (mc-com-object (mem-read 64 cell :le) elem 1)))
                (declare (type u32 o))
                (when (or (/= *mc-bad* 0) (mc-pending-p)) (return-from mc-args-back 0))
                (if (= (mc-word-bytes) 8) (mem-write 64 v o :le) (mem-write 32 v o :le))))))))
  1)

(defun mc-result-cross (type at way nt)
  "push the result of TYPE that the native code left at AT, with its slot's kind"
  (declare (type u32 type way nt) (type u64 at))
  (cond
    ((or (= way +way-plain+) (= way +way-struct+))
     (let* ((k (isa.cil:cil-type-kind *mc-cpu* type)) (v (isa.cil:cil-load-value *mc-cpu* k type at)))
       (declare (type (unsigned-byte 8) k) (type u64 v))
       (unless (mc-pending-p) (mc-push v (isa.cil:cil-stack-kind k)))
       1))
    ((= way +way-bool+) (mc-push (if (= (mem-read 32 at :le) 0) 0 1) +k-i4+) 1)
    ((= way +way-variant-bool+) (mc-push (if (= (mem-read 16 at :le) 0) 0 1) +k-i4+) 1)
    ((= way +way-char+) (mc-push (mem-read 8 at) +k-i4+) 1)
    ((or (= way +way-ansi+) (= way +way-wide+) (= way +way-bstr+))
     ;; .NET also frees the native text (CoTaskMemFree); here it stays: the callee's memory may be a constant
     (let ((s (mc-string-in (mem-read 64 at :le) way (if (= nt +nt-utf8+) 1 0))))
       (declare (type u32 s))
       (when (and (= *mc-bad* 0) (not (mc-pending-p))) (mc-push s +k-ref+))
       1))
    ((= way +way-com+)
     (let ((o (mc-com-object (mem-read 64 at :le) type 1)))
       (declare (type u32 o))
       (when (and (= *mc-bad* 0) (not (mc-pending-p))) (mc-push o +k-ref+))
       1))
    (t (mc-refuse "a result of the type " (mc-name-text (mc-w type +typ-name+)) " from native code"))))

(defun mc-call (addr m n table rtype unicode raw com)
  "the native code at ADDR called with the N arguments on the evaluation stack, their types and RTYPE, the result's (0
   void), as the table says; M is the method whose Param rows tell more, 0 none. COM is 1 for a method of an interface
   pointer, which is the first argument; 2 for one whose HRESULT becomes an exception and whose result is its last
   argument ([MSDOCS] PreserveSig). The arguments go off the stack, the result on it -> 1, or 0: a refusal, an
   exception pending, the process ended"
  (declare (type u64 addr) (type u32 m n table rtype unicode raw com))
  (let* ((cpu *mc-cpu*) (base (- (mc-cpu-sp) n)) (rsp (cpu-sp)) (cells 0) (rbuf 0) (area 0) (rway 0) (rnt 0) (hidden 0)
         (this (if (= com 0) 0 1)) (auto *mc-auto-n*) (na *mc-na*) (nan *mc-na-n*) (r 1))
    (declare (type isa.cil:cil cpu) (type u32 base rway rnt hidden this auto nan r) (type u64 rsp cells rbuf area na))
    (setq area (mc-stack-room (* +na-bytes+ +na-max+)))
    (setq cells (mc-stack-room (* 8 (+ n 1))))
    (setq *mc-na* area *mc-na-n* 0)
    (when (/= rtype 0)
      (mc-param m 0 rtype com)
      (setq rnt *mc-nt* rway (mc-way rtype rnt unicode raw))
      (let ((bytes (if (os.clr::struct-type-p rtype) (isa.cil:cil-type-bytes cpu rtype) 8)))
        (declare (type u32 bytes))
        (setq rbuf (mc-stack-room (max bytes 8)))
        ;; [MSX64ABI] "Return values": a struct of 1, 2, 4 or 8 bytes of a global function is in RAX, every other and
        ;; every one of a member function is written where a first argument points, after the object's own
        (when (and (= rway +way-struct+) (/= com 2)
                   (or (= com 1) (not (or (= bytes 1) (= bytes 2) (= bytes 4) (= bytes 8)))))
          (setq hidden 1))))
    (when (and (= hidden 1) (= this 0)) (setq r (mc-word rbuf 0)))
    (dotimes (i n)
      (when (= r 1)
        (if (and (= i 0) (= this 1))
            (progn (setq r (mc-word (mc-slot base) 0))           ; the interface pointer, put there by com.lisp
                   (when (and (= r 1) (= hidden 1)) (setq r (mc-word rbuf 0))))
            (setq r (mc-arg-cross i (mc-slot (+ base i)) (mc-nth table i) m (- (+ i 1) this) unicode raw com cells)))))
    (when (and (= r 1) (= com 2) (/= rtype 0)) (setq r (mc-word rbuf 0)))
    (when (= r 1) (setq r (mc-guest-run addr area *mc-na-n*)))
    (setq *mc-na* na *mc-na-n* nan)
    (mc-auto-drop auto)
    (when (and (= r 1) (= com 2) (/= (logand (cpu-ret) #x80000000) 0))
      (say 1 "cil: a COM method failed with " (hex (wrap 32 (cpu-ret)) 8))
      (setq r (mc-throw-hresult (wrap 32 (cpu-ret)))))
    (when (and (= r 1) (/= rtype 0) (= hidden 0) (/= com 2))
      (mem-write 64 rbuf (mc-result-bits (mc-float-class rtype)) :le)
      (when (/= *mc-bad* 0) (setq r 0)))
    (when (= r 1) (setq r (mc-args-back base n table m com unicode cells)))
    (when (and (= r 1) (not (mc-pending-p)))
      (setf (isa.cil:cil-sp cpu) base)
      (when (/= rtype 0) (setq r (mc-result-cross rtype rbuf rway rnt))))
    (cpu-set-sp rsp)
    (if (and (= r 1) (= *mc-bad* 0) (not (mc-pending-p))) 1 0)))

;;; ---- P/Invoke (II.15.5.2, II.22.22) -------------------------------------------------------------------

(defun mc-find-entry (base name len last)
  "the export of the module at BASE whose name is the LEN bytes at NAME, with the letter LAST after them when it is not 0"
  (declare (type u64 base) (type u32 name len last))
  (let ((at (+ *mc-scratch* +mc-s-name+)))
    (declare (type u32 at))
    (guest-move at name len)
    (mem-write 8 (+ at len) last)
    (mem-write 8 (+ at len 1) 0)
    (kb-get-proc-address base at)))

(defun mc-pinvoke-target (m)
  "the native code of the P/Invoke M, found once: its module loaded as LoadLibrary does, its name as [MSDOCS]
   \"Specifying an entry point\" looks it up: with A or W after it for the character set, but for ExactSpelling (NoMangle)
   -> its address, 0 with an exception pending or a refusal"
  (declare (type u32 m))
  (when (/= (mc-w m +mth-native+) 0) (return-from mc-pinvoke-target (mc-w m +mth-native+)))
  (let* ((md (mc-w m +mth-module+)) (row (mc-row (mc-w m +mth-token+)))
         (k (cli-find md implmap member (cli-coded-of member-forwarded methoddef row))))
    (declare (type u32 md row k))
    ;; a mixed image's own native function (II.15.5.1: pinvokeimpl with no module, its RVA the code's)
    (when (/= (cli-ref md methoddef rva row) 0)
      (let ((at (cli-rva md (cli-ref md methoddef rva row) 1)))
        (declare (type u32 at))
        (when (/= at 0) (mc-set m +mth-native+ at))
        (return-from mc-pinvoke-target (if (= at 0) (mc-refuse "native code outside the image") at))))
    (when (= k 0) (return-from mc-pinvoke-target (mc-refuse "a P/Invoke with no ImplMap row: " (mc-name-text (mc-w m +mm-name+)))))
    (let* ((dll (cli-string md (cli-ref md moduleref name (cli-ref md implmap scope k)))) (name (cli-string md (cli-ref md implmap name k)))
           (flags (cli-ref md implmap flags k)) (buf (+ *mc-scratch* +mc-s-path+)) (base 0) (len (cstr-len name 512)) (r 0))
      (declare (type u32 dll name flags buf len) (type u64 base r))
      (mc-copy-text buf dll 250)
      (setq base (kb-find-or-vdll-a buf 1))
      (when (= base 0)
        (say 0 "cil: no DLL " (mc-name-text dll) " for " (mc-name-text name))
        (return-from mc-pinvoke-target (mc-throw-new "System" "DllNotFoundException")))
      (if (and (> len 1) (= (mem-read 8 name) 35))
          (let ((ord 0))
            (declare (type u32 ord))
            (loop for i from 1 below (min len 6) do (setq ord (+ (* ord 10) (logand (mem-read 8 (+ name i)) 15))))
            (setq r (kb-get-proc-address base ord)))
          (let ((wide (if (>= (logand flags +pi-charset+) +pi-unicode+) 1 0)) (exact (logand flags +pi-nomangle+)))
            (declare (type u32 wide exact))
            ;; the ANSI name first for the ANSI set, the plain one first for the other
            (when (and (= exact 0) (= wide 0)) (setq r (mc-find-entry base name len 65)))
            (when (= r 0) (setq r (mc-find-entry base name len 0)))
            (when (and (= r 0) (= exact 0) (= wide 1)) (setq r (mc-find-entry base name len 87)))))
      (when (= r 0)
        (say 0 "cil: " (mc-name-text dll) " has no " (mc-name-text name))
        (return-from mc-pinvoke-target (mc-throw-new "System" "EntryPointNotFoundException")))
      (when (> r #xFFFFFFFF) (return-from mc-pinvoke-target (mc-refuse "the native code of " (mc-name-text name) " above 4 GiB")))
      (mc-set m +mth-native+ (wrap 32 r))
      (wrap 32 r))))

(defun mc-pinvoke (m)
  (declare (type u32 m))
  (let* ((md (mc-w m +mth-module+)) (row (mc-row (mc-w m +mth-token+))) (n (mc-w m +mth-nargs+))
         (k (cli-find md implmap member (cli-coded-of member-forwarded methoddef row)))
         (flags (if (= k 0) 0 (cli-ref md implmap flags k))) (conv (logand flags +pi-convention+))
         ;; native code in the image itself: its signature is the code's own (mixed images, II.15.5.1)
         (raw (if (= (cli-ref md methoddef rva row) 0) 0 1)) (addr 0) (last (logand flags +pi-lasterror+)) (r 0))
    (declare (type u32 md row n k flags conv raw addr last r))
    (when (and (or (= conv +pi-thiscall+) (= conv +pi-fastcall+)) (= (mc-word-bytes) 4))
      (return-from mc-pinvoke (mc-refuse "a thiscall or fastcall function of IA-32: " (mc-name-text (mc-w m +mm-name+)))))
    (setq addr (mc-pinvoke-target m))
    (when (= addr 0) (return-from mc-pinvoke 0))
    (when (and (= raw 0) (= (logand (cli-ref md methoddef implflags row) +mi-preservesig+) 0))
      (return-from mc-pinvoke (mc-refuse "a P/Invoke whose HRESULT becomes an exception: " (mc-name-text (mc-w m +mm-name+)))))
    (when (/= last 0) (w32-set-last-error 0))
    (setq r (mc-call addr m n (mc-w m +mth-locals-sig+) (mc-mth-type m n)
                     (if (>= (logand flags +pi-charset+) +pi-unicode+) 1 0) raw 0))
    (when (and (= r 1) (/= last 0))
      ;; Marshal.GetLastWin32Error's value, the library's static
      (let* ((type (mc-library "System.Runtime.InteropServices" "Marshal"))
             (f (if (= type 0) 0 (os.clr:clr-find-field type (literal-at (+ *mc-scratch* +mc-s-name+) "_lastError")))))
        (declare (type u32 type f))
        (when (/= f 0)
          (mem-write 32 (+ (mc-w type +typ-statics+) (mc-w f +fld-off+)) (mem-read 32 (+ (w32-teb) (nt-at :teb :last-error)) :le) :le))))
    r))

(defun isa.cil:cil-native-call (cpu mth)
  "a method whose body is not CIL that is ready to run (src/isa/cil/hooks.lisp): one that MC-PREPARE has not read yet,
   which then runs; a P/Invoke; a method of an interface pointer"
  (declare (type isa.cil:cil cpu) (type (unsigned-byte 32) mth))
  (setq *mc-bad* 0)
  (let ((state (if (= (mc-w mth +mth-module+) #xFFFFFFFF) 1 (mc-w mth +mm-state+))) (r 0))
    (declare (type u32 state r))
    (cond ((>= state +mm-com-slot+) (setq r (mc-com-call mth state)))
          ((= state 0)
           (when (and (= (mc-prepare mth) 1) (= (mc-settle-all) 1))
             (setq r (if (mc-flag-p (mc-w mth +mth-flags+) +mthf-pinvoke+) (mc-pinvoke mth) (isa.cil:cil-invoke cpu mth)))))
          (t (setq r (mc-pinvoke mth))))
    (when (= r 0) (mc-failed)))
  nil)

;;; ---- calli (II.23.2.3) --------------------------------------------------------------------------------

(declaim (type (simple-array u32 (256)) *mc-calli-key* *mc-calli-sig* *mc-calli-types*))
(defparameter *mc-calli-key* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *mc-calli-sig* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *mc-calli-types* (make-array 256 :element-type 'u32 :initial-element 0))

(defun mc-calli-table (mth sig)
  "the argument count, the types and the result's (0 void) of the signature at SIG in the method MTH: a table, kept"
  (declare (type u32 mth sig))
  (let ((h (logand (logxor (ash mth -4) sig) 255)))
    (declare (type u32 h))
    (when (and (= (aref *mc-calli-key* h) mth) (= (aref *mc-calli-sig* h) sig))
      (return-from mc-calli-table (aref *mc-calli-types* h)))
    (let* ((md (mc-w mth +mth-module+)) (owner (mc-w mth +mth-owner+)) (targs (if (= owner 0) 0 (mc-w owner +typ-inst+)))
           (margs (mc-w mth +mth-inst+)) (conv 0) (n 0) (table 0) (void 0))
      (declare (type u32 md owner targs margs conv n table void))
      (cli-sig-open sig #x10000)
      (setq conv (cli-sig-byte) n (cli-sig-u))
      (when (or (/= (logand conv +sig-hasthis+) 0) (> n 32))
        (return-from mc-calli-table (mc-refuse "the signature of a calli")))
      (setq table (mc-new (* 4 (+ n 2))) void (mc-void-p))
      (when (= table 0) (return-from mc-calli-table 0))
      (mc-set-nth table 0 n)
      (loop for i from 0 to n
            do (let ((x (mc-sig-type md targs margs)))
                 (declare (type u32 x))
                 (when (= x 0) (return-from mc-calli-table 0))
                 (if (= i 0) (mc-set-nth table (+ n 1) (if (= void 1) 0 x)) (mc-set-nth table i x))))
      (setf (aref *mc-calli-key* h) mth (aref *mc-calli-sig* h) sig (aref *mc-calli-types* h) table)
      table)))

(defun isa.cil:cil-native-calli (cpu mth sig ptr)
  (declare (type isa.cil:cil cpu) (type (unsigned-byte 32) mth sig) (type (unsigned-byte 64) ptr) (ignore cpu))
  (setq *mc-bad* 0)
  (let ((table (mc-calli-table mth sig)) (r 0))
    (declare (type u32 table r))
    (when (and (/= table 0) (= (mc-settle-all) 1))
      (let ((n (mc-nth table 0)))
        (declare (type u32 n))
        (setq r (mc-call ptr 0 n (+ table 4) (mc-nth table (+ n 1)) 1 1 0))))
    (when (= r 0) (mc-failed)))
  nil)
