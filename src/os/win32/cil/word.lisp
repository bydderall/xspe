;;;; word.lisp - the managed part of a Windows process: what it takes of the CIL guest, its memory, its refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The area makes the records that src/isa/cil runs (its state.lisp names their fields) from the metadata that
;;;; src/lib/cli.lisp reads, in package OS.WIN32 beside the process it belongs to. Its names begin with MC-.
;;;; README.md has the whole.

(in-package :os.win32)

;; the records' fields and the element types by ISA.CIL's names; its functions are called with the package's name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (import '(isa.cil:+mth-code+ isa.cil:+mth-nlocals+ isa.cil:+mth-nargs+ isa.cil:+mth-max-stack+ isa.cil:+mth-ret-kind+
            isa.cil:+mth-flags+ isa.cil:+mth-owner+ isa.cil:+mth-vslot+ isa.cil:+mth-eh+ isa.cil:+mth-n-eh+ isa.cil:+mth-sig+
            isa.cil:+mth-native+ isa.cil:+mth-token+ isa.cil:+mth-module+ isa.cil:+mth-inst+ isa.cil:+mth-locals-sig+
            isa.cil:+mth-size+ isa.cil:+vslot-none+ isa.cil:+ret-void+ isa.cil:+ret-val+ isa.cil:+mthf-static+
            isa.cil:+mthf-virtual+ isa.cil:+mthf-pinvoke+ isa.cil:+mthf-internal+ isa.cil:+mthf-synchronized+
            isa.cil:+mthf-no-body+ isa.cil:+mthf-init-locals+ isa.cil:+mthf-unmanaged+
            isa.cil:+typ-size+ isa.cil:+typ-flags+ isa.cil:+typ-kind+ isa.cil:+typ-parent+ isa.cil:+typ-vtable+
            isa.cil:+typ-n-vtable+ isa.cil:+typ-ifaces+ isa.cil:+typ-n-ifaces+ isa.cil:+typ-elem+ isa.cil:+typ-elem-size+ isa.cil:+typ-refmap+
            isa.cil:+typ-statics+ isa.cil:+typ-cctor+ isa.cil:+typ-token+ isa.cil:+typ-module+ isa.cil:+typ-inst+
            isa.cil:+typ-name+ isa.cil:+typ-namespace+ isa.cil:+typ-fields+ isa.cil:+typ-n-fields+ isa.cil:+typ-methods+
            isa.cil:+typ-n-methods+ isa.cil:+typ-align+ isa.cil:+typ-record-size+
            isa.cil:+typf-value+ isa.cil:+typf-interface+ isa.cil:+typf-abstract+ isa.cil:+typf-sealed+ isa.cil:+typf-array+
            isa.cil:+typf-enum+ isa.cil:+typf-delegate+ isa.cil:+typf-finalizer+ isa.cil:+typf-byref-like+
            isa.cil:+fld-off+ isa.cil:+fld-kind+ isa.cil:+fld-type+ isa.cil:+fld-flags+ isa.cil:+fld-token+ isa.cil:+fld-owner+
            isa.cil:+fldf-static+ isa.cil:+fldf-literal+ isa.cil:+fldf-thread+ isa.cil:+obj-type+ isa.cil:+obj-len+
            isa.cil:+obj-header+
            isa.cil:+et-void+ isa.cil:+et-boolean+ isa.cil:+et-char+ isa.cil:+et-i1+ isa.cil:+et-u1+ isa.cil:+et-i2+
            isa.cil:+et-u2+ isa.cil:+et-i4+ isa.cil:+et-u4+ isa.cil:+et-i8+ isa.cil:+et-u8+ isa.cil:+et-r4+ isa.cil:+et-r8+
            isa.cil:+et-string+ isa.cil:+et-ptr+ isa.cil:+et-byref+ isa.cil:+et-valuetype+ isa.cil:+et-class+ isa.cil:+et-var+
            isa.cil:+et-array+ isa.cil:+et-genericinst+ isa.cil:+et-typedbyref+ isa.cil:+et-i+ isa.cil:+et-u+
            isa.cil:+et-fnptr+ isa.cil:+et-object+ isa.cil:+et-szarray+ isa.cil:+et-mvar+
            isa.cil:+k-i8+ isa.cil:+k-i4+ isa.cil:+k-i+ isa.cil:+k-r4+ isa.cil:+k-r8+ isa.cil:+k-ref+ isa.cil:+k-byref+
            isa.cil:+k-struct+)
          :os.win32))

(defmacro mc-w (rec off) "the word at OFF of the record REC" `(mem-read 32 (+ ,rec ,off) :le))
(defmacro mc-set (rec off v) `(mem-write 32 (+ ,rec ,off) ,v :le))
(defmacro mc-nth (table i) `(mem-read 32 (+ ,table (* 4 ,i)) :le))
(defmacro mc-set-nth (table i v) `(mem-write 32 (+ ,table (* 4 ,i)) ,v :le))
(defmacro mc-flag-p (word bit) `(/= (logand ,word ,bit) 0))
(defmacro mc-str= (a b) "the NUL-ended texts at A and B are equal" `(= (os.clr::cstr= ,a ,b) 1))
(defmacro mc-is (ea literal)
  "the NUL-ended text at EA is LITERAL"
  (let ((a (gensym "A")))
    `(let ((,a ,ea)) (declare (type u32 ,a)) (and (bytes= ,a ,literal) (= (mem-read 8 (+ ,a ,(length literal))) 0)))))
(defmacro mc-cpu-sp () '(isa.cil:cil-sp *mc-cpu*))
(defmacro mc-slot (n) "evaluation slot N" `(aref (isa.cil:cil-slots *mc-cpu*) (wrap 16 ,n)))
(defmacro mc-kind (n) "its kind (+K-*+)" `(aref (isa.cil:cil-kinds *mc-cpu*) (wrap 16 ,n)))
(defmacro mc-push (v kind)
  "push V of KIND on the evaluation stack"
  `(progn (setf (mc-slot (mc-cpu-sp)) ,v (mc-kind (mc-cpu-sp)) ,kind
                (mc-cpu-sp) (wrap 16 (+ (mc-cpu-sp) 1)))
          nil))

;;; ---- the state ------------------------------------------------------------------------------------

(declaim (type isa.cil:cil *mc-cpu*)
         (type u32 *mc-at* *mc-end* *mc-pending* *mc-modules* *mc-scratch* *mc-stack* *mc-owner-thread*)
         (type u8 *mc-bad* *mc-started* *mc-settling*)
         (type (simple-array u32 (#.+max-modules+)) *mc-module-of*)
         (type (simple-array u32 (4096)) *mc-cache-mth* *mc-cache-token* *mc-cache-rec*)
         (type (simple-array u32 (64)) *mc-prims*) (type (simple-array u32 (128)) *mc-vars*) (type u32 *mc-depth*))
(defparameter *mc-cpu* (isa.cil::make-cil))       ; the thread's CIL state
(defparameter *mc-at* 0)                          ; the records' memory: the next free byte and the end
(defparameter *mc-end* 0)
(defparameter *mc-pending* 0)                     ; the types made whose fields and methods are not yet (type.lisp)
(defparameter *mc-settling* 0)
(defparameter *mc-modules* 0)                     ; the managed modules, newest first
(defparameter *mc-module-of* (make-array +max-modules+ :element-type 'u32 :initial-element 0))  ; by the loader's index
(defparameter *mc-scratch* 0)                     ; 64 KiB of scratch (+MC-S-*+)
(defparameter *mc-stack* 0)                       ; the next free word of the type arguments' stack there
(defparameter *mc-owner-thread* 0)                ; the NT thread that runs managed code
(defparameter *mc-bad* 0)                         ; 1: a refusal was said since MC-BEGIN
(defparameter *mc-started* 0)                     ; 1: the class library's records and heap are there
(defparameter *mc-cache-mth* (make-array 4096 :element-type 'u32 :initial-element 0))    ; tokens resolved (token.lisp)
(defparameter *mc-cache-token* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *mc-cache-rec* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *mc-prims* (make-array 64 :element-type 'u32 :initial-element 0))          ; element type -> its record

(defparameter *mc-vars* (make-array 128 :element-type 'u32 :initial-element 0))          ; the open parameters: !n, !!n
(defparameter *mc-depth* 0)                       ; types being made inside one another

(defconstant +mc-block+ #x100000 "the records' memory comes in blocks of a MiB")
(defconstant +mc-heap-bytes+ #x4000000 "the managed heap and the library's records: 64 MiB *(xspe's choice)*")
(defconstant +mc-local-bytes+ #x100000 "the memory for localloc: a stack's MiB ([PECOFF], the default stack reserve)")

(declaim (type (simple-array u32 (256)) *mc-auto*) (type u32 *mc-auto-n*))
(defparameter *mc-auto* (make-array 256 :element-type 'u32 :initial-element 0))  ; COM blocks to release after a call (com.lisp)
(defparameter *mc-auto-n* 0)

;; the scratch's parts
(defconstant +mc-s-args+ 0)                       ; the type arguments' stack: 4096 words
(defconstant +mc-s-args-end+ #x4000)
(defconstant +mc-s-name+ #x4000)                  ; names put together
(defconstant +mc-s-path+ #x5000)                  ; a DLL's name and its function's
(defconstant +mc-s-value+ #x6000)                 ; a value between its slot and native forms
(defconstant +mc-s-io+ #x6100)
(defconstant +mc-s-text+ #x7000)                  ; an argument of the command line

(defmacro mc-refuse (&rest what)
  "what the program asks for is refused, for the reason WHAT (SAY's items) -> 0"
  `(progn (say 0 "cil: refused: " ,@what) (setq *mc-bad* 1) 0))

(defun mc-new (n)
  "N zeroed bytes for a record, 16-aligned and below 4 GiB -> their address, 0 (said) when there are none"
  (declare (type u32 n))
  (let ((n (logand (+ n 15) #xFFFFFFF0)))
    (declare (type u32 n))
    (when (> n (- *mc-end* *mc-at*))
      (let* ((size (max n +mc-block+)) (b (vm-alloc size)))
        (declare (type u32 size) (type u64 b))
        (when (or (= b 0) (> (+ b size) #xFFFFFFFF))
          (when (/= b 0) (vm-free b))
          (return-from mc-new (mc-refuse "no memory below 4 GiB for " (udec n) " bytes of records")))
        (setq *mc-at* (wrap 32 b) *mc-end* (wrap 32 (+ b size)))))
    (let ((a *mc-at*))
      (setq *mc-at* (+ a n))
      a)))

(declaim (notinline mc-tables-reset))
(defun mc-tables-reset () "the later files' own tables, emptied" nil)   ; start.lisp defines it

(defun mc-reset ()
  "a process begins: no module, no record, no library"
  (setq *mc-at* 0 *mc-end* 0 *mc-pending* 0 *mc-settling* 0 *mc-modules* 0 *mc-scratch* 0 *mc-stack* 0 *mc-owner-thread* 0
        *mc-bad* 0 *mc-started* 0)
  (dotimes (i +max-modules+) (setf (aref *mc-module-of* i) 0))
  (dotimes (i 4096) (setf (aref *mc-cache-mth* i) 0 (aref *mc-cache-token* i) 0 (aref *mc-cache-rec* i) 0))
  (setq *mc-depth* 0)
  (mc-tables-reset)
  ;; code of the process before may have lain where this one's will
  (isa.cil:cil-rec-flush)
  (dotimes (i 64) (setf (aref *mc-prims* i) 0))
  (dotimes (i 128) (setf (aref *mc-vars* i) 0))
  nil)

(defun mc-scratch-ready ()
  "the scratch memory is there -> 1, or 0"
  (when (= *mc-scratch* 0)
    (setq *mc-scratch* (mc-new #x10000) *mc-stack* *mc-scratch*))
  (if (= *mc-scratch* 0) 0 1))

(defmacro mc-keep-cursor (form)
  "FORM's value, with the signature cursor of src/lib/cli.lisp as it was before"
  (let ((at (gensym "AT")) (end (gensym "END")) (bad (gensym "BAD")) (r (gensym "R")))
    `(let* ((,at *cli-at*) (,end *cli-end*) (,bad *cli-bad*) (,r ,form))
       (declare (type u32 ,at ,end ,r) (type u8 ,bad))
       (setq *cli-at* ,at *cli-end* ,end *cli-bad* ,bad)
       ,r)))

(defun mc-copy-text (to from max)
  "the NUL-ended text at FROM at TO, at most MAX bytes with its NUL -> its length"
  (declare (type u32 to from max))
  (let ((n (cstr-len from (- max 1))))
    (guest-move to from n)
    (mem-write 8 (+ to n) 0)
    n))
