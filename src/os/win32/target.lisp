;;;; target.lisp - what an NT target is: one declaration a CPU, and the process's structures in both widths.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Windows NT ran, and runs, on many CPUs. What differs between two of them for a process is here as data, said
;;;; once, in model/<target>.lisp (x64, x86, arm64, ia64, mips, powerpc):
;;;;
;;;;   (define-nt-target NAME
;;;;     :doc "..." :word 64|32        the width of a pointer and a handle
;;;;     :pe (:machines (N ...)        the COFF machine values of its images, the one it writes first
;;;;          :magic N                 20Bh PE32+, 10Bh PE32
;;;;          :relocs (KIND ...))      its base relocations beside ABSOLUTE ([PECOFF], src/sys/x64/pe.lisp)
;;;;     :isa KEYWORD                  the guest ISA that runs it, as its package names it
;;;;     :cpu PATH | (:refused WHY)    the file that puts that ISA under the process (a file of src/sys/x64),
;;;;                                   or why there is none: the build then stops and says it
;;;;     :abi (CONV ABI ...)           the calling convention of each of win32.lisp's forms (src/core/abi.lisp);
;;;;                                   :default the one of every convention not named
;;;;     :descriptors T                a function pointer is the address of a descriptor (the code's address, then
;;;;                                   the callee's global pointer), not of code
;;;;     :teb (KIND ...)               how a program finds its TEB
;;;;     :context PLIST                the CONTEXT structure (below; nt/context.lisp)
;;;;     :start PLIST                  a thread's first CONTEXT (nt/start.lisp)
;;;;     :exc PLIST                    the stack KiUserExceptionDispatcher is given (nt/except.lisp)
;;;;     :callback PLIST               the stack KiUserCallbackDispatcher is given (nt/ucb.lisp)
;;;;     :syscall PLIST | (:refused WHY)   the system calls (nt/syscall.lisp)
;;;;     :unwind (:kind K :entry N)    its .pdata: the format and an entry's bytes
;;;;     :cite (TEXT ...))             the sources of the whole; a fact from elsewhere says so beside it
;;;;
;;;; :context is (:size N :align N :flags OFFSET :full FLAGS :all FLAGS :pc OFFSET :sp OFFSET :regs GROUPS). GROUPS is
;;;; ((MASK ENTRY ...) ...), MASK the ContextFlags bit that names the group, an ENTRY one of
;;;;   (:reg N OFFSET COUNT)       COUNT general registers from number N, in the ISA's own numbers
;;;;   (:pc OFFSET) (:sp OFFSET)
;;;;   (:status OFFSET MASK SET)   the flags register, 32 bits; a load keeps MASK and sets SET
;;;;   (:sel N OFFSET BITS)        segment register N's selector (ES CS SS DS FS GS: 0..5)
;;;;   (:fx OFFSET)                the 512-byte FXSAVE image
;;;;   (:fsave OFFSET)             x87's 112-byte FNSAVE image: written from nothing yet, its group said (context.lisp)
;;;;   (:mxcsr OFFSET)
;;;;   (:vec OFFSET COUNT) (:fpcr OFFSET) (:fpsr OFFSET)
;;;;
;;;; A build has one target: the first one defined (XSPE_NT_MODELS, files.cmake: one). Code asks at transpile time:
;;;;   (nt-fact :context :size)          the value there, a constant
;;;;   (nt-case (:x64 ...) ((:mips :powerpc) ...) (:word32 ...) (t ...))   the forms of the target's first clause
;;;;   (nt-at :teb :self)                 a structure's field's offset at the target's width
;;;;   (nt-ptr EA) (nt-set-ptr EA V)     a pointer, a handle or a SIZE_T in the process's memory
;;;;
;;;; The structures (DEFINE-NT-STRUCT) give each field both offsets, as Wine's include/winternl.h does in its comments
;;;; ([WINESRC], facts): (FIELD OFF32 OFF64). A field of one width only has NIL for the other, and asking for it stops
;;;; the build. The fields are in order, and the macro refuses offsets that go back.

(defpackage :os.nt
  (:use :cl :core)
  (:export #:define-nt-target #:nt-target-name #:nt-target-get #:nt-get #:nt-fact #:nt-case #:*nt-targets*
           #:define-nt-struct #:nt-offset #:nt-at #:nt-word #:nt-word-bytes #:nt-fact-word-bytes #:nt-machine #:nt-ptr #:nt-set-ptr #:nt-abi
           #:nt-context-entries #:nt-target-problems))

(in-package :os.nt)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nt-targets* nil "((NAME . PLIST) ...) in the order defined: the first is the build's")
  (defvar *nt-structs* nil "((NAME (FIELD OFF32 OFF64) ...) ...)")

  (defun nt-target-name ()
    (if *nt-targets* (car (first *nt-targets*)) (error "os.nt: no define-nt-target yet (XSPE_NT_MODELS)")))

  (defun nt-target-get (name)
    (or (cdr (assoc name *nt-targets*)) (error "os.nt: no target ~S" name)))

  (defun nt-get (name &rest path)
    "the value at PATH (a key, a key in its value ...) in the target NAME's declaration, NIL when absent"
    (let ((v (nt-target-get name)))
      (dolist (k path v) (setq v (getf v k)))))

  (defun nt-word () "the bits of a pointer of the build's target" (nt-get (nt-target-name) :word))
  (defun nt-word-bytes () (floor (nt-word) 8))

  (defun nt-abi (conv &optional (name (nt-target-name)))
    "the ABI of the convention CONV (:stdcall, :cdecl, ...) on the target NAME"
    (let ((l (nt-get name :abi)))
      (or (getf l conv) (getf l :default) (error "os.nt: ~S has no ABI for ~S" name conv))))

  (defun nt-offset (struct field word)
    (let* ((s (or (cdr (assoc struct *nt-structs*)) (error "os.nt: no structure ~S" struct)))
           (f (or (assoc field s) (error "os.nt: ~S has no field ~S" struct field))))
      (or (if (= word 32) (second f) (third f))
          (error "os.nt: ~S's ~S has no offset in a ~D-bit process" struct field word))))

  (defun nt-context-entries (name)
    "the entries of NAME's CONTEXT, each with its group's mask first"
    (loop for (mask . entries) in (nt-get name :context :regs)
          append (mapcar (lambda (e) (cons mask e)) entries)))

  (defun nt-entry-bytes (entry word)
    "the bytes of the CONTEXT's ENTRY on a target of WORD bits -> its offset and its size"
    (let ((w (floor word 8)))
      (ecase (first entry)
        (:reg (values (third entry) (* w (fourth entry))))
        ((:pc :sp) (values (second entry) w))
        ((:status :mxcsr :fpcr :fpsr) (values (second entry) 4))
        (:sel (values (third entry) (floor (fourth entry) 8)))
        (:fx (values (second entry) 512))
        (:fsave (values (second entry) 112))
        (:vec (values (second entry) (* 16 (third entry)))))))

  (defun nt-target-problems (name)
    "what is wrong inside NAME's declaration, a list of strings: a key missing, two registers of the CONTEXT in one
     place, one past its end, a magic that is not the width's"
    (let* ((out nil) (word (nt-get name :word)) (size (nt-get name :context :size)) (used nil))
      (unless (member word '(32 64)) (push "its :word is neither 32 nor 64" out))
      (dolist (k '(:pe :isa :cpu :abi :teb :context :syscall :unwind :cite))
        (unless (nt-get name k) (push (format nil "it says no ~S" k) out)))
      (unless (eql (nt-get name :pe :magic) (if (eql word 32) #x10B #x20B))
        (push "its :magic is not its width's" out))
      (dolist (e (nt-context-entries name))
        (multiple-value-bind (at n) (nt-entry-bytes (rest e) word)
          (when (> (+ at n) size) (push (format nil "~S ends past the CONTEXT" (rest e)) out))
          ;; MXCSR has two places on x64, its own and the FXSAVE image's: each is listed once
          (dolist (u used)
            (when (and (< at (+ (car u) (cdr u))) (< (car u) (+ at n)))
              (push (format nil "~S shares bytes with the entry at ~X" (rest e) (car u)) out)))
          (push (cons at n) used)))
      (nreverse out))))

(defmacro define-nt-target (name &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (let ((old (assoc ,name *nt-targets*)))      ; the same file read again (compiled, then loaded) is no second one
       (cond ((null old) (setq *nt-targets* (append *nt-targets* (list (cons ,name ',plist)))))
             ((not (equal (cdr old) ',plist)) (error "os.nt: ~S: define-nt-target twice" ,name))))
     (let ((bad (nt-target-problems ,name)))
       (when bad (error "os.nt: the target ~S: ~A" ,name (first bad))))
     ',name))

(defmacro define-nt-struct (name &rest fields)
  (let ((a -1) (b -1))
    (dolist (f fields)
      (destructuring-bind (field off32 off64) f
        (when off32
          (unless (> off32 a) (error "os.nt: ~S: ~S goes back in the 32-bit layout" name field))
          (setq a off32))
        (when off64
          (unless (> off64 b) (error "os.nt: ~S: ~S goes back in the 64-bit layout" name field))
          (setq b off64)))))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *nt-structs* (cons '(,name ,@fields) (remove ,name *nt-structs* :key #'first)))
     ',name))

(defmacro nt-fact (&rest path)
  (let ((v (apply #'nt-get (nt-target-name) path)))
    (if (or (numberp v) (keywordp v) (null v)) v (error "os.nt: ~S is no constant: ~S" path v))))

(defmacro nt-fact-word-bytes () "the bytes of a pointer" (nt-word-bytes))

(defmacro nt-machine () "the COFF machine value of the target's images" (first (nt-get (nt-target-name) :pe :machines)))

(defmacro nt-case (&rest clauses)
  (let ((name (nt-target-name)) (width (if (= (nt-word) 32) :word32 :word64)))
    (dolist (c clauses (error "os.nt: NT-CASE has no clause for ~S" name))
      (when (or (eq (first c) t)
                (intersection (if (listp (first c)) (first c) (list (first c))) (list name width)))
        (return `(progn ,@(rest c)))))))

(defmacro nt-at (struct field) (nt-offset struct field (nt-word)))

(defmacro nt-ptr (ea) `(mem-read ,(nt-word) ,ea :le))
(defmacro nt-set-ptr (ea v)
  (if (= (nt-word) 64) `(mem-write 64 ,ea ,v :le) `(mem-write 32 ,ea (wrap 32 ,v) :le)))

;;; ---- the structures ([WINESRC] include/winternl.h, include/winnt.h: the offsets in their comments, facts) ----

;; struct _TEB, its NT_TIB first
(define-nt-struct :teb
  (:exception-list #x000 #x0000)
  (:stack-base #x004 #x0008)
  (:stack-limit #x008 #x0010)
  (:fiber-data #x010 #x0020)
  (:self #x018 #x0030)
  (:process-id #x020 #x0040)
  (:thread-id #x024 #x0048)
  (:tls-pointer #x02C #x0058)
  (:peb #x030 #x0060)
  (:last-error #x034 #x0068)
  (:activation-stack #x184 #x0290)        ; ActivationContextStack: ActiveFrame, then FrameListCache
  (:frame-list #x188 #x0298)
  (:frame-list-back #x18C #x02A0)
  (:activation-pointer #x1A8 #x02C8)
  (:real-process-id #x6B4 #x07D8)
  (:real-thread-id #x6B8 #x07E0)
  (:last-status #xBF4 #x1250)
  (:static-string #xBF8 #x1258)
  (:static-buffer #xC00 #x1268)
  (:dealloc-stack #xE0C #x1478)
  (:tls-slots #xE10 #x1480)
  (:dealloc-bstore nil #x1788)            ; IA-64's register stack
  (:bstore-limit nil #x1790))

;; struct _PEB
(define-nt-struct :peb
  (:image-base #x008 #x010)
  (:ldr #x00C #x018)
  (:params #x010 #x020)
  (:process-heap #x018 #x030)
  (:api-set-map #x038 #x068)
  (:processors #x064 #x0B8)
  (:gdi-table #x094 #x0F8)
  (:os-major #x0A4 #x118)
  (:os-minor #x0A8 #x11C)
  (:os-build #x0AC #x120)
  (:os-platform #x0B0 #x124))

;; struct _RTL_USER_PROCESS_PARAMETERS: no offsets in the comments; these are the sizes of its fields added up (a
;; UNICODE_STRING is 8 bytes or 16, a CURDIR a UNICODE_STRING and a HANDLE)
(define-nt-struct :params
  (:allocation-size #x00 #x00)
  (:size #x04 #x04)
  (:flags #x08 #x08)
  (:std-input #x18 #x20)
  (:std-output #x1C #x28)
  (:std-error #x20 #x30)
  (:current-directory #x24 #x38)
  (:dll-path #x30 #x50)
  (:image-path #x38 #x60)
  (:command-line #x40 #x70)
  (:environment #x48 #x80)
  (:environment-size #x290 #x3F0))

;; UNICODE_STRING
(define-nt-struct :ustr
  (:length #x0 #x0)
  (:maximum #x2 #x2)
  (:buffer #x4 #x8))

;; EXCEPTION_RECORD
(define-nt-struct :record
  (:code #x00 #x00)
  (:flags #x04 #x04)
  (:next #x08 #x08)
  (:address #x0C #x10)
  (:parameters #x10 #x18)
  (:information #x14 #x20)
  (:end #x50 #x98))

;; OVERLAPPED ([WINESRC] include/winbase.h: two ULONG_PTRs, two DWORDs, a HANDLE)
(define-nt-struct :overlapped
  (:internal #x0 #x0)
  (:internal-high #x4 #x8)
  (:offset #x8 #x10)
  (:offset-high #xC #x14)
  (:event #x10 #x18))

;; STARTUPINFOW and STARTUPINFOA ([WINESRC] include/winbase.h: the size, three pointers, eight DWORDs, two
;; WORDs, a pointer, three HANDLEs)
;; what win32u calls user32.dll with ([WINESRC] include/ntuser.h, struct win_proc_params and struct
;; enum_display_monitor_params)
(define-nt-struct :win-proc
  (:func #x0 #x0)
  (:hwnd #x4 #x8)
  (:msg #x8 #x10)
  (:wparam #xC #x18)
  (:lparam #x10 #x20)
  (:ansi #x14 #x28)
  (:ansi-dst #x18 #x2C)
  (:mapping #x1C #x30)
  (:dpi-context #x20 #x34)
  (:proc-a #x24 #x38)
  (:proc-w #x28 #x40)
  (:end #x2C #x48))

(define-nt-struct :enum-monitor
  (:proc #x0 #x0)
  (:monitor #x4 #x8)
  (:hdc #x8 #x10)
  (:rect #xC #x18)
  (:lparam #x1C #x28)
  (:end #x20 #x30))

(define-nt-struct :startup
  (:size #x0 #x0)
  (:std-input #x38 #x50)
  (:std-output #x3C #x58)
  (:std-error #x40 #x60)
  (:end #x44 #x68))

;; the optional header of PE32 and of PE32+ where they part ([PECOFF], "Optional Header"; [WINESRC] include/winnt.h,
;; IMAGE_OPTIONAL_HEADER): PE32 has a BaseOfData, and five of its fields are 32 bits
(define-nt-struct :opt
  (:magic #x00 #x00)
  (:entry #x10 #x10)
  (:image-base #x1C #x18)
  (:section-align #x20 #x20)
  (:file-align #x24 #x24)
  (:image-size #x38 #x38)
  (:headers-size #x3C #x3C)
  (:subsystem #x44 #x44)
  (:stack-reserve #x48 #x48)
  (:stack-commit #x4C #x50)
  (:heap-reserve #x50 #x58)
  (:heap-commit #x54 #x60)
  (:directory-count #x5C #x6C)
  (:directories #x60 #x70)
  (:end #xE0 #xF0))
