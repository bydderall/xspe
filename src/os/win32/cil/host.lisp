;;;; host.lisp - a native program hosts managed code: mscoree's COM interfaces, hostfxr's and coreclr's functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The virtual DLLs have the names and the arguments (dll/mscoree.lisp, hostfxr.lisp, coreclr.lisp); each call comes
;;;; here with a number. There is one runtime, in the process already: creating it, binding to a version of it and
;;;; starting it are the same step, MC-ENTER. What these functions ask that is not here is refused by name and gives
;;;; the error of their own kind.

(in-package :os.win32)

(defconstant +cor-e-class-not-available+ #x80040111) ; CLASS_E_CLASSNOTAVAILABLE ([WINESRC] include/winerror.h)

(declaim (type (simple-array u32 (8)) *mc-cor-objects*) (type u32 *mc-argc* *mc-arg-wide*) (type u64 *mc-argv*))
(defparameter *mc-cor-objects* (make-array 8 :element-type 'u32 :initial-element 0))  ; the one object of an interface

(defmacro define-mc-cor-vtables ()
  "MC-COR-VTABLE: the virtual table at VT of the interface I of mscoree.lisp's table"
  (flet ((put (k name) `(nt-set-ptr (+ vt (* (mc-word-bytes) ,k)) (mc-thunk "mscoree.dll" ,name))))
    `(defun mc-cor-vtable (i vt)
       (declare (type u32 i vt))
       ,(put 0 "$cor$QueryInterface")
       ,(put 1 "$cor$AddRef")
       ,(put 2 "$cor$Release")
       (case i
         ,@(loop for (iface nil . slots) in *cor-interfaces* for i from 0
                 collect `(,i ,@(loop for (slot) in slots for k from 3 collect (put k (cor-slot-name iface slot))) nil))
         (t nil))
       nil)))
(define-mc-cor-vtables)

(defmacro define-mc-cor-find ()
  `(defun mc-cor-find (iid)
     "the interface of mscoree.lisp's table with the ID at IID -> its index, 99 none"
     (declare (type u64 iid))
     (let ((a (mem-read 32 iid :le)) (b (mem-read 32 (+ iid 4) :le)) (c (mem-read 32 (+ iid 8) :le)) (d (mem-read 32 (+ iid 12) :le)))
       (declare (type u32 a b c d))
       (cond ,@(loop for (nil (w x y z)) in *cor-interfaces* for i from 0
                     collect `((and (= a ,w) (= b ,x) (= c ,y) (= d ,z)) ,i))
             (t 99)))))
(define-mc-cor-find)

(defmacro mc-cor-index (iface) (position iface *cor-interfaces* :key #'first))
(defmacro mc-cor-slot (iface slot) (cor-slot-number iface slot))

(defun mc-cor-object (i out)
  "the object of the interface I at OUT -> an HRESULT"
  (declare (type u32 i) (type u64 out))
  (when (= out 0) (return-from mc-cor-object +hr-e-pointer+))
  (nt-set-ptr out 0)
  (when (> i 7) (return-from mc-cor-object +hr-e-nointerface+))
  (when (= (aref *mc-cor-objects* i) 0)
    (let ((o (mc-new 512)))
      (declare (type u32 o))
      (when (= o 0) (return-from mc-cor-object +hr-e-outofmemory+))
      (mc-cor-vtable i (+ o 16))
      (nt-set-ptr o (+ o 16))
      (mc-set o 8 i)
      (setf (aref *mc-cor-objects* i) o)))
  (nt-set-ptr out (aref *mc-cor-objects* i))
  0)

(defun mc-cor-query (this iid out)
  "an object of this DLL has the one interface it was asked for, and IUnknown"
  (declare (type u64 this iid out))
  (cond ((or (= out 0) (= iid 0)) +hr-e-pointer+)
        ((or (and (= (mem-read 64 iid :le) 0) (= (mem-read 64 (+ iid 8) :le) #x46000000000000C0))
             (= (mc-cor-find iid) (mem-read 32 (+ this 8) :le)))
         (nt-set-ptr out this)
         0)
        (t (nt-set-ptr out 0) +hr-e-nointerface+)))

(defun mc-cor-class (clsid)
  "the interface index of the runtime host class at CLSID: CorRuntimeHost's or CLRRuntimeHost's ID is its interface's
   with the first word one and two higher ([WINESRC] include/mscoree.idl) -> 99 for another class"
  (declare (type u64 clsid))
  (let ((w (mem-read 32 clsid :le)))
    (declare (type u32 w))
    (cond ((= w #xCB2F6723) (mc-cor-index :corhost))
          ((= w #x90F1A06E) (mc-cor-index :clrhost))
          (t 99))))

(defun mc-cor-bind (clsid iid out)
  (declare (type u64 clsid iid out))
  (let ((i (if (= clsid 0) 99 (mc-cor-class clsid))))
    (declare (type u32 i))
    (cond ((= i 99) +cor-e-class-not-available+)
          ((or (= iid 0) (/= (mc-cor-find iid) i)) +hr-e-nointerface+)
          (t (mc-cor-object i out)))))

(defun mc-wide-at (at buffer count)
  "the literal version text in UTF-16; COUNT (in and out) its units with the NUL, as ICLRRuntimeInfo's functions do"
  (declare (type u32 at) (type u64 buffer count))
  (let ((n (+ 1 (cstr-len at 256))) (room (if (= count 0) 0 (mem-read 32 count :le))))
    (declare (type u32 n room))
    (when (= count 0) (return-from mc-wide-at +hr-e-pointer+))
    (mem-write 32 count n :le)
    (cond ((= buffer 0) 0)
          ((< room n) #x8007007A)                 ; HRESULT_FROM_WIN32(ERROR_INSUFFICIENT_BUFFER)
          (t (dotimes (i n) (mem-write 16 (+ buffer (* 2 i)) (mem-read 8 (+ at i)) :le))
             0))))

(defun mc-narrow (from)
  "the NUL-ended UTF-16 text at FROM in records' memory, 8-bit (the loader's names are) -> its address; an empty text for 0"
  (declare (type u64 from))
  (let* ((n (if (= from 0) 0 (w32-wlen from 1024))) (at (mc-new (+ n 1))))
    (declare (type u32 n at))
    (when (and (/= at 0) (/= from 0)) (kb-w-to-a from n at (+ n 1)))
    at))

(defun cil-host-com (what this a b c d e)
  (declare (type u32 what) (type u64 this a b c d e))
  (setq *mc-bad* 0)
  (when (= (mc-scratch-ready) 0) (return-from cil-host-com +hr-e-outofmemory+))
  (let ((text (+ *mc-scratch* +mc-s-name+)))
    (declare (type u32 text))
    (cond
      ((= what +cor-create+)
       ;; CLRCreateInstance(CLSID_CLRMetaHost 9280188D-0E8E-4867-B30C-7FA83884E8DE, riid, out)
       (cond ((or (= a 0) (= b 0)) +hr-e-pointer+)
             ((/= (mem-read 32 a :le) #x9280188D) +cor-e-class-not-available+)
             ((/= (mc-cor-find b) (mc-cor-index :metahost)) +hr-e-nointerface+)
             (t (mc-cor-object (mc-cor-index :metahost) c))))
      ((= what +cor-bind+) (mc-cor-bind a b c))
      ((= what 900) (mc-cor-query this a b))
      ((= what (mc-cor-slot :metahost "GetRuntime"))
       (if (or (= b 0) (/= (mc-cor-find b) (mc-cor-index :runtimeinfo))) +hr-e-nointerface+ (mc-cor-object (mc-cor-index :runtimeinfo) c)))
      ((= what (mc-cor-slot :metahost "ExitProcess")) (w32-exit (wrap 32 a)) 0)
      ((= what (mc-cor-slot :runtimeinfo "GetVersionString")) (mc-wide-at (literal-at text "v4.0.30319") a b))
      ((= what (mc-cor-slot :runtimeinfo "GetRuntimeDirectory"))
       (mc-wide-at (literal-at text "C:\\Windows\\Microsoft.NET\\Framework64\\v4.0.30319\\") a b))
      ((= what (mc-cor-slot :runtimeinfo "IsLoaded")) (if (= b 0) +hr-e-pointer+ (progn (mem-write 32 b *mc-started* :le) 0)))
      ((= what (mc-cor-slot :runtimeinfo "IsLoadable")) (if (= a 0) +hr-e-pointer+ (progn (mem-write 32 a 1 :le) 0)))
      ((= what (mc-cor-slot :runtimeinfo "IsStarted"))
       (if (or (= a 0) (= b 0)) +hr-e-pointer+ (progn (mem-write 32 a *mc-started* :le) (mem-write 32 b 0 :le) 0)))
      ((= what (mc-cor-slot :runtimeinfo "GetInterface")) (mc-cor-bind a b c))
      ((= what (mc-cor-slot :runtimeinfo "BindAsLegacyV2Runtime")) 0)
      ((or (= what (mc-cor-slot :clrhost "Start")) (= what (mc-cor-slot :corhost "Start"))) (if (= (mc-enter) 1) 0 +hr-e-fail+))
      ((or (= what (mc-cor-slot :clrhost "Stop")) (= what (mc-cor-slot :corhost "Stop"))) 0)
      ((= what (mc-cor-slot :clrhost "GetCurrentAppDomainId")) (if (= a 0) +hr-e-pointer+ (progn (mem-write 32 a 1 :le) 0)))
      ((= what (mc-cor-slot :clrhost "ExecuteInDefaultAppDomain"))
       ;; (assembly path, type, method, argument, out the method's int)
       (let* ((path (mc-narrow a)) (type (mc-narrow b)) (method (mc-narrow c)) (md (cil-host-module path)))
         (declare (type u32 path type method md))
         ;; COR_E_FILENOTFOUND is ERROR_FILE_NOT_FOUND's HRESULT
         (if (= md 0) #x80070002 (cil-host-string-call (cil-host-method md type method) d e))))
      (t (say 0 "cil: refused: slot " (udec (+ 3 (logand what 31))) " of the hosting interface " (udec (ash what -5)))
         +hr-e-notimpl+))))

;;; ---- the arguments that a host gives ------------------------------------------------------------------------

(defparameter *mc-argc* 0)                        ; Main's arguments from a host: their count, the table of pointers,
(defparameter *mc-argv* 0)                        ; 0 for the command line's, and 1 for UTF-16 text
(defparameter *mc-arg-wide* 0)

(defun mc-host-args (argc argv wide)
  (declare (type u32 argc wide) (type u64 argv))
  ;; a table of none still takes the command line's place
  (setq *mc-argc* argc *mc-argv* (if (= argv 0) *mc-scratch* argv) *mc-arg-wide* wide)
  nil)

(defun mc-host-arg (i ea n)
  "argument I, from 1, of the host's -> its UTF-16 units at EA, at most N; -1 for none"
  (declare (type u32 i ea n))
  (if (or (= i 0) (> i *mc-argc*))
      -1
      (let ((at (nt-ptr (+ *mc-argv* (* (mc-word-bytes) (- i 1))))))
        (declare (type u64 at))
        (cond ((or (= n 0) (= at 0)) 0)
              ((= *mc-arg-wide* 1)
               (let ((k (min n (w32-wlen at #x8000)))) (declare (type u32 k)) (guest-move ea at (* 2 k)) (sext 32 k)))
              ((> at #xFFFFFFFF) 0)
              (t (let ((k (min n (w32-alen at #x8000))))
                   (declare (type u32 k))
                   ;; no text has more units than bytes
                   (os.clr::utf8-decode (wrap 32 at) k ea)
                   (sext 32 (os.clr::utf8-unit-count (wrap 32 at) k))))))))

;;; ---- hostfxr.dll ----------------------------------------------------------------------------------------------

(defconstant +hx-invalid-arg+ #x80008081)         ; InvalidArgFailure, and the others of .NET's error_codes.h
(defconstant +hx-not-runnable+ #x80008094)        ; AppArgNotRunnable
(defconstant +hx-failed+ #x80008097)              ; HostApiFailed
(defconstant +hx-invalid-state+ #x800080A3)       ; HostInvalidState
(defconstant +hx-unsupported+ #x800080A6)         ; HostApiUnsupportedScenario

;; a context: its magic, the program's path (0: none), its arguments' count and table
(defconstant +hx-magic+ #x52584648)

(defun mc-fxr-delegate (type out)
  "the function that hostfxr_get_runtime_delegate gives for TYPE (hostfxr.h: 5 load_assembly_and_get_function_pointer,
   6 get_function_pointer, 7 load_assembly)"
  (declare (type u32 type) (type u64 out))
  (let ((p (cond ((= type 5) (mc-thunk "hostfxr.dll" "$fxr$load_assembly_and_get_function_pointer"))
                 ((= type 6) (mc-thunk "hostfxr.dll" "$fxr$get_function_pointer"))
                 ((= type 7) (mc-thunk "hostfxr.dll" "$fxr$load_assembly"))
                 (t 0))))
    (declare (type u64 p))
    (cond ((= out 0) +hx-invalid-arg+)
          ((= p 0) (say 0 "cil: refused: the runtime delegate of the type " (udec type)) +hx-unsupported+)
          (t (nt-set-ptr out p) 0))))

(defun mc-fxr-method (md type-name method delegate-type out)
  "the native code for a method by name, at OUT -> an HRESULT. DELEGATE-TYPE: -1 UNMANAGEDCALLERSONLY_METHOD, 0 the
   component entry point int(void*, int), else a delegate's name, whose types must be the same in native code"
  (declare (type u32 md) (type u64 type-name method delegate-type out))
  (if (or (= type-name 0) (= method 0) (= out 0))
      +hr-e-invalidarg+
      (let* ((name (mc-narrow type-name)) (m (cil-host-method md name (mc-narrow method)))
             (only (if (= (wrap 32 (+ delegate-type 1)) 0) 1 0)) (p (cil-host-thunk m only)))
        (declare (type u32 name m only p))
        (cond ((= m 0) #x80131513)                ; COR_E_MISSINGMETHOD (CoreCLR corerror.h)
              ((= p 0) +hr-e-fail+)
              (t (nt-set-ptr out p) 0)))))

(defun mc-fxr-run (path)
  (declare (type u32 path))
  (if (= (mem-read 8 path) 0) +hx-not-runnable+ (cil-host-run path)))

(defun cil-hostfxr (what a b c d)
  (declare (type u32 what) (type u64 a b c d) (ignore d))
  (setq *mc-bad* 0)
  (sext 32
   (wrap 32
    (if (= (mc-scratch-ready) 0)
        +hx-failed+
        (let ((w (mc-word-bytes)))
          (declare (type u32 w))
          (cond
            ((= what +fx-main+)
             ;; (argc, argv, the program's path or 0)
             (let ((skip (if (= c 0) 2 1)))
               (declare (type u32 skip))
               (if (or (= b 0) (< a skip))
                   +hx-invalid-arg+
                   (let ((path (mc-narrow (if (= c 0) (nt-ptr (+ b w)) c))))
                     (declare (type u32 path))
                     (mc-host-args (wrap 32 (- a skip)) (+ b (* w skip)) 1)
                     (mc-fxr-run path)))))
            ((= what +fx-init+)
             (let ((h (mc-new 32)))
               (declare (type u32 h))
               (cond ((= c 0) +hx-invalid-arg+)
                     ((= h 0) +hx-failed+)
                     (t (mc-set h 0 +hx-magic+)
                        (when (and (> a 0) (/= b 0))
                          (mc-set h 4 (mc-narrow (nt-ptr b)))
                          (mc-set h 8 (wrap 32 (- a 1)))
                          (mem-write 64 (+ h 16) (+ b w) :le))
                        (nt-set-ptr c h)
                        0))))
            ((= what +fx-load-get+) (mc-fxr-method (cil-host-module (mc-narrow a)) b c *fxr-type* *fxr-out*))
            ((= what +fx-get+)
             ;; the type's name must say its assembly ([MSDOCS], get_function_pointer)
             (let* ((name (mc-narrow b)) (k 0))
               (declare (type u32 name k))
               (loop while (and (/= (mem-read 8 (+ name k)) 0) (/= (mem-read 8 (+ name k)) 44)) do (setq k (+ k 1)))
               (if (= (mem-read 8 (+ name k)) 0)
                   (progn (say 0 "cil: refused: get_function_pointer of a type with no assembly") +hr-e-invalidarg+)
                   (progn (setq k (+ k 1))
                          (loop while (= (mem-read 8 (+ name k)) 32) do (setq k (+ k 1)))
                          (mc-fxr-method (cil-host-assembly (+ name k)) b c *fxr-type* *fxr-out*)))))
            ((= what +fx-load+) (if (= (cil-host-module (mc-narrow a)) 0) #x80070002 0))
            ((= what +fx-other+) (say 0 "cil: refused: a function of hostfxr with no runtime to ask") +hx-unsupported+)
            ;; the rest take a context
            ((or (= a 0) (/= (mem-read 32 a :le) +hx-magic+)) +hx-invalid-arg+)
            ((= what +fx-run+)
             (let ((path (mem-read 32 (+ a 4) :le)))
               (declare (type u32 path))
               (if (= path 0)
                   +hx-invalid-state+
                   (progn (mc-host-args (mem-read 32 (+ a 8) :le) (mem-read 64 (+ a 16) :le) 1)
                          (mc-fxr-run path)))))
            ((= what +fx-delegate+) (mc-fxr-delegate (wrap 32 b) c))
            ((= what +fx-close+) (mem-write 32 a 0 :le) 0)
            (t +hx-invalid-arg+)))))))

;;; ---- coreclr.dll ----------------------------------------------------------------------------------------------

(defun cil-coreclr (what a b c d)
  (declare (type u32 what) (type u64 a b c d))
  (setq *mc-bad* 0)
  (sext 32
   (wrap 32
    (cond
      ((= (mc-scratch-ready) 0) +hr-e-outofmemory+)
      ((= what +cc-initialize+)
       (cond ((or (= a 0) (= b 0)) +hr-e-invalidarg+)
             ((= (mc-enter) 0) +hr-e-fail+)
             (t (nt-set-ptr a *mc-scratch*)        ; a handle that is not 0: the runtime is one
                (mem-write 32 b 1 :le)             ; the one application domain
                0)))
      ((= what +cc-shutdown+) (when (/= b 0) (mem-write 32 b 0 :le)) 0)
      ((= what +cc-delegate+)
       (if (or (= a 0) (= b 0) (= c 0) (= d 0) (> (logior a b c) #xFFFFFFFF))
           +hr-e-invalidarg+
           (let* ((m (cil-host-method (cil-host-assembly (wrap 32 a)) (wrap 32 b) (wrap 32 c))) (p (cil-host-thunk m 0)))
             (declare (type u32 m p))
             (cond ((= m 0) #x80131513) ((= p 0) +hr-e-fail+) (t (nt-set-ptr d p) 0)))))
      ((= what +cc-execute+)
       (if (or (= c 0) (> c #xFFFFFFFF) (= d 0))
           +hr-e-invalidarg+
           (progn (mc-host-args (wrap 32 a) b 0)
                  (let ((code (cil-host-run (wrap 32 c))))
                    (declare (type u32 code))
                    (mem-write 32 d code :le)
                    (if (= *mc-bad* 0) 0 +hr-e-fail+)))))
      ((= what +cc-writer+) 0)
      (t +hr-e-notimpl+)))))

(defun mc-host-reset ()
  (setq *mc-argc* 0 *mc-argv* 0 *mc-arg-wide* 0)
  (dotimes (i 8) (setf (aref *mc-cor-objects* i) 0))
  nil)
