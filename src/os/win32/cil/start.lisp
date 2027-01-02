;;;; start.lisp - managed code begins: the class library's memory, a program's Main, a DLL's attach, the host's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; mscoree.dll's _CorExeMain and _CorDllMain come here (dll/mscoree.lisp), with the process's loader, memory and
;;;; threads as they are for any program. The managed code of a process runs on one NT thread, the first that enters it:
;;;; the interpreter's calls and the native calls nest on the one host stack, so a second thread's frames cannot lie
;;;; between them. Another thread that enters is refused by name, and so is System.Threading.Thread.Start.

(in-package :os.win32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (= (isa.cil:cil-ptr-bytes) (nt-word-bytes))
    (error "CIL model pointer width (~D bytes) does not match NT word width (~D bytes)"
           (isa.cil:cil-ptr-bytes) (nt-word-bytes))))

(defun mc-tables-reset ()
  (setq *mc-rv-n* 0 *mc-in* 0 *mc-in-sp* 0 *mc-na* 0 *mc-na-n* 0)
  (dotimes (i +mc-thunks+) (setf (aref *mc-rv-kind* i) 0 (aref *mc-rv-mth* i) 0 (aref *mc-rv-root* i) 0))
  (dotimes (i 256) (setf (aref *mc-calli-key* i) 0 (aref *mc-calli-sig* i) 0 (aref *mc-calli-types* i) 0))
  (mc-com-reset)
  (mc-host-reset)
  nil)

(defun mc-start ()
  "the class library and the heap in memory of the process -> 1, or 0 (said)"
  (when (= (mc-scratch-ready) 0) (return-from mc-start 0))
  (let ((heap (vm-alloc +mc-heap-bytes+)) (locals (mc-new +mc-local-bytes+)) (cpu *mc-cpu*))
    (declare (type u64 heap) (type u32 locals) (type isa.cil:cil cpu))
    (when (or (= heap 0) (> (+ heap +mc-heap-bytes+) #xFFFFFFFF) (= locals 0))
      (return-from mc-start (mc-refuse "no memory below 4 GiB for the managed heap")))
    (isa.cil:cil-reset cpu)
    (setf (isa.cil:cil-lmem cpu) locals (isa.cil:cil-lend cpu) (+ locals +mc-local-bytes+))
    (when (= (os.clr:clr-start cpu (wrap 32 heap) (wrap 32 (+ heap +mc-heap-bytes+))) 0)
      (return-from mc-start (mc-refuse "the class library does not start in " (udec +mc-heap-bytes+) " bytes")))
    (setq *mc-started* 1)
    1))

(defun mc-enter ()
  "managed code may run on the thread at work -> 1, or 0 (said)"
  (let ((me (+ *thr-cur* 1)))
    (declare (type u32 me))
    (cond ((and (/= *mc-owner-thread* 0) (/= *mc-owner-thread* me))
           (mc-refuse "managed code on the thread " (udec *thr-cur*) ": it runs on thread " (udec (- *mc-owner-thread* 1)) " alone"))
          ((= *mc-started* 1) 1)
          (t (setq *mc-owner-thread* me)
             (mc-start)))))

(defun mc-module-run (md)
  "the module's fixups and its initializer, once (II.10.5.3.1: the .cctor of <Module>, row 1) -> 1, or 0"
  (declare (type u32 md))
  (when (= (mc-fixups md) 0) (return-from mc-module-run 0))
  (when (= (mc-w md +md-ran+) 1) (return-from mc-module-run 1))
  (mc-set md +md-ran+ 1)
  (let* ((type (mc-typedef md 1)) (name (literal-at (+ *mc-scratch* +mc-s-name+) ".cctor")) (m 0))
    (declare (type u32 type name m))
    (when (or (= type 0) (= (mc-settle type) 0)) (return-from mc-module-run 0))
    (dotimes (i (mc-w type +typ-n-methods+))
      (let ((x (mc-nth (mc-w type +typ-methods+) i))) (declare (type u32 x)) (when (mc-str= (mc-w x +mm-name+) name) (setq m x))))
    (cond
      ((= m 0) 1)
      ((or (= (mc-prepare m) 0) (= (mc-settle-all) 0)) 0)
      (t (isa.cil:cil-invoke *mc-cpu* m)))))

(defun mc-args-push ()
  "push Main's argument: the command line's words after the program's name -> 1, or 0"
  (let* ((cpu *mc-cpu*) (at (+ *mc-scratch* +mc-s-text+)) (n 0) (type (os.clr:clr-array-of cpu (mc-prim +et-string+))) (a 0) (w (mc-word-bytes)))
    (declare (type isa.cil:cil cpu) (type u32 at n type a w))
    (loop while (>= (os.clr:clr-os-arg (+ n 1) at 0) 0) do (setq n (+ n 1)))
    (setq a (wrap 32 (isa.cil:cil-alloc-object cpu type (+ +obj-header+ (* w n)) n)))
    (when (= a 0) (return-from mc-args-push 0))
    (mc-push a +k-ref+)
    (dotimes (i n)
      (let* ((k (os.clr:clr-os-arg (+ i 1) at #x4000)) (s (os.clr:clr-string-new cpu at (wrap 32 (max k 0)))))
        (declare (type s32 k) (type u32 s))
        (when (= s 0) (return-from mc-args-push 0))
        (nt-set-ptr (+ a +obj-header+ (* w i)) s)))
    1))

(defun mc-main (md)
  "run the program of the module MD from its entry point (II.15.4.1.2) -> its exit code; the process may have ended"
  (declare (type u32 md))
  (let ((token (guest-ref cor20 entry (cli-word md +cli-ix-cor+))) (m 0) (code 0) (ok 0))
    (declare (type u32 token m code ok))
    (cond ((or (mc-flag-p (mc-cor-flags md) +cor-native-entry+) (/= (ash token -24) #x06))
           (mc-refuse "the entry point " (hex token 8) " (native code, or another file of the assembly)"))
          ((= (mc-module-run md) 0) nil)
          (t (setq m (mc-resolve md token 0 0))
             (cond ((= m 0) nil)
                   ((> (mc-w m +mth-nargs+) 1) (mc-refuse "an entry point with " (udec (mc-w m +mth-nargs+)) " arguments"))
                   ((and (= (mc-w m +mth-nargs+) 1) (= (mc-args-push) 0)) nil)
                   (t (setq ok (isa.cil:cil-invoke *mc-cpu* m))
                      (when (and (= ok 1) (= (mc-w m +mth-ret-kind+) +ret-val+))
                        (setf (mc-cpu-sp) (wrap 16 (- (mc-cpu-sp) 1)))
                        (setq code (wrap 32 (mc-slot (mc-cpu-sp)))))))))
    (cond ((/= *cpu-stopped* 0) nil)
          ((= ok 1) (os.clr:clr-exit-finalizers *mc-cpu*))
          ((mc-pending-p) (mc-uncaught))
          (t (mc-stop)))
    code))

;;; ---- mscoree.dll's two (dll/mscoree.lisp) ------------------------------------------------------------------

(defun cil-exe-main ()
  "_CorExeMain: the program of the process's first image runs, and the process ends with its result"
  (let ((md (aref *mc-module-of* 0)))
    (declare (type u32 md))
    (setq *mc-bad* 0)
    (if (or (= md 0) (= (mc-enter) 0))
        (progn (when (= md 0) (say 0 "cil: _CorExeMain in a process whose program is not managed")) (w32-exit 1))
        (let ((code (mc-main md)))
          (declare (type u32 code))
          (when (= *cpu-stopped* 0) (w32-exit code)))))
  nil)

(defun cil-dll-main (base reason reserved)
  "_CorDllMain of the image at BASE: at DLL_PROCESS_ATTACH (1) its fixups and initializer, and a mixed image's own
   entry, an RVA in the CLI header (II.25.3.3.1, NATIVE_ENTRYPOINT) -> TRUE, or FALSE"
  (declare (type u64 base reserved) (type u32 reason))
  (let* ((i (mc-pe-module-of base)) (md (if (< i 0) 0 (aref *mc-module-of* i))) (native 0))
    (declare (type (signed-byte 32) i) (type u32 md native))
    (setq *mc-bad* 0)
    (when (= md 0) (return-from cil-dll-main 0))
    (when (= reason 1)
      (when (= (mc-enter) 0) (return-from cil-dll-main 0))
      (when (= (mc-module-run md) 0)
        (when (and (= *cpu-stopped* 0) (mc-pending-p)) (mc-uncaught))
        (return-from cil-dll-main 0)))
    (when (mc-flag-p (mc-cor-flags md) +cor-native-entry+)
      (setq native (guest-ref cor20 entry (cli-word md +cli-ix-cor+))))
    (if (= native 0) 1 (wrap 32 (guest-call (+ base native) base reason reserved 0)))))

;;; ---- a host's calls: methods by name (dll/mscoree.lisp, hostfxr.lisp, coreclr.lisp) -------------------------

(defun cil-host-module (path)
  "the managed module of the file whose NUL-ended 8-bit name is at PATH, loaded as LoadLibrary does -> its record, or 0"
  (declare (type u32 path))
  (setq *mc-bad* 0)
  (when (= (mc-enter) 0) (return-from cil-host-module 0))
  (let* ((m (mc-pe-module-of (kb-find-or-vdll-a path 1))) (md (if (< m 0) 0 (aref *mc-module-of* m))))
    (declare (type (signed-byte 32) m) (type u32 md))
    (when (= md 0) (return-from cil-host-module (mc-refuse "no managed assembly " (mc-name-text path))))
    (if (= (mc-module-run md) 0) 0 md)))

(defun cil-host-assembly (name)
  "the module of the assembly whose name, NUL-ended, may have a version and more after a comma -> its record, or 0"
  (declare (type u32 name))
  (setq *mc-bad* 0)
  (when (= (mc-enter) 0) (return-from cil-host-assembly 0))
  (let ((at (mc-new 256)) (n 0))
    (declare (type u32 at n))
    (when (= at 0) (return-from cil-host-assembly 0))
    (loop while (and (< n 250) (/= (mem-read 8 (+ name n)) 0) (/= (mem-read 8 (+ name n)) 44))
          do (mem-write 8 (+ at n) (mem-read 8 (+ name n))) (setq n (+ n 1)))
    (let ((md (mc-assembly at)))
      (declare (type u32 md))
      (if (or (= md 0) (= (mc-module-run md) 0)) 0 md))))

(defun cil-host-method (md type-name method-name)
  "the static method of MD's type, named Namespace.Type with what may follow a comma (the assembly) -> its record, or 0"
  (declare (type u32 md type-name method-name))
  (let ((at (mc-new 512)) (n 0) (dot 0) (row 0) (m 0))
    (declare (type u32 at n dot row m))
    (when (or (= md 0) (= at 0)) (return-from cil-host-method 0))
    ;; at 0 the namespace, at 256 the name
    (loop while (and (< n 250) (/= (mem-read 8 (+ type-name n)) 0) (/= (mem-read 8 (+ type-name n)) 44))
          do (when (= (mem-read 8 (+ type-name n)) 46) (setq dot (+ n 1)))
             (setq n (+ n 1)))
    (when (> dot 1) (guest-move at type-name (- dot 1)))
    (guest-move (+ at 256) (+ type-name dot) (- n dot))
    (setq row (mc-typedef-named md at (+ at 256) 0))
    (when (= row 0) (return-from cil-host-method (mc-refuse "no type " (mc-name-text type-name) " for the host")))
    (let ((type (mc-typedef md row)))
      (declare (type u32 type))
      (when (or (= type 0) (= (mc-settle type) 0)) (return-from cil-host-method 0))
      (dotimes (i (mc-w type +typ-n-methods+))
        (let ((x (mc-nth (mc-w type +typ-methods+) i)))
          (declare (type u32 x))
          (when (and (= m 0) (mc-flag-p (mc-w x +mth-flags+) +mthf-static+) (mc-str= (mc-w x +mm-name+) method-name)) (setq m x)))))
    (cond ((= m 0) (mc-refuse "no static method " (mc-name-text method-name) " for the host"))
          ((or (= (mc-prepare m) 0) (= (mc-settle-all) 0)) 0)
          (t m))))

(defun cil-host-thunk (m only)
  "the native code that calls M. With ONLY 1 the method must be UnmanagedCallersOnly; with 0 it has the default
   component entry point's or a delegate's signature, of types that are the same in native code -> its address, or 0"
  (declare (type u32 m only))
  (cond ((= m 0) 0)
        ((and (= only 1) (not (mc-flag-p (mc-w m +mth-flags+) +mthf-unmanaged+)))
         (mc-refuse (mc-name-text (mc-w m +mm-name+)) " is not UnmanagedCallersOnly"))
        (t (mc-reverse-of m))))

(defun cil-host-run (path)
  "coreclr_execute_assembly, hostfxr_run_app: the program of the managed file at PATH -> its exit code, or 80131500h's
   low bits after a refusal; the process may have ended"
  (declare (type u32 path))
  (let ((md (cil-host-module path)))
    (declare (type u32 md))
    (if (= md 0) #x80131500 (mc-main md))))

(defun cil-host-string-call (m text result)
  "ICLRRuntimeHost::ExecuteInDefaultAppDomain's call: int M(String) with the UTF-16 TEXT, its int at RESULT -> an HRESULT"
  (declare (type u32 m) (type u64 text result))
  (when (= m 0) (return-from cil-host-string-call #x80131513))      ; COR_E_MISSINGMETHOD (CoreCLR corerror.h)
  (when (or (/= (mc-w m +mth-nargs+) 1) (/= (mc-w m +mth-ret-kind+) +ret-val+))
    (return-from cil-host-string-call #x80131513))
  (let ((s (mc-string-in text +way-wide+ 0)) (r 0))
    (declare (type u32 s r))
    (mc-push s +k-ref+)
    (setq r (isa.cil:cil-invoke *mc-cpu* m))
    (cond ((= r 1)
           (setf (mc-cpu-sp) (wrap 16 (- (mc-cpu-sp) 1)))
           (when (/= result 0) (mem-write 32 result (wrap 32 (mc-slot (mc-cpu-sp))) :le))
           0)
          ((/= *cpu-stopped* 0) 0)
          (t (mc-hresult)))))

;;; ---- what src/isa/cil and src/os/clr ask of the system -------------------------------------------------------

(defun isa.cil:cil-unhandled (cpu obj)
  "nothing yet: the frames unwind, and who called CIL-INVOKE has the exception (MC-MAIN, CIL-REVERSE-ENTER)"
  (declare (type isa.cil:cil cpu) (type (unsigned-byte 64) obj) (ignore cpu obj))
  nil)

(defun os.clr:clr-os-write (stream ea n)
  (declare (type u32 stream ea n))
  (let ((io (+ *mc-scratch* +mc-s-io+)))
    (if (/= (kb-write-file (kb-get-std-handle (if (= stream 2) #xFFFFFFF4 #xFFFFFFF5)) ea n io 0) 0) 1 0)))

(defun os.clr:clr-os-read (ea n)
  (declare (type u32 ea n))
  (let ((io (+ *mc-scratch* +mc-s-io+)))
    ;; a closed pipe is the input's end
    (if (/= (kb-read-file (kb-get-std-handle #xFFFFFFF6) ea n io 0) 0) (sext 32 (mem-read 32 io :le)) 0)))

(defun os.clr:clr-os-utc-ticks ()
  ;; a FILETIME counts from 1601-01-01: 584388 days after 0001-01-01 in the Gregorian calendar
  (wrap 64 (+ (nt-system-time) (* 584388 864000000000))))

(defun os.clr:clr-os-tick-usec () (w32-usec))

(defun os.clr:clr-os-exit (code)
  (declare (type s32 code))
  (w32-exit (wrap 32 code))
  (setf (isa.cil:cil-halt *mc-cpu*) isa.cil:+halt-return+)
  1)

(defun mc-command-line ()
  "the process parameters' CommandLine, NUL-ended (nt/process.lisp)"
  (nt-ptr (+ +params-base+ (nt-at :params :command-line) (nt-at :ustr :buffer))))

(defun os.clr:clr-os-arg (i ea n)
  "the words of the command line, split as CommandLineToArgvW does (dll/shell32.lisp has the rules)"
  (declare (type u32 i ea n))
  (when (/= *mc-argv* 0) (return-from os.clr:clr-os-arg (mc-host-arg i ea n)))
  (let* ((line (mc-command-line)) (packed (if (= line 0) 0 (sh32-cmdline-parse line 0 0 0))) (argc (wrap 32 (ash packed -32)))
         (chars (wrap 32 packed)) (sp (cpu-sp)) (r -1))
    (declare (type u64 line packed sp) (type u32 argc chars) (type s32 r))
    (when (and (< i argc) (< chars #x8000))
      (let* ((text (mc-stack-room (* 2 (+ chars 2)))) (table (mc-stack-room (* 8 (+ argc 1)))))
        (declare (type u64 text table))
        (sh32-cmdline-parse line 1 table text)
        ;; Gap: the table's entries are 8 bytes, which SH32-CMDLINE-PARSE writes for every target. Wanted: the
        ;; target's pointer there (dll/shell32.lisp)
        (let* ((at (mem-read 64 (+ table (* 8 i)) :le)) (k (w32-wlen at #x8000)))
          (declare (type u64 at) (type u32 k))
          (guest-move ea at (* 2 (min k n)))
          (setq r (sext 32 (if (= n 0) 0 (min k n)))))))
    (cpu-set-sp sp)
    r))

(defun os.clr:clr-os-env (name units ea n)
  (declare (type u32 name units ea n))
  (let* ((sp (cpu-sp)) (at (mc-stack-room (* 2 (+ units 1)))) (r 0))
    (declare (type u64 sp at) (type u32 r))
    (guest-move at name (* 2 units))
    (setq r (kb-get-env-w at ea n))
    (cpu-set-sp sp)
    ;; ERROR_ENVVAR_NOT_FOUND 203; with too little room the size is the answer, the NUL counted
    (cond ((and (= r 0) (= (w32-get-last-error) 203)) -1)
          ((and (> r 0) (>= r n)) (sext 32 (wrap 32 (- r 1))))
          (t (sext 32 r)))))

(defun os.clr:clr-os-self () 0)
(defun os.clr:clr-os-thread-start (thread-object)
  (declare (type u32 thread-object) (ignore thread-object))
  (say 0 "cil: refused: a second managed thread (README.md)")
  -1)
(defun os.clr:clr-os-pause (usec)
  "the one managed thread has nothing to wait for but the clock; other NT threads do not run meanwhile"
  (declare (type u64 usec) (ignore usec))
  0)

(defun os.clr:clr-os-file-open (path units mode)
  "GENERIC_READ 80000000h and OPEN_EXISTING 3; GENERIC_WRITE 40000000h with CREATE_ALWAYS 2 or OPEN_ALWAYS 4
   ([WINESRC] include/winnt.h, include/winbase.h)"
  (declare (type u32 path units mode))
  (let* ((sp (cpu-sp)) (at (mc-stack-room (* 2 (+ units 1)))) (h 0))
    (declare (type u64 sp at h))
    (guest-move at path (* 2 units))
    (setq h (kb-create-file-w at (if (= mode 0) #x80000000 #x40000000) 1 (case mode
                                                                           (0 3)
                                                                           (1 2)
                                                                           (t 4)) #x80))
    (cpu-set-sp sp)
    (cond ((> h #x7FFFFFFF) (if (<= 2 (w32-get-last-error) 3) -1 -2))
          (t (when (= mode 2) (kb-set-file-pointer-ex h 0 0 2))
             (sext 32 (wrap 32 h))))))

(defun os.clr:clr-os-file-size (h)
  (declare (type s32 h))
  (let ((io (+ *mc-scratch* +mc-s-io+)))
    (if (/= (kb-get-file-size-ex (wrap 32 h) io) 0) (sext 64 (mem-read 64 io :le)) -1)))

(defun os.clr:clr-os-file-read (h off ea n)
  (declare (type s32 h) (type u64 off) (type u32 ea n))
  (let ((io (+ *mc-scratch* +mc-s-io+)))
    (if (and (/= (kb-set-file-pointer-ex (wrap 32 h) (sext 64 off) 0 0) 0) (/= (kb-read-file (wrap 32 h) ea n io 0) 0))
        (sext 32 (mem-read 32 io :le))
        ;; ERROR_HANDLE_EOF 38
        (if (= (w32-get-last-error) 38) 0 -1))))

(defun os.clr:clr-os-file-write (h ea n)
  (declare (type s32 h) (type u32 ea n))
  (let ((io (+ *mc-scratch* +mc-s-io+)))
    (if (/= (kb-write-file (wrap 32 h) ea n io 0) 0) (sext 32 (mem-read 32 io :le)) -1)))

(defun os.clr:clr-os-file-close (h)
  (declare (type s32 h))
  (kb-close-handle (wrap 32 h))
  nil)
