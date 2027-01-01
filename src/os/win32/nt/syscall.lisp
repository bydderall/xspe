;;;; syscall.lisp - Wine's system calls: the numbers of an overriding ntdll.dll and win32u.dll, one thunk.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wine's ntdll.dll and win32u.dll (README.md, start B) make each Nt*, NtUser* and NtGdi* export a
;;;; stub ([WINESRC] include/wine/asm.h, __ASM_SYSCALL_FUNC, x86-64):
;;;;
;;;;     4C 8B D1        mov r10, rcx
;;;;     B8 nn nn nn nn  mov eax, N
;;;;     F6 04 25 08 03 FE 7F 01   test byte [7FFE0308h], 1
;;;;     75 03           jne +3
;;;;     0F 05 C3        syscall; ret
;;;;     ...             call [7FFE1000h]; ret
;;;;
;;;; KUSER_SHARED_DATA+308h bit 0 set, and the syscall thunk's address at 7FFE1000h: every system call
;;;; lands on the one thunk with its number in EAX, its first argument in R10, the others in RDX, R8, R9
;;;; and on the stack 30h above RSP (the stub's return address is one more than a call's).
;;;;
;;;; The numbers are read from the stubs of the DLL loaded (SYSCALL-SCAN), not from a Wine tree: they are
;;;; given by Wine's build, and the DLL is what runs. A number's function is the virtual DLL's function of
;;;; the export's name (dll/ntdll.lisp, dll/win32u.lisp): one body for a virtual ntdll's export and for the
;;;; system call of that name. A number with no body is said by name once and returns
;;;; STATUS_NOT_IMPLEMENTED (C0000002h), never STATUS_SUCCESS.
;;;;
;;;; __wine_unix_call_dispatcher (ntdll's data export, [WINESRC] dlls/ntdll/unix/loader.c,
;;;; load_ntdll_functions) gets the unix-call thunk: (handle, code, args) -> NTSTATUS, the handle a Unix
;;;; library's (__wine_unixlib_handle for ntdll's own). No Unix library is described yet: a call is said
;;;; once a (handle, code) and returns STATUS_NOT_IMPLEMENTED.

;;;;
;;;; The stub above is x64's. The other targets' (the same macro; the target's :syscall :stub, target.lisp) call the
;;;; address in ntdll's __wine_syscall_dispatcher, the syscall thunk's, with the number in
;;;;   x86     EAX: B8 N, BA __wine_syscall, FF D2, C2 n; or E8 0, 58, 8B 90 disp32, B8 N, FF D2, C2 n in a
;;;;           position-independent one. The arguments are 8 above ESP (two return addresses);
;;;;   arm64   X8: MOVZ X8, #N; MOV X9, X30; LDR X16, 1f; LDR X16, [X16]; BLR X16; RET. The arguments are where a
;;;;           call has them, X9 the caller's return address: the call returns there.
;;;; A target whose :syscall is refused stops the build here with the reason.

(in-package :os.win32)

(defconstant +syscall-max+ #x2000 "the numbers: ntdll's from 0, win32u's from 1000h")
(defconstant +status-not-implemented+ #xC0000002)
(defconstant +ntdll-unixlib+ 1 "__wine_unixlib_handle of ntdll.dll")
(defconstant +unixlib-base+ #x100 "the Unix library handle of module M: +UNIXLIB-BASE+ + M")

(declaim (type (simple-array u32 (#.+syscall-max+)) *sys-fn* *sys-calls*)
         (type u32 *sys-count* *unix-said*))
(defparameter *sys-fn* (make-array +syscall-max+ :element-type 'u32 :initial-element 0))     ; index + 1, 0: none
(defparameter *sys-calls* (make-array +syscall-max+ :element-type 'u32 :initial-element 0))
(defparameter *sys-count* 0)       ; the numbers read
(defparameter *unix-said* 0)

(defun syscall-reset ()
  (dotimes (i +syscall-max+) (setf (aref *sys-fn* i) 0 (aref *sys-calls* i) 0))
  (setq *sys-count* 0 *unix-said* 0)
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((sys (nt-get (nt-target-name) :syscall)))
    (when (eq (first sys) :refused) (error "win32: the NT target ~S has no system calls: ~A" (nt-target-name) (second sys)))))

(defun syscall-stub-number (a)
  "the system call number of the stub at A (the header's bytes), #xFFFFFFFF when A is not one"
  (declare (type u64 a))
  (nt-case
   (:x64 (if (and (= (mem-read 8 a) #x4C) (= (mem-read 8 (+ a 1)) #x8B) (= (mem-read 8 (+ a 2)) #xD1)
                  (= (mem-read 8 (+ a 3)) #xB8))
             (mem-read 32 (+ a 4) :le)
             #xFFFFFFFF))
   (:x86 (cond ((and (= (mem-read 8 a) #xB8) (= (mem-read 8 (+ a 5)) #xBA) (= (mem-read 16 (+ a 10) :le) #xD2FF))
                (mem-read 32 (+ a 1) :le))
               ((and (= (mem-read 8 a) #xE8) (= (mem-read 32 (+ a 1) :le) 0) (= (mem-read 8 (+ a 5)) #x58)
                     (= (mem-read 16 (+ a 6) :le) #x908B) (= (mem-read 8 (+ a 12)) #xB8)
                     (= (mem-read 16 (+ a 17) :le) #xD2FF))
                (mem-read 32 (+ a 13) :le))
               (t #xFFFFFFFF)))
   ;; MOVZ X8, #imm16 is D2800008h + imm16 << 5; MOV X9, X30 is AA1E03E9h ([ARMARM] C6.2, MOVZ and ORR)
   (:arm64 (let ((m (mem-read 32 a :le)))
             (declare (type u32 m))
             (if (and (= (logand m #xFFE0001F) #xD2800008) (= (mem-read 32 (+ a 4) :le) #xAA1E03E9)
                      (= (mem-read 32 (+ a 16) :le) #xD63F0200))
                 (ldb (byte 16 5) m)
                 #xFFFFFFFF)))))

(defmacro syscall-reg () "the register the stub puts the number in" `(cpu-reg (nt-fact :syscall :number)))
(defmacro syscall-arg (i)
  "argument I (0 to 3) at the syscall thunk's entry, before the registers are put where a call has them"
  (ecase (nt-target-name)
    (:x64 (nth i '((gpr 10) (gpr 2) (gpr 8) (gpr 9))))
    (:x86 `(mem-read 32 (+ (cpu-sp) ,(+ 8 (* 4 i))) :le))
    (:arm64 `(cpu-reg ,i))))

(defun syscall-scan (m)
  "the system call stubs module M exports (an overriding ntdll.dll or win32u.dll): each number bound to the
   virtual DLL's function of its export's name -> the count of numbers read"
  (declare (type u32 m))
  (let* ((base (aref *mod-base* m)) (rva (dir-rva m +dir-export+)) (d (+ base rva))
         (dllh (aref *mod-key* m)) (dll (aref *mod-name* m)) (got 0))
    (declare (type u32 got))
    (when (/= (dir-size m +dir-export+) 0)
      (dotimes (i (guest-ref pe-export nnames d))
        (let* ((s (+ base (mem-read 32 (+ base (guest-ref pe-export names d) (* 4 i)) :le)))
               (o (mem-read 16 (+ base (guest-ref pe-export ordinals d) (* 2 i)) :le))
               (f (mem-read 32 (+ base (guest-ref pe-export funcs d) (* 4 o)) :le))
               (n (if (= f 0) #xFFFFFFFF (syscall-stub-number (+ base f)))))
          (when (< n +syscall-max+)
            (let ((k (hle-resolve (name-hash dllh s (cstr-len s 256)))))
              (setq got (+ got 1))
              ;; Nt* and Zw* name one stub: the name whose function has a body keeps the number
              (when (and (>= k 0) (or (= (aref *sys-fn* n) 0) (< k w32-body-count)))
                (hle-bound (wrap 32 k) dll s 0)
                (setf (aref *sys-fn* n) (wrap 32 (+ k 1)))))))))
    (setq *sys-count* (+ *sys-count* got))
    (say 1 "win32: " (udec got) " system calls of " (text dll (cstr-len dll 256)))
    got))

(declaim (type u32 *sys-trace*))
(defparameter *sys-trace* 0 "1: each system call is said with its arguments and result (--log 3, main.lisp)")

(defun syscall-say (n fn a1 a2 a3 a4)
  "the trace line of system call N (function FN, index+1) whose first arguments were A1..A4, its result in RAX"
  (declare (type u32 n fn) (type u64 a1 a2 a3 a4))
  (say-on 0 "win32: [" (hex *thr-current-id* 1) "] ")
  (if (> fn 0) (hle-name (- fn 1)) (say-on 0 "#" (hex n 1)))
  (say 0 " (" (hex a1 1) ", " (hex a2 1) ", " (hex a3 1) ", " (hex a4 1) ") -> " (hex (wrap 32 (cpu-ret)) 8)))

(defun syscall-call ()
  "the syscall thunk: the function of the number in the target's register, its arguments where a call would have them"
  (let* ((n (wrap 32 (syscall-reg))) (fn (if (< n +syscall-max+) (aref *sys-fn* n) 0)))
    (declare (type u32 fn))
    (when (< n +syscall-max+) (setf (aref *sys-calls* n) (wrap 32 (+ (aref *sys-calls* n) 1))))
    (cond ((and (> fn 0) (<= fn w32-body-count))
           (let ((a1 (syscall-arg 0)) (a2 (syscall-arg 1)) (a3 (syscall-arg 2)) (a4 (syscall-arg 3)))
             (nt-case (:x64 (setf (gpr 1) (gpr 10))) (:arm64 (cpu-set-reg 30 (cpu-reg 9))) (t nil))
             ;; the stub's own return address is passed over
             (nt-case ((:x64 :x86) (cpu-set-sp (wrap 64 (+ (cpu-sp) (nt-fact-word-bytes))))) (t nil))
             (setq *sys-in* 1)
             (hle-call (- fn 1))
             (setq *sys-in* 0)
             (ucb-begin)                 ; the program's procedures that the call has messages for (nt/ucb.lisp)
             (when (= *sys-trace* 1) (syscall-say n fn a1 a2 a3 a4)))
           ;; the stack pointer back, unless the body set the registers itself (NtContinue); a call that blocked is
           ;; made again from the thunk (thread.lisp), with the registers it came with. x86's stub pops the arguments
           (nt-case ((:x64 :x86)
                     (when (or (= *cpu-rip-set* 0) (= *thr-switch-pending* 1))
                       (cpu-set-sp (wrap 64 (- (cpu-sp) (nt-fact-word-bytes))))))
                    (t nil))
           (nt-case (:x86 (setq *cpu-callee-pop* 0)) (t nil)))
          (t
           (setq *hle-todo-calls* (+ *hle-todo-calls* 1))
           (when (or (>= n +syscall-max+) (= (aref *sys-calls* n) 1))
             (host-write-string "win32: system call ")
             (if (> fn 0) (hle-name (- fn 1)) (host-write-string "(no export)"))
             (say 0 " #" (hex n 1) " (" (hex (syscall-arg 0) 1) ", " (hex (syscall-arg 1) 1) ", " (hex (syscall-arg 2) 1)
                  ", " (hex (syscall-arg 3) 1) "): not implemented"))
           (nt-case (:arm64 (cpu-set-reg 30 (cpu-reg 9))) (t nil))
           (let ((a1 (syscall-arg 0)) (a2 (syscall-arg 1)) (a3 (syscall-arg 2)) (a4 (syscall-arg 3)))
             (cpu-set-ret +status-not-implemented+)
             (when (= *sys-trace* 1) (syscall-say n fn a1 a2 a3 a4)))))
    nil))

(defun unixlib-load (addr buf len res)
  "NtQueryVirtualMemory's MemoryWineLoadUnixLib (1000, [WINESRC] include/winternl.h; dlls/winecrt0/unix_lib.c,
   __wine_init_unix_call): the module at ADDR gets a Unix library handle (a unixlib_handle_t, 8 bytes at BUF).
   No module's Unix library is described yet: each of its calls is said and refused (UNIXCALL-CALL)"
  (declare (type u64 addr buf len res))
  (let ((m -1))
    (declare (type (signed-byte 32) m))
    (dotimes (k *mod-count*) (when (= (aref *mod-base* k) addr) (setq m k)))
    (cond ((< m 0) +status-invalid-parameter+)
          ((< len 8) +status-info-length-mismatch+)
          (t (mem-write 64 buf (+ +unixlib-base+ m) :le)
             (when (/= res 0) (nt-set-ptr res 8))
             0))))

(defmacro define-win32-unix-dispatch ()
  "UNIXLIB-CALL: the defwin32-unix forms of the DLLs' files (win32.lisp), by the DLL's key and the code"
  `(defun unixlib-call (key code args)
     "the Unix library call CODE of the DLL whose key is KEY, ARGS its parameters -> 1 when a form has it (its
      NTSTATUS in RAX), 0 when none"
     (declare (type u64 key args) (type u32 code) (ignorable args))
     (cond ,@(loop for (dll c body) in (reverse *win32-unix*)
                   collect `((and (= key ,(dll-key-of dll)) (= code ,c))
                             (cpu-set-ret (wrap 64 (progn ,@body)))
                             1))
           (t 0))))

(define-win32-unix-dispatch)

(defun unixcall-call ()
  "the unix-call thunk: __wine_unix_call (handle RCX, code EDX, args R8). ntdll's own library ([WINESRC]
   dlls/ntdll/unixlib.h, enum ntdll_unix_funcs; dlls/ntdll/unix/loader.c, unix_call_funcs): 2
   wine_dbg_write (args: str, len) said, its length the result; 7 system_time_precise (args: a LONGLONG)
   the system time. Every other call said, STATUS_NOT_IMPLEMENTED"
  ;; x86: a __stdcall function of (unixlib_handle_t, unsigned int, void *), 16 bytes, the handle 64 bits
  ;; ([WINESRC] include/wine/unixlib.h)
  (nt-case (:x86 (setq *cpu-callee-pop* 16)) (t nil))
  (let ((h (nt-case (:x86 (logior (cpu-arg 0) (ash (cpu-arg 1) 32))) (t (cpu-arg 0))))
        (code (wrap 32 (nt-case (:x86 (cpu-arg 2)) (t (cpu-arg 1)))))
        (args (nt-case (:x86 (cpu-arg 3)) (t (cpu-arg 2)))))
    (declare (type u64 h args) (type u32 code))
    (cond ((and (= h +ntdll-unixlib+) (= code 2))
           (let* ((s (nt-ptr args)) (n (mem-read 32 (+ args (nt-fact-word-bytes)) :le))
                  (m (if (and (> n 0) (= (mem-read 8 (+ s n -1)) 10)) (- n 1) n)))
             ;; the message at S may lie above 4 GiB: it is copied to the staging area when so (as file.lisp's
             ;; file reads do), for the host's write, which takes a low address
             (let* ((top *stage-top*) (p (if (< (+ s m) #x100000000) s (file-stage-copy s m))))
               (say 0 "wine: " (text p m))
               (setq *stage-top* top))
             (cpu-set-ret n)))
          ;; unwind_builtin_dll (args: type, dispatch, context): a frame without unwind data, in no module or in one of
          ;; Wine's. The host has no frames under the
          ;; guest's, so there is nothing to unwind by: STATUS_UNSUCCESSFUL, and the caller takes the frame for a leaf's
          ;; ([WINESRC] dlls/ntdll/signal_x86_64.c, virtual_unwind)
          ((and (= h +ntdll-unixlib+) (= code 1))
           (when (< *unix-said* 64)
             (setq *unix-said* (+ *unix-said* 1))
             (let ((context (nt-ptr (+ args (* 2 (nt-fact-word-bytes))))))
               (declare (type u64 context))
               (say 0 "win32: an exception's frame at " (hex (nt-ptr (+ context (nt-fact :context :pc))) 1)
                    " has no unwind data; its stack holds "
                    (hex (nt-ptr (nt-ptr (+ context (nt-fact :context :sp)))) 1))))
           (cpu-set-ret +status-unsuccessful+))
          ((and (= h +ntdll-unixlib+) (= code 7))
           (mem-write 64 args (nt-system-time) :le)
           (cpu-set-ret 0))
          ((and (>= h +unixlib-base+) (< h (+ +unixlib-base+ *mod-count*))
                (= (unixlib-call (aref *mod-key* (- h +unixlib-base+)) code args) 1))
           nil)
          (t
           (setq *hle-todo-calls* (+ *hle-todo-calls* 1))
           (when (< *unix-said* 64)
             (setq *unix-said* (+ *unix-said* 1))
             (host-write-string "win32: unix call ")
             (if (and (>= h +unixlib-base+) (< h (+ +unixlib-base+ *mod-count*)))
                 (let ((m (- h +unixlib-base+))) (say-on 0 (text (aref *mod-name* m) (aref *mod-namelen* m))))
                 (say-on 0 (hex h 1)))
             (say 0 " #" (udec code) " (" (hex args 1) ") from " (hex (cpu-return-address) 1) ": not implemented"))
           (cpu-set-ret +status-not-implemented+))))
  nil)

(defmacro syscall-data-set (m name value)
  "the data export NAME, a pointer, (a string literal) of module M set to VALUE -> 1, 0 when M exports none"
  (let ((at (gensym "AT")) (a (gensym "A")))
    `(let ((,at (+ +buf-base+ #x7000)))
       (put-literal ,at ,name)
       (mem-write 8 (+ ,at ,(length name)) 0)
       (let ((,a (export-find ,m ,at 0)))
         (if (= ,a 0)
             (progn (say 0 "win32: " ,name " is not exported") 0)
             (progn (nt-set-ptr ,a ,value) 1))))))

(defun kuser-syscall-init ()
  "KUSER_SHARED_DATA's system call fields: +308h bit 0 (call [7FFE1000h], not SYSCALL), +1000h the thunk"
  (mem-write 8 (+ +kuser-base+ #x308) (logior (mem-read 8 (+ +kuser-base+ #x308)) 1))
  (nt-case (:x64 (mem-write 64 (+ +kuser-base+ #x1000) +syscall-thunk+ :le)) (t nil))      ; x64's stub alone asks it
  nil)
