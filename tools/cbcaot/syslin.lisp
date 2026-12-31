;;;; syslin.lisp - declarative Linux syscall ABI lowering for C bitcode SYS K (P1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps portable cbc sys numbers (src/isa/cbc/sys.lisp) directly onto Linux x86-64
;;;; (SYSCALL) and AArch64 (SVC #0) machine code inside AOT blocks when cbcaot runs
;;;; with --standalone (R3, tools/cbcaot/elfstandalone.lisp), eliminating aot_cbc_sys
;;;; and the C runtime for standalone Linux executables.
;;;;
;;;; Everything is generated at build time by DEFINE-SYSLIN-LOWER from the single
;;;; declarative *SYSLIN-SPEC* table below:
;;;;   - :exit         -> direct SYS_exit_group(r0 & 0xFF)
;;;;   - :direct       -> 1:1 Linux syscall (r0..r(n-1) -> Linux syscall ABI regs, ret -> r0)
;;;;   - :direct-x86   -> 1:1 on x86-64 (A64 uses :helper or -ENOSYS)
;;;;   - :direct-extra0-> x86-64 direct(a0), A64 nr(a0, 0) (pipe -> pipe2)
;;;;   - :dup2         -> x86-64 dup2(a0, a1), A64 dup3(a0, a1, 0)
;;;;   - :at-flag      -> x86-64 direct, A64 *at(AT_FDCWD=-100, args..., flag)
;;;;   - :at-noflag    -> x86-64 direct, A64 *at(AT_FDCWD=-100, args...)
;;;;   - :rename       -> x86-64 rename(a0, a1), A64 renameat(-100, a0, -100, a1)
;;;;   - :seek         -> validate whence <= 2 (else -EINVAL), then lseek
;;;;   - :touch        -> utimensat(fd, 0, 0, 0)
;;;;   - :prctl-pdeath -> prctl(PR_SET_PDEATHSIG=1, sig, 0, 0, 0)
;;;;   - :fsync        -> a1 == 0 ? fsync(a0) : fdatasync(a0)
;;;;   - :sigprocmask  -> rt_sigprocmask(a0, a1, a2, 8)
;;;;   - :futex        -> futex(a0, op, a1, a2_or_0, 0, 0)
;;;;   - :itimer       -> (a1 == 0 && a2 != 0) ? getitimer(a0, a2) : setitimer(a0, a1, a2)
;;;;   - :const        -> immediate constant into r0 (no syscall)
;;;;   - :pause        -> native PAUSE / YIELD, r0 = 0
;;;;   - :rdtsc        -> native RDTSC / MRS CNTVCT_EL0 into r0
;;;;   - :helper       -> call pure-Lisp standalone stub in RX segment (__cbc_sys_*)

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *syslin-helpers*
    '((0 . "__cbc_sys_arg")
      (1 . "__cbc_sys_env")
      (2 . "__cbc_sys_map")
      (3 . "__cbc_sys_unmap")
      (4 . "__cbc_sys_open")
      (5 . "__cbc_sys_getauxval")
      (6 . "__cbc_sys_stat"))
    "standalone pure-Lisp helper routines resolved by elfstandalone.lisp")

  ;; Declarative Linux syscall ABI specification:
  ;; (cbc-k kind nargs x86-64-info a64-info &optional extra)
  ;; Syscall numbers verified against Linux <asm/unistd_64.h> and <asm-generic/unistd.h>.
  (defparameter *syslin-spec*
    '((0  :exit          1  231        94)           ; exit -> exit_group
      (1  :direct        3    0        63)           ; read
      (2  :direct        3    1        64)           ; write
      (3  :helper        3    4         4)           ; open -> __cbc_sys_open (flag check + O_CLOEXEC)
      (4  :direct        1    3        57)           ; close
      (5  :seek          3    8        62)           ; seek -> lseek (whence check)
      (6  :at-flag       1   87        35  0)        ; unlink / unlinkat(-100, p, 0)
      (7  :rename        2   82        38)           ; rename / renameat(-100, old, -100, new)
      (8  :direct        2  228       113)           ; clock -> clock_gettime (IDs 0/1/2 match Linux)
      (9  :direct        0   39       172)           ; getpid
      (10 :helper        1    2         2)           ; map -> __cbc_sys_map (64 KiB aligned mmap)
      (11 :helper        2    3         3)           ; unmap -> __cbc_sys_unmap
      (12 :helper        3    0         0)           ; arg -> __cbc_sys_arg (from _start stack)
      (13 :helper        3    1         1)           ; env -> __cbc_sys_env (from _start stack)
      (16 :direct-extra0 1   22        59)           ; pipe / pipe2(fds, 0)
      (17 :direct        1   32        23)           ; dup
      (18 :dup2          2   33        24)           ; dup2 / dup3(a0, a1, 0)
      (19 :direct        2   62       129)           ; kill
      (20 :direct        0  110       173)           ; getppid
      (21 :direct-x86    3    7       nil)           ; poll (x86-64 direct)
      (23 :direct-x86    1   37       nil)           ; alarm (x86-64 direct)
      (24 :prctl-pdeath  1  157       167)           ; parent-death -> prctl(PR_SET_PDEATHSIG, sig)
      (25 :const         0    1         1)           ; cpus -> 1
      (26 :stat-x86      2    4         0)           ; stat (x86-64 direct 144B struct stat; A64 helper)
      (28 :touch         1  280        88)           ; touch -> utimensat(fd, 0, 0, 0)
      (30 :direct        1   95       166)           ; umask
      (31 :at-flag       2   90        53  0)        ; chmod / fchmodat(-100, p, m, 0)
      (32 :direct        2   79        17)           ; getcwd
      (33 :direct        4   17        67)           ; pread -> pread64
      (34 :direct        4   18        68)           ; pwrite -> pwrite64
      (35 :stat-x86      2    5         1)           ; fstat (x86-64 direct; A64 helper)
      (36 :stat-x86      2    6         2)           ; lstat (x86-64 direct; A64 helper)
      (37 :direct        2   77        46)           ; ftruncate
      (38 :direct        3   72        25)           ; fcntl
      (39 :at-noflag     2   83        34)           ; mkdir / mkdirat(-100, p, m)
      (40 :at-flag       1   84        35  #x200)    ; rmdir / unlinkat(-100, p, AT_REMOVEDIR)
      (41 :at-noflag     3   89        78)           ; readlink / readlinkat(-100, p, b, n)
      (42 :at-flag       2   21        48  0)        ; access / faccessat(-100, p, m, 0)
      (44 :direct        4  280        88)           ; utimensat
      (45 :fsync         2 (74 . 75) (82 . 83))      ; fsync / fdatasync
      (46 :direct        6    9       222)           ; mmap-ex -> mmap
      (47 :direct        2   11       215)           ; munmap-ex -> munmap
      (48 :direct        3   10       226)           ; mprotect
      (49 :direct        3   27       232)           ; mincore
      (50 :direct        2  319       279)           ; memfd-create
      (51 :direct        2   35       101)           ; nanosleep
      (52 :sigprocmask   3   14       135)           ; sigprocmask -> rt_sigprocmask(..., 8)
      (54 :direct        3   16        29)           ; ioctl
      (56 :const         0 4096      4096)           ; pagesize -> 4096
      (60 :const         0    1         1)           ; thread-self -> 1
      (61 :futex         4  202        98  128)      ; futex-wait -> FUTEX_WAIT_PRIVATE
      (62 :futex         2  202        98  129)      ; futex-wake -> FUTEX_WAKE_PRIVATE
      (63 :helper        1    5         5)           ; getauxval -> __cbc_sys_getauxval
      (64 :direct        3   41       198)           ; socket
      (65 :direct        3   49       200)           ; bind
      (66 :direct        2   50       201)           ; listen
      (67 :direct        3   43       202)           ; accept
      (68 :direct        3   42       203)           ; connect
      (69 :direct        6   44       206)           ; sendto
      (70 :direct        6   45       207)           ; recvfrom
      (71 :direct        3   46       211)           ; sendmsg
      (72 :direct        3   47       212)           ; recvmsg
      (73 :direct        5   54       208)           ; setsockopt
      (74 :direct        5   55       209)           ; getsockopt
      (75 :direct        2   48       210)           ; shutdown
      (76 :direct        3   51       204)           ; getsockname
      (77 :direct        3   52       205)           ; getpeername
      (78 :direct        4   53       199)           ; socketpair
      (81 :pause         0  nil       nil)           ; wait-line -> pause / yield
      (82 :rdtsc         0  nil       nil)           ; rdtsc -> rdtsc / mrs cntvct_el0
      (83 :itimer        3 (38 . 36) (103 . 102))    ; setitimer / getitimer
      (85 :cpuid         3  nil       nil)           ; cpuid(leaf, subleaf, u32 out[4]) -> 1 on x86, 0 elsewhere
      (86 :xgetbv        1  nil       nil)))         ; xgetbv(xcr_index) -> 64-bit XCR on x86, 0 elsewhere

  ;; Linux x86-64 syscall argument register numbers: rdi(7) rsi(6) rdx(2) r10(10) r8(8) r9(9)
  ;; Note: :context is r10 and :membase is r9, so we load r3->r10 LAST after saving r9/r10!
  (defun syslin-x86-load-args (n)
    "emit x86-64 loads of cbc r0..r(N-1) into Linux syscall arg regs (r10 loaded last)"
    (let ((regs '(7 6 2 10 8 9)) (out nil))
      (dotimes (j n)
        (unless (= j 3) (push `(rec-load-gpr ,(nth j regs) ,j) out)))
      (when (> n 3) (push `(rec-load-gpr 10 3) out))
      (nreverse out)))

  (defun syslin-x86-syscall-forms (nr)
    `((rec-mov-imm 0 ,nr)
      (syslin-x86-raw2 #x0F #x05)))

  (defun syslin-x86-entry-forms (row)
    (destructuring-bind (k kind nargs x86 a64 &optional extra) row
      (declare (ignore k a64))
      (case kind
        (:exit
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-x86 (rec-form and.r/m32.imm32) 0 7 0 #xFF)
             ,@(syslin-x86-syscall-forms x86))))
        (:direct
         `((aot-with-saved-ctx
             ,@(syslin-x86-load-args nargs)
             ,@(syslin-x86-syscall-forms x86))
           (rec-store-gpr 0 0)))
        ((:direct-x86 :direct-extra0 :dup2 :at-flag :at-noflag :rename :stat-x86)
         (when x86
           `((aot-with-saved-ctx
               ,@(syslin-x86-load-args nargs)
               ,@(syslin-x86-syscall-forms x86))
             (rec-store-gpr 0 0))))
        (:seek
         `((aot-with-saved-ctx
             (rec-load-gpr 2 2)
             (rec-x86 (rec-form cmp.r/m64.imm8) 0 2 0 2)
             (rec-x86 (rec-form ja.rel32) 0 0 0 0)
             (let ((bad *rec-pos*) (done 0))
               (declare (type u32 bad done))
               (rec-load-gpr 7 0)
               (rec-load-gpr 6 1)
               ,@(syslin-x86-syscall-forms x86)
               (rec-x86 (rec-glue :jump) 0 0 0 0)
               (setq done *rec-pos*)
               (rec-patch-rel32 bad)
               (rec-mov-imm 0 #xFFFFFFFFFFFFFFEA)
               (rec-patch-rel32 done)))
           (rec-store-gpr 0 0)))
        (:touch
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-mov-imm 6 0)
             (rec-mov-imm 2 0)
             (rec-mov-imm 10 0)
             ,@(syslin-x86-syscall-forms x86))
           (rec-store-gpr 0 0)))
        (:prctl-pdeath
         `((aot-with-saved-ctx
             (rec-load-gpr 6 0)
             (rec-mov-imm 7 1)
             (rec-mov-imm 2 0)
             (rec-mov-imm 8 0)
             (rec-mov-imm 10 0)
             ,@(syslin-x86-syscall-forms x86))
           (rec-store-gpr 0 0)))
        (:fsync
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-load-gpr 6 1)
             (rec-mov-imm 0 ,(car x86))
             (rec-x86 (rec-form test.r/m64.r64) 6 6 0 0)
             (rec-x86 (rec-form je.rel32) 0 0 0 0)
             (let ((skip *rec-pos*))
               (declare (type u32 skip))
               (rec-mov-imm 0 ,(cdr x86))
               (rec-patch-rel32 skip))
             (syslin-x86-raw2 #x0F #x05))
           (rec-store-gpr 0 0)))
        (:sigprocmask
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-load-gpr 6 1)
             (rec-load-gpr 2 2)
             (rec-mov-imm 10 8)
             ,@(syslin-x86-syscall-forms x86))
           (rec-store-gpr 0 0)))
        (:futex
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-load-gpr 2 1)
             ,(if (>= nargs 3) '(rec-load-gpr 10 2) '(rec-mov-imm 10 0))
             (rec-mov-imm 6 ,extra)
             (rec-mov-imm 8 0)
             (rec-mov-imm 9 0)
             ,@(syslin-x86-syscall-forms x86))
           (rec-store-gpr 0 0)))
        (:itimer
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-load-gpr 6 1)
             (rec-load-gpr 2 2)
             (rec-x86 (rec-form test.r/m64.r64) 6 6 0 0)
             (rec-x86 (rec-form jne.rel32) 0 0 0 0)
             (let ((do-set *rec-pos*) (done 0))
               (declare (type u32 do-set done))
               (rec-x86 (rec-form test.r/m64.r64) 2 2 0 0)
               (rec-x86 (rec-form je.rel32) 0 0 0 0)
               (let ((also-set *rec-pos*))
                 (declare (type u32 also-set))
                 (rec-mov 6 2)
                 ,@(syslin-x86-syscall-forms (cdr x86))
                 (rec-x86 (rec-glue :jump) 0 0 0 0)
                 (setq done *rec-pos*)
                 (rec-patch-rel32 do-set)
                 (rec-patch-rel32 also-set)
                 ,@(syslin-x86-syscall-forms (car x86))
                 (rec-patch-rel32 done))))
           (rec-store-gpr 0 0)))
        (:const
         `((rec-mov-imm 0 ,x86)
           (rec-store-gpr 0 0)))
        (:pause
         `((syslin-x86-raw2 #xF3 #x90)
           (rec-mov-imm 0 0)
           (rec-store-gpr 0 0)))
        (:rdtsc
         `((syslin-x86-raw2 #x0F #x31)
           (rec-x86 (rec-form shl.r/m64.imm8) 0 2 0 32)
           (rec-x86 (rec-form or.r/m64.r64) 2 0 0 0)
           (rec-store-gpr 0 0)))
        (:cpuid
         `((rec-x86 (rec-glue :push) 0 3 0 0)
           (rec-load-gpr 0 0)
           (rec-load-gpr 1 1)
           (rec-load-gpr 7 2)
           (syslin-x86-raw2 #x0F #xA2)
           (rec-x86-at (rec-form mov.r/m32.r32) 0 7 0 0)
           (rec-x86-at (rec-form mov.r/m32.r32) 3 7 4 0)
           (rec-x86-at (rec-form mov.r/m32.r32) 1 7 8 0)
           (rec-x86-at (rec-form mov.r/m32.r32) 2 7 12 0)
           (rec-x86 (rec-glue :pop) 0 3 0 0)
           (rec-mov-imm 0 1)
           (rec-store-gpr 0 0)))
        (:xgetbv
         `((rec-load-gpr 1 0)
           (syslin-x86-raw3 #x0F #x01 #xD0)
           (rec-x86 (rec-form shl.r/m64.imm8) 0 2 0 32)
           (rec-x86 (rec-form or.r/m64.r64) 2 0 0 0)
           (rec-store-gpr 0 0)))
        (:helper
         `((aot-with-saved-ctx
             (rec-mov 7 (rec-reg :context))
             (rec-emit-entry-call (syslin-helper-sym ,x86) 2))
           (rec-store-gpr 0 0))))))

  ;; Linux AArch64 syscall ABI: args in x0..x5, nr in x8, svc #0, return in x0
  ;; (:context = x19, :membase = x20, both callee-saved and untouched by svc #0)
  (defun syslin-a64-load-args (n)
    (loop for j below n collect `(rec-load-gpr ,j ,j)))

  (defun syslin-a64-svc-forms (nr)
    `((rec-mov-imm 8 ,nr)
      (rec-a64 #xD4000001)))

  (defun syslin-a64-entry-forms (row)
    (destructuring-bind (k kind nargs x86 a64 &optional extra) row
      (declare (ignore k x86))
      (case kind
        (:exit
         `((rec-load-gpr 0 0)
           (rec-a64 (a64w ubfm-32 :rd 0 :rn 0 :n 0 :immr 0 :imms 7))
           ,@(syslin-a64-svc-forms a64)))
        (:direct
         `(,@(syslin-a64-load-args nargs)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:direct-extra0
         `(,@(syslin-a64-load-args nargs)
           (rec-mov-imm ,nargs 0)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:dup2
         `((rec-load-gpr 0 0)
           (rec-load-gpr 1 1)
           (rec-mov-imm 2 0)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:at-flag
         `((rec-mov-imm 0 #xFFFFFFFFFFFFFF9C)
           ,@(loop for j below nargs collect `(rec-load-gpr ,(+ j 1) ,j))
           (rec-mov-imm ,(+ nargs 1) ,extra)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:at-noflag
         `((rec-mov-imm 0 #xFFFFFFFFFFFFFF9C)
           ,@(loop for j below nargs collect `(rec-load-gpr ,(+ j 1) ,j))
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:rename
         `((rec-mov-imm 0 #xFFFFFFFFFFFFFF9C)
           (rec-load-gpr 1 0)
           (rec-mov-imm 2 #xFFFFFFFFFFFFFF9C)
           (rec-load-gpr 3 1)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:seek
         `((rec-load-gpr 2 2)
           (rec-mov-imm 9 2)
           (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn 9 :rm 2 :shift 0 :imm6 0))
           (let ((bad (rec-a64-bcond 3)) (done 0)) ; b.lo (2 < whence => whence > 2)
             (declare (type u32 bad done))
             (rec-load-gpr 0 0)
             (rec-load-gpr 1 1)
             ,@(syslin-a64-svc-forms a64)
             (rec-a64 (a64w b-uncond :imm26 0))
             (setq done *rec-pos*)
             (rec-patch-rel32 bad)
             (rec-mov-imm 0 #xFFFFFFFFFFFFFFEA)
             (rec-patch-rel32 done))
           (rec-store-gpr 0 0)))
        (:touch
         `((rec-load-gpr 0 0)
           (rec-mov-imm 1 0)
           (rec-mov-imm 2 0)
           (rec-mov-imm 3 0)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:prctl-pdeath
         `((rec-mov-imm 0 1)
           (rec-load-gpr 1 0)
           (rec-mov-imm 2 0)
           (rec-mov-imm 3 0)
           (rec-mov-imm 4 0)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:fsync
         `((rec-load-gpr 0 0)
           (rec-load-gpr 9 1)
           (rec-mov-imm 8 ,(car a64))
           (let ((skip (rec-aot-emit-branch-z-skip 9 0)))
             (declare (type u32 skip))
             (rec-mov-imm 8 ,(cdr a64))
             (rec-patch-rel32 skip))
           (rec-a64 #xD4000001)
           (rec-store-gpr 0 0)))
        (:sigprocmask
         `((rec-load-gpr 0 0)
           (rec-load-gpr 1 1)
           (rec-load-gpr 2 2)
           (rec-mov-imm 3 8)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:futex
         `((rec-load-gpr 0 0)
           (rec-mov-imm 1 ,extra)
           (rec-load-gpr 2 1)
           ,(if (>= nargs 3) '(rec-load-gpr 3 2) '(rec-mov-imm 3 0))
           (rec-mov-imm 4 0)
           (rec-mov-imm 5 0)
           ,@(syslin-a64-svc-forms a64)
           (rec-store-gpr 0 0)))
        (:itimer
         `((rec-load-gpr 0 0)
           (rec-load-gpr 1 1)
           (rec-load-gpr 2 2)
           (let ((do-set (rec-aot-emit-branch-z-skip 1 1)) (done 0))
             (declare (type u32 do-set done))
             (let ((also-set (rec-aot-emit-branch-z-skip 2 0)))
               (declare (type u32 also-set))
               (rec-mov 1 2)
               ,@(syslin-a64-svc-forms (cdr a64))
               (rec-a64 (a64w b-uncond :imm26 0))
               (setq done *rec-pos*)
               (rec-patch-rel32 do-set)
               (rec-patch-rel32 also-set)
               ,@(syslin-a64-svc-forms (car a64))
               (rec-patch-rel32 done)))
           (rec-store-gpr 0 0)))
        (:stat-x86
         ;; AArch64 kernel struct stat (128B) differs from xcc's 144B layout: helper converts in place
         `((rec-mov 0 (rec-reg :context))
           (rec-mov-imm 1 ,a64)
           (rec-emit-entry-call (syslin-helper-sym 6) 2)
           (rec-store-gpr 0 0)))
        (:const
         `((rec-mov-imm 0 ,a64)
           (rec-store-gpr 0 0)))
        (:pause
         `((rec-a64 #xD503203F)
           (rec-mov-imm 0 0)
           (rec-store-gpr 0 0)))
        (:rdtsc
         `((rec-a64 #xD53BE040)
           (rec-store-gpr 0 0)))
        (:cpuid
         `((rec-load-gpr 0 2)
           (rec-a64 #xA9007C1F)
           (rec-mov-imm 0 0)
           (rec-store-gpr 0 0)))
        (:xgetbv
         `((rec-mov-imm 0 0)
           (rec-store-gpr 0 0)))
        (:helper
         `((rec-mov 0 (rec-reg :context))
           (rec-emit-entry-call (syslin-helper-sym ,a64) 2)
           (rec-store-gpr 0 0)))
        (t nil)))))

(declaim (type (simple-array u32 (8)) *syslin-helper-syms*))
(defparameter *syslin-helper-syms* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
  "undefined ELF symbol index for each standalone helper, 0 before first use")

(defun syslin-reset ()
  "clear cached standalone helper symbol indices before a new object"
  (dotimes (i 8) (setf (aref *syslin-helper-syms* i) 0))
  nil)

(defmacro define-syslin-helpers ()
  `(defun syslin-helper-sym (id)
     "ELF symbol index of standalone helper ID (created on first use)"
     (declare (type u32 id))
     (when (= (aref *syslin-helper-syms* id) 0)
       (setf (aref *syslin-helper-syms* id)
             (case id
               ,@(loop for (idx . nm) in *syslin-helpers*
                       collect `(,idx (aot-symbol ,nm elfout:+elf-undef+ 0 0 elfout:+elf-func+ 1)))
               (t 0))))
     (aref *syslin-helper-syms* id)))
(define-syslin-helpers)

(defun syslin-x86-raw2 (b0 b1)
  "append 2 raw x86-64 opcode bytes to *rec-code*"
  (declare (type u8 b0 b1))
  (setf (aref *rec-code* *rec-pos*) b0
        (aref *rec-code* (+ *rec-pos* 1)) b1
        *rec-pos* (+ *rec-pos* 2))
  nil)

(defun syslin-x86-raw3 (b0 b1 b2)
  "append 3 raw x86-64 opcode bytes to *rec-code*"
  (declare (type u8 b0 b1 b2))
  (setf (aref *rec-code* *rec-pos*) b0
        (aref *rec-code* (+ *rec-pos* 1)) b1
        (aref *rec-code* (+ *rec-pos* 2)) b2
        *rec-pos* (+ *rec-pos* 3))
  nil)

(defmacro define-syslin-lower ()
  "generate REC-AOT-SYS-NATIVE for the build host from *SYSLIN-SPEC*"
  (let ((hk (aot-host-key)))
    (cond
      ((eq hk :x86-64)
       `(defun rec-aot-sys-native (k)
          "lower cbc sys K directly into native x86-64 Linux syscall or standalone helper code"
          (declare (type u32 k))
          (rec-flush-dirty)
          (case k
            ,@(loop for row in *syslin-spec*
                    for forms = (syslin-x86-entry-forms row)
                    when forms collect `(,(first row) ,@forms))
            (t
             (rec-mov-imm 0 #xFFFFFFFFFFFFFFDA) ; -ENOSYS (-38)
             (rec-store-gpr 0 0)))
          (rec-load-hot)
          nil))
      ((eq hk :a64)
       `(defun rec-aot-sys-native (k)
          "lower cbc sys K directly into native AArch64 Linux svc #0 or standalone helper code"
          (declare (type u32 k))
          (rec-flush-dirty)
          (case k
            ,@(loop for row in *syslin-spec*
                    for forms = (syslin-a64-entry-forms row)
                    when forms collect `(,(first row) ,@forms))
            (t
             (rec-mov-imm 0 #xFFFFFFFFFFFFFFDA) ; -ENOSYS (-38)
             (rec-store-gpr 0 0)))
          (rec-load-hot)
          nil))
      (t
       `(defun rec-aot-sys-native (k)
          (declare (type u32 k))
          (cond ((or (= k 81) (= k 82) (= k 85) (= k 86))
                 (rec-flush-dirty)
                 (rec-mov-imm 0 0)
                 (rec-store-gpr 0 0)
                 (rec-load-hot)
                 nil)
                (t
                 (aot-refuse-start)
                 (host-write-string "--standalone native Linux syscall lowering is supported on x86-64 and AArch64 only")
                 (host-newline)
                 nil)))))))

(define-syslin-lower)
