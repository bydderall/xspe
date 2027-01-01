;;;; syslin.lisp - C bitcode's SYS K as the kernel's own call, declared once for every system (P1).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Where cbcaot writes an executable without the C runtime (--standalone, R3, tools/cbcaot/elfstandalone.lisp), a
;;;; cbc sys number (src/isa/cbc/sys.lisp) is the kernel's call itself: SYSCALL on x86-64, SVC #0 on AArch64.
;;;;
;;;; DEFINE-SYSLIN-LOWER makes the code from *SYSLIN-SPEC*. A row is (K FORM ...): the forms that the system may have,
;;;; and the first that it has is the one. It has a call when its numbering (src/os/<system>/gen, *SYSLIN-NUMBERING*)
;;;; names it, so no call's number stands here:
;;;;
;;;;   ("name" ARG ...)       the call: an ARG is Rn, the bitcode's word, a number, or "NAME", a constant of the
;;;;                          numbering's :at group. The result goes to r0, an error as it comes, minus its number
;;;;   (r0 ARG ...)           the call whose number r0 has: bitcode has Linux's for x86-64 on every host
;;;;   (:on NUMBERING FORM)   FORM, which is right on that numbering alone
;;;;   (:exit "name")         the program's end, with r0's low byte
;;;;   (:seek "name")         whence above 2 is -EINVAL, else the call with r0, r1, r2
;;;;   (:either "a" "b")      a(r0) where r1 is 0, else b(r0)
;;;;   (:itimer "set" "get")  get(r0, r2) where r1 is 0 and r2 is not, else set(r0, r1, r2)
;;;;   (:const V)             V, and no call
;;;;   (:clear-cache)         AArch64: the data cache cleaned and the instruction cache invalidated over [r0, r1)
;;;;   (:pause) (:rdtsc) (:cpuid) (:xgetbv)    the instruction of that name, or what stands for it
;;;;   (:helper I)            a call of *SYSLIN-HELPERS* I, with r1's place for a word: (:helper I WORD)

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *syslin-helpers*
    '((0 . "__cbc_sys_arg")
      (1 . "__cbc_sys_env")
      (2 . "__cbc_sys_map")
      (3 . "__cbc_sys_unmap")
      (4 . "__cbc_sys_open")
      (5 . "__cbc_sys_getauxval")
      (6 . "__cbc_sys_stat")
      (7 . "__cbc_sys_raw")
      (8 . "__cbc_sys_spawn")
      (9 . "__cbc_sys_start")
      (10 . "__cbc_sys_leave"))
    "standalone pure-Lisp helper routines resolved by elfstandalone.lisp")

  (defparameter *syslin-numbering* '((:x86-64 . os.unix::linux-x86-64) (:a64 . os.unix::linux-a64))
    "the host's key -> the numbering of the system whose executables it writes")

  (defparameter *syslin-spec*
    '((0  (:exit "exit_group"))
      (1  ("read" r0 r1 r2))
      (2  ("write" r0 r1 r2))
      (3  (:helper 4))                             ; open: the flags looked at, and O_CLOEXEC
      (4  ("close" r0))
      (5  (:seek "lseek"))
      (6  ("unlink" r0) ("unlinkat" "AT_FDCWD" r0 0))
      (7  ("rename" r0 r1) ("renameat" "AT_FDCWD" r0 "AT_FDCWD" r1))
      (8  ("clock_gettime" r0 r1))                 ; the ids 0, 1 and 2 are Linux's
      (9  ("getpid"))
      (10 (:helper 2))                             ; map: aligned to 64 KiB
      (11 (:helper 3))                             ; unmap
      (12 (:helper 0))                             ; arg, from _start's stack
      (13 (:helper 1))                             ; env, from _start's stack
      (16 ("pipe" r0) ("pipe2" r0 0))
      (17 ("dup" r0))
      (18 ("dup2" r0 r1) ("dup3" r0 r1 0))
      (19 ("kill" r0 r1))
      (20 ("getppid"))
      (21 ("poll" r0 r1 r2))
      (23 ("alarm" r0))
      (24 ("prctl" 1 r0 0 0 0))                    ; parent-death: PR_SET_PDEATHSIG
      (25 (:const 1))                              ; cpus: a program without threads
      (26 (:on os.unix::linux-x86-64 ("stat" r0 r1)) (:helper 6 0)) ; its struct stat is xcc's; another is converted
      (28 ("utimensat" r0 0 0 0))                  ; touch
      (30 ("umask" r0))
      (31 ("chmod" r0 r1) ("fchmodat" "AT_FDCWD" r0 r1 0))
      (32 ("getcwd" r0 r1))
      (33 ("pread64" r0 r1 r2 r3))
      (34 ("pwrite64" r0 r1 r2 r3))
      (35 (:on os.unix::linux-x86-64 ("fstat" r0 r1)) (:helper 6 1))
      (36 (:on os.unix::linux-x86-64 ("lstat" r0 r1)) (:helper 6 2))
      (37 ("ftruncate" r0 r1))
      (38 ("fcntl" r0 r1 r2))
      (39 ("mkdir" r0 r1) ("mkdirat" "AT_FDCWD" r0 r1))
      (40 ("rmdir" r0) ("unlinkat" "AT_FDCWD" r0 #x200)) ; AT_REMOVEDIR
      (41 ("readlink" r0 r1 r2) ("readlinkat" "AT_FDCWD" r0 r1 r2))
      (42 ("access" r0 r1) ("faccessat" "AT_FDCWD" r0 r1 0))
      (44 ("utimensat" r0 r1 r2 r3))
      (45 (:either "fsync" "fdatasync"))
      (46 ("mmap" r0 r1 r2 r3 r4 r5))
      (47 ("munmap" r0 r1))
      (48 ("mprotect" r0 r1 r2))
      (49 ("mincore" r0 r1 r2))
      (50 ("memfd_create" r0 r1))
      (51 ("nanosleep" r0 r1))
      (52 ("rt_sigprocmask" r0 r1 r2 8))           ; the kernel's mask has 8 bytes
      (54 ("ioctl" r0 r1 r2))
      (55 (:on os.unix::linux-x86-64 (r0 r1 r2 r3 r4 r5 8)) (:helper 7)) ; the sixth: a signal mask's size
      (56 (:const 4096))                           ; pagesize
      (60 (:const 1))                              ; thread-self
      (61 ("futex" r0 128 r1 r2 0 0))              ; FUTEX_WAIT_PRIVATE
      (62 ("futex" r0 129 r1 0 0 0))               ; FUTEX_WAKE_PRIVATE
      (63 (:helper 5))                             ; getauxval
      (64 ("socket" r0 r1 r2))
      (65 ("bind" r0 r1 r2))
      (66 ("listen" r0 r1))
      (67 ("accept" r0 r1 r2))
      (68 ("connect" r0 r1 r2))
      (69 ("sendto" r0 r1 r2 r3 r4 r5))
      (70 ("recvfrom" r0 r1 r2 r3 r4 r5))
      (71 ("sendmsg" r0 r1 r2))
      (72 ("recvmsg" r0 r1 r2))
      (73 ("setsockopt" r0 r1 r2 r3 r4))
      (74 ("getsockopt" r0 r1 r2 r3 r4))
      (75 ("shutdown" r0 r1))
      (76 ("getsockname" r0 r1 r2))
      (77 ("getpeername" r0 r1 r2))
      (78 ("socketpair" r0 r1 r2 r3))
      (81 (:pause))                                ; wait-line
      (82 (:rdtsc))
      (83 (:itimer "setitimer" "getitimer"))
      (85 (:cpuid))                                ; cpuid(leaf, subleaf, u32 out[4]) -> 1 on x86, 0 elsewhere
      (86 (:xgetbv))                               ; xgetbv(index) -> the 64-bit register on x86, 0 elsewhere
      (87 (:clear-cache))
      ;; of a program without the C runtime alone: what its library (src/os/linux/libc/calls.c) makes threads from
      (88 (:helper 8))                             ; spawn(struct spawn *) -> the new thread's number
      (89 (:helper 9))                             ; start() -> struct start *
      (90 (:helper 10)))                           ; leave(cpu, mask, in-sig) -> switches back to cpu, restores mask, jumps to cpu.pc
    "(K FORM ...): what cbc's sys K is on a kernel (the file's head)")

  (defun syslin-number (numbering name)
    "the number of the call NAME in NUMBERING, or nil"
    (first (find name (os.unix:unix-numbering numbering) :key #'second :test #'string=)))

  (defun syslin-form (numbering forms)
    "the first of FORMS that NUMBERING has, each call's name its number, or nil: the system has none of them"
    (dolist (f forms nil)
      (when (eq (first f) :on)
        (setq f (and (eq (second f) numbering) (third f))))
      (let* ((callp (not (keywordp (first f))))
             (names (remove-if-not #'stringp (if callp (list (first f)) (rest f))))
             (numbers (mapcar (lambda (n) (syslin-number numbering n)) names)))
        (when (and f (notany #'null numbers))
          (return (cond (callp (list* :call (or (first numbers) (first f))
                                      (mapcar (lambda (a) (if (stringp a) (os.unix:unix-constant numbering :at a) a))
                                              (rest f))))
                        (numbers (cons (first f) numbers))
                        (t f)))))))

  (defun syslin-arg (reg arg)
    "the host's register REG loaded with ARG: the bitcode's word Rn, or a number"
    (if (symbolp arg)
        `(rec-load-gpr ,reg ,(or (position arg '(r0 r1 r2 r3 r4 r5)) (error "syslin: ~A is no argument" arg)))
        `(rec-mov-imm ,reg ,(ldb (byte 64 0) arg))))

  ;; x86-64's argument registers: rdi(7) rsi(6) rdx(2) r10(10) r8(8) r9(9)
  (defun syslin-x86-args (args)
    "ARGS in their registers, r10 (:context, which the loads read) last; the caller has saved r9 and r10"
    (let ((loads (loop for a in args for r in '(7 6 2 10 8 9) collect (syslin-arg r a))))
      (append (remove (nth 3 loads) loads :test #'eq) (and (nth 3 loads) (list (nth 3 loads))))))

  (defun syslin-x86-syscall-forms (nr)
    `((rec-mov-imm 0 ,nr)
      (syslin-x86-raw2 #x0F #x05)))

  (defun syslin-x86-entry-forms (form)
    (destructuring-bind (kind &optional a b &rest args) form
      (declare (ignore args))
      (case kind
        (:call
         `((aot-with-saved-ctx
             ,@(and (symbolp a) (list (syslin-arg 0 a))) ; before r10 goes
             ,@(syslin-x86-args (cddr form))
             ,@(if (symbolp a) '((syslin-x86-raw2 #x0F #x05)) (syslin-x86-syscall-forms a)))
           (rec-store-gpr 0 0)))
        (:exit
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-x86 (rec-form and.r/m32.imm32) 0 7 0 #xFF)
             ,@(syslin-x86-syscall-forms a))))
        (:seek
         `((aot-with-saved-ctx
             (rec-load-gpr 2 2)
             (rec-x86 (rec-form cmp.r/m64.imm8) 0 2 0 2)
             (rec-x86 (rec-form ja.rel32) 0 0 0 0)
             (let ((bad *rec-pos*) (done 0))
               (declare (type u32 bad done))
               (rec-load-gpr 7 0)
               (rec-load-gpr 6 1)
               ,@(syslin-x86-syscall-forms a)
               (rec-x86 (rec-glue :jump) 0 0 0 0)
               (setq done *rec-pos*)
               (rec-patch-rel32 bad)
               (rec-mov-imm 0 #xFFFFFFFFFFFFFFEA)
               (rec-patch-rel32 done)))
           (rec-store-gpr 0 0)))
        (:either
         `((aot-with-saved-ctx
             (rec-load-gpr 7 0)
             (rec-load-gpr 6 1)
             (rec-mov-imm 0 ,a)
             (rec-x86 (rec-form test.r/m64.r64) 6 6 0 0)
             (rec-x86 (rec-form je.rel32) 0 0 0 0)
             (let ((skip *rec-pos*))
               (declare (type u32 skip))
               (rec-mov-imm 0 ,b)
               (rec-patch-rel32 skip))
             (syslin-x86-raw2 #x0F #x05))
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
                 ,@(syslin-x86-syscall-forms b)
                 (rec-x86 (rec-glue :jump) 0 0 0 0)
                 (setq done *rec-pos*)
                 (rec-patch-rel32 do-set)
                 (rec-patch-rel32 also-set)
                 ,@(syslin-x86-syscall-forms a)
                 (rec-patch-rel32 done))))
           (rec-store-gpr 0 0)))
        (:const
         `((rec-mov-imm 0 ,a)
           (rec-store-gpr 0 0)))
        (:clear-cache
         `((rec-mov-imm 0 0)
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
             ,@(and b `((rec-mov-imm 6 ,b)))
             (rec-emit-entry-call (syslin-helper-sym ,a) 2))
           (rec-store-gpr 0 0)))
        (t (error "syslin: ~A is no form" form)))))

  ;; AArch64's: x0 to x5, the number in x8, svc #0, the result in x0 (:context = x19 and :membase = x20 stay)
  (defun syslin-a64-svc-forms (nr)
    `((rec-mov-imm 8 ,nr)
      (rec-a64 #xD4000001)))

  (defun syslin-a64-entry-forms (form)
    (destructuring-bind (kind &optional a b &rest args) form
      (declare (ignore args))
      (case kind
        (:call
         `(,@(loop for x in (cddr form) for r from 0 collect (syslin-arg r x))
           ,@(syslin-a64-svc-forms a)
           (rec-store-gpr 0 0)))
        (:exit
         `((rec-load-gpr 0 0)
           (rec-a64 (a64w ubfm-32 :rd 0 :rn 0 :n 0 :immr 0 :imms 7))
           ,@(syslin-a64-svc-forms a)))
        (:seek
         `((rec-load-gpr 2 2)
           (rec-mov-imm 9 2)
           (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn 9 :rm 2 :shift 0 :imm6 0))
           (let ((bad (rec-a64-bcond 3)) (done 0)) ; b.lo (2 < whence => whence > 2)
             (declare (type u32 bad done))
             (rec-load-gpr 0 0)
             (rec-load-gpr 1 1)
             ,@(syslin-a64-svc-forms a)
             (rec-a64 (a64w b-uncond :imm26 0))
             (setq done *rec-pos*)
             (rec-patch-rel32 bad)
             (rec-mov-imm 0 #xFFFFFFFFFFFFFFEA)
             (rec-patch-rel32 done))
           (rec-store-gpr 0 0)))
        (:either
         `((rec-load-gpr 0 0)
           (rec-load-gpr 9 1)
           (rec-mov-imm 8 ,a)
           (let ((skip (rec-aot-emit-branch-z-skip 9 0)))
             (declare (type u32 skip))
             (rec-mov-imm 8 ,b)
             (rec-patch-rel32 skip))
           (rec-a64 #xD4000001)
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
               ,@(syslin-a64-svc-forms b)
               (rec-a64 (a64w b-uncond :imm26 0))
               (setq done *rec-pos*)
               (rec-patch-rel32 do-set)
               (rec-patch-rel32 also-set)
               ,@(syslin-a64-svc-forms a)
               (rec-patch-rel32 done)))
           (rec-store-gpr 0 0)))
        (:const
         `((rec-mov-imm 0 ,a)
           (rec-store-gpr 0 0)))
        (:clear-cache
         `((rec-load-gpr 0 0)
           (rec-load-gpr 1 1)
           ;; the Arm ARM's sequence for code that a program wrote (B2.4.4), the lines' sizes from CTR_EL0:
           ;; dc cvau by the data line, dsb ish, ic ivau by the instruction line, dsb ish, isb
           (rec-a64 #xD53B0022) (rec-a64 #x52800083) (rec-a64 #xD3504C44) (rec-a64 #x9AC42064)
           (rec-a64 #x92400C45) (rec-a64 #x9AC52065) (rec-a64 #xD1000486) (rec-a64 #x8A260006)
           (rec-a64 #xEB0100DF) (rec-a64 #x54000082) (rec-a64 #xD50B7B26) (rec-a64 #x8B0400C6)
           (rec-a64 #x17FFFFFC) (rec-a64 #xD5033B9F) (rec-a64 #xD10004A6) (rec-a64 #x8A260006)
           (rec-a64 #xEB0100DF) (rec-a64 #x54000082) (rec-a64 #xD50B7526) (rec-a64 #x8B0500C6)
           (rec-a64 #x17FFFFFC) (rec-a64 #xD5033B9F) (rec-a64 #xD5033FDF)
           (rec-mov-imm 0 0)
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
           ,@(and b `((rec-mov-imm 1 ,b)))
           (rec-emit-entry-call (syslin-helper-sym ,a) 2)
           (rec-store-gpr 0 0)))
        (t (error "syslin: ~A is no form" form))))))

(defmacro define-syslin-helper-syms (&aux (n (length *syslin-helpers*)))
  `(progn
     (declaim (type (simple-array u32 (,n)) *syslin-helper-syms*))
     (defparameter *syslin-helper-syms* (make-array ,n :element-type '(unsigned-byte 32) :initial-element 0)
       "undefined ELF symbol index for each standalone helper, 0 before first use")))
(define-syslin-helper-syms)

(defun syslin-reset ()
  "clear cached standalone helper symbol indices before a new object"
  (dotimes (i (length *syslin-helper-syms*)) (setf (aref *syslin-helper-syms* i) 0))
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
    (case hk
      (:x86-64
        `(defun rec-aot-sys-native (k)
           "lower cbc sys K directly into native x86-64 Linux syscall or standalone helper code"
           (declare (type u32 k))
           (rec-flush-dirty)
           (case k
             ,@(loop for (k . forms) in *syslin-spec*
                     for form = (syslin-form (cdr (assoc :x86-64 *syslin-numbering*)) forms)
                     when form collect `(,k ,@(syslin-x86-entry-forms form)))
             (t
              (rec-mov-imm 0 #xFFFFFFFFFFFFFFDA) ; -ENOSYS (-38)
              (rec-store-gpr 0 0)))
           (rec-load-hot)
           nil))
      (:a64
        `(defun rec-aot-sys-native (k)
           "lower cbc sys K directly into native AArch64 Linux svc #0 or standalone helper code"
           (declare (type u32 k))
           (rec-flush-dirty)
           (case k
             ,@(loop for (k . forms) in *syslin-spec*
                     for form = (syslin-form (cdr (assoc :a64 *syslin-numbering*)) forms)
                     when form collect `(,k ,@(syslin-a64-entry-forms form)))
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
