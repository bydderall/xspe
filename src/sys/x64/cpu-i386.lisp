;;;; cpu-i386.lisp - an IA-32 guest's CPU by the names no ISA owns (cpu.lisp's end), for the run loop of cpurun.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One state (*CPU*) of src/isa/x86/ia32, interpreted. Addresses are u64 here as in the rest of the area and 32 bits
;;;; in the registers: a write wraps them. The FS segment's base is the thread's block ([RCHEN-TEB]).
;;;;
;;;; A thunk's call returns as RET n does: the return address is popped, then *CPU-CALLEE-POP* bytes of arguments, which
;;;; the call sets (a stdcall function's; 0 for cdecl, [MSX86ABI]).

(in-package :sys.x64)

(declaim (type isa.i386:i386 *cpu*) (type u32 *cpu-callee-pop*))
(defparameter *cpu* (isa.i386:make-i386))
(defparameter *cpu-callee-pop* 0)    ; the argument bytes the thunk's call takes off the stack

(defconstant +cpu-gprs+ 8)
(defconstant +cpu-step-ok+ isa.i386:+i386-ok+)
(defconstant +cpu-step-fetch+ isa.i386:+i386-fault+)
(defmacro cpu-step-at (pc) (declare (ignore pc)) `(isa.i386:i386-step *cpu*))
(defmacro cpu-step-fault-p (s) `(= ,s isa.i386:+i386-fault+))

(defmacro cpu-reg (n) `(aref (isa.i386:i386-gprs *cpu*) ,n))
(defmacro cpu-set-reg (n v) `(setf (aref (isa.i386:i386-gprs *cpu*) ,n) (wrap 32 ,v)))
(defmacro cpu-pc () `(isa.i386:i386-eip *cpu*))
(defmacro cpu-set-pc (v) `(setf (isa.i386:i386-eip *cpu*) (wrap 32 ,v)))
(defmacro cpu-sp () `(cpu-reg 4))
(defmacro cpu-set-sp (v) `(cpu-set-reg 4 ,v))
(defmacro cpu-ret () `(cpu-reg 0))
(defmacro cpu-set-ret (v) "a result of 32 bits or less: EAX" `(cpu-set-reg 0 ,v))
;; Gap: the host's: the user-mode description has no CPUID of its own to ask
(defmacro cpu-cpuid (leaf sub reg) `(host-cpuid ,leaf ,sub ,reg))
(defmacro cpu-status () `(isa.i386:i386-eflags *cpu*))
(defmacro cpu-set-status (v) `(setf (isa.i386:i386-eflags *cpu*) (wrap 32 ,v)))
(defmacro cpu-teb () `(isa.i386:i386-fsbase *cpu*))
(defmacro cpu-set-teb (v) `(setf (isa.i386:i386-fsbase *cpu*) (wrap 32 ,v)))
(defmacro cpu-fault-kind () `(isa.i386:i386-fault *cpu*))
(defmacro cpu-set-fault-kind (v) `(setf (isa.i386:i386-fault *cpu*) ,v))
(defmacro cpu-code-changed () `(isa.i386:i386-cache-flush))
(defmacro cpu-fx-save (ea) `(isa.i386::x87-fxsave *cpu* (wrap 32 ,ea)))
(defmacro cpu-fx-load (ea) `(isa.i386::x87-fxrstor *cpu* (wrap 32 ,ea)))
(defmacro cpu-fp-save (ea) `(cpu-fx-save ,ea))
(defmacro cpu-fp-load (ea) `(cpu-fx-load ,ea))
(defmacro cpu-mxcsr () `(isa.i386:i386-mxcsr *cpu*))
(defmacro cpu-set-mxcsr (v) `(setf (isa.i386:i386-mxcsr *cpu*) (wrap 32 ,v)))
(defmacro cpu-fsw () `(isa.i386:i386-fsw *cpu*))
(defmacro cpu-fcw () `(isa.i386:i386-fcw *cpu*))

(defun cpu-fsave (ea)
  "the 112 bytes of a CONTEXT's FloatSave at EA: FNSAVE's 32-bit protected-mode image ([SDM] Vol. 1, Figure 8-9: the
   control, status and tag words, four words of the last instruction's pointers, not kept: 0, then ST(0)-ST(7), 10 bytes
   each) and a word more, 0"
  (declare (type u64 ea))
  (let ((c *cpu*))
    (dotimes (i 28) (mem-write 32 (+ ea (* 4 i)) 0 :le))
    (mem-write 32 ea (isa.i386:i386-fcw c) :le)
    (mem-write 32 (+ ea 4) (isa.i386:i386-fsw c) :le)
    (mem-write 32 (+ ea 8) (isa.i386:i386-ftw c) :le)
    (dotimes (i 8)
      (let ((v (aref (isa.i386:i386-st c) (logand (+ (ash (isa.i386:i386-fsw c) -11) i) 7))) (a (+ ea 28 (* 10 i))))
        (declare (type (unsigned-byte 128) v) (type u64 a))
        (mem-write 64 a (ldb (byte 64 0) v) :le)
        (mem-write 16 (+ a 8) (ldb (byte 16 64) v) :le))))
  nil)

(defun cpu-fload (ea)
  "the x87 registers from the image of CPU-FSAVE at EA (FRSTOR)"
  (declare (type u64 ea))
  (let ((c *cpu*))
    (setf (isa.i386:i386-fcw c) (mem-read 16 ea :le)
          (isa.i386:i386-fsw c) (mem-read 16 (+ ea 4) :le)
          (isa.i386:i386-ftw c) (mem-read 16 (+ ea 8) :le))
    (dotimes (i 8)
      (let ((a (+ ea 28 (* 10 i))))
        (declare (type u64 a))
        (setf (aref (isa.i386:i386-st c) (logand (+ (ash (isa.i386:i386-fsw c) -11) i) 7))
              (logior (mem-read 64 a :le) (ash (mem-read 16 (+ a 8) :le) 64))))))
  nil)

(defun cpu-push (v)
  (declare (type u64 v))
  (cpu-set-sp (- (cpu-sp) 4))
  (mem-write 32 (cpu-sp) (wrap 32 v) :le))

(defun cpu-pop ()
  (let ((v (mem-read 32 (cpu-sp) :le)))
    (cpu-set-sp (+ (cpu-sp) 4))
    v))

(defmacro cpu-return-address () `(mem-read 32 (cpu-sp) :le))
(defmacro cpu-caller-sp ()
  "after the return address; the arguments a stdcall function takes off are the caller's to add" `(wrap 32 (+ (cpu-sp) 4)))
(defmacro cpu-leave ()
  `(progn (cpu-set-pc (cpu-pop))
          (cpu-set-sp (+ (cpu-sp) *cpu-callee-pop*))
          (setq *cpu-callee-pop* 0)))
(defmacro cpu-thunk-begin () `(setq *cpu-callee-pop* 0))
(defmacro cpu-call-state () `*cpu-callee-pop*)
(defmacro cpu-set-call-state (v) `(setq *cpu-callee-pop* (wrap 32 ,v)))
(defmacro cpu-call-frame (ret)
  "the stack as a call makes it: 16 bytes for arguments, a multiple of 16, below them the return address RET"
  `(progn (cpu-set-sp (- (logand (cpu-sp) #xFFFFFFF0) 16))
          (cpu-push ,ret)))
(defmacro cpu-call-args (ret &rest args)
  `(progn (cpu-call-frame ,ret)
          ,@(loop for a in args for i from 0 collect `(mem-write 32 (+ (cpu-sp) ,(+ 4 (* 4 i))) (wrap 32 ,a) :le))))

(defun cpu-arg (i)
  "in a thunk's call: word I (from 0) of a stdcall or cdecl function's arguments"
  (declare (type u64 i))
  (mem-read 32 (+ (cpu-sp) 4 (* 4 i)) :le))

(defun cpu-reset-registers ()
  (let ((c *cpu*))
    (dotimes (i 8) (setf (aref (isa.i386:i386-gprs c) i) 0 (aref (isa.i386:i386-xmm c) i) 0 (aref (isa.i386:i386-st c) i) 0))
    ;; EFLAGS' reserved bit 1; the x87 and MXCSR as state.lisp has them at reset
    (setf (isa.i386:i386-eflags c) 2 (isa.i386:i386-mxcsr c) #x1F80 (isa.i386:i386-fcw c) #x37F (isa.i386:i386-fsw c) 0
          (isa.i386:i386-ftw c) #xFFFF (isa.i386:i386-fault c) 0 (isa.i386:i386-fsbase c) 0 (isa.i386:i386-gsbase c) 0
          (isa.i386:i386-eip c) 0)
    (setq *cpu-callee-pop* 0))
  nil)

(defun cpu-say-state ()
  (host-write-string "cpu: form ") (isa.i386:i386-say-form isa.i386:*i386-last-form*) (host-newline)
  (say 0 "cpu: eax " (hex (cpu-reg 0) 8) " ecx " (hex (cpu-reg 1) 8) " edx " (hex (cpu-reg 2) 8) " ebx " (hex (cpu-reg 3) 8))
  (say 0 "cpu: esp " (hex (cpu-reg 4) 8) " ebp " (hex (cpu-reg 5) 8) " esi " (hex (cpu-reg 6) 8) " edi " (hex (cpu-reg 7) 8))
  nil)
