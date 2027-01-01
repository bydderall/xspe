;;;; cpu-a64.lisp - an AArch64 guest's CPU by the names no ISA owns (cpu.lisp's end), for the run loop of cpurun.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One state (*CPU*) of src/isa/arm/a64, the el0 model, interpreted. X18 is the thread's block and a program's
;;;; functions leave it alone ([MSARM64ABI], "Integer registers"). A call's return address is X30, not a stack word: a
;;;; thunk's call returns there, and a guest call made inside one keeps X30 over it.

(in-package :sys.x64)

(declaim (type isa.a64:a64 *cpu*))
(defparameter *cpu* (isa.a64:make-a64))

(defconstant +cpu-gprs+ 32 "X0-X30, and the stack pointer at 31")
(defconstant +cpu-step-ok+ isa.a64:+exc-none+)
(defconstant +cpu-step-fetch+ 255)
(defmacro cpu-step-at (pc) (declare (ignore pc)) `(progn (isa.a64:a64-step *cpu*) (isa.a64:a64-exc *cpu*)))
(defmacro cpu-step-fault-p (s) (declare (ignore s)) t)

(defmacro cpu-reg (n) `(aref (isa.a64:a64-x *cpu*) ,n))
(defmacro cpu-set-reg (n v) `(setf (aref (isa.a64:a64-x *cpu*) ,n) ,v))
(defmacro cpu-pc () `(isa.a64:a64-pc *cpu*))
(defmacro cpu-set-pc (v) `(setf (isa.a64:a64-pc *cpu*) ,v))
(defmacro cpu-sp () `(cpu-reg 31))
(defmacro cpu-set-sp (v) `(cpu-set-reg 31 ,v))
(defmacro cpu-ret () `(cpu-reg 0))
(defmacro cpu-set-ret (v) `(cpu-set-reg 0 ,v))
(defmacro cpu-cpuid (leaf sub reg) "AArch64 has no CPUID" (declare (ignore leaf sub reg)) 0)
(defmacro cpu-status () "NZCV, where SPSR has it" `(ash (isa.a64:a64-nzcv *cpu*) 28))
(defmacro cpu-set-status (v) `(setf (isa.a64:a64-nzcv *cpu*) (ldb (byte 4 28) ,v)))
(defmacro cpu-teb () `(cpu-reg 18))
(defmacro cpu-set-teb (v) `(cpu-set-reg 18 ,v))
(defmacro cpu-fault-kind () `(isa.a64:a64-exc *cpu*))
(defmacro cpu-set-fault-kind (v) `(setf (isa.a64:a64-exc *cpu*) ,v))
(defmacro cpu-code-changed () "the el0 model decodes each instruction as it runs it: nothing is kept" nil)
(defmacro cpu-vec (n) `(aref (isa.a64:a64-v *cpu*) ,n))
(defmacro cpu-set-vec (n v) `(setf (aref (isa.a64:a64-v *cpu*) ,n) ,v))
(defmacro cpu-fpcr () `(wrap 32 (isa.a64:a64-fpcr *cpu*)))
(defmacro cpu-set-fpcr (v) `(setf (isa.a64:a64-fpcr *cpu*) ,v))
(defmacro cpu-fpsr () `(wrap 32 (isa.a64:a64-fpsr *cpu*)))
(defmacro cpu-set-fpsr (v) `(setf (isa.a64:a64-fpsr *cpu*) ,v))

(defun cpu-fp-save (ea)
  "V0-V31, then FPCR and FPSR: 520 bytes at EA, this area's own layout"
  (declare (type u64 ea))
  (dotimes (i 32)
    (let ((v (cpu-vec i)))
      (declare (type (unsigned-byte 128) v))
      (mem-write 64 (+ ea (* 16 i)) (ldb (byte 64 0) v) :le)
      (mem-write 64 (+ ea (* 16 i) 8) (ldb (byte 64 64) v) :le)))
  (mem-write 32 (+ ea 512) (cpu-fpcr) :le)
  (mem-write 32 (+ ea 516) (cpu-fpsr) :le)
  nil)

(defun cpu-fp-load (ea)
  (declare (type u64 ea))
  (dotimes (i 32)
    (cpu-set-vec i (logior (mem-read 64 (+ ea (* 16 i)) :le) (ash (mem-read 64 (+ ea (* 16 i) 8) :le) 64))))
  (cpu-set-fpcr (mem-read 32 (+ ea 512) :le))
  (cpu-set-fpsr (mem-read 32 (+ ea 516) :le))
  nil)

(defmacro cpu-return-address () `(cpu-reg 30))
(defmacro cpu-caller-sp () `(cpu-sp))
(defmacro cpu-leave () `(cpu-set-pc (cpu-reg 30)))
(defmacro cpu-thunk-begin () nil)
(defmacro cpu-call-state () `(cpu-reg 30))
(defmacro cpu-set-call-state (v) `(cpu-set-reg 30 ,v))
(defmacro cpu-call-frame (ret)
  "the registers as a call makes them: the stack pointer a multiple of 16, the return address RET in X30"
  `(progn (cpu-set-sp (logand (cpu-sp) (lognot 15)))
          (cpu-set-reg 30 ,ret)))
(defmacro cpu-call-args (ret &rest args)
  `(progn (cpu-call-frame ,ret)
          ,@(loop for a in args for i from 0 collect `(cpu-set-reg ,i ,a))))

(defun cpu-arg (i)
  "in a thunk's call: integer argument I (from 0), X0-X7 then the stack's 8-byte slots ([MSARM64ABI], \"Parameter
   passing\"; the unnamed arguments of a variadic function are passed so too, a double's bits in an X register)"
  (declare (type u64 i))
  (if (< i 8) (cpu-reg (wrap 5 i)) (mem-read 64 (+ (cpu-sp) (* 8 (- i 8))) :le)))

(defun cpu-reset-registers ()
  (let ((c *cpu*))
    (dotimes (i 32) (setf (aref (isa.a64:a64-x c) i) 0 (aref (isa.a64:a64-v c) i) 0))
    (setf (isa.a64:a64-nzcv c) 0 (isa.a64:a64-fpcr c) 0 (isa.a64:a64-fpsr c) 0 (isa.a64:a64-tpidr c) 0
          (isa.a64:a64-exc c) 0 (isa.a64:a64-excl-on c) 0 (isa.a64:a64-pc c) 0))
  nil)

(defun cpu-say-state ()
  (say 0 "cpu: instruction " (hex (mem-read 32 (cpu-pc) :le) 8))
  (dotimes (i 8)
    (let ((k (* 4 i)))
      (say 0 "cpu: x" (udec k) " " (hex (cpu-reg k) 16) " " (hex (cpu-reg (+ k 1)) 16) " " (hex (cpu-reg (+ k 2)) 16) " "
           (hex (cpu-reg (+ k 3)) 16))))
  nil)
