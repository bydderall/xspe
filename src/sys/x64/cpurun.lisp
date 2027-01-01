;;;; cpurun.lisp - the run loop, the HLE's thunks and the calls into guest code of a CPU that is not x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What cpu.lisp does for x86-64, by the names no ISA owns (the end of cpu.lisp lists them): it comes after the CPU's
;;;; own file (cpu-i386.lisp, cpu-a64.lisp), which also defines
;;;;
;;;;   (cpu-reset-registers)        every register as a fresh process has them
;;;;   (cpu-step-at pc) -> a stop   the instruction at PC run: +CPU-STEP-OK+, or what stopped it; the pc stays there
;;;;   (cpu-step-fault-p stop)      the stop is a fault the operating system may take (CPU-FAULT)
;;;;   (cpu-say-state)              the registers and the last instruction, for the stop report
;;;;   (cpu-call-args ret a0 a1 a2 a3)   the stack and the registers as a call with four word arguments makes them
;;;;   (cpu-call-state)             a word a nested guest call would lose: kept over it, given to (cpu-set-call-state v)
;;;;   (cpu-thunk-begin)            a thunk's call begins
;;;;
;;;; cpu.lisp keeps its own copy of the loop: the Xbox Series X|S and the Orbis family run on it, and its order of
;;;; definitions is theirs. Wanted: cpu.lisp as an ISA's file like the two others, over this one.

(in-package :sys.x64)

(defconstant +cpu-go+ 0)
(defconstant +cpu-returned+ 1)
(defconstant +cpu-stop+ 2)
(defconstant +return-thunk+ (+ +thunk-base+ +thunk-size+ -16))
(defconstant +exit-thunk+ (+ +thunk-base+ +thunk-size+ -32) "the program's entry returns here: it exited")

(declaim (type u64 *cpu-insns* *exit-code*) (type u8 *cpu-stopped* *cpu-rip-set*) (type u32 *cpu-nested*))
(defparameter *cpu-insns* 0)
(defparameter *cpu-stopped* 0)       ; 1 once the program exited or faulted
(defparameter *exit-code* 0)
(defparameter *cpu-nested* 0)        ; guest calls running
(defparameter *cpu-rip-set* 0)       ; 1: the thunk's call set the pc itself

(defun cpu-clear ()
  "every register as a fresh process has them, no fault, no instruction run"
  (cpu-reset-registers)
  (setq *cpu-insns* 0 *cpu-stopped* 0 *cpu-rip-set* 0 *cpu-nested* 0)
  (cpu-code-changed)
  nil)

(declaim (type (simple-array u64 (16)) *cpu-trail*) (type u32 *cpu-trail-n*))
(defparameter *cpu-trail* (make-array 16 :element-type 'u64 :initial-element 0))  ; the last addresses run
(defparameter *cpu-trail-n* 0)

(defun say-trail ()
  "the last 16 addresses run, oldest first"
  (host-write-string "cpu: trail")
  (dotimes (i 16)
    (host-write-string " ") (host-write-hex (aref *cpu-trail* (wrap 4 (+ *cpu-trail-n* i))) 1))
  (host-newline))

(defun say-stop (code)
  (declare (type u32 code))
  (say 0 "cpu: stop " (udec code) " at " (hex (cpu-pc) 8) " fault " (udec (cpu-fault-kind)) " after " (udec *cpu-insns*)
       " instructions")
  (cpu-say-state)
  (say-trail))

;; the hooks the operating system defines again, as cpu.lisp's
(declaim (notinline cpu-fault thunk-call cpu-fetch-ok))
(defun cpu-fault () 0)
(defun thunk-call (pc)
  "the guest called the thunk at PC (not the return thunk): run what is bound there"
  (declare (type u64 pc))
  (say 1 "cpu: a call of thunk " (hex pc 8) " with no HLE")
  (cpu-set-ret 0)
  nil)
(defun cpu-fetch-ok (pc)
  "1 when code may run at PC, else 0 with the fault's kind set"
  (declare (type u64 pc) (ignorable pc))
  1)

(defun thunk-enter (pc)
  (declare (type u64 pc))
  (cpu-thunk-begin)
  (thunk-call pc)
  (cond ((= *cpu-rip-set* 1) (setq *cpu-rip-set* 0))
        ((= *cpu-stopped* 1) nil)
        (t (cpu-leave)))
  nil)

(defun cpu-run (n)
  "run at most N instructions -> +CPU-GO+, +CPU-RETURNED+ or +CPU-STOP+"
  (declare (type u64 n))
  (let ((k 0) (r +cpu-go+))
    (declare (type u64 k) (type u32 r))
    (loop while (and (< k n) (= r +cpu-go+))
          do (let ((pc (cpu-pc)))
               (declare (type u64 pc))
               (if (and (>= pc +thunk-base+) (< pc (+ +thunk-base+ +thunk-size+)))
                   (if (= pc +return-thunk+)
                       (setq r +cpu-returned+)
                       (progn (thunk-enter pc)
                              (when (= *cpu-stopped* 1) (setq r +cpu-stop+))))
                   (let ((s (if (= (cpu-fetch-ok pc) 1) (cpu-step-at pc) +cpu-step-fetch+)))
                     (declare (type u32 s))
                     (setf (aref *cpu-trail* (wrap 4 *cpu-trail-n*)) pc
                           *cpu-trail-n* (wrap 32 (+ *cpu-trail-n* 1)))
                     (setq k (+ k 1))
                     (unless (or (= s +cpu-step-ok+) (and (cpu-step-fault-p s) (= (cpu-fault) 1)))
                       (say-stop s)
                       (when (= *exit-code* 0)
                         (setq *exit-code* (if (/= (cpu-fault-kind) 0) (cpu-fault-kind) 1)))
                       (setq *cpu-stopped* 1 r +cpu-stop+))))))
    (setq *cpu-insns* (+ *cpu-insns* k))
    r))

(declaim (notinline guest-call))
(defun guest-call (addr a0 a1 a2 a3)
  "call the guest function at ADDR with A0-A3, four word arguments of the machine's ABI, and run until it returns ->
   its result; the pc and the stack pointer as they were"
  (declare (type u64 addr a0 a1 a2 a3))
  (let ((saved-pc (cpu-pc)) (saved-sp (cpu-sp)) (kept (cpu-call-state)) (r +cpu-go+))
    (declare (type u64 saved-pc saved-sp kept) (type u32 r))
    (setq *cpu-nested* (+ *cpu-nested* 1))
    (cpu-call-args +return-thunk+ a0 a1 a2 a3)
    (cpu-set-pc addr)
    (loop while (= r +cpu-go+) do (setq r (cpu-run 1000000)))
    (when (= r +cpu-returned+)
      (cpu-set-pc saved-pc)
      (cpu-set-sp saved-sp)
      (cpu-set-call-state kept))
    (setq *cpu-nested* (- *cpu-nested* 1))
    (cpu-ret)))
