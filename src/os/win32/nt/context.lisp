;;;; context.lisp - a thread's CONTEXT: the CPU's registers written to and read from the guest's structure.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is the NT target's (target.lisp's :context; model/<target>.lisp has the offsets and their sources):
;;;; CONTEXT-SAVE and CONTEXT-LOAD are made from its groups, each asked by its ContextFlags bit. Of each of its entries
;;;; the register is read and written by the CPU's neutral names (src/sys/x64/cpu.lisp).
;;;;
;;;; The segment selectors are Windows x64's user ones: CS 33h, DS, ES, GS and SS 2Bh, FS 53h ([WINESRC]
;;;; dlls/ntdll/unwind.h, context_arm_to_x64, the x64 CONTEXT Windows gives an ARM64EC thread), and an IA-32
;;;; thread's CS 23h ([WINESRC] dlls/ntdll/unix/signal_arm64.c, an i386 thread's). A load of a segment register
;;;; changes nothing (the segments are flat, [SDM] Vol. 3A, 3.4.4).

(in-package :os.win32)

;; the selector of segment register N (ES CS SS DS FS GS: 0..5)
(defun win-sel (n)
  (declare (type u8 n))
  (case n (1 (nt-case (:x86 #x23) (t #x33))) (4 #x53) (t #x2B)))

(defconstant +context-size+ (nt-fact :context :size))
(defconstant +context-control+ 1)
(defconstant +context-integer+ (nt-case ((:x64 :x86 :arm64) 2) (:ia64 8) (t 4)))
(defconstant +context-full+ (nt-fact :context :full))
(defconstant +context-all+ (nt-fact :context :all))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nt-context-store (e)
    "the forms that write the entry E of the CONTEXT at CTX from the CPU"
    (let ((w (nt-word)))
      (flet ((at (o) `(+ ctx ,o)))
        (ecase (first e)
          (:reg (destructuring-bind (n off count) (rest e)
                  `((dotimes (i ,count) (mem-write ,w (+ ctx ,off (* ,(floor w 8) i)) (cpu-reg (+ ,n i)) :le)))))
          (:pc `((mem-write ,w ,(at (second e)) (cpu-pc) :le)))
          (:sp `((mem-write ,w ,(at (second e)) (cpu-sp) :le)))
          (:status `((mem-write 32 ,(at (second e)) (wrap 32 (cpu-status)) :le)))
          (:sel `((mem-write ,(fourth e) ,(at (third e)) (win-sel ,(second e)) :le)))
          (:fx `((cpu-fx-save ,(at (second e)))))
          (:fsave `((cpu-fsave ,(at (second e)))))
          (:mxcsr `((mem-write 32 ,(at (second e)) (wrap 32 (cpu-mxcsr)) :le)))
          (:vec `((dotimes (i ,(third e))
                    (let ((v (cpu-vec i)) (a (+ ctx ,(second e) (* 16 i))))
                      (declare (type (unsigned-byte 128) v) (type u64 a))
                      (mem-write 64 a (ldb (byte 64 0) v) :le)
                      (mem-write 64 (+ a 8) (ldb (byte 64 64) v) :le)))))
          (:fpcr `((mem-write 32 ,(at (second e)) (cpu-fpcr) :le)))
          (:fpsr `((mem-write 32 ,(at (second e)) (cpu-fpsr) :le)))))))

  (defun nt-context-fetch (e)
    "the forms that set the CPU's register from the entry E of the CONTEXT at CTX"
    (let ((w (nt-word)))
      (flet ((at (o) `(+ ctx ,o)))
        (ecase (first e)
          (:reg (destructuring-bind (n off count) (rest e)
                  `((dotimes (i ,count) (cpu-set-reg (+ ,n i) (mem-read ,w (+ ctx ,off (* ,(floor w 8) i)) :le))))))
          (:pc `((cpu-set-pc (mem-read ,w ,(at (second e)) :le)) (setq *cpu-rip-set* 1)))
          (:sp `((cpu-set-sp (mem-read ,w ,(at (second e)) :le))))
          (:status `((cpu-set-status (logior ,(fourth e) (logand (mem-read 32 ,(at (second e)) :le) ,(third e))))))
          (:sel nil)
          (:fx `((cpu-fx-load ,(at (second e)))))
          (:fsave `((cpu-fload ,(at (second e)))))
          (:mxcsr `((cpu-set-mxcsr (mem-read 32 ,(at (second e)) :le))))
          (:vec `((dotimes (i ,(third e))
                    (let ((a (+ ctx ,(second e) (* 16 i))))
                      (declare (type u64 a))
                      (cpu-set-vec i (logior (mem-read 64 a :le) (ash (mem-read 64 (+ a 8) :le) 64)))))))
          (:fpcr `((cpu-set-fpcr (mem-read 32 ,(at (second e)) :le))))
          (:fpsr `((cpu-set-fpsr (mem-read 32 ,(at (second e)) :le)))))))))

(defmacro define-nt-context ()
  "CONTEXT-SAVE and CONTEXT-LOAD of the target; a load does the CONTROL group (the pc) last"
  (let* ((groups (nt-get (nt-target-name) :context :regs))
         (control (remove 1 groups :key #'first :test-not #'eql))
         (others (remove 1 groups :key #'first)))
    (flet ((made (groups how)
             (loop for (mask . entries) in groups
                   for forms = (loop for e in entries append (funcall how e))
                   when forms collect `(when (/= (logand flags ,mask) 0) ,@forms))))
      `(progn
         (defun context-save (ctx flags)
           "the CPU's registers that FLAGS names written in the CONTEXT at CTX (its ContextFlags FLAGS)"
           (declare (type u64 ctx) (type u32 flags))
           (mem-write 32 (+ ctx (nt-fact :context :flags)) flags :le)
           ,@(made groups #'nt-context-store)
           nil)
         (defun context-load (ctx)
           "the CPU's registers read from the CONTEXT at CTX, those its ContextFlags name; the pc set by it"
           (declare (type u64 ctx))
           (let ((flags (mem-read 32 (+ ctx (nt-fact :context :flags)) :le)))
             ,@(made others #'nt-context-fetch)
             ,@(made control #'nt-context-fetch))
           nil)))))

(define-nt-context)
