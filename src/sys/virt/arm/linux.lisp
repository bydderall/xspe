;;;; linux.lisp - ARM Virt at EL0, with the process ABI in place of the board.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.arm.linux
  (:use :cl :core :lib :isa.a64 :os.unix :run))
(in-package :sys.virt.arm.linux)

(declaim (type a64 *cpu*) (type u64 *insns*))
(defvar *cpu* (make-a64))
(defparameter *insns* 0)

(define-machine-options "IMAGE: static Linux ELF executable")
(define-state :packages (:sys.virt.arm.linux :os.unix))
(define-machine-counters :insns *insns*)
(define-unix-dispatch linux-call linux-a64 :console os.linux::linux-console)

(defmacro arm-call (cpu)
  (let* ((conv (unix-system-fact 'linux-a64 :conv))
         (reg (lambda (name) `(aref (a64-x ,cpu) ,(parse-integer name :start 1)))))
    `(setf ,(funcall reg (unix-conv-fact conv :result))
           (unix-result-word linux-a64
              (linux-call ,(funcall reg (unix-conv-fact conv :number))
                          ,@(mapcar reg (unix-conv-fact conv :args)))))))

(defun machine-options-check ()
  (setq *opt-no-gpu* 1)
  0)

(defun machine-boot ()
  (unix-reset)
  (setq *insns* 0 *fmt-verbose* (min *opt-log* 3))
  (setq os.linux::*console-buffer* (stage-alloc os.linux::+console-bytes+))
  (when (= os.linux::*console-buffer* 0) (return-from machine-boot fmt-e-space))
  (host-wmem-reserve (os.linux::linux-space linux-a64))
  (let ((r (os.linux::linux-load *opt-image*)))
    (when (= r fmt-ok)
      (setf (a64-pc *cpu*) os.linux::*linux-entry*
            (a64-npc *cpu*) os.linux::*linux-entry*
            (a64-exc *cpu*) +exc-none+
            (aref (a64-x *cpu*) 31) os.linux::*linux-sp*))
    r))

(defun machine-open () 0)
(defun machine-peek (address) (declare (type u64 address)) (wmem-read 32 address))
(defun machine-exit-status () (wrap 8 *unix-status*))

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (let ((cpu *cpu*))
    (declare (type a64 cpu))
    (loop while (and (= *unix-stopped* 0) (or (= *opt-insns* 0) (< *insns* *opt-insns*)))
          do (a64-step cpu)
             (incf *insns*)
             (when (/= (a64-exc cpu) +exc-none+)
               (unless (= (a64-exc cpu) +exc-syscall+)
                 (say 0 "Linux exception " (udec (a64-exc cpu)) " at " (hex (a64-pc cpu) 16))
                 (return-from machine-run +run-fault+))
               (setf (a64-exc cpu) +exc-none+
                     (a64-pc cpu) (wrap 64 (+ (a64-pc cpu) 4))
                     (a64-npc cpu) (a64-pc cpu))
               (arm-call cpu))))
  (if (= *unix-stopped* 0) +run-go+ +run-exit+))

(defun machine-summary (real-us) (declare (type u64 real-us) (ignore real-us)) nil)
(define-machine-entry)
