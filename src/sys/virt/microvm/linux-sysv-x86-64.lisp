;;;; linux-sysv-x86-64.lisp - Linux user-mode entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.linux.main)

(defun syscall-size (pc)
  (declare (type u64 pc))
  (if (= (mem-read 16 pc :le) #x050F) 2 0)) ; [SDM] SYSCALL

(define-linux-machine isa.x86:x86 isa.x86:x86-step :trap syscall-size :reset ((isa.x86:x86-cache-flush))
  :tls isa.x86:x86-fsbase) ; X86PSABI
