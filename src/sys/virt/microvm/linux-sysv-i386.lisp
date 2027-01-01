;;;; linux-sysv-i386.lisp - Linux user-mode entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.linux.main)

(defun int80-size (pc)
  (declare (type u32 pc))
  (if (= (mem-read 16 pc :le) #x80CD) 2 0)) ; [SDM] INT imm8, [MANSYSCALL]

(define-linux-machine isa.i386:i386 isa.i386:i386-step :trap int80-size :reset ((isa.i386:i386-cache-flush))
  :tls isa.i386:i386-gsbase) ; I386PSABI
