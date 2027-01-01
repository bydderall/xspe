;;;; linux-aapcs64.lisp - Linux user-mode entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.linux.main)

(define-linux-machine isa.a64:a64 isa.a64:a64-step :exception isa.a64:a64-exc :syscall isa.a64:+exc-syscall+
  :tls isa.a64:a64-tpidr) ; AAELF64
