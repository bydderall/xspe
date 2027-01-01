;;;; linux-aapcs32.lisp - Linux user-mode entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.linux.main)

(define-linux-machine isa.a32:arm isa.a32:arm-step :exception isa.a32:arm-exc :syscall isa.a32:+exc-syscall+
  :tls isa.a32:arm-tpidruro) ; AAELF32
