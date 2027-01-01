;;;; linux-lp64d.lisp - Linux user-mode entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.linux.main)

(define-linux-machine isa.rv64:rv64 isa.rv64:rv64-step :exception isa.rv64:rv64-exc :syscall isa.rv64:+exc-ecall+
  :tls "X4") ; RISC-V ELF psABI
