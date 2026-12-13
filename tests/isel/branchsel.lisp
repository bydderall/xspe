;;;; branchsel.lisp - a guest's conditional branch on a host with no select: the next pc as a flag and a mask.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((*print-pretty* nil))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.rv64::rv64 (isel-host :ppc)
                   :names '(isa.rv64::jal isa.rv64::jalr isa.rv64::beq isa.rv64::bne isa.rv64::blt isa.rv64::bge
                            isa.rv64::bltu isa.rv64::bgeu))
    (print-auto-pair "rv64 -> ppu (no select)" 'isa.rv64::rv64 plans refusals)
    (dolist (p plans)
      (format t "~(~A~):~{ ~S~}~%" (first p) (cdr p)))))
