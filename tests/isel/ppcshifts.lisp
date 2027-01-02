;;;; ppcshifts.lisp - the PPU's algebraic shifts down on the PowerPC host: each has a plan, without and with CR0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What a shift loses is described for any count, every bit from 64 up. SRAW's count has 6 bits: with that choice left in,
;;;; its carry was no form that the PowerPC host has a tile for.

(in-package :isel)

(let ((names '(isa.ppc::sraw isa.ppc::srawi isa.ppc::srad isa.ppc::sradi)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.ppc::ppu (isel-host :ppc) :names names :narrow-scalar t)
    (dolist (n names)
      (format t "~(~A~) on the PowerPC: ~:[no plan~;~:*~{~A~^, ~}~]~%" (symbol-name n) (mapcar #'first (cdr (assoc n plans)))))
    (when refusals (error "without a plan: ~S" refusals))))
