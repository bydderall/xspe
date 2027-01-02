;;;; ppugaps.lisp - verify SAT-proved x86-64 plans for PPU algebraic shifts, fcmp, VMX float, rotate, shift, cmp-CR6 and element load/store.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((host (isel-host :x86))
      (names '(isa.ppc::sraw isa.ppc::srawi isa.ppc::srad isa.ppc::sradi
               isa.ppc::fcmpu isa.ppc::fcmpo
               isa.ppc::vmaxfp isa.ppc::vminfp isa.ppc::vnmsubfp
               isa.ppc::vrlb isa.ppc::vrlh isa.ppc::vrlw isa.ppc::vsrab
               isa.ppc::vcmpequb isa.ppc::vcmpequh isa.ppc::vcmpequw
               isa.ppc::vcmpgtub isa.ppc::vcmpgtuh isa.ppc::vcmpgtuw
               isa.ppc::vcmpgtsb isa.ppc::vcmpgtsh isa.ppc::vcmpgtsw
               isa.ppc::vcmpeqfp isa.ppc::vcmpgefp isa.ppc::vcmpgtfp
               isa.ppc::vcmpbfp
               isa.ppc::lvebx isa.ppc::lvehx isa.ppc::lvewx
               isa.ppc::stvebx isa.ppc::stvehx isa.ppc::stvewx)))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.ppc::ppu host :names names)
    ;; what a proof trusts is no refusal: named after the count of the instruction's plans
    (format t "ppu gaps: ~D/~D planned, ~D refusals~%" (length plans) (length names) (count-if-not #'note-trusts refusals))
    (dolist (nm names)
      (format t "  ~(~A~): ~D~@[, proved given ~{~A~^; ~}~]~%" (symbol-name nm) (length (cdr (assoc nm plans)))
              (some #'note-trusts (remove nm refusals :key #'first :test-not #'eq))))
    (unless (and (= (length plans) (length names)) (every #'note-trusts refusals))
      (error "isel_ppugaps: refusals ~S" refusals))))
