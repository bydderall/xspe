;; The C bitcode (src/isel/guest-cbc.lisp) on the hosts that no pair file names, the PowerPC's and the AArch64's: what
;; an ahead-of-time object of them stands on, which has no interpreter. Each host names the instructions that it has no
;; plan for; then each float instruction by its cheapest plan that leaves for no interpreter, with its cost and the
;; prover's verdict on the whole domain: the first NaN operand quieted, one default NaN of an invalid operation, 0 of a
;; NaN made an integer and the bounds of what does not fit.
;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isel)

(defun cbc-float-p (insn) (mentions-p (mapcar #'cdr (guest-writes insn nil)) '(fadd fsub fmul fdiv fsqrt fcvt int-to-f fcvt-to-int feq flt fle funord)))

(defun print-cbc-host (host)
  (let ((plans (cbc-host-search host)) (isel (isel-host host)))
    (flet ((name (x) (string-downcase (symbol-name x))))
      (format t "cbc -> ~A: ~D instructions, without a plan:~{ ~A~}~%" (name host) (length plans)
              (loop for (n . variants) in plans unless variants collect (name n)))
      (loop for (n . variants) in plans
            when (and variants (cbc-float-p (find-insn 'isa.cbc::cbc n)))
              do (let* ((whole (remove-if (lambda (v) (assoc '(:trap) (third v) :test #'equal)) variants))
                        (best (first (sort (copy-list (or whole variants)) #'< :key #'first))))
                   (format t "  ~A ~D ~(~A~)~:[, a NaN to the interpreter~;~]~%" (name n) (first best)
                           (first (prove-guest-variant 'isa.cbc::cbc isel n best)) whole))))))

(print-cbc-host :ppc)
(print-cbc-host :a64)
