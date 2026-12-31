;;;; gekkops.lisp - GameCube/Wii gekko (32-bit OEA + paired singles) derived seeds and x86-64 plans.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that declaring MSR, HID2 and PS1 in DEFREGS/DEFREACH for :oea/:paired-singles together
;;;; with src/sys/gc/start.lisp derives the three mode seeds (FPSCR[RN]=0, HID2[PSE]=1, MSR[FP]=1)
;;;; and produces SAT-proved x86-64 plans for #699's integer instructions, scalar FP, and paired singles.

(in-package :isel)

(format t "seeds: ~S~%" (guest-seeds 'isa.ppc::ppu))

(let ((names '(isa.ppc::rlwinm isa.ppc::srawi isa.ppc::cntlzw isa.ppc::mulhwu isa.ppc::divwu isa.ppc::slw
               isa.ppc::fmr isa.ppc::fabs isa.ppc::fneg isa.ppc::fnabs isa.ppc::fsel
               isa.ppc::fadd isa.ppc::fadds isa.ppc::fsub isa.ppc::fsubs
               isa.ppc::fmul isa.ppc::fmuls isa.ppc::fdiv isa.ppc::fdivs
               isa.ppc::fmadd isa.ppc::fmadds isa.ppc::fmsub isa.ppc::fmsubs
               isa.ppc::fnmadd isa.ppc::fnmadds isa.ppc::fnmsub isa.ppc::fnmsubs
               isa.ppc::frsp isa.ppc::fctiwz isa.ppc::fcmpu isa.ppc::fcmpo
               isa.ppc::ps_mr isa.ppc::ps_neg isa.ppc::ps_abs isa.ppc::ps_nabs
               isa.ppc::ps_merge00 isa.ppc::ps_merge01 isa.ppc::ps_merge10 isa.ppc::ps_merge11
               isa.ppc::ps_sel isa.ppc::ps_add isa.ppc::ps_sub
               isa.ppc::ps_mul isa.ppc::ps_muls0 isa.ppc::ps_muls1 isa.ppc::ps_div
               isa.ppc::ps_madd isa.ppc::ps_msub isa.ppc::ps_nmadd isa.ppc::ps_nmsub
               isa.ppc::ps_madds0 isa.ppc::ps_madds1
               isa.ppc::ps_sum0 isa.ppc::ps_sum1
               isa.ppc::ps_cmpu0 isa.ppc::ps_cmpo0 isa.ppc::ps_cmpu1 isa.ppc::ps_cmpo1)))
  (multiple-value-bind (plans refusals)
      (guest-plans 'isa.ppc::ppu (isel-host :x86) :names names :strategy :best :narrow-scalar t)
    (declare (ignore refusals))
    (format t "proved: ~D / ~D~%" (length plans) (length names))
    (dolist (n names)
      (let ((p (assoc n plans)))
        ;; a build of the PowerPC that keeps no float flags has, for a single, a plan of one operation behind a test (the
        ;; (:trap) write), one for a zero, and those of every case; the first's price is a third of the last's at most
        (format t "  ~(~A~): ~D~@[, ~{~D with a test~:[~; and cheap~]~}~]~%" n (length (cdr p))
                (let ((n (count '(:trap) (cdr p) :test (lambda (w v) (assoc w (third v) :test #'equal)))))
                  (and (plusp n) (list n (< (* 3 (caadr p)) (caar (last p)))))))))))
