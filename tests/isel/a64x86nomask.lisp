;;;; a64x86nomask.lisp - A64 instructions whose plans rested on AVX-512, on an x86-64 with AVX2 and no AVX-512.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two kinds were interpreted there (#6615). The conversions to an integer that keep the flags: their invalid flag is
;;;; the operand's pattern past the last one that converts into the range, in any mode (src/core/fflagform.lisp's
;;;; CONVERSION-FLAGS), whatever conversions the host has. And the scalar shifts right of 64 bits: a count of 64, and the
;;;; rounding (src/core/intdiv.lisp's SAR-ALTERNATIVES). Printed: the last patterns by format, mode and range, each rule
;;;; against what it stands for, then the plans' prices. tests/isel/hostzen3.lisp is the build CPU.

(in-package :isel)

(let ((*print-pretty* nil))
  (dolist (fmt '(:f32 :f64))
    (dolist (rm '(:rne :rna :rtz :rup :rdn))
      (loop for (name lo hi) in `((:s64 ,(- (ash 1 63)) ,(1- (ash 1 63))) (:u64 0 ,(1- (ash 1 64)))
                                  (:s32 ,(- (ash 1 31)) ,(1- (ash 1 31))) (:u32 0 ,(1- (ash 1 32))))
            do (let* ((a (if (eq fmt :f32) '(wrap 32 (:reg a)) '(:reg a)))
                      (flags `(fflags fcvt-to-int ,fmt ,rm ,a ,lo ,hi))
                      (as (first (conversion-flags flags #'simp (constantly nil)))))
                 (format t "~(~A ~A ~A~): the last ~{~X~^ and ~}; ~:[the host's own~;~:*~(~A~)~]~%" fmt rm name
                         (core::conversion-last fmt rm lo hi) (and as (first (prove-same flags as))))))))
  (let ((*field-widths* '((n . 6))))
    (dolist (e '((wrap 64 (ash (sext 64 (wrap 64 (:reg a))) (- (- 64 n))))
                 (wrap 64 (ash (+ (sext 64 (wrap 64 (:reg a))) (ash 1 (- (- 64 n) 1))) (- (- 64 n))))))
      (let ((as (first (sar-alternatives e #'const-range))))
        (format t "~(~S~)~%  as ~(~S~): proved at ~D of the 64 counts~%" e as
                (loop for n below 64 count (eq (first (prove-same (simp (subst n 'n e)) (simp (subst n 'n as)))) :proved))))))
  (let ((names '(isa.a64::fcvtms-advsimd isa.a64::fcvtps-advsimd-bulk-simd isa.a64::fcvtmu-advsimd isa.a64::fcvtpu-advsimd-bulk-simd
                 isa.a64::fcvtas-float-64 isa.a64::fcvtzu-float-int-32
                 isa.a64::sshr-advsimd isa.a64::ssra-advsimd isa.a64::srshr-advsimd isa.a64::srsra-advsimd
                 ;; its flag is the 65th bit of a lane's sum, which no lane holds (FACTOR-PACKED-LANE-ADD)
                 isa.a64::uqadd-advsimd)))
    (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (isel-host :x86) :names names)
      (print-auto-pair "a64 conversions and 64-bit shifts -> x86-64 without AVX-512" 'isa.a64::a64 plans refusals)
      (dolist (name names)
        (format t "~(~A~): ~:[no plan~;~:*~{~D~^, ~}~]~%" name (mapcar #'first (cdr (assoc name plans))))))))
