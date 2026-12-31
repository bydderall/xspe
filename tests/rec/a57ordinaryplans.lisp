;;;; a57ordinaryplans.lisp - rec_a57_ordinary's plans: those of the instructions its programs have (as a57plans.lisp's).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((names (mapcar (lambda (n) (intern n :isa.a64))
                       '("FADD-FLOAT" "FSUB-FLOAT" "FMUL-FLOAT" "FNMUL-FLOAT" "FDIV-FLOAT" "FSQRT-FLOAT" "FMADD-FLOAT"
                         "FCVT-FLOAT" "FCMP-FLOAT-REG" "FCMPE-FLOAT-ZERO" "FCCMP-FLOAT" "FRINTM-FLOAT" "FRINTX-FLOAT"
                         "SCVTF-FLOAT-INT-32" "SCVTF-FLOAT-INT-64" "UCVTF-FLOAT-INT-64" "FCVTZS-FLOAT-INT-32"
                         "FCVTZS-FLOAT-INT-64" "FCVTZU-FLOAT-INT-32" "FCVTMS-FLOAT-64" "FCVTPS-FLOAT-32"
                         "FCVTZS-ADVSIMD-INT" "FCVTZS-ADVSIMD-INT-BULK-SIMD" "FCVTZU-ADVSIMD-INT-BULK-SIMD"
                         "FCVTPS-ADVSIMD-BULK-SIMD" "FCVTMU-ADVSIMD-BULK-SIMD" "UCVTF-ADVSIMD-INT-INT-SIMD"
                         "SCVTF-ADVSIMD-INT-INT-SIMD" "FADD-ADVSIMD" "FMUL-ADVSIMD-VEC"
                         "FMLA-ADVSIMD-VEC" "B-UNCOND")))
        (what "a64 (a57) -> x86-64, rec_a57_ordinary's instructions"))
    (run-sharded-plans
     (list (list :key "a57x86" :what what :isa 'isa.a64::a64 :parts 4 :auto t
                 :var '*a64x86-auto*
                 :search (lambda (part parts cache-file)
                           (auto-pair-plans what 'isa.a64::a64 (isel-host :x86)
                                            :part part :parts parts :names names
                                            :cache-file cache-file)))))))
