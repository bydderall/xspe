;;;; cpuid.lisp - x86_cpuid: CPUID's answer comes from the forms (src/isa/x86/cpuid.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.x86)

(defvar *bad* 0)
(defun want (what got want)
  (unless (eql got want) (incf *bad*) (format t "FAIL: ~A: ~X, not ~X~%" what got want)))

(define-x86-cpuid)
(defvar *c* (make-x86))
(defun cpuid (leaf reg &optional (sub 0)) (x86-cpuid *c* leaf sub reg))
(defun bit-of (leaf reg bit) (ldb (byte 1 bit) (cpuid leaf reg)))

(want "the highest leaf" (cpuid 0 0) 7)
(want "the vendor's first letters" (cpuid 0 1) #x756E6547)
(want "SSE2" (bit-of 1 3 26) 1)
(want "SSE4.2" (bit-of 1 2 20) 1)
(want "CMPXCHG16B, which no feature of a form names" (bit-of 1 2 13) 1)
(want "BMI2" (bit-of 7 1 8) 1)
(want "leaf 7 has no subleaf 1" (cpuid 7 1 1) 0)
(want "a leaf above the highest is the highest" (cpuid #x15 1) (cpuid 7 1))
(want "64-bit mode" (bit-of #x80000001 3 29) 1)
(want "AVX, whose state no system keeps here" (bit-of 1 2 28) 0)
(want "AVX2 as well" (bit-of 7 1 5) 0)
(want "MMX, which has no forms" (bit-of 1 3 23) 0)

;; with the state kept, the same forms give AVX
(want "AVX with its state" (and (find :avx (x86-cpuid-features '(:x87 :sse :avx)) :key #'first) t) t)

(if (= *bad* 0) (format t "x86_cpuid: all passed~%") (format t "x86_cpuid: ~D failed~%" *bad*))
