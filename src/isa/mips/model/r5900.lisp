;;;; r5900.lisp - the MIPS model of the PS2's Emotion Engine core, the R5900.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MIPS III (64-bit registers) with parts of MIPS IV and the EE's own
;;;; instructions, little-endian [EEUM] [EECORE]. Its features:
;;;;   :bd-taken    the slot flag records the taken condition
;;;;   :mmi         128-bit GPRs and the multimedia instructions (gprhi)
;;;;   :pipe1       the second multiply/divide pipeline, hi1/lo1 (mult1 ...)
;;;;   :fpu-single  coprocessor 1 is a single-precision FPU, not IEEE 754
;;;;                exactly (no NaN, infinities or denormals) [EEUM] ch. 8
;;;;   :vu0         coprocessor 2 is VU0 in macro mode [VUUM]
;;;; and no load delay slot (loads interlock).

(in-package :isa.mips)

(defmodel r5900 :family mips
  :doc "Toshiba/Sony R5900, the PS2's Emotion Engine core: MIPS III + EE (MMI, VU0 macro)"
  :level 3
  :xlen 64
  :endian :little
  ;; A write of VU0's VPU-STAT needs an exact instruction boundary: the bit 0 that VCALLMS and VCALLMSR set
  ;; starts VU0's micro program, which the machine runs before the next read of the bus (vu0.lisp's header)
  :serial-effects (+vu-stat+)
  :features (:bd-taken :mmi :pipe1 :fpu-single :vu0))
(defisa r5900 :width 32 :endian :little :state mips :keeps () :doc "MIPS, the model r5900")
