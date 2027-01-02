;;;; mips-vr4300.lisp - the lifter of the VR4300's programs (the N64's), with the modes that libultra's threads run in.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

;; Status: the floating-point unit usable (CU1), the FPR file as pairs (FR 0), kernel addresses; FCR31: subnormal
;; results are 0 (FS), the invalid operation's exception enabled, rounding to nearest: what libultra's osCreateThread and
;; __osInitialize set *(unverified: from memory)*
(define-dec-lifter vr4300 :isa isa.mips:vr4300 :abi mips-o32 :notes (isa.mips::vr4300-gap)
  :assume (((:rf isa.mips::cop0 12) #x20000000 #x24000000) ((isa.mips:mips-fcr31 isa.mips::cpu) #x1000800 #x1000F83)))
(define-dec-guest vr4300 :big-endian t)
