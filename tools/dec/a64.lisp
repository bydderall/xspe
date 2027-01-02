;;;; a64.lisp - the lifter of AArch64 programs of the AAPCS64 convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(define-dec-lifter a64 :isa isa.a64:a64 :abi aapcs64)
(define-dec-guest a64)
