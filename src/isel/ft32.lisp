;;;; src/isel/ft32.lisp - FTDI FT32 as an isel host: automatic tiles from DEFFT32 semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The host layer of src/isa/ft32 (docs/isa.md, "As a host"), made by the
;;;; builder that every DEFINSN host shares (host.lisp: INSN-HOST):
;;;;
;;;;  - R0..R31 are 32-bit GPRs (:reg n) with no hard-wired zero register
;;;;    ($r29=$fp, $r30=$cc, $r31=$sp are architectural aliases).
;;;;  - Pure GPR ALU/shift/bitfield/mul/immediate/load instructions and memory stores
;;;;    are extracted directly from DEFFT32 semantics.
;;;;  - Costs come from ISA.FT32:FT32-INSN-COST-UNITS (core:cost + fetch width).

(in-package :isel)

(define-insn-host ft32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Constant zero via LDK sext20(0) and unary negation as 0 - x (SUB + LDK 0)
  (defrewrite ft32-zero-is-sext20 ()
    0
    (wrap 32 (sext 20 0)))

  (defrewrite wrap-neg-is-zero-sub (w x)
    (wrap w (- x))
    (wrap w (- 0 x))))
