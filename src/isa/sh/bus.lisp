;;;; bus.lisp - a machine's memory map under SuperH's loads, stores and fetches (XSPE_SH_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after state.lisp (before any DEFSH body expands) when the
;;;; build's machine sets XSPE_SH_BUS (src/isa/sh/files.cmake): routes every
;;;; physical bus and P4 peripheral access through sh-bus-read8/16/32 and
;;;; sh-bus-write8/16/32, which the machine defines again (notinline).

(in-package :isa.sh)

(defmacro sh-bus-order ()
  "the machine's byte order, its first model's: a constant where a form reads the memory (MEM-ORDER-KEY)"
  (if (eq (getf (find-model (first (sh-models))) :endian) :little) :le :be))

(defbus sh-bus sh :order (sh-bus-order) :addr-width 32 :sizes (8 16 32))

;; SLEEP waits for an interrupt (1); a CPU that stopped, or refused what is not described, is more. A taken branch and the
;; instruction in its slot are one step each
(defhalt sh :place (sh-stop cpu) :alone ((sh-taken cpu) (sh-slot cpu)))
