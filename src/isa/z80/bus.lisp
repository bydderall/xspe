;;;; bus.lisp - the Z80's memory and I/O port interface to its machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine defines these notinline functions again to map the Z80's
;;;; 16-bit memory space and 16-bit I/O port space (on the Mega Drive: 8 KiB
;;;; RAM, YM2612, PSG, bank register and 32 KiB 68000 window). The defaults
;;;; below use core's flat guest memory, for the ISA's own tests.

(in-package :isa.z80)

;; the memory: the flat memory at the address's low 16 bits (core's DEFBUS, src/core/bus.lisp)
(defbus z80-bus z80 :order :le :addr-width 16 :sizes (8) :addr-mask #xFFFF)

;; the I/O ports: none
(declaim (notinline z80-io-read8 z80-io-write8))

(defun z80-io-read8 (port)
  (declare (type u32 port) (ignore port))
  #xFF)

(defun z80-io-write8 (port v)
  (declare (type u32 port) (type u8 v) (ignore port v))
  nil)
