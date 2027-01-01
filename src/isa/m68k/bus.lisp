;;;; bus.lisp - a machine's memory map under the 680x0's reads, writes, fetches and interrupt acknowledges (XSPE_M68K_BUS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after state.lisp (before any DEFM68K body expands) when the
;;;; build's machine sets XSPE_M68K_BUS, the m68k-bus switch
;;;; (src/isa/m68k/files.cmake), as the MIPS models' bus is
;;;; (src/isa/mips/bus.lisp): a machine with devices in the address space
;;;; (the Mega Drive's VDP at C00000h, its I/O at A10000h, its 68000 RAM's
;;;; mirrors, src/sys/md/mem.lisp) routes every access of the CPU through
;;;; functions it defines again, instead of the flat guest memory of
;;;; src/core/mem.lisp. The memory (DEFMEM M68K, state.lisp) is declared
;;;; again here with the bus, so core's MEM and SET-MEM in the instructions,
;;;; the stack and the step's fetch become
;;;;
;;;;   (m68k-bus-read8 a) (m68k-bus-read16 a) (m68k-bus-read32 a)   -> the value, big-endian
;;;;   (m68k-bus-write8 a v) (m68k-bus-write16 a v) (m68k-bus-write32 a v)
;;;;
;;;; A is the address already cut to the model's address bus (state.lisp's
;;;; BUS-RD). The 68000's data bus is 16 bits wide: a 32-bit access is two
;;;; bus cycles, the high word first [MC68000UM] *(unverified)*; a machine
;;;; whose devices see the two cycles (a VDP's data port) splits it in its
;;;; own m68k-bus-read32. Two more calls:
;;;;
;;;;   (m68k-bus-peek16 a)        the word at A with no bus cycle and no
;;;;                              effect: the step's decoder reads the word
;;;;                              after the opcode ahead with it (exec.lisp)
;;;;   (m68k-bus-iack level ivec) the interrupt acknowledge cycle of LEVEL
;;;;                              -> the vector the device gives, in the
;;;;                              encoding of m68k-ivec (a vector number,
;;;;                              +ivec-autovector+ ...); IVEC is the
;;;;                              state's m68k-ivec (exc.lisp INTERRUPT).
;;;;                              The device that asserted the level sees
;;;;                              the acknowledge here (the Mega Drive's VDP
;;;;                              clears its pending interrupt)
;;;;
;;;; Their definitions are the flat memory (core's DEFBUS, src/core/bus.lisp)
;;;; and the state's vector, what a build without the bus has, so the ISA's
;;;; tests print the same with it. They are declared notinline: the
;;;; machine's own definitions, loaded later, are the ones ECL calls and
;;;; ctil lowers (docs/lisp.md, "Packages"). A build without XSPE_M68K_BUS
;;;; does not load this file.

(in-package :isa.m68k)

;; the flat memory, big-endian, and the decoder's look-ahead (a peek); the memory again, through the
;; bus: (mem 16 a) is (m68k-bus-read16 (wrap 32 a))
(defbus m68k-bus m68k :order :be :addr-width 32 :sizes (8 16 32) :peek 16)

(declaim (notinline m68k-bus-iack))

(defun m68k-bus-iack (level ivec)
  (declare (type (unsigned-byte 8) level) (type (unsigned-byte 16) ivec) (ignore level))
  ivec)

;; STOP waits for an interrupt (1), a double fault halts and what is not described is refused (more); with SR's T1 each
;; instruction ends in a trace exception [MC68000UM, 6.3.8]
(defhalt m68k :place (m68k-stop cpu) :alone ((ldb (byte 1 15) (m68k-sr cpu))))
