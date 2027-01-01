;;;; powerpc.lisp - the NT target powerpc: little-endian PowerPC programs of Windows NT 3.51 and 4.0, PE32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is [WINE16] include/winnt.h's for __powerpc__ (facts: the fields' order; the offsets are their sizes
;;;; added up): Fpr0-Fpr31 and Fpscr, 8 bytes each, r0-r31 from 108h, Cr 188h, Xer 18Ch, Msr 190h, Iar (the pc) 194h,
;;;; Lr 198h, Ctr 19Ch, ContextFlags 1A0h, Dar, Dsisr, Trap, Dr0-Dr7; its double fields make its size a multiple of 8.
;;;; Its flags have no architecture bit. r13 is the TEB, r2 the table of contents ([RCHEN-PPC] parts 1 and 9).

(in-package :os.nt)

(define-nt-target :powerpc
  :doc "PowerPC 600 series, little-endian, PE32" :word 32
  ;; 1F1h is the value of an image that wants the FPU ([PECOFF], "Machine Types")
  :pe (:machines (#x1F0 #x1F1) :magic #x10B :relocs (:high :low :highlow :highadj))
  :isa :isa.ppc
  :cpu (:refused "no CPU model: src/isa/ppc has no 32-bit little-endian one (its ppc64le is 64-bit)")
  :abi (:default :ppc-nt)
  :descriptors t
  :teb (:register 13)
  :context (:size #x1D0 :align 8 :flags #x1A0 :full #x7 :all #xF :pc #x194 :sp #x10C
            :regs ((1 (:sp #x10C) (:pc #x194))
                   (4 (:reg 0 #x108 1) (:reg 2 #x110 30))))
  :syscall (:refused "no source gives the registers of Windows NT's SC on PowerPC")
  ;; [WINE16] and [PECOFF] give only Windows CE's 8-byte entry; NT's own is taken to be MIPS's five words, as Alpha's
  ;; is *(unverified)*, so nothing reads it: the entry's size is 0
  :unwind (:kind :unread :entry 0)
  :cite ("[WINE16]" "[RCHEN-PPC]" "[PECOFF]"))
