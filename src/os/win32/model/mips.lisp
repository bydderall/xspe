;;;; mips.lisp - the NT target mips: little-endian MIPS programs of Windows NT 3.1 to 4.0, PE32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is [WINE16] include/winnt.h's for __mips__ (facts: the fields' order; the offsets are their sizes
;;;; added up): Argument[4], FltF0-FltF31 from 10h, r0-r31 from 90h, IntLo 110h, IntHi 114h, Fsr 118h, Fir (the pc)
;;;; 11Ch, Psr 120h, ContextFlags 124h, a pad of 8.
;;;;
;;;; The TEB is not in k0 or k1: they are the kernel's, and a user program reads rubbish there ([RCHEN-MIPS] part 1).
;;;; A program reads its address from the processor control region, mapped at 7FFFF000h ([RCHEN-TEB]: the PCR's Teb).

(in-package :os.nt)

(define-nt-target :mips
  :doc "MIPS R4000, little-endian, PE32" :word 32
  :pe (:machines (#x166) :magic #x10B :relocs (:high :low :highlow :highadj :mips-jmpaddr))
  :isa :isa.mips
  :cpu (:refused "no CPU model: src/isa/mips has no little-endian R4000 (its vr4300 is big-endian)")
  :abi (:default :mips-nt)
  ;; the Teb field's offset in the PCR, 30h, is from a program that reads it, not from a header ([WACK0-PEB])
  :teb (:memory #x7FFFF000 #x30)
  :context (:size #x130 :align 8 :flags #x124 :full #x10007 :all #x10007 :pc #x11C :sp #x104
            :regs ((1 (:sp #x104) (:pc #x11C))
                   (4 (:reg 0 #x90 29) (:reg 30 #x108 2))))
  :syscall (:refused "no source gives the registers of Windows NT's SYSCALL on MIPS")
  ;; [PECOFF], "The .pdata Section": BeginAddress, EndAddress, ExceptionHandler, HandlerData, PrologEndAddress, all
  ;; addresses (not RVAs)
  :unwind (:kind :mips :entry 20)
  :cite ("[WINE16]" "[RCHEN-MIPS]" "[PECOFF]"))
