;;;; ia64.lisp - the NT target ia64: Itanium programs, PE32+.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is [WINE16] include/winnt.h's for __ia64__ (facts: the fields' order; the offsets are their sizes
;;;; added up, the FLOAT128s 16 bytes each): the 16 debug registers from 10h, FltS0-FltF127 from 90h, StFPSR 870h,
;;;; IntGp (r1) 878h and r2-r31 after it in order, IntNats 970h, Preds 978h, BrRp 980h, ApUNAT 9C0h ... RsBSP 9F0h,
;;;; RsRNAT A08h, StIPSR A10h, StIIP A18h, StIFS A20h ... StFDR A60h, a pad. Sp (r12) and StIIP are CONTROL.
;;;; r13 is the TEB ([RCHEN-IA64] part 1). The stacked registers r32-r127 are not in it: they are on the register
;;;; stack at RsBSP.

(in-package :os.nt)

(define-nt-target :ia64
  :doc "Itanium, PE32+" :word 64
  ;; [PECOFF]: IA64_IMM64 adds to the 64-bit immediate of a MOVL, spread over a bundle
  :pe (:machines (#x200) :magic #x20B :relocs (:highlow :dir64 :ia64-imm64))
  :isa :isa.ia64
  :cpu (:refused "no file puts src/isa/ia64 under the process: a call through a descriptor, the register stack's place in a thread and the break numbers of Windows are not described")
  :abi (:default :ia64-win64)
  :descriptors t
  :teb (:register 13)
  :context (:size #xA70 :align 16 :flags 0 :full #x8000F :all #x8003F :pc #xA18 :sp #x8D0
            :regs ((1 (:sp #x8D0) (:pc #xA18))
                   (8 (:reg 1 #x878 11) (:reg 13 #x8D8 19))))
  :syscall (:refused "no source gives the trap Windows' ntdll.dll for Itanium enters the kernel by, nor its registers")
  ;; RUNTIME_FUNCTION ([PECOFF], "The .pdata Section": x64 and Itanium)
  :unwind (:kind :ia64 :entry 12)
  :cite ("[WINE16]" "[RCHEN-IA64]" "[PECOFF]"))
