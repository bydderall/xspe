;;;; x86.lisp - the NT target x86: IA-32 programs, PE32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A 32-bit process of its own, as a 32-bit Windows runs it: no WoW64 is under it (no 64-bit ntdll, no TEB64).
;;;; The CONTEXT is [WINESRC] include/winnt.h's I386_CONTEXT (facts): the general registers in the order Edi Esi Ebx
;;;; Edx Ecx Eax, then Ebp, Eip, SegCs, EFlags, Esp, SegSs. Its x87 state has two images, FloatSave (FNSAVE's) and
;;;; ExtendedRegisters (FXSAVE's); the second is what is read and written here.

(in-package :os.nt)

(define-nt-target :x86
  :doc "IA-32, PE32" :word 32
  :pe (:machines (#x14C) :magic #x10B :relocs (:high :low :highlow :highadj))
  :isa :isa.i386
  :cpu "cpu-i386.lisp"
  :abi (:default :i386-win32 :fastcall :i386-fastcall :thiscall :i386-thiscall)
  :teb (:segment :fs)
  :context (:size #x2CC :align 4 :flags 0 :full #x10007 :all #x1003F :pc #xB8 :sp #xC4
            :regs ((1 (:reg 5 #xB4 1) (:pc #xB8) (:sel 1 #xBC 32) (:status #xC0 #x00000DD5 2) (:sp #xC4) (:sel 2 #xC8 32))
                   (2 (:reg 7 #x9C 1) (:reg 6 #xA0 1) (:reg 3 #xA4 1) (:reg 2 #xA8 1) (:reg 1 #xAC 1) (:reg 0 #xB0 1))
                   (4 (:sel 5 #x8C 32) (:sel 4 #x90 32) (:sel 0 #x94 32) (:sel 3 #x98 32))
                   (8 (:fsave #x1C))
                   (#x20 (:fx #xCC))))
  ;; [WINESRC] dlls/ntdll/unix/signal_i386.c, init_syscall_frame: Eax the routine, Ebx its argument, Esp StackBase -
  ;; 16, EFlags 202h, the CONTEXT below that; LdrInitializeThunk is entered with a return address, the CONTEXT's address
  ;; and three zeros on the stack below the CONTEXT. The selectors are those signal_arm64.c gives an i386 thread
  :start (:routine #xB0 :argument #xA4 :below 16 :context-below 16 :flags #x1002F
          :set ((32 #xC0 #x202) (32 #xBC #x23) (32 #xC8 #x2B) (32 #x98 #x2B) (32 #x94 #x2B) (32 #x90 #x53) (32 #x8C #x2B)
                (32 #x1C #x27F) (16 #xCC #x27F) (32 #xE4 #x1F80))
          :thunk-below 20)
  ;; the same file's struct exc_stack_layout: the addresses of the record and of the CONTEXT first, as the call's
  ;; arguments
  :exc (:size #x340 :pointers t :record #x8 :context #x58 :context-ex #x324 :align 64)
  ;; the same file's struct callback_stack_layout; the arguments follow it
  :callback (:size #x1C :pc 0 :id 4 :args 8 :len #xC :sp #x18 :align 4 :below 0)
  ;; include/wine/asm.h, __ASM_SYSCALL_FUNC for __i386__ (nt/syscall.lisp has the bytes). Windows' own stubs enter
  ;; the kernel by INT 2Eh or through KUSER_SHARED_DATA's SystemCall: not described
  :syscall (:stub :x86 :number 0)
  ;; no .pdata: a function's handlers are the EXCEPTION_REGISTRATION_RECORDs of the list at the TEB's first word
  :unwind (:kind :registration :entry 0)
  :cite ("[WINESRC]" "[PECOFF]" "[MSX86ABI]"))
