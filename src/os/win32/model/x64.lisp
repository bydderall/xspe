;;;; x64.lisp - the NT target x64: x86-64 programs, PE32+.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is [WINESRC] include/winnt.h's AMD64_CONTEXT (facts; [MSDOCS-CONTEXT]). Its registers are in the
;;;; CPU's own order from Rax at 78h; MxCsr is in the FXSAVE image too, and 34h is the copy the flags word sits by.

(in-package :os.nt)

(define-nt-target :x64
  :doc "x86-64, PE32+" :word 64
  :pe (:machines (#x8664) :magic #x20B :relocs (:highlow :dir64))
  :isa :isa.x86
  :cpu "cpu.lisp"
  ;; every convention of the forms is the one of x64 ([MSX64ABI])
  :abi (:default :win64)
  :teb (:segment :gs)
  :context (:size #x4D0 :align 16 :flags #x30 :full #x10000B :all #x10001F :pc #xF8 :sp #x98
            :regs ((1 (:sel 1 #x38 16) (:sel 2 #x42 16) (:status #x44 #x00000DD5 2) (:sp #x98) (:pc #xF8))
                   (2 (:reg 0 #x78 4) (:reg 5 #xA0 11))
                   (4 (:sel 3 #x3A 16) (:sel 0 #x3C 16) (:sel 4 #x3E 16) (:sel 5 #x40 16))
                   (8 (:fx #x100) (:mxcsr #x34))))
  ;; [WINESRC] dlls/ntdll/unix/signal_x86_64.c, call_init_thunk: Rcx the routine, Rdx its argument, Rsp StackBase -
  ;; 28h; LdrInitializeThunk has the CONTEXT in Rcx and Rsp 8 below it
  :start (:routine #x80 :argument #x88 :below #x28
          :set ((32 #x34 #x1F80) (16 #x38 #x33) (16 #x42 #x2B) (32 #x44 #x200)
                (16 #x100 #x27F) (32 #x118 #x1F80) (32 #x11C #xFFFF))
          :thunk-below 8)
  ;; the same file's struct exc_stack_layout; the machine frame is Rip, Cs, EFlags, Rsp, Ss
  :exc (:size #x5C0 :context 0 :context-ex #x4D0 :record #x4F0 :frame #x590 :align 64)
  ;; the same file's struct callback_stack_layout, its machine frame as above; the arguments follow it
  :callback (:size #x58 :args #x20 :len #x28 :id #x2C :pc #x30 :sp #x48 :align 16 :below 0)
  ;; include/wine/asm.h, __ASM_SYSCALL_FUNC (nt/syscall.lisp has the bytes)
  :syscall (:stub :x64 :number 0)
  ;; RUNTIME_FUNCTION: BeginAddress, EndAddress, UnwindData ([PECOFF], "The .pdata Section")
  :unwind (:kind :amd64 :entry 12)
  :cite ("[WINESRC]" "[MSX64ABI]" "[PECOFF]"))
