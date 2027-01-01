;;;; arm64.lisp - the NT target arm64: AArch64 programs, PE32+.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The CONTEXT is [WINESRC] include/winnt.h's ARM64_NT_CONTEXT (facts), the groups as dlls/ntdll/unix/
;;;; signal_arm64.c's NtSetContextThread loads them: X0-X17 and X19-X28 are INTEGER, Fp, Lr, Sp, Pc and Cpsr
;;;; CONTROL, X18 a group of its own.
;;;;
;;;; ARM64EC (an image of machine 8664h or A64Eh whose code is AArch64 under the x64 ABI) is not this target: its
;;;; CONTEXT is ARM64EC_NT_CONTEXT, its images need the hybrid metadata read, and an x64 CPU beside this one runs
;;;; their x64 part. The loader refuses such an image by its machine value.

(in-package :os.nt)

(define-nt-target :arm64
  :doc "AArch64, PE32+" :word 64
  :pe (:machines (#xAA64) :magic #x20B :relocs (:highlow :dir64))
  :isa :isa.a64
  :cpu "cpu-a64.lisp"
  :abi (:default :aapcs64-win64)
  :teb (:register 18)
  :context (:size #x390 :align 16 :flags 0 :full #x400007 :all #x40001F :pc #x108 :sp #x100
            :regs ((1 (:status #x4 #xF0000000 0) (:reg 29 #xF0 2) (:sp #x100) (:pc #x108))
                   (2 (:reg 0 #x8 18) (:reg 19 #xA0 10))
                   (4 (:vec #x110 32) (:fpcr #x310) (:fpsr #x314))
                   (#x10 (:reg 18 #x98 1))))
  ;; [WINESRC] dlls/ntdll/unix/signal_arm64.c, init_syscall_frame: X0 the routine, X1 its argument, Sp StackBase;
  ;; LdrInitializeThunk has the CONTEXT in X0 and Sp at it. The flags are CONTEXT_FULL with X18
  :start (:routine #x8 :argument #x10 :below 0 :flags #x400017 :teb #x98 :set () :thunk-below 0)
  ;; the same file's struct exc_stack_layout: the two words at 450h are Sp and Pc again
  :exc (:size #x470 :context 0 :context-ex #x390 :record #x3B0 :sp-pc #x450 :align 16)
  ;; the same file's struct callback_stack_layout; the arguments follow it, and KeUserModeCallback leaves 16 bytes
  :callback (:size #x30 :args 0 :len 8 :id #xC :lr #x18 :sp #x20 :pc #x28 :align 16 :below 16)
  ;; include/wine/asm.h, __ASM_SYSCALL_FUNC for __aarch64__: the number in X8, the caller's return address in X9
  ;; (nt/syscall.lisp has the words). Windows' own stubs are SVC #N: not described
  :syscall (:stub :arm64 :number 8)
  ;; [WINESRC] include/winnt.h, IMAGE_ARM64_RUNTIME_FUNCTION_ENTRY: BeginAddress, then packed unwind data or the
  ;; RVA of an .xdata record
  :unwind (:kind :arm64 :entry 8)
  :cite ("[WINESRC]" "[MSARM64ABI]" "[PECOFF]"))
