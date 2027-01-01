;;;; abi.lisp - the calling conventions of Windows NT that no ISA's own file has: fastcall, thiscall, MIPS, PowerPC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In core's grammar (src/core/abi.lisp). x64's is core's WIN64, IA-32's stdcall and cdecl src/isa/x86/abi.lisp's
;;;; I386-WIN32, ARM64's and Itanium's their ISAs'. Which function pops its stack arguments is the form's
;;;; (win32.lisp: stdcall, thiscall and fastcall the callee; cdecl the caller).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nt-i386-abi (ints)
    "the DEFABI plist of an IA-32 convention whose first integer arguments of 32 bits are in INTS"
    (list :isa 'i386 :ref "[MSX86ABI]"
          :unwind :flag
          :frame '(:linkage 0 :param-save 0)
          :hook-layout '(:int-tag :gpr :float-tag :st)
          :word-bits 32
          :sp "ESP" :grows :down :align 4 :red-zone 0
          :fp "EBP" :fp-optional t :link :stack
          :args (list :int ints)
          :results '(:int ("EAX" "EDX") :float ("ST0"))
          :callee-saved '("EBX" "EBP" "ESI" "EDI")
          :reserved ()
          :c-model '(:char-signed t :ldouble 8 :max-align 8)
          :object-model nil)))

(defmacro def-nt-i386-abi (name &rest ints) `(defabi ,name ,@(nt-i386-abi ints)))

;; ([MSX86ABI] __fastcall: the first two arguments of 32 bits or less in ECX and EDX; __thiscall: this in ECX)
(def-nt-i386-abi i386-fastcall "ECX" "EDX")
(def-nt-i386-abi i386-thiscall "ECX")

;; [RCHEN-MIPS] parts 1 and 12: the arguments as a structure's members, its first 16 bytes in a0-a3 (home space on the
;; stack), a 64-bit one aligned; a floating-point one that is not variadic in $f12 or $f14, which the layout here
;; refuses; v0 the result, v1 its high half; s0-s8 and gp preserved
(defabi mips-nt :isa mips :ref "[RCHEN-MIPS] parts 1, 12"
  :unwind :flag
  :frame (:linkage 0 :param-save 16 :save-order :ascending)
  :u64-arg-align t
  :hook-layout (:int-tag :r :slots :unified :float-mode :unsupported)
  :word-bits 32
  :sp "R29" :grows :down :align 8 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :float-bits 32
  :args (:int ("R4" "R5" "R6" "R7") :float ("F12" "F13" "F14" "F15"))
  :results (:int ("R2" "R3") :float ("F0" "F1" "F2" "F3"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R28" "R30")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R26") (:kernel "R27"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; [RCHEN-PPC] parts 1, 9 and 10: r3-r10, a slot used by an integer or by a floating-point register (f1-f13) and not
;; both, the stack's words from 24 bytes of linkage on, home space for the eight; r2 the table of contents, r13 the
;; TEB; 232 bytes below the stack pointer are the function's. The layout of a floating-point argument is refused: where
;; a double's two slots fall is not said there
(defabi ppc-nt :isa ppc :ref "[RCHEN-PPC] parts 1, 9, 10"
  :unwind :flag
  :frame (:linkage 24 :param-save 32 :back-chain t)
  :hook-layout (:int-tag :r :slots :unified :float-mode :unsupported)
  :word-bits 32
  :sp "R1" :grows :down :align 8 :red-zone 232
  :fp nil :fp-optional t :link :lr
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10")
         :float ("F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13"))
  :results (:int ("R3" "R4") :float ("F1"))
  :callee-saved ("R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28"
                 "R29" "R30" "R31")
  :reserved ((:toc "R2") (:tls "R13"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
