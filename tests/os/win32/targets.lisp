;;;; targets.lisp - win32_targets: the six NT targets' declarations (src/os/win32/target.lisp, model/).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each is whole (NT-TARGET-PROBLEMS: no register of a CONTEXT over another, none past its end). Offsets worth a
;;;; second look are said again here from the sources' own words: x64's exc_stack_layout and i386's from Wine's
;;;; C_ASSERTs ([WINESRC] dlls/ntdll/unix/signal_x86_64.c, signal_i386.c, signal_arm64.c), i386's TEB from the
;;;; comments of include/winternl.h. The conventions are asked by HOOK-LAYOUT as the dispatch asks them.

(in-package :os.nt)

(defvar *nt-bad* 0)
(defun nt-check (what got want)
  (unless (equal got want)
    (incf *nt-bad*)
    (format t "FAIL: ~A: ~S, not ~S~%" what got want)))

(defun nt-places (abi &rest types)
  (hook-layout abi (loop for ty in types for k from 0 collect (list (nth k '(a b c d e f g h i j)) ty))))

(nt-check "the build's target is the first" (nt-target-name) :x64)
(dolist (tg *nt-targets*)
  (nt-check (format nil "~S is whole" (car tg)) (nt-target-problems (car tg)) nil)
  ;; its ABIs are there
  (loop for (nil abi) on (nt-get (car tg) :abi) by #'cddr do (nt-check "its words" (abi abi :word-bits) (nt-get (car tg) :word))))

;; the layouts Wine asserts: the exception stack's size, and the last entry of it that is a whole structure
(nt-check "x64's exception stack" (nt-get :x64 :exc :size) #x5C0)
(nt-check "x86's" (nt-get :x86 :exc :size) #x340)
(nt-check "x86's CONTEXT_EX after its CONTEXT" (nt-get :x86 :exc :context-ex)
          (+ (nt-get :x86 :exc :context) (nt-get :x86 :context :size)))
(nt-check "x86's CONTEXT after its record" (nt-get :x86 :exc :context) (+ 8 (nt-offset :record :end 32)))
(nt-check "arm64's" (nt-get :arm64 :exc :size) #x470)
(nt-check "arm64's CONTEXT_EX after its CONTEXT" (nt-get :arm64 :exc :context-ex) (nt-get :arm64 :context :size))

;; the TEB and the PEB at both widths
(nt-check "fs:[18h]" (nt-offset :teb :self 32) #x18)
(nt-check "gs:[30h]" (nt-offset :teb :self 64) #x30)
(nt-check "fs:[30h]" (nt-offset :teb :peb 32) #x30)
(nt-check "a UNICODE_STRING fits a CURDIR" (- (nt-offset :params :dll-path 32) (nt-offset :params :current-directory 32)) 12)

;; the conventions
(nt-check "stdcall is the stack" (nt-places (nt-abi :stdcall :x86) :u32 :u64 :u16) '((:stack 0) (:stack 4) (:stack 12)))
(nt-check "fastcall" (nt-places (nt-abi :fastcall :x86) :u32 :addr :u32) '((:gpr 0) (:gpr 1) (:stack 0)))
(nt-check "thiscall" (nt-places (nt-abi :thiscall :x86) :addr :u32) '((:gpr 0) (:stack 0)))
(nt-check "x64, every convention one" (nt-abi :fastcall :x64) :win64)
(nt-check "arm64's ninth" (nth 8 (apply #'nt-places (nt-abi :stdcall :arm64) (loop repeat 9 collect :u64))) '(:stack 0))
(nt-check "mips aligns 64 bits" (nt-places (nt-abi :cdecl :mips) :u32 :u64 :u32) '((:r 0) (:rr 2) (:stack 16)))

(if (= *nt-bad* 0)
    (format t "PASS: ~D NT targets~%" (length *nt-targets*))
    (format t "~D failed~%" *nt-bad*))
