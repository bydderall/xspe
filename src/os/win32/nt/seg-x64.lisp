;;;; seg-x64.lisp - the segment registers a program on x86-64 reads: Windows x64's selectors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The x86 description's hooks (src/isa/x86/state.lisp): MOV r/m16, Sreg (8C /r) stores them, as RtlCaptureContext
;;;; does CS; a load of one changes nothing (context.lisp, WIN-SEL).

(in-package :os.win32)

(defun isa.x86::x86-sreg (cpu n)
  (declare (type isa.x86::x86 cpu) (type u8 n) (ignorable cpu))
  (win-sel n))
(defun isa.x86::x86-set-sreg (cpu n v)
  (declare (type isa.x86::x86 cpu) (type u8 n) (ignorable cpu n v))
  nil)
