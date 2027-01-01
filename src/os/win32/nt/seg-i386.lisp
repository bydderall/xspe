;;;; seg-i386.lisp - the segment registers an IA-32 program reads: the target's selectors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The x86 description's hooks (src/isa/x86/ia32/state.lisp): MOV r/m16, Sreg (8C /r) stores them, as RtlCaptureContext
;;;; does CS; a load of one changes nothing (context.lisp, WIN-SEL).

(in-package :os.win32)

(defun isa.i386::x86-sreg (cpu n)
  (declare (type isa.i386:i386 cpu) (type u8 n) (ignorable cpu))
  (win-sel n))
(defun isa.i386::x86-set-sreg (cpu n v)
  (declare (type isa.i386:i386 cpu) (type u8 n) (ignorable cpu n v))
  nil)
