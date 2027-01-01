;;;; loop.lisp - CAVE power-on reset and deterministic 68000 frame loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cave)

(defun cave-power-on ()
  (setq *now* 0 *insns* 0 *frames* 0 *cave-stop* 0 *frame-done* 0 *vline* 0)
  (sched-reset)
  (cave-mem-power-on)
  (cave-video-reset)
  (cave-audio-power-on)
  (sched-in +ev-line+ +line-clocks+)
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +ivec-autovector+)
  (isa.m68k::m68000-reset *cpu*)
  nil)

(define-cpu-loop m68000 cave-step :map cave)

(defun cave-run ()
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*cave-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (cave-step-block cpu) cave-peek16 *cave-stop*)))
  nil)
