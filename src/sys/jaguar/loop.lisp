;;;; loop.lisp - Atari Jaguar NTSC scanline loop, Tom/Jerry ticking and MC68000 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(defun scanline-event ()
  (tom-render-line *scanline*)
  (tom-step-pit)
  (jerry-step-line)
  (setq *scanline* (+ *scanline* 1))
  (when (>= *scanline* +lines-per-frame+)
    (setq *scanline* 0
          *frames* (+ *frames* 1)
          *frame-done* 1)
    (jaguar-frame))
  (sched-in ev-scanline +line-cycles+)
  nil)

(defun run-event (slot)
  (declare (type u8 slot) (ignore slot))
  (scanline-event)
  nil)

(defun jaguar-reset ()
  ;; Reset covers both reloaded RAM/ROM and any change of the Boot ROM overlay.
  (setq *code-ndirty* 0 *code-overflow* 1)
  (setq *now* 0 *insns* 0 *frames* 0 *scanline* 0 *jag-stop* 0 *frame-done* 0)
  (sched-reset)
  (bus-reset)
  (tom-reset)
  (jerry-reset)
  (setf (m68k-irq *cpu*) 0 (m68k-ivec *cpu*) +tom-vector+)
  (sched-in ev-scanline +line-cycles+)
  nil)

(define-cpu-loop m68000 jaguar-step :map jag-map)

(defun jaguar-run ()
  "Run until a frame ends, a limit is reached, or the 68000 halts/refuses."
  (let ((cpu *cpu*))
    (declare (type m68k cpu))
    (run-until-frame-end (*jag-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
        (m68k-step-or-fault cpu (jaguar-step-block cpu) jag-peek16 *jag-stop*)))
  nil)
