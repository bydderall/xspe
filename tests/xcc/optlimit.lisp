;;;; optlimit.lisp - a function larger than one of the optimizer's tables is named, with its size and the table's
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Functions written with the shared IR's operations, in tables of 32 labels, 16 blocks and 256 words (tests.cmake):
;;;; one that each of them cannot hold, one of a front end that gives no name, and ones that end where a table does.

(in-package :xcc)

(defconstant +t-frame+ 64)

(defmacro t-fn ((name) &body body)
  `(progn
     (setf (lw floc) 0 (lw fhigh) 0 (lw fsave) 0 (lw fname) ,(if name `(+ (lit-sym ,name) 1) 0))
     (ir-exit-new)
     (ir-function-begin)
     (ir-prologue +t-frame+)
     (setf (opt cs-mask) 0)
     ,@body
     (ir-exit-here)
     (ir-epilogue +t-frame+)
     (ir-function-end 0)
     (setf (lw fi) (+ (lw fi) 1))))

(defun t-steps (n)
  "N times: a step that is left out when r0 is 0, two blocks each"
  (dotimes (i n)
    (let ((past (ir-new-label)))
      (ir-br-z 0 past)
      (ir-const (rr 1) i)
      (ir-add 3 0 0 (rr 1))
      (ir-label past))))

(defun t-places (n)
  "N labels that nothing goes to"
  (dotimes (i n) (ir-label (ir-new-label))))

(defun t-words (n)
  (dotimes (i n) (ir-const (rr 1) i)))

(defun t-functions ()
  (t-fn ("small") (t-steps 4))
  (t-fn ("many_blocks") (t-steps 12))
  (t-fn ("many_labels") (t-places 40))
  (t-fn ("labels_that_fit") (t-places 30))
  (t-fn ("many_words") (t-words 300))
  (t-fn ("words_that_fit") (t-words 200))
  (t-fn (nil) (t-steps 20)))

(defun t-build (tg)
  (setf (lw tg) tg (lw base) #x10000 (lw bad) 0 (lw nerr) 0 (lw fname) 0 (lw keep-going) 0 (lw host) 0
        (lw code-page) 0 (lw debug) 0 (lw big-new) 0 (lw ngoto) 0 (opt active) 0)
  (ir-image-reset)
  (dotimes (i 16) (setf (lw saves i) 0 (lw big i) 0))
  (setf (lw pass) 1)
  (loop while (and (lw-ok) (<= (lw pass) 2))
        do (ir-pass-begin)
           (t-functions)
           (when (lw-ok) (ir-pass-end (f) 0)))
  (lw-ok))

(defun t-run (quiet)
  "the notes of one build; QUIET 1: as with -w, none"
  (declare (type (unsigned-byte 32) quiet))
  (setf (cw inhibit) quiet)
  (let ((ok (t-build (target-index-by-name "x86_64-sysv"))))
    (host-write-string (if ok "built" "not built"))
    (host-write-string (if (= (tx said) 1) ", with notes" ", with no note"))
    (host-newline)
    (setf (tx said) 0)))

(t-run 1)
(t-run 0)
