;;;; guest.lisp - what main.lisp calls of the one guest that a decompiler is built for.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(defmacro define-dec-guest (prefix &key big-endian)
  "GUEST-SETUP, GUEST-LIFT and GUEST-SWEEP: those of the lifter PREFIX (DEFINE-DEC-LIFTER), whose programs are BIG-ENDIAN or not"
  (flet ((name (x) (intern (format nil "~A-~A" prefix x) :core.dec)))
    `(progn
       (defun guest-setup () (setq *dec-big-endian* ,(if big-endian 1 0)) (,(name "SETUP")) nil)
       (defun guest-lift (f) (declare (type (unsigned-byte 32) f)) (,(name "LIFT") f))
       (defun guest-sweep (lo hi) (declare (type (unsigned-byte 64) lo hi)) (,(name "SWEEP") lo hi) nil))))
