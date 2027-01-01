;;;; sxgrv_bad_floor.lisp - sx refuses unsupported :cl operator (floor) by name at macroexpansion time (src/present/sxgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun sx-bad-floor (x)
  (sx (floor x 3)))

(sx-bad-floor 0)
