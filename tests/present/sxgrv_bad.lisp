;;;; sxgrv_bad.lisp - sx refuses unsupported :cl operator (mod) by name at macroexpansion time (src/present/sxgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun sx-bad-mod (x)
  (sx (mod x 3)))

(sx-bad-mod 0)
