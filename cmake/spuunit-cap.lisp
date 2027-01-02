;;;; spuunit-cap.lisp - enable build-time capture of spuunit.lisp expansions (cmake/spuunit.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *spu-unit-capture* t *spu-unit-captured* nil))
