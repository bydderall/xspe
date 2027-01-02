;;;; a57nopl.lisp - empty A64->x86-64 tiling table for fast A57 runtime tests (no plan search)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-x86-tilings () nil))
