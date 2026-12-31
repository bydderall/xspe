;;;; a32buildhost.lisp - the build of a Switch kit with host threads (:threads-host) for nx_a32proc_rec_host (#6352).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :features (:hle :services :threads-host))
