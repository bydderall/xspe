;;;; widebuild.lisp - a build with the wide guest memory, as that of a 64-bit NT target (win32_hello_arm64): AArch64's loads
;;;; and the kernel's are of the same bytes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)
(defmodel build :family build :role :build :machine :test :mode :hle :features (:hle :mem-wide) :mem-wide-bits 42)
