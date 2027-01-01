;;;; cc.lisp - macOS to a C compiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.cc)

(defcc-os darwin (unix)
  :names ("macos" "darwin" "apple") :triples ("darwin" "macos" "apple") :machine "darwin" :errno "__error"
  :macros (("__APPLE__" "1") ("__MACH__" "1")))
