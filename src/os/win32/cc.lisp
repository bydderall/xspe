;;;; cc.lisp - Windows to a C compiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MinGW-w64's <vadefs.h> needs the branch of a GNU compiler for its va_list.

(in-package :os.cc)

(defcc-os windows ()
  :names ("windows" "win32") :triples ("windows" "mingw") :machine "windows" :errno "_errno" :layers (unix windows)
  :macros (("_WIN32" "1") ("__GNUC__" "13") ("__GNUC_MINOR__" "0") ("__USE_MINGW_ANSI_STDIO" "0"))
  :macros-64 (("_WIN64" "1")))
