;;;; cc.lisp - Linux to a C compiler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No __gnu_linux__ and no __GLIBC__, which promise the GNU library. A C++ unit says that it is GNU C++: libstdc++,
;;;; Qt and Boost take no compiler that they do not know.

(in-package :os.cc)

(defcc-os linux (unix)
  :names ("linux") :triples ("linux") :machine "linux" :elf t :errno "__errno_location" :libc ("errname.c" "event.c" "shm.c") :calls ("calls.c")
  :macros (("__linux__" "1") ("__linux" "1") ("__ELF__" "1"))
  :macros-c++ (("__GNUC__" "13") ("__GNUC_MINOR__" "0") ("__GNUC_PATCHLEVEL__" "0") ("__GNUG__" "13")
               ("_GNU_SOURCE" "1")))
