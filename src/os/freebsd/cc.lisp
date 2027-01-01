;;;; cc.lisp - FreeBSD to a C compiler [CLANG23-OSMACROS].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The version is that of the tables in gen/ ([OSGEN-FREEBSD], release/15.0.0), or --target='s
;;;; (x86_64-unknown-freebsd14). __FreeBSD_cc_version is the version times 100000 and 1.

(in-package :os.cc)

(defcc-os freebsd (unix)
  :names ("freebsd") :triples ("freebsd") :machine "freebsd" :elf t :version 15 :errno "__error" :libc ("progname.c")
  :macros (("__FreeBSD__" (:version)) ("__FreeBSD_cc_version" (:version "00001")) ("__ELF__" "1")))
