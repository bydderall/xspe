;;;; params.lisp - Windows' build-time parameters of the shared area that runs a program (src/sys/x64).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The guest's calling convention and its images are the NT target's (src/os/win32/target.lisp, loaded before this
;;;; file; x64: Microsoft's convention, [MSX64ABI], and PE32+ images of machine 8664h). The thunks are 2 MiB from #x10000, 16
;;;; bytes each: one for each function of the virtual DLLs (+HLE-MAX+), then
;;;; the unknown imports' (src/sys/x64/pe.lisp), the exit and return thunks
;;;; the last two. The images go from +IMAGE-BASE+ to +IMAGE-END+, 256
;;;; modules at most; the loader's names from +KDATA-BASE+ (nt/layout.lisp
;;;; has the whole map). No API-set prefixes: the virtual DLLs' API-set map
;;;; (dll/apisetschema.lisp) resolves a name (nt/dlls.lisp's DLL-HASH).

(in-package :sys.x64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *x64-abi* (os.nt:nt-abi :default) "the guest's calling convention, a constant of the build")
  (defparameter *pe-target* (list* :word (os.nt:nt-word) (os.nt:nt-get (os.nt:nt-target-name) :pe))
    "the images it loads (src/sys/x64/pe.lisp)")
  (defparameter *api-sets* nil "no prefixes: the API-set map"))

(defconstant +thunk-base+ #x00010000)
(defconstant +thunk-size+ #x00200000)
(defconstant +image-base+ #x00400000)
(defconstant +image-end+ #x10000000)
(defconstant +kdata-base+ #x14800000)
(defconstant +max-modules+ 256)
;; the loader's use of the staging area (src/lib/util.lisp, at 60000000h): the bytes of the largest file it reads at
;; once (a PE image, apisetschema.dll), as the PS4's and the PS5's +stage-limit+; the rest of the area is the
;; process's regions (a Unity player's UnityPlayer.dll is 31 MB)
(defconstant +stage-limit+ #x04000000)
(defconstant +hle-max+ #x18000)
