;;;; coreclr.lisp - coreclr.dll, a virtual DLL: the hosting entry points of .NET's runtime.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Names, arguments and results are those of CoreCLR's public host header (src/coreclr/hosts/inc/coreclrhost.h;
;;;; facts only, [DOTNET-HOST]): strings are UTF-8, a result is an HRESULT. What they do is src/os/win32/cil/host.lisp's, which
;;;; defines CIL-CORECLR again. Written by hand: Wine has no such DLL, so tools/winspec does not know it.

(in-package :os.win32)

(defwin32-dll "coreclr.dll" :path "C:\\Program Files\\dotnet\\coreclr.dll")

(defconstant +cc-initialize+ 0)
(defconstant +cc-shutdown+ 1)
(defconstant +cc-delegate+ 2)
(defconstant +cc-execute+ 3)
(defconstant +cc-writer+ 4)

(declaim (notinline cil-coreclr))
(defun cil-coreclr (what a b c d)
  "a call of this DLL in a build without managed code -> E_NOTIMPL"
  (declare (type u32 what) (type u64 a b c d) (ignore a b c d))
  (say 0 "coreclr: refused: the function " (udec what) " in a build without managed code")
  #x80004001)

;; the properties (TRUSTED_PLATFORM_ASSEMBLIES and the rest) say where assemblies are: here they are found as DLLs are
(defwin32-cdecl "coreclr_initialize" :ret :i32
  :args ((exe-path :addr) (domain-name :addr) (count :i32) (keys :addr) (vals :addr) (handle :addr) (domain :addr))
  (declare (ignorable exe-path domain-name count keys vals))
  (cil-coreclr +cc-initialize+ handle domain 0 0))

(defwin32-cdecl "coreclr_shutdown" :ret :i32 :args ((handle :addr) (domain :u32))
  (declare (ignorable domain))
  (cil-coreclr +cc-shutdown+ handle 0 0 0))

(defwin32-cdecl "coreclr_shutdown_2" :ret :i32 :args ((handle :addr) (domain :u32) (exit-code :addr))
  (declare (ignorable domain))
  (cil-coreclr +cc-shutdown+ handle exit-code 0 0))

(defwin32-cdecl "coreclr_create_delegate" :ret :i32
  :args ((handle :addr) (domain :u32) (assembly :addr) (type-name :addr) (method :addr) (delegate :addr))
  (declare (ignorable handle domain))
  (cil-coreclr +cc-delegate+ assembly type-name method delegate))

(defwin32-cdecl "coreclr_execute_assembly" :ret :i32
  :args ((handle :addr) (domain :u32) (argc :i32) (argv :addr) (path :addr) (exit-code :addr))
  (declare (ignorable handle domain))
  (cil-coreclr +cc-execute+ (wrap 32 argc) argv path exit-code))

(defwin32-cdecl "coreclr_set_error_writer" :ret :i32 :args ((writer :addr))
  (cil-coreclr +cc-writer+ writer 0 0 0))
