;;;; hostfxr.lisp - hostfxr.dll, a virtual DLL: the hosting entry points of .NET's host resolver.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Names, arguments and results are those of .NET's public host headers (src/native/corehost/hostfxr.h,
;;;; coreclr_delegates.h, error_codes.h; facts only, [DOTNET-HOST]): strings are UTF-16 on Windows, a result is a status code or the
;;;; program's exit code. What they do is src/os/win32/cil/host.lisp's, which defines CIL-HOSTFXR again. No framework
;;;; is looked for: the class library is src/os/clr. Written by hand: Wine has no such DLL (tools/winspec).

(in-package :os.win32)

(defwin32-dll "hostfxr.dll" :path "C:\\Program Files\\dotnet\\host\\fxr\\hostfxr.dll")

(defconstant +fx-main+ 0)
(defconstant +fx-init+ 1)
(defconstant +fx-run+ 2)
(defconstant +fx-delegate+ 3)
(defconstant +fx-close+ 4)
(defconstant +fx-load-get+ 5)
(defconstant +fx-get+ 6)
(defconstant +fx-load+ 7)
(defconstant +fx-other+ 8)

(declaim (notinline cil-hostfxr))
(defun cil-hostfxr (what a b c d)
  "a call of this DLL in a build without managed code -> HostApiUnsupportedScenario"
  (declare (type u32 what) (type u64 a b c d) (ignore a b c d))
  (say 0 "hostfxr: refused: the function " (udec what) " in a build without managed code")
  #x800080A6)

;; ARGV has the host's own name, then the managed file, then its arguments; of the startupinfo forms, the file is APP
(defwin32-cdecl "hostfxr_main" :ret :i32 :args ((argc :i32) (argv :addr))
  (cil-hostfxr +fx-main+ (wrap 32 argc) argv 0 0))
(defwin32-cdecl "hostfxr_main_startupinfo" :ret :i32
  :args ((argc :i32) (argv :addr) (host-path :addr) (dotnet-root :addr) (app-path :addr))
  (declare (ignorable host-path dotnet-root))
  (cil-hostfxr +fx-main+ (wrap 32 argc) argv app-path 0))
(defwin32-cdecl "hostfxr_main_bundle_startupinfo" :ret :i32
  :args ((argc :i32) (argv :addr) (host-path :addr) (dotnet-root :addr) (app-path :addr) (bundle :i64))
  (declare (ignorable host-path dotnet-root))
  (if (= bundle 0) (cil-hostfxr +fx-main+ (wrap 32 argc) argv app-path 0) (cil-hostfxr +fx-other+ 0 0 0 0)))

(defwin32-cdecl "hostfxr_initialize_for_dotnet_command_line" :ret :i32
  :args ((argc :i32) (argv :addr) (parameters :addr) (handle :addr))
  (declare (ignorable parameters))
  (cil-hostfxr +fx-init+ (wrap 32 argc) argv handle 0))
(defwin32-cdecl "hostfxr_initialize_for_runtime_config" :ret :i32 :args ((path :addr) (parameters :addr) (handle :addr))
  (declare (ignorable path parameters))
  (cil-hostfxr +fx-init+ 0 0 handle 0))
(defwin32-cdecl "hostfxr_run_app" :ret :i32 :args ((handle :addr)) (cil-hostfxr +fx-run+ handle 0 0 0))
(defwin32-cdecl "hostfxr_get_runtime_delegate" :ret :i32 :args ((handle :addr) (type :i32) (delegate :addr))
  (cil-hostfxr +fx-delegate+ handle (wrap 32 type) delegate 0))
(defwin32-cdecl "hostfxr_close" :ret :i32 :args ((handle :addr)) (cil-hostfxr +fx-close+ handle 0 0 0))

;; no property is kept: HostPropertyNotFound
(defwin32-cdecl "hostfxr_get_runtime_property_value" :ret :i32 :args ((handle :addr) (name :addr) (value :addr))
  (declare (ignorable handle name value))
  (sext 32 #x800080A4))
(defwin32-cdecl "hostfxr_set_runtime_property_value" :ret :i32 :args ((handle :addr) (name :addr) (value :addr))
  (cil-hostfxr +fx-other+ handle name value 0))
(defwin32-cdecl "hostfxr_get_runtime_properties" :ret :i32 :args ((handle :addr) (count :addr) (keys :addr) (vals :addr))
  (declare (ignorable handle keys vals))
  (when (/= count 0) (nt-set-ptr count 0))
  0)
(defwin32-cdecl "hostfxr_get_dotnet_environment_info" :ret :i32
  :args ((dotnet-root :addr) (reserved :addr) (result :addr) (context :addr))
  (cil-hostfxr +fx-other+ dotnet-root reserved result context))
;; the writer before it: none. Nothing is written to the new one: refusals go to the run's log
(defwin32-cdecl "hostfxr_set_error_writer" :ret :addr :args ((writer :addr)) (declare (ignorable writer)) 0)

;; the functions that hostfxr_get_runtime_delegate gives (coreclr_delegates.h: __stdcall)
(defwin32-stdcall "$fxr$load_assembly_and_get_function_pointer" :ret :i32
  :args ((path :addr) (type-name :addr) (method :addr) (delegate-type :addr) (reserved :addr) (delegate :addr))
  (if (/= reserved 0) (sext 32 #x80070057) (cil-hostfxr +fx-load-get+ path type-name method (fxr-pair delegate-type delegate))))
(defwin32-stdcall "$fxr$get_function_pointer" :ret :i32
  :args ((type-name :addr) (method :addr) (delegate-type :addr) (context :addr) (reserved :addr) (delegate :addr))
  (if (or (/= reserved 0) (/= context 0))
      (sext 32 #x80070057)
      (cil-hostfxr +fx-get+ 0 type-name method (fxr-pair delegate-type delegate))))
(defwin32-stdcall "$fxr$load_assembly" :ret :i32 :args ((path :addr) (context :addr) (reserved :addr))
  (if (or (/= reserved 0) (/= context 0)) (sext 32 #x80070057) (cil-hostfxr +fx-load+ path 0 0 0)))

(declaim (type u64 *fxr-type* *fxr-out*))
(defparameter *fxr-type* 0)                       ; the delegate's type name of the call at work
(defparameter *fxr-out* 0)
(defun fxr-pair (type out)
  "two more arguments for CIL-HOSTFXR, kept where it reads them -> 0"
  (declare (type u64 type out))
  (setq *fxr-type* type *fxr-out* out)
  0)
