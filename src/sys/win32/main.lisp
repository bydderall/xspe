;;;; main.lisp - Windows as a program: load an executable and its DLLs, run it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine's part of the emulator binary of XSPE_MACHINE=win32; the command line's shared
;;;; options, the run loop and save states are the run interface's (src/run/machine.lisp). IMAGE
;;;; is the program's executable (a PE image of the NT target); --args gives the rest of its command line,
;;;; --dll-dir and --dll-override the DLLs that take the place of the virtual ones
;;;; (nt/dlls.lisp). The run ends when the program exits or faults.

(defpackage :sys.win32.main
  (:use :cl :core :lib :sys.x64 :os.win32 :run))

(in-package :sys.win32.main)

(define-machine-options "IMAGE: a Windows program (a PE executable of the build's NT target, XSPE_NT_MODELS)"
  (:path "--args" os.win32::*opt-args* "TEXT" "the program's command line after its name, as one argument")
  (:path "--dll-dir" os.win32::*opt-dll-dir* "DIRS"
         "directories of real DLLs (split by \":\") that take the place of the virtual DLLs of their names")
  (:path "--dll-override" os.win32::*opt-dll-override* "NAMES"
         "the DLLs --dll-dir overrides: \"all\" (the default) or file names split by \",\" (kernel32.dll,ucrtbase.dll); a name \"-NAME\" keeps that DLL virtual (all,-d3d12.dll,-dxgi.dll)")
  (:path "--nls-dir" os.win32::*opt-nls-dir* "DIR"
         "the directory of Wine's .nls files (share/wine/nls), read by NtInitializeNlsFiles and NtGetNlsSectionPtr")
  (:path "--fonts-dir" os.win32::*opt-fonts-dir* "DIR"
         "the directory of the TrueType fonts, the program's C:\\windows\\Fonts (share/wine/fonts)")
  (:path "--wine-debug" os.win32::*opt-wine-debug* "CHANNELS"
         "the debug channels of Wine's DLLs, as its WINEDEBUG: [class][+-]channel split by \",\" (trace+seh,+relay,fixme-all)"))

;; the machine's state, for save states
;; a mathematical function's second result (mathbind.lisp) is a thread's own, and nothing between two calls
(define-state :packages (:sys.x64 :os.win32 :os.clr :isa.cil)
  :except (os.clr::*mp-d0* os.clr::*mp-d1* os.clr::*mp-d2* os.clr::*mp-i0* os.clr::*mp-i1*))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)))

;;; ---- the run interface's hooks (src/run/machine.lisp) ----------------------------------------

(defun machine-open () (present:present-video-mode 640 480 4 3) 0)
(define-machine-counters :insns *cpu-insns* :loaded ((apply-options)))

(defun machine-boot ()
  (apply-options)
  (setq os.win32::*sys-trace* (if (>= *opt-log* 3) 1 0))
  (let ((r (os.win32::w32-load-program *opt-image*)))
    (when (= r fmt-ok)
      (say 0 "win32: entry " (hex (aref *mod-entry* 0) 8) " of " (udec *mod-count*) " modules; imports: "
           (udec *link-module*) " from modules, " (udec *link-hle*) " virtual, " (udec *link-unknown*) " unknown")
      (os.win32::font-ensure)
      (if (os.win32::wine-ntdll-p) (os.win32::wine-start) (os.win32::w32-start)))
    r))

(defun machine-exit-status ()
  "the program's exit code (its entry's result, or ExitProcess's), a signed 32-bit status as the host takes it
   (an NTSTATUS such as C0000142h is negative)"
  (sext 32 (wrap 32 *exit-code*)))

(defun machine-peek (address) (declare (type u64 address)) (mem-read 32 address :le))

;; a frame is a swap chain's, or one made of what the windows draw (nt/surface.lisp)
(define-machine-counters :frames (wrap 64 (+ os.win32::*d3-presents* os.win32::*surf-frames*)))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run 100000)))
    (os.win32::thread-tick)
    (os.win32::surf-present)
    (if (and (= r +cpu-go+) (= *cpu-stopped* 0)) +run-go+ +run-exit+)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2)
    (say 0 "cpu: at " (hex (cpu-pc) 8))
    (say-trail))
  (say 0 "run: instructions " (udec *cpu-insns*) ", stub calls " (udec *hle-todo-calls*)
       ", unknown calls " (udec *hle-unknown-calls*) ", exit " (udec *exit-code*)
       ", real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
