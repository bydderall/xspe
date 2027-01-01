;;;; fetch.lisp - a page's right to run, for the CPUs whose step does not ask it: IA-32 and AArch64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The run loop's hook (src/sys/x64/cpurun.lisp), before each instruction: its first byte's page. An instruction that
;;;; begins on a page that may run and ends on one that may not is run *(a gap)*.

(in-package :os.win32)

(defun cpu-fetch-ok (pc)
  (declare (type u64 pc))
  (cpu-set-fault-kind 0)
  (vm-access-ok pc 1 +vm-x+ +pf-exec+))
