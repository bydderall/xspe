;;;; saturn.lisp - the Saturn's dual SH-2 recompiled: the machine's facts (guest.lisp, DEFINE-REC-MACHINE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-rec-machine :sys.saturn isa.sh::sh2
  :step sys.saturn::saturn-sh2-step-one
  :run sys.saturn::saturn-sh2-run-interp
  :steps sys.saturn::saturn-sh2-slice
  :insns sys.saturn::*sh2-insns*
  ;; Leave blocks when stopped/refused, in a delay slot, or while SCU DSP is running
  :pending ((/= (isa.sh::sh-stop cpu) 0) (/= (isa.sh::sh-taken cpu) 0) isa.sh::sh-slot
            (and (= sys.saturn::*dsp-ex* 1) (= sys.saturn::*dsp-ep* 0))))
