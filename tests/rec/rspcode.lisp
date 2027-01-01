;;;; rspcode.lisp - the N64's RSP declared as a unit (core/unit.lisp) beside the stand-in vrn64.lisp, for the tests of its blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What src/rec/unitrec.lisp reads of the machine's own declaration (src/sys/n64/rspunit.lisp): no registers that are a
;;;; device's, and no windows of time.

(in-package :sys.n64)

(defparameter *rsp-insns* 0)
(defunit rsp
  :isa isa.mips::rsp :cpu (isa.mips::make-mips) :step isa.mips::rsp-step
  :code (isa.mips:+rsp-imem+ #x1000 :read)
  :memory ((isa.mips:+rsp-dmem+ #x1000 :read :write))
  :ran *rsp-insns*
  :pages (#x04010000 #x04800000)
  :lost (error "a job did not come back"))
