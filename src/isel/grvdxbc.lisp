;;;; grvdxbc.lisp - grv's minimal DXBC back end: a straight-line compute graph lowered to a cs_5_0 container.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; grvdxil.lisp's sibling for Direct3D 11's bytecode, as much of it as the guest IRs' graphs ask (grvop.lisp's
;;;; GRV-OPS: loads, operations, one store), so that DXBC stays a host while no machine draws with it:
;;;;
;;;;   1. build time: cmake/grvdxbc.lisp proves each grv kind's plan on DXBC's forms (dxbc.lisp's tiles, the host
;;;;      table :dxbc-grv below: a float is its bits, a bool a mask of 0 or all ones, as DXBC's compares give and
;;;;      movc reads it), and DEFINE-GRVDXBC-PLANS turns them into GRVDXBC-EMIT-KIND. Floats, the exact model: a
;;;;      DXBC form whose meaning is only bounded (:ulp, :inexact: div, mad, sqrt, rsq, exp, log, sin, cos) is no
;;;;      plan, so its kind is expanded (grvexp.lisp: fdiv, fsqrt, fmad ...) or refused; a kind whose meaning makes
;;;;      a NaN gets the kit's quiet NaN where its form gives one (as grvdxil.lisp does);
;;;;      Each form's instruction, opcode, destination and source modifiers are isa.dxbc's (DXBC-INST-CALL);
;;;;   2. run time: GRVDXBC-COMPILE, core:grvdecl's DEFINE-GRV-BACKEND as grvcuda.lisp uses it, expands the graph,
;;;;      drops its dead nodes, and writes each live node in node order (isa.dxbc's emitter: each value a temporary's
;;;;      x): a constant, a load or a store of binding 0 (UAV u0) at a constant address, or its kind's plan.
;;;;
;;;; Refused (*GRVDXBC-WHY*, the kind in *GRVDXBC-WHY-KIND*): 1 a kind of no plan; 2 a kind this back end does not
;;;; lower: γ and θ, parameters, ids, atomics, barriers, images, the graphics stages, 64-bit values; 3 a binding
;;;; other than 0, or an address that is not a constant; 4 a capacity. Control flow, dynamic addresses and
;;;; constant buffers wait for a machine that draws with DXBC.

(in-package :isel)

;;; ---- build time: the host table and the plans' forms

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *grvdxbc-fenv* '(:denorm :preserve :nan :preserve) "the float environment: IEEE's")

  (defun grvdxbc-approx-p (op rk oks tl)
    "is DXBC's OP only bounded (its instruction's meaning DXBC-ULP or DXBC-INEXACT)?"
    (declare (ignore tl))
    (mentions-p (isa.dxbc:dxbc-sem-lambda (dxbc-base-op op) (dxbc-lane-type rk 1)
                                          :ops (mapcar (lambda (k) (dxbc-lane-type k 1)) oks) :fenv *grvdxbc-fenv*)
                '(isa.dxbc::dxbc-ulp isa.dxbc::dxbc-inexact)))

  (defvar *grvdxbc-tiles* nil)

  (defun grvdxbc-tiles ()
    "dxbc.lisp's scalar tiles, a float operand or result a u32 of its bits (:dxbc-rkind keeps the result's kind),
     and the integer forms with a source modifier (isub)"
    (or *grvdxbc-tiles*
        (setq *grvdxbc-tiles*
              (grv-decl-project-tiles (append (dxbc-scalar-int-tiles) (dxbc-scalar-float-tiles *grvdxbc-fenv*)
                                              (dxbc-modform-tiles :int))
                                      :approx-p #'grvdxbc-approx-p :orig-rkind-key :dxbc-rkind))))

  (defun grvdxbc-leaf-p (expr kind leaves)
    (declare (ignore kind))
    (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF))))

  (define-isel-host :dxbc-grv
    :tiles grvdxbc-tiles :leaf-p grvdxbc-leaf-p :cost dxbc-scalar-tile-cost :operand dxbc-operand-value
    :fenv (:denorm :preserve :nan :preserve) :bool-mask t :partial t :expand t :floats t :trees t)

  (defun grvdxbc-call (op vars oks)
    "the emitter's call writing DXBC's OP on VARS"
    (declare (ignore oks))
    (let ((tl (or (find op (grvdxbc-tiles) :key (lambda (tl) (getf tl :op)) :test #'equal)
                  (error "grvdxbc: no tile ~S" op))))
      (isa.dxbc:dxbc-inst-call '*gx-m* op (if (eq (getf tl :dxbc-rkind) :f32) 1 0) vars)))

  (defun grvdxbc-gen (plan &optional (ekind :u32))
    (grv-decl-plan-form plan
                        :ekind ekind
                        :leaf-fn (lambda (i k) (declare (ignore k)) `(gx-val (grv-arg-of x ,i)))
                        :const-fn (lambda (v k) (declare (ignore k)) `(gx-const ,(ldb (byte 32 0) v)))
                        :call-fn #'grvdxbc-call))

  (defun grvdxbc-kind-form (name plan)
    (grv-decl-kind-form name plan :dst-place '(aref *gx-id* x) :gen-fn #'grvdxbc-gen
                                  :canon-nan-fn (lambda (f) `(gx-canon-nan ,f)))))

(defmacro gx-emit (op &rest args)
  "emit DXBC's integer instruction OP on ARGS -> its value"
  (isa.dxbc:dxbc-inst-call '*gx-m* op 0 args))

;;; ---- run time

(defvar *gx-m* (isa.dxbc:make-dxbc-module) "the container written last")

(defun gx-const (v) (declare (type u32 v)) (isa.dxbc:dxbc-const-u32 *gx-m* v))

(define-grv-backend grvdxbc
  :short gx :backend :dxbc :mode :linear :value-mode :ssa
  :kind-fn grvdxbc-kind-form
  :const-u32 ((v) (gx-const v))
  :const-bool ((v) (gx-const (if (= v 0) 0 #xFFFFFFFF)))
  :addr ((x) (grv-decl-const-addr x gx-refuse 2))
  :load ((x word) (isa.dxbc:dxbc-emit-uav-load *gx-m* word))
  :store ((x word val) (isa.dxbc:dxbc-emit-uav-store *gx-m* word val))
  :begin (()
    (setq *gx-m* (isa.dxbc:make-dxbc-module))
    (setf (isa.dxbc::dxbcm-num-threads-x *gx-m*) (ash 1 *grv-group-log2*)))
  :overflow-p (() (/= (isa.dxbc::dxbcm-overflow *gx-m*) 0))
  :finish (() (isa.dxbc:dxbc-finish *gx-m*)))

(defun gx-canon-nan (v)
  "V, or the quiet NaN #x7FC00000 where V is a NaN (its magnitude past the infinity's)"
  (declare (type u32 v))
  (let* ((mag (gx-emit "and" v (gx-const #x7FFFFFFF)))
         (nan (gx-emit "ult" (gx-const #x7F800000) mag)))
    (declare (type u32 mag nan))
    (gx-emit "movc" nan (gx-const #x7FC00000) v)))
