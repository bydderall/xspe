;;;; modform.lisp - DXBC's forms with a source modifier: an instruction on a negated or absolute source, by a name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An operand of a DXBC instruction may be followed by an extended token that negates it, takes its absolute
;;;; value, or both ([DXBCSPEC]; +DXBC-OPMOD-*+, gen/ops.lisp). The bytecode has no subtraction and no fneg or
;;;; fabs: they are add, iadd and mov with such a source. DEFDXBC-MODFORM names one: the instruction, each
;;;; source's modifier (nil for none), the class of its values and its meaning in core's vocabulary on one 32-bit
;;;; component. An integer instruction's negation is two's complement, a float one's the sign bit's.

(in-package :isa.dxbc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defstruct (dxbc-modform (:conc-name dxbcmf-))
    name     ; the form's name, no instruction's
    params   ; its operands
    base     ; the instruction that it is
    mods     ; each operand's modifier: nil, :neg, :abs or :absneg
    class    ; :int or :float
    body)    ; its meaning

  (defvar *dxbc-modforms* nil "the forms with a source modifier, in the order of their definitions")

  (defun dxbc-find-modform (name) (find name *dxbc-modforms* :key #'dxbcmf-name :test #'equal))

  (defun dxbc-opmod-code (mod)
    "the extended operand token's modifier code of MOD"
    (ecase mod
      ((nil) +dxbc-opmod-none+) (:neg +dxbc-opmod-neg+) (:abs +dxbc-opmod-abs+) (:absneg +dxbc-opmod-absneg+))))

(defmacro defdxbc-modform (name params (base &rest mods) class body)
  "Define NAME, the instruction BASE with its sources under MODS: of CLASS :int or :float, its value BODY."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (unless (= ,(length params) (length ',mods) (length (dxbci-params (dxbc-find-inst ,base))))
       (error "DEFDXBC-MODFORM ~A: ~A has ~D operands" ,name ,base (length (dxbci-params (dxbc-find-inst ,base)))))
     (setq *dxbc-modforms*
           (append (remove ,name *dxbc-modforms* :key #'dxbcmf-name :test #'equal)
                   (list (make-dxbc-modform :name ,name :params ',params :base ,base :mods ',mods :class ,class
                                            :body ',body))))
     ',name))

(defdxbc-modform "fsub" (a b) ("add" nil :neg) :float (fsub :f32 :rne a b))
(defdxbc-modform "fneg" (a) ("mov" :neg) :float (fneg :f32 a))
(defdxbc-modform "fabs" (a) ("mov" :abs) :float (fabs :f32 a))
(defdxbc-modform "isub" (a b) ("iadd" nil :neg) :int (wrap 32 (- a b)))
