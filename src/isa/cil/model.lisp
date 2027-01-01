;;;; model.lisp - .NET CIL models (ecma335, net8), each its own ISA over shared state CIL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(define-isa-model-accessors cil :role :cpu :sym-prefix :none :prop t :has t)

(defmacro defcilmodel (name &rest props)
  `(progn
     (defmodel ,name :family cil ,@props)
     (defisa ,name :width 48 :endian :little :state cil
       :doc ,(format nil ".NET CIL (ECMA-335 Partition III), model ~(~A~)" name))))

;;; The width of native int, of a managed pointer and of a stored reference (ECMA-335 I.12.1.1): a property of the
;;; model, and one for the build, since the records, the heap and the library are laid out with it.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-model-ptr-bytes ()
    (let ((widths (remove-duplicates (mapcar (lambda (m) (cil-model-prop m :ptr-bytes)) (cil-models)))))
      (unless (= (length widths) 1)
        (error "the CIL models of a build have one pointer width, not ~S (~S)" widths (cil-models)))
      (first widths))))

(defmacro cil-ptr-bytes () "bytes of a pointer of the build's CIL models, a constant" (cil-model-ptr-bytes))

;;; A numeric instruction means what the types of its operands say (ECMA-335 III.1.5): one encoding, one meaning
;;; for each type. A model's own ISA holds the meaning on 64 bits; the meanings on 32 bits and on the two F
;;; formats are ISAs of their own with the same encodings, which all models share (defcil.lisp, sets).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *cil-set-isas* '((:i4 . cil-i4) (:r4 . cil-r4) (:r8 . cil-r8)) "a set of typed meanings -> its ISA"))

(defmacro define-cil-set-isas ()
  `(progn
     ,@(loop for (set . name) in *cil-set-isas*
             collect `(defisa ,name :width 48 :endian :little :state cil
                        :doc ,(format nil "the numeric instructions of .NET CIL on ~(~A~) operands (ECMA-335 III.1.5)" set)))))
(define-cil-set-isas)
