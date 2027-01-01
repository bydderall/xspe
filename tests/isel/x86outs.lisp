;;;; x86outs.lisp - what IA-32's forms leave in registers they do not name, and what makes a flag a value.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; I386-OUT-TILES finds its forms and registers in the bodies (X86-UNNAMED-RESULTS): the high halves of MUL
;;;; r/m32 and IMUL r/m32 in EDX, and nothing else of the i486's. X86-FLAG-VALUE-FORMS finds SETB, SETO and MOVZX
;;;; r32, r/m8 by what they compute; a flag operation's price is its forms' (X86-FLAG-OP-FORMS).
(in-package :isel)
(let ((*print-pretty* nil) (mode (isa.x86:x86-mode :i386)))
  (dolist (tl (i386-out-tiles))
    (format t "~(~S~) over~{ ~(~A~)~}: ~(~S~)~%" (getf tl :op) (getf tl :params) (getf tl :body)))
  (dolist (flag '("CF" "OF"))
    (format t "~A as a value:~{ ~(~A~)~}~%" flag (x86-flag-value-forms flag mode)))
  (dolist (kind '(:cc :cf :cfout :ofout :cfout1 :ofout1))
    (let ((tl (find-if (lambda (x) (and (consp (getf x :op)) (eq (car (getf x :op)) kind))) (i386-search-tiles))))
      (if tl
          (format t "~(~S~): ~{~(~A~)~^, ~}; ~A~%" (getf tl :op) (x86-flag-op-forms (getf tl :op) mode)
                  (if (= (i386-cost (getf tl :op) :i64)
                         (loop for n in (x86-flag-op-forms (getf tl :op) mode) sum (i386-form-units n nil)))
                      "their prices' sum" "NOT their prices' sum"))
          (format t "no ~(~S~) tile~%" kind)))))
