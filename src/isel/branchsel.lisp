;;;; branchsel.lisp - a choice of two values on a host with no select: a flag, a mask, and an exclusive or.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest's conditional branch writes its next pc as (if TEST TARGET NEXT), both addresses known when the
;;;; instruction is translated. A host with a select (x86's CMOV, A64's CSEL) covers that with one tile. A host
;;;; with none (the PPU, the UNIVAC 1219: the report on RV32I on the 1219, gap G13) covered nothing, though
;;;; each of them computes a comparison as a flag (0 or 1), negates it and has logical operations. The same
;;;; value, for TARGET and NEXT of at most W bits:
;;;;
;;;;   (if TEST a b) = (logxor b (logand (wrap W (- (b2i TEST))) (logxor a b)))
;;;;
;;;; the flag's negation all ones or 0, the exclusive or of two known addresses a constant. The recompiler
;;;; then jumps to the address in a register (glue.lisp's :jump-reg). SELECT-AS-MASK gives that spelling to
;;;; the cover as a fallback (tile.lisp's *COVER-FALLBACKS*): it is tried only where nothing else covers the
;;;; choice, so no plan that a host covers now changes. Each plan is proved as every plan is.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(select-as-mask))

  (defun select-as-mask (expr kind)
    "-> (the mask spelling) of EXPR, a choice (if TEST a b) of two values of known widths wanted as a register
     (KIND :i64), or nil"
    (and (eq kind :i64) (consp expr) (eq (car expr) 'if) (= (length expr) 4)
         (let* ((test (second expr)) (a (third expr)) (b (fourth expr))
                (wa (uwidth a)) (wb (uwidth b)))
           (and wa wb
                (let ((w (max wa wb 1)))
                  (list (simp `(logxor ,b (logand (wrap ,w (- (b2i ,test))) (logxor ,a ,b))))))))))

  (pushnew 'select-as-mask *cover-fallbacks*))
