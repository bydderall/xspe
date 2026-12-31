;;;; ppufpscr.lisp - the PPU's float instructions where the FPSCR is kept (an mle or lle build): each has a plan of its
;;;; ordinary result (src/core/fmode.lisp, FP-ORDINARY-WRITES) that writes the value and the whole FPSCR as the
;;;; instruction does, under the enables' seed, and leaves for the interpreter elsewhere.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let* ((*print-pretty* nil) (*package* (find-package :isa.ppc)) (isa 'isa.ppc::ppu) (host (isel-host :x86))
       (*trap-guests* (adjoin isa *trap-guests*)))
  (labels ((built (name) ; its variants and what they leave out, of the plans that the build searched
             (values (rest (assoc name (auto-pair-plans-for isa :x86))) (second (assoc name (auto-pair-refusals isa :x86)))))
           (swap (from to tree)
             (cond ((eq tree from) to)
                   ((consp tree) (cons (swap from to (car tree)) (swap from to (cdr tree))))
                   (t tree)))
           (without (slot v) ; the variant with SLOT left as it was before the instruction
             (list* (first v) (second v)
                    (mapcar (lambda (w)
                              (if (and (eq (caar w) :slot) (eq (second (car w)) slot)) (cons (car w) `(:leaf (:slot ,slot))) w))
                            (third v))
                    (cdddr v)))
           (unguarded (v) ; the variant that takes every result
             (list* (first v) (second v) (remove '(:trap) (third v) :key #'car :test #'equal) (cdddr v)))
           (wrong (name what v changed)
             ;; a changed plan is not to be proved; and it is to be another one
             (format t "  ~A: ~A~%" what
                     (cond ((equal v changed) "FAIL, the plan has nothing to change")
                           ((eq (first (prove-guest-variant isa host name changed)) :proved) "FAIL, proved")
                           (t "not proved")))))
    ;; a single's product, the narrowing alone (which has a plan of every case too: the ordinary one goes before it)
    ;; and a conversion to an integer: the forms
    (dolist (name '(isa.ppc::fmuls isa.ppc::frsp isa.ppc::fctiwz))
      (multiple-value-bind (vs refusal) (built name)
        (format t "~(~A~): ~D plans~@[, ~A~]~%" name (length vs) refusal)
        (with-isel-host (host)
          (dolist (v vs)
            (format t "  when~(~{ ~S~}~): writes~(~{ ~S~}~)~%" (second v) (mapcar #'car (third v))))
          (when vs
            (let ((v (first vs)))
              (wrong name "the FPSCR not written" v (without 'fpscr v))
              (wrong name "never left for the interpreter" v (unguarded v))
              (when (eq name 'isa.ppc::fmuls)
                (flet ((tile (mode) (find-symbol (format nil "VMULSD.XMM.XMM.XMM.~A-SAE" mode) :isa.x86))
                       ;; the Nth plan with FPSCR[RN] = RN, Rc = 0: an ordinary result's, an exact zero's and, behind the
                       ;; ordinary one that is of the product to nearest, the one of the product toward zero
                       (of (rn n)
                         (nth n (remove (second (nth (* 2 rn) vs)) vs :key #'second :test-not #'equal))))
                  (wrong name "a zero never left for what follows" (of 0 1) (unguarded (of 0 1)))
                  (wrong name "inexact told by one direction" (of 0 2) (swap (tile "RU") (tile "RD") (of 0 2)))
                  ;; a product under the least number rounds up to -0
                  (wrong name "a zero told by one direction" (of 2 1) (swap (tile "RD") (tile "RU") (of 2 1))))))))))
    ;; the FPSCR's own moves keep the plan that they have in every build: their field's place is the instruction's
    (dolist (name '(isa.ppc::mtfsb0 isa.ppc::mtfsfi))
      (multiple-value-bind (vs refusal) (built name)
        (format t "~(~A~): ~D plans~@[, ~A~]~%" name (length vs) refusal)))
    ;; the FPSCR's value holds the result many times over, a fused single's the most: its search and its check work
    ;; each form out once (WITH-SIMP-MEMO), a tenth of the budget; else either takes more than all of it
    (let ((*auto-pair-budget* (floor *auto-pair-default-budget* 10)))
      (multiple-value-bind (plans refusals) (guest-plans isa host :names '(isa.ppc::fmadds) :narrow-scalar t)
        (format t "fmadds within ~D steps: ~D plans~@[, ~A~]~%" *auto-pair-budget* (length (rest (first plans)))
                (second (first refusals)))))))
