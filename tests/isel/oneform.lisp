;;;; oneform.lisp - two writes of one instruction that compute the same take one form of it (WRITES-ONE-FORM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each write takes its cheapest plan alone, and a 32-bit and a 64-bit SUB cost the same. So the flags' write may
;;;; subtract with the one where the result's subtracts with the other. Here such pairs of x86-64 plans are given,
;;;; and what comes back is printed: one form where a proof allows it, both where the values differ.

(in-package :isel)

(defun one-op2 (name a b) (list :op name :i64 '(:i64 :i64) a b))
(defun one-sign (p) (list :op 'isa.x86::shr.r/m32.imm8 :i64 '(:i64 (:imm 8 :sext)) p '(:leaf 31)))
(defun one-reg (n) (list :leaf (list :reg n)))

(defun one-ops (p)
  "the names of plan P's operations, the outer one first"
  (unless (eq (car p) :leaf)
    (cons (if (consp (second p)) (format nil "~A ~A" (first (second p)) (second (second p))) (symbol-name (second p)))
          (mapcan #'one-ops (cddddr p)))))

(defun one-show (what &rest plans)
  "PLANS: each a register's, or (place . plan)"
  (let* ((writes (loop for p in plans for n from 1 collect (if (consp (car p)) p (cons (list :gpr n) p))))
         (costs (mapcar (lambda (w) (if *plan-cost* (funcall *plan-cost* (cdr w) :i64) 0)) writes))
         (cost (variant-writes-cost costs writes)))
    (multiple-value-bind (c new) (writes-one-form cost costs writes)
      (format t "~A: ~:[as given~;cheaper~]~{, ~{~(~A~)~^ of ~}~}~%" what (< c cost)
              (mapcar (lambda (w) (one-ops (cdr w))) new)))))

(defun one-add (constant)
  (list :op 'isa.x86::add.r/m32.imm32 :i64 '(:i64 (:imm 32 :zext)) (one-reg 5) (list :leaf constant)))

(let ((*print-pretty* nil) (*field-widths* '((imm . 12)))
      (sub32 (one-op2 'isa.x86::sub.r/m32.r32 (one-reg 5) (one-reg 6)))
      (sub64 (one-op2 'isa.x86::sub.r/m64.r64 (one-reg 5) (one-reg 6))))
  (with-isel-host ((isel-host :x86))
    ;; bit 31 of the difference is the same in both
    (one-show "the result and its sign" sub32 (one-sign sub64))
    ;; a slot that the pair does not name (a float's status), read and written: the write says how wide it is
    (let ((kept '(:leaf (:slot kept))))
      (one-show "a slot and its sign" (cons '(:slot kept 32) (one-op2 'isa.x86::sub.r/m32.r32 kept (one-reg 6)))
                (one-sign (one-op2 'isa.x86::sub.r/m64.r64 kept (one-reg 6)))))
    ;; all 64 bits of the difference are written: a 32-bit SUB is another value
    (one-show "a result of 64 bits beside one of 32" sub32 sub64)
    ;; one immediate, written two ways: -(imm + 1), and the complement of imm
    (one-show "an immediate written two ways" (one-add '(wrap 32 (- (+ imm 1))))
              (one-sign (one-add '(logxor imm #xFFFFFFFF))))
    ;; a load's address has 0 above its 32 bits: the register's new value, all 64 bits of the sum, is no address,
    ;; though the model of the memory reads the same bytes from it
    (one-show "a load that moves its base"
              (list :op '(:mem isa.x86::mov.r32.r/m32) :i64 '(:i64) (one-op2 'isa.x86::add.r/m32.r32 (one-reg 5) (one-reg 6)))
              (one-op2 'isa.x86::add.r/m64.r64 (one-reg 5) (one-reg 6)))
    ;; a product and a sum of the same doubles: to the prover each is a function it knows nothing of, so it is not asked
    (let ((asked 0) (prove (fdefinition 'prove-same)))
      (setf (fdefinition 'prove-same) (lambda (&rest a) (incf asked) (apply prove a)))
      (one-show "a product and a sum of doubles" (one-op2 '(:xmm isa.x86::mulsd.xmm.xmm/m64) (one-reg 5) (one-reg 6))
                (one-op2 '(:xmm isa.x86::addsd.xmm.xmm/m64) (one-reg 5) (one-reg 6)))
      (format t "questions to the prover: ~D~%" asked)
      (one-show "a sum and a difference" (one-op2 'isa.x86::add.r/m64.r64 (one-reg 5) (one-reg 6))
                (one-op2 'isa.x86::sub.r/m64.r64 (one-reg 5) (one-reg 6)))
      (format t "questions to the prover: ~D~%" asked)
      (setf (fdefinition 'prove-same) prove))
    ;; each sum of this chain reads the one before it twice: 12 deep it has 4096 paths, and each part is looked at once
    (let ((chain sub64) (looks 0) (has (fdefinition 'tree-has)))
      (dotimes (k 12) (setq chain (one-op2 'isa.x86::add.r/m32.r32 chain chain)))
      (setf (fdefinition 'tree-has) (lambda (x tree) (incf looks) (funcall has x tree)))
      (let ((new (nth-value 1 (writes-one-form 1000000 '(0 0) (list (cons '(:gpr 1) sub32) (cons '(:gpr 2) (one-sign chain)))))))
        (format t "a chain of 12 sums over it: ~:[as given~;one form~], ~:[a look on every path~;a look at each part~]~%"
                (dag-some (lambda (x) (eq x sub32)) (cdr (second new))) (< 0 looks 1000)))
      (setf (fdefinition 'tree-has) has))
    ;; a slot that the question gives no width for is refused before any work: the form, whose every part is used
    ;; twice, 12 deep, holds no call to put a variable for, and is not walked as a tree to see that
    (let ((x '(:slot unnamed)) (looks 0) (pure (fdefinition 'pure-call-term-p)))
      (dotimes (k 12) (setq x `(logxor (wrap 64 (+ ,x ,k)) (ash ,x -1))))
      (setf (fdefinition 'pure-call-term-p) (lambda (y) (incf looks) (funcall pure y)))
      (format t "~(~S~), ~:[a look at every use~;a look at each part~]~%" (prove-same x '(:reg 5)) (< looks 1000))
      (setf (fdefinition 'pure-call-term-p) pure))))

;; a large expression is covered by its shared forms (COVER-SHARED), at the price of the whole plan, and up to a size as a tree
;; too: the variant takes the cheaper. The chain's values are read twice each
(let ((*field-widths* nil) (*uwidth-leaf* (lambda (x) (and (consp x) (case (car x) (:reg 64) (:call-result (third x)))))))
  (with-isel-host ((isel-host :x86))
    (dolist (n '(4 14 40))
      (let ((v '(:reg 5)))
        (dotimes (i n) (setq v `(wrap 64 (+ ,v (logxor ,v ,(+ 3 i))))))
        (multiple-value-bind (c p tree-c tree-p) (funcall (cover-strategy (make-hash-table :test 'equal)) '(:gpr 1) v nil nil)
          (format t "a chain of ~D values, ~:[at most~;over~] 50000 forms as a tree: its price ~:[another than~;that of~] its plan, ~:[no other plan~;the tree's beside it~], the variant's cost ~:[not ~;~]the lower~%"
                  n (dag-larger-p v) (eql c (funcall *plan-cost* p :i64)) (and tree-p (dag-larger-p v))
                  (eql (first (case-variant (list (list '(:gpr 1) c p (or tree-c c) (if tree-c tree-p p) nil)) nil nil nil nil))
                       (min c (or tree-c c)))))))))
