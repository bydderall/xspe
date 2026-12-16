;;;; coversteps.lisp - in a write kept by content, the steps an effort budget counts in a static choice's
;;;; cases are the same in one process and in ctil's workers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An effort budget (core's WITH-EFFORT) counts the nodes the cover computes, and a node found in the
;;;; memo is not computed: in one process a static choice's second case finds what the first covered,
;;;; in the workers (COVER-STATIC-APART) it does not. In a write kept by content (*COVER-CASES-OWN*,
;;;; search.lisp's WRITE-COVER-FRESH) each case is covered in memos of its own (COVER-WITH-OWN-MEMOS):
;;;; its steps do not depend on what was covered before, and the cases go to the workers under a budget
;;;; too, their steps added in the order one process covers them. Here (ctil --workers 4) the same plan,
;;;; the same steps and the same end of a budget with *WORKERS* 1 and in the workers.

(in-package :isel)

(defparameter *tiles*
  (list (list :op 'add :rkind :u32 :params '(x y) :okinds '(:u32 :u32) :body '(add x y))
        (list :op 'sub :rkind :u32 :params '(x y) :okinds '(:u32 :u32) :body '(sub x y))))

(defparameter *e* '(add (add (sub a b) c) (sub (add (sub a b) c) (sub a b))))

(defparameter *choice* `(if (s) ,*e* (if (s2) (sub ,*e* d) (add d ,*e*))))

(defun steps-of (thunk)
  "the steps THUNK counts, and its values as a list"
  (let* ((s0 *effort-used*) (r (multiple-value-list (funcall thunk))))
    (values (- *effort-used* s0) r)))

(defun choice-cover (budget memo)
  (let ((*alternatives* nil)
        (*rewrites* nil)
        (*leaf-p* (lambda (expr kind leaves) (declare (ignore kind leaves)) (member expr '(a b c d))))
        (*static-p* (lambda (x) (member x '((s) (s2)) :test #'equal)))
        (*tile-source* (lambda () *tiles*))
        (*cover-cases-own* t))
    (with-effort (budget) (multiple-value-list (cover *choice* :u32 nil memo)))))

(format t "workers: ~D~%" (worker-count))
;; a case's steps do not depend on what the memo around it holds
(let ((held (make-hash-table :test 'equal)))
  ;; (the memo holds the covers of the cases' parts, not the choice: a write's cover starts empty)
  (let ((*workers* 1)) (choice-cover nil held))
  (remhash (list *choice* :u32) held)
  (format t "steps with an empty memo and with one that holds its parts: ~D and ~D~%"
          (steps-of (lambda () (let ((*workers* 1)) (choice-cover nil (make-hash-table :test 'equal)))))
          (steps-of (lambda () (let ((*workers* 1)) (choice-cover nil held))))))
(multiple-value-bind (n1 r1) (steps-of (lambda () (let ((*workers* 1)) (choice-cover nil (make-hash-table :test 'equal)))))
  (multiple-value-bind (n4 r4) (steps-of (lambda () (choice-cover nil (make-hash-table :test 'equal))))
    (format t "static choice: ~D steps in one process, ~D in the workers; ~:[another~;the same~] plan~%"
            n1 n4 (equal r1 r4))
    ;; budgets that end in the first case, in the last, and in none
    (dolist (b (list 5 (- n1 3) n1))
      (let ((one (let ((*workers* 1)) (choice-cover b (make-hash-table :test 'equal))))
            (many (choice-cover b (make-hash-table :test 'equal))))
        (format t "budget ~D: ~:[differs~;the same~] (~A)~%" b (equal one many)
                (if (eq one :past-budget) "past the budget" "covered"))))))
