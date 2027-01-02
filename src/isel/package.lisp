;;;; package.lisp - the ISEL package: guest-to-host instruction selection by semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isel
  (:use :cl :core)
  (:export
    ;; the generic matcher; each pair front-end (<guest><host>.lisp)
    ;; exports its own entry points
    #:canon #:lift-immediates #:unify #:*tile-cost* #:plan-ssa #:*grv-float-model*))

(in-package :isel)
;; *GRV-FLOAT-MODEL* is defined and exported in :core (src/core/fmode.lisp) and re-exported here.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *memo-limit* 131072
    "the most answers a search's memo of one function of forms (UWIDTH's, STATIC-P's, SIMP's,
     DOUBLE-FACTS's, GF2-SPEC-ENTRY's, top-level COVER's) keeps: the cover makes forms of its own
     all the time, so an unbounded memo would keep them all. A memo at the limit starts again empty")

  (defvar *tree-cost-memo* nil)
  (defvar *plan-bytes-memo* nil)

  (defun memo-keep (table key value)
    "VALUE kept in TABLE for KEY (a memo of *MEMO-LIMIT* answers at most) -> VALUE"
    (when (>= (hash-table-count table) *memo-limit*)
      (clrhash table))
    (setf (gethash key table) value))

  (defvar *mentions-memo* nil "while a search runs, an EQ table: form -> ((key . place) ...), bounded")

  ;; A search's answers: the forms are DAGs, which a reader without a table walks as trees. Each is asked for with what it depends on:
  (defvar *uwidth-memo* (make-hash-table :test 'eq) "UWIDTH's: *UWIDTH-LEAF* *FIELD-WIDTHS* *SIZED-FORMS* *RANGE-LEAF* *RANGE-FACTS*")
  (defvar *const-range-memo* (make-hash-table :test 'eq) "CONST-RANGE-1's: as UWIDTH's, but *SIZED-FORMS*, which only a file's load changes")
  (defvar *simp-memo* nil "SIMP's, (contexts): ((ctx . eq-table) ...), LRU, <= 16 contexts: as UWIDTH's; nil: no search runs")
  (defvar *simp-lane-leaves* nil "(entries): the lane maps' *UWIDTH-LEAF* functions made for SIMP, each (w params outer function)")
  (pushnew "ISEL" *declared-only-packages* :test #'string=)
  (defvar *static-memo* nil "STATIC-P's: *FIELD-WIDTHS* *PURE-FNS* *STATIC-LEAVES*")
  (defvar *perm-memo* nil "an EQUAL table: a permutation's goal (PERM-GOAL) -> its answer: as UWIDTH's")
  (defvar *port-cover-memo* nil "an EQUAL table, PORT-IMPROVE-COVER's: kind, width, cost; not asked for: its search's leaves, fields, host")

  (defmacro with-search-memos (&body body)
    "BODY with tables of its own: one search (SEARCH-VARIANTS an instruction's, OP-MATCH-ON an operation's, COVER where none runs)"
    `(let ((*static-memo* (make-hash-table :test 'eq)) (*uwidth-memo* (make-hash-table :test 'eq)) (*mentions-memo* (make-hash-table :test 'eq))
           (*const-range-memo* (make-hash-table :test 'equal)) (*perm-memo* (make-hash-table :test 'equal)) (*port-cover-memo* (make-hash-table :test 'equal))
           (*simp-memo* (list nil)) (*simp-lane-leaves* (list nil)) (core:*desugar-memo* (make-hash-table :test 'eq)))
       ,@body))

  (defun cover (expr kind leaves memo)
    "COVER-FROM-TOP with a search's tables: where no search runs, this cover is one (a PORT-IMPROVE-COVER's that is bound stays)"
    (if *simp-memo* (cover-from-top (core:desugar-1-step expr) kind leaves memo)
        (let ((port *port-cover-memo*))
          (with-search-memos (when port (setq *port-cover-memo* port)) (cover-from-top (core:desugar-1-step expr) kind leaves memo)))))

  (defun mentions-p (form syms)
    "does FORM name one of SYMS (outside a quote)? -> its tail of SYMS"
    (if (and *mentions-memo* (consp form) (not (eq (car form) 'quote)))
        (let* ((key (if (and (consp syms) (null (cdr syms)) (symbolp (car syms))) (car syms) syms))
               (kept (gethash form *mentions-memo*))
               (hit (assoc key kept :test #'equal)))
          (if hit (and (cdr hit) (nthcdr (cdr hit) syms))
              (let ((answer (mentions-p-1 form syms)))
                (when (>= (hash-table-count *mentions-memo*) (min *memo-limit* 4096))
                  (clrhash *mentions-memo*) (setq kept nil))
                (setf (gethash form *mentions-memo*)
                      (cons (cons key (and answer (- (length syms) (length answer))))
                            (if (cdr kept) (list (car kept)) kept)))
                answer)))
        (mentions-p-1 form syms)))

  (defun mentions-p-1 (form syms)
    "MENTIONS-P, without the memo (matches symbol or cons keys over a shared DAG, and a plan's (tile . result))"
    (let ((seen nil) (n 0) (has-cons (some #'consp syms)))
      (labels ((walk (form)
                 (cond ((symbolp form) (member form syms))
                       ((consp form)
                        (cond ((eq (car form) 'quote) nil)
                              ((and seen (gethash form seen)) nil)
                              ((and (atom (cdr form)) (cdr form)) (or (walk (car form)) (walk (cdr form))))
                              (t (when (and (null seen) (> (setq n (1+ n)) 64))
                                   (setq seen (make-hash-table :test 'eq)))
                                 (when seen (setf (gethash form seen) t))
                                 (or (and has-cons (member form syms :test #'equal)) (some #'walk form))))))))
        (walk form)))))
