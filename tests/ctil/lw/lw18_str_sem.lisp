;;;; lw18_str_sem.lisp - differential test (lower.lisp vs ctil --eval) for string snapshot & mutation semantics
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(declaim (type (base-string 8) *g*))
(defvar *g* "aaaa")

(defstruct sbox
  (tag "aaaa" :type (base-string 8))
  (n 0 :type s64))

(defun two (x n y)
  (declare (type (base-string 8) x y) (type s64 n))
  (+ (* 1000 (char-code (char x 0)))
     (* n 100000)
     (char-code (char y 0))))

(defun bump ()
  (setq *g* "zz")
  1)

(defun bump-box (b)
  (declare (type sbox b))
  (setf (sbox-tag b) "zz")
  1)

(defun local-mutate ()
  (let ((s (make-string 3 :initial-element #\a)))
    (declare (type (base-string 8) s))
    (setf (char s 0) #\Z)
    (setf (schar s 2) #\Q)
    s))

(define-entry main "main" ()
  ;; 1. Global string read into arg 1 before arg 2 mutates *g* in place (evaluator: 197122)
  (setq *g* "aaaa")
  (host-write-dec (two *g* (bump) *g*)) (host-newline)
  ;; 2. Struct string slot read into arg 1 before arg 2 mutates slot in place (evaluator: 197122)
  (let ((bx (make-sbox :tag "aaaa" :n 7)))
    (declare (type sbox bx))
    (host-write-dec (two (sbox-tag bx) (bump-box bx) (sbox-tag bx))) (host-newline))
  ;; 3. Parallel LET snapshots *g* before second binding mutates *g*
  (setq *g* "aaaa")
  (let ((x *g*)
        (y (progn (setq *g* "zz") *g*)))
    (declare (type (base-string 8) x y))
    (host-write-dec (+ (* 1000 (char-code (char x 0))) (char-code (char y 0)))) (host-newline))
  ;; 4. lw-mat snapshots *g* across EQUAL, STRING=, and CONCATENATE when RHS mutates *g*
  (setq *g* "aaaa")
  (host-write-dec (if (equal *g* (progn (setq *g* "zz") "aaaa")) 1 0)) (host-newline)
  (setq *g* "aaaa")
  (host-write-dec (if (string= *g* (progn (setq *g* "zz") "aaaa")) 1 0)) (host-newline)
  (setq *g* "ab")
  (princ (concatenate 'base-string *g* (progn (setq *g* "zz") *g*))) (host-newline)
  ;; 5. Unaliased local MAKE-STRING with SETF CHAR / SCHAR
  (princ (local-mutate)) (host-newline)
  0)
