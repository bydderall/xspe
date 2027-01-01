;;;; gprhost.lisp - the instruction table of a host whose code maker holds every value in a GPR.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; emitsolv.lisp says this of the host it makes code for, whether its table comes from a file of src/isel or is solved.
;;;; The plan search runs before the recompiler is loaded and chooses from the same table, so it reads this file too,
;;;; behind the host's own (files.cmake).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(gpr-only-host))

  (defun gpr-only-host (name)
    "make host NAME's table (INSN-HOST's) that of a code maker that holds every value in a GPR, those of a guest's
     floating-point registers too: a tile that names the host's own :fpr file is left out, since it would read or
     write the register of the same number there, and a register of any file of the guest that fits a GPR is an
     operand as a GPR is. Once is enough, twice is the same"
    (let* ((row (or (assoc name *isel-hosts*) (error "no host table ~S" name))) (table (cdr row))
           (tiles (getf table :tiles)) (leaf-p (getf table :leaf-p)) (w (getf table :gpr-width)))
      (unless (getf table :gpr-only)
        (setf (cdr row)
              (list* :gpr-only t
                     :tiles (lambda ()
                              (remove-if (lambda (tl) (or (eq (getf tl :rkind) :fpr) (member :fpr (getf tl :okinds))))
                                         (funcall tiles)))
                     :leaf-p (lambda (expr kind fields)
                               (or (funcall leaf-p expr kind fields)
                                   (and (eq kind :i64) (consp expr) (eq (car expr) :rf) (cddr expr)
                                        (let ((n (uwidth expr))) (and n (<= n w))))))
                     table)))))

  ;; the hosts with a file in src/isel
  (when (assoc :rv64 *isel-hosts*) (gpr-only-host :rv64)))
