;;;; spuunit.lisp - print pre-generated SPU unit plans, emitters, tables, and jobs (cmake/kit.cmake).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run inside kit-plans.bulk after cmake/spuunit-cap.lisp and src/rec/spuunit.lisp so the unit's
;;;; isel/SAT proofs (spu-unit-pair, rotated-table emitters, spu-steps, jobs, and device-register
;;;; emitters) are solved once per build and cached rather than running satcore inline during
;;;; kit lowering.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-unit-intern-gensyms (form)
    "Replace every uninterned symbol in FORM with a deterministic symbol in :REC not already present in FORM."
    (let ((names nil) (taken (make-hash-table :test 'equal)) (n -1))
      (labels ((note (x)
                 (loop while (consp x) do
                   (note (car x))
                   (setq x (cdr x)))
                 (when (and (symbolp x) (symbol-package x))
                   (setf (gethash (symbol-name x) taken) t)))
               (another ()
                 (loop (let ((s (format nil "%U~D" (incf n))))
                         (unless (gethash s taken) (return (intern s :rec))))))
               (walk (x)
                 (cond ((consp x)
                        (let ((acc nil))
                          (loop while (consp x) do
                            (push (walk (car x)) acc)
                            (setq x (cdr x)))
                          (let ((res (if x (walk x) nil)))
                            (dolist (el acc res) (setq res (cons el res))))))
                       ((and (symbolp x) x (null (symbol-package x)))
                        (or (cdr (assoc x names))
                            (let ((s (another))) (push (cons x s) names) s)))
                       (t x))))
        (note form)
        (walk form))))

  (defun dump-spu-unit-plans ()
    (let ((*package* (find-package :rec))
          (*print-pretty* nil)
          (*print-circle* nil)
          (pair (loop for p in *spu-unit-pair*
                      collect (if (eq (second p) :refused)
                                  (list (first p) :refused)
                                  (let ((vs (remove-if-not #'consp (rest p))))
                                    (if vs (list (first p) (list (first (first vs)))) (list (first p)))))))
          (forms (mapcar #'spu-unit-intern-gensyms (reverse *spu-unit-captured*))))
      (format t ";;;; pre-generated SPU unit plans, emitters, tables, and jobs (cmake/spuunit.lisp)~%")
      (format t "(in-package :rec)~%")
      (format t "(eval-when (:compile-toplevel :load-toplevel :execute)~%")
      (format t "  (setq *spu-unit-pregen-pair* '~S~%" pair)
      (format t "        *spu-unit-pregen-forms* '(~%")
      (dolist (f forms)
        (format t "    ~S~%" f))
      (format t "  )))~%"))))

(dump-spu-unit-plans)
