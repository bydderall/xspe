;;;; exec.lisp - .NET CIL decoder, executor, variable instruction length, step, and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defun cil-illegal (cpu insn)
  (declare (type cil cpu) (ignore insn))
  (with-isa (cil) (raise :illegal)))

;; 48-bit little-endian instruction window at guest byte address A
(defmacro cil-fetch (a)
  (let ((g (gensym "A")))
    `(let ((,g ,a))
       (logior ,@(loop for k below 6 collect `(ash (mem 8 (+ ,g ,k)) ,(* 8 k)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-length-groups (prefix)
    (let ((h nil))
      (dolist (o (cil-optab) (sort h #'< :key #'car))
        (when (and (eql (cil-op-prefix o) prefix)
                   (not (eq (cil-op-mnemonic o) 'switch)))
          (let* ((l (cil-op-length o))
                 (c (assoc l h)))
            (if c (push (cil-op-opcode o) (cdr c))
                  (push (list l (cil-op-opcode o)) h)))))))

  ;; Verify every optab row has a DEFCIL before defining decoders/executors
  (let ((missing (remove-if (lambda (o) (member (cil-op-mnemonic o) *cil-defined*))
                            (cil-optab))))
    (when missing
      (error "CIL optab rows without DEFCIL: ~{~(~A~)~^ ~}" (mapcar #'cil-op-mnemonic missing)))))

(defmacro define-cil-length ()
  `(defun cil-insn-length (cpu insn)
     (declare (type cil cpu) (type (unsigned-byte 48) insn) (ignorable cpu))
     (with-isa (cil)
       (case (ldb (byte 8 0) insn)
         (#x45 (wrap 32 (+ 5 (* 4 (mem 32 (+ (insn-pc) 1))))))
         (#xFE (case (ldb (byte 8 8) insn)
                 ,@(mapcar (lambda (c) `(,(cdr c) ,(car c))) (cil-length-groups #xFE))
                 (otherwise 2)))
         ,@(mapcar (lambda (c) `(,(cdr c) ,(car c))) (cil-length-groups nil))
         (otherwise 1)))))

(define-cil-length)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-sym (isa suffix)
    (intern (concatenate 'string (symbol-name isa) "-" suffix) :isa.cil))

  (defun cil-cpu-forms (m)
    (let ((isa (cil-model-isa m)))
      `((define-executor ,(cil-sym isa "EXECUTE") ,isa :illegal cil-illegal)
        (define-decoder ,(cil-sym isa "DECODE") ,isa)
        (defun ,(cil-sym isa "STEP") (cpu)
          "one instruction: its operands' kinds choose its meaning, its body runs, its result gets its kind; an
exception goes to its handler"
          (declare (type cil cpu))
          (with-isa (,isa)
            (let ((insn (cil-fetch (insn-pc))))
              (declare (type (unsigned-byte 48) insn))
              (step-begin (cil-insn-length cpu insn))
              (let ((prepared (cil-prepare cpu insn)))
                (declare (type (unsigned-byte 16) prepared))
                (unless (flag-p prepared +p-done+)
                  (case (ldb (byte 2 +p-set+) prepared)
                    (0 (,(cil-sym isa "EXECUTE") cpu insn))
                    (1 (cil-i4-execute cpu insn))
                    (2 (cil-r4-execute cpu insn))
                    (otherwise (cil-r8-execute cpu insn))))
                (setf (cil-steps cpu) (wrap 32 (+ (cil-steps cpu) 1)))
                (when (= (cil-exc cpu) 0) (cil-finish cpu prepared)))
              (if (= (cil-exc cpu) 0)
                  (step-end)
                  (cil-dispatch cpu))))
          nil)
        (defun ,(cil-sym isa "RUN") (cpu max)
          (declare (type cil cpu) (type (unsigned-byte 32) max))
          (let ((n 0))
            (declare (type (unsigned-byte 32) n))
            (loop
              (when (or (/= (cil-halt cpu) +halt-run+) (/= (cil-exc cpu) 0) (>= n max))
                (return n))
              (,(cil-sym isa "STEP") cpu)
              (setq n (1+ n)))))))))

(define-cil-prepare)

(defmacro define-cil-cpus ()
  "the executors of the typed meanings, and each model's executor, step and run"
  `(progn
     ,@(loop for (nil . isa) in *cil-set-isas*
             collect `(define-executor ,(cil-sym isa "EXECUTE") ,isa :illegal cil-illegal))
     ,@(loop for m in (cil-models) append (cil-cpu-forms m))))

(define-cil-cpus)

(defmacro cil-step (model cpu)
  `(,(cil-sym (cil-model-isa model) "STEP") ,cpu))

(defmacro cil-run (model cpu max)
  `(,(cil-sym (cil-model-isa model) "RUN") ,cpu ,max))

;;; What CIL-INVOKE and the handlers run on: the last model of the build. Its models differ in what they have, and a
;;; build that has several (a test) gives the newest last.
(defmacro define-cil-run-until ()
  (let ((step (cil-sym (cil-model-isa (car (last (cil-models)))) "STEP")))
    `(defun cil-run-until (cpu depth)
       (declare (type cil cpu) (type (unsigned-byte 16) depth))
       (loop
         (when (or (<= (cil-depth cpu) depth) (/= (cil-halt cpu) +halt-run+) (/= (cil-exc cpu) 0))
           (return nil))
         (,step cpu)))))
(define-cil-run-until)
