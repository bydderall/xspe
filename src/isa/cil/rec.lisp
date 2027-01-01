;;;; rec.lisp - what the generic recompiler asks of a guest with instructions of several lengths (DEFCONTROL :decoded).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A block holds the instructions whose body is all that they do: those that the step (exec.lisp) neither chooses a
;;;; meaning for nor gives a result's kind. So no value is computed in a block yet; README.md, Recompiler, says which
;;;; mechanism lets the others in.

(in-package :isa.cil)

(defconstant +cil-rec-slots+ 65536)
(defconstant +cil-rec-bad+ #xFFFFFFFF)

(declaim (type (simple-array (unsigned-byte 64) (65536)) *cil-rec-pc*)
         (type (simple-array (unsigned-byte 32) (65536)) *cil-rec-form* *cil-rec-offset*)
         (type (simple-array (unsigned-byte 8) (65536)) *cil-rec-length*))
(defparameter *cil-rec-pc* (make-array 65536 :element-type '(unsigned-byte 64) :initial-element 0)
  "the address of the instruction decoded in a slot, plus 1")
(defparameter *cil-rec-form* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
  "its number in the model's ISA, +CIL-REC-BAD+ for one that no block holds")
(defparameter *cil-rec-offset* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cil-rec-length* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 1))

(declaim (notinline cil-rec-run cil-rec-invalidate))
(defun cil-rec-run (cpu max)
  "run recompiled blocks at the PC, up to MAX instructions -> how many; 0: the interpreter steps"
  (declare (type cil cpu) (type (unsigned-byte 64) max) (ignore cpu max))
  0)
(defun cil-rec-invalidate () "forget the recompiled blocks (the recompiler defines it again)" nil)

(defun cil-rec-flush ()
  "the code of some method is other bytes now: the loader calls this where it gives a module's memory back"
  (dotimes (i 65536) (setf (aref *cil-rec-pc* i) 0))
  (cil-rec-invalidate)
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cil-rec-inside-p (o)
    "does the body of O say all that O does? By the table: no result, no typed meaning, no store into a local"
    (let ((name (symbol-name (cil-op-mnemonic o))))
      (and (null (cil-op-pushes o))
           (equal (cil-row-action o) '+p-none+)
           (not (member (cil-op-mnemonic o) *cil-raw*))
           (not (member (cil-op-mnemonic o) '(switch break)))
           ;; a store may raise, and have a prefix: the step looks after both
           (not (search "IND" name)) (not (search "ELEM" name))))))

(defmacro define-cil-rec-decode ()
  (let ((rows (remove-if-not #'cil-rec-inside-p (cil-optab))))
    (flet ((select (key)
             (let ((groups nil))
               (dolist (o rows (reverse groups))
                 (let ((g (assoc (funcall key o) groups)))
                   (unless (cil-op-prefix o)
                     (if g (push (cil-op-opcode o) (cdr g)) (push (list (funcall key o) (cil-op-opcode o)) groups))))))))
      `(progn
         (defun cil-rec-size (insn)
           "bytes of INSN where a block may hold it, else 0"
           (declare (type (unsigned-byte 48) insn))
           (case (ldb (byte 8 0) insn)
             ,@(loop for (n . ops) in (select #'cil-op-length) collect `(,ops ,n))
             (otherwise 0)))
         (defun cil-rec-offset-of (insn)
           "the field OFFSET of INSN"
           (declare (type (unsigned-byte 48) insn))
           (case (cil-rec-size insn)
             (2 (ldb (byte 8 8) insn))
             (5 (ldb (byte 32 8) insn))
             (otherwise 0)))))))
(define-cil-rec-decode)

(defmacro cil-rec-decode (insn)
  (list (cil-sym (cil-model-isa (car (last (cil-models)))) "DECODE") insn))

(defun cil-rec-fetch (addr)
  "decode the instruction at ADDR -> its slot"
  (declare (type (unsigned-byte 64) addr))
  (with-isa (cil)
    (let* ((pc (wrap 32 addr)) (i (wrap 16 (logxor pc (ash pc -16)))))
      (declare (type (unsigned-byte 32) pc i))
      (unless (= (aref *cil-rec-pc* i) (+ pc 1))
        (let* ((insn (cil-fetch pc)) (n (cil-rec-size insn)))
          (declare (type (unsigned-byte 48) insn) (type (unsigned-byte 8) n))
          (setf (aref *cil-rec-pc* i) (+ pc 1)
                (aref *cil-rec-length* i) (if (= n 0) 1 n)
                (aref *cil-rec-offset* i) (cil-rec-offset-of insn)
                (aref *cil-rec-form* i) (if (= n 0) +cil-rec-bad+ (wrap 32 (cil-rec-decode insn))))))
      i)))

(defun cil-rec-form (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (< slot +cil-rec-slots+) (aref *cil-rec-form* slot) +cil-rec-bad+))
(defun cil-rec-outside-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (= (cil-rec-form slot) +cil-rec-bad+))
(defun cil-rec-len (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (< slot +cil-rec-slots+) (aref *cil-rec-length* slot) 1))
(defun cil-rec-offset (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (< slot +cil-rec-slots+) (aref *cil-rec-offset* slot) 0))
