;;;; statewrite.lisp - a body that reads a register it wrote reads what it wrote (symexec): MUL's carry is whether the
;;;; product's upper half, in the register that the body has just set, is not 0
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((*print-pretty* nil))
  (flet ((say (what body &optional env)
           (format t "~A~%" what)
           (loop for (place . v) in (reverse (symexec body env)) do (format t "  ~(~A <- ~S~)~%" place v))))
    (say "a write read after it" '((setq hi (ash a -4)) (setq cf (b2i (/= hi 0)))))
    (say "the last of two writes" '((setq hi a) (setq hi b) (setq cf hi)))
    ;; PSETQ reads all of them before it writes any
    (say "psetq" '((psetq lo (wrap 4 (* lo src)) hi (ash (* lo src) -4)) (setq cf (b2i (/= hi 0)))) '((src . src)))
    (say "read before it is written" '((setq cf hi) (setq hi a)))
    (say "written on one way only" '((when (= c 1) (setq hi a)) (setq cf hi)))
    (say "a variable of a LET" '((let ((hi a)) (setq hi b) (setq cf hi)))))
  ;; the registers that MUL and IMUL read and the encoding does not name: the accumulator alone
  (dolist (name '(isa.x86::mul.r/m64 isa.x86::mul.r/m32 isa.x86::imul.r/m64))
    (let ((f (find name (isa.x86::x86-mode-list (isa.x86::x86-mode)) :key #'isa.x86:x86f-name)))
      (format t "~(~A~) reads ~(~S~), writes ~S~%" name (getf (x86-constraints f) :ins) (getf (x86-constraints f) :outs)))))
