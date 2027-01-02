;;;; bigend.lisp - tests/xcc/bigend.c lowered for a big-endian target, run by the C bitcode's interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As lower.lisp, for bigend.c's cases: check(k) with its argument in r0, the return address in r254 (a
;;;; halt), the stack in r255, the result in r0.
(in-package :isa.cbc)

(defconstant +stack+ #x80000)
(defconstant +stop+ #x8000)

(defvar *cpu* (make-cbc))
(declaim (type cbc *cpu*))

(define-entry main "main" ()
  (let ((cpu *cpu*))
    (dotimes (i (length *cc-image*))
      (cbc-store-le 64 (+ +cc-base+ (* 8 i)) (aref *cc-image* i)))
    (cbc-store-le 64 +stop+ #x3F00000000000000)
    (dotimes (k 22)
      (setf (aref (cbc-r cpu) 0) k
            (aref (cbc-r cpu) 254) +stop+
            (aref (cbc-r cpu) 255) +stack+
            (cbc-exc cpu) 0
            (cbc-pc cpu) +cc-check+)
      (cbc-run cpu 100000)
      (host-write-string "check ")
      (host-write-dec k)
      (host-write-string " ")
      (host-write-hex (aref (cbc-r cpu) 0) 16)
      (unless (and (= (cbc-pc cpu) +stop+) (= (aref (cbc-r cpu) 255) +stack+))
        (host-write-string " did not return: exc ")
        (host-write-dec (cbc-exc cpu))
        (host-write-string " pc ")
        (host-write-hex (cbc-pc cpu) 8))
      (host-newline))))

(main)
