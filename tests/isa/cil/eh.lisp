;;;; tests/isa/cil/eh.lisp - CIL exceptions: two passes, filters, finally, fault, rethrow, leave (ECMA-335 I.12.4.2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(a-type 'ex +et-class+ 16 :parent 'objectt)
(a-type 'ex2 +et-class+ 16 :parent 'ex)
(a-field 'order #x7F00 'i4t +fldf-static+)

;; each handler writes its digit at the end of ORDER
(defun digit (d) `((ldsfld order) (ldc.i4.s 10) (mul) (ldc.i4.s ,d) (add) (stsfld order)))
(defun lines (&rest parts) (loop for p in parts append (if (and (consp p) (consp (car p))) p (list p))))

(defun order (name want code eh)
  (with-isa (cil) (set-mem 32 #x7F00 0))
  (chk name (run-code (append code '(done (ldsfld order) (ret))) :result 'i4t :eh eh) (list :ok want +k-i4+)))

(defun catcher (type try end handler handler-end) (list +eh-catch+ try end handler handler-end type))

(order "catch" 1
       (lines 'a '(newobj ex2) '(throw) 'b '(pop) (digit 1) '(leave.s done) 'c)
       (list (catcher 'ex 'a 'b 'b 'c)))

;; the filter answers before the finally handler between it and the throw runs
(order "two-passes" 123
       (lines 'a 'i '(newobj ex2) '(throw) 'j (digit 2) '(endfinally) 'k '(leave.s done) 'b
              '(pop) (digit 1) '(ldc.i4.1) '(endfilter) 'c '(pop) (digit 3) '(leave.s done) 'd)
       (list (list +eh-finally+ 'i 'j 'j 'k) (list +eh-filter+ 'a 'b 'c 'd 'b)))

;; a filter that says no, and one that throws: the next clause is asked
(order "filter-no" 12
       (lines 'a '(newobj ex) '(throw) 'b '(pop) (digit 1) '(ldc.i4.0) '(endfilter) 'c '(pop) (digit 9) '(leave.s done) 'd
              '(pop) (digit 2) '(leave.s done) 'e)
       (list (list +eh-filter+ 'a 'b 'c 'd 'b) (catcher 'ex 'a 'b 'd 'e)))
(order "filter-throws" 12
       (lines 'a '(newobj ex) '(throw) 'b '(pop) (digit 1) '(newobj ex2) '(throw) 'c '(pop) (digit 9) '(leave.s done) 'd
              '(isinst ex2) '(brtrue.s done) (digit 2) '(leave.s done) 'e)
       (list (list +eh-filter+ 'a 'b 'c 'd 'b) (catcher 'ex 'a 'b 'd 'e)))

;; through a caller, whose callee has a finally and a fault handler
(a-method 'thrower (lines 'a 'f '(newobj ex2) '(throw) 'g (digit 1) '(endfinally) 'b (digit 2) '(endfinally) 'c '(ret))
          :eh (list (list +eh-fault+ 'f 'g 'g 'b) (list +eh-finally+ 'a 'b 'b 'c)))
(order "caller" 123
       (lines 'a '(call thrower) '(leave.s done) 'b '(pop) (digit 3) '(leave.s done) 'c)
       (list (catcher 'ex2 'a 'b 'b 'c)))

(order "rethrow" 12
       (lines 'a 'i '(newobj ex2) '(throw) 'j '(pop) (digit 1) '(rethrow) 'b '(pop) (digit 2) '(leave.s done) 'c)
       (list (catcher 'ex 'i 'j 'j 'b) (catcher 'ex2 'a 'b 'b 'c)))

;; leave runs the finally handlers that it goes out of, and no fault handler
(order "leave" 12
       (lines 'a 'i '(leave done) 'j (digit 1) '(endfinally) 'k 'b (digit 2) '(endfinally) 'c)
       (list (list +eh-finally+ 'i 'j 'j 'k) (list +eh-finally+ 'a 'b 'b 'c)))
(order "leave-no-fault" 0
       (lines 'a '(leave done) 'b (digit 1) '(endfinally) 'c)
       (list (list +eh-fault+ 'a 'b 'b 'c)))

;; an exception out of a finally handler takes the place of the one that it ran for
(order "finally-throws" 5
       (lines 'a 'i '(newobj ex) '(throw) 'j '(newobj ex2) '(throw) 'k 'b '(pop) (digit 5) '(leave.s done) 'c
              '(pop) (digit 6) '(leave.s done) 'd)
       (list (list +eh-finally+ 'i 'j 'j 'k) (catcher 'ex2 'a 'b 'b 'c) (catcher 'ex 'a 'b 'c 'd)))

;; nobody handles it: the default of CIL-UNHANDLED halts, and no handler has run
(with-isa (cil) (set-mem 32 #x7F00 0))
(multiple-value-bind (got cpu) (call-it 'thrower)
  (chk "uncaught" (list got (cil-halt cpu) (with-isa (cil) (mem 32 #x7F00))) (list (list :exc +exc-refused+) +halt-uncaught+ 0)))

;; a trap becomes an exception where the library has an object for it
(chk "trap-stays" (run-code '((ldnull) (ldind.i4) (ret)) :result 'i4t) (list :exc +exc-null-ref+))
(defun cil-throw-kind (cpu kind)
  (declare (type cil cpu) (type (unsigned-byte 8) kind))
  (if (= kind +exc-null-ref+) (cil-alloc-object cpu (token 'ex2) 16 0) 0))
(order "trap-caught" 4
       (lines 'a '(ldnull) '(ldind.i4) '(pop) '(leave.s done) 'b '(pop) (digit 4) '(leave.s done) 'c)
       (list (catcher 'ex 'a 'b 'b 'c)))

(chk-done "cil_eh")
