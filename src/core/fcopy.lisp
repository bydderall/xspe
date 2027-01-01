;;;; fcopy.lisp - a number moved into another format, as the loads and stores of singles do that registers hold as doubles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine whose registers hold a single in the format of a double says of its loads and stores what they do with every
;;;; bit: they compute nothing, round nothing and set no flag. So a NaN keeps its payload and stays signalling, and a
;;;; number under the narrower format's least normal one is shifted into place. Both are rare, and both make the
;;;; description dear on a host, whose own conversion quiets the one and whose bits need a count of zeros for the other:
;;;;  - wider, (if (fnan-p FROM A) BITS (fcvt TO FROM MODE A)): every number of the narrower format is one of the wider, so
;;;;    the host's conversion is the value, whatever it rounds to, of all but a NaN;
;;;;  - narrower, (if (or EXPONENT-ABOVE-E ZERO) BITS REST): the exponent's upper bit and what is below it, moved, are the
;;;;    value of all but a number that is not zero and whose exponent is E or less.
;;;; FP-COPY-ITEMS gives an instruction's cases so, with one (:trap) write, the tests of all its numbers or'ed (a paired
;;;; load has two). Each test is one comparison of the bits without the sign, which doubling puts away:
;;;;  - a NaN's are above an infinity's:         2 A mod 2^W > 2 INF;
;;;;  - a rare number's are 1 to 2^F (E+1) - 1:  (2 A mod 2^W) - 1 mod 2^W < 2^(F+1) (E+1) - 1, where a zero wraps to the top.
;;;; Nothing here names a machine or an instruction, and nothing is trusted: the pair is a candidate that the prover checks.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fp-copy-items fp-copy-plans))

  (defun fp-above-or-zero (test)
    "TEST, that a number's biased exponent is above E or the number a zero, (or (> (bit-field A F K) E) ZERO) or the IF that
     an OR becomes -> (values a width fraction-bits e); nil for another test"
    (let* ((above (and (consp test) (second test)))
           (zero (and (consp test)
                      (case (car test)
                        (or (and (= (length test) 3) (third test)))
                        (if (and (or (member (third test) '(t 1)) (equal (third test) above)) (fourth test)))))))
      (when (and (consp above) (eq (car above) '>) (integerp (third above)) (consp (second above)) (eq (car (second above)) 'bit-field))
        (destructuring-bind (a place bits) (cdr (second above))
          (dolist (fmt '(:f64 :f32))
            (multiple-value-bind (w mag inf) (ieee-float-bits fmt)
              (when (and (integerp place) (integerp bits) (= (ash (1- (ash 1 bits)) place) inf)
                         (member zero (list (list 'fzero-p fmt a) (list '= (list 'logand a mag) 0) (list '= (list 'wrap (1- w) a) 0))
                                 :test #'equal))
                (return (values a w place (third above))))))))))

  (defun fp-copy-split (x value-fn)
    "X, a number in another format: -> (values form test), FORM its value where TEST is 0 and TEST 1 for the rare ones;
     nil for another form, or where the host has no such conversion (VALUE-FN: its value of (fcvt TO FROM MODE A))"
    (when (and (consp x) (eq (car x) 'if) (= (length x) 4))
      (destructuring-bind (test then else) (cdr x)
        (if (and (consp test) (eq (car test) 'fnan-p))
            (when (and (consp else) (eq (car else) 'fcvt) (eq (third else) (second test)) (equal (fifth else) (third test)))
              (multiple-value-bind (w mag inf) (ieee-float-bits (second test))
                (declare (ignore mag))
                (let ((y (and (< w (ieee-float-bits (second else))) (values (funcall value-fn else)))))
                  (and y (values y `(b2i (< ,(* 2 inf) (wrap ,w (ash ,(third test) 1)))))))))
            (multiple-value-bind (a w fraction e) (fp-above-or-zero test)
              (when a
                (values then `(b2i (< (wrap ,w (- (wrap ,w (ash ,a 1)) 1)) ,(1- (ash (1+ e) (1+ fraction))))))))))))

  (defun fp-copy-items (items value-fn simp-fn)
    "those of ITEMS, an instruction's cases ((assume writes . more) ...), that move a number into another format
     (FP-COPY-SPLIT), each with the (:trap) write that is not 0 where one of its numbers is a rare one; a case that
     has such a write already stays out"
    (loop for (assume writes . more) in items
          for tests = nil
          for seen = (make-hash-table :test 'eq)
          for new = (labels ((walk (x)
                               (cond ((atom x) x)
                                     ((gethash x seen))
                                     (t (setf (gethash x seen)
                                              (multiple-value-bind (y test) (fp-copy-split x value-fn)
                                                (cond (test (pushnew test tests :test #'equal) y)
                                                      (t (let ((ks (mapcar #'walk (cdr x)))) (if (every #'eq ks (cdr x)) x (cons (car x) ks)))))))))))
                      (loop for (place . v) in writes collect (cons place (let ((y (walk v))) (if (eq y v) v (funcall simp-fn y))))))
          when (and tests (not (assoc '(:trap) writes :test #'equal)))
            collect (list* assume (append new (list (cons '(:trap) (funcall simp-fn (if (rest tests) (cons 'logior tests) (first tests))))))
                           more)))

  (defun fp-copy-plans (search-fn items value-fn simp-fn exact)
    "EXACT, the plans of ITEMS' every case, with SEARCH-FN's of FP-COPY-ITEMS before them where those are the cheaper"
    (let ((cases (fp-copy-items items value-fn simp-fn)))
      (append (and cases (fp-cheaper-variants (funcall search-fn cases) exact)) exact))))
