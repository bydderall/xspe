;;;; fsticky.lisp - what an operation's result alone says of its flags (src/core/fsticky.lisp), on the numbers at the ends
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A plan keeps the flags' register as it is where no test of FP-STICKY-TESTS holds: an operation that raised more
;;;; than inexact without one is a flag lost. So each operation runs in every mode on zeros, the ends of each
;;;; format and of each range of integers, infinities and NaNs, beside the flags that it raises (FFLAGS). A conversion to
;;;; an integer past the host's range is asked with what each kind of host gives there. FFLAGS-RESULT-FACTS is what a
;;;; proof takes as true: asked the same way, with the value of the operation itself.

(in-package :core)

(defun fs-hosts (w)
  "(host, its integer of W bits for a NaN, and for a number past its range, nil: the nearer end) each"
  (let ((least (ash 1 (1- w))) (most (1- (ash 1 (1- w)))))
    `(("A64" 0 nil) ("RV64" ,most nil) ("PowerPC" ,(if (= w 64) least 0) nil) ("x86-64" ,least ,least))))

(defun fs-numbers (fmt)
  "the numbers of FMT at its ends and at those of the integers, either sign"
  (multiple-value-bind (w mag inf frac) (ieee-float-bits fmt)
    (let ((ints (eval `(mapcar (lambda (i) (int-to-f ,fmt :rtz i))
                               ',(loop for k in '(0 1 15 16 31 32 52 53 62 63 64) append (list (1- (ash 1 k)) (ash 1 k) (+ (ash 1 k) (ash 1 (max 0 (- k 10))))))))))
      (loop for x in (remove-duplicates
                      (append ints (loop for i in ints when (> i 0) collect (1- i))
                              (list 1 frac (1+ frac) (+ frac 2) (ash frac -1) (1- inf) inf (1+ inf) mag)))
            append (list x (logior x (ash 1 (1- w))))))))

(defun fs-lost (op vars samples tests)
  "(samples leaving lost): of SAMPLES, each the values of VARS, those where one of TESTS (test . mask) holds, and those
   where none does though OP raised a flag of MASK"
  (let ((asked 0) (leaving 0) (lost 0)
        (fns (loop for tiny in '(:before :after)
                   collect (eval `(function (lambda ,vars
                                              (declare (ignorable ,@vars))
                                              (let ((flags (fflags ,@op :tiny ,tiny)))
                                                (list (or ,@(mapcar #'car tests))
                                                      (or ,@(loop for (test . mask) in tests collect `(and (not ,test) (/= (logand flags ,mask) 0))))))))))))
    (dolist (s samples (list asked leaving lost))
      (dolist (fn fns)
        (destructuring-bind (leaves raised) (apply fn s)
          (incf asked) (when leaves (incf leaving)) (when raised (incf lost)))))))

(defun fs-line (what rows)
  (format t "~A: ~:{~D asked, ~D leave, ~D flags lost~}~%" what (list (apply #'mapcar #'+ rows))))

(defun fs-tests (op r zero &optional (w 64))
  "what a plan tests of OP and its host's value R, as FS-LOST's: any of them, for all flags but inexact"
  (let ((tests (fp-sticky-tests op r zero r nil w))) (list (cons (if tests `(or ,@tests) nil) 15))))

(defparameter *fs-modes* '(:rne :rtz :rup :rdn :rna))

(dolist (fmt '(:f16 :f32 :f64))
  (let ((xs (fs-numbers fmt)))
    ;; to an integer
    (loop for (name lo hi) in `(("32 bits with a sign" ,(- (ash 1 31)) ,(1- (ash 1 31))) ("32 bits" 0 ,(1- (ash 1 32)))
                                ("64 bits with a sign" ,(- (ash 1 63)) ,(1- (ash 1 63))) ("64 bits" 0 ,(1- (ash 1 64))))
          do (loop for w in (if (and (not (eq fmt :f64)) (< hi (ash 1 32))) '(64 32) '(64)) ; 32: a vector's lanes
                   do (loop for (host nan past) in (fs-hosts w)
                            do (fs-line (format nil "~(~A~) to ~A on ~A~@[, in lanes~]" fmt name host (= w 32))
                                        (loop for rm in *fs-modes*
                                              collect (let* ((op `(fcvt-to-int ,fmt ,rm x ,lo ,hi)) (wide (fp-wide-conversion op w)))
                                                        (fs-lost op '(x) (mapcar #'list xs)
                                                                 (fs-tests op `(cond ((fnan-p ,fmt x) ,nan)
                                                                                            ,@(and past `(((/= (logand (fflags ,@wide) 1) 0) ,past)))
                                                                                            (t (wrap ,w ,wide)))
                                                                                  nil w)))))))
             (fs-line (format nil "~(~A~) to ~A, the prover's facts" fmt name)
                      (loop for rm in *fs-modes*
                            collect (let ((op `(fcvt-to-int ,fmt ,rm x ,lo ,hi)))
                                      (fs-lost op '(x) (mapcar #'list xs) (fflags-result-facts op))))))
    ;; of an integer
    (fs-line (format nil "an integer to ~(~A~)" fmt)
             (loop for rm in *fs-modes*
                   append (let ((op `(int-to-f ,fmt ,rm x))
                                (ints (loop for i in `(0 1 65503 65504 65505 65519 65520 65535 65536 ,(1- (ash 1 31)) ,(1- (ash 1 32)) ,(1- (ash 1 63)) ,(ash 1 63) ,(1- (ash 1 64)))
                                            append (list (list i) (list (- i))))))
                            (list (fs-lost op '(x) ints (fs-tests op op nil)) (fs-lost op '(x) ints (fflags-result-facts op))))))
    ;; the operations of one and of two numbers, and of three beside some of them
    (let* ((few (loop for x in xs for k from 0 when (= (mod k 3) 0) collect x))
           (two (loop for a in xs append (loop for b in few collect (list a b))))
           (three (loop for a in few append (loop for b in few append (loop for c in few by #'cdddr collect (list a b c))))))
      (loop for (name args samples) in `((fsqrt (a) ,(mapcar #'list xs)) (fadd (a b) ,two) (fsub (a b) ,two) (fmul (a b) ,two)
                                         (fdiv (a b) ,two) (ffma (a b c) ,three))
            do (fs-line (format nil "~(~A ~A~)" name fmt)
                        (loop for rm in '(:rne :rup)
                              append (let ((op `(,name ,fmt ,rm ,@args)))
                                       (loop for zero in '(nil t) collect (fs-lost op args samples (fs-tests op op zero))))))))
    (dolist (to (remove fmt '(:f16 :f32 :f64)))
      (fs-line (format nil "~(~A to ~A~)" fmt to)
               (loop for rm in *fs-modes*
                     collect (let ((op `(fcvt ,to ,fmt ,rm x))) (fs-lost op '(x) (mapcar #'list xs) (fs-tests op op t))))))))

;; which values keep every bit that a register of 32 and of 64 bits has set
(let ((*print-pretty* nil) (place '(:slot flags)))
  (dolist (x `(,place (logior a ,place) (wrap 64 (logior ,place a)) (wrap 32 ,place) (wrap 32 (logior ,place a)) (if c ,place (logior ,place 1))
               (let ((x (wrap 64 ,place)) (y 1)) (logior (wrap 32 x) (wrap 32 y))) (let ((x 1)) (let ((x ,place) (y x)) (logior y 2)))
               (let* ((x ,place) (y (logior x 1))) y)
               (if c ,place (wrap 32 ,place)) (if c ,place 0) (logand ,place 31) (wrap 31 ,place) (:slot another) x 0))
    (format t "~(~S~) keeps what is set: ~:[no~;yes~] in 32 bits, ~:[no~;yes~] in 64~%" x (sets-bits-only-p x place 32) (sets-bits-only-p x place 64))))
