;;; Numbers moved into another format (core/fcopy.lisp). What the rule says is checked three ways here:
;;;  - its tests of the bits against the formats' own predicates, every exponent of each pair of formats;
;;;  - the value it takes for the conversions of the guests whose registers hold a single in the format of a double, on
;;;    every exponent: the guest's own wherever the test is 0;
;;;  - over every guest here: which instructions move a number so. A guest that is described so and has none fails.
(in-package :isel)

(defvar *bad* 0)
(defmacro check (what ok) `(unless ,ok (incf *bad*) (format t "FAIL ~A~%" ,what)))
(defun fn (form) (eval `(lambda (x) (declare (ignorable x)) ,form)))
(defun samples (fmt)
  "every exponent of FMT with fractions of no bit, the lowest, the highest, all and a pattern, both signs"
  (multiple-value-bind (w mag inf frac quiet sign) (core::ieee-float-bits fmt)
    (declare (ignore w mag))
    (let ((step (logand inf (- inf))) (out nil))
      (loop for e from 0 to inf by step
            do (dolist (f (list 0 1 quiet frac (floor frac 3)))
                 (push (logior e f) out) (push (logior sign e f) out)))
      out)))

(defun same (what fmt form other)
  "FORM and OTHER, forms of X, on SAMPLES of FMT"
  (let ((a (fn form)) (b (fn other)) (n 0) (bad 0) (ones 0))
    (dolist (x (samples fmt)) (incf n) (let ((v (funcall a x))) (when (eql v 1) (incf ones)) (unless (eql v (funcall b x)) (incf bad))))
    (check what (= bad 0))
    (format t "~A: ~D numbers, ~D differ~@[, ~D leave~]~%" what n bad (and (eq (car form) 'b2i) ones))))

(format t "the tests~%")
(dolist (p '((:f32 :f16) (:f64 :f32) (:f64 :f16)))
  (destructuring-bind (wide narrow) p
    (let ((test (nth-value 1 (core::fp-copy-split `(if (fnan-p ,narrow x) 0 (fcvt ,wide ,narrow :rne x)) #'identity))))
      (same (format nil "~A to ~A, a NaN" narrow wide) narrow test `(b2i (fnan-p ,narrow x))))
    (check (format nil "~A to ~A is no widening" wide narrow)
           (null (core::fp-copy-split `(if (fnan-p ,wide x) 0 (fcvt ,narrow ,wide :rne x)) #'identity)))))
(loop for (fmt place bits e) in '((:f64 52 11 896) (:f32 23 8 112))
      do (same (format nil "~A, an exponent of 1 to ~D or a fraction under it" fmt e) fmt
               (nth-value 1 (core::fp-copy-split `(if (or (> (bit-field x ,place ,bits) ,e) (fzero-p ,fmt x)) 0 1) #'identity))
               `(b2i (and (<= (bit-field x ,place ,bits) ,e) (not (fzero-p ,fmt x))))))

;; a case gets one (:trap) write; one that has its own stays out
(flet ((traps (&rest more)
         (mapcar (lambda (case) (count '(:trap) (second case) :key #'car :test #'equal))
                 (core:fp-copy-items `((nil (((:reg 0) . (if (fnan-p :f32 x) 0 (fcvt :f64 :f32 :rne x))) ,@more))) #'identity #'identity))))
  (check "a case gets one trap" (equal (traps) '(1)))
  (check "a case with a trap of its own stays out" (null (traps '((:trap) . (b2i (= x 0)))))))

(format t "the guests' own conversions~%")
(defun moved (what fmt form)
  "FORM of X, a guest's: its value by the rule where the rule's test is 0"
  (let ((whole (let ((core::*isa-context* 'isa.ppc::ppu)) (cdr (assoc 'result (symexec (list `(setq result ,(canon form)))))))))
    (multiple-value-bind (value test) (core::fp-copy-split whole #'identity)
      (check (format nil "~A: the rule takes it" what) test)
      (when test
        (same what fmt `(if (= ,test 1) 0 ,value) `(if (= ,test 1) 0 ,form))
        (same (format nil "~A, the rare ones" what) fmt `(b2i (= ,test 1)) test)))))
(moved "single to double" :f32 '(isa.ppc::single->double x))
(moved "double to single" :f64 '(isa.ppc::double->single-store x))
;; a model with paired singles stores them so
(defvar *pairs-p* (macro-function 'isa.ppc::single-ftz))
(when *pairs-p* (moved "double to single, tiny ones flushed" :f64 '(isa.ppc::single-ftz x)))

(format t "the guests~%")
;; LEAST: how many instructions of its are described so. The search has no plan where a path written by hand does the
;; access (the Gekko family's, src/rec/ppc.lisp, which takes the conversions of this rule too)
(loop with host = (isel-host :x86)
      for (isa . least) in `((isa.ppc::ppu . ,(if *pairs-p* 16 8)) (isa.alpha::ev67 . 0))
      do (let ((front (guest-front isa host)) (insns (isa-insn-list isa)) (described nil) (searched nil))
           (labels ((moves-p (items) (core:fp-copy-items items #'host-exact-fmt-inst #'simp))
                    (names (l) (sort (mapcar #'insn-name l) #'string< :key #'symbol-name))
                    (said-p (x)
                      ;; has the body X such a value in it, were it an argument of a bus's function?
                      (and (consp x)
                           (or (and (member (car x) '(let let* if))
                                    (moves-p `((nil ((value . ,(cdr (assoc 'result (symexec (list `(setq result ,x)))))))))))
                               (some #'said-p x)))))
             (with-isel-host (host)
               (let ((*static-p* #'static-p) (*pure-fns* (guest-readers isa)) (*uwidth-leaf* (guest-uwidth-leaf-for isa)))
                 (dolist (i insns)
                   (let ((*field-widths* (guest-field-widths isa i)))
                     (when (said-p (insn-canon i)) (push i described))
                     (when (moves-p (with-simp-memo (funcall front i))) (push i searched))))))
             (check (format nil "~A has ~D" isa least) (>= (length described) least))
             (check (format nil "~A: the search has one that is not described so" isa) (subsetp searched described))
             (format t "~A: ~D of ~D instructions are described so:~{ ~(~A~)~}~%" isa (length described) (length insns) (names described))
             (format t "~A: the search leaves the rare ones of~:[ none~;~:*~{ ~(~A~)~}~]~%" isa (names searched)))))
(format t "isel_fcopy: ~:[PASS~;FAIL, ~:*~D~]~%" (if (= *bad* 0) nil *bad*))
