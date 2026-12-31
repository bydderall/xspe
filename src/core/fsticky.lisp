;;;; fsticky.lisp - an instruction that keeps sticky float flags, where its result is ordinary and adds none.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine whose exceptions only gather flags (its DEFFLOAT-MODE has a sticky inexact bit and no enables, :traps
;;;; nil) asks of nearly every operation the same thing: the result, and an inexact flag that is set already. All five
;;;; flags are made for each all the same, by the operation once more between two writes of the host's control
;;;; register. What the result alone says of them:
;;;;  - invalid gives a NaN, a division by zero an infinity (IEEE 754-2019 7.2, 7.3);
;;;;  - an overflow gives an infinity or, in a directed mode, the greatest finite number (7.4);
;;;;  - an underflow, tininess found before or after rounding, gives no more than the least normal number (7.5), and a
;;;;    sum none at all: a tiny one is exact.
;;;; So where the result is under the infinities, over the least normal number unless it is a sum, and the inexact bit is
;;;; set, the instruction is its operation and leaves the flags' register as it is. FP-STICKY-WRITES gives those writes
;;;; with the (:trap) write that is 0 there, a vector's with one vector of its lanes' tests; elsewhere the plan of every
;;;; case runs, in the block's cold end. Three things more than the result can be asked there:
;;;;  - a NaN operand whose flag is the instruction's own rule: it is in the result too, except where that is an integer or
;;;;    a comparison, and is tested by itself there;
;;;;  - an exact zero (a factor, a dividend, a converted number) is under the least normal number and raises nothing: the
;;;;    writes with ZERO true keep it, a plan between the ordinary one and that of every case;
;;;;  - a format that the host has no conversion for (half precision without its extension) always leaves.
;;;; Of the six operations (FFLAGS-RESULT-PAIRS) the prover takes what is said above as FFLAGS-RESULT-FACTS, sampled on the
;;;; primitives. A conversion's needs no such fact: its flags are proved bit by bit.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fp-sticky-writes sets-bits-only-p sticky-flags-mask fflags-result-facts *fflags-result-case* fflags-result-pairs))

  (defparameter *fflags-result-case* "what an operation's result says of its flags"
    "FFLAGS-RESULT-FACTS' name where a proof cites it")

  (defun fp-magnitude (r fmt whole)
    "the magnitude of R, a value of FMT (:f16, :f32 or :f64), or not WHOLE its upper word, and how many bits lie below it"
    (multiple-value-bind (w mag) (ieee-float-bits fmt)
      (let ((below (if (> w 32) 32 0)))
        (if whole (values `(logand ,r ,mag) 0) (values `(bit-field ,r ,below ,(- w below 1)) below)))))

  (defun fp-operation (op)
    "-> (values name format mode args) of the operation OP, (name format mode . args), of a conversion between formats
     that of its result; nil for another form"
    (let ((op (if (eq (car op) 'fcvt) (list* 'fcvt (second op) (cdddr op)) op)))
      (and (member (second op) '(:f16 :f32 :f64)) (keywordp (third op)) (values (first op) (second op) (third op) (cdddr op)))))

  (defun fp-result-tests (op r &optional zero whole (w 64))
    "((test . mask) ...) of the operation OP and R, its value or of a conversion to an integer FP-WIDE-CONVERSION's in W bits:
     where TEST is false OP raised none of the flags MASK, all but inexact in all (the header). A test nil is false.
     ZERO: with that no factor is zero beside the least normal number (FP-ZERO-TESTS). WHOLE: FP-MAGNITUDE's. nil for
     another operation"
    (multiple-value-bind (name fmt rm args) (fp-operation op)
      (when (and (eq name 'int-to-f) (not (eq fmt :f16))) ; only the numbers of 16 bits end before the integers do
        (return-from fp-result-tests (list (cons nil 15))))
      (case name
        ((nil) nil)
        (fcvt-to-int
         ;; a range that R has too, its least and its greatest number left out: what a host gives for one past R's range,
         ;; the one or the other. No number of a format here is that greatest one. A vector's lanes compare with a sign:
         ;; one more than R, that the greatest is the least, under one more than the range's first
         (let* ((half (ash 1 (1- w))) (lo (max (second args) (- 1 half))) (hi (min (third args) (- half 2))))
           (list (cons (if (and (< w 64) (= hi (- half 2)))
                           `(< (sext ,w (wrap ,w (+ ,r 1))) ,(1+ lo))
                           `(< ,(- hi lo) (wrap ,w (- ,r ,lo))))
                       15))))
        ((fadd fsub fmul fdiv fsqrt ffma fcvt int-to-f)
         (multiple-value-bind (m below) (fp-magnitude r fmt whole)
           (multiple-value-bind (w mag inf frac) (ieee-float-bits fmt)
             (declare (ignore w mag))
             (let ((tiny (and (fp-underflows-p op) `(<= ,m ,(ash (1+ frac) (- below))))) (factors (and zero (fp-zero-tests op whole))))
               (list (cons `(<= ,(- (ash inf (- below)) (if (member rm '(:rne :rna)) 0 1)) ,m)
                           (logior +fflag-invalid+ +fflag-divzero+ +fflag-overflow+))
                     (cons (if (and tiny factors) `(and ,tiny ,@factors) tiny) +fflag-underflow+))))))
        (t nil))))

  (defun fp-underflows-p (op)
    "may the operation OP have a result that is tiny and inexact?"
    (case (car op) ((fmul fdiv ffma) t) (fcvt (< (nth-value 0 (ieee-float-bits (second op))) (nth-value 0 (ieee-float-bits (third op)))))
      (t nil)))

  (defun fp-zero-tests (op &optional whole)
    "tests of the operation OP's operands, all true where its result is none of an exact zero's: a factor, a dividend or
     a converted number that is zero leaves nothing to round. WHOLE: spelled as FP-MAGNITUDE's"
    (multiple-value-bind (name fmt rm args) (fp-operation op)
      (declare (ignore rm))
      (multiple-value-bind (w mag) (ieee-float-bits (if (eq name 'fcvt) (third op) fmt))
        (loop for x in (case name ((fmul ffma) (subseq args 0 2)) ((fdiv fcvt) (subseq args 0 1)) (t nil))
              collect `(/= ,(if whole `(logand ,x ,mag) `(bit-field ,x 0 ,(1- w))) 0)))))

  (defun fp-wide-conversion (op &optional (w 64))
    "the conversion OP to an integer in W bits with a sign, whose range has OP's own where that has no more bits: 64, or
     a vector's lane"
    `(,@(subseq op 0 4) ,(- (ash 1 (1- w))) ,(1- (ash 1 (1- w)))))

  (defun fp-sticky-value (op value-fn &optional (w 64))
    "the host's value of OP that FP-RESULT-TESTS reads: VALUE-FN's, a conversion's in FP-WIDE-CONVERSION's range in W bits,
     or its operand's rounded first and then cut (FCVT-AS-RTZ); nil where it has none. Of an integer's conversion nothing
     is read where it cannot overflow (FP-RESULT-TESTS)"
    (cond ((equal (fp-result-tests op 'r) '((nil . 15))) op)
          ((eq (car op) 'fcvt-to-int)
           (let ((wide (fp-wide-conversion op w)))
             (or (funcall value-fn wide)
                 (loop for (name fmt rm rounded . range) in (fcvt-as-rtz wide)
                       thereis (funcall value-fn `(,name ,fmt ,rm ,(or (funcall value-fn rounded) rounded) ,@range))))))
          (t (funcall value-fn op))))

  (defun fp-sticky-tests (op r zero &optional (place r) whole (w 64))
    "the tests that OP, whose value on the host is R, may have raised another flag than inexact (ZERO, WHOLE, W:
     FP-RESULT-TESTS'), which read R at PLACE; a NaN's own where R is an integer in the range there"
    (flet ((tests (r) (loop for (test) in (fp-result-tests op r zero whole w) when test collect test)))
      (let ((tests (tests place)))
        (if (and tests (eq (car op) 'fcvt-to-int)
                 (not (eq (eval (subst (nth-value 6 (ieee-float-bits (second op))) (fourth op) (first (tests r)) :test #'equal)) t)))
            (cons `(fnan-p ,(second op) ,(fourth op)) tests)
            tests))))

  (defun fp-nan-tests (x)
    "the tests of one operand each that X, a test, is the OR of; nil where X is another"
    (cond ((atom x) nil)
          ((member (car x) '(fnan-p fsnan-p)) (list x))
          ((or (eq (car x) 'or) (and (eq (car x) 'if) (equal (second x) (third x))))
           (let ((each (mapcar #'fp-nan-tests (if (eq (car x) 'or) (cdr x) (cddr x)))))
             (and (notany #'null each) (remove-duplicates (apply #'append each) :test #'equal))))
          (t nil)))

  (defun fp-sticky-leaves (x place bit value-fn &optional zero)
    "why X, the value of the flags' register at PLACE behind an instruction, may have a new flag other than inexact (BIT) ->
     (values word inexact operands): WORD 0 or 1, 0 where it never does; INEXACT whether it may be inexact; OPERANDS those
     that a NaN of leaves WORD 1. nil for another X. VALUE-FN (operation) -> the host's value of it; ZERO as
     FP-RESULT-TESTS'"
    (flet ((all-of (each)
             ;; ((word inexact operands) ...) of parts that all count
             (and each (notany (lambda (e) (null (first e))) each)
                  (values (fp-or-tests (mapcar #'first each)) (some #'second each) (apply #'append (mapcar #'third each)))))
           (each (xs) (mapcar (lambda (y) (multiple-value-list (fp-sticky-leaves y place bit value-fn zero))) xs)))
      (cond
        ((equal x place) 0)
        ((integerp x) (and (member x (list 0 (ash 1 bit))) (values 0 (/= x 0))))
        ((atom x) nil)
        (t
         (case (car x)
           (if (let ((nans (fp-nan-tests (second x))))
                 (if nans
                     ;; the other arm, and a NaN of an operand that its result does not show
                     (multiple-value-bind (word inexact operands) (fp-sticky-leaves (fourth x) place bit value-fn zero)
                       (let ((own (remove-if (lambda (test) (member (third test) operands :test #'equal)) nans)))
                         (and word (values (fp-or-tests (cons word (mapcar (lambda (test) `(b2i ,test)) own))) inexact
                                           (append (mapcar #'third own) operands)))))
                     (let* ((two (each (cddr x))) (a (first (first two))) (b (first (second two))))
                       (and a b (values (if (equal a b) a `(if ,(second x) ,a ,b)) (or (second (first two)) (second (second two)))
                                        (intersection (third (first two)) (third (second two)) :test #'equal)))))))
           (logior (all-of (each (cdr x))))
           (fflags (let* ((op (loop for a in (cdr x) until (eq a :tiny) collect a)) (r (if (fp-lost-p op value-fn) op (fp-sticky-value op value-fn))))
                     (and r (fp-result-tests op r)
                          (values (fp-or-tests (mapcar (lambda (test) `(b2i ,test)) (fp-sticky-tests op r zero))) t
                                  (nth-value 3 (fp-operation op))))))
           (t nil))))))

  (defun fp-or-tests (words)
    "the OR of WORDS, each 0 or 1"
    (let ((some (remove-duplicates (remove 0 words) :test #'equal)))
      (cond ((null some) 0) ((cdr some) (cons 'logior some)) (t (first some)))))

  (defun fp-lost-p (x value-fn)
    "is X a conversion between formats that the host has no tile for?"
    (and (consp x) (eq (car x) 'fcvt) (= (length x) 5) (null (funcall value-fn x))))

  (defun fp-lost-cases (x value-fn)
    "1 where X, a value, has such a conversion, by its tests, else 0: that case leaves whatever its result is"
    (cond ((or (atom x) (eq (car x) 'quote)) 0)
          ((fp-lost-p x value-fn) 1)
          ((eq (car x) 'if)
           (let ((a (fp-lost-cases (third x) value-fn)) (b (fp-lost-cases (fourth x) value-fn)))
             (if (equal a b) a `(if ,(second x) ,a ,b))))
          (t (if (some (lambda (y) (eql (fp-lost-cases y value-fn) 1)) (cdr x)) 1 0))))

  (defun fp-host-conversions (x value-fn &optional (w 64))
    "X with each conversion to an integer as FP-STICKY-VALUE's in W bits, its lower bits by a mask: a wrap would go into its
     arms; with 0 for one that is lost (FP-LOST-CASES)"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((fp-lost-p x value-fn) 0)
          ((and (eq (car x) 'wrap) (<= (second x) (min w 63)) (consp (third x)) (eq (car (third x)) 'fcvt-to-int) (fp-sticky-value (third x) value-fn w))
           (let ((v (fp-sticky-value (third x) value-fn w))) (if (< (second x) w) `(logand ,v ,(1- (ash 1 (second x)))) v)))
          ((and (eq (car x) 'fcvt-to-int) (= (length x) 6)) (or (fp-sticky-value x value-fn w) x))
          (t (mapcar (lambda (y) (fp-host-conversions y value-fn w)) x))))

  (defun fp-lane-flags (flags place value)
    "where VALUE, (vmap W (lambda (L) OP) lanes) or its low 64 bits, has one operation OP a lane and FLAGS, the flags'
     register at PLACE behind it, those of each lane's: -> (W L OP low), LOW true for the low 64 bits; else nil. OP may be
     a conversion to an integer cut to W bits, or from one"
    (let* ((low (and (consp value) (eq (car value) 'wrap) (eql (second value) 64))) (map (if low (third value) value)))
      (when (and (consp map) (eq (car map) 'vmap) (= (length map) 4) (consp (third map)) (= (length (second (third map))) 1))
        (destructuring-bind (w ((l) op) lanes) (list (second map) (cdr (third map)) (fourth map))
          (declare (ignore lanes))
          (when (and (consp op) (eq (car op) 'wrap) (eql (second op) w) (consp (third op)) (eq (car (third op)) 'fcvt-to-int))
            (setq op (third op)))
          (labels ((lane-p (x)
                     ;; an operand of the map's own lane, its sign changed or not, an integer's with its sign, or a range's end
                     (cond ((atom x) (integerp x)) ((eq (car x) 'lane-le) (and (eql (second x) w) (eq (fourth x) l)))
                           ((eq (car x) 'sext) (and (eql (second x) w) (lane-p (third x))))
                           (t (and (eq (car x) 'logxor) (lane-p (second x)) (integerp (third x))))))
                   (at (x j)
                     (cond ((eq x l) j)
                           ((or (atom x) (eq (car x) 'quote)) x)
                           ((and (eq (car x) 'lane-le) (eq (fourth x) l))
                            `(wrap ,(second x) ,(if (= j 0) (third x) `(ash ,(third x) ,(- (* j (second x)))))))
                           (t (mapcar (lambda (y) (at y j)) x))))
                   (top (x)
                     ;; the highest lane of 128 bits stands with its cut or without it
                     (cond ((or (atom x) (eq (car x) 'quote)) x)
                           ((and (eq (car x) 'wrap) (consp (third x)) (eq (car (third x)) 'ash)
                                 (eql (second x) w) (eql (third (third x)) (- w 128)))
                            (top (third x)))
                           (t (mapcar #'top x)))))
            (and (consp op) (eql w (nth-value 0 (ieee-float-bits (second op))))
                 (every #'lane-p (nth-value 3 (fp-operation op))) (fp-result-tests op 'r)
                 (consp flags) (eq (car flags) 'logior)
                 (equal (loop for x in (remove place (cdr flags) :test #'equal)
                              collect (and (consp x) (eq (car x) 'fflags)
                                           (top (loop for a in (cdr x) until (eq a :tiny) collect a))))
                        (loop for j below (floor (if low 64 128) w) collect (top (at op j))))
                 (list w l op low)))))))

  (defun fp-lane-leaves (lanes value zero simp-fn value-fn)
    "the vector whose lanes are all ones where FP-STICKY-TESTS of LANES (FP-LANE-FLAGS') are true of VALUE's, else 0; the
     high half of a result of 64 bits is 0, and a test that is true of that has no say there"
    (destructuring-bind (w l op low) lanes
      (let ((vecs nil))
        (labels ((params (x)
                   ;; a register's lane as a parameter of the map
                   (cond ((or (atom x) (eq (car x) 'quote)) x)
                         ((and (eq (car x) 'lane-le) (eql (second x) w) (eq (fourth x) l))
                          (car (or (rassoc (third x) vecs :test #'equal)
                                   (first (push (cons (intern (format nil "%A~D" (length vecs)) :core) (third x)) vecs)))))
                         (t (mapcar #'params x)))))
          (let* ((tests (params (fp-sticky-tests op (fp-sticky-value op value-fn w) zero '%r t w)))
                 (test (if (cdr tests) (cons 'or tests) (first tests)))
                 (used (append (remove-if-not (lambda (v) (free-mention-p tests (list (car v)))) (reverse vecs))
                               (and low (funcall simp-fn (subst 0 '%r test)) (list (cons '%m (1- (ash 1 64))))))))
            `(vmap ,w (lambda (%r ,@(mapcar #'car used)) (if ,test ,(if (assoc '%m used) '%m (1- (ash 1 w))) 0))
                   ,value ,@(mapcar #'cdr used)))))))

  (defun fp-sticky-writes (writes isa value-fn simp-fn &optional zero)
    "-> (values WRITES seed): WRITES, an instruction's ((place . value) ...), where its result is ordinary and the sticky
     inexact bit BIT of SLOT is set (the header), on the host's operations (VALUE-FN, as FP-ORDINARY-SPELL's), with the
     (:trap) write that is 0 there where the result can be another; SEED (SLOT BIT 1 1), nil where the instruction is
     never inexact. nil where ISA's mode has enables or no sticky inexact bit, and for writes that keep no flags of an
     operation above. ZERO: where a factor may be an exact zero too, nil where that is no other case"
    (let* ((exc (float-mode-key isa :exceptions)) (slot (getf exc :slot))
           (bit (and (null (getf exc :traps)) (second (assoc :inexact (getf exc :sticky)))))
           (w (and bit (find-if (lambda (w) (and (eq (caar w) :slot) (same-name-p (second (car w)) slot))) writes)))
           (place (and w (list :slot (second (car w))))) (none '(1 . 0)))
      (flet ((leaves (zero) (fp-sticky-leaves (cdr w) place bit value-fn zero)))
        (multiple-value-bind (word inexact) (and w (leaves zero))
          (when (and word (or inexact (not (eql word 0))) (not (and zero (equal word (leaves nil)))))
            (let* ((forms (loop for (p . value) in writes unless (equal p (car w)) collect (cons p (fp-ordinary-form value bit none))))
                   (lost (mapcar (lambda (e) (fp-lost-cases (cdr e) value-fn)) forms))
                   (lanes (and (= (length forms) 1) (fp-lane-flags (fp-ordinary-form (cdr w) bit none) place (cdr (first forms)))))
                   (host (loop for (p . form) in forms
                               collect (cons p (fp-host-conversions (funcall simp-fn (fp-ordinary-spell form value-fn)) value-fn
                                                                    (if lanes (first lanes) 64))))))
              (unless (or (member 1 lost)
                          (and lanes (eq (car (third lanes)) 'fcvt-to-int)
                               (null (fp-sticky-value (third lanes) value-fn (first lanes)))))
                (setq word (cond ((and lanes (not (eql word 0))) (fp-lane-leaves lanes (cdr (first host)) zero simp-fn value-fn)) (t (fp-or-tests (cons word lost)))))
                (values (append (loop for (p) in writes collect (or (assoc p host :test #'equal) (cons p place)))
                                (and (not (eql word 0)) (list (cons '(:trap) (funcall simp-fn word)))))
                        (and inexact (list (second place) bit 1 1))))))))))

  (defun sets-bits-only-p (x place width &optional env)
    "does the value X have every bit of PLACE, WIDTH bits, that is set: PLACE's own, or an OR with it? ENV: what the names
     that X may read are bound to, ((name value . env) ...)"
    (flet ((sets (y) (sets-bits-only-p y place width env)))
      (cond ((equal x place) t)
            ((atom x) (let ((b (and x (symbolp x) (assoc x env)))) (and b (sets-bits-only-p (second b) place width (cddr b)))))
            (t (case (car x)
                 (wrap (and (>= (second x) width) (sets (third x))))
                 (logior (some #'sets (cdr x)))
                 (if (and (sets (third x)) (sets (fourth x))))
                 ((let let*)
                  (let ((inner env))
                    (loop for (name value) in (second x) do (push (list* name value (if (eq (car x) 'let*) inner env)) inner))
                    (sets-bits-only-p (first (last x)) place width inner)))
                 (t nil))))))

  (defun sticky-flags-mask (isa slot)
    "the bits of ISA's state slot SLOT that its float mode declares sticky flags: an operation that writes them ORs them
     in, an instruction of FP-STICKY-WRITES too in the cases that it leaves. 0 for another slot, and for flags of slices"
    (let ((exc (float-mode-key isa :exceptions)))
      (if (and exc (same-name-p slot (getf exc :slot)) (null (getf exc :slices)))
          (reduce #'logior (getf exc :sticky) :key (lambda (f) (ash 1 (second f))) :initial-value 0)
          0)))

  ;; ---- what the prover may take ------------------------------------------------------------

  (defun fflags-result-facts (op)
    "FP-RESULT-TESTS of OP and its own value, the primitive's, which gives 0 for a NaN's integer"
    (if (eq (car op) 'fcvt-to-int)
        (loop for (test . mask) in (fp-result-tests op `(wrap 64 ,(fp-wide-conversion op)))
              collect (cons `(or (fnan-p ,(second op) ,(fourth op)) ,test) mask))
        (fp-result-tests op op)))

  (defun fflags-result-pairs (flag-pairs)
    "((test 1) ...) for a sampler: FFLAGS-RESULT-FACTS of each operation in FLAG-PAIRS (as FDIRECTED-OVERFLOW-PAIRS'), of
     each of singles in every mode, for either tininess"
    (loop for ((nil test)) in flag-pairs
          for (op fmt mode . args) = (butlast (cdr (second (second test))) 2)
          when (and (eq (car test) '/=) (member op '(fadd fsub fmul fdiv fsqrt ffma)))
            append (loop for rm in (if (eq fmt :f32) '(:rne :rtz :rup :rdn) (list mode))
                         append (loop for (fact . mask) in (fflags-result-facts `(,op ,fmt ,rm ,@args))
                                      append (loop for tiny in '(:before :after)
                                                   collect (list `(b2i (or ,@(and fact (list fact)) (= (logand (fflags ,op ,fmt ,rm ,@args :tiny ,tiny) ,mask) 0)))
                                                                 1)))))))
