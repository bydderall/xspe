;;;; fnearest.lisp - from an operation's result to nearest: its result in a directed mode (the last section), and the same
;;;; operation rounded once to binary32 from binary64, with what it lost.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A single of a machine with binary64 registers is the exact result x rounded once. Its description rounds x to odd
;;;; in binary64 first (fp-round-op of src/isa/ppc/fpu.lisp) and says beside the value whether it is inexact and whether
;;;; it was rounded away from zero: a result toward zero, two directed ones for the flag, and the narrowing. A host
;;;; whose rounding mode is a register writes that register for each. To nearest, which is the mode it is in, one
;;;; operation says all of it. Let d be x to nearest in binary64. Singles and the points halfway between two of them are
;;;; binary64 numbers, and rounding is monotonic, so where d is neither of the two, x lies between the same two as d:
;;;;  - x and d round to one single r, for any operands and also of a fused operation;
;;;;  - the single is inexact, and |r| > |x| exactly where |r| > |d|.
;;;; Where d is one of the two (its low 28 bits are 0) all this holds if x = d, which the operands say
;;;; (FP-NEAREST-INEXACT). What must be kept out, by the exponent of d (FP-ORDINARY-RESULT's fields): a result that is no
;;;; normal single, since the narrowing's place is another there; an infinity or a NaN; and the last binade, where it may
;;;; overflow. The integer half of it, the narrowing of d against that of x given as d and the sign of x - d, holds for
;;;; every d of 64 bits (tests/isel/fnearest.lisp, by SAT). The other half are facts of IEEE 754-2019 4.3 for the
;;;; prover, FP-NEAREST-FACTS, sampled on the primitives. A zero has no such exponent; where the operands say that it is
;;;; exact (FP-NEAREST-NO-ZERO), it is the one toward zero as well, sign and all. Only to nearest: another rounding mode
;;;; of the guest keeps the plan that sets the host's.
;;;;
;;;; Where nothing but the single is written (a build that keeps no float flags), less is asked (FP-NEAREST-VALUE-WRITES).
;;;; Of the points at which x and d may round apart only those halfway between two singles are left, and no operand is
;;;; read: at a single both give that single. The exponent has no upper bound but the infinities, since a single's overflow
;;;; to nearest begins at such a halfway point too, and a zero is the zero of x's sign, exact or not.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fp-nearest-inexact fp-nearest-inexact-halfway fp-nearest-no-zero fp-nearest-facts fp-nearest-operations
            fp-nearest-pairs fp-nearest-value-writes fp-single-operands *fp-nearest-case* *fp-directed-case*
            fp-directed-op-p fp-directed-from-nearest))

  (defparameter *fp-nearest-case* "a result toward zero and its inexact flag from the result to nearest"
    "FP-NEAREST-FACTS' name where a proof cites it")

  (defun fp-nearest-inexact (op d)
    "1 where D, the result to nearest of OP, (name :f64 mode . ARGS), is inexact or not known to be exact, else 0, for a D
     of the fields 897 to 1149 whose low 28 bits are 0; nil for an operation without such a test"
    (destructuring-bind (name fmt mode a &optional b c) op
      (declare (ignore mode))
      (flet ((other (x y) `(b2i (= (feq :f64 ,x ,y) 0)))
             (some-bit (x) `(b2i (/= (wrap 63 ,x) 0)))
             (no-singles (x y) `(b2i (/= (logand ,(if (eq x y) x `(logior ,x ,y)) #x1FFFFFFF) 0))))
        (and (eq fmt :f64)
             (case name
               ;; of D - A and D - B the one with the larger operand is exact (Dekker), and is the other operand only then
               (fadd `(logior ,(other `(fsub :f64 :rne ,d ,a) b) ,(other `(fsub :f64 :rne ,d ,b) a)))
               (fsub `(logior ,(other `(fsub :f64 :rne ,a ,d) b) ,(other `(fadd :f64 :rne ,d ,b) a)))
               ;; of singles: a product is a number of 48 bits, and a quotient or a root that is no number of 25 bits is
               ;; 2^-50 of itself or more from each
               ((fmul fdiv) (no-singles a b))
               (fsqrt (no-singles a a))
               ;; the product of singles is exact unless it is under the least number
               (ffma (let ((p `(fmul :f64 :rne ,a ,b)))
                       `(logior ,(no-singles a b) (logand (b2i (/= (feq :f64 ,p 0) 0)) ,(some-bit a) ,(some-bit b))
                                ,(other `(fsub :f64 :rne ,d ,p) c) ,(other `(fsub :f64 :rne ,d ,c) p))))
               (t nil))))))

  (defun fp-nearest-inexact-halfway (op d)
    "1 where D, the result to nearest of OP, does not say what OP rounded to binary32 is (the header), else 0, for a D of
     the fields 897 to 1149"
    (let ((inexact (fp-nearest-inexact op d)) (near `(b2i (= (logand ,d #x0FFFFFFF) 0))))
      (if inexact `(logand ,near ,inexact) near)))

  (defun fp-nearest-no-zero (op d)
    "0 where D, the result to nearest of OP, (name :f64 mode . ARGS), is a zero and its operands say that OP's exact result
     is one too, else 1; nil for another operation"
    (destructuring-bind (name fmt mode a &optional b c) op
      (declare (ignore mode))
      (flet ((some-bit (x) `(b2i (/= (wrap 63 ,x) 0))) (no-zero (x) `(b2i (= (feq :f64 ,x 0) 0))))
        (and (eq fmt :f64)
             (case name
               ;; a sum of numbers is a multiple of the least one, and no root of a number is under it
               ((fadd fsub fsqrt) (no-zero d))
               (fmul `(logior ,(no-zero d) (logand ,(some-bit a) ,(some-bit b))))
               (fdiv `(logior ,(no-zero d) ,(some-bit a)))
               ;; a product that is no zero has all its bits where its operands are singles and what it takes away is 2^-959
               ;; or more: 48 of them, over the least number
               (ffma `(logior ,(no-zero d)
                              (logand ,(some-bit a) ,(some-bit b)
                                      (b2i (or (/= (logand (logior ,a ,b) #x1FFFFFFF) 0) (= (bit-field ,c 58 5) 0))))))
               (int-to-f (no-zero d))
               (t nil))))))

  (defun fp-nearest-facts (op)
    "tests that are true of OP, (name :f64 :rtz . ARGS), and its inexact flag. Where its result to nearest d is a normal
     number: it is d, or the number next to d toward zero and inexact; with a field of 897 to 1149 it is exact where
     FP-NEAREST-INEXACT is 0. Where d is a zero it is d, and exact where FP-NEAREST-NO-ZERO is 0. nil for another operation"
    (when (and (member (car op) '(fadd fsub fmul fdiv fsqrt ffma)) (eq (second op) :f64) (eq (third op) :rtz))
      (let* ((d `(,(car op) :f64 :rne ,@(cdddr op)))
             (out `(<= 253 (wrap 11 (- (bit-field ,d 52 11) 897))))
             (exact `(= (logand (fflags ,@op) +fflag-inexact+) 0)))
        (list `(or (<= 2046 (wrap 11 (- (bit-field ,d 52 11) 1))) (= ,op ,d) (and (not ,exact) (= ,op (wrap 64 (- ,d 1)))))
              `(or (/= (wrap 63 ,d) 0) (= ,op ,d))
              `(or ,out (/= (logand ,d #x0FFFFFFF) 0) (/= ,(fp-nearest-inexact op d) 0) ,exact)
              `(or (/= ,(fp-nearest-no-zero op d) 0) (and ,exact (= ,op ,d)))))))

  (defun fp-nearest-value-writes (writes value-fn simp-fn &optional zero)
    "WRITES, ((place . value) ...), of an instruction that keeps no float flag: each single among the values from its
     operation to nearest, on the host's operations (FP-ORDINARY-SPELL's VALUE-FN), with the (:trap) write that is 0 where
     that is right for all of them (the header; ZERO: where each is a zero or as without it, since a pair is often of one
     zero and one number). nil where none is such a single"
    (let ((tests nil) (zeros nil) (out nil))
      (dolist (e writes)
        (let ((*fp-nearest* t) (form (fp-ordinary-form (cdr e) nil '(64 . 0)))) ; no sticky flag and no enable to read
          (multiple-value-bind (d single least greatest map) (fp-ordinary-result form)
            (declare (ignore least greatest))
            (let ((near (and (eq *fp-nearest* :taken) (eq (car single) 'fcvt)))) ; no conversion from an integer
              (dolist (m (and near map)) (setq form (subst (cdr m) (car m) form :test #'equal)))
              (when near
                (pushnew `(b2i (= (feq :f64 ,d 0) 0)) zeros :test #'equal)
                (pushnew `(logior (b2i (<= 1150 (wrap 11 (- (bit-field ,d 52 11) 897))))
                                  (b2i (= (logand ,d #x1FFFFFFF) #x10000000)))
                         tests :test #'equal))
              (push (cons (car e) (if near (funcall simp-fn (fp-ordinary-spell form value-fn)) (cdr e))) out)))))
      (when tests
        ;; a single alone that is as without ZERO has left by the plan before
        (when zero (setq tests (if (rest tests) (mapcar (lambda (z test) `(logand ,z ,test)) zeros tests) zeros)))
        (append (nreverse out)
                (let ((test (if (rest tests) (cons 'logior tests) (first tests))))
                  (list (cons '(:trap) (funcall simp-fn (fp-ordinary-spell test value-fn)))))))))

  (defun fp-single-operand (x)
    "the register that X, an operand of a binary64 operation, is a function of, where X is that register itself for a single
     and not for each double: a factor rounded to 25 bits before the product. nil for another X"
    (let ((leaves nil))
      (labels ((walk (x)
                 (cond ((atom x) (when (and x (symbolp x) (not (eq x t))) (pushnew x leaves))) ; an instruction's field
                       ((keywordp (car x)) (pushnew x leaves :test #'equal))
                       (t (mapc #'walk (cdr x)))))
               (same-p (v) (= (eval (subst v (first leaves) x :test #'equal)) v)))
        (when (and (consp x) (not (keywordp (car x))) (not (has-float-call-p x)))
          (walk x)
          (and (consp (first leaves)) (null (rest leaves))
               ;; one, the largest and the least single, the zeros, an infinity
               (every #'same-p '(#x3FF0000000000000 #xC7EFFFFFE0000000 #x36A0000000000000 0 #x8000000000000000
                                 #x7FF0000000000000))
               (not (same-p #x3FF555555FFFFFFF))
               (first leaves))))))

  (defun fp-single-operands (writes)
    "WRITES, ((place . value) ...), with each operand of FP-SINGLE-OPERAND's as its register -> (values writes tests), TESTS
     the 0 or 1 of each: is the register no single, for which this may be another value? The prover holds the plan to it"
    (let ((seen (make-hash-table :test 'eq)) (found nil))
      (labels ((walk (x)
                 (when (and (consp x) (not (gethash x seen)))
                   (setf (gethash x seen) t)
                   (when (and (member (car x) '(fadd fsub fmul fdiv fsqrt ffma)) (eq (second x) :f64))
                     (dolist (a (cdddr x))
                       (unless (assoc a found :test #'equal)
                         (let ((r (fp-single-operand a))) (when r (push (cons a r) found))))))
                   (mapc #'walk (cdr x)))))
        (dolist (e writes) (walk (cdr e))))
      (dolist (f found)
        (setq writes (mapcar (lambda (e) (cons (car e) (subst (cdr f) (car f) (cdr e) :test #'equal))) writes)))
      (values writes (mapcar (lambda (r) `(b2i (/= (logand ,r #x1FFFFFFF) 0)))
                             (remove-duplicates (mapcar #'cdr found) :test #'equal)))))

  (defun fp-nearest-operations (x y z)
    "the operations (name :f64 :rtz . ARGS) of a sampler, X, Y and Z its variables of 32 bits: on numbers of few bits near
     each other, whose results are often exact or halfway, on doubles, on numbers whose product or quotient is none, on
     a number and itself, and on a product and what it rounds to"
    (flet ((few (p q) `(logior (ash (bit-at ,p 31) 63) (ash (+ 1016 (bit-field ,p 20 4)) 52) (ash (bit-field ,q 0 3) 49)))
           (single (p) `(logior (ash (bit-at ,p 31) 63) (ash (+ 1000 (bit-field ,p 23 5)) 52) (ash (bit-field ,p 0 23) 29)))
           (tiny (p) `(logior (ash (bit-at ,p 31) 63) (ash (bit-field ,p 23 8) 52) (ash (bit-field ,p 0 23) 29)))
           (large (p) `(logior (ash (bit-at ,p 31) 63) (ash (+ 1790 (bit-field ,p 23 8)) 52) (ash (bit-field ,p 0 23) 29)))
           (zero (p) `(ash (bit-at ,p 31) 63)))
      (flet ((double (p q) `(logior ,(single p) (bit-field ,q 0 29))))
        (loop for (a b c) in `((,(few x y) ,(few y z) ,(few z x)) (,(single x) ,(single y) ,(single z))
                               (,(few x y) ,(single y) ,(few z x)) (,(single x) ,(few y z) ,(tiny z))
                               (,(double x y) ,(double y z) ,(double z x)) (,(few x y) ,(double y z) ,(few z x))
                               (,(tiny x) ,(tiny y) ,(few z x)) (,(tiny x) ,(few y z) ,(few z x))
                               (,(zero x) ,(few y z) ,(few z x)) (,(tiny x) ,(large y) ,(zero z))
                               (,(few x y) ,(zero y) ,(single z)))
              append `((fadd :f64 :rtz ,a ,b) (fsub :f64 :rtz ,a ,b) (fmul :f64 :rtz ,a ,b) (fdiv :f64 :rtz ,a ,b)
                       (fsub :f64 :rtz ,a ,a) (fsqrt :f64 :rtz ,a) (ffma :f64 :rtz ,a ,b ,c)
                       (ffma :f64 :rtz ,a ,b (logxor (fmul :f64 :rne ,a ,b) (ash 1 63))))))))

  (defun fp-nearest-pairs (x y z)
    "((test 1) ...) for a sampler of X, Y and Z: FP-NEAREST-FACTS of FP-NEAREST-OPERATIONS"
    (loop for op in (fp-nearest-operations x y z)
          append (loop for f in (fp-nearest-facts op) collect (list `(b2i ,f) 1))))

  ;; ---- a directed result from the result to nearest and its residual -----------------------------
  ;; A host with no rounding in the form (x86 without AVX-512's {rz-sae}, {ru-sae}, {rd-sae}) has the
  ;; directed results all the same. Let r be the result to nearest of the exact x. A directed rounding of
  ;; x is r or a neighbour of r (IEEE 754-2019 4.3: r and the directed result both lie within one unit of
  ;; x, on the grid of the format), so it follows from where x lies against r:
  ;;  - r a NaN: the NaN (no rule reads the mode);
  ;;  - r an infinity: of an infinite operand (or a finite quotient by zero) it is exact. Of finite
  ;;    operands it is an overflow: toward zero the largest finite value of r's sign, upward +inf for a
  ;;    positive r and -max for a negative one, downward the other way (7.4);
  ;;  - r exact (no inexact flag): r. A sum that is an exact zero is -0 downward unless both operands are
  ;;    +0, and +0 in the other modes unless both are -0 (6.3): r has the latter already;
  ;;  - else x - r is not zero, and its sign says the side: toward zero, the pattern one less where x is
  ;;    on r's zero side; upward, one step toward +inf where x > r; downward, toward -inf where x < r.
  ;;    One step is the pattern one more in magnitude or one less: past the largest finite value it is
  ;;    the infinity, under the least normal a subnormal, from a zero the least subnormal of x's sign.
  ;; The sign of x - r is FEXACT-RESIDUAL-UNDERFLOW's residual: fma(a, b, -r) for a product, fma(-r, b,
  ;; a) and b's sign for a quotient, fma(-r, r, a) for a root (x - r has the sign of a - r^2, x + r > 0),
  ;; a binary32 operation's in binary64. A sum's is Fast2Sum's error, exact in the format with the
  ;; operand of the larger magnitude first (Dekker; the FDIR-SUM32 of src/isel/fexact.lisp). A fused multiply-add has no
  ;; residual from one more operation (FP-FUSED-ODD-STEPS, for a reader of single precision).
  ;; tests/isel/fexact.lisp samples the rule in each mode on operands of every class, at the least
  ;; normal, past the largest finite value and on exact zero sums.

  (defparameter *fp-directed-case* "a directed result from the result to nearest and its residual's sign")

  (defun fp-directed-op-p (op)
    "is OP (fadd|fsub|fmul|fdiv|fsqrt FMT RM . ARGS) in :f32 or :f64 and :rtz, :rup or :rdn?"
    (and (consp op) (member (car op) '(fadd fsub fmul fdiv fsqrt)) (member (second op) '(:f32 :f64))
         (member (third op) '(:rtz :rup :rdn)) (= (length (cdddr op)) (if (eq (car op) 'fsqrt) 1 2))))

  (defun fp-directed-from-nearest (op &key nearest widen fma)
    "OP, (fadd|fsub|fmul|fdiv|fsqrt FMT RM . ARGS) in :f32 or :f64, RM :rtz, :rup or :rdn -> its value
     from the result to nearest and the signs of its residuals (the rule above): NEAREST (o x y) the value
     of (o FMT :rne x y) (o fsqrt: y nil; fsub for Fast2Sum), FMA (a b c) binary64's fused multiply-add
     to nearest, WIDEN (x) the binary64 of an operand of FMT. The defaults are the guest's forms (its
     spelling); the cover gives the host's tiles. Nil for another OP, or where a builder gives nil"
    (when (fp-directed-op-p op)
      (destructuring-bind (o fmt rm a &optional b) op
        (let* ((f32 (eq fmt :f32)) (w (if f32 32 64))
               (mag (if f32 #x7FFFFFFF #x7FFFFFFFFFFFFFFF)) (inf (if f32 #x7F800000 #x7FF0000000000000))
               (top (ash 1 (1- w))) (top64 (ash 1 63))
               (nearest (or nearest (lambda (o x y) (if y `(,o ,fmt :rne ,x ,y) `(,o ,fmt :rne ,x)))))
               (widen (or widen (if f32 (lambda (x) `(fcvt :f64 :f32 :rne ,x)) #'identity)))
               (fma (or fma (lambda (x y z) `(ffma :f64 :rne ,x ,y ,z))))
               (r (funcall nearest o a b))
               (b2 (if (eq o 'fsub) `(logxor ,b ,top) b))
               (neg-p (lambda (x bit) `(/= (logand ,x ,(ash 1 bit)) 0)))
               ;; (below . inexact): x < r, and x /= r
               (side
                 (and r
                      (case o
                        ((fadd fsub)
                         ;; Fast2Sum's error is exact: its sign, and whether it is zero
                         (let* ((ge `(>= (logand ,a ,mag) (logand ,b2 ,mag)))
                                (big `(if ,ge ,a ,b2)) (small `(if ,ge ,b2 ,a))
                                (z (funcall nearest 'fsub r big))
                                (e (and z (funcall nearest 'fsub small z))))
                           (and e (cons (funcall neg-p e (1- w)) `(/= (logand ,e ,mag) 0)))))
                        (t
                         ;; the residual both ways: a nonzero one keeps its sign rounded, also as a zero, and
                         ;; an exact one is +0 both ways (6.3), so x = r exactly when both are +0
                         (let* ((wa (funcall widen a)) (wb (and b (funcall widen b))) (wr (funcall widen r))
                                (nr `(logxor ,wr ,top64)))
                           (multiple-value-bind (e e2)
                               (and wa wr (or (eq o 'fsqrt) wb)
                                    (ecase o
                                      (fmul (values (funcall fma wa wb nr) (funcall fma `(logxor ,wa ,top64) wb wr)))
                                      (fdiv (values (funcall fma nr wb wa) (funcall fma wr wb `(logxor ,wa ,top64))))
                                      (fsqrt (values (funcall fma nr wr wa) (funcall fma wr wr `(logxor ,wa ,top64))))))
                             (and e e2
                                  (cons (if (eq o 'fdiv)
                                            `(/= (logand (logxor ,e ,(if f32 `(ash ,b 32) b)) ,top64) 0)
                                            (funcall neg-p e 63))
                                        `(/= (logior ,e ,e2) 0))))))))))
          (when side
            (let* ((below (car side))
                   (inexact (cdr side))
                   (neg (funcall neg-p r (1- w)))
                   (less `(wrap ,w (- ,r 1))) (more `(wrap ,w (+ ,r 1)))
                   (step (ecase rm
                           ;; x on r's zero side: below a positive r, above a negative one
                           (:rtz `(if ,below (if ,neg ,r ,less) (if ,neg ,less ,r)))
                           (:rup `(if ,below ,r (if ,neg ,less ,more)))
                           (:rdn `(if ,below (if ,neg ,more ,less) ,r))))
                   (exact (if (and (eq rm :rdn) (member o '(fadd fsub)))
                              `(if (= (logand ,r ,mag) 0) (logand (logior ,a ,b2) ,top) ,r)
                              r))
                   (overflow (ecase rm
                               (:rtz less)
                               (:rup `(if ,neg ,less ,r))
                               (:rdn `(if ,neg ,r ,less))))
                   ;; finite operands, and for a quotient a divisor no zero, are an infinite r's overflow
                   ;; (nested choices on simple tests, as the cover reads them)
                   (overflowed (reduce (lambda (test rest) `(if ,test ,rest ,r))
                                       (append (mapcar (lambda (v) `(< (logand ,v ,mag) ,inf)) (if b (list a b) (list a)))
                                               (and (eq o 'fdiv) (list `(/= (logand ,b ,mag) 0))))
                                       :from-end t :initial-value overflow))
                   ;; exact whatever the residuals say: a quotient by an infinity (a zero), a root of a zero
                   (exact-case (case o
                                 (fdiv `(= (logand ,b ,mag) ,inf))
                                 (fsqrt `(= (logand ,a ,mag) 0))
                                 (t nil))))
              `(if (> (logand ,r ,mag) ,inf) ,r
                   (if (= (logand ,r ,mag) ,inf)
                       ,overflowed
                       ,(if exact-case
                            `(if ,exact-case ,exact (if ,inexact ,step ,exact))
                            `(if ,inexact ,step ,exact)))))))))))
