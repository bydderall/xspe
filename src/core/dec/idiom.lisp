;;;; idiom.lisp - the decompiler's rewrites: a function's values made plainer until none changes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEC-IDIOMS) rewrites the current function. It repeats two kinds of sweep, and DEC-SETTLE after each:
;;;;
;;;; * The exact one. A value gives way to one that is equal to it in every bit, whatever the operands are. It uses what
;;;;   a forward analysis knows of each value: Z, all its bits from bit Z up are 0; S, it is its low S bits
;;;;   sign-extended.
;;;; * The demanded one. A value gives way to one that is equal in the bits that its readers can see (a backward
;;;;   analysis, D). What the first analysis said may be false after it, so the two never share a sweep. Two such
;;;;   rewrites in one sweep are sound together: each keeps the demanded bits of its value for every operand that has
;;;;   its own demanded bits.
;;;;
;;;; Widths are data: no rule is for one width only, but where C computes in int: an operation is narrowed to 32 bits
;;;; (from 64) and to 64 (from 128), never below. A constant has 64 bits, so at 128 bits only the rules of DEC-ID-WIDE
;;;; apply.
;;;;
;;;; The divisions that come back from a multiplication [GRANLUND94] are not listed: DEC-ID-DIVISOR computes the only
;;;; divisor that the multiplier and the shift can stand for, and accepts it when the quotient is right for every
;;;; dividend.
;;;;
;;;; What the lifter or the driver may set: *DEC-ADDRESS-BITS*, how many bits of an address the machine uses. With 32 on
;;;; a machine of 64-bit registers, the address arithmetic becomes 32-bit arithmetic.

(in-package :core.dec)

(declaim (type (simple-array (unsigned-byte 8) (65536)) *dec-id-z* *dec-id-s* *dec-id-dh*)
         (type (simple-array (unsigned-byte 64) (65536)) *dec-id-d*)
         (type (simple-array (unsigned-byte 32) (4096)) *dec-id-seen*)
         (type (unsigned-byte 8) *dec-address-bits*) (type (unsigned-byte 32) *dec-id-changes*))
(defparameter *dec-id-z* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "bits from this up are 0")
(defparameter *dec-id-s* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "the value is its low bits, this many, sign-extended; 0: not known yet")
(defparameter *dec-id-d* (make-array 65536 :element-type '(unsigned-byte 64) :initial-element 0)
  "the bits that are read")
(defparameter *dec-id-dh* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: one from bit 64 up is")
(defparameter *dec-id-seen* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
  "values by their hash")
(defparameter *dec-address-bits* 64 "the bits of an address that the machine uses")
(defparameter *dec-id-changes* 0 "how many values the sweep replaced")

;;; ---- words -----------------------------------------------------------------------------------------------------

(defun dec-id-mask (n)
  "N low ones, at most 64"
  (declare (type (unsigned-byte 8) n))
  (if (>= n 64) #xFFFFFFFFFFFFFFFF (1- (ash 1 (logand n 63)))))

(defun dec-id-cut (w x)
  "the low W bits of X, all 64 from a W of 64 up"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) x))
  (logand x (dec-id-mask w)))

(defun dec-id-int (w x)
  "the low W bits of X as a signed number"
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) x))
  (cond ((>= w 64) (sext 64 x))
        ((= w 0) 0)
        (t (let ((y (dec-id-cut w x)))
             (declare (type (unsigned-byte 63) y))
             (if (logbitp (1- w) y) (- y (ash 1 (logand w 63))) y)))))

(defun dec-id-pow2 (x)
  "K where X is 2^K, else 255"
  (declare (type (unsigned-byte 64) x))
  (if (and (/= x 0) (= (logand x (wrap 64 (1- x))) 0)) (1- (integer-length x)) 255))

(defun dec-id-int-width-p (n)
  "has C an integer of N bits?"
  (declare (type (unsigned-byte 8) n))
  (or (= n 8) (= n 16) (= n 32) (= n 64)))

(defmacro dec-id-is (v &rest ops) `(let ((o (dv-op ,v))) (or ,@(loop for o in ops collect `(= o (dop ,o))))))

(defmacro dec-id-case (op &rest clauses)
  "CASE of an operation's number by its names"
  `(case ,op
     ,@(loop for (names . body) in clauses
             collect (cons (if (eq names 'otherwise) 'otherwise
                               (mapcar #'dec-op-number (if (consp names) names (list names))))
                           body))))

(defun dec-id-same-p (x y)
  "do X and Y always hold the same bits? One level deep: one value, equal constants, one pure operation of the same
   operands"
  (declare (type (unsigned-byte 32) x y))
  (cond ((= x y) t)
        ((or (/= (dv-op x) (dv-op y)) (/= (dv-width x) (dv-width y)) (/= (dv-imm x) (dv-imm y))) nil)
        ((dec-op-effect-p (dv-op x)) nil)
        ((dec-id-is x phi undef none) nil)
        (t (let ((n (aref *dec-op-args* (dv-op x))))
             (declare (type (unsigned-byte 8) n))
             (flet ((same (p q)
                      (declare (type (unsigned-byte 32) p q))
                      (or (= p q)
                          (and (dec-const-p p) (dec-const-p q) (= (dv-width p) (dv-width q))
                               (= (dv-imm p) (dv-imm q))))))
               (and (or (< n 1) (same (dv-a x) (dv-a y))) (or (< n 2) (same (dv-b x) (dv-b y)))
                    (or (< n 3) (same (dv-c x) (dv-c y)))))))))

;;; ---- what is known of a value: Z and S -------------------------------------------------------------------------

(defun dec-id-const-z (x) (declare (type (unsigned-byte 64) x)) (integer-length x))
(defun dec-id-const-s (w x)
  (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) x))
  (if (> w 64) (1+ (integer-length x)) (1+ (integer-length (dec-id-int w x)))))

(defun dec-id-z (v)
  (declare (type (unsigned-byte 32) v))
  (if (dec-id-is v const addr) (dec-id-const-z (dec-id-cut (dv-width v) (dv-imm v))) (aref *dec-id-z* v)))
(defun dec-id-s (v)
  (declare (type (unsigned-byte 32) v))
  (if (dec-id-is v const addr) (dec-id-const-s (dv-width v) (dv-imm v)) (aref *dec-id-s* v)))

(defmacro dec-id-bool-p (v) `(<= (dec-id-z ,v) 1))

(defun dec-id-fact (v)
  "Z and S of V from its operands'; those of an operand whose S is 0 are not known yet, and V's stay so. -> did they
   change?"
  (declare (type (unsigned-byte 32) v))
  (let* ((w (dv-width v)) (op (dv-op v)) (n (aref *dec-op-args* op)) (z w) (s w) (ready t)
         (za 0) (sa 0) (zb 0) (sb 0) (wa 0) (k 255))
    (declare (type (unsigned-byte 8) w op n) (type (unsigned-byte 16) z s za sa zb sb wa k))
    (cond
      ((= op (dop phi))
       (setq z 0 s 0)
       (dotimes (i (dv-c v))
         (let ((x (dp-value (+ (dv-b v) i))))
           (declare (type (unsigned-byte 32) x))
           (when (/= (dec-id-s x) 0)
             (setq z (max z (dec-id-z x)) s (max s (dec-id-s x))))))
       (when (= s 0) (setq ready nil)))
      ((or (= n 0) (= n 255)))
      (t
       (setq za (dec-id-z (dv-a v)) sa (dec-id-s (dv-a v)) wa (dv-width (dv-a v)))
       (when (and (= sa 0) (not (dec-op-effect-p op))) (setq ready nil))
       (when (> n 1)
         (setq zb (dec-id-z (dv-b v)) sb (dec-id-s (dv-b v)))
         (when (and (= sb 0) (not (dec-op-effect-p op))) (setq ready nil))
         (when (and (dec-const-p (dv-b v)) (< (dv-imm (dv-b v)) 255)) (setq k (dv-imm (dv-b v)))))
       (when ready
         (dec-id-case op
           (copy (setq z za s sa))
           (trunc (setq z (min za w) s (min sa w)))
           (zext (setq z za))
           (sext (setq s sa) (when (< za wa) (setq z za)))
           (and (setq z (min za zb) s (max sa sb)))
           ((or xor) (setq z (max za zb) s (max sa sb)))
           (not (setq s sa))
           (neg (setq s (1+ sa)))
           (add (setq z (1+ (max za zb)) s (1+ (max sa sb))))
           (sub (setq s (1+ (max sa sb))))
           (mul (setq z (+ za zb) s (+ sa sb)))
           (mulhu (setq z (if (> (+ za zb) w) (- (+ za zb) w) 0)))
           (shl (when (< k w) (setq z (+ za k) s (+ sa k))))
           (shr (cond ((< k w) (setq z (if (> za k) (- za k) 0))) (t (setq z za))))
           (sar (setq s (if (and (< k w) (/= k 0)) (if (> sa k) (- sa k) 1) sa))
                (when (< za w) (setq z (if (< k w) (if (> za k) (- za k) 0) za))))
           (udiv (when (and (dec-const-p (dv-b v)) (/= (dv-imm (dv-b v)) 0)) (setq z za)))
           (urem (when (and (dec-const-p (dv-b v)) (/= (dv-imm (dv-b v)) 0)) (setq z (min za zb))))
           (sdiv (when (and (dec-const-p (dv-b v)) (/= (dv-imm (dv-b v)) 0) (/= (dec-signed (dv-b v)) -1)) (setq s sa)))
           (srem (when (and (dec-const-p (dv-b v)) (/= (dv-imm (dv-b v)) 0)) (setq s (min sa sb))))
           ((eq ne slt sle ult ule lnot land lor feq flt fle funord) (setq z 1))
           ((clz ctz popcnt) (setq z (integer-length wa)))
           (select
            (let ((sc (dec-id-s (dv-c v))) (zc (dec-id-z (dv-c v))))
              (declare (type (unsigned-byte 16) sc zc))
              (if (= sc 0) (setq ready nil) (setq z (max zb zc) s (max sb sc)))))))))
    (when (= w 0) (setq ready t z 0 s 1))
    (when ready
      (setq z (min z w) s (max 1 (min s w)))
      (when (< z w) (setq s (min s (1+ z))))
      ;; joined with what was there: a value only loses what was known
      (setq z (max z (aref *dec-id-z* v)) s (max s (aref *dec-id-s* v)))
      (unless (and (= z (aref *dec-id-z* v)) (= s (aref *dec-id-s* v)))
        (setf (aref *dec-id-z* v) z (aref *dec-id-s* v) s)
        t))))

(defun dec-id-unknown (v)
  (declare (type (unsigned-byte 32) v))
  (setf (aref *dec-id-z* v) (dv-width v) (aref *dec-id-s* v) (max 1 (dv-width v)))
  nil)

(defun dec-id-c-width (n)
  "the least width of an integer of C that has N bits"
  (declare (type (unsigned-byte 8) n))
  (cond ((<= n 8) 8) ((<= n 16) 16) ((<= n 32) 32) ((<= n 64) 64) (t 128)))

(defun dec-id-facts ()
  "Z and S of every value: from nothing known up to a fixed point, so that a loop's phi keeps what its edges agree on"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
        do (if (= (dv-block v) 0) (dec-id-unknown v) (setf (aref *dec-id-z* v) 0 (aref *dec-id-s* v) 0)))
  (let ((changed t) (sweeps 0))
    (declare (type (unsigned-byte 32) sweeps))
    (loop
      (unless (and changed (< sweeps 24)) (return))
      (setq changed nil sweeps (1+ sweeps))
      (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
            do (let ((v (db-first b)))
                 (declare (type (unsigned-byte 32) v))
                 (loop
                   (when (= v 0) (return))
                   (when (dec-id-fact v)
                     (setq changed t)
                     ;; a loop that counts would climb a bit a sweep: after a few, its phi goes up to the next of C's
                     ;; widths
                     (when (and (> sweeps 4) (= (dv-op v) (dop phi)))
                       (setf (aref *dec-id-z* v) (min (dv-width v) (dec-id-c-width (aref *dec-id-z* v)))
                             (aref *dec-id-s* v) (min (dv-width v) (dec-id-c-width (aref *dec-id-s* v))))))
                   (setq v (dv-next v))))))
    (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
          do (when (or changed (= (aref *dec-id-s* v) 0)) (dec-id-unknown v))))
  nil)

;;; ---- making values ---------------------------------------------------------------------------------------------

(defun dec-id-put (at x)
  "X, a new value or 0, before AT (after the phis, when AT is one) -> X"
  (declare (type (unsigned-byte 32) at x))
  (when (/= x 0)
    (let ((p at))
      (declare (type (unsigned-byte 32) p))
      (setf (dv-pc x) (dv-pc at) (dv-reg x) (dv-reg at))
      (loop (when (or (= p 0) (/= (dv-op p) (dop phi))) (return)) (setq p (dv-next p)))
      (if (= p 0) (dec-append (dv-block at) x) (dec-insert-before p x))
      (setf (aref *dec-id-z* x) 0 (aref *dec-id-s* x) 0 (aref *dec-id-d* x) #xFFFFFFFFFFFFFFFF (aref *dec-id-dh* x) 1)
      (dec-id-fact x)
      (when (= (aref *dec-id-s* x) 0) (dec-id-unknown x))))
  x)

(defun dec-id-new (at op w a b)
  "the value A OP B before AT; 0 when the table is full or an operand is 0"
  (declare (type (unsigned-byte 32) at a b) (type (unsigned-byte 8) op w))
  (if (or (= a 0) (and (= b 0) (> (aref *dec-op-args* op) 1)))
      0
      (let ((x a) (y b))
        (declare (type (unsigned-byte 32) x y))
        (when (and (dec-op-comm-p op) (dec-const-p a) (not (dec-const-p b))) (setq x b y a))
        (dec-id-put at (dec-new-value op w x y 0 0)))))

(defmacro dec-id-make (op w a &optional (b 0)) `(dec-id-new v (dop ,op) ,w ,a ,b))

(defun dec-id-k (w n) (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) n)) (dec-const w (dec-id-cut w n)))

(defun dec-id-place (at op w imm)
  "the value without operands OP (an argument, a stack address ...) before AT"
  (declare (type (unsigned-byte 32) at) (type (unsigned-byte 8) op w) (type (unsigned-byte 64) imm))
  (dec-id-put at (dec-new-value op w 0 0 0 imm)))

(defun dec-id-low (at n x)
  "the low N bits of X, a value of N bits before AT"
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) n))
  (cond ((= x 0) 0)
        ((= (dv-width x) n) x)
        ((dec-const-p x) (dec-id-k n (dv-imm x)))
        ((and (dec-id-is x zext sext trunc) (= (dv-width (dv-a x)) n)) (dv-a x))
        ((and (dec-id-is x zext sext trunc) (> (dv-width (dv-a x)) n)) (dec-id-new at (dop trunc) n (dv-a x) 0))
        ((< (dv-width x) n) 0)
        (t (dec-id-new at (dop trunc) n x 0))))

(defun dec-id-fit (at w x signed)
  "the number X, whose value as SIGNED or unsigned W bits hold, with W bits, before AT"
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) w signed))
  (cond ((= x 0) 0)
        ((= (dv-width x) w) x)
        ((> (dv-width x) w) (dec-id-low at w x))
        ((= signed 1) (dec-id-new at (dop sext) w x 0))
        (t (dec-id-new at (dop zext) w x 0))))

(defun dec-id-ne0 (at w x)
  "1 where X is not 0, with W bits"
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) w))
  (cond ((= x 0) 0)
        ((dec-id-bool-p x) (dec-id-fit at w x 0))
        (t (dec-id-new at (dop ne) w x (dec-id-k (dv-width x) 0)))))

(defun dec-id-eq0 (at w x)
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) w))
  (cond ((= x 0) 0)
        ((dec-id-bool-p x) (dec-id-new at (dop lnot) w x 0))
        (t (dec-id-new at (dop eq) w x (dec-id-k (dv-width x) 0)))))

;;; ---- rules -----------------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; A pattern is a name (any value: bound the first time, the same value after that), _ (any), (:c N) a constant whose
  ;; bits are bound to N, or equal to the literal N, (:ones) the constant of all ones, (:is NAME PATTERN) both, or
  ;; (OP PATTERN ...), which tries a commutative operation's operands both ways.
  (defun dec-id-expand (pat place bound k)
    "the code that runs (K BOUND) for each way the value in the variable PLACE matches PAT"
    (flet ((bind (name rest)
             (if (member name bound)
                 `(when (dec-id-same-p ,name ,place) ,(funcall rest bound))
                 `(let ((,name ,place))
                    (declare (type (unsigned-byte 32) ,name) (ignorable ,name))
                    ,(funcall rest (cons name bound))))))
      (cond
        ((and (symbolp pat) (string= (symbol-name pat) "_")) (funcall k bound))
        ((symbolp pat) (bind pat k))
        ((eq (first pat) :ones)
         `(when (and (dec-const-p ,place) (= (dv-imm ,place) (dec-id-mask (dv-width ,place)))) ,(funcall k bound)))
        ((eq (first pat) :c)
         (let ((n (second pat)))
           (if (integerp n)
               `(when (and (dec-const-p ,place) (= (dv-imm ,place) ,n)) ,(funcall k bound))
               `(when (dec-const-p ,place)
                  (let ((,n (dv-imm ,place))) (declare (type (unsigned-byte 64) ,n) (ignorable ,n))
                    ,(funcall k bound))))))
        ((eq (first pat) :is) (bind (second pat) (lambda (bound) (dec-id-expand (third pat) place bound k))))
        (t
         (let* ((row (nth (dec-op-number (first pat)) *dec-ops*)) (args (rest pat)) (x (gensym "X")) (y (gensym "Y"))
                (z (gensym "Z")) (sw (gensym "SW")) (key (lambda (p) (and (consp p) (member (first p) '(:c :ones)))))
                (both (and (dec-op-fact row :comm) (= (length args) 2) (not (funcall key (second args))))))
           (unless (eql (length args) (or (dec-op-fact row :args) 0))
             (error "dec: pattern ~S has the wrong operands" pat))
           `(when (= (dv-op ,place) (dop ,(first pat)))
              ,(case (length args)
                 (0 (funcall k bound))
                 (1 `(let ((,x (dv-a ,place))) (declare (type (unsigned-byte 32) ,x) (ignorable ,x))
                       ,(dec-id-expand (first args) x bound k)))
                 (t (let ((inner (dec-id-expand (first args) x bound
                                                (lambda (b1)
                                                  (dec-id-expand (second args) y b1
                                                                 (if (third args)
                                                                     (lambda (b2) (dec-id-expand (third args) z b2 k))
                                                                     k))))))
                      (if both
                          `(dotimes (,sw 2)
                             (let ((,x (if (= ,sw 0) (dv-a ,place) (dv-b ,place)))
                                   (,y (if (= ,sw 0) (dv-b ,place) (dv-a ,place))))
                               (declare (type (unsigned-byte 32) ,x ,y) (ignorable ,x ,y))
                               ,inner))
                          `(let ((,x (dv-a ,place)) (,y (dv-b ,place))
                                 ,@(when (third args) `((,z (dv-c ,place)))))
                             (declare (type (unsigned-byte 32) ,x ,y ,@(when (third args) (list z))) (ignorable ,x ,y))
                             ,inner))))))))))))

(defmacro dec-id-match (place pattern &body body)
  "BODY for each way that the value PLACE matches PATTERN"
  (let ((p (gensym "P")))
    `(let ((,p ,place))
       (declare (type (unsigned-byte 32) ,p))
       ,(dec-id-expand pattern p nil (lambda (bound) (declare (ignore bound)) `(progn ,@body))))))

(defmacro dec-id-give (form)
  "end the rules with FORM's value, unless it is 0"
  (let ((r (gensym "R")))
    `(let ((,r ,form)) (declare (type (unsigned-byte 32) ,r)) (when (/= ,r 0) (return-from rules ,r)))))

(defmacro dec-id-rule (pattern &body body)
  "where V matches PATTERN and the TEST (:when TEST, first) holds, V is what the last form gives, unless that is 0"
  (let ((test (if (eq (first body) :when) (second body) t)) (forms (if (eq (first body) :when) (cddr body) body)))
    `(dec-id-match v ,pattern (when ,test (dec-id-give (progn ,@forms))))))

(defmacro define-dec-id-rules (name doc &body rules)
  "the function NAME of a value V -> the value that replaces it, 0: none. W is V's width"
  `(defun ,name (v)
     ,doc
     (declare (type (unsigned-byte 32) v))
     (let ((w (dv-width v)))
       (declare (type (unsigned-byte 8) w) (ignorable w))
       (block rules ,@rules 0))))

;;; ---- sums and products of one value ----------------------------------------------------------------------------

(defun dec-id-multiple (v)
  "V = B * F: -> B, F (modulo 2^width)"
  (declare (type (unsigned-byte 32) v))
  (block rules
    (dec-id-match v (mul x (:c n)) (return-from rules (values x n)))
    (dec-id-match v (shl x (:c n)) (when (< n (dv-width v)) (return-from rules (values x (ash 1 (logand n 63))))))
    (dec-id-match v (neg x) (return-from rules (values x (dec-id-mask (dv-width v)))))
    (values v 1)))

(defun dec-id-times (at w x f)
  "X * F with W bits before AT"
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) w) (type (unsigned-byte 64) f))
  (let* ((g (dec-id-cut w f)) (k (dec-id-pow2 g)))
    (declare (type (unsigned-byte 64) g) (type (unsigned-byte 8) k))
    (cond ((= g 0) (dec-id-k w 0))
          ((= g 1) x)
          ((= g (dec-id-mask w)) (dec-id-new at (dop neg) w x 0))
          ((/= k 255) (dec-id-new at (dop shl) w x (dec-id-k w k)))
          (t (dec-id-new at (dop mul) w x (dec-id-k w g))))))

(defun dec-id-plus (at w x n)
  "X + the constant N"
  (declare (type (unsigned-byte 32) at x) (type (unsigned-byte 8) w) (type (unsigned-byte 64) n))
  (if (= (dec-id-cut w n) 0) x (dec-id-new at (dop add) w x (dec-id-k w n))))

(defmacro dec-id-minus (n) `(wrap 64 (- ,n)))

;;; ---- division by a constant ------------------------------------------------------------------------------------

(defun dec-id-pow2-over (s m)
  "2^S / M -> the quotient (at most 2^70, for any more) and the remainder"
  (declare (type (unsigned-byte 8) s) (type (unsigned-byte 72) m))
  (let ((q 0) (r 1))
    (declare (type (unsigned-byte 80) q r))
    (when (>= r m) (setq q 1 r (- r m)))
    (dotimes (i s)
      (setq r (* 2 r) q (min (ash 1 70) (* 2 q)))
      (when (>= r m) (setq r (- r m) q (1+ q))))
    (values q r)))

(defun dec-id-last (top d)
  "the greatest number up to TOP that is D - 1 modulo D; D - 1 <= TOP"
  (declare (type (unsigned-byte 64) top d))
  (let ((q (floor (- top (1- d)) d)))
    (declare (type (unsigned-byte 64) q))
    (wrap 64 (+ (* q d) (1- d)))))

(defun dec-id-divisor (m s pos neg strict)
  "the D >= 2 with floor(M * X / 2^S) = floor(X / D) for every X in 0..POS, and, when NEG is not 0, ceiling(M * Y /
   2^S) = floor(Y / D) + 1 for every Y in 1..NEG, which is the quotient of -Y but for the 1 that the sign adds; 0:
   there is none"
  ;; D can only be ceiling(2^S / M). With E = M D - 2^S, 0 <= E < M, and X = Q D + R: M X / 2^S = Q + R/D + E X / (D
  ;; 2^S), so the floor is Q iff E X < 2^S (D - R), which is hardest for the last X with R = D - 1: E X < 2^S. The
  ;; ceiling for Y is Q + 1 iff E Y <= 2^S (D - R) and E > 0. This is the bound of theorems 4.2 and 5.1 of [GRANLUND94],
  ;; made exact for the last X as in H. Warren, "Hacker's Delight", 2nd ed., chapter 10.
  (declare (type (unsigned-byte 72) m) (type (unsigned-byte 8) s strict) (type (unsigned-byte 64) pos neg))
  (if (< m 2)
      0
      (multiple-value-bind (q r) (dec-id-pow2-over s m)
        (declare (type (unsigned-byte 80) q r))
        (let ((d (if (= r 0) q (1+ q))) (e (if (= r 0) 0 (- m r))) (ok t))
          (declare (type (unsigned-byte 80) d e))
          (cond
            ((or (< d 2) (> d #x7FFFFFFFFFFFFFFF) (> (- d 1) pos)) 0)
            (t
             (let ((last (dec-id-last pos (wrap 64 d))))
               (declare (type (unsigned-byte 64) last))
               (multiple-value-bind (most rest) (dec-id-pow2-over s last)
                 (declare (type (unsigned-byte 80) most rest))
                 (when (> e (if (= rest 0) (1- most) most)) (setq ok nil))))
             (when (/= neg 0)
               (let ((last (dec-id-last neg (wrap 64 d))))
                 (declare (type (unsigned-byte 64) last))
                 (multiple-value-bind (most rest) (dec-id-pow2-over s last)
                   (declare (type (unsigned-byte 80) most rest))
                   (when (or (= e 0) (> e (if (and (= strict 1) (= rest 0)) (1- most) most))) (setq ok nil)))))
             (if ok (wrap 64 d) 0)))))))

(defun dec-id-ufloor (v)
  "V = floor(M * X / 2^S), all unsigned -> X (0: it is none such), M, S"
  (declare (type (unsigned-byte 32) v))
  (let ((w (dv-width v)) (k 0) (t0 v))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) k) (type (unsigned-byte 32) t0))
    (block rules
      (dec-id-match v (shr y (:c n)) (when (< n w) (setq k n t0 y)))
      (dec-id-match t0 (mulhu x (:c m)) (return-from rules (values x m (+ w k))))
      ;; ((x - t) >> 1) + t is floor((x + t) / 2), where x + t may have a bit more than the register
      (dec-id-match t0 (add (shr (sub x y) (:c 1)) y)
        (dec-id-match y (mulhu x1 (:c m))
          (when (dec-id-same-p x x1) (return-from rules (values x (+ m (ash 1 (min w 64))) (+ w k 1))))))
      (when (> k 0)
        (dec-id-match t0 (mul x (:c m))
          (when (<= (+ (integer-length m) (dec-id-z x)) w) (return-from rules (values x m k)))))
      (values 0 0 0))))

(defun dec-id-udiv-of (v)
  "V as an unsigned division by a constant, 0: it is none"
  (declare (type (unsigned-byte 32) v))
  (multiple-value-bind (x m s) (dec-id-ufloor v)
    (declare (type (unsigned-byte 32) x) (type (unsigned-byte 72) m) (type (unsigned-byte 8) s))
    (if (or (= x 0) (= (logand m (1- (max 1 m))) 0))
        0
        (let* ((n (dec-id-z x)) (d (if (< n 2) 0 (dec-id-divisor m s (dec-id-mask n) 0 0))))
          (declare (type (unsigned-byte 8) n) (type (unsigned-byte 64) d))
          (if (or (= d 0) (>= (integer-length d) n)) 0 (dec-id-make udiv (dv-width v) x (dec-id-k (dv-width v) d)))))))

(defun dec-id-core (v)
  "the value under V that is the same signed number: extensions, and the cuts that lose nothing, taken off"
  (declare (type (unsigned-byte 32) v))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (loop (cond ((= (dv-op x) (dop sext)) (setq x (dv-a x)))
                ((and (= (dv-op x) (dop zext)) (< (dec-id-z (dv-a x)) (dv-width (dv-a x)))) (setq x (dv-a x)))
                ((and (= (dv-op x) (dop trunc)) (<= (dec-id-s (dv-a x)) (dv-width x))) (setq x (dv-a x)))
                (t (return x))))))

(defun dec-id-sfloor (v)
  "V = floor(M * X / 2^S), all signed -> X (0: it is none such), |M|, 1 when M is negative, S"
  (declare (type (unsigned-byte 32) v))
  (let* ((u (dec-id-core v)) (w (dv-width u)) (k 0) (t0 u))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) k) (type (unsigned-byte 32) u t0))
    (block rules
      (when (> w 64) (return-from rules (values 0 0 0 0)))
      (dec-id-match u (sar y (:c n)) (when (< n w) (setq k n t0 y)))
      (flet ((half (m) (declare (type (unsigned-byte 64) m)) (logbitp (1- w) m)))
        (dec-id-match t0 (mulhs x (:c m))
          (return-from rules (if (half m) (values x (dec-id-cut w (dec-id-minus m)) 1 (+ w k)) (values x m 0 (+ w k)))))
        ;; a multiplier with a bit more than the register: the product with M - 2^w, and x added back
        (dec-id-match t0 (add (mulhs x (:c m)) x) (when (half m) (return-from rules (values x m 0 (+ w k)))))
        (dec-id-match t0 (sub (mulhs x (:c m)) x)
          (unless (half m) (return-from rules (values x (- (ash 1 (min w 64)) m) 1 (+ w k)))))
        (when (> k 0)                             ; |x| <= 2^(s-1), so the product fits when |m| < 2^(w-s)
          (dec-id-match t0 (mul x (:c m))
            (let ((size (if (half m) (dec-id-cut w (dec-id-minus m)) m)))
              (declare (type (unsigned-byte 64) size))
              (when (<= (+ (integer-length size) (dec-id-s x)) w)
                (return-from rules (values x size (if (half m) 1 0) k)))))))
      (values 0 0 0 0))))

(defun dec-id-sdiv-of (v q fix reversed)
  "V = Q + FIX, or FIX - Q where REVERSED, as a signed division by a constant. FIX is 1 where the quotient is negative
   (-1 there where REVERSED, as a shift of the sign gives it). 0: it is none"
  (declare (type (unsigned-byte 32) v q fix) (type (unsigned-byte 8) reversed))
  (multiple-value-bind (x m negative s) (dec-id-sfloor q)
    (declare (type (unsigned-byte 32) x) (type (unsigned-byte 72) m) (type (unsigned-byte 8) negative s))
    (let ((w (dv-width v)) (y 0) (below 0))
      (declare (type (unsigned-byte 8) w below) (type (unsigned-byte 32) y))
      (when (and (/= x 0) (<= w 64) (/= (logand m (1- (max 1 m))) 0))
        (dec-id-match fix (slt p (:c 0)) (when (= reversed 0) (setq y p below 1)))
        (dec-id-match fix (slt (:c 0) p) (when (= reversed 0) (setq y p below 0)))
        (dec-id-match fix (sar p (:c n)) (when (and (= reversed 1) (= n (1- w))) (setq y p below 1))))
      (if (or (= y 0) (= below negative) (not (dec-id-same-p (dec-id-core x) (dec-id-core y))))
          0
          (let* ((n (dec-id-s x)) (top (ash 1 (logand (1- n) 63)))
                 (d (if (or (< n 3) (> n w)) 0
                        (if (= negative 1) (dec-id-divisor m s top top 1) (dec-id-divisor m s (1- top) top 0))))
                 (e (if (= (logxor negative reversed) 1) (dec-id-minus d) d)))
            (declare (type (unsigned-byte 8) n) (type (unsigned-byte 64) top d e))
            (if (or (= d 0) (>= (integer-length d) n))
                0
                (dec-id-make sdiv w (dec-id-fit v w (dec-id-core x) 1) (dec-id-k w e))))))))

(defun dec-id-bias (v x)
  "K where V is 2^K - 1 for a negative X and 0 for another, as the signed division by 2^K adds it; 0: it is none such"
  (declare (type (unsigned-byte 32) v x))
  (let ((w (dv-width v)))
    (declare (type (unsigned-byte 8) w))
    (block rules
      (dec-id-match v (shr (sar y (:c m)) (:c n))
        (when (and (dec-id-same-p x y) (< m w) (< 0 n w) (>= (+ m n 1) w))
          (return-from rules (- w n))))
      (dec-id-match v (and (sar y (:c m)) (:c n))
        (when (and (dec-id-same-p x y) (= m (1- w)) (/= (dec-id-pow2 (wrap 64 (1+ n))) 255))
          (return-from rules (dec-id-pow2 (wrap 64 (1+ n))))))
      (dec-id-match v (slt y (:c 0)) (when (dec-id-same-p x y) (return-from rules 1)))
      (dec-id-match v (select (slt y (:c 0)) (:c n) (:c 0))
        (when (and (dec-id-same-p x y) (/= (dec-id-pow2 (wrap 64 (1+ n))) 255))
          (return-from rules (dec-id-pow2 (wrap 64 (1+ n))))))
      0)))

(defun dec-id-below-zero (c)
  "the condition C asks for the sign of a value -> the value (0: it does not), 1 when it is true for a negative one"
  (declare (type (unsigned-byte 32) c))
  (block rules
    (dec-id-match c (slt x (:c 0)) (return-from rules (values x 1)))
    (dec-id-match c (sle (:c 0) x) (return-from rules (values x 0)))
    (dec-id-match c (lnot (slt x (:c 0))) (return-from rules (values x 0)))
    (values 0 0)))

(defun dec-id-plain-block-p (b)
  "has B one edge in and one out, and no effect in it?"
  (declare (type (unsigned-byte 32) b))
  (and (= (db-npreds b) 1) (= (db-end b) +dec-end-goto+)
       (let ((v (db-first b)) (plain t))
         (declare (type (unsigned-byte 32) v))
         (loop (when (= v 0) (return plain))
               (when (or (dec-op-effect-p (dv-op v)) (= (dv-op v) (dop phi))) (setq plain nil))
               (setq v (dv-next v))))))

(defun dec-id-choice (v)
  "V is P for a negative X and Q for another, by a select or by two ways into V's block -> X (0: it is none such), P, Q"
  (declare (type (unsigned-byte 32) v))
  (block rules
    (dec-id-match v (select c p q)
      (multiple-value-bind (x below) (dec-id-below-zero c)
        (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) below))
        (when (/= x 0) (return-from rules (if (= below 1) (values x p q) (values x q p))))))
    (when (and (= (dv-op v) (dop phi)) (= (dv-c v) 2))
      (let* ((here (dv-block v)) (e0 (de-from (db-preds here))) (e1 (de-from (1+ (db-preds here))))
             (v0 (dec-value-of (dec-arg v 0))) (v1 (dec-value-of (dec-arg v 1))) (top 0) (side 0))
        (declare (type (unsigned-byte 32) here e0 e1 v0 v1 top side))
        ;; the block that asks, and one that it may go through
        (cond ((and (dec-id-plain-block-p e1) (= (de-from (db-preds e1)) e0)) (setq top e0 side e1))
              ((and (dec-id-plain-block-p e0) (= (de-from (db-preds e0)) e1)) (setq top e1 side e0))
              ((and (dec-id-plain-block-p e0) (dec-id-plain-block-p e1)
                    (= (de-from (db-preds e0)) (de-from (db-preds e1))))
               (setq top (de-from (db-preds e0)) side e0)))
        (when (and (/= top 0) (= (db-end top) +dec-end-if+) (/= (db-s0 top) (db-s1 top)))
          (multiple-value-bind (x below) (dec-id-below-zero (dec-value-of (db-cond top)))
            (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) below))
            (when (/= x 0)
              ;; SIDE's operand is the negative one's iff the edge to it is the one of a negative X
              (let* ((mine (if (= side e0) v0 v1)) (other (if (= side e0) v1 v0)))
                (declare (type (unsigned-byte 32) mine other))
                (return-from rules
                  (if (= (if (= (db-s0 top) side) 1 0) below) (values x mine other) (values x other mine)))))))))
    (values 0 0 0)))

(defun dec-id-sdiv-pow2 (v)
  "V as the signed quotient of a power of two: the dividend rounded up to a multiple when negative, and shifted"
  (declare (type (unsigned-byte 32) v))
  (let ((w (dv-width v)))
    (declare (type (unsigned-byte 8) w))
    (flet ((quotient (x k)
             (declare (type (unsigned-byte 32) x) (type (unsigned-byte 64) k))
             (if (and (> k 0) (< k (1- w))) (dec-id-make sdiv w x (dec-id-k w (ash 1 (logand k 63)))) 0)))
      (block rules
        (dec-id-match v (sar (add x y) (:c k)) (when (= (dec-id-bias y x) k) (dec-id-give (quotient x k))))
        (dec-id-match v (sar y (:c k))
          (multiple-value-bind (x p q) (dec-id-choice y)
            (declare (type (unsigned-byte 32) x p q))
            (when (and (/= x 0) (dec-id-same-p q x))
              (dec-id-match p (add x1 (:c n))
                (when (and (dec-id-same-p x1 x) (< 0 k w) (= n (dec-id-mask (logand k 63))))
                  (dec-id-give (quotient x k)))))))
        (multiple-value-bind (x p q) (dec-id-choice v)
          (declare (type (unsigned-byte 32) x p q))
          (when (/= x 0)
            (dec-id-match q (sar x1 (:c k))
              (dec-id-match p (sar (add x2 (:c n)) (:c j))
                (when (and (= j k) (dec-id-same-p x1 x) (dec-id-same-p x2 x)
                           (< 0 k w) (= n (dec-id-mask (logand k 63))))
                  (dec-id-give (quotient x k)))))))
        ;; the shift, and 1 when a negative dividend had a bit that went out
        (dec-id-match v (add (sar x (:c k)) c)
          (flet ((lost (c0)
                   (declare (type (unsigned-byte 32) c0))
                   (let ((found nil))
                     (dec-id-match c0 (and (slt x1 (:c 0)) (ne (and x2 (:c n)) (:c 0)))
                       (when (and (dec-id-same-p x1 x) (dec-id-same-p x2 x) (< 0 k w) (= n (dec-id-mask (logand k 63))))
                         (setq found t)))
                     (dec-id-match c0 (land (slt x1 (:c 0)) (ne (and x2 (:c n)) (:c 0)))
                       (when (and (dec-id-same-p x1 x) (dec-id-same-p x2 x) (< 0 k w) (= n (dec-id-mask (logand k 63))))
                         (setq found t)))
                     found)))
            (when (lost (if (dec-id-is c zext) (dv-a c) c)) (dec-id-give (quotient x k)))))
        0))))

(defun dec-id-srem-phi (v)
  "V as the signed remainder of a power of two that two branches make: R = X & (2^K - 1); if X < 0 and R /= 0, R - 2^K"
  (declare (type (unsigned-byte 32) v))
  (let ((here (dv-block v)) (w (dv-width v)) (found 0))
    (declare (type (unsigned-byte 32) here found) (type (unsigned-byte 8) w))
    (when (and (= (dv-c v) 3) (= (db-npreds here) 3))
      (dotimes (i 3)
        (let* ((b3 (de-from (+ (db-preds here) i))) (less (dec-value-of (dec-arg v i))))
          (declare (type (unsigned-byte 32) b3 less))
          (when (and (= found 0) (dec-id-plain-block-p b3))
            (let* ((b2 (de-from (db-preds b3))) (b1 (if (= (db-npreds b2) 1) (de-from (db-preds b2)) 0))
                   (r0 (dec-value-of (dec-arg v (if (= i 0) 1 0)))) (r1 (dec-value-of (dec-arg v (if (= i 2) 1 2))))
                   (clean t))
              (declare (type (unsigned-byte 32) b2 b1 r0 r1))
              (let ((x (db-first b2)))
                (declare (type (unsigned-byte 32) x))
                (loop (when (= x 0) (return))
                      (when (dec-op-effect-p (dv-op x)) (setq clean nil))
                      (setq x (dv-next x))))
              (when (and (/= b1 0) clean (= (db-end b2) +dec-end-if+) (= (db-end b1) +dec-end-if+)
                         (dec-id-same-p r0 r1))
                (multiple-value-bind (x below) (dec-id-below-zero (dec-value-of (db-cond b1)))
                  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) below))
                  (when (and (/= x 0) (= (if (= below 1) (db-s0 b1) (db-s1 b1)) b2)
                             (= (if (= below 1) (db-s1 b1) (db-s0 b1)) here))
                    (dec-id-match less (add r (:c n))
                      (dec-id-match r (and x1 (:c m))
                        (let ((k (dec-id-pow2 (wrap 64 (1+ m)))) (c (dec-value-of (db-cond b2))) (right nil))
                          (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) c))
                          (dec-id-match c (eq r2 (:c 0))
                            (when (and (dec-id-same-p r2 r) (= (db-s0 b2) here) (= (db-s1 b2) b3)) (setq right t)))
                          (dec-id-match c (ne r2 (:c 0))
                            (when (and (dec-id-same-p r2 r) (= (db-s1 b2) here) (= (db-s0 b2) b3)) (setq right t)))
                          (when (and right (= found 0) (dec-id-same-p r r0) (dec-id-same-p x1 x) (< 0 k (1- w))
                                     (= (dec-id-cut w (+ n m 1)) 0))
                            (setq found (dec-id-make srem w x (dec-id-k w (ash 1 (logand k 63)))))))))))))))))
    found))

(defun dec-id-rem-of (v x base f)
  "V = X + BASE * F as the remainder of X, where BASE is the quotient of X and -F, 0: it is none"
  (declare (type (unsigned-byte 32) v x base) (type (unsigned-byte 64) f))
  (let* ((w (dv-width v)) (c (dec-id-cut w (dec-id-minus f))))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) c))
    (block rules
      (dec-id-match base (sdiv y (:c d))
        (when (and (= d c) (/= d 0) (dec-id-same-p x y))
          ;; the remainder has the dividend's sign, whatever the divisor's is
          (dec-id-give (dec-id-make srem w x (dec-id-k w (if (logbitp (1- w) d) (dec-id-minus d) d))))))
      (dec-id-match base (udiv y (:c d))
        (when (and (= d c) (/= d 0) (dec-id-same-p x y)) (dec-id-give (dec-id-make urem w x (dec-id-k w d)))))
      0)))

(defun dec-id-inverse (x)
  "the inverse of the odd X modulo 2^64, by Newton's iteration: each step doubles the right bits, 3 to start with"
  (declare (type (unsigned-byte 64) x))
  (let ((y x))
    (declare (type (unsigned-byte 64) y))
    (dotimes (i 5) (setq y (wrap 64 (* y (wrap 64 (- 2 (wrap 64 (* x y))))))))
    y))

(defun dec-id-divides (v x limit)
  "V asks X <= LIMIT; X = Y * I (rotated right by K) with LIMIT the greatest quotient of D = 2^K / I: then D divides Y"
  ;; [GRANLUND94] section 9: the product by the inverse is the quotient when D divides Y, and above it when not
  (declare (type (unsigned-byte 32) v x) (type (unsigned-byte 64) limit))
  (let ((w (dv-width x)) (k 0) (p x))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) k) (type (unsigned-byte 32) p))
    (block rules
      (when (> w 64) (return-from rules 0))
      (dec-id-match x (rol y (:c n)) (when (< 0 n w) (setq k (- w n) p y)))
      (dec-id-match p (mul y (:c i))
        (when (logbitp 0 i)
          (let* ((odd (dec-id-cut w (dec-id-inverse i))) (d (dec-id-cut w (ash odd (logand k 63)))))
            (declare (type (unsigned-byte 64) odd d))
            (when (and (> odd 1) (<= (+ (integer-length odd) k) w) (= limit (floor (dec-id-mask w) d)))
              (dec-id-give (dec-id-eq0 v (dv-width v) (dec-id-make urem w y (dec-id-k w d))))))))
      0)))

;;; ---- the rules of each operation -------------------------------------------------------------------------------

(defun dec-id-high-product (v)
  "V, a shift right of a product of 2 N bits by N or more, as the high half of the product of N bits; 0: it is none"
  (declare (type (unsigned-byte 32) v))
  (let* ((w (dv-width v)) (n (ash w -1)))
    (declare (type (unsigned-byte 8) w n))
    (block rules
      (when (or (< n 8) (not (dec-const-p (dv-b v)))) (return-from rules 0))
      (dec-id-match (dv-a v) (mul x y)
        (let* ((c (dv-imm (dv-b v))) (u (and (<= (dec-id-z x) n) (<= (dec-id-z y) n)))
               (s (and (<= (dec-id-s x) n) (<= (dec-id-s y) n))) (arith (dec-id-is v sar)))
          (declare (type (unsigned-byte 64) c))
          (when (and (or u s) (<= n c) (< c w))
            (let ((h (dec-id-new v (if u (dop mulhu) (dop mulhs)) n (dec-id-low v n x) (dec-id-low v n y))))
              (declare (type (unsigned-byte 32) h))
              (when (and (/= h 0) (> c n))
                (setq h (dec-id-new v (if arith (dop sar) (dop shr)) n h (dec-id-k n (- c n)))))
              (dec-id-give (dec-id-fit v w h (if arith 1 0)))))))
      0)))

(defun dec-id-carry (v x j)
  "bit J of X, a sum or a difference with more bits than its operands have, as a compare of V's width; 0: it is none"
  (declare (type (unsigned-byte 32) v x) (type (unsigned-byte 64) j))
  (let ((w (dv-width v)) (wx (dv-width x)))
    (declare (type (unsigned-byte 8) w wx))
    (block rules
      (when (>= j wx) (return-from rules 0))
      (dec-id-match x (sub p q)
        (when (and (<= (dec-id-z p) j) (<= (dec-id-z q) j)) (dec-id-give (dec-id-make ult w p q))))
      ;; p + ~q + 1 with a bit more: the borrow's complement
      (dec-id-match x (add (add p (zext (:is q (not r)))) (:c 1))
        (when (and (= (dv-width q) j) (<= (dec-id-z p) j))
          (dec-id-give (dec-id-make ule w (dec-id-fit v wx r 0) p))))
      (dec-id-match x (add p (:c n))
        (when (and (<= (dec-id-z p) j) (/= n 0) (< j 64) (<= n (ash 1 (logand j 63))))
          (dec-id-give (dec-id-make ule w (dec-id-k wx (- (ash 1 (logand j 63)) n)) p)))
        (when (and (<= (dec-id-z p) j) (/= n 0) (= j 64))
          (dec-id-give (dec-id-make ule w (dec-id-k wx (dec-id-minus n)) p))))
      (dec-id-match x (add p q)
        (when (and (<= (dec-id-z p) j) (<= (dec-id-z q) j) (< j 128) (dec-id-int-width-p (logand j 127))
                   (not (dec-const-p q)) (not (dec-id-is p add)) (not (dec-id-is q add)))
          (let ((p1 (dec-id-low v (logand j 127) p)))
            (declare (type (unsigned-byte 32) p1))
            (dec-id-give (dec-id-make ult w (dec-id-make add (logand j 127) p1 (dec-id-low v (logand j 127) q)) p1)))))
      0)))

(define-dec-id-rules dec-id-add "a sum"
  (dec-id-rule (add x (:c 0)) x)
  (dec-id-rule (add (add x (:c m)) (:c n)) (dec-id-plus v w x (wrap 64 (+ m n))))
  (dec-id-rule (add (:is x (stack)) (:c n))
    (dec-id-place v (dop stack) w (wrap 64 (+ (dv-imm x) (dec-id-int w n)))))
  (dec-id-rule (add (:is x (addr)) (:c n)) (dec-id-place v (dop addr) w (dec-id-cut w (wrap 64 (+ (dv-imm x) n)))))
  (dec-id-rule (add (add x (:is y (addr))) (:c n))
    (dec-id-make add w x (dec-id-place v (dop addr) w (dec-id-cut w (wrap 64 (+ (dv-imm y) n))))))
  (dec-id-rule (add (sub (:c m) x) (:c n)) (dec-id-make sub w (dec-id-k w (wrap 64 (+ m n))) x))
  (dec-id-rule (add (neg x) (:c n)) (dec-id-make sub w (dec-id-k w n) x))
  (dec-id-rule (add (not x) (:c n)) (dec-id-make sub w (dec-id-k w (wrap 64 (- n 1))) x))
  (dec-id-rule (add (add x (not y)) (:c n)) (dec-id-plus v w (dec-id-make sub w x y) (wrap 64 (- n 1))))
  (dec-id-rule (add (add x (sext (not y))) (:c n))
    (dec-id-plus v w (dec-id-make sub w x (dec-id-make sext w y)) (wrap 64 (- n 1))))
  (dec-id-rule (add (neg x) y) (dec-id-make sub w y x))
  (dec-id-rule (add (sub x y) y) x)
  ;; a constant goes to the outside, where the address of a field is read
  (dec-id-rule (add (:is p (add x (:c n))) y)
    :when (and (<= (dv-uses p) 1) (not (dec-const-p y))) (dec-id-plus v w (dec-id-make add w x y) n))
  (dec-id-give (dec-id-sdiv-pow2 v))
  (dec-id-rule (add (mulhs x (:c m)) x)           ; of an x that is not negative, by m - 2^w
    :when (and (logbitp (1- w) m) (< (dec-id-z x) w)) (dec-id-make mulhu w x (dec-id-k w m)))
  (dec-id-rule (add q fix) :when (dec-id-is fix slt) (dec-id-sdiv-of v q fix 0))
  (dec-id-rule (add x y)
    (multiple-value-bind (p f) (dec-id-multiple x)
      (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) f))
      (multiple-value-bind (q g) (dec-id-multiple y)
        (declare (type (unsigned-byte 32) q) (type (unsigned-byte 64) g))
        (if (dec-id-same-p p q)
            (dec-id-times v w p (wrap 64 (+ f g)))
            (dec-id-rem-of v x q g)))))
  (dec-id-rule (add (sub x y) z)                  ; x - q*5 as (x - q*4) - q and the like
    (multiple-value-bind (p f) (dec-id-multiple y)
      (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) f))
      (multiple-value-bind (q g) (dec-id-multiple z)
        (declare (type (unsigned-byte 32) q) (type (unsigned-byte 64) g))
        (if (dec-id-same-p p q) (dec-id-make sub w x (dec-id-times v w p (wrap 64 (- f g)))) 0)))))

(define-dec-id-rules dec-id-sub "a difference"
  (dec-id-rule (sub x (:c n)) (dec-id-plus v w x (dec-id-minus n)))
  (dec-id-rule (sub (:c 0) x) (dec-id-make neg w x))
  (dec-id-rule (sub (:ones) x) (dec-id-make not w x))
  (dec-id-rule (sub (:c 1) x) :when (dec-id-bool-p x) (dec-id-make lnot w x))
  (dec-id-rule (sub (add x y) x) y)
  (dec-id-rule (sub (sub x y) x) (dec-id-make neg w y))
  (dec-id-rule (sub x (add x y)) (dec-id-make neg w y))
  (dec-id-rule (sub x (sub x y)) y)
  (dec-id-rule (sub x (neg y)) (dec-id-make add w x y))
  (dec-id-rule (sub (:is x (addr)) (:is y (addr))) (dec-id-k w (wrap 64 (- (dv-imm x) (dv-imm y)))))
  (dec-id-rule (sub (:is x (stack)) (:is y (stack))) (dec-id-k w (wrap 64 (- (dv-imm x) (dv-imm y)))))
  (dec-id-rule (sub (:c n) (add x (:c m))) (dec-id-make sub w (dec-id-k w (wrap 64 (- n m))) x))
  (dec-id-rule (sub (:c n) (sub (:c m) x)) (dec-id-plus v w x (wrap 64 (- n m))))
  (dec-id-rule (sub (:c n) (not x)) (dec-id-plus v w x (wrap 64 (+ n 1))))
  ;; the signed remainder of 2^k: x less itself rounded to a multiple toward zero
  (dec-id-rule (sub x (and (add y c) (:c m)))
    :when (dec-id-same-p x y)
    (let ((k (dec-id-bias c x)))
      (declare (type (unsigned-byte 8) k))
      (if (and (< 0 k (1- w)) (= m (dec-id-cut w (dec-id-minus (ash 1 (logand k 63))))))
          (dec-id-make srem w x (dec-id-k w (ash 1 (logand k 63)))) 0)))
  (dec-id-rule (sub (and (add x c) (:c m)) c)
    (let ((k (dec-id-bias c x)))
      (declare (type (unsigned-byte 8) k))
      (if (and (< 0 k (1- w)) (= m (dec-id-mask k))) (dec-id-make srem w x (dec-id-k w (1+ m))) 0)))
  (dec-id-rule (sub q (sar x (:c n)))             ; the same as adding 1 for a negative x
    :when (and (= n (1- w)) (/= (dec-id-sfloor q) 0))
    (dec-id-sdiv-of v q (dec-id-make slt w x (dec-id-k w 0)) 0))
  (dec-id-rule (sub fix q) :when (dec-id-is fix sar) (dec-id-sdiv-of v q fix 1))
  (dec-id-rule (sub x y)
    (multiple-value-bind (p f) (dec-id-multiple x)
      (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) f))
      (multiple-value-bind (q g) (dec-id-multiple y)
        (declare (type (unsigned-byte 32) q) (type (unsigned-byte 64) g))
        (if (dec-id-same-p p q)
            (dec-id-times v w p (wrap 64 (- f g)))
            (dec-id-rem-of v x q (dec-id-minus g))))))
  (dec-id-rule (sub (sub x y) z)
    (multiple-value-bind (p f) (dec-id-multiple y)
      (declare (type (unsigned-byte 32) p) (type (unsigned-byte 64) f))
      (multiple-value-bind (q g) (dec-id-multiple z)
        (declare (type (unsigned-byte 32) q) (type (unsigned-byte 64) g))
        (if (dec-id-same-p p q) (dec-id-make sub w x (dec-id-times v w p (wrap 64 (+ f g)))) 0))))
  (dec-id-rule (sub (:is p (add x (:c n))) y) :when (<= (dv-uses p) 1) (dec-id-plus v w (dec-id-make sub w x y) n))
  (dec-id-rule (sub y (:is p (add x (:c n))))
    :when (<= (dv-uses p) 1) (dec-id-plus v w (dec-id-make sub w y x) (dec-id-minus n))))

(define-dec-id-rules dec-id-mul "a product, its high half, a quotient, a remainder"
  (dec-id-rule (mul (:is p (mul x (:c m))) (:c n)) (dec-id-times v w x (wrap 64 (* m n))))
  (dec-id-rule (mul (shl x (:c m)) (:c n)) :when (< m w) (dec-id-times v w x (wrap 64 (ash n (logand m 63)))))
  (dec-id-rule (mul (neg x) (:c n)) (dec-id-times v w x (dec-id-minus n)))
  (dec-id-rule (mul x (:c n))
    :when (or (< n 2) (= n (dec-id-mask w)) (/= (dec-id-pow2 n) 255)) (dec-id-times v w x n))
  (dec-id-rule (mulhu x (:c n))
    (let ((k (dec-id-pow2 n)))
      (declare (type (unsigned-byte 8) k))
      (cond ((< n 2) (dec-id-k w 0))
            ((/= k 255) (dec-id-make shr w x (dec-id-k w (- w k))))
            (t (dec-id-udiv-of v)))))
  (dec-id-rule (mulhs x (:c n))
    (let ((k (dec-id-pow2 n)))
      (declare (type (unsigned-byte 8) k))
      (cond ((= n 0) (dec-id-k w 0))
            ((and (/= k 255) (< 0 k (1- w))) (dec-id-make sar w x (dec-id-k w (- w k))))
            ((and (not (logbitp (1- w) n)) (< (dec-id-z x) w)) (dec-id-make mulhu w x (dec-id-k w n)))
            (t 0))))
  (dec-id-rule (udiv x (:c n))
    (let ((k (dec-id-pow2 n))) (declare (type (unsigned-byte 8) k))
      (if (= k 255) 0 (dec-id-make shr w x (dec-id-k w k)))))
  (dec-id-rule (udiv (shr x (:c k)) (:c n))
    :when (and (/= n 0) (< k w) (<= (+ k (integer-length n)) w))
    (dec-id-make udiv w x (dec-id-k w (ash n (logand k 63)))))
  (dec-id-rule (udiv (udiv x (:c m)) (:c n))
    :when (and (/= n 0) (/= m 0) (<= (+ (integer-length m) (integer-length n)) w))
    (dec-id-make udiv w x (dec-id-k w (wrap 64 (* m n)))))
  (dec-id-rule (urem x (:c n)) :when (/= (dec-id-pow2 n) 255) (dec-id-make and w x (dec-id-k w (1- n))))
  (dec-id-rule (sdiv x (:c 1)) x)
  (dec-id-rule (sdiv (sdiv x (:c m)) (:c n))
    :when (and (/= n 0) (/= m 0) (< (+ (integer-length m) (integer-length n)) w))
    (dec-id-make sdiv w x (dec-id-k w (wrap 64 (* m n)))))
  (dec-id-rule (srem x (:c 1)) (dec-id-k w 0)))

(define-dec-id-rules dec-id-neg "a negation, a complement"
  (dec-id-rule (neg (neg x)) x)
  (dec-id-rule (neg (sub x y)) (dec-id-make sub w y x))
  (dec-id-rule (neg (add x (:c n))) (dec-id-make sub w (dec-id-k w (dec-id-minus n)) x))
  (dec-id-rule (neg (not x)) (dec-id-plus v w x 1))
  (dec-id-rule (neg (mul x (:c n))) (dec-id-times v w x (dec-id-minus n)))
  (dec-id-rule (neg (sdiv x (:c n)))              ; but the one whose quotient or divisor has no negative
    :when (and (> n 1) (< n (dec-id-mask w)) (/= n (ash 1 (logand (1- w) 63))))
    (dec-id-make sdiv w x (dec-id-k w (dec-id-minus n))))
  (dec-id-rule (not x) :when (= w 1) (dec-id-make lnot w x))
  (dec-id-rule (not (not x)) x)
  (dec-id-rule (not (neg x)) (dec-id-plus v w x (dec-id-mask w)))
  (dec-id-rule (not (add x (:ones))) (dec-id-make neg w x))
  (dec-id-rule (not (sub (:c n) x)) (dec-id-plus v w x (wrap 64 (- -1 (sext 64 n)))))
  (dec-id-rule (not (xor x (:c n))) (dec-id-make xor w x (dec-id-k w (logxor n #xFFFFFFFFFFFFFFFF)))))

(defun dec-id-float-made-p (x)
  "does a float operation give X?"
  (declare (type (unsigned-byte 32) x))
  (dec-id-is x fadd fsub fmul fdiv fneg fabs fsqrt fma itof utof ftof))

(define-dec-id-rules dec-id-and "a conjunction"
  (dec-id-rule (and x (:c 0)) (dec-id-k w 0))
  (dec-id-rule (and x (:c n)) :when (= (logand n (dec-id-mask (dec-id-z x))) (dec-id-mask (dec-id-z x))) x)
  (dec-id-rule (and x (:c n)) :when (= (logand n (dec-id-mask (dec-id-z x))) 0) (dec-id-k w 0))
  (dec-id-rule (and (and x (:c m)) (:c n)) (dec-id-make and w x (dec-id-k w (logand m n))))
  (dec-id-rule (and (or x (:c m)) (:c n)) :when (= (logand m n) 0) (dec-id-make and w x (dec-id-k w n)))
  (dec-id-rule (and (xor x (:c m)) (:c n)) :when (= (logand m n) 0) (dec-id-make and w x (dec-id-k w n)))
  (dec-id-rule (and (shr x (:c j)) (:c 1)) (dec-id-carry v x j))
  (dec-id-rule (and x (:c 1)) (dec-id-carry v x 0))
  (dec-id-rule (and x (:c n)) :when (and (= n (dec-id-mask (1- w))) (dec-id-float-made-p x)) (dec-id-make fabs w x))
  (dec-id-rule (and x x) x)
  (dec-id-rule (and x (not x)) (dec-id-k w 0))
  (dec-id-rule (and (neg x) y) :when (dec-id-bool-p x)
    (dec-id-put v (dec-new-value (dop select) w x y (dec-id-k w 0) 0))))

(define-dec-id-rules dec-id-or "a disjunction"
  (dec-id-rule (or x (:c 0)) x)
  (dec-id-rule (or x (:ones)) (dec-id-k w #xFFFFFFFFFFFFFFFF))
  (dec-id-rule (or (or x (:c m)) (:c n)) (dec-id-make or w x (dec-id-k w (logior m n))))
  (dec-id-rule (or x x) x)
  (dec-id-rule (or x (not x)) (dec-id-k w #xFFFFFFFFFFFFFFFF))
  (dec-id-rule (or (shl x (:c m)) (shr x (:c n))) :when (and (< 0 m w) (= (+ m n) w))
    (dec-id-make rol w x (dec-id-k w m))))

(define-dec-id-rules dec-id-xor "an exclusive or"
  (dec-id-rule (xor x (:c 0)) x)
  (dec-id-rule (xor x (:ones)) (dec-id-make not w x))
  (dec-id-rule (xor x (:c 1)) :when (dec-id-bool-p x) (dec-id-make lnot w x))
  (dec-id-rule (xor (xor x (:c m)) (:c n)) (dec-id-make xor w x (dec-id-k w (logxor m n))))
  (dec-id-rule (xor (not x) (:c n)) (dec-id-make xor w x (dec-id-k w (logxor n #xFFFFFFFFFFFFFFFF))))
  (dec-id-rule (xor x (:c n))
    :when (and (= n (ash 1 (logand (1- w) 63))) (dec-id-float-made-p x)) (dec-id-make fneg w x))
  (dec-id-rule (xor x x) (dec-id-k w 0))
  (dec-id-rule (xor (xor x y) y) x)
  (dec-id-rule (xor x y) :when (and (dec-id-bool-p x) (dec-id-bool-p y)) (dec-id-make ne w x y)))

(define-dec-id-rules dec-id-both "two conditions, by the operations of bits or of truth: 0 and 1 both"
  (dec-id-rule (and (ule x y) (ne x y)) (dec-id-make ult w x y))
  (dec-id-rule (and (sle x y) (ne x y)) (dec-id-make slt w x y))
  (dec-id-rule (and (fle x y) (lnot (feq x y))) (dec-id-make flt w x y))
  (dec-id-rule (and (lnot (flt x y)) (lnot (funord x y))) (dec-id-make fle w y x))
  (dec-id-rule (and (lnot (fle x y)) (lnot (funord x y))) (dec-id-make flt w y x))
  (dec-id-rule (or (ult x y) (eq x y)) (dec-id-make ule w x y))
  (dec-id-rule (or (slt x y) (eq x y)) (dec-id-make sle w x y))
  (dec-id-rule (or (flt x y) (feq x y)) (dec-id-make fle w x y))
  ;; a compare that is also true of what has no order is another one's negation
  (dec-id-rule (or (flt x y) (funord x y)) (dec-id-make lnot w (dec-id-make fle w y x)))
  (dec-id-rule (or (fle x y) (funord x y)) (dec-id-make lnot w (dec-id-make flt w y x))))

(defun dec-id-both-of (v)
  "DEC-ID-BOTH of V, a logical operation too, whose operands need not commute there but have no effect"
  (declare (type (unsigned-byte 32) v))
  (let ((op (dv-op v)) (r 0))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) r))
    (dec-id-case op (land (setf (dv-op v) (dop and))) (lor (setf (dv-op v) (dop or))))
    (setq r (dec-id-both v))
    (setf (dv-op v) op)
    r))

(define-dec-id-rules dec-id-shl "a shift left, a rotation"
  (dec-id-rule (shl x (:c 0)) x)
  (dec-id-rule (rol x (:c 0)) x)
  (dec-id-rule (shl (shl x (:c m)) (:c n))
    :when (and (< m w) (< n w)) (if (< (+ m n) w) (dec-id-make shl w x (dec-id-k w (+ m n))) (dec-id-k w 0)))
  (dec-id-rule (shl (shr x (:c n)) (:c n1)) :when (and (= n n1) (< n w))
    (dec-id-make and w x (dec-id-k w (wrap 64 (ash #xFFFFFFFFFFFFFFFF (logand n 63))))))
  (dec-id-rule (shl (sar x (:c n)) (:c n1)) :when (and (= n n1) (< n w))
    (dec-id-make and w x (dec-id-k w (wrap 64 (ash #xFFFFFFFFFFFFFFFF (logand n 63))))))
  (dec-id-rule (shl (mul x (:c m)) (:c n)) :when (< n w) (dec-id-times v w x (wrap 64 (ash m (logand n 63))))))

(define-dec-id-rules dec-id-shr "a shift right of an unsigned number"
  (dec-id-rule (shr x (:c 0)) x)
  (dec-id-rule (shr x (:c n)) :when (and (< n w) (<= (dec-id-z x) n)) (dec-id-k w 0))
  (dec-id-rule (shr x (:c n)) :when (and (> w 1) (= n (1- w)))
    (dec-id-make slt w x (dec-id-k w 0)))
  (dec-id-rule (shr (shr x (:c m)) (:c n))
    :when (and (< m w) (< n w)) (if (< (+ m n) w) (dec-id-make shr w x (dec-id-k w (+ m n))) (dec-id-k w 0)))
  ;; a field: out of the register at the top, and down
  (dec-id-rule (shr (shl x (:c m)) (:c n)) :when (and (< m w) (< n w))
    (let ((width (- w n)))
      (declare (type (unsigned-byte 8) width))
      (cond ((and (= m n) (dec-id-int-width-p width)) (dec-id-make zext w (dec-id-low v width x)))
            ((<= m n) (dec-id-make and w (if (= m n) x (dec-id-make shr w x (dec-id-k w (- n m))))
                                   (dec-id-k w (dec-id-mask width))))
            (t (dec-id-make and w (dec-id-make shl w x (dec-id-k w (- m n))) (dec-id-k w (dec-id-mask width)))))))
  (dec-id-rule (shr (clz x) (:c n)) :when (and (< n 8) (= (dv-width x) (ash 1 (logand n 7)))) (dec-id-eq0 v w x))
  (dec-id-rule (shr (udiv x (:c d)) (:c n)) :when (and (/= d 0) (< n w) (<= (+ n (integer-length d)) w))
    (dec-id-make udiv w x (dec-id-k w (ash d (logand n 63)))))
  (dec-id-rule (shr x (:c n)) :when (and (< n w) (= (dec-id-z v) 1)) (dec-id-carry v x n))
  (dec-id-give (dec-id-udiv-of v))
  (dec-id-give (dec-id-high-product v)))

(define-dec-id-rules dec-id-sar "a shift right of a signed number"
  (dec-id-rule (sar x (:c 0)) x)
  (dec-id-rule (sar x _) :when (= (dec-id-s x) 1) x)
  (dec-id-rule (sar (sar x (:c m)) (:c n))
    :when (and (< m w) (< n w)) (dec-id-make sar w x (dec-id-k w (min (1- w) (+ m n)))))
  (dec-id-rule (sar (shl x (:c m)) (:c n)) :when (and (< 0 m w) (< n w) (dec-id-int-width-p (- w m)))
    (let ((y (dec-id-make sext w (dec-id-low v (- w m) x))))
      (declare (type (unsigned-byte 32) y))
      (cond ((= m n) y)
            ((< m n) (dec-id-make sar w y (dec-id-k w (- n m))))
            (t (dec-id-make shl w y (dec-id-k w (- m n)))))))
  (dec-id-give (dec-id-sdiv-pow2 v))
  (dec-id-rule (sar x n) :when (< (dec-id-z x) w) (dec-id-make shr w x n))
  (dec-id-give (dec-id-high-product v)))

(define-dec-id-rules dec-id-ext "a value cut or made wider, and the parts of one"
  (dec-id-rule (copy x) x)
  (dec-id-rule (trunc x) :when (= (dv-width x) w) x)
  (dec-id-rule (zext x) :when (= (dv-width x) w) x)
  (dec-id-rule (sext x) :when (= (dv-width x) w) x)
  ;; a condition is 0 or 1 at any width
  (when (dec-id-is v trunc zext sext)
    (let ((x (dv-a v)))
      (declare (type (unsigned-byte 32) x))
      (when (and (dec-op-bool-p (dv-op x)) (> w 0))
        (let ((y (dec-id-new v (dv-op x) w (dv-a x) (dv-b x))))
          (declare (type (unsigned-byte 32) y))
          (dec-id-give (if (and (dec-id-is v sext) (= (dv-width x) 1)) (dec-id-make neg w y) y))))))
  (dec-id-rule (trunc (trunc x)) (dec-id-low v w x))
  (dec-id-rule (trunc (zext x)) (if (< (dv-width x) w) (dec-id-make zext w x) (dec-id-low v w x)))
  (dec-id-rule (trunc (sext x)) (if (< (dv-width x) w) (dec-id-make sext w x) (dec-id-low v w x)))
  (dec-id-rule (trunc (:is x (addr))) (dec-id-place v (dop addr) w (dec-id-cut w (dv-imm x))))
  (dec-id-rule (trunc (:is x (stack))) (dec-id-place v (dop stack) w (dv-imm x)))
  (dec-id-rule (trunc (and x (:c n))) :when (= (dec-id-cut w n) (dec-id-mask w)) (dec-id-low v w x))
  (dec-id-rule (trunc (or x (:c n))) :when (= (dec-id-cut w n) 0) (dec-id-low v w x))
  (dec-id-rule (trunc (xor x (:c n))) :when (= (dec-id-cut w n) 0) (dec-id-low v w x))
  (dec-id-rule (trunc (shr x (:c n))) :when (= w 1) (dec-id-carry v x n))
  (dec-id-rule (trunc (:is y (shr x (:c n))))     ; the bits that come in are not in the cut
    :when (and (<= (+ n w) (dv-width x)) (= (dec-id-z x) (dv-width x)) (< (dec-id-s x) (dv-width x)))
    (dec-id-low v w (dec-id-make sar (dv-width x) x (dec-id-k (dv-width x) n))))
  (dec-id-rule (trunc (shr (concat x y) (:c n)))
    (cond ((and (>= n (dv-width y)) (<= (- n (dv-width y)) 255) (<= (+ (- n (dv-width y)) w) (dv-width x)))
           (dec-id-low v w (dec-id-make shr (dv-width x) x (dec-id-k (dv-width x) (- n (dv-width y))))))
          ((<= (+ n w) (dv-width y)) (dec-id-low v w (dec-id-make shr (dv-width y) y (dec-id-k (dv-width y) n))))
          (t 0)))
  (dec-id-rule (trunc (concat x y)) :when (<= w (dv-width y)) (dec-id-low v w y))
  (dec-id-rule (zext (zext x)) (dec-id-make zext w x))
  (dec-id-rule (zext x) :when (= (dec-id-z x) 0) (dec-id-k w 0))
  (dec-id-rule (zext (trunc x)) :when (<= (dec-id-z x) (dv-width (dv-a v))) (dec-id-fit v w x 0))
  (dec-id-rule (zext (trunc x)) :when (and (= (dv-width (dv-a v)) 1) (>= (dv-width x) w))
    (dec-id-make and w (dec-id-low v w x) (dec-id-k w 1)))
  (dec-id-rule (sext (sext x)) (dec-id-make sext w x))
  (dec-id-rule (sext (zext x)) (dec-id-make zext w x))
  (dec-id-rule (sext (trunc x)) :when (<= (dec-id-s x) (dv-width (dv-a v))) (dec-id-fit v w x 1))
  (dec-id-rule (bits x (:c n)) :when (and (< n (dv-width x)) (<= (+ n w) (dv-width x)))
    (cond ((= n 0) (dec-id-low v w x))
          ((<= (dec-id-z x) n) (dec-id-k w 0))
          (t (dec-id-low v w (dec-id-make shr (dv-width x) x (dec-id-k (dv-width x) n))))))
  (dec-id-rule (concat (:c 0) y) (dec-id-make zext w y))
  (dec-id-rule (concat (trunc (shr x (:c n))) (:is y (trunc x)))
    :when (and (= (dv-width x) w) (= n (dv-width y))) x)
  (dec-id-rule (concat (sar y (:c n)) y) :when (= n (1- (dv-width y))) (dec-id-make sext w y)))

;;; compares. OP is V's; the width of the operands is theirs

(defun dec-id-invert (at w c)
  "the condition C negated, with W bits before AT, where another compare says it; 0: none does"
  (declare (type (unsigned-byte 32) at c) (type (unsigned-byte 8) w))
  (dec-id-case (dv-op c)
    (eq (dec-id-new at (dop ne) w (dv-a c) (dv-b c)))
    (ne (dec-id-new at (dop eq) w (dv-a c) (dv-b c)))
    (slt (dec-id-new at (dop sle) w (dv-b c) (dv-a c)))
    (sle (dec-id-new at (dop slt) w (dv-b c) (dv-a c)))
    (ult (dec-id-new at (dop ule) w (dv-b c) (dv-a c)))
    (ule (dec-id-new at (dop ult) w (dv-b c) (dv-a c)))
    (lnot (dec-id-ne0 at w (dv-a c)))
    (otherwise 0)))

(defun dec-id-was-wide-p (v n)
  "is an operand of V one of at most N bits that was made wider, and each of the others that or known to fit in N bits?"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) n))
  (let ((one nil) (all t))
    (loop for k of-type (unsigned-byte 32) from (if (dec-id-is v select) 1 0) below (dec-nargs v)
          do (let ((x (dec-value-of (dec-arg v k))))
               (declare (type (unsigned-byte 32) x))
               (cond ((and (dec-id-is x zext sext) (<= (dv-width (dv-a x)) n)) (setq one t))
                     ((not (or (<= (dec-id-s x) n) (<= (dec-id-z x) n))) (setq all nil)))))
    (and one all)))

(defun dec-id-compare-narrow (v)
  "the compare V of two values that were made wider, of what they were before"
  (declare (type (unsigned-byte 32) v))
  (let* ((a (dv-a v)) (b (dv-b v)) (w (dv-width a)) (op (dv-op v)) (ext (if (dec-id-is a zext sext) a b))
         (k (if (dec-id-is ext zext sext) (dv-width (dv-a ext)) 0))
         (unsigned-op (dec-id-case op (slt (dop ult)) (sle (dop ule)) (otherwise op))))
    (declare (type (unsigned-byte 32) a b ext) (type (unsigned-byte 8) w op k unsigned-op))
    (flet ((same-kind (x)
             (declare (type (unsigned-byte 32) x))
             (or (= x ext)
                 (dec-const-p x)
                 (and (= (dv-op x) (dv-op ext)) (= (dv-width (dv-a x)) k))))
           (narrow (n op1) (declare (type (unsigned-byte 8) n op1))
             (dec-id-new v op1 (dv-width v) (dec-id-low v n a) (dec-id-low v n b))))
      (cond
        ((and (> k 1) (same-kind a) (same-kind b) (dec-id-is ext zext) (<= (dec-id-z a) k) (<= (dec-id-z b) k))
         (narrow k unsigned-op))
        ((and (> k 1) (same-kind a) (same-kind b) (dec-id-is ext sext) (<= (dec-id-s a) k) (<= (dec-id-s b) k))
         (narrow k op))
        ((> w 32)
         (let ((n (if (and (> w 64) (or (> (min (dec-id-s a) (dec-id-z a)) 32) (> (min (dec-id-s b) (dec-id-z b)) 32)))
                      64 32)))
           (declare (type (unsigned-byte 8) n))
           (cond ((not (dec-id-was-wide-p v n)) 0)
                 ((and (<= (dec-id-s a) n) (<= (dec-id-s b) n)) (narrow n op))
                 ((and (<= (dec-id-z a) n) (<= (dec-id-z b) n)) (narrow n unsigned-op))
                 (t 0))))
        (t 0)))))

(defun dec-id-low-of-p (x y)
  "is X the low bits of Y? One operation deep"
  (declare (type (unsigned-byte 32) x y))
  (let ((n (dv-width x)))
    (declare (type (unsigned-byte 8) n))
    (flet ((low (p q)
             (declare (type (unsigned-byte 32) p q))
             (cond ((and (dec-const-p p) (dec-const-p q)) (= (dv-imm p) (dec-id-cut n (dv-imm q))))
                   ((dec-id-is q sext zext)
                    (or (dec-id-same-p p (dv-a q))
                        (and (dec-id-is p sext zext trunc) (= (dv-op p) (dv-op q)) (dec-id-same-p (dv-a p) (dv-a q)))))
                   (t (and (dec-id-is p trunc) (dec-id-same-p (dv-a p) q))))))
      (or (low x y)
          (and (dec-id-is x add sub) (= (dv-op x) (dv-op y)) (low (dv-a x) (dv-a y)) (low (dv-b x) (dv-b y)))
          ;; x - c is written x + -c at a width that holds -c
          (and (dec-id-is x add) (dec-id-is y sub) (dec-const-p (dv-b x)) (low (dv-a x) (dv-a y))
               (dec-id-is (dv-b y) sext) (dec-const-p (dv-a (dv-b y)))
               (= (dv-imm (dv-b x)) (dec-id-cut n (dec-id-minus (dv-imm (dv-a (dv-b y)))))))))))

(defun dec-id-less (v sign over op)
  "V, which asks if SIGN (the sign of a difference) and OVER (that it overflowed) differ, as the compare OP; 0: it is
   none"
  (declare (type (unsigned-byte 32) v sign over) (type (unsigned-byte 8) op))
  (let ((w (dv-width v)))
    (declare (type (unsigned-byte 8) w))
    (block rules
      (dec-id-match sign (slt d (:c 0))
        ;; the overflow as the sign of (a ^ b) & (a ^ (a - b))
        (dec-id-match over (slt (and (xor a b) (xor a d1)) (:c 0))
          (when (and (dec-id-same-p d d1)
                     (or (and (dec-id-is d sub) (dec-id-same-p (dv-a d) a) (dec-id-same-p (dv-b d) b))
                         (and (dec-id-is d add) (dec-const-p b) (dec-const-p (dv-b d)) (dec-id-same-p (dv-a d) a)
                              (= (dv-imm (dv-b d)) (dec-id-cut (dv-width b) (dec-id-minus (dv-imm b)))))))
            (dec-id-give (if (= op (dop slt)) (dec-id-make slt w a b) (dec-id-make sle w b a)))))
        ;; or as a wider difference that the register's bits do not give: that one's sign is right
        (dec-id-match over (ne (sext d1) wide)
          (when (and (dec-id-same-p d d1) (<= (dec-id-s wide) (1+ (dv-width d))) (dec-id-low-of-p d wide))
            (let ((zero (dec-id-k (dv-width wide) 0)))
              (declare (type (unsigned-byte 32) zero))
              (dec-id-give (if (= op (dop slt)) (dec-id-make slt w wide zero) (dec-id-make sle w zero wide)))))))
      0)))

(define-dec-id-rules dec-id-equal "== and !="
  (let* ((op (dv-op v)) (ne (= op (dop ne))) (a (dv-a v)) (b (dv-b v)) (wa (dv-width a)))
    (declare (type (unsigned-byte 8) op wa) (type (unsigned-byte 32) a b))
    (when (dec-id-same-p a b) (dec-id-give (dec-id-k w (if ne 0 1))))
    (dec-id-give (dec-id-compare-narrow v))
    (when (and (<= wa 64) (dec-const-p b))
      (let ((c (dv-imm b)))
        (declare (type (unsigned-byte 64) c))
        (flet ((to (x n)
                 (declare (type (unsigned-byte 32) x) (type (unsigned-byte 64) n))
                 (dec-id-new v op w x (dec-id-k wa n))))
          (when (dec-id-bool-p a)
            (dec-id-give (cond ((> c 1) (dec-id-k w (if ne 1 0)))
                               ((= (if ne 1 0) c) (dec-id-make lnot w a))
                               (t (dec-id-fit v w a 0)))))
          ;; a constant that the value's known bits cannot make
          (when (or (/= (logandc2 c (dec-id-mask (dec-id-z a))) 0) (> (dec-id-const-s wa c) (dec-id-s a)))
            (dec-id-give (dec-id-k w (if ne 1 0))))
          (dec-id-match a (neg x) (dec-id-give (to x (dec-id-minus c))))
          (dec-id-match a (not x) (dec-id-give (to x (logxor c #xFFFFFFFFFFFFFFFF))))
          (dec-id-match a (add x (:c n)) (dec-id-give (to x (wrap 64 (- c n)))))
          (dec-id-match a (sub (:c n) x) (dec-id-give (to x (wrap 64 (- n c)))))
          (dec-id-match a (xor x (:c n)) (dec-id-give (to x (logxor c n))))
          (dec-id-match a (and x (:c n))
            (when (and (/= c 0) (= c n) (/= (dec-id-pow2 n) 255))
              (dec-id-give (dec-id-new v (if ne (dop eq) (dop ne)) w a (dec-id-k wa 0))))
            (when (and (= c 0) (> wa 1) (= n (ash 1 (logand (1- wa) 63))))
              (dec-id-give (if ne (dec-id-make slt w x (dec-id-k wa 0)) (dec-id-make sle w (dec-id-k wa 0) x)))))
          (when (= c 0)
            (dec-id-match a (sub x y) (dec-id-give (dec-id-new v op w x y)))
            (dec-id-match a (xor x y) (dec-id-give (dec-id-new v op w x y)))
            (dec-id-match a (or (neg x) x) (dec-id-give (to x 0)))))))
    (unless (dec-const-p b)
      (dec-id-match v (eq (add x y) x) (dec-id-give (dec-id-make eq w y (dec-id-k wa 0))))
      (dec-id-match v (ne (add x y) x) (dec-id-give (dec-id-make ne w y (dec-id-k wa 0))))
      (when (and (dec-id-bool-p a) (dec-id-bool-p b))
        (dec-id-give (dec-id-less v a b (if ne (dop slt) (dop sle))))
        (dec-id-give (dec-id-less v b a (if ne (dop slt) (dop sle))))))))

(define-dec-id-rules dec-id-signed-compare "< and <= of signed numbers"
  (let* ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)) (wa (dv-width a)) (sign (ash 1 (logand (1- wa) 63))))
    (declare (type (unsigned-byte 8) op wa) (type (unsigned-byte 32) a b) (type (unsigned-byte 64) sign))
    (when (dec-id-same-p a b) (dec-id-give (dec-id-k w (if (= op (dop slt)) 0 1))))
    (dec-id-give (dec-id-compare-narrow v))
    (flet ((zero () (dec-id-k wa 0)))
      (when (> wa 64)
        ;; the sign of a difference that has room for it
        (dec-id-match v (slt (sub x y) (:c 0))
          (when (and (< (dec-id-s x) wa) (< (dec-id-s y) wa)) (dec-id-give (dec-id-make slt w x y))))
        (dec-id-match v (sle (:c 0) (sub x y))
          (when (and (< (dec-id-s x) wa) (< (dec-id-s y) wa)) (dec-id-give (dec-id-make sle w y x))))
        (return-from rules 0))
      (when (<= wa 1) (return-from rules 0))
      (dec-id-rule (slt x (:c 1)) (dec-id-make sle w x (zero)))
      (dec-id-rule (slt (:ones) x) (dec-id-make sle w (zero) x))
      (dec-id-rule (sle x (:ones)) (dec-id-make slt w x (zero)))
      (dec-id-rule (sle (:c 1) x) (dec-id-make slt w (zero) x))
      (dec-id-rule (slt x (:c 0)) :when (< (dec-id-z x) wa) (dec-id-k w 0))
      (dec-id-rule (sle (:c 0) x) :when (< (dec-id-z x) wa) (dec-id-k w 1))
      (dec-id-rule (slt (not x) (:c 0)) (dec-id-make sle w (zero) x))
      (dec-id-rule (sle (:c 0) (not x)) (dec-id-make slt w x (zero)))
      (dec-id-rule (slt (sar x (:c n)) (:c 0)) :when (< n wa) (dec-id-make slt w x (zero)))
      (dec-id-rule (sle (:c 0) (sar x (:c n))) :when (< n wa) (dec-id-make sle w (zero) x))
      (dec-id-rule (slt (add x (:c n)) (:c 0))
        :when (and (< (dec-id-s x) wa) (/= n sign) (< (dec-id-const-s wa n) wa))
        (dec-id-make slt w x (dec-id-k wa (dec-id-minus n))))
      (dec-id-rule (slt (sub x y) (:c 0)) :when (and (< (dec-id-s x) wa) (< (dec-id-s y) wa)) (dec-id-make slt w x y))
      (dec-id-rule (sle (:c 0) (sub x y)) :when (and (< (dec-id-s x) wa) (< (dec-id-s y) wa)) (dec-id-make sle w y x))
      (dec-id-rule (slt (or (neg x) x) (:c 0)) (dec-id-make ne w x (zero)))
      (dec-id-rule (sle (:c 0) (or (neg x) x)) (dec-id-make eq w x (zero)))
      (dec-id-rule (slt (and (not x) (add x (:ones))) (:c 0)) (dec-id-make eq w x (zero)))
      (dec-id-rule (slt (:is y (xor p q)) (:c 0))   ; the two signs differ
        :when (or (dec-id-is p and) (dec-id-is q and))
        (let ((s (dec-id-make slt w p (zero))) (o (dec-id-make slt w q (zero))))
          (declare (type (unsigned-byte 32) s o))
          (if (or (= s 0) (= o 0)) 0 (dec-id-less v s o (dop slt)))))
      ;; the sign of a product by a constant that has room for it, as the divisions ask for it
      (dec-id-rule (slt y (:c 0))
        (multiple-value-bind (x m negative s) (dec-id-sfloor y)
          (declare (type (unsigned-byte 32) x) (type (unsigned-byte 72) m) (type (unsigned-byte 8) negative s)
                   (ignore s))
          (cond ((or (= x 0) (= m 0)) 0)
                ((= negative 1) (dec-id-make slt w (dec-id-k (dv-width x) 0) x))
                (t (dec-id-make slt w x (dec-id-k (dv-width x) 0))))))
      (dec-id-rule (slt (mul x (:c n)) (:c 0))
        (let ((size (if (logtest n sign) (dec-id-cut wa (dec-id-minus n)) n)))
          (declare (type (unsigned-byte 64) size))
          (cond ((or (= n 0) (> (+ (integer-length size) (dec-id-s x)) wa)) 0)
                ((= size n) (dec-id-make slt w x (zero)))
                (t (dec-id-make slt w (zero) x))))))))

(define-dec-id-rules dec-id-unsigned-compare "< and <= of unsigned numbers"
  (let* ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)) (wa (dv-width a)))
    (declare (type (unsigned-byte 8) op wa) (type (unsigned-byte 32) a b))
    (when (dec-id-same-p a b) (dec-id-give (dec-id-k w (if (= op (dop ult)) 0 1))))
    (dec-id-give (dec-id-compare-narrow v))
    (when (> wa 64) (return-from rules 0))
    (dec-id-rule (ult _ (:c 0)) (dec-id-k w 0))
    (dec-id-rule (ule (:c 0) _) (dec-id-k w 1))
    (dec-id-rule (ult x (:c 1)) (dec-id-eq0 v w x))
    (dec-id-rule (ule x (:c 0)) (dec-id-eq0 v w x))
    (dec-id-rule (ult (:c 0) x) (dec-id-ne0 v w x))
    (dec-id-rule (ule (:c 1) x) (dec-id-ne0 v w x))
    (dec-id-rule (ule _ (:ones)) (dec-id-k w 1))
    (dec-id-rule (ult (:ones) _) (dec-id-k w 0))
    (dec-id-rule (ult x (:c n)) :when (> n (dec-id-mask (dec-id-z x))) (dec-id-k w 1))
    (dec-id-rule (ule x (:c n)) :when (>= n (dec-id-mask (dec-id-z x))) (dec-id-k w 1))
    (dec-id-rule (ule x (:c n)) (dec-id-divides v x n))
    (dec-id-rule (ult x (:c n)) (dec-id-divides v x (1- n)))
    (dec-id-rule (ult (:c n) x) (dec-id-make lnot w (dec-id-divides v x n)))
    (dec-id-rule (ule (:c n) x) (dec-id-make lnot w (dec-id-divides v x (1- n))))
    ;; a difference is above what it was taken from when it borrowed; a sum is below when it carried
    (dec-id-rule (ult x (sub x y)) (dec-id-make ult w x y))
    (dec-id-rule (ule (sub x y) x) (dec-id-make ule w y x))
    (dec-id-rule (ult x (add x (:c n))) :when (/= n 0) (dec-id-make ult w x (dec-id-k wa (dec-id-minus n))))
    (dec-id-rule (ule x (add x (:c n))) :when (/= n 0) (dec-id-make ult w x (dec-id-k wa (dec-id-minus n))))
    (dec-id-rule (ult (add x (:c n)) x) :when (/= n 0) (dec-id-make ule w (dec-id-k wa (dec-id-minus n)) x))
    (dec-id-rule (ule (add x (:c n)) x) :when (/= n 0) (dec-id-make ule w (dec-id-k wa (dec-id-minus n)) x))
    (dec-id-rule (ult (add x (:c n)) (:c m))
      :when (and (/= n 0) (= n m)) (dec-id-make ule w (dec-id-k wa (dec-id-minus n)) x))))

(define-dec-id-rules dec-id-lnot "a condition negated, and a choice"
  (dec-id-rule (lnot (:c n)) (dec-id-k w (if (= n 0) 1 0)))
  (dec-id-rule (lnot x) (dec-id-invert v w x))
  (dec-id-rule (lnot (zext x)) (dec-id-make lnot w x))
  (dec-id-rule (lnot (sext x)) (dec-id-make lnot w x))
  (dec-id-rule (lnot x) :when (not (dec-id-bool-p x)) (dec-id-eq0 v w x))
  (dec-id-rule (select (:c n) x y) (if (= n 0) y x))
  (dec-id-rule (select _ x x) x)
  (dec-id-rule (select c (:c 1) (:c 0)) (dec-id-ne0 v w c))
  (dec-id-rule (select c (:c 0) (:c 1)) (dec-id-eq0 v w c))
  (dec-id-rule (select (lnot c) x y) (dec-id-put v (dec-new-value (dop select) w c y x 0)))
  (dec-id-rule (select (zext c) x y) (dec-id-put v (dec-new-value (dop select) w c x y 0)))
  (dec-id-rule (select (sext c) x y) (dec-id-put v (dec-new-value (dop select) w c x y 0)))
  (when (dec-id-is v select) (dec-id-give (dec-id-sdiv-pow2 v))))

(define-dec-id-rules dec-id-float "the signs of floats"
  (dec-id-rule (fneg (fneg x)) x)
  (dec-id-rule (fabs (fneg x)) (dec-id-make fabs w x))
  (dec-id-rule (fabs (fabs x)) (dv-a v))
  (dec-id-rule (fsub x (fneg y)) (dec-id-make fadd w x y))
  (dec-id-rule (fadd x (fneg y)) (dec-id-make fsub w x y))
  (dec-id-rule (fmul (fneg x) (fneg y)) (dec-id-make fmul w x y)))

(define-dec-id-rules dec-id-phi "a phi that chooses nothing, and the divisions that a branch makes"
  (let ((x 0) (one t))
    (declare (type (unsigned-byte 32) x))
    (dotimes (i (dv-c v))
      (let ((y (dec-arg v i)))
        (declare (type (unsigned-byte 32) y))
        (cond ((= y v)) ((= x 0) (setq x y))
              ((not (or (= x y) (and (dec-const-p x) (dec-id-same-p x y)))) (setq one nil)))))
    (when (and one (/= x 0) (/= (dv-op x) (dop undef))) (dec-id-give x)))
  (when (<= w 64)
    (dec-id-give (dec-id-sdiv-pow2 v))
    (dec-id-give (dec-id-srem-phi v))))

(define-dec-id-rules dec-id-wide "the rules that hold where a constant has fewer bits than the value"
  (dec-id-rule (add x (:c 0)) x)
  (dec-id-rule (add (add x (:c m)) (:c n)) :when (< (+ m n) (ash 1 64)) (dec-id-make add w x (dec-id-k w (+ m n))))
  (dec-id-rule (add (add x (sext (not y))) (:c 1)) (dec-id-make sub w x (dec-id-make sext w y)))
  (dec-id-rule (add (add x (sext (:is y (:c n)))) (:c 1))
    (dec-id-make sub w x (dec-id-make sext w (dec-id-k (dv-width y) (logxor n #xFFFFFFFFFFFFFFFF)))))
  (dec-id-rule (shr x (:c 0)) x)
  (dec-id-rule (sar x (:c 0)) x)
  (dec-id-rule (or x (:c 0)) x)
  (dec-id-rule (xor x (:c 0)) x)
  (dec-id-rule (shl x (:c 0)) x)
  (when (dec-id-is v shr sar) (dec-id-give (dec-id-high-product v)))
  (dec-id-rule (and (shr x (:c j)) (:c 1)) (dec-id-carry v x j))
  (when (and (dec-id-is v shr) (dec-const-p (dv-b v)) (<= (dec-id-z v) 1))
    (dec-id-give (dec-id-carry v (dv-a v) (dv-imm (dv-b v)))))
  (when (dec-id-is v zext sext concat copy bits) (dec-id-give (dec-id-ext v)))
  (when (dec-id-is v phi) (dec-id-give (dec-id-phi v))))

;;; ---- constants -------------------------------------------------------------------------------------------------

(defun dec-id-fold (v)
  "the constant that V, a pure operation of constants, is; 0: it is none, or one that the vocabulary does not define"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (w (dv-width v)) (n (aref *dec-op-args* op)) (wa (dv-width (dv-a v))) (ok t) (r 0))
    (declare (type (unsigned-byte 8) op w n wa) (type (unsigned-byte 64) r))
    (if (or (= n 0) (> n 2) (dec-op-effect-p op) (> wa 64) (not (dec-const-p (dv-a v)))
            (and (= n 2) (not (dec-const-p (dv-b v)))))
        0
        (let* ((a (dv-imm (dv-a v))) (b (if (= n 2) (dv-imm (dv-b v)) 0)) (sa (dec-id-int wa a)) (sb (dec-id-int wa b)))
          (declare (type (unsigned-byte 64) a b) (type (signed-byte 64) sa sb))
          (when (and (> w 64) (not (dec-id-is v zext sext))) (setq ok nil))
          (when ok
            (flet ((truth (x) (if x 1 0))
                   (count-ok () (< b w)))
              (dec-id-case op
                ((copy trunc zext) (setq r a))
                (sext (if (and (> w 64) (< sa 0)) (setq ok nil) (setq r (wrap 64 sa))))
                (add (setq r (wrap 64 (+ a b)))) (sub (setq r (wrap 64 (- a b)))) (mul (setq r (wrap 64 (* a b))))
                (mulhu (setq r (wrap 64 (ash (* a b) (- (min w 64))))))
                (mulhs (setq r (wrap 64 (ash (* sa sb) (- (min w 64))))))
                ((udiv urem) (if (= b 0) (setq ok nil) (setq r (if (= op (dop udiv)) (floor a b) (mod a b)))))
                ((sdiv srem)
                 (cond ((or (= b 0) (= sb -1)) (setq ok nil))
                       ((= op (dop sdiv)) (setq r (wrap 64 (truncate sa sb))))
                       (t (setq r (wrap 64 (rem sa sb))))))
                (neg (setq r (wrap 64 (- a)))) (not (setq r (logxor a #xFFFFFFFFFFFFFFFF)))
                (and (setq r (logand a b))) (or (setq r (logior a b))) (xor (setq r (logxor a b)))
                (shl (if (count-ok) (setq r (wrap 64 (ash a (logand b 63)))) (setq ok nil)))
                (shr (if (count-ok) (setq r (ash a (- (logand b 63)))) (setq ok nil)))
                (sar (if (count-ok) (setq r (wrap 64 (ash sa (- (logand b 63))))) (setq ok nil)))
                (rol (if (count-ok)
                         (setq r (logior (wrap 64 (ash a (logand b 63))) (ash a (- (logand (- w (logand b 63)) 127)))))
                         (setq ok nil)))
                (clz (setq r (- wa (integer-length a))))
                (ctz (setq r (if (= a 0) wa (ctz 64 a))))
                (popcnt (setq r (popcnt 64 a)))
                (bits (if (< b wa) (setq r (ash a (- (logand b 63)))) (setq ok nil)))
                (concat (setq r (logior (wrap 64 (ash a (logand (dv-width (dv-b v)) 63))) b)))
                (eq (setq r (truth (= a b)))) (ne (setq r (truth (/= a b))))
                (slt (setq r (truth (< sa sb)))) (sle (setq r (truth (<= sa sb))))
                (ult (setq r (truth (< a b)))) (ule (setq r (truth (<= a b))))
                (lnot (setq r (truth (= a 0))))
                (land (setq r (truth (and (/= a 0) (/= b 0))))) (lor (setq r (truth (or (/= a 0) (/= b 0)))))
                (otherwise (setq ok nil)))))
          (if ok (dec-id-k w r) 0)))))

;;; ---- narrower arithmetic ---------------------------------------------------------------------------------------

(defun dec-id-half (w) "the width that an operation of W bits may be done in instead, 0: none"
  (declare (type (unsigned-byte 8) w))
  (case w (64 32) (128 64) (otherwise 0)))

(defun dec-id-narrow-phi (v n signed)
  "the phi V with N bits, made wider again after the phis"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) n signed))
  (let ((x (dec-new-list (dop phi) n 0 (dv-c v) 0)))
    (declare (type (unsigned-byte 32) x))
    (if (= x 0)
        0
        (progn
          (setf (dv-pc x) (dv-pc v) (dv-reg x) (dv-reg v))
          (dec-insert-before v x)
          (dotimes (i (dv-c v))
            (let* ((y (dec-value-of (dec-arg v i))) (from (de-from (+ (db-preds (dv-block v)) i))) (l 0))
              (declare (type (unsigned-byte 32) y from l))
              (setq l (cond ((= y v) x)
                            ((dec-const-p y) (dec-id-k n (dv-imm y)))
                            ((and (dec-id-is y sext zext) (= (dv-width (dv-a y)) n)) (dv-a y))
                            (t (let ((z (dec-new-value (dop trunc) n y 0 0 0)))
                                 (declare (type (unsigned-byte 32) z))
                                 (when (/= z 0)
                                   (setf (dv-pc z) (dv-pc y) (dv-reg z) (dv-reg v))
                                   (dec-append from z)
                                   (dec-id-unknown z))
                                 z))))
              (dec-set-arg x i l)))
          (dec-id-unknown x)
          (dec-id-new v (if (= signed 1) (dop sext) (dop zext)) (dv-width v) x 0)))))

(defun dec-id-narrow (v n signed)
  "V, of which the low N bits are all that is asked for or all there is, done in N bits and made wider; 0: it cannot be"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) n signed))
  (let ((a (dv-a v)) (b (dv-b v)) (x 0))
    (declare (type (unsigned-byte 32) a b x))
    (dec-id-case (dv-op v)
      ((add sub mul and or xor) (setq x (dec-id-new v (dv-op v) n (dec-id-low v n a) (dec-id-low v n b))))
      ((neg not) (setq x (dec-id-new v (dv-op v) n (dec-id-low v n a) 0)))
      (shl (when (and (dec-const-p b) (< (dv-imm b) n))
             (setq x (dec-id-new v (dop shl) n (dec-id-low v n a) (dec-id-k n (dv-imm b))))))
      (select (let ((p (dec-id-low v n b)) (q (dec-id-low v n (dv-c v))))
                (declare (type (unsigned-byte 32) p q))
                (when (and (/= p 0) (/= q 0)) (setq x (dec-id-put v (dec-new-value (dop select) n a p q 0))))))
      (phi (return-from dec-id-narrow (dec-id-narrow-phi v n signed)))
      (otherwise 0))
    (if (= x 0) 0 (dec-id-new v (if (= signed 1) (dop sext) (dop zext)) (dv-width v) x 0))))

(defun dec-id-known-narrow (v)
  "V done in half its bits, where the facts say that it is those and its operands had no more, made wider"
  (declare (type (unsigned-byte 32) v))
  (let* ((w (dv-width v)) (n (dec-id-half w)) (a (dv-a v)) (b (dv-b v)) (s (<= (dec-id-s v) n)) (z (<= (dec-id-z v) n)))
    (declare (type (unsigned-byte 8) w n) (type (unsigned-byte 32) a b))
    (flet ((both (op signed)
             (declare (type (unsigned-byte 8) op signed))
             (dec-id-fit v w (dec-id-new v op n (dec-id-low v n a) (dec-id-low v n b)) signed)))
      (cond
        ((= n 0) 0)
        ((not (dec-id-was-wide-p v n)) 0)
        ((dec-id-is v add sub mul and or xor neg not shl select phi) (if (or s z) (dec-id-narrow v n (if s 1 0)) 0))
        ((dec-id-is v shr)
         (if (and (<= (dec-id-z a) n) (dec-const-p b) (< (dv-imm b) n)) (both (dop shr) 0) 0))
        ((dec-id-is v sar)
         (if (and (<= (dec-id-s a) n) (dec-const-p b) (< (dv-imm b) w))
             (dec-id-fit v w (dec-id-new v (dop sar) n (dec-id-low v n a) (dec-id-k n (min (dv-imm b) (1- n)))) 1)
             0))
        ((dec-id-is v udiv urem) (if (and (<= (dec-id-z a) n) (<= (dec-id-z b) n)) (both (dv-op v) 0) 0))
        ;; not by -1: the quotient of the least number has a bit more
        ((dec-id-is v sdiv srem)
         (if (and (<= (dec-id-s a) n) (<= (dec-id-s b) n) (dec-const-p b) (/= (dv-imm b) 0)
                  (/= (dv-imm b) (dec-id-mask w)))
             (both (dv-op v) 1) 0))
        (t 0)))))

;;; ---- the exact sweep -------------------------------------------------------------------------------------------

(defun dec-id-refresh (v)
  "V's operands are what they were replaced with"
  (declare (type (unsigned-byte 32) v))
  (when (and (= (dv-op v) (dop call)) (/= (dv-a v) 0)) (setf (dv-a v) (dec-value-of (dv-a v))))
  (dotimes (k (dec-nargs v))
    (let* ((x (dec-arg v k)) (y (dec-value-of x)))
      (declare (type (unsigned-byte 32) x y))
      (when (/= x y) (dec-set-arg v k y))))
  nil)

(defun dec-id-step (v)
  "the value that is V, and plainer; 0: none"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (w (dv-width v)) (r (dec-id-fold v)))
    (declare (type (unsigned-byte 8) op w) (type (unsigned-byte 32) r))
    (when (and (dec-op-comm-p op) (dec-const-p (dv-a v)) (not (dec-const-p (dv-b v))))
      (let ((a (dv-a v))) (declare (type (unsigned-byte 32) a)) (setf (dv-a v) (dv-b v) (dv-b v) a)))
    (cond
      ((/= r 0) r)
      ((dec-id-is v result clobber)               ; of the call itself, if the value it gives was made wider
       (let ((c (dv-a v)))
         (declare (type (unsigned-byte 32) c))
         (when (and (dec-id-is c zext sext trunc) (= (dv-op (dv-a c)) (dop call))) (dec-set-arg v 0 (dv-a c))))
       0)
      ((= op (dop load))
       (let ((a (dv-a v)))                        ; the same byte, however the machine makes the address wider
         (declare (type (unsigned-byte 32) a))
         (when (and (dec-id-is a zext sext) (= (dv-width (dv-a a)) 32)) (dec-set-arg v 0 (dv-a a))))
       0)
      ((= op (dop store))
       (let ((a (dv-a v)))
         (declare (type (unsigned-byte 32) a))
         (when (and (dec-id-is a zext sext) (= (dv-width (dv-a a)) 32)) (dec-set-arg v 0 (dv-a a))))
       0)
      ((or (= w 0) (dec-op-effect-p op)) 0)
      (t
       (setq r (if (> w 64)
                   (dec-id-wide v)
                   (dec-id-case op
                     (add (dec-id-add v)) (sub (dec-id-sub v))
                     ((mul mulhu mulhs udiv sdiv urem srem) (dec-id-mul v))
                     ((neg not) (dec-id-neg v))
                     (and (dec-id-and v)) (or (dec-id-or v)) (xor (dec-id-xor v))
                     ((shl rol) (dec-id-shl v)) (shr (dec-id-shr v)) (sar (dec-id-sar v))
                     ((copy trunc zext sext bits concat) (dec-id-ext v))
                     ((eq ne) (dec-id-equal v)) ((slt sle) (dec-id-signed-compare v))
                     ((ult ule) (dec-id-unsigned-compare v))
                     ((lnot select) (dec-id-lnot v))
                     ((fneg fabs fsub fadd fmul) (dec-id-float v))
                     (phi (dec-id-phi v))
                     (otherwise 0))))
       (when (and (= r 0) (dec-id-is v and or land lor)) (setq r (dec-id-both-of v)))
       (when (and (= r 0) (/= (dec-id-half w) 0)) (setq r (dec-id-known-narrow v)))
       r))))

(defmacro dec-id-sweep (step)
  "(STEP v) for each value of each block, which gives way to what it gives"
  `(loop for b of-type (unsigned-byte 32) from 1 to (db-count)
         do (let ((v (db-first b)))
              (declare (type (unsigned-byte 32) v))
              (loop
                (when (or (= v 0) (dv-overflow-p) (dp-overflow-p)) (return))
                (let ((next (dv-next v)))
                  (declare (type (unsigned-byte 32) next))
                  (when (= (dv-to v) 0)
                    (dec-id-refresh v)
                    (let ((r (,step v)))
                      (declare (type (unsigned-byte 32) r))
                      (when (/= r 0)
                        (dec-replace v r)
                        (when (/= (dv-to v) 0) (setq *dec-id-changes* (1+ *dec-id-changes*))))))
                  (setq v next))))))

(defun dec-id-exact-sweep () (dec-id-sweep dec-id-step) nil)

;;; ---- the bits that are read ------------------------------------------------------------------------------------

(defun dec-id-up-to (d)
  "ones up to D's highest: what a sum's low bits come from"
  (declare (type (unsigned-byte 64) d))
  (dec-id-mask (integer-length d)))

(defun dec-id-ask (x d high)
  "the bits D of X are read, and with HIGH 1 those from 64 up -> was one of them not before?"
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 64) d) (type (unsigned-byte 8) high))
  (let* ((w (dv-width x)) (e (logior (aref *dec-id-d* x) (dec-id-cut w d)))
         (h (logior (aref *dec-id-dh* x) (if (> w 64) high 0))))
    (declare (type (unsigned-byte 8) w h) (type (unsigned-byte 64) e))
    (unless (and (= e (aref *dec-id-d* x)) (= h (aref *dec-id-dh* x)))
      (setf (aref *dec-id-d* x) e (aref *dec-id-dh* x) h)
      t)))

(defun dec-id-demand-of (v)
  "what V, no load or store, reads of its operands, when D of V's own bits are read -> did an operand's grow?"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (w (dv-width v)) (d (aref *dec-id-d* v)) (h (aref *dec-id-dh* v)) (a (dv-a v)) (b (dv-b v))
         (grew nil)
         (all #xFFFFFFFFFFFFFFFF) (k 255))
    (declare (type (unsigned-byte 8) op w h) (type (unsigned-byte 64) d all k) (type (unsigned-byte 32) a b))
    (when (and (= (aref *dec-op-args* op) 2) (dec-const-p b)) (setq k (dv-imm b)))
    (macrolet ((ask (x bits high) `(when (dec-id-ask ,x ,bits ,high) (setq grew t))))
      (cond
        ((dec-op-effect-p op)
         (when (and (= op (dop call)) (/= a 0)) (ask a all 1))
         (dotimes (i (dec-nargs v)) (ask (dec-arg v i) all 1))
         nil)
        ((and (= d 0) (= h 0)) nil)
        (t
         (dec-id-case op
           ((add sub mul)
            (let ((low (if (= h 1) all (dec-id-up-to d)))) (declare (type (unsigned-byte 64) low))
              (ask a low h) (ask b low h)))
           (neg (ask a (if (= h 1) all (dec-id-up-to d)) h))
           ((not copy) (ask a d h))
           (xor (ask a d h) (ask b d h))
           (and (ask a (if (and (dec-const-p b) (<= w 64)) (logand d (dv-imm b)) d) h) (ask b d h))
           (or (ask a (if (and (dec-const-p b) (<= w 64)) (logandc2 d (dv-imm b)) d) h) (ask b d h))
           (shl (if (and (< k (min w 64)) (<= w 64)) (ask a (ash d (- (logand k 63))) 0) (ask a all 1)) (ask b all 1))
           (shr (if (and (< k (min w 64)) (<= w 64)) (ask a (wrap 64 (ash d (logand k 63))) 0) (ask a all 1))
            (ask b all 1))
           (trunc (ask a d 0))
           (zext (ask a d 0))
           (sext (ask a (if (or (= h 1) (/= (logandc2 d (dec-id-mask (dv-width a))) 0)) all d) h))
           (select (ask a all 1) (ask b d h) (ask (dv-c v) d h))
           (phi (dotimes (i (dv-c v)) (ask (dec-arg v i) d h)))
           (otherwise (dotimes (i (dec-nargs v)) (ask (dec-arg v i) all 1)))))))
    grew))

(defun dec-id-demand ()
  "the bits of each value that something reads, from the effects and the ends of blocks back; all, when that takes too
   long"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (aref *dec-id-d* v) 0 (aref *dec-id-dh* v) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (/= (db-cond b) 0) (dec-id-ask (db-cond b) #xFFFFFFFFFFFFFFFF 1)))
  (let ((again t) (sweeps 0))
    (declare (type (unsigned-byte 32) sweeps))
    (loop
      (unless (and again (< sweeps 32)) (return))
      (setq again nil sweeps (1+ sweeps))
      (loop for b of-type (unsigned-byte 32) from (db-count) downto 1
            do (let ((v (db-last b)))
                 (declare (type (unsigned-byte 32) v))
                 (loop
                   (when (= v 0) (return))
                   (if (dec-id-is v load store)
                       (progn
                         (when (dec-id-ask (dv-a v) (dec-id-mask *dec-address-bits*) (if (> *dec-address-bits* 64) 1 0))
                           (setq again t))
                         (when (and (dec-id-is v store) (dec-id-ask (dv-b v) #xFFFFFFFFFFFFFFFF 1)) (setq again t)))
                       (when (dec-id-demand-of v) (setq again t)))
                   (setq v (dv-prev v))))))
    (when again
      (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
            do (setf (aref *dec-id-d* v) #xFFFFFFFFFFFFFFFF (aref *dec-id-dh* v) 1))))
  nil)

(defun dec-id-demand-step (v)
  "a plainer value that has V's bits that are read; 0: none"
  (declare (type (unsigned-byte 32) v))
  (let* ((w (dv-width v)) (d (aref *dec-id-d* v)) (n (dec-id-half w)) (op (dv-op v)))
    (declare (type (unsigned-byte 8) w n op) (type (unsigned-byte 64) d))
    (block rules
      (when (or (= d 0) (/= (aref *dec-id-dh* v) 0)) (return-from rules 0))
      (when (<= w 64)
        (dec-id-rule (and x (:c m)) :when (= (logandc2 d m) 0) x)
        (dec-id-rule (or x (:c m)) :when (= (logand d m) 0) x)
        (dec-id-rule (xor x (:c m)) :when (= (logand d m) 0) x)
        (dec-id-rule (zext (:is y (trunc x)))
          :when (and (= (dv-width x) w) (= (logandc2 d (dec-id-mask (dv-width y))) 0)) x)
        (dec-id-rule (sext (:is y (trunc x)))
          :when (and (= (dv-width x) w) (= (logandc2 d (dec-id-mask (dv-width y))) 0)) x))
      (when (and (/= n 0) (= (logandc2 d (dec-id-mask n)) 0))
        (dec-id-case op
          ((arg entry) (dec-id-give (dec-id-make zext w (dec-id-place v op n (dv-imm v)))))
          (call
           (let ((x (dec-new-list (dop call) n (dv-a v) (dv-c v) (dv-imm v))))
             (declare (type (unsigned-byte 32) x))
             (when (/= x 0)
               (dotimes (i (dv-c v)) (dec-set-arg x i (dec-value-of (dec-arg v i))))
               (dec-id-put v x)
               (setf (dv-flags x) (dv-flags v))
               (dec-id-give (dec-id-make zext w x)))))
          (otherwise (dec-id-give (dec-id-narrow v n 0)))))
      0)))

(defun dec-id-demand-sweep () (dec-id-sweep dec-id-demand-step) nil)

;;; ---- one value for one computation -----------------------------------------------------------------------------

(defun dec-id-share ()
  "a pure operation done twice in a block is done once"
  (dotimes (i 4096) (setf (aref *dec-id-seen* i) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (when (and (= (dv-to v) 0) (not (dec-op-effect-p (dv-op v))) (not (dec-id-is v phi undef)))
                 (dec-id-refresh v)
                 (flet ((key (x) (declare (type (unsigned-byte 32) x))
                          (if (dec-const-p x) (wrap 32 (dv-imm x)) (wrap 32 (* x 2654435761)))))
                   (let* ((n (aref *dec-op-args* (dv-op v)))
                          (h (logand 4095 (ash (wrap 32 (* (wrap 32 (+ (* 31 (dv-op v)) (dv-width v) (dv-imm v)
                                                                       (if (> n 0) (key (dv-a v)) 0)
                                                                       (* 7 (if (> n 1) (key (dv-b v)) 0))))
                                                           2654435761))
                                               -20)))
                          (x (aref *dec-id-seen* h)))
                     (declare (type (unsigned-byte 8) n) (type (unsigned-byte 32) h x))
                     (if (and (/= x 0) (= (dv-block x) b) (= (dv-to x) 0) (dec-id-same-p x v))
                         (progn (dec-replace v x) (setq *dec-id-changes* (1+ *dec-id-changes*)))
                         (setf (aref *dec-id-seen* h) v)))))
               (setq v (dv-next v)))))
  nil)

;;; ---- blocks ----------------------------------------------------------------------------------------------------

(defun dec-id-drop-operand (b i)
  "the phis of B without their operand I"
  (declare (type (unsigned-byte 32) b i))
  (let ((v (db-first b)))
    (declare (type (unsigned-byte 32) v))
    (loop
      (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
      (loop for k of-type (unsigned-byte 32) from i below (1- (dv-c v))
            do (setf (dp-value (+ (dv-b v) k)) (dp-value (+ (dv-b v) k 1))))
      (decf (dv-c v))
      (setq v (dv-next v))))
  nil)

(defun dec-id-unreached ()
  "the blocks that no way from the first comes to lose their values and their edges: a phi there may come to choose
   itself"
  (dotimes (i (1+ (db-count))) (setf (aref *dec-id-z* i) 0))
  (let ((again t) (any nil))
    (setf (aref *dec-id-z* 1) 1)
    (loop
      (unless again (return))
      (setq again nil)
      (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
            do (when (= (aref *dec-id-z* b) 1)
                 (dotimes (k (dec-nsuccs b))
                   (when (= (aref *dec-id-z* (dec-succ b k)) 0)
                     (setf (aref *dec-id-z* (dec-succ b k)) 1) (setq again t))))))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (= (aref *dec-id-z* b) 1)
               (loop for i of-type (unsigned-byte 32) from (db-npreds b) downto 1
                     do (when (= (aref *dec-id-z* (de-from (+ (db-preds b) (1- i)))) 0)
                          (dec-id-drop-operand b (1- i))))))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (and (= (aref *dec-id-z* b) 0) (or (/= (db-end b) 0) (/= (db-first b) 0)))
               (setf (db-end b) 0 (db-cond b) 0 (db-s0 b) 0 (db-s1 b) 0 (db-s2 b) 0)
               (loop (when (= (db-first b) 0) (return)) (dec-unlink (db-first b)))
               (setq any t)))
    (when any (dec-link-preds)))
  nil)

(defun dec-id-edge-place (b k)
  "the operand of the phis of the block after edge K of B that comes by it"
  (declare (type (unsigned-byte 32) b k))
  (let ((s (dec-succ b k)) (rank 0) (place 0))
    (declare (type (unsigned-byte 32) s rank place))
    (dotimes (j k) (when (= (dec-succ b j) s) (setq rank (1+ rank))))
    (dotimes (i (db-npreds s))
      (when (= (de-from (+ (db-preds s) i)) b)
        (when (= rank 0) (setq place i) (return))
        (setq rank (1- rank))))
    place))

(defun dec-id-through (b s)
  "where the edge from B to S comes to, past a block that has no values and no other way in"
  (declare (type (unsigned-byte 32) b s))
  (if (and (= (db-first s) 0) (= (db-end s) +dec-end-goto+) (= (db-npreds s) 1) (/= (db-s0 s) s) (/= s b)) (db-s0 s) s))

(defun dec-id-goto (b k)
  "B, which ends by asking, goes by its edge K (0, 1) whatever is asked"
  (declare (type (unsigned-byte 32) b k))
  (let ((other (- 1 k)))
    (declare (type (unsigned-byte 32) other))
    (dec-id-drop-operand (dec-succ b other) (dec-id-edge-place b other))
    (setf (db-s0 b) (dec-succ b k) (db-s1 b) 0 (db-cond b) 0 (db-end b) +dec-end-goto+)
    (dec-link-preds)
    (setq *dec-id-changes* (1+ *dec-id-changes*)))
  nil)

(defun dec-id-join (b)
  "both ways out of B come to one block with nothing done between, and its phis take the same by both: one is enough"
  (declare (type (unsigned-byte 32) b))
  (let* ((t0 (db-s0 b)) (t1 (db-s1 b)) (p (dec-id-through b t0)) (same (= p (dec-id-through b t1))))
    (declare (type (unsigned-byte 32) t0 t1 p))
    (when same
      (let* ((i0 (if (= p t0) (dec-id-edge-place b 0) (dec-id-edge-place t0 0)))
             (i1 (if (= p t1) (dec-id-edge-place b 1) (dec-id-edge-place t1 0))) (v (db-first p)))
        (declare (type (unsigned-byte 32) i0 i1 v))
        (loop (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
              (unless (let ((x (dec-arg v i0)) (y (dec-arg v i1)))
                        (declare (type (unsigned-byte 32) x y))
                        (or (= x y) (and (dec-const-p x) (dec-id-same-p x y))))
                (setq same nil))
              (setq v (dv-next v)))
        (when same
          ;; the way through an empty block goes, and the block with it
          (let ((gone (if (/= p t0) t0 (if (/= p t1) t1 0))) (k (if (/= p t0) 1 0)))
            (declare (type (unsigned-byte 32) gone k))
            (if (= gone 0)
                (dec-id-goto b 0)
                (progn
                  (dec-id-drop-operand p (if (= k 1) i0 i1))
                  (setf (db-end gone) 0 (db-s0 gone) 0 (db-s0 b) (if (= k 1) t1 t0) (db-s1 b) 0 (db-cond b) 0
                        (db-end b) +dec-end-goto+)
                  (dec-link-preds)
                  (setq *dec-id-changes* (1+ *dec-id-changes*)))))))))
  nil)

(defun dec-id-blocks ()
  "what a block asks at its end made plainer, and the question that decides nothing left out"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (= (db-end b) +dec-end-if+) (/= (db-cond b) 0))
             (let ((c (db-cond b)))
               (declare (type (unsigned-byte 32) c))
               (loop
                 (let ((x (dv-a c)))
                   (declare (type (unsigned-byte 32) x))
                   (if (or (dec-id-is c zext sext)
                           (and (dec-id-is c ne) (dec-const-p (dv-b c)) (= (dv-imm (dv-b c)) 0)
                                (dec-op-bool-p (dv-op x))))
                       (setq c x *dec-id-changes* (1+ *dec-id-changes*))
                       (return))))
               (setf (db-cond b) c)
               (if (dec-const-p c) (dec-id-goto b (if (= (dv-imm c) 0) 1 0)) (dec-id-join b))))
           (when (and (= (db-end b) +dec-end-switch+) (/= (db-cond b) 0))
             (let ((c (db-cond b)))               ; the cases of x + n are those of x, less n
               (declare (type (unsigned-byte 32) c))
               (dec-id-match c (add x (:c n))
                 (when (= (db-cond b) c)
                   (dotimes (k (db-s1 b))
                     (setf (dw-value (+ (db-s0 b) k))
                           (dec-id-cut (dv-width c) (wrap 64 (- (dw-value (+ (db-s0 b) k)) n)))))
                   (setf (db-cond b) x *dec-id-changes* (1+ *dec-id-changes*)))))))
  nil)

(defun dec-idioms ()
  "the current function's values made plainer -> how many are left"
  (dec-id-unreached)
  (let ((left (dec-settle)))
    (declare (type (unsigned-byte 32) left))
    (dotimes (turn 32)
      (setq *dec-id-changes* 0)
      (dec-id-facts)
      (dec-id-exact-sweep)
      (setq left (dec-settle))
      (dec-id-share)
      (setq left (dec-settle))
      (dec-id-blocks)
      (dec-id-unreached)
      (setq left (dec-settle))
      (when (dec-full-p) (return))
      (when (< *dec-id-changes* 4)                ; the exact rules are nearly done: what is not read may go
        (dec-id-demand)
        (dec-id-demand-sweep)
        (setq left (dec-settle)))
      (when (or (= *dec-id-changes* 0) (dec-full-p)) (return)))
    left))
