;;;; intdiv.lisp - architecture-neutral integer division/sign-extension rewrites and SAT congruence axioms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Pure integer-arithmetic identities and Ackermann congruence helpers with zero ISA, host,
;;;; or selector-IR coupling:
;;;;   - SEXT-SHIFT-ALTERNATIVE: arbitrary-width (wrap 64 (sext k x)) via left/arithmetic-right shift.
;;;;   - SAR-ALTERNATIVES: a 64-bit arithmetic right shift by more than a machine's count holds, and a rounded one.
;;;;   - SDIV64-TOTAL-ALT: bridge zero-on-overflow 64-bit signed division to neg-on-minus-one total form.
;;;;   - DIVISION-ALTERNATIVES: narrow signed promotion, guarded unsigned/signed division and remainder
;;;;     rewritten onto total 64-bit division plus a - q * b remainder.
;;;;   - DIV-ACKERMANN-LIT / MUL-ACKERMANN-LIT / MUL-FIND-CONGRUENT: sound congruence and b = -1
;;;;     identities for abstracted integer divisions and products in bit-vector SAT proofs.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sext-shift-alternative sar-alternatives register-shift-alternatives sdiv64-total-alt division-alternatives
            div-ackermann-lit mul-ackermann-lit mul-find-congruent))

  (defun sext-shift-alternative (expr static-p-fn)
    "Arbitrary-width (wrap 64 (sext k x)) for 0 < k < 64 (not 8/16/32) as left shift then arithmetic right shift."
    (when (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 64) (= (length expr) 3)
               (consp (third expr)) (eq (car (third expr)) 'sext) (= (length (third expr)) 3)
               (integerp (second (third expr))) (< 0 (second (third expr)) 64)
               (not (member (second (third expr)) '(8 16 32)))
               (not (funcall static-p-fn (third (third expr)))))
      (let* ((k (second (third expr))) (x (third (third expr))) (sh (- 64 k)))
        `(wrap 64 (ash (sext 64 (wrap 64 (ash ,x ,sh))) ,(- sh))))))

  (defun sar-alternatives (expr range-fn)
    "(wrap 64 (ash S M)), S a signed 64-bit value and M from -1 to -64 or less by RANGE-FN, as the shift right by at most
     63: past the last place only the sign is left. And the rounded one, (wrap 64 (ash (+ S (ash 1 (- (- M) 1))) M)), as V
     shifted by one more and V's last bit added, V = S shifted by one less: (V + 1) >> 1 with no carry out of 64 bits. A
     list"
    (when (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 64) (= (length expr) 3)
               (consp (third expr)) (eq (car (third expr)) 'ash) (= (length (third expr)) 3))
      (destructuring-bind (x m) (cdr (third expr))
        (let ((n (if (and (consp m) (eq (car m) '-) (= (length m) 2)) (second m) `(- ,m))))
          (flet ((signed-p (y) (and (consp y) (eq (car y) 'sext) (eql (second y) 64))))
            (multiple-value-bind (lo hi) (funcall range-fn m)
              (when (and lo (<= hi -1))
                (cond ((signed-p x) (when (< lo -63) (list `(wrap 64 (ash ,x (- (min 63 ,n)))))))
                      ((and (consp x) (eq (car x) '+) (= (length x) 3) (signed-p (second x))
                            (member (third x) `((ash 1 (- ,n 1)) (ash 1 (- -1 ,m))) :test #'equal))
                       (let ((v `(wrap 64 (ash ,(second x) (- (- ,n 1))))))
                         (list `(wrap 64 (+ (wrap 64 (ash (sext 64 ,v) -1)) (logand ,v 1))))))))))))))

  (defun register-shift-alternatives (expr uwidth-fn static-p-fn range-fn)
    "the spellings of EXPR, a shift or a sign extension in a 64-bit register, by other shifts: SHIFT-WRAP-ALTERNATIVES
     (unalign.lisp), SAR-ALTERNATIVES, SEXT-SHIFT-ALTERNATIVE. A list"
    (let ((extended (sext-shift-alternative expr static-p-fn)))
      (append (shift-wrap-alternatives expr uwidth-fn static-p-fn) (sar-alternatives expr range-fn)
              (and extended (list extended)))))

  (defun sdiv64-total-alt (expr)
    "Bridge zero-on-overflow signed 64-bit total division to the neg-on-minus-one total form."
    (let ((tr (and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                   (eql (third expr) 0) (consp (fourth expr)) (eq (car (fourth expr)) 'wrap)
                   (eql (second (fourth expr)) 64) (third (fourth expr)))))
      (when (and (consp tr) (eq (car tr) 'truncate) (= (length tr) 3)
                 (consp (second tr)) (eq (car (second tr)) 'sext) (eql (second (second tr)) 64)
                 (consp (third tr)) (eq (car (third tr)) 'sext) (eql (second (third tr)) 64))
        (let* ((a (third (second tr))) (b (third (third tr)))
               (want-s `(if (= (sext 64 ,b) 0) (= (sext 64 ,b) 0)
                            (if (= (sext 64 ,a) -9223372036854775808) (= (sext 64 ,b) -1) nil)))
               (want-u `(if (= ,b 0) (= ,b 0)
                            (if (= ,a 9223372036854775808) (= ,b 18446744073709551615) nil))))
          (when (or (equal (second expr) want-s) (equal (second expr) want-u))
            `(if (and (= ,a #x8000000000000000) (= ,b #xFFFFFFFFFFFFFFFF)) 0
                 (if (= ,b 0) 0
                     (if (= ,b 18446744073709551615) (wrap 64 (- ,a))
                         (wrap 64 (truncate (sext 64 ,a) (sext 64 ,b)))))))))))

  (defun total-sdiv64-zero-ovf (a b)
    `(if (if (= ,b 0) (= ,b 0)
             (if (= ,a 9223372036854775808) (= ,b 18446744073709551615) nil))
         0 (wrap 64 (truncate (sext 64 ,a) (sext 64 ,b)))))

  (defun total-sdiv64-neg1 (a b)
    `(if (= ,b 0) 0
         (if (= ,b 18446744073709551615) (wrap 64 (- ,a))
             (wrap 64 (truncate (sext 64 ,a) (sext 64 ,b))))))

  (defun division-alternatives (expr uwidth-fn)
    "Sound integer division and remainder alternatives: narrow signed promotion, guarded unsigned/signed
     divisions rewritten onto total 64-bit divisions and a - q * b remainder, and (= (sext k x) 0) normalization."
    (let ((out nil))
      ;; Narrow signed quotient/remainder -> 64-bit signed (never overflows on operands < 64 bits)
      (let ((q (if (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 64)) (third expr) expr)))
        (when (and (consp q) (member (car q) '(truncate rem)) (= (length q) 3)
                   (consp (second q)) (eq (car (second q)) 'sext) (integerp (second (second q))) (< (second (second q)) 64)
                   (consp (third q)) (eq (car (third q)) 'sext) (integerp (second (third q))) (< (second (third q)) 64))
          (push `(wrap 64 (,(car q) (sext 64 (wrap 64 ,(second q))) (sext 64 (wrap 64 ,(third q))))) out)))
      (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
        (let ((test (second expr)) (then (third expr)) (else (fourth expr)))
          ;; Restore (sext 64 (wrap 64 ...)) inside a total 64-bit signed division when narrow sexts were simplified
          (when (and (eql then 0) (consp else) (eq (car else) 'wrap) (eql (second else) 64)
                     (consp (third else)) (eq (car (third else)) 'truncate) (= (length (third else)) 3)
                     (consp (second (third else))) (eq (car (second (third else))) 'sext)
                     (integerp (second (second (third else)))) (< (second (second (third else))) 64)
                     (consp (third (third else))) (eq (car (third (third else))) 'sext)
                     (integerp (second (third (third else)))) (< (second (third (third else))) 64))
            (push `(if ,test 0 (wrap 64 (truncate (sext 64 (wrap 64 ,(second (third else))))
                                                  (sext 64 (wrap 64 ,(third (third else)))))))
                  out))
          ;; (= (sext k x) 0) for 0 < k < 64 holds iff (wrap 64 (sext k x)) = 0
          (when (and (consp test) (eq (car test) '=) (= (length test) 3) (eql (third test) 0)
                     (consp (second test)) (eq (car (second test)) 'sext) (= (length (second test)) 3)
                     (integerp (second (second test))) (< 0 (second (second test)) 64))
            (push `(if (= (wrap 64 ,(second test)) 0) ,then ,else) out))
          ;; Unsigned (= d 0) guard -> total unsigned 64-bit division and a - q * d remainder
          (when (and (consp test) (eq (car test) '=) (= (length test) 3) (eql (third test) 0)
                     (not (and (consp (second test)) (eq (car (second test)) 'sext)))
                     (let ((u (funcall uwidth-fn (second test)))) (and u (<= u 64))))
            (let ((d (second test)) (changed nil))
              (labels ((walk (x)
                         (cond ((atom x) x)
                               ((eq (car x) 'quote) x)
                               ((and (eq (car x) 'if) (= (length x) 4) (equal (second x) test) (eql (third x) 0)) x)
                               ((and (eq (car x) 'truncate) (= (length x) 3) (equal (third x) d)
                                     (let ((ua (funcall uwidth-fn (second x)))) (and ua (<= ua 64))))
                                (setq changed t)
                                `(if (= ,d 0) 0 (wrap 64 (truncate ,(second x) ,d))))
                               ((and (eq (car x) 'rem) (= (length x) 3) (equal (third x) d)
                                     (let ((ua (funcall uwidth-fn (second x)))) (and ua (<= ua 64))))
                                (setq changed t)
                                `(wrap 64 (- ,(second x) (wrap 64 (* (if (= ,d 0) 0 (wrap 64 (truncate ,(second x) ,d))) ,d)))))
                               (t (cons (car x) (mapcar #'walk (cdr x)))))))
                (let ((ne (walk else)))
                  (when changed (push `(if ,test ,then ,ne) out))))))
          ;; Narrow signed (= (sext/wrap k b) 0) guard with 0 < k < 64 (cannot overflow 64-bit signed division)
          (when (and (consp test) (eq (car test) '=) (= (length test) 3) (eql (third test) 0)
                     (consp (second test)) (member (car (second test)) '(sext wrap)) (= (length (second test)) 3)
                     (integerp (second (second test))) (< 0 (second (second test)) 64))
            (let* ((k (second (second test))) (b (third (second test)))
                   (d `(sext ,k ,b)) (b64 `(wrap 64 ,d)))
              (dolist (mk (list #'total-sdiv64-zero-ovf #'total-sdiv64-neg1))
                (let ((changed nil))
                  (labels ((walk (x)
                             (cond ((atom x) x)
                                   ((eq (car x) 'quote) x)
                                   ((and (eq (car x) 'if) (= (length x) 4) (eql (third x) 0)) x)
                                   ((and (member (car x) '(truncate rem)) (= (length x) 3) (equal (third x) d)
                                         (consp (second x)) (eq (car (second x)) 'sext) (= (length (second x)) 3)
                                         (integerp (second (second x))) (< 0 (second (second x)) 64))
                                    (setq changed t)
                                    (let* ((a64 `(wrap 64 ,(second x))) (q (funcall mk a64 b64)))
                                      (if (eq (car x) 'truncate)
                                          q
                                          `(wrap 64 (- ,a64 (wrap 64 (* ,q ,b64)))))))
                                   (t (cons (car x) (mapcar #'walk (cdr x)))))))
                    (let ((ne (walk else)))
                      (when changed (push `(if (= ,b64 0) ,then ,ne) out))))))))
          ;; Signed 64-bit (= b 0) guard followed by (-2^63 / -1) guard -> total 64-bit signed division + a - q * b
          (flet ((zero64-of (c)
                   (and (consp c) (eq (car c) '=) (= (length c) 3) (eql (third c) 0)
                        (let ((lhs (second c)))
                          (cond ((and (consp lhs) (eq (car lhs) 'sext) (eql (second lhs) 64)) (third lhs))
                                ((let ((u (funcall uwidth-fn lhs))) (and u (<= u 64))) lhs)))))
                 (min64-neg1-p (c a b)
                   (and (consp c) (eq (car c) 'if) (= (length c) 4) (null (fourth c))
                        (let ((c1 (second c)) (c2 (third c)))
                          (and (consp c1) (eq (car c1) '=) (= (length c1) 3)
                               (or (and (equal (second c1) `(sext 64 ,a)) (eql (third c1) -9223372036854775808))
                                   (and (equal (second c1) a) (eql (third c1) 9223372036854775808)))
                               (consp c2) (eq (car c2) '=) (= (length c2) 3)
                               (or (and (equal (second c2) `(sext 64 ,b)) (eql (third c2) -1))
                                   (and (equal (second c2) b) (eql (third c2) 18446744073709551615))))))))
            (let ((b (zero64-of test)))
              (when (and b (consp else) (eq (car else) 'if) (= (length else) 4))
                (let ((inner-test (second else)) (inner-then (third else)) (inner-else (fourth else)) (a nil))
                  (labels ((find-a (x)
                             (when (and (consp x) (null a))
                               (cond ((and (eq (car x) 'if) (= (length x) 4) (eql (third x) 0)))
                                     ((and (member (car x) '(truncate rem)) (= (length x) 3)
                                           (consp (second x)) (eq (car (second x)) 'sext) (eql (second (second x)) 64)
                                           (equal (third x) `(sext 64 ,b)))
                                      (setq a (third (second x))))
                                     (t (mapc #'find-a (cdr x)))))))
                    (find-a inner-else))
                  (when (and a (min64-neg1-p inner-test a b))
                    (let ((q-zero (total-sdiv64-zero-ovf a b))
                          (q-neg1 (total-sdiv64-neg1 a b)))
                      ;; Neg-on-minus-one total form already yields a = -2^63 for q and 0 for a - q * b
                      (cond ((equal inner-else `(wrap 64 (truncate (sext 64 ,a) (sext 64 ,b))))
                             (when (or (equal inner-then a) (eql inner-then 9223372036854775808))
                               (push `(if ,test ,then ,q-neg1) out)))
                            ((equal inner-else `(wrap 64 (rem (sext 64 ,a) (sext 64 ,b))))
                             (when (eql inner-then 0)
                               (push `(if ,test ,then (wrap 64 (- ,a (wrap 64 (* ,q-neg1 ,b))))) out))))
                      (dolist (q (list q-zero q-neg1))
                        (let ((changed nil))
                          (labels ((walk (x)
                                     (cond ((atom x) x)
                                           ((eq (car x) 'quote) x)
                                           ((and (eq (car x) 'if) (= (length x) 4) (eql (third x) 0)) x)
                                           ((and (eq (car x) 'wrap) (eql (second x) 64) (consp (third x))
                                                 (member (car (third x)) '(truncate rem)) (= (length (third x)) 3)
                                                 (equal (second (third x)) `(sext 64 ,a))
                                                 (equal (third (third x)) `(sext 64 ,b)))
                                            (setq changed t)
                                            (if (eq (car (third x)) 'truncate)
                                                q
                                                `(wrap 64 (- ,a (wrap 64 (* ,q ,b))))))
                                           (t (cons (car x) (mapcar #'walk (cdr x)))))))
                            (let ((ne (walk inner-else)))
                              (when changed
                                (push `(if ,test ,then (if ,inner-test ,inner-then ,ne)) out))))))))))))))
      (nreverse out)))

  ;; ---- SAT congruence and exact divisor/factor -1 axioms for abstracted div/mul ------------

  (defun div-ackermann-lit (entries eq-fn neg-fn const-fn and-fn or-fn)
    "Ackermann congruence plus exact divisor = -1 identities (truncate(a,-1) = -a, rem(a,-1) = 0)."
    (let ((r 1) (neg1 (funcall const-fn -1)) (zero (funcall const-fn 0)))
      (loop for (e . rest) on entries
            do (let ((kind (first e)) (ea (second e)) (eb (third e)) (er (cdddr e)))
                 (cond ((eq kind 'truncate)
                        (setq r (funcall and-fn r (funcall or-fn (logxor 1 (funcall eq-fn eb neg1))
                                                           (funcall eq-fn er (funcall neg-fn ea nil))))))
                       ((eq kind 'rem)
                        (setq r (funcall and-fn r (funcall or-fn (logxor 1 (funcall eq-fn eb neg1))
                                                           (funcall eq-fn er zero))))))
                 (dolist (f rest)
                   (when (eq kind (first f))
                     (setq r (funcall and-fn r
                                      (funcall or-fn
                                               (logxor 1 (funcall and-fn (funcall eq-fn ea (second f))
                                                                  (funcall eq-fn eb (third f))))
                                               (funcall eq-fn er (cdddr f)))))))))
      r))

  (defun mul-ackermann-lit (entries eq-fn slice-differ-fn neg-fn const-fn and-fn or-fn)
    "Commutative Ackermann congruence (exact and modular) plus exact/mod-2^w factor = -1 identities."
    (let ((r 1) (neg1 (funcall const-fn -1)))
      (flet ((same-w (w x y)
               (if (eq w :exact)
                   (funcall eq-fn x y)
                   (logxor 1 (funcall slice-differ-fn x y 0 w)))))
        (labels ((add-cong (w ea eb ev fa fb fv)
                   (let ((eq-ops (funcall or-fn (funcall and-fn (same-w w ea fa) (same-w w eb fb))
                                          (funcall and-fn (same-w w ea fb) (same-w w eb fa))))
                         (eq-res (same-w w ev fv)))
                     (setq r (funcall and-fn r (funcall or-fn (logxor 1 eq-ops) eq-res)))))
                 (add-neg1 (w ea eb ev)
                   (setq r (funcall and-fn r
                                    (funcall or-fn (logxor 1 (same-w w eb neg1))
                                             (same-w w ev (funcall neg-fn ea nil)))))
                   (setq r (funcall and-fn r
                                    (funcall or-fn (logxor 1 (same-w w ea neg1))
                                             (same-w w ev (funcall neg-fn eb nil)))))))
          (loop for (e . rest) on entries
                do (destructuring-bind ((te ea eb) . ev) e
                     (add-neg1 te ea eb ev)
                     (when (eq te :exact)
                       (dolist (mw '(32 64))
                         (when (<= mw (length ev)) (add-neg1 mw ea eb ev))))
                     (dolist (f rest)
                       (destructuring-bind ((tf fa fb) . fv) f
                         (cond ((and (eq te :exact) (eq tf :exact))
                                (add-cong :exact ea eb ev fa fb fv)
                                (let ((m (min (max (length ea) (length eb)) (max (length fa) (length fb)))))
                                  (when (< m (max (length ea) (length eb) (length fa) (length fb)))
                                    (add-cong m ea eb ev fa fb fv))))
                               (t
                                (let ((w (cond ((and (integerp te) (integerp tf)) (min te tf))
                                               ((integerp te) te)
                                               ((integerp tf) tf))))
                                  (when w (add-cong w ea eb ev fa fb fv)))))))))))
      r))

  (defun mul-find-congruent (exact n fa fb memo entries pre eq-fn slice-differ-fn sext-fn and-fn sat-fn)
    "Look up an existing abstracted product entry structurally or semantically equal to (FA, FB) under PRE."
    (let ((tag (if exact :exact n))
          (la (coerce fa 'list))
          (lb (coerce fb 'list)))
      (multiple-value-bind (hit found) (gethash (list tag la lb) memo)
        (when found (return-from mul-find-congruent hit)))
      (flet ((ops-eq-p (x y)
               (let ((diff (if exact
                               (logxor 1 (funcall eq-fn x y))
                               (funcall slice-differ-fn x y 0 n))))
                 (or (eql diff 0)
                     (eq (funcall sat-fn (funcall and-fn pre diff) 64) :unsat)))))
        (dolist (entry entries)
          (destructuring-bind ((e-tag e-fa e-fb) . e-vec) entry
            (when (or (eql e-tag tag) (and (not exact) (eq e-tag :exact)))
              (when (or (and (ops-eq-p fa e-fa) (ops-eq-p fb e-fb))
                        (and (ops-eq-p fa e-fb) (ops-eq-p fb e-fa)))
                (let ((res (if (eql e-tag tag) e-vec (funcall sext-fn e-vec n))))
                  (setf (gethash (list tag la lb) memo) res)
                  (return-from mul-find-congruent res)))))))))
)
