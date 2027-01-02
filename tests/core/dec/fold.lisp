;;;; fold.lisp - regression tests for fold.lisp and lift.lisp generator rules.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(defun op-name (n) (first (nth n *dec-ops*)))

(defmacro check-lift-gen ()
  "Exercise lift.lisp compile-time range and translation helpers at macroexpansion time."
  (let* ((*lf* (list :files (list (list :name 'gpr :count 32 :storage 32 :unit 32 :per 1 :role :gpr :base 8 :zero 0)
                                  (list :name 'fpr :count 32 :storage 64 :unit 64 :per 1 :role :fpr :base 40)
                                  (list :name 'cr :count nil :storage 32 :unit 1 :per 32 :role :flags :base 72
                                        :fields '((eq 2 1))))
                     :addr-width 32 :insn-bytes 4 :delay 0))
         (*lf-fields* '((rd . 5) (rs . 5) (rt . 5) (rx . 5) (fd . 5)))
         (*lf-env* '((v :value 0 . 65535)
                     (b :value 0 . 1)
                     (sb :value -1 . 0)
                     (v32 :value 0 . #xFFFFFFFF)
                     (v64 :value 0 . #xFFFFFFFFFFFFFFFF)))
         ;; 9. LOGANDC2 lower bound must be 0
         (r-andc2 (lf-nat '(logandc2 8 v)))
         ;; 5. BIT-FIELD above narrow signed value must sign-extend first
         (c-bf-sext (lf-tr '(bit-field (sext 16 v) 31 1) 1))
         ;; 6. ASH shift amount must not truncate to 1 bit
         (c-shl1 (lf-tr '(ash b 2) 1))
         (c-shr1 (lf-tr '(ash b -2) 1))
         (c-sar1 (lf-tr '(ash sb -2) 1))
         ;; 7. lf-let with setq must preserve signedness and widen across assignments
         (c-setq-sext (lf-let '(let ((x (sext 32 v32))) (setq x 0) x)
                              (lambda (body) (list (lf-tr (car (last body)) 64)))))
         (c-setq-64 (lf-let '(let ((x 0)) (setq x v64) x)
                            (lambda (body) (list (lf-tr (car (last body)) 64)))))
         ;; 8. lf-opaque-code helper checks: multi-output undef + flag undef
         (gpr (first (getf *lf* :files)))
         (fpr (second (getf *lf* :files)))
         (cr (third (getf *lf* :files)))
         (u-gpr (lf-opaque-undef gpr 'rt))
         (u-fpr (lf-opaque-undef fpr 'fd))
         (u-flg (lf-opaque-undef-flag cr 2 1)))
    (labels ((has-form (tree match)
               (or (funcall match tree)
                   (and (consp tree)
                        (or (has-form (car tree) match) (has-form (cdr tree) match))))))
      `(progn
         (format t "logandc2-nat: ~D..~D~%" ,(car r-andc2) ,(cdr r-andc2))
         (format t "bf-sext-has-fit32: ~A~%"
                 ,(if (has-form c-bf-sext (lambda (x) (and (consp x) (eq (car x) 'dec-mk-fit) (eql (second x) 32) (eql (fourth x) 1)))) 1 0))
         (format t "ash1-shl-k8: ~A~%"
                 ,(if (has-form c-shl1 (lambda (x) (equal x '(dec-k 8 2)))) 1 0))
         (format t "ash1-shr-k8: ~A~%"
                 ,(if (has-form c-shr1 (lambda (x) (equal x '(dec-k 8 2)))) 1 0))
         (format t "ash1-sar-k8: ~A~%"
                 ,(if (has-form c-sar1 (lambda (x) (equal x '(dec-k 8 2)))) 1 0))
         (format t "setq-sext-signed64: ~A~%"
                 ,(if (has-form c-setq-sext (lambda (x) (and (consp x) (eq (car x) 'dec-mk-fit) (eql (second x) 64) (eql (fourth x) 1)))) 1 0))
         (format t "setq-widen64: ~A~%"
                 ,(if (has-form c-setq-64 (lambda (x) (equal x '(dec-k 64 0)))) 1 0))
         (format t "opaque-undef-gpr: ~A~%"
                 ,(if (has-form u-gpr (lambda (x) (equal x '(dop undef)))) 1 0))
         (format t "opaque-undef-fpr: ~A~%"
                 ,(if (has-form u-fpr (lambda (x) (equal x '(dop undef)))) 1 0))
         (format t "opaque-undef-flag: ~A~%"
                 ,(if (has-form u-flg (lambda (x) (equal x '(dop undef)))) 1 0))))))

(defun test-fold ()
  (dec-begin-program)
  (let* ((b (dec-new-block 0)))
    (declare (type (unsigned-byte 32) b))
    (dec-vn-reset)
    (setq *dec-vn-block* b *dec-vn-before* 0)
    (let* ((a32 (dec-append b (dec-new-value (dop arg) 32 0 0 0 0)))
           (l16 (dec-append b (dec-new-value (dop arg) 16 0 0 0 1)))
           (b1 (dec-append b (dec-new-value (dop arg) 1 0 0 0 2)))
           (fa (dec-append b (dec-new-value (dop arg) 32 0 0 0 3)))
           (fb (dec-append b (dec-new-value (dop arg) 32 0 0 0 4)))
           ;; 3. dec-mk-fit on concat(a32, l16) -> 32 bits must be trunc, -> 16 bits is l16
           (cat (dec-mk-concat a32 l16))
           (fit32 (dec-mk-fit 32 cat 0))
           (fit16 (dec-mk-fit 16 cat 0))
           ;; 4. dec-mk-select NaN rule
           (nan32 (dec-k 32 #x7FC00000))
           (one32 (dec-k 32 #x3F800000))
           (z32 (dec-k 32 0))
           (div1 (dec-mk (dop fdiv) 32 one32 fa))
           (eq0 (dec-mk (dop feq) 1 fa z32))
           (sel-div0 (dec-mk-select 32 eq0 nan32 div1))
           (mulab (dec-mk (dop fmul) 32 fa fb))
           (sel-mul (dec-mk-select 32 b1 nan32 mulab))
           (f64a (dec-mk-1 (dop ftof) 64 fa))
           (nan64 (dec-k 64 #x7FF8000000000000))
           (sel-ftof (dec-mk-select 64 b1 nan64 f64a))
           ;; legitimate NaN guards still fold:
           (divab (dec-mk (dop fdiv) 32 fa fb))
           (unord-ab (dec-mk (dop funord) 1 fa fb))
           (sel-unord (dec-mk-select 32 unord-ab nan32 divab))
           (both0 (dec-mk (dop and) 1 (dec-mk (dop feq) 1 fa z32) (dec-mk (dop feq) 1 fb z32)))
           (sel-0div0 (dec-mk-select 32 both0 nan32 divab))
           (unord-aa (dec-mk (dop funord) 1 fa fa))
           (sel-ftof-unord (dec-mk-select 64 unord-aa nan64 f64a))
           ;; 6. 1-bit shift with 8-bit count 2
           (shl1 (dec-mk (dop shl) 1 b1 (dec-k 8 2)))
           (shr1 (dec-mk (dop shr) 1 b1 (dec-k 8 2)))
           (sar1 (dec-mk (dop sar) 1 b1 (dec-k 8 2)))
           ;; 10. land / lor with same operand must not fold to 0
           (la1 (dec-mk (dop land) 1 b1 b1))
           (lo1 (dec-mk (dop lor) 1 b1 b1))
           (la32 (dec-mk (dop land) 1 a32 a32))
           (lo32 (dec-mk (dop lor) 1 a32 a32)))
      (declare (type (unsigned-byte 32) a32 l16 b1 fa fb cat fit32 fit16 nan32 one32 z32 div1 eq0 sel-div0
                     mulab sel-mul f64a nan64 sel-ftof divab unord-ab sel-unord both0 sel-0div0 unord-aa
                     sel-ftof-unord shl1 shr1 sar1 la1 lo1 la32 lo32))
      (format t "concat-fit32: ~(~A~) ~D~%" (op-name (dv-op fit32)) (dv-width fit32))
      (format t "concat-fit16-same: ~A~%" (if (= fit16 l16) 1 0))
      (format t "sel-div0-kept: ~(~A~)~%" (op-name (dv-op sel-div0)))
      (format t "sel-mul-kept: ~(~A~)~%" (op-name (dv-op sel-mul)))
      (format t "sel-ftof-kept: ~(~A~)~%" (op-name (dv-op sel-ftof)))
      (format t "sel-unord-folded: ~A~%" (if (= sel-unord divab) 1 0))
      (format t "sel-0div0-folded: ~A~%" (if (= sel-0div0 divab) 1 0))
      (format t "sel-ftof-unord-folded: ~A~%" (if (= sel-ftof-unord f64a) 1 0))
      (format t "shl1-by-2: ~(~A~) ~D~%" (op-name (dv-op shl1)) (dv-imm shl1))
      (format t "shr1-by-2: ~(~A~) ~D~%" (op-name (dv-op shr1)) (dv-imm shr1))
      (format t "sar1-by-2-same: ~A~%" (if (= sar1 b1) 1 0))
      (format t "land-b1-same: ~A~%" (if (= la1 b1) 1 0))
      (format t "lor-b1-same: ~A~%" (if (= lo1 b1) 1 0))
      (format t "land-a32: ~(~A~) ~D~%" (op-name (dv-op la32)) (dv-width la32))
      (format t "lor-a32: ~(~A~) ~D~%" (op-name (dv-op lo32)) (dv-width lo32)))))

(test-fold)
(check-lift-gen)
