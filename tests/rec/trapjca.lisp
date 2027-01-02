;;;; trapjca.lisp - fused single-comparison :trap branch on A64
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun tree-has-p (sym form)
  (cond ((eq form sym) t)
        ((consp form) (or (tree-has-p sym (car form)) (tree-has-p sym (cdr form))))
        (t nil)))

(unless *rec-gen-trap-cc-fn*
  (error "trapjca: *rec-gen-trap-cc-fn* is nil on A64"))

(defun find-a64-cset-op (width want-code)
  (let ((hit (find-if (lambda (tl)
                        (let ((op (getf tl :op)))
                          (and (consp op) (eq (first op) :cc) (eq (second op) :cmp)
                               (eql (third op) width) (eql (getf tl :cond) want-code)
                               (null (fifth op)) (eq (sixth op) :cset))))
                      (isel::a64-tiles))))
    (unless hit (error "trapjca: no A64 :cc ~D cond=~D :cset tile" width want-code))
    (values (getf hit :op) (getf hit :cond))))

(let* ((*rec-gen-step* 'rec-step)
       (rn '(:leaf (:reg isa.a64::rn)))
       (rm '(:leaf (:reg isa.a64::rm)))
       (cases (list (list "64-ne" 64 (a64-cond :ne))
                    (list "64-sl" 64 (a64-cond :lt))
                    (list "64-ul" 64 (a64-cond :lo))
                    (list "32-sl" 32 (a64-cond :lt))))
       (add-op (getf (find-if (lambda (tl) (equal (getf tl :op) "add-addsub-shift-64")) (isel::a64-tiles)) :op))
       (add-plan (list :op add-op :i64 '(:i64 :i64) rn rm))
       (plan1 nil))
  ;; 1. Signed vs unsigned and 32-bit vs 64-bit fused vs unfused
  (dolist (c cases)
    (destructuring-bind (label width cname) c
      (multiple-value-bind (op code) (find-a64-cset-op width cname)
        (let* ((plan (list :op op :i64 '(:i64 :i64) rn rm))
               (writes (list (cons '(:trap) plan)))
               (hook (funcall *rec-gen-trap-cc-fn* plan))
               (fused (gen-variant-1 writes))
               (unfused (let ((*rec-gen-trap-cc-fn* nil)) (gen-variant-1 writes))))
          (unless plan1 (setq plan1 plan))
          (unless (equal hook `(rec-a64-bcond ,code))
            (error "trapjca ~A: unexpected hook ~S" label hook))
          (unless (and (tree-has-p 'rec-a64-bcond fused)
                       (not (tree-has-p 'rec-trap-check fused))
                       (not (tree-has-p 'isa.a64::csinc-64 fused))
                       (not (tree-has-p 'isa.a64::csinc-32 fused)))
            (error "trapjca ~A: fused form did not eliminate cset/trap-check" label))
          (unless (and (tree-has-p 'rec-trap-check unfused)
                       (not (tree-has-p 'rec-a64-bcond unfused)))
            (error "trapjca ~A: unfused baseline missing trap-check" label))
          (format t "~A: fused -> b.cond(~D)~%" label code)))))

  ;; 2. Early trap (early-trap t) with another write: fuses
  (let* ((writes (list (cons '(:gpr isa.a64::rd) add-plan) (cons '(:trap) plan1)))
         (fused (gen-variant-1 writes :compute nil nil t)))
    (unless (and (tree-has-p 'rec-a64-bcond fused) (not (tree-has-p 'rec-trap-check fused)))
      (error "trapjca: early-trap did not fuse"))
    (format t "early-trap: fused~%"))

  ;; 3. Non-fusion guard 1: intervening write after (:trap), early=nil
  (let* ((writes (list (cons '(:trap) plan1) (cons '(:gpr isa.a64::rd) add-plan)))
         (res (gen-variant-1 writes)))
    (unless (and (tree-has-p 'rec-trap-check res) (not (tree-has-p 'rec-a64-bcond res)))
      (error "trapjca: intervening write must prevent fusion"))
    (format t "guard-intervening-write: unfused~%"))

  ;; 4. Non-fusion guard 2: shared :trap root
  (let* ((writes (list (cons '(:gpr isa.a64::rd) plan1) (cons '(:trap) plan1)))
         (res (gen-variant-1 writes)))
    (unless (and (tree-has-p 'rec-trap-check res) (not (tree-has-p 'rec-a64-bcond res)))
      (error "trapjca: shared :trap root must prevent fusion"))
    (format t "guard-shared-root: unfused~%"))

  ;; 5. FP :fcc plan stays unfused
  (let ((fcc-plan (list :op '(:fcc :f64 :lt :cset) :i64 '(:f64 :f64) rn rm)))
    (when (funcall *rec-gen-trap-cc-fn* fcc-plan)
      (error "trapjca: FP :fcc plan must stay unfused"))
    (format t "guard-fcc: unfused~%")))

;; 6. Bit-exact execution on isa.a64: fused CMP+B.cond (8 bytes) vs unfused CMP+CSET+ADDS+CBNZ (12 bytes trap)
(defconstant +tj-code+ #x10000)
(defconstant +tj-ret+  #x90000)
(host-wmem-reserve 39)

(defun tj-run (len x1 x2)
  (let ((cpu (isa.a64:make-a64)))
    (dotimes (i len)
      (with-isa (isa.a64::a64) (set-mem 8 (+ +tj-code+ i) (aref *rec-code* i))))
    (setf (aref (isa.a64:a64-x cpu) 1) (ldb (byte 64 0) x1)
          (aref (isa.a64:a64-x cpu) 2) (ldb (byte 64 0) x2)
          (aref (isa.a64:a64-x cpu) 30) +tj-ret+
          (isa.a64:a64-pc cpu) +tj-code+)
    (loop for step from 0 below 40
          for pc = (isa.a64:a64-pc cpu)
          until (or (= pc +tj-ret+) (/= (isa.a64:a64-exc cpu) 0))
          do (isa.a64:a64-step cpu))
    (unless (and (= (isa.a64:a64-exc cpu) 0) (= (isa.a64:a64-pc cpu) +tj-ret+))
      (error "trapjca: exec failed pc=~X exc=~D" (isa.a64:a64-pc cpu) (isa.a64:a64-exc cpu)))
    (aref (isa.a64:a64-x cpu) 0)))

(defun tj-emit-and-run (cond-code fused-p x1 x2)
  (setq *rec-pos* 0)
  (let ((p0 *rec-pos*) (br 0) (trap-bytes 0))
    (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn 1 :rm 2 :shift 0 :imm6 0))
    (if fused-p
        (progn
          (setq br (rec-a64-bcond cond-code))
          (setq trap-bytes (- *rec-pos* p0)))
        (progn
          (rec-a64 (a64w csinc-64 :rd 3 :rn +a64-zr+ :rm +a64-zr+ :cond (logxor cond-code 1)))
          ;; Intervening ADDS XZR, XZR, #0 clobbers NZCV (sets Z=1, N=0, C=1, V=0)
          (rec-a64 (a64w adds-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 0))
          (setq br (rec-trap-check 3))
          (setq trap-bytes (- *rec-pos* p0 4))))
    ;; Not-taken path: X0 = 0; RET
    (rec-a64 (a64w movz-64 :rd 0 :hw 0 :imm16 0))
    (rec-a64 (a64w ret :rn 30))
    ;; Taken trap path: X0 = 1; RET
    (rec-patch-rel32 br)
    (rec-a64 (a64w movz-64 :rd 0 :hw 0 :imm16 1))
    (rec-a64 (a64w ret :rn 30))
    (values (tj-run *rec-pos* x1 x2) trap-bytes)))

(let ((lt (a64-cond :lt)) (lo (a64-cond :lo)))
  (multiple-value-bind (r1 bf) (tj-emit-and-run lt t -1 0)
    (multiple-value-bind (r2 _) (tj-emit-and-run lo t -1 0)
      (multiple-value-bind (r3 _) (tj-emit-and-run lt t 0 -1)
        (multiple-value-bind (r4 _) (tj-emit-and-run lo t 0 -1)
          (multiple-value-bind (r5 bu) (tj-emit-and-run lt nil -1 0)
            (multiple-value-bind (r6 _) (tj-emit-and-run lt nil 5 0)
              (declare (ignore _))
              (unless (and (= r1 1) (= r2 0) (= r3 0) (= r4 1) (= r5 1) (= r6 0))
                (error "trapjca: wrong exec outcomes ~D ~D ~D ~D ~D ~D" r1 r2 r3 r4 r5 r6))
              (unless (and (= bf 8) (= bu 12))
                (error "trapjca: unexpected bytes fused=~D unfused=~D" bf bu))
              (format t "exec: signed/unsigned + ADDS-clobber OK (bytes: fused=~D unfused=~D saved=~D)~%"
                      bf bu (- bu bf)))))))))

(format t "trapjca: OK~%")
