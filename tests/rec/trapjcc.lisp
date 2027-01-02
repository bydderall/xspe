;;;; trapjcc.lisp - fused single-comparison :trap branch on x86-64
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun tree-has-p (sym form)
  (cond ((eq form sym) t)
        ((consp form) (or (tree-has-p sym (car form)) (tree-has-p sym (cdr form))))
        (t nil)))

(unless *rec-gen-trap-cc-fn*
  (error "trapjcc: *rec-gen-trap-cc-fn* is nil on x86-64"))

(let* ((*rec-gen-step* 'rec-step)
       (ra '(:leaf (:reg isa.spu::ra)))
       (rb '(:leaf (:reg isa.spu::rb)))
       (cases (list (list "64-ne" (list :cc 'isa.x86::cmp.r/m64.r64 'isa.x86::setne.r/m8) 'isa.x86::jne.rel32 'isa.x86::setne.r/m8)
                    (list "64-sl" (list :cc 'isa.x86::cmp.r/m64.r64 'isa.x86::setl.r/m8)  'isa.x86::jl.rel32  'isa.x86::setl.r/m8)
                    (list "64-ul" (list :cc 'isa.x86::cmp.r/m64.r64 'isa.x86::setb.r/m8)  'isa.x86::jb.rel32  'isa.x86::setb.r/m8)
                    (list "32-sl" (list :cc 'isa.x86::cmp.r/m32.r32 'isa.x86::setl.r/m8)  'isa.x86::jl.rel32  'isa.x86::setl.r/m8)))
       (add-plan (list :op 'isa.x86::add.r/m64.r64 :i64 '(:i64 :i64) ra rb))
       (plan1 nil))
  ;; 1. Signed vs unsigned and 32-bit vs 64-bit fused vs unfused
  (dolist (c cases)
    (destructuring-bind (label op jcc setcc) c
      (let* ((plan (list :op op :i64 '(:i64 :i64) ra rb))
             (writes (list (cons '(:trap) plan)))
             (hook (funcall *rec-gen-trap-cc-fn* plan))
             (fused (gen-variant-1 writes))
             (unfused (let ((*rec-gen-trap-cc-fn* nil)) (gen-variant-1 writes))))
        (unless plan1 (setq plan1 plan))
        (unless (and (consp hook) (eq (first hook) 'rec-trap-jcc) (tree-has-p jcc hook))
          (error "trapjcc ~A: unexpected hook ~S" label hook))
        (unless (and (tree-has-p 'rec-trap-jcc fused)
                     (tree-has-p jcc fused)
                     (not (tree-has-p 'rec-trap-check fused))
                     (not (tree-has-p setcc fused))
                     (not (tree-has-p 'isa.x86::movzx.r32.r/m8 fused)))
          (error "trapjcc ~A: fused form did not eliminate setcc/movzx/trap-check" label))
        (unless (and (tree-has-p 'rec-trap-check unfused)
                     (tree-has-p setcc unfused)
                     (not (tree-has-p 'rec-trap-jcc unfused)))
          (error "trapjcc ~A: unfused baseline missing trap-check/setcc" label))
        (format t "~A: fused -> ~A (unfused uses ~A + rec-trap-check)~%" label jcc setcc))))

  ;; 2. Early trap (early-trap t) with another write: fuses because trap runs first
  (let* ((writes (list (cons '(:gpr isa.spu::rt) add-plan) (cons '(:trap) plan1)))
         (fused (gen-variant-1 writes :compute nil nil t)))
    (unless (and (tree-has-p 'rec-trap-jcc fused) (not (tree-has-p 'rec-trap-check fused)))
      (error "trapjcc: early-trap did not fuse"))
    (format t "early-trap: fused~%"))

  ;; 3. Non-fusion guard 1: intervening flag-clobbering ADD after (:trap), early=nil
  (let* ((writes (list (cons '(:trap) plan1) (cons '(:gpr isa.spu::rt) add-plan)))
         (res (gen-variant-1 writes)))
    (unless (and (tree-has-p 'rec-trap-check res) (not (tree-has-p 'rec-trap-jcc res)))
      (error "trapjcc: intervening ADD must prevent fusion"))
    (format t "guard-intervening-add: unfused~%"))

  ;; 4. Non-fusion guard 2: shared :trap root
  (let* ((writes (list (cons '(:gpr isa.spu::rt) plan1) (cons '(:trap) plan1)))
         (res (gen-variant-1 writes)))
    (unless (and (tree-has-p 'rec-trap-check res) (not (tree-has-p 'rec-trap-jcc res)))
      (error "trapjcc: shared :trap root must prevent fusion"))
    (format t "guard-shared-root: unfused~%"))

  ;; 5. Emitted x86-64 machine bytes: CMP + JNE vs CMP + SETNE + MOVZX + TEST + JNE
  (let ((fused-bytes 0) (unfused-bytes 0))
    (setq *rec-pos* 0)
    (rec-x86 (rec-form isa.x86::cmp.r/m64.r64) 1 0 0 0)
    (rec-trap-jcc (rec-form isa.x86::jne.rel32))
    (setq fused-bytes *rec-pos*)
    (setq *rec-pos* 0)
    (rec-x86 (rec-form isa.x86::cmp.r/m64.r64) 1 0 0 0)
    (rec-x86 (rec-form isa.x86::setne.r/m8) 0 0 0 0)
    (rec-x86 (rec-form isa.x86::movzx.r32.r/m8) 0 0 0 0)
    (rec-trap-check 0)
    (setq unfused-bytes *rec-pos*)
    (unless (< fused-bytes unfused-bytes)
      (error "trapjcc: expected fused (~D) < unfused (~D)" fused-bytes unfused-bytes))
    (format t "bytes: fused=~D unfused=~D saved=~D~%" fused-bytes unfused-bytes (- unfused-bytes fused-bytes))))

(format t "trapjcc: OK~%")
