;;;; rdnaforms.lisp - the RDNA 2 forms grv's AMD back end names, and what each is, read from its description (rdna.lisp, grvrdna.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The run time (grvrdna.lisp, its plans file) reads it without isel's core; rdna.lisp makes the :rdna-grv tiles
;;;; from it at build time.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(rdna-grv-tile-emit *rdna-grv-tile-specs*))

  ;; Each entry: an opcode of the RDNA 2 table that the plans may name, or (opcode &key cost approx): APPROX the grv
  ;; kind whose meaning the form takes for the approximate match, COST its units (1). The rest (the class, the operands,
  ;; whether its immediates are floats) RDNA-GRV-FORM reads from the opcode's family and semantics
  (defparameter *rdna-grv-tile-specs*
    '(;; 32-bit integer VALU
      "v_add_nc_u32" "v_sub_nc_u32" "v_mul_lo_u32" "v_and_b32" "v_or_b32" "v_xor_b32" "v_not_b32"
      "v_lshlrev_b32" "v_lshrrev_b32" "v_ashrrev_i32" "v_min_u32" "v_max_u32" "v_min_i32" "v_max_i32"
      "v_bfrev_b32" "v_cndmask_b32"
      ;; 3-operand RDNA integer fusions (discovered and proved by grvrules.lisp)
      "v_add3_u32" "v_lshl_add_u32" "v_add_lshl_u32" "v_lshl_or_b32" "v_and_or_b32" "v_or3_b32" "v_xad_u32"
      "v_bcnt_u32_b32"
      ;; 32-bit integer compares (write a wave32 SGPR lane mask via VOP3 VOPC)
      "v_cmp_eq_u32" "v_cmp_ne_u32" "v_cmp_lt_u32" "v_cmp_le_u32" "v_cmp_gt_u32" "v_cmp_ge_u32" "v_cmp_lt_i32"
      "v_cmp_le_i32" "v_cmp_gt_i32" "v_cmp_ge_i32"
      ;; wave32 boolean lane masks (one bit per lane in an SGPR)
      "s_and_b32" "s_or_b32" "s_xor_b32" "s_not_b32" "s_andn2_b32" "s_orn2_b32"
      ;; 32-bit float VALU (exact IEEE binary32, RNE, denormals preserved)
      "v_add_f32" "v_sub_f32" "v_mul_f32" "v_fma_f32" "v_min_f32" "v_max_f32" "v_floor_f32" "v_trunc_f32"
      "v_rndne_f32" "v_cvt_i32_f32" "v_cvt_u32_f32" "v_cvt_f32_i32" "v_cvt_f32_u32" "v_cvt_f32_f16"
      ;; quarter-rate float transcendentals (approximate; matched for :approx-ok under unsafe float model)
      ("v_rcp_f32" :approx "frcp" :cost 4) ("v_rsq_f32" :approx "frsq" :cost 4)
      ("v_sqrt_f32" :approx "fsqrt" :cost 4) ("v_exp_f32" :approx "fex2" :cost 4)
      ("v_log_f32" :approx "flg2" :cost 4)
      ;; 32-bit float compares (write wave32 SGPR lane mask)
      "v_cmp_lt_f32" "v_cmp_le_f32" "v_cmp_eq_f32" "v_cmp_lg_f32"))

  (defun rdna-grv-spec (op)
    "the options (&key cost approx) of form OP"
    (let ((s (or (find op *rdna-grv-tile-specs* :key (lambda (e) (if (consp e) (car e) e)) :test #'string=)
                 (error "rdnaforms: no form ~A" op))))
      (if (consp s) (cdr s) nil)))

  (defun rdna-grv-form-sem (op)
    "the semantics of form OP: the RDNA 2 name's, or the model's own name's where its table has that alone (gfx9)"
    (or (isa.rdna:find-rdna-sem op)
        (isa.rdna:find-rdna-sem (isa.rdna:rdna-gfx-sym (find-symbol (string-upcase op) :isa.rdna)))
        (error "rdnaforms: no semantics for ~A" op)))

  (defun rdna-grv-form (op)
    "form OP -> its symbol in the model, class, result kind, operands' kinds in the order s0 s1 s2, and whether its
     immediates are floats. The class: :salu-bool, an operation of the scalar unit on lane masks (SOP1, SOP2); :vopc, a
     compare, whose VOP3 form writes a lane mask; :vop3-cnd, one that reads VCC, its VOP3 form's last source; :vop3"
    (let* ((sym (isa.rdna:rdna-gfx-sym (find-symbol (string-upcase op) :isa.rdna)))
           (family (second (or (assoc sym (isa.rdna::rdna-encodings) :test #'string=)
                               (error "rdnaforms: the model has no opcode ~A" sym))))
           (salu (member family '(sop1 sop2) :test #'string=))
           (sources 0) (vcc nil) (float nil))
      (labels ((walk (form)
                 (cond ((eq form :f32) (setq float t))
                       ((atom form) nil)
                       ((eq (car form) 'isa.rdna::rdna-s) (setq sources (max sources (1+ (second form)))))
                       ((eq (car form) 'isa.rdna::rdna-vcc) (setq vcc t))
                       (t (mapc #'walk form)))))
        (walk (mapcar #'isa.rdna::rdna-normalize-float (isa.rdna:rdnas-body (rdna-grv-form-sem op)))))
      (let ((cls (cond (salu :salu-bool) ((string= family 'vopc) :vopc) (vcc :vop3-cnd) (t :vop3))))
        (values sym cls (if (member cls '(:salu-bool :vopc)) :bool :u32)
                (append (make-list sources :initial-element (if salu :bool :u32)) (if vcc '(:bool) nil))
                float))))

  (defun rdna-grv-tile-emit (op)
    "(rdna-sym class nargs float-p) of form OP"
    (rdna-grv-spec op) ; (a form of the table)
    (multiple-value-bind (sym cls rkind okinds float) (rdna-grv-form op)
      (declare (ignore rkind))
      (list sym cls (length okinds) (if float 1 0)))))
