;;;; gfx.lisp - RDNA (GFX10 / GFX11) hardware graphics shader encoders & fixed-function VS/PS builders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Encodes GFX10 (Legacy VS / VINTRP / EXP / MIMG) and GFX11 (NGG passthrough HW_GS with
;;;; Attribute Ring MUBUF stores, LDSDIR lds_param_load + VINTERP v_interp_p10/p2_f32, EXP, MIMG)
;;;; instructions directly from AMD's Machine-Readable GPU ISA Specification [AMDMRISA] and
;;;; Mesa 26.3.1 [MESADEV] (src/amd/common/nir/ac_nir_prerast_utils.c, ac_nir_lower_ngg.c,
;;;; src/amd/compiler/instruction_selection/aco_isel_helpers.cpp, src/amd/vulkan/radv_shader_args.c).

(in-package :isa.rdna)

(defconstant +gfx-exp-mrt0+ 0 "EXP target MRT0")
(defconstant +gfx-exp-mrtz+ 8 "EXP target MRTZ (depth)")
(defconstant +gfx-exp-null+ 9 "EXP target NULL (GFX10 dead wave)")
(defconstant +gfx-exp-pos0+ 12 "EXP target POS0")
(defconstant +gfx-exp-prim+ 20 "EXP target PRIM (NGG primitive export)")
(defconstant +gfx-exp-param0+ 32 "EXP target PARAM0..PARAM31 (GFX10 Legacy VS)")

(defmacro rdna-gfx-enc (sym)
  `(values ,(rdna-encode (rdna-gfx-sym sym))))

;; the VOP3 form with its sources 0: RDNA-GFX-EMIT-VOP3 writes all three
(defmacro rdna-gfx-enc-vop3 (sym)
  `(values ,(rdna-encode-vop3 (rdna-gfx-sym sym) :src0 0 :src1 0 :src2 0)))

;;; the graphics instructions' words, each from its family (gen/fmt-<table>.lisp): a generation that does not have the
;;; family refuses the macro where it is used

(defmacro rdna-gfx-exp (target en compr done vm v0 v1 v2 v3)
  "the 64-bit EXP (gfx12's EXPORT) of VGPRs V0..V3; VM and COMPR are said only where the family has them"
  (let* ((g12 (>= (rdna-gfx) 12)) (fmt (if g12 'vexport 'exp)) (name (if g12 'export 'exp)))
    `(rdna-word ,fmt ,(values (rdna-encode name))
       ,@(when (rdna-field-p fmt 'vm) `(:vm ,vm)) :done ,done ,@(when (rdna-field-p fmt 'compr) `(:compr ,compr))
       :target ,target :en ,en :vsrc3 ,v3 :vsrc2 ,v2 :vsrc1 ,v1 :vsrc0 ,v0)))

(defconstant +gfx-vintrp-p0+ 2 "V_INTERP_MOV_F32's VSRC for the parameter P0 (0 is P10, 1 P20)")

(defmacro rdna-gfx-vintrp (sym vdst attr chan vsrc)
  "the 32-bit VINTRP instruction SYM (gfx9, gfx10)"
  `(rdna-word vintrp (rdna-gfx-enc ,sym) :vdst ,vdst :attr ,attr :attr-chan ,chan :vsrc ,vsrc))

(defmacro rdna-gfx-lds-param (vdst attr chan)
  "gfx11's 32-bit LDSDIR lds_param_load v[VDST], attr<ATTR>.<CHAN> wait_vdst:0 (m0 implicit)"
  `(rdna-word ldsdir (rdna-gfx-enc lds_param_load) :attr ,attr :attr-chan ,chan :vdst ,vdst))

(defmacro rdna-gfx-vinterp (sym wait-exp vdst s0 s1 s2)
  "gfx11's 64-bit VINTERP instruction SYM; S0..S2 are 9-bit operands (+SRC-VGPR0+ and a VGPR)"
  `(rdna-word vinterp (rdna-gfx-enc ,sym) :wait-exp ,wait-exp :vdst ,vdst :src0 ,s0 :src1 ,s1 :src2 ,s2))

(defmacro rdna-gfx-vmov-quad0-w0 (vdst)
  "v_mov_b32 v[VDST], its source in the DPP16 dword that follows"
  `(rdna-word vop1 (rdna-gfx-enc v_mov_b32) :vdst ,vdst :src0 +src-dpp16+))

(defmacro rdna-gfx-vmov-quad0-w1 (vsrc)
  "that DPP16 dword: v[VSRC], quad_perm:[0,0,0,0] (DPP-CTRL 0) row_mask:0xf bank_mask:0xf"
  `(rdna-word dpp16 0 :row-mask 15 :bank-mask 15 :src0 ,vsrc))

(defmacro rdna-gfx-store-b128 (offset vdata vaddr srsrc soffset)
  "gfx11's 64-bit MUBUF buffer_store_b128: idxen glc slc, SRSRC in units of 4 SGPRs"
  `(rdna-word mubuf ,(values (rdna-encode 'buffer_store_b128 :glc 1 :slc 1 :idxen 1))
     :offset ,offset :vaddr ,vaddr :vdata ,vdata :srsrc ,srsrc :soffset ,soffset))

(defconstant +gfx-mimg-dim-2d+ 1 "MIMG's DIM of a 2D image (SQ_RSRC_IMG_2D)")

(defmacro rdna-gfx-mimg-sample-2d (vdst vaddr srsrc ssamp)
  "the 64-bit MIMG image_sample_lz dmask:0xf dim:SQ_RSRC_IMG_2D; gfx9's MIMG has no DIM"
  `(rdna-word mimg ,(values (apply #'rdna-encode 'image_sample_lz :dmask 15
                                   (when (rdna-field-p 'mimg 'dim) (list :dim +gfx-mimg-dim-2d+))))
     :vaddr ,vaddr :vdata ,vdst :srsrc ,srsrc :ssamp ,ssamp))

;;; ---- Built-in fixed-function GFX10 (Legacy VS) & GFX11 (NGG HW_GS) clear/passthrough shaders ----

(declaim (type u32 *rdna-gfx-last-vgprs* *rdna-gfx-last-sgprs*))
(defparameter *rdna-gfx-last-vgprs* 4)
(defparameter *rdna-gfx-last-sgprs* 8)

(defun rdna-gfx-put32 (code pc w)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc w))
  (setf (aref code pc) w)
  (1+ pc))

(defun rdna-gfx-put64 (code pc w)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc) (type u64 w))
  (setf (aref code pc) (wrap 32 w)
        (aref code (1+ pc)) (wrap 32 (ash w -32)))
  (+ pc 2))

(defun rdna-gfx-emit-vop1 (code pc base vdst src0)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc base vdst src0))
  (rdna-gfx-put32 code pc (rdna-word vop1 base :vdst vdst :src0 src0)))

(defun rdna-gfx-emit-vop2 (code pc base vdst src0 vsrc1)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc base vdst src0 vsrc1))
  (rdna-gfx-put32 code pc (rdna-word vop2 base :vdst vdst :vsrc1 vsrc1 :src0 src0)))

(defun rdna-gfx-emit-vop3 (code pc base vdst s0 s1 s2)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc vdst s0 s1 s2) (type u64 base))
  (rdna-gfx-put64 code pc (rdna-word vop3a base :vdst vdst :src0 s0 :src1 s1 :src2 s2)))

(defun rdna-gfx-emit-sop1 (code pc base sdst ssrc0)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc base sdst ssrc0))
  (rdna-gfx-put32 code pc (rdna-word sop1 base :sdst sdst :ssrc0 ssrc0)))

(defun rdna-gfx-emit-sop2 (code pc base sdst ssrc0 ssrc1)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc base sdst ssrc0 ssrc1))
  (rdna-gfx-put32 code pc (rdna-word sop2 base :sdst sdst :ssrc1 ssrc1 :ssrc0 ssrc0)))

(defun rdna-gfx-emit-sopp (code pc base simm16)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc base simm16))
  (rdna-gfx-put32 code pc (rdna-word sopp base :simm16 simm16)))

(defun rdna-gfx-mov-v-imm (code pc vdst imm)
  (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 pc vdst imm))
  (if (<= imm 64)
      (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) vdst (+ 128 imm))
      (let ((p (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) vdst 255)))
        (declare (type u32 p))
        (rdna-gfx-put32 code p imm))))

(defmacro rdna-define-gfx-shader-builders ()
  (let* ((gfx (rdna-gfx))
         (g11 (= gfx 11))
         (g10 (= gfx 10)))
    `(progn
       (defun rdna-build-gfx-clear-ps (code)
         "build wave32 FP16_ABGR clear Pixel Shader exporting s[0:3] RGBA to MRT0 -> dword count"
         (declare (type (simple-array (unsigned-byte 32) (32768)) code))
         ,(if (or g10 g11)
              `(let ((pc 0))
                 (declare (type u32 pc))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 1 1))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 3 3))
                 (setq pc (rdna-gfx-emit-vop2 code pc (rdna-gfx-enc v_cvt_pkrtz_f16_f32) 0 0 1))
                 (setq pc (rdna-gfx-emit-vop2 code pc (rdna-gfx-enc v_cvt_pkrtz_f16_f32) 1 2 3))
                 (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-mrt0+ ,(if g11 3 15) 1 1 1 0 1 0 0)))
                 (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                 (setq *rdna-gfx-last-vgprs* 4 *rdna-gfx-last-sgprs* 8)
                 pc)
              `(progn code 0)))

       (defun rdna-build-gfx-clear-ps32 (code)
         "build wave32 32_ABGR clear Pixel Shader exporting uncompressed f32 s[0:3] RGBA to MRT0 -> dword count"
         (declare (type (simple-array (unsigned-byte 32) (32768)) code))
         ,(if (or g10 g11)
              `(let ((pc 0))
                 (declare (type u32 pc))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 0 0))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 1 1))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 2 2))
                 (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 3 3))
                 (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-mrt0+ 15 0 1 1 0 1 2 3)))
                 (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                 (setq *rdna-gfx-last-vgprs* 4 *rdna-gfx-last-sgprs* 8)
                 pc)
              `(progn code 0)))

       (defun rdna-build-gfx-resolve-ps (code)
         "build wave32 32_R TMU resolve PS sampling (v2,v3)=pos_xy via T#/S# at s[0:1] -> dword count"
         (declare (type (simple-array (unsigned-byte 32) (32768)) code))
         ,(if (or g10 g11)
              `(let ((pc 0))
                 (declare (type u32 pc))
                 ;; s_load_dwordx8 s[8:15], s[0:1], 0  (T#) & s_load_dwordx4 s[16:19], s[0:1], 32 (S#)
                 (setq pc (rdna-gfx-put64 code pc (rdna-smem-word (rdna-gfx-enc s_load_dwordx8) 8 0 0)))
                 (setq pc (rdna-gfx-put64 code pc (rdna-smem-word (rdna-gfx-enc s_load_dwordx4) 16 0 32)))
                 (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_waitcnt) (rdna-waitcnt-simm16 lgkm)))
                 (setq pc (rdna-gfx-put64 code pc (rdna-gfx-mimg-sample-2d 4 2 2 4)))
                 (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_waitcnt) (rdna-waitcnt-simm16 vm)))
                 (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-mrt0+ 1 0 1 1 4 5 6 7)))
                 (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                 (setq *rdna-gfx-last-vgprs* 8 *rdna-gfx-last-sgprs* 24)
                 pc)
              `(progn code 0)))

       (defun rdna-build-gfx-clear-vs (code)
         "build wave32 1-triangle fullscreen clear VS (GFX10 Legacy VS; GFX11 NGG HW_GS passthrough) -> dword count"
         (declare (type (simple-array (unsigned-byte 32) (32768)) code))
         ,(cond
            (g10
             `(let ((pc 0))
                (declare (type u32 pc))
                (setq pc (rdna-gfx-mov-v-imm code pc 3 #x40400000))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_eq_u32) 4 (+ 256 0) (+ 128 1) 128))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cndmask_b32) 1 243 (+ 256 3) 4))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_eq_u32) 4 (+ 256 0) (+ 128 2) 128))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cndmask_b32) 2 243 (+ 256 3) 4))
                (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 3 0))
                (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 4 242))
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-pos0+ 15 0 1 0 1 2 3 4)))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                (setq *rdna-gfx-last-vgprs* 5 *rdna-gfx-last-sgprs* 8)
                pc))
            (g11
             `(let ((pc 0) (br-vtx 0))
                (declare (type u32 pc br-vtx))
                ;; Merged ES+GS ABI: s3=merged_wave_info, s8=z_clear, v0=passthrough prim, v5=vertex_id.
                ;; GFX11 merged shaders enter with partial EXEC_LO; set EXEC_LO = -1 before computing lane IDs.
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_mbcnt_lo_u32_b32) 6 193 128 128))
                ;; Early primitive export: lanes < num_gs_threads ((s3 >> 8) & 0xFF)
                (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_bfe_u32) 10 3 255))
                (setq pc (rdna-gfx-put32 code pc #x00080008))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 10 (+ 256 6) 128))
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_cbranch_execz) 2))
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-prim+ 1 0 1 0 0 0 0 0)))
                ;; Vertex export: lanes < num_es_threads (s3 & 0xFF)
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_and_b32) 10 3 255))
                (setq pc (rdna-gfx-put32 code pc #x000000FF))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 10 (+ 256 6) 128))
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16))
                (setq br-vtx pc)
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_cbranch_execz) 0))
                (setq pc (rdna-gfx-mov-v-imm code pc 3 #x40400000))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_eq_u32) 12 (+ 256 5) (+ 128 1) 128))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cndmask_b32) 1 243 (+ 256 3) 12))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_eq_u32) 12 (+ 256 5) (+ 128 2) 128))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cndmask_b32) 2 243 (+ 256 3) 12))
                (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 3 8))
                (setq pc (rdna-gfx-emit-vop1 code pc (rdna-gfx-enc v_mov_b32) 4 242))
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-pos0+ 15 0 1 0 1 2 3 4)))
                (setf (aref code br-vtx) (rdna-dword-replace sopp simm16 (aref code br-vtx) (- pc (1+ br-vtx))))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                (setq *rdna-gfx-last-vgprs* 8 *rdna-gfx-last-sgprs* 20)
                pc))
            (t `(progn code 0))))

       (defun rdna-build-gfx-vs (code nvary)
         "build wave32 passthrough VS fetching POS0 + NVARY (0..15) vec4s (GFX10 Legacy VS; GFX11 NGG HW_GS
          with Attribute Ring MUBUF stores & has_attr_ring_wait_bug waitcnt) -> dword count"
         (declare (type (simple-array (unsigned-byte 32) (32768)) code) (type u32 nvary))
         (when (> nvary 15) (return-from rdna-build-gfx-vs 0))
         ,(cond
            (g10
             `(let ((pc 0) (stride (* (1+ nvary) 16)) (maxv (+ 4 (* 4 (1+ nvary)))))
                (declare (type u32 pc stride maxv))
                (setq pc (rdna-gfx-mov-v-imm code pc 2 stride))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_mul_lo_u32) 1 (+ 256 0) (+ 256 2) 128))
                (dotimes (k (1+ nvary))
                  (setq pc (rdna-gfx-put64 code pc
                                           (rdna-word global (rdna-gfx-enc global_load_dwordx4)
                                             :offset (* 16 k) :addr 1 :vdst (+ 4 (* 4 k))))))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_waitcnt) (rdna-waitcnt-simm16 vm)))
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-pos0+ 15 0 1 0 4 5 6 7)))
                (dotimes (k nvary)
                  (let ((vb (+ 8 (* 4 k))))
                    (declare (type u32 vb))
                    (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp (+ +gfx-exp-param0+ k) 15 0 0 0
                                                                   vb (1+ vb) (+ vb 2) (+ vb 3))))))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                (setq *rdna-gfx-last-vgprs* maxv *rdna-gfx-last-sgprs* 8)
                pc))
            (g11
             `(let ((pc 0) (br-vtx 0) (stride (* (1+ nvary) 16)) (maxv (+ 8 (* 4 (1+ nvary)))))
                (declare (type u32 pc br-vtx stride maxv))
                ;; Merged ES+GS ABI: s3=merged_wave_info, s5=gs_attr_offset, s[8:9]=vtx_va,
                ;; s[12:15]=attr_ring V# (srsrc=3 when nvary>0), v0=passthrough prim, v5=vertex_id.
                ;; GFX11 merged shaders enter with partial EXEC_LO; set EXEC_LO = -1 before computing lane IDs.
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_mbcnt_lo_u32_b32) 6 193 128 128))
                ;; Early primitive export: lanes < num_gs_threads ((s3 >> 8) & 0xFF)
                (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_bfe_u32) 10 3 255))
                (setq pc (rdna-gfx-put32 code pc #x00080008))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 10 (+ 256 6) 128))
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_cbranch_execz) 2))
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-prim+ 1 0 1 0 0 0 0 0)))
                ;; Vertex fetch: lanes < num_es_threads (s3 & 0xFF)
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_and_b32) 10 3 255))
                (setq pc (rdna-gfx-put32 code pc #x000000FF))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 10 (+ 256 6) 128))
                (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16))
                (setq br-vtx pc)
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_cbranch_execz) 0))
                (setq pc (rdna-gfx-mov-v-imm code pc 7 stride))
                (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_mul_lo_u32) 7 (+ 256 5) (+ 256 7) 128))
                (dotimes (k (1+ nvary))
                  (setq pc (rdna-gfx-put64 code pc
                                           (rdna-word global (rdna-gfx-enc global_load_dwordx4)
                                             :offset (* 16 k) :addr 7 :saddr 8 :vdst (+ 8 (* 4 k))))))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_waitcnt) (rdna-waitcnt-simm16 vm)))
                ;; Attribute ring stores (8-lane aligned EXEC, local_invocation_index in v7, wait vscnt before pos0)
                (when (> nvary 0)
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_bfe_u32) 18 3 255))
                  (setq pc (rdna-gfx-put32 code pc #x00040018))
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_lshl_b32) 18 18 (+ 128 5)))
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_add_u32) 11 10 (+ 128 7)))
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_and_b32) 11 11 (+ 192 8)))
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_and_b32) 17 5 255))
                  (setq pc (rdna-gfx-put32 code pc #x00007FFF))
                  (setq pc (rdna-gfx-emit-sop2 code pc (rdna-gfx-enc s_lshl_b32) 17 17 (+ 128 9)))
                  (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                  (setq pc (rdna-gfx-emit-vop2 code pc (rdna-gfx-enc v_add_nc_u32) 7 18 6))
                  (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 11 (+ 256 6) 128))
                  (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16))
                  (dotimes (k nvary)
                    (setq pc (rdna-gfx-put64 code pc (rdna-gfx-store-b128 (* 16 k) (+ 12 (* 4 k)) 7 3 17))))
                  (setq pc (rdna-gfx-put32 code pc ,(wrap 32 (rdna-encode 's_waitcnt_vscnt :sdst +src-null+ :simm16 0))))
                  (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 193))
                  (setq pc (rdna-gfx-emit-vop3 code pc (rdna-gfx-enc-vop3 v_cmp_gt_u32) 16 10 (+ 256 6) 128))
                  (setq pc (rdna-gfx-emit-sop1 code pc (rdna-gfx-enc s_mov_b32) +src-exec-lo+ 16)))
                ;; Position export (last export after attr ring waitcnt, avoiding GFX11 has_attr_ring_wait_bug)
                (setq pc (rdna-gfx-put64 code pc (rdna-gfx-exp +gfx-exp-pos0+ 15 0 1 0 8 9 10 11)))
                (setf (aref code br-vtx) (rdna-dword-replace sopp simm16 (aref code br-vtx) (- pc (1+ br-vtx))))
                (setq pc (rdna-gfx-emit-sopp code pc (rdna-gfx-enc s_endpgm) 0))
                (setq *rdna-gfx-last-vgprs* maxv *rdna-gfx-last-sgprs* 24)
                pc))
            (t `(progn code nvary 0)))))))

(rdna-define-gfx-shader-builders)
