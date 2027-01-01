;;;; guest-gcn.lisp - GCN (gfx7) guest decoder and scalar-walk semantics for core:grv lowering.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCN 2 (gfx7, src/isa/gcn, the PS4's shader ISA) as amdgrv.lisp reads an
;;;; instruction: its families mapped onto the shared AMD families (GCN-AFMT),
;;;; its literal, and its semantics for the lane emitter and the scalar walk
;;;; (GCN-GRV-SEM-OPS), from AMD's Sea Islands guide [AMDCI] chapter 13. The
;;;; fields that differ from RDNA are its decoder's (src/isa/gcn/decode.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)  ; amdgrv.lisp names them as a build without GCN reads them too
  (import '(lib.amdsrc:*amd-families* lib.amdsrc:gfmt lib.amdsrc:+amd-vcc-lo+ lib.amdsrc:+amd-vcc-hi+
            lib.amdsrc:+amd-exec-lo+ lib.amdsrc:+amd-exec-hi+ lib.amdsrc:+amd-src-vccz+ lib.amdsrc:+amd-src-execz+
            lib.amdsrc:+amd-src-scc+ lib.amdsrc:+amd-src-vgpr0+
            lib.amdsrc:amd-data-format lib.amdsrc:amd-num-format lib.amdsrc:amd-data-comps lib.amdsrc:amd-data-bits
            lib.amdsrc:amd-image-type lib.amdsrc:amd-image-coords lib.amdsrc:amd-image-array-p
            lib.amdsrc:amd-export-target
            isa.gcn:gcn-smem-offset isa.gcn:gcn-mtbuf-fmt isa.gcn:gcn-vsharp-fmt isa.gcn:gcn-tsharp-size)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *guest-gcn-loaded* t)
  (defun gcn-grv-sem-ops (fmts)
    "(index name width body) of every GCN opcode with semantics in a family of FMTS (lower-case strings)"
    (loop for o in (isa.gcn::gcn-op-list)
          for sem = (isa.gcn:find-gcn-sem (isa.gcn:gcno-name o))
          when (and sem (member (string-downcase (symbol-name (isa.gcn:gcno-format o))) fmts :test #'string=))
            collect (list (isa.gcn:gcno-index o) (isa.gcn:gcno-name o) (isa.gcn:gcns-width sem) (isa.gcn:gcns-body sem))))
  (defun gcn-grv-format (name)
    "the GCN format of the shared family NAME (SMEM is GCN's SMRD)"
    (isa.gcn::find-gcn-format (if (string= (symbol-name name) "SMEM") 'smrd name)))
  (defun gcn-grv-fields (name)
    "((field lsb width) ...) of the shared family NAME"
    (isa.gcn:gcnf-fields (gcn-grv-format name))))

(defmacro define-gcn-afmt ()
  `(defun gcn-afmt (lo)
     "the shared family (GFMT) of the GCN instruction whose first dword is LO, 255 for none"
     (declare (type u32 lo))
     (case (isa.gcn::gcn-format-of lo)
       ,@(loop for f in *amd-families* for i from 0
               collect `(,(isa.gcn::gcnf-index (gcn-grv-format f)) ,i))
       (otherwise 255))))
(define-gcn-afmt)

(defmacro define-gcn-literal-of ()
  (let ((k-ops (loop for o in (isa.gcn::gcn-op-list)
                     for sem = (isa.gcn:find-gcn-sem (isa.gcn:gcno-name o))
                     when (and (string-equal (symbol-name (isa.gcn:gcno-format o)) "vop2") sem
                               (mentions-p (isa.gcn:gcns-body sem) '(isa.gcn::gcn-k)))
                       collect (isa.gcn:gcno-opcode o))))
    ;; a source field of 255 in a format of one dword says so ([AMDCI] 6.2); a vector's second source is a VGPR (VSRC1)
    `(defun gcn-literal-of (lo)
       "1 when the instruction whose first dword is LO carries a 32-bit literal after it"
       (declare (type u32 lo))
       (case (isa.gcn::gcn-format-of lo)
         ,@(loop for f in (isa.gcn:gcn-format-list)
                 for name = (symbol-name (isa.gcn:gcnf-name f))
                 for tests = (append (loop for (field lsb width) in (isa.gcn:gcnf-fields f)
                                           when (member (symbol-name field) '("SRC0" "SSRC0" "SSRC1") :test #'string=)
                                             collect `(= (ldb (byte ,width ,lsb) lo) lib.amdsrc:+amd-src-literal+))
                                     (when (string= name "VOP2")
                                       (mapcar (lambda (c) `(= (isa.gcn:gcn-field vop2 op lo) ,c)) k-ops)))
                 when (and tests (= (isa.gcn:gcnf-width f) 32))
                   collect `(,(isa.gcn::gcnf-index f) (if (or ,@tests) 1 0))
                 when (string= name "SMRD")
                   collect `(,(isa.gcn::gcnf-index f)
                             (if (and (= (isa.gcn:gcn-field smrd imm lo) 0)
                                      (= (isa.gcn:gcn-field smrd offset lo) lib.amdsrc:+amd-src-literal+))
                                 1 0)))
         (otherwise 0)))))
(define-gcn-literal-of)

(defun gcn-insn-dwords (lo)
  (declare (type u32 lo))
  (+ (isa.gcn:gcn-insn-size lo) (gcn-literal-of lo)))

(defun gcn-literal (at lo)
  "the literal of the instruction at AT whose first dword is LO, 0 for none"
  (declare (type u32 at lo))
  (if (= (gcn-literal-of lo) 1) (mem-read 32 (+ at (* 4 (isa.gcn:gcn-insn-size lo))) :le) 0))

(defmacro define-gcn-walk-salu ()
  `(define-amd-walk gw-salu "GCN-" :isa.gcn gcn-grv-sem-ops isa.gcn:gcn-alu-sem-p 1))

(defun gcn-decode* (lo hi) (declare (type u32 lo hi)) (isa.gcn:gcn-decode lo hi))
