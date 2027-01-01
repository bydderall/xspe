;;;; grvdecl.lisp - cross-ISA verification of src/core/grvdecl.lisp (DEFREGS/DEFINSN derivation & grvenc bridge).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *gd-pass* 0)
(defvar *gd-fail* 0)

(defun gd-chk (label got want)
  (if (equal got want)
      (incf *gd-pass*)
      (progn
        (incf *gd-fail*)
        (format t "FAIL ~A: got ~S, want ~S~%" label got want))))

;; 1. DEFREGS register-file layout derivation across 4 GPU ISAs (CUDA, DXBC, SM89, Adreno ir3)
(gd-chk "cuda-gpr-count"    (grv-isa-gpr-count 'isa.cuda::cuda) 64)
(gd-chk "cuda-gpr-width"    (grv-isa-gpr-width 'isa.cuda::cuda) 64)
(gd-chk "cuda-zero-reg"     (grv-isa-zero-reg 'isa.cuda::cuda) nil)
(gd-chk "cuda-alloc-regs"   (grv-isa-alloc-regs 'isa.cuda::cuda) 64)
(gd-chk "cuda-pred-count"   (grv-isa-pred-count 'isa.cuda::cuda) 64)

(gd-chk "dxbc-gpr-count"    (grv-isa-gpr-count 'isa.dxbc::dxbc) 64)
(gd-chk "dxbc-gpr-width"    (grv-isa-gpr-width 'isa.dxbc::dxbc) 32)
(gd-chk "dxbc-zero-reg"     (grv-isa-zero-reg 'isa.dxbc::dxbc) nil)
(gd-chk "dxbc-alloc-regs"   (grv-isa-alloc-regs 'isa.dxbc::dxbc) 64)
(gd-chk "dxbc-pred-count"   (grv-isa-pred-count 'isa.dxbc::dxbc) 0)

(gd-chk "sm89-gpr-count"    (grv-isa-gpr-count 'isa.nvsass::sm89) 256)
(gd-chk "sm89-gpr-width"    (grv-isa-gpr-width 'isa.nvsass::sm89) 32)
(gd-chk "sm89-zero-reg"     (grv-isa-zero-reg 'isa.nvsass::sm89) 255)
(gd-chk "sm89-alloc-pair"   (grv-isa-alloc-regs 'isa.nvsass::sm89 :pair-align 2) 254)
(gd-chk "sm89-pred-count"   (grv-isa-pred-count 'isa.nvsass::sm89) 8)

(gd-chk "ir3-gpr-count"     (grv-isa-gpr-count 'isa.adreno::ir3) 256)
(gd-chk "ir3-gpr-width"     (grv-isa-gpr-width 'isa.adreno::ir3) 32)
(gd-chk "ir3-zero-reg"      (grv-isa-zero-reg 'isa.adreno::ir3) nil)
(gd-chk "ir3-alloc-regs"    (grv-isa-alloc-regs 'isa.adreno::ir3) 256)
(gd-chk "ir3-pred-count"    (grv-isa-pred-count 'isa.adreno::ir3) 0)

;; 2. DEFINSN operand/result register-file derivation (CUDA, DXBC, SM89) - returns ALL destinations
(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::add :expect-fields '(ra rb) :expect-dsts '(rd))
  (gd-chk "cuda-add-dsts" ds '(:gpr))
  (gd-chk "cuda-add-dst-fields" (mapcar #'symbol-name df) '("RD"))
  (gd-chk "cuda-add-args" a '(:gpr :gpr))
  (gd-chk "cuda-add-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::setp.lt.u)
  (gd-chk "cuda-setp-dsts" ds '(:pred))
  (gd-chk "cuda-setp-args" a '(:gpr :gpr))
  (gd-chk "cuda-setp-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::selp)
  (gd-chk "cuda-selp-dsts" ds '(:gpr))
  (gd-chk "cuda-selp-args" a '(:gpr :gpr :pred))
  (gd-chk "cuda-selp-fields" (mapcar #'symbol-name f) '("RA" "RB" "RC")))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::and.pred)
  (gd-chk "cuda-andp-dsts" ds '(:pred))
  (gd-chk "cuda-andp-args" a '(:pred :pred))
  (gd-chk "cuda-andp-fields" (mapcar #'symbol-name f) '("RA" "RB")))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::bfi)
  (gd-chk "cuda-bfi-dsts" ds '(:gpr))
  (gd-chk "cuda-bfi-args" a '(:gpr :gpr :gpr :gpr))
  (gd-chk "cuda-bfi-fields" (mapcar #'symbol-name f) '("RD" "RA" "RB" "RC")))

(multiple-value-bind (ds a) (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::setp.nan.f)
  (gd-chk "cuda-nan-dsts" ds '(:pred))
  (gd-chk "cuda-nan-args" a '(:gpr :gpr)))

;; Exhaustive check: GRV-INSN-REG-FILES matches CUDA-DEFINSN-TYPES for every ALU/float/cmp/cvt/select DEFINSN
(let ((checked 0) (mismatches 0))
  (dolist (inst (isa.cuda:cuda-inst-list))
    (multiple-value-bind (rt ops) (isa.cuda::cuda-definsn-types inst)
      (when rt
        (incf checked)
        (let ((want-d (list (if (eq rt 'isa.cuda::bool) :pred :gpr)))
              (want-a (mapcar (lambda (ty) (if (eq ty 'isa.cuda::bool) :pred :gpr)) ops)))
          (multiple-value-bind (got-d got-a) (grv-insn-reg-files 'isa.cuda::cuda (isa.cuda::cudi-name inst))
            (unless (and (equal got-d want-d) (equal got-a want-a))
              (incf mismatches)
              (format t "FAIL cuda-all ~A: got (~S ~S), want (~S ~S)~%"
                      (isa.cuda::cudi-name inst) got-d got-a want-d want-a)))))))
  (gd-chk "cuda-all-definsn-count" (> checked 80) t)
  (gd-chk "cuda-all-definsn-zero-mismatch" mismatches 0))

(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.dxbc::dxbc 'isa.dxbc::add)
  (gd-chk "dxbc-add-dsts" ds '(:gpr))
  (gd-chk "dxbc-add-dst-slots" df '(0))
  (gd-chk "dxbc-add-args" a '(:gpr :gpr))
  (gd-chk "dxbc-add-slots" f '(1 2)))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.dxbc::dxbc 'isa.dxbc::movc)
  (gd-chk "dxbc-movc-dsts" ds '(:gpr))
  (gd-chk "dxbc-movc-args" a '(:gpr :gpr :gpr))
  (gd-chk "dxbc-movc-slots" f '(1 2 3)))

;; Multi-destination DEFINSNs: SM89 IADD3 (GPR + carry predicates), ISETP (dual predicates), PLOP3 (dual predicates)
(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::iadd3-rr
                                                     :expect-fields '(ra rb rc rd p q)
                                                     :expect-dsts '(rd p q))
  (gd-chk "sm89-iadd3-dsts" ds '(:gpr :pred :pred))
  (gd-chk "sm89-iadd3-dst-fields" (mapcar #'symbol-name df) '("RD" "P" "Q"))
  (gd-chk "sm89-iadd3-has-ra" (and (member "RA" (mapcar #'symbol-name f) :test #'string=) t) t)
  (gd-chk "sm89-iadd3-has-rb" (and (member "RB" (mapcar #'symbol-name f) :test #'string=) t) t)
  (gd-chk "sm89-iadd3-all-gpr-ra" (eq (nth (position "RA" (mapcar #'symbol-name f) :test #'string=) a) :gpr) t))

(multiple-value-bind (ds a f) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::sel-rr)
  (let ((names (mapcar #'symbol-name f)))
    (gd-chk "sm89-sel-dsts" ds '(:gpr))
    (gd-chk "sm89-sel-pred-s" (nth (position "PRED-S" names :test #'string=) a) :pred)))

(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::isetp-rr
                                                     :expect-fields '(ra rb pred-d pred-dn)
                                                     :expect-dsts '(pred-d pred-dn))
  (let ((names (mapcar #'symbol-name f)))
    (gd-chk "sm89-isetp-dsts" ds '(:pred :pred))
    (gd-chk "sm89-isetp-dst-fields" (mapcar #'symbol-name df) '("PRED-D" "PRED-DN"))
    (gd-chk "sm89-isetp-ra" (nth (position "RA" names :test #'string=) a) :gpr)
    (gd-chk "sm89-isetp-rb" (nth (position "RB" names :test #'string=) a) :gpr)))

(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::plop3
                                                     :expect-fields '(pred-a pred-b pred-c pred-d pred-dn)
                                                     :expect-dsts '(pred-d pred-dn))
  (gd-chk "sm89-plop3-dsts" ds '(:pred :pred))
  (gd-chk "sm89-plop3-dst-fields" (mapcar #'symbol-name df) '("PRED-D" "PRED-DN"))
  (gd-chk "sm89-plop3-args" a '(:pred :pred :upr))
  (gd-chk "sm89-plop3-fields" (mapcar #'symbol-name f) '("PRED-A" "PRED-B" "PRED-C")))

(multiple-value-bind (ds a f df) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::psetp
                                                     :expect-fields '(pred-a pred-b pred-c pred-d pred-dn)
                                                     :expect-dsts '(pred-d pred-dn))
  (gd-chk "sm89-psetp-dsts" ds '(:pred :pred))
  (gd-chk "sm89-psetp-dst-fields" (mapcar #'symbol-name df) '("PRED-D" "PRED-DN"))
  (gd-chk "sm89-psetp-args" a '(:pred :pred :pred))
  (gd-chk "sm89-psetp-fields" (mapcar #'symbol-name f) '("PRED-A" "PRED-B" "PRED-C")))

;; 2b. Build-time refusal when an operand/destination field has no derived class or arity mismatches
(gd-chk "refuse-unclassified-cuda-field"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::add :expect-fields '(ra rb rc) :error-p nil)
    (declare (ignore ds a f df))
    why)
  :unclassified-field)
(gd-chk "refuse-unclassified-sm89-imm"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::lop3-rr :expect-fields '(ra rb rc lut) :error-p nil)
    (declare (ignore ds a f df))
    why)
  :unclassified-field)
(gd-chk "refuse-non-dst-field"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::add :expect-dsts '(ra) :error-p nil)
    (declare (ignore ds a f df))
    why)
  :unclassified-dst)
(gd-chk "refuse-arity-mismatch"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::add :expect-arity 3 :error-p nil)
    (declare (ignore ds a f df))
    why)
  :arity-mismatch)
(gd-chk "refuse-missing-dst"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'isa.cuda::cuda 'isa.cuda::st.global :require-dst t :error-p nil)
    (declare (ignore ds a f df))
    why)
  :missing-dst)

;; 2c. Tile-derived operand kinds (preserves :u64/:f64 instead of flattening to :u32; cross-checks DEFINSN)
(let ((tiles '((:op "add" :rkind :u32 :okinds (:u32 :u32) :body b1)
               (:op "add64" :rkind :u64 :okinds (:u64 :u64) :body b2)
               (:op "dadd" :rkind :f64 :okinds (:f64 :f64) :body b3)
               (:op "selp" :rkind :u32 :okinds (:u32 :u32 :bool) :body b4)
               (:op "bad-selp" :rkind :u32 :okinds (:u32 :u32 :u32) :body b5))))
  (gd-chk "tile-okinds-u32"  (grv-decl-tile-okinds tiles "add" 'isa.cuda::cuda) '(:u32 :u32))
  (gd-chk "tile-okinds-u64"  (grv-decl-tile-okinds tiles "add64") '(:u64 :u64))
  (gd-chk "tile-okinds-f64"  (grv-decl-tile-okinds tiles "dadd" 'isa.nvsass::sm89 :insn-name 'isa.nvsass::dadd-rr) '(:f64 :f64))
  (gd-chk "tile-okinds-selp" (grv-decl-tile-okinds tiles "selp" 'isa.cuda::cuda) '(:u32 :u32 :bool))
  (gd-chk "tile-okinds-refuse-mismatch"
    (multiple-value-bind (oks why)
        (grv-decl-tile-okinds tiles "bad-selp" 'isa.cuda::cuda :insn-name 'isa.cuda::selp :error-p nil)
      (declare (ignore oks))
      why)
    :kind-mismatch))

;; 2d. CASE/COND macro body traversal (SM89 FRND-RR dispatches via CASE over fmt)
(multiple-value-bind (ds a) (grv-insn-reg-files 'isa.nvsass::sm89 'isa.nvsass::frnd-rr :require-dst t)
  (gd-chk "sm89-frnd-dsts" ds '(:gpr))
  (gd-chk "sm89-frnd-has-gpr-arg" (and (member :gpr a) t) t))

;; 2e. No silent drops: unresolved register indices and excessive walk depth refuse at build time
(defisa gd-test-isa :width 32 :endian :little :state gd-test-cpu)
(defstruct gd-test-cpu (r (make-array 8 :element-type 'u32 :initial-element 0)))
(defregs gd-test-cpu (gpr :count 8 :width 32 :role :gpr :slot gd-test-cpu-r))
(definsn gd-test-isa adjacent-regs "a:4 b:4 000000000000000000000011"
  (setf (aref (gd-test-cpu-r cpu) (1- a)) (aref (gd-test-cpu-r cpu) (wrap 8 (1+ b)))))
(multiple-value-bind (ds args fields dsts) (grv-insn-reg-files 'gd-test-isa 'adjacent-regs)
  (gd-chk "adjacent-read" (list args fields) '((:gpr) (b)))
  (gd-chk "adjacent-write" (list ds dsts) '((:gpr) (a))))
(definsn gd-test-isa adjacent-slots "00000000000000000000000000000100"
  (setf (aref (gd-test-cpu-r cpu) (1- 2)) (aref (gd-test-cpu-r cpu) (1+ 2))))
(multiple-value-bind (ds args fields dsts) (grv-insn-reg-files 'gd-test-isa 'adjacent-slots)
  (declare (ignore ds args))
  (gd-chk "adjacent-constant-slots" (list fields dsts) '((3) (1))))
(definsn gd-test-isa bad-write-idx "a:4 b:4 000000000000000000000000"
  (setf (aref (gd-test-cpu-r cpu) (ash a 1)) (aref (gd-test-cpu-r cpu) b)))
(definsn gd-test-isa bad-read-idx "a:4 b:4 000000000000000000000001"
  (setf (aref (gd-test-cpu-r cpu) a) (aref (gd-test-cpu-r cpu) (ash b 1))))
(defmacro gd-nest-progn (depth expr)
  (let ((cur expr))
    (dotimes (i depth cur) (declare (ignore i)) (setq cur `(progn ,cur)))))
(definsn gd-test-isa too-deep-body "a:4 b:4 000000000000000000000010"
  (setf (aref (gd-test-cpu-r cpu) a) (gd-nest-progn 35 (aref (gd-test-cpu-r cpu) b))))

(gd-chk "refuse-unresolved-write-idx"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'gd-test-isa 'bad-write-idx :error-p nil)
    (declare (ignore ds a f df))
    why)
  :unresolved-index)
(gd-chk "refuse-unresolved-read-idx"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'gd-test-isa 'bad-read-idx :error-p nil)
    (declare (ignore ds a f df))
    why)
  :unresolved-index)
(gd-chk "refuse-walk-too-deep"
  (multiple-value-bind (ds a f df why)
      (grv-insn-reg-files 'gd-test-isa 'too-deep-body :error-p nil)
    (declare (ignore ds a f df))
    why)
  :too-deep)

;; 2f. Non-sticky refusal in :ra mode when DEFINE-GRV-BACKEND owns its refusal state (own-why = t)
(defvar *gd-mock-pc* 0)
(defun gd-mock-copy (dst src) (declare (ignore dst src)) (incf *gd-mock-pc*))
(defun gd-mock-pred-copy (dst src) (declare (ignore dst src)) (incf *gd-mock-pc*))
(defun gd-mock-reg-to-pred (pd r) (declare (ignore pd r)) (incf *gd-mock-pc*))
(defun gd-mock-pred-to-reg (rd p) (declare (ignore rd p)) (incf *gd-mock-pc*))
(defun gd-mock-const-to-reg (rd imm) (declare (ignore rd imm)) (incf *gd-mock-pc*))
(defun gd-mock-const-to-pred (pd imm) (declare (ignore pd imm)) (incf *gd-mock-pc*))
(defun gd-mock-emit-kind (x) (declare (ignore x)) 0)
(define-grv-backend gd-mock
  :short gdm :backend :gd-mock :isa gd-test-isa :mode :structured :value-mode :ra
  :populate-plans nil :define-expand-table t :pc *gd-mock-pc* :unknown-refuse 2
  :ra-scratch-regs 2 :ra-max-regs 8 :ra-zero-reg nil :ra-pred-scratch 0
  :ra-copy gd-mock-copy :ra-pred-copy gd-mock-pred-copy :ra-reg-to-pred gd-mock-reg-to-pred
  :ra-pred-to-reg gd-mock-pred-to-reg :ra-const-to-reg gd-mock-const-to-reg :ra-const-to-pred gd-mock-const-to-pred
  :extra-node ((x k) (if (or (= k (grv-kind "param")) (= k (grv-kind "add"))) (progn (incf *gd-mock-pc*) 1) 0))
  :begin (() (setq *gd-mock-pc* 0))
  :finish (() *gd-mock-pc*)
  :compile-name gd-mock-compile)

;; First compile refuses (unsupported kind "fsin"), second compile on supported "add" succeeds cleanly.
(progn
  (grv-reset)
  (let* ((a (grv "param" :imm 0))
         (bad (grv "fsin" a)))
    (grv-root bad)
    (gd-chk "ra-own-why-first-refuses" (gd-mock-compile) 0)
    (gd-chk "ra-own-why-code-set" *gd-mock-why* 2))
  (grv-reset)
  (let* ((a (grv "param" :imm 0))
         (b (grv "param" :imm 1))
         (sum (grv "add" a b)))
    (grv-root sum)
    (gd-chk "ra-own-why-second-succeeds" (> (gd-mock-compile) 0) t)
    (gd-chk "ra-own-why-code-cleared" *gd-mock-why* 0)))

;; 3. DEFINSN assembly-head & binary encoding round-trip via grv-decl-enc-word / grvenc
(gd-chk "cuda-asm-head" (grv-insn-asm-head 'isa.cuda::cuda 'isa.cuda::selp) "selp")
(gd-chk "dxbc-asm-head" (grv-insn-asm-head 'isa.dxbc::dxbc 'isa.dxbc::movc) "movc")

(let* ((w (grv-decl-enc-word isa.cuda::cuda isa.cuda::add :rd 3 :ra 1 :rb 2 :rc 0))
       (idx (isa.cuda::cuda-decode (wrap 32 w)))
       (in (and (>= idx 0) (nth idx (isa-insn-list 'isa.cuda::cuda)))))
  (gd-chk "cuda-enc-word-decode" (and in (insn-name in)) 'isa.cuda::add)
  (gd-chk "cuda-enc-word-rd" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add rd) 3)
  (gd-chk "cuda-enc-word-ra" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add ra) 1)
  (gd-chk "cuda-enc-word-rb" (grv-enc-read-u64 w isa.cuda::cuda isa.cuda::add rb) 2))

(let* ((w (grv-decl-enc-word isa.dxbc::dxbc isa.dxbc::add :ext 0 :len 7 :ctrl 0))
       (idx (isa.dxbc::dxbc-decode (wrap 32 w)))
       (in (and (>= idx 0) (nth idx (isa-insn-list 'isa.dxbc::dxbc)))))
  (gd-chk "dxbc-enc-word-decode" (and in (insn-name in)) 'isa.dxbc::add)
  (gd-chk "dxbc-enc-word-len" (grv-enc-read-u64 w isa.dxbc::dxbc isa.dxbc::add len) 7))

;; 4. Shared build-time tile projection & leaf predicate
(let ((proj (grv-decl-project-tiles
             '((:op "add.f" :rkind :f32 :okinds (:f32 :f32) :body b1)
               (:op "add.f" :rkind :f32 :okinds (:f32 :f32) :body b2)
               (:op "rcp.approx.f" :rkind :f32 :okinds (:f32) :body b3))
             :dedup-op t
             :approx-p (lambda (op rk oks tl) (declare (ignore rk oks tl)) (string= op "rcp.approx.f")))))
  (gd-chk "proj-dedup-len" (length proj) 2)
  (gd-chk "proj-f32-to-u32" (getf (first proj) :rkind) :u32)
  (gd-chk "proj-orig-rkind" (getf (first proj) :orig-rkind) :f32)
  (gd-chk "proj-approx-flag" (getf (second proj) :approx) t))

(gd-chk "leaf-u32-max" (grv-decl-leaf-p #xFFFFFFFF :u32 nil) t)
(gd-chk "leaf-u32-oob" (grv-decl-leaf-p #x100000000 :u32 nil) nil)
(gd-chk "leaf-bool-bit" (grv-decl-leaf-p 1 :bool nil) t)
(gd-chk "leaf-bool-2-no" (grv-decl-leaf-p 2 :bool nil) nil)
(gd-chk "leaf-bool-mask" (grv-decl-leaf-p #xFFFFFFFF :bool nil :bool-mask t) t)

(format t "grvdecl: ~D passed, ~D failed~%" *gd-pass* *gd-fail*)
(when (> *gd-fail* 0)
  (error "isel_grvdecl: ~D check(s) failed" *gd-fail*))
