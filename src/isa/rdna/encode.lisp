;;;; encode.lisp - RDNA's encoder: an instruction of the opcode table and its fields -> its dwords.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The decoder's tables read the other way (defrdna.lisp): an instruction's
;;;; family (gen/fmt-<table>.lisp, by tools/gcngen --xml) with
;;;; its opcode (gen/<table>.lisp, by tools/gcngen) fixed is its encoding
;;;; string; the fields given fill the rest.
;;;;
;;;;   (rdna-encode 'v_add_nc_u32 :vdst 5 :vsrc1 2 :src0 (rdna-vgpr-operand 1))   ; -> #x4A0A0501 1
;;;;   (rdna-encode-vop3 'v_add_nc_u32 :vdst 5 :src0 257 :src1 258)                ; its VOP3 form
;;;;
;;;; -> the instruction's dwords as one integer (the first in bits 31-0, as
;;;; RDNA-FIELD reads them) and their count. A field the family does not
;;;; have, a value that does not fit its field, or a fixed field given, is an
;;;; error naming the instruction, the field and the value. A field not
;;;; given is 0, but a VOP3 source not given, which is the inline constant 0
;;;; (LLVM's choice for an operand the opcode does not read). RDNA-ENCODE-VOP3 writes a VOP1, VOP2 or VOPC opcode's VOP3
;;;; form (the family's offset, DEFRDNAVOP3; a compare's mask in VDST, an
;;;; SGPR's number) or a VOP3-only opcode as itself. tests/isa/rdna/encode.lisp
;;;; (rdna_encode) checks every encoding it writes against llvm-mc's
;;;; disassembler; rdna_sem_gpu's and isel_sm53rdna_gpu's kernels run them.
;;;;
;;;; The operand codes of a 9-bit source (state.lisp's +SRC-...+, [RDNA2ISA]
;;;; 13.3: SGPRs 0-105, the inline integers 0-64 and -1 to -16, a literal,
;;;; VGPRs from 256): RDNA-VGPR-OPERAND, RDNA-INLINE-OPERAND.

(in-package :isa.rdna)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rdna-encoding-fields (encoding width)
    "ENCODING (a family's string with its opcode fixed) -> its fixed bits' value and its fields ((name lsb
     width) ...)"
    (multiple-value-bind (mask match fields) (parse-encoding encoding width)
      (declare (ignore mask))
      (values match fields)))

  (defun rdna-fill (what match fields width values)
    "MATCH with VALUES (:field value ...) put in FIELDS -> the dwords and their count; WHAT names the
     instruction in an error"
    (let ((word match))
      (loop for (k v) on values by #'cddr
            do (let ((f (find (string k) fields :key (lambda (x) (string (first x))) :test #'string-equal)))
                 (unless f
                   (error "RDNA ~A has no field ~A (given ~A): its fields are ~{~(~A~)~^ ~}" what k v
                          (mapcar #'first fields)))
                 (unless (and (integerp v) (<= 0 v (1- (ash 1 (third f)))))
                   (error "RDNA ~A: ~A ~A does not fit its ~D bits" what k v (third f)))
                 (setq word (dpb v (byte (third f) (second f)) word))))
      (values word (floor width 32))))

  (defun rdna-encode (name &rest values)
    "instruction NAME with VALUES (:field value ...) -> its dwords and their count (header)"
    (let* ((e (or (assoc name (rdna-encodings) :test #'string-equal)
                  (error "no RDNA instruction ~A in the opcode table (gen/<table>.lisp)" name)))
           (f (rdna-format (second e))))
      (multiple-value-bind (match fields) (rdna-encoding-fields (rdna-encoding (first e)) (second f))
        (rdna-fill name match fields (second f) values))))

  (defun rdna-encode-vop3 (name &rest values)
    "instruction NAME's VOP3 (VOP3A, or VOP3B for a vop3b opcode or when :sdst is given) form with VALUES ->
     its dwords and their count: a VOP1, VOP2 or VOPC opcode at its family's offset (DEFRDNAVOP3), a VOP3A or
     VOP3B opcode as it is (header)"
    (let* ((e (or (assoc name (rdna-encodings) :test #'string-equal)
                  (error "no RDNA instruction ~A in the opcode table (gen/<table>.lisp)" name)))
           (fmt (second e))
           (op (cond ((member fmt '(vop3a vop3b) :test #'string-equal) (third e))
                     ((assoc fmt (rdna-vop3-forms) :test #'string-equal)
                      (+ (third e) (second (assoc fmt (rdna-vop3-forms) :test #'string-equal))))
                     (t (error "RDNA ~A is ~(~A~): it has no VOP3 form" name fmt))))
           (v3 (rdna-format (if (or (string-equal fmt 'vop3b) (getf values :sdst)) 'vop3b 'vop3a))))
      (multiple-value-bind (match fields) (rdna-encoding-fields (third v3) 64)
        (when (getf values :op) (error "RDNA ~A: OP ~A given, it is the opcode's (~D)" name (getf values :op) op))
        ;; a source not given is the inline constant 0, as LLVM's assembler writes an operand the opcode does
        ;; not read: an SGPR there (0, s0) would count against the constant bus
        (rdna-fill name match fields 64
                   (append (list :op op) values
                           (loop for k in '(:src0 :src1 :src2)
                                 unless (getf values k) append (list k +src-zero+)))))))

  (defun rdna-vgpr-operand (n)
    "VGPR N as a 9-bit source"
    (unless (<= 0 n 255) (error "VGPR ~A is not one of v0-v255" n))
    (+ +src-vgpr0+ n))

  (defun rdna-inline-operand (x)
    "the inline constant of the 32-bit integer X (0-64, or -1 to -16 as FFFFFFFFh to FFFFFFF0h), or nil"
    (cond ((<= 0 x 64) (+ +src-zero+ x))
          ((<= #xFFFFFFF0 x #xFFFFFFFF) (+ +src-minus-1+ (- #xFFFFFFFF x)))
          (t nil)))

  (defparameter *rdna-inline-floats*
    '((#x00000000 . 128) (#x3F000000 . 240) (#xBF000000 . 241) (#x3F800000 . 242) (#xBF800000 . 243)
      (#x40000000 . 244) (#xC0000000 . 245) (#x40800000 . 246) (#xC0800000 . 247))
    "((binary32 bits . 9-bit source) ...): 0.0, 0.5, -0.5, 1.0, -1.0, 2.0, -2.0, 4.0, -4.0 as inline constants
     ([RDNA2ISA] 13.3.1 Table 75). 1 / (2 * pi) is +SRC-INV-2PI+.")

  (defun rdna-inline-float (bits)
    "the inline constant of the binary32 BITS"
    (or (cdr (assoc bits *rdna-inline-floats*)) (error "RDNA has no inline float of bits ~8,'0X" bits)))

  (defun rdna-gfx-sym (sym)
    "resolve an RDNA 2 opcode symbol to its active-model ISA.RDNA symbol (GFX9 wave64 / RDNA 3/4 renames)"
    (cond
      ((< (rdna-gfx) 10)
       (case sym
         (s_and_b32          's_and_b64)
         (s_or_b32           's_or_b64)
         (s_xor_b32          's_xor_b64)
         (s_not_b32          's_not_b64)
         (s_andn2_b32        's_andn2_b64)
         (s_orn2_b32         's_orn2_b64)
         (s_and_saveexec_b32 's_and_saveexec_b64)
         (v_add_nc_u32       'v_add_u32)
         (v_sub_nc_u32       'v_sub_u32)
         (v_add_co_ci_u32    'v_addc_co_u32)
         (v_sub_co_ci_u32    'v_subb_co_u32)
         (t sym)))
      ((and (>= (rdna-gfx) 12)
            (case sym
              (v_min_f32 'v_min_num_f32) (v_max_f32 'v_max_num_f32)
              (v_min_f64 'v_min_num_f64) (v_max_f64 'v_max_num_f64)
              (t nil))))
      ((>= (rdna-gfx) 11)
       (case sym
         (s_andn2_b32         's_and_not1_b32)
         (s_orn2_b32          's_or_not1_b32)
         (v_ffbh_u32          'v_clz_i32_u32)
         (v_cvt_pkrtz_f16_f32 'v_cvt_pk_rtz_f16_f32)
         (s_load_dwordx4      's_load_b128)
         (s_load_dwordx8      's_load_b256)
         (global_load_dword   'global_load_b32)
         (global_load_dwordx4 'global_load_b128)
         (global_store_dword  'global_store_b32)
         (global_atomic_add   'global_atomic_add_u32)
         (global_atomic_and   'global_atomic_and_b32)
         (global_atomic_or    'global_atomic_or_b32)
         (t sym)))
      (t sym))))

;;; ---- the same words at run time ----------------------------------------------------------------
;;; (rdna-word fmt base :field value ...): BASE, an instruction's fixed bits (RDNA-ENCODE at build time), with each
;;; VALUE cut to its FIELD of family FMT and put in its place, so that the run time writes what the family's string
;;; says. (rdna-dword fmt n base :field value ...): dword N of it alone, BASE being that dword's bits; every field
;;; given has to lie in it. (rdna-dword-replace fmt field dword value): DWORD, an instruction's first, with FIELD as
;;; VALUE. Each value is read once, in the order given.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rdna-field-p (fmt field)
    "whether family FMT has FIELD in the build's model"
    (and (assoc field (rdna-format-fields fmt) :test #'string=) t))

  (defun rdna-place (fmt field value &optional dword)
    "the form of VALUE in FIELD's place of family FMT, or of its dword DWORD"
    (destructuring-bind (name lsb width) (rdna-field-spec fmt field)
      (let ((at (- lsb (* 32 (or dword 0)))) (cut `(logand ,value ,(1- (ash 1 width)))))
        (when (and dword (not (<= 0 at (- 32 width))))
          (error "RDNA ~(~A~)'s field ~(~A~) is not in dword ~D" fmt name dword))
        (if (zerop at) cut `(ash ,cut ,at))))))

(defmacro rdna-word (fmt base &rest values)
  `(logior ,base ,@(loop for (k v) on values by #'cddr collect (rdna-place fmt k v))))

(defmacro rdna-dword (fmt n base &rest values)
  `(logior ,base ,@(loop for (k v) on values by #'cddr collect (rdna-place fmt k v n))))

(defmacro rdna-dword-replace (fmt field dword value)
  (destructuring-bind (name lsb width) (rdna-field-spec fmt field)
    (declare (ignore name))
    `(logior (logand ,dword ,(logxor #xFFFFFFFF (ash (1- (ash 1 width)) lsb))) ,(rdna-place fmt field value 0))))

;; the 9-bit source of the u32 VAL, or of the float whose bits VAL is, as an inline constant; 0 when it has none (0 is
;; s0, which neither gives)
(defmacro rdna-inline-u32-code (val)
  `(cond ((<= ,val 64) (+ +src-zero+ ,val))
         ((>= ,val #xFFFFFFF0) (+ ,(1- +src-minus-1+) (wrap 32 (- ,val))))
         (t 0)))

(defmacro rdna-inline-f32-code (val)
  `(case ,val ,@(mapcar (lambda (e) (list (car e) (cdr e))) *rdna-inline-floats*) (t 0)))

;; a scalar load at SBASE (an SGPR pair's number) plus the immediate OFFSET alone: a family with IMM (gfx9's) says so
;; with it, the others with SOFFSET NULL ([RDNA2ISA] 13.2.1); gfx12's calls the offset IOFFSET
(defmacro rdna-smem-word (base sdata sbase offset)
  `(rdna-word smem ,base :sbase ,sbase :sdata ,sdata ,(if (rdna-field-p 'smem 'ioffset) :ioffset :offset) ,offset
     ,@(if (rdna-field-p 'smem 'imm) '(:imm 1) '(:soffset +src-null+))))

;;; ---- S_WAITCNT's immediate -------------------------------------------------------------------------
;;; SIMM16 holds the value each counter has to fall to, and a counter's greatest value waits for nothing ([RDNA2ISA]
;;; 12.4, S_WAITCNT). The counters' places differ by generation and the specification does not give them: gfx9's are
;;; VMCNT [15:14] [3:0], EXPCNT [6:4], LGKMCNT [11:8]; gfx10 widens LGKMCNT to [13:8]; gfx11 moves all three ([MESADEV],
;;; ACO's wait_imm::pack). gfx12 has an instruction for each counter instead.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *rdna-waitcnt-simm16*
    '((9 . "vm-hi:2 .. lgkm:4 . exp:3 vm:4") (10 . "vm-hi:2 lgkm:6 . exp:3 vm:4") (11 . "vm:6 lgkm:6 . exp:3"))
    "((generation . S_WAITCNT's SIMM16 in DEFRDNAFMT's notation) ...)")

  (defun rdna-waitcnt-imm (counter)
    "the SIMM16 that waits for COUNTER (VM, EXP or LGKM) to be 0, and for no other"
    (let ((fields (nth-value 2 (parse-encoding (or (cdr (assoc (rdna-gfx) *rdna-waitcnt-simm16*))
                                                   (error "RDNA gfx~D has no S_WAITCNT" (rdna-gfx)))
                                               16)))
          (hi (format nil "~A-HI" counter)))
      (unless (find counter fields :key #'first :test #'string=) (error "S_WAITCNT has no counter ~S" counter))
      (reduce #'logior (mapcar (lambda (f)
                                 (if (or (string= (first f) counter) (string= (first f) hi))
                                     0
                                     (ash (1- (ash 1 (third f))) (second f))))
                               fields)))))

(defmacro rdna-waitcnt-simm16 (counter) (rdna-waitcnt-imm counter))
