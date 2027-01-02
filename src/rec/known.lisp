;;;; known.lisp - guest-neutral per-block known-values constant fold derived from DEFINSN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lifts the per-block constant fold ("the block's known values") out of MIPS into one shared,
;;;; ISA-neutral pass usable by any guest with a described :gpr register file:
;;;;   - REC-KNOWN-INSN-EXPR: derives from DEFINSN (isel:guest-writes) whether an instruction (or
;;;;     variant under ASSUME) is a pure single-GPR computation over instruction fields, PC, and
;;;;     GPR reads, returning a ctil-lowerable fixed-width Lisp expression and its input GPR list.
;;;;   - DEFINE-REC-KNOWN: generates a standalone Pass-1 forward fold (<PREFIX>-FOLD and optional
;;;;     <PREFIX>-FOLD-JUMP) over TLS *REC-KV* / *REC-KN* (used by MIPS call-plan / syscall binding
;;;;     and available to any other guest).
;;;;   - Pass-2 codegen (src/rec/gen.lisp, GEN-EMITTER) calls REC-KNOWN-INSN-EXPR directly against
;;;;     the shared 64-GPR *REC-CONST-VALID* / *REC-CONST-VAL* table (src/rec/emit.lisp), folding
;;;;     arbitrary constant-building chains (lis+ori, movz+movk, adrp+add, lui+ori, mr, 64-bit
;;;;     shifts/masks, ALU on known registers) with zero hand-written instruction sequences.

(in-package :rec)

(defconstant +rec-no-jump+ #xFFFFFFFFFFFFFFFF
  "REC-FOLD-JUMP's sentinel value when a jump target is not known at translation time")

(declaim (type (simple-array u64 (64)) *rec-kv*)
         (type u64 *rec-kn*))
(define-tls *rec-kv* *rec-kn*)
(defparameter *rec-kv* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0)
  "known values of guest GPRs (< 64) for the standalone Pass-1 forward fold (*REC-KN*'s bits)")
(defparameter *rec-kn* 0
  "bitmask of guest GPRs whose value is known at the current point of the Pass-1 forward fold")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun isa-gpr-file (isa)
    "the :gpr register file descriptor of ISA from DEFREGS, or nil"
    (let ((st (and isa (core:isa-state (core:find-isa isa)))))
      (and st (find :gpr (core:find-regs st nil) :key #'core::rf-role))))

  (defun isa-hard-zero-gpr (isa)
    "index of ISA's hardwired-zero GPR (DEFREGS :zero only, not :zero-reads), or nil"
    (let* ((gpr (isa-gpr-file isa))
           (z (and gpr (core::rf-zero gpr))))
      (when (integerp z) z)))

  (defun isa-zero-gpr (isa)
    "index of ISA's zero GPR from DEFREGS (:zero or :zero-reads), or #xFFFF when none"
    (let* ((gpr (isa-gpr-file isa))
           (z (and gpr (or (core::rf-zero gpr) (core::rf-zero-reads gpr)))))
      (if (integerp z) z #xFFFF)))

  (defun isa-gpr-width (isa)
    "bit width of ISA's :gpr register file from DEFREGS (using model-aware rf-static-bits), or nil"
    (let* ((gpr (isa-gpr-file isa))
           (w (and gpr (or (and (fboundp 'core::rf-static-bits) (core::rf-static-bits isa gpr))
                           (core::rf-width gpr)))))
      (when (integerp w) w)))

  (defun isa-gpr-count (isa)
    "register count of ISA's :gpr register file from DEFREGS, or 0"
    (let* ((gpr (isa-gpr-file isa))
           (n (and gpr (core::rf-count gpr))))
      (if (integerp n) n 0)))

  (defun cfold-strip-wrap (expr gw)
    "Strip (WRAP n x) only when n >= GW so narrow inner wraps are never discarded."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "WRAP")
             (= (length expr) 3)
             (integerp (second expr)) (>= (second expr) gw))
        (cfold-strip-wrap (third expr) gw)
        expr))

  (defun cfold-eq-field-int (test)
    "if TEST is (= F N) or (= N F) (or EQL) with symbol F and integer N, return (values F N); else nil"
    (when (and (consp test) (symbolp (car test)) (= (length test) 3)
               (member (symbol-name (car test)) '("=" "EQL") :test #'string=))
      (cond ((and (symbolp (second test)) (integerp (third test)))
             (values (second test) (third test)))
            ((and (integerp (second test)) (symbolp (third test)))
             (values (third test) (second test))))))

  (defun cfold-unwrap-zreg-read (expr gw)
    "if EXPR (stripped of >= GW WRAP) is (:REG r) or (IF (= r z) 0 (:REG r)), return (values r z); else (values nil nil)"
    (let ((e (cfold-strip-wrap expr gw)))
      (cond
        ((and (consp e) (eq (car e) :reg) (or (symbolp (second e)) (integerp (second e))))
         (values (second e) nil))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4) (eql (third e) 0))
         (multiple-value-bind (f z) (cfold-eq-field-int (second e))
           (when (and f (<= 0 z 63))
             (let ((rhs (cfold-strip-wrap (fourth e) gw)))
               (if (and (consp rhs) (eq (car rhs) :reg) (eq (second rhs) f))
                   (values f z)
                   (values nil nil))))))
        (t (values nil nil)))))

  (defun cfold-unwrap-zreg-write (rd expr gw)
    "if EXPR is (IF (= rd z) (:REG rd) val), return (values val z); else (values expr nil)"
    (if (and (symbolp rd) (consp expr) (eq (car expr) 'if) (= (length expr) 4))
        (multiple-value-bind (f z) (cfold-eq-field-int (second expr))
          (if (and (eq f rd) (<= 0 z 63)
                   (equal (cfold-strip-wrap (third expr) gw) (list :reg rd)))
              (values (fourth expr) z)
              (values expr nil)))
        (values expr nil)))

  (defun rec-known-int64-p (n)
    "true when integer literal N fits in signed or unsigned 64-bit integer without bignums"
    (and (integerp n) (<= (- (ash 1 63)) n (1- (ash 1 64)))))

  (defun rec-known-expr-mem-p (x)
    "true when symbolic expression X references guest memory or an effectful address space"
    (cond
      ((atom x) nil)
      ((member (car x) '(:mem :smem :space :store)) t)
      ((and (symbolp (car x))
            (member (symbol-name (car x))
                    '("MEM" "MEM-READ" "MEM-WRITE" "WMEM-READ" "WMEM-WRITE"
                      "SMEM-READ" "SMEM-WRITE" "SPACE-READ" "SPACE-WRITE")
                    :test #'string=))
       t)
      (t (some #'rec-known-expr-mem-p (cdr x)))))

  (defun rec-known-insn-mem-p (insn)
    "true when INSN's unassumed DEFINSN writes touch guest memory (so a writeback-only variant must not fold)"
    (let* ((isa (insn-isa insn))
           (isel::*pure-fns* (isel::guest-readers isa))
           (isel::*field-widths* (isel::guest-field-widths isa insn))
           (isel::*static-split-depth* 8)
           (w (ignore-errors (isel::guest-writes insn nil))))
      (or (null w)
          (some (lambda (p)
                  (or (member (car p) '(:unknown :unsupported))
                      (and (consp (car p)) (member (caar p) '(:store :space :mem :smem)))
                      (rec-known-expr-mem-p (cdr p))))
                w))))

  (defun rec-known-merge-reg (r z regs)
    "record GPR read (R . Z) in REGS alist, merging any existing entry for R conservatively"
    (let ((cur (assoc r regs :test #'equal)))
      (cond ((null cur) (cons (cons r z) regs))
            ((eql (cdr cur) z) regs)
            ;; If one read treats Z as 0 and another reads (:reg R) raw, require R to be known
            (t (cons (cons r nil) (remove cur regs :test #'eq))))))

  (defun rec-known-insn-expr (insn &key assume read-val-fn pc-var check-host (max-nodes 320))
    "Derive a ctil-lowerable constant-fold expression for INSN (under optional variant ASSUME) from DEFINSN alone.
     Returns (values rd regs eval-expr gw write-z) when INSN is a pure single-GPR computation over decoded fields,
     PC (when PC-VAR is non-nil), and GPR reads (no flags, memory, control-flow, or traps); else nil.
     READ-VAL-FN takes (reg-expr) and returns the Lisp form reading that GPR's known u64 value.
     REGS is an alist ((reg-expr . zero-or-nil) ...) of every input GPR required to be known."
    (let* ((isa (insn-isa insn))
           (gw (isa-gpr-width isa))
           (gcnt (isa-gpr-count isa))
           (hard-z (isa-hard-zero-gpr isa))
           (hbits (and check-host (host-layer (rec-host-key) :word-bits)))
           (ctrl (core:find-control isa nil))
           (pc-form (getf ctrl :pc))
           (fields (insn-fields insn))
           (field-names (mapcar #'first fields))
           (rfn (or read-val-fn (lambda (r) `(rec-const-gpr-val ,r)))))
      (when (and gw (member gw '(32 64)) (> gcnt 0) (<= gcnt 64)
                 (or (not check-host) (and (integerp hbits) (<= gw hbits)))
                 (or (null assume) (not (rec-known-insn-mem-p insn))))
        (let* ((isel::*pure-fns* (isel::guest-readers isa))
               (isel::*field-widths* (isel::guest-field-widths isa insn))
               (isel::*static-split-depth* 16)
               (raw (ignore-errors (isel::guest-writes insn assume))))
          (when (and raw (= (length raw) 1)
                     (consp (caar raw)) (eq (caaar raw) :reg)
                     (let ((rd (second (caar raw))))
                       (and (not (and hard-z (eql rd hard-z)))
                            (or (and (symbolp rd) (member rd field-names :test #'eq))
                                (and (integerp rd) (<= 0 rd) (< rd gcnt))))))
            (let ((rd (second (caar raw))))
              (multiple-value-bind (val write-z) (cfold-unwrap-zreg-write rd (cdr (first raw)) gw)
                (when (and (null write-z) (symbolp rd) hard-z)
                  (setq write-z hard-z))
                (let ((regs nil) (nodes 0) (failed nil))
                  (labels
                      ((fail () (setq failed t) nil)
                       (valid-reg-p (r)
                         (or (and (symbolp r) (member r field-names :test #'eq))
                             (and (integerp r) (<= 0 r) (< r gcnt))))
                       (walk (e mod-p)
                         (when failed (return-from walk nil))
                         (incf nodes)
                         (when (> nodes max-nodes) (return-from walk (fail)))
                         ;; Unwrap zero-register read (if (= r z) 0 (:reg r)) before general IF
                         (when (and (consp e) (eq (car e) 'if) (= (length e) 4) (eql (third e) 0))
                           (multiple-value-bind (r z) (cfold-unwrap-zreg-read e gw)
                             (when (and r z (valid-reg-p r))
                               (setq regs (rec-known-merge-reg r z regs))
                               (return-from walk `(if (= ,r ,z) 0 ,(funcall rfn r))))))
                         (cond
                           ((integerp e) (if (rec-known-int64-p e) e (fail)))
                           ((symbolp e) (if (member e field-names :test #'eq) e (fail)))
                           ((atom e) (fail))
                           ((and (eq (car e) 'quote) (= (length e) 2) (integerp (second e)))
                            (if (rec-known-int64-p (second e)) (second e) (fail)))
                           ((and pc-form (equal e pc-form))
                            (if pc-var pc-var (fail)))
                           ((eq (car e) :reg)
                            (let ((r (second e)))
                              (cond
                                ((not (valid-reg-p r)) (fail))
                                ((and hard-z (eql r hard-z)) 0)
                                (hard-z
                                 (setq regs (rec-known-merge-reg r hard-z regs))
                                 `(if (= ,r ,hard-z) 0 ,(funcall rfn r)))
                                (t
                                 (setq regs (rec-known-merge-reg r nil regs))
                                 (funcall rfn r)))))
                           ((not (symbolp (car e))) (fail))
                           (t
                            (let ((op (car e)) (nm (symbol-name (car e))) (args (cdr e)))
                              (cond
                                ((member nm '("+" "-" "*" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "1+" "1-")
                                         :test #'string=)
                                 (cons op (mapcar (lambda (a) (walk a mod-p)) args)))
                                ((string= nm "LOGANDC2")
                                 ;; prelude %defun LOGANDC2 lowers in exact mode; rewrite to lw_mod-compatible LOGAND/LOGNOT
                                 (if (= (length args) 2)
                                     `(logand ,(walk (first args) mod-p) (lognot ,(walk (second args) mod-p)))
                                     (fail)))
                                ((and (member nm '("MOD" "REM" "TRUNCATE" "FLOOR" "CEILING" "CLS" "BITREV")
                                             :test #'string=)
                                      (core:pure-op-p op))
                                 ;; Pure per core's lists (types.lisp, bits.lisp) and exact in ctil: walk operands
                                 ;; exact; the body's zero/overflow guard and WRAP stay in the expression.
                                 (if (and (member nm '("CLS" "BITREV") :test #'string=)
                                          (or (/= (length args) 2)
                                              (not (integerp (first args)))
                                              (< (first args) 1) (> (first args) 64)))
                                     (fail)
                                     (cons op (mapcar (lambda (a) (walk a nil)) args))))
                                ((member nm '("WRAP" "SEXT") :test #'string=)
                                 (if (and (= (length args) 2) (integerp (first args)) (<= 1 (first args) 64))
                                     (list op (first args) (walk (second args) t))
                                     (fail)))
                                ((member nm '("ROTL" "ROTR") :test #'string=)
                                 (if (and (= (length args) 3) (integerp (first args)) (member (first args) '(8 16 32 64)))
                                     (list op (first args) (walk (second args) t) (walk (third args) nil))
                                     (fail)))
                                ((member nm '("CLZ" "CTZ" "POPCNT") :test #'string=)
                                 (if (and (= (length args) 2) (integerp (first args)) (<= 1 (first args) 64))
                                     (list op (first args) (walk (second args) t))
                                     (fail)))
                                ((string= nm "BSWAP")
                                 ;; core:bits.lisp expands (bswap n x) without an inner wrap, so ctil lowers x in exact mode
                                 (if (and (= (length args) 2) (member (first args) '(16 32 64)))
                                     (list op (first args) (walk (second args) nil))
                                     (fail)))
                                ((string= nm "ONES")
                                 (cond
                                   ((and (= (length args) 1) (integerp (first args)) (<= 0 (first args) 64))
                                    (1- (ash 1 (first args))))
                                   ((and (= (length args) 2) (integerp (first args)) (integerp (second args))
                                         (<= 0 (first args) 64) (<= 0 (second args))
                                         (<= (+ (first args) (second args)) 64))
                                    (ash (1- (ash 1 (first args))) (second args)))
                                   (t (fail))))
                                ((string= nm "ASH")
                                 (if (= (length args) 2)
                                     (let ((k (second args)))
                                       (cond
                                         ((integerp k)
                                          (let ((uw (and (> k 0) (not mod-p) (isel::uwidth (first args)))))
                                            (if (and (<= -64 k 64)
                                                     (or (<= k 0) mod-p (and (integerp uw) (<= (+ uw k) 63))))
                                                (list op (walk (first args) (and mod-p (>= k 0))) k)
                                                (fail))))
                                         (mod-p
                                          ;; Modular data only when UWIDTH <= 64: a right shift of wider exact
                                          ;; data reads high bits a modulo-2^64 walk drops; the count is exact.
                                          (let ((duw (isel::uwidth (first args))))
                                            (list op (walk (first args) (and (integerp duw) (<= duw 64) mod-p))
                                                  (walk k nil))))
                                         (t (fail))))
                                     (fail)))
                                ((string= nm "BYTE")
                                 (if (and (= (length args) 2) (integerp (first args)) (<= 0 (first args) 64))
                                     (list op (first args) (walk (second args) nil))
                                     (fail)))
                                ((member nm '("LDB" "DPB") :test #'string=)
                                 (let ((bs (if (string= nm "LDB") (first args) (second args))))
                                   (if (and (consp bs) (symbolp (car bs)) (string= (symbol-name (car bs)) "BYTE")
                                            (= (length bs) 3) (integerp (second bs)) (<= 0 (second bs) 64)
                                            (= (length args) (if (string= nm "LDB") 2 3)))
                                       (if (string= nm "LDB")
                                           (list op (walk bs nil) (walk (second args) nil))
                                           (list op (walk (first args) nil) (walk bs nil) (walk (third args) nil)))
                                       (fail))))
                                ((string= nm "BIT-FIELD")
                                 (if (and (= (length args) 3) (integerp (third args)) (<= 0 (third args) 64))
                                     (list op (walk (first args) nil) (walk (second args) nil) (third args))
                                     (fail)))
                                ((member nm '("BIT-AT" "B2I" "=" "EQL" "/=" "<" "<=" ">" ">=" "AND" "OR" "NOT")
                                         :test #'string=)
                                 (cons op (mapcar (lambda (a) (walk a nil)) args)))
                                ((string= nm "IF")
                                 (if (= (length args) 3)
                                     (list 'if (walk (first args) nil)
                                           (walk (second args) mod-p)
                                           (walk (third args) mod-p))
                                     (fail)))
                                (t (fail))))))))
                    (let* ((isel::*uwidth-leaf* (lambda (x) (third (assoc x fields)))) (expr (walk val t)))
                      (unless failed
                        (values rd (nreverse regs) expr gw write-z))))))))))))

  (defun rec-known-written-gprs (insn)
    "Inspect INSN's DEFINSN writes -> (values gprs clobber-all-p) for Pass-1 invalidation of non-folding instructions."
    (let* ((isa (insn-isa insn))
           (gcnt (isa-gpr-count isa))
           (field-names (mapcar #'first (insn-fields insn)))
           (isel::*pure-fns* (isel::guest-readers isa))
           (isel::*field-widths* (isel::guest-field-widths isa insn))
           (isel::*static-split-depth* 8)
           (w (ignore-errors (isel::guest-writes insn nil))))
      (if (or (null w)
              (some (lambda (x) (or (eq (car x) :unknown) (eq (car x) :unsupported))) w))
          (values nil t)
          (let ((gprs nil))
            (dolist (p w (values (nreverse gprs) nil))
              (when (and (consp (car p)) (eq (caar p) :reg))
                (let ((r (second (car p))))
                  (if (or (and (symbolp r) (member r field-names :test #'eq))
                          (and (integerp r) (<= 0 r) (< r gcnt)))
                      (pushnew r gprs :test #'equal)
                      (return-from rec-known-written-gprs (values nil t))))))))))

  (defun rec-known-name (prefix suffix)
    (intern (format nil "~A-~A" (symbol-name prefix) suffix) :rec)))

(defmacro define-rec-known (prefix &key isa decode (zero-reg :auto) (pc-width 32) jump-target-fn skip-p)
  "Define a guest-neutral Pass-1 forward known-values fold (<PREFIX>-FOLD-BEGIN, <PREFIX>-FOLD, and
   optional <PREFIX>-FOLD-JUMP) over *REC-KV* / *REC-KN* from ISA's DEFINSN descriptions alone."
  (let* ((isa-val (eval isa))
         (gw (or (isa-gpr-width isa-val) 64))
         (zreg (if (eq zero-reg :auto) (isa-hard-zero-gpr isa-val) zero-reg))
         (zmask (if (and (integerp zreg) (<= 0 zreg 63)) (ash 1 zreg) 0))
         (ctrl (core:find-control isa-val nil))
         (pc-form (getf ctrl :pc))
         (npc-form (getf ctrl :npc))
         (ib (let ((b (getf ctrl :insn-bytes))) (if (integerp b) b 4)))
         (wt (if (<= ib 2) 'u16 (if (<= ib 4) 'u32 'u64)))
         (jfn (and jump-target-fn (eval jump-target-fn)))
         (skp (and skip-p (eval skip-p)))
         (cases nil)
         (jumps nil))
    (when jfn
      (dolist (i (isa-insn-list isa-val))
        (let ((e (funcall jfn i)))
          (when e
            (let ((regs nil)
                  (fields (mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) insn))) (insn-fields i))))
              (labels ((sub (x)
                         (cond ((and (consp x) (eq (car x) :reg))
                                (pushnew (second x) regs :test #'equal)
                                `(aref *rec-kv* ,(second x)))
                               ((and pc-form (equal x pc-form)) 'pc)
                               ((and npc-form (equal x npc-form)) 'npc)
                               ((consp x) (cons (sub (car x)) (sub (cdr x))))
                               (t x))))
                (let ((v (sub e)))
                  (push `(,(insn-index i)
                          (let ,fields
                            (declare (ignorable ,@(mapcar #'first fields)))
                            (if (and ,@(mapcar (lambda (r) `(logbitp ,r *rec-kn*)) regs))
                                (wrap ,pc-width ,v)
                                +rec-no-jump+)))
                        jumps))))))))
    (dolist (i (isa-insn-list isa-val))
      (let ((fields (mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) insn))) (insn-fields i))))
        (multiple-value-bind (rd regs expr egw wz)
            (unless (and skp (funcall skp i))
              (rec-known-insn-expr i :read-val-fn (lambda (r) `(aref *rec-kv* ,r)) :pc-var nil))
          (declare (ignore egw))
          (if rd
              (let ((update `(if (and ,@(mapcar (lambda (rz)
                                                  (if (cdr rz)
                                                      `(or (= ,(car rz) ,(cdr rz)) (logbitp ,(car rz) *rec-kn*))
                                                      `(logbitp ,(car rz) *rec-kn*)))
                                                regs))
                                 (progn
                                   (setf (aref *rec-kv* ,rd) (wrap ,gw ,expr))
                                   (setq *rec-kn* (logior *rec-kn* (ash (the u64 1) ,rd))))
                                 (setq *rec-kn* (logandc2 *rec-kn* (ash (the u64 1) ,rd))))))
                (push `(,(insn-index i)
                        (let ,fields
                          (declare (ignorable ,@(mapcar #'first fields)))
                          ,(if wz `(unless (= ,rd ,wz) ,update) update)))
                      cases))
              (multiple-value-bind (gprs all) (rec-known-written-gprs i)
                (cond
                  (all (push `(,(insn-index i) (setq *rec-kn* ,zmask)) cases))
                  (gprs (push `(,(insn-index i)
                                (let ,fields
                                  (declare (ignorable ,@(mapcar #'first fields)))
                                  ,@(mapcar (lambda (g) `(setq *rec-kn* (logandc2 *rec-kn* (ash (the u64 1) ,g)))) gprs)))
                              cases))))))))
    `(progn
       (defun ,(rec-known-name prefix "FOLD-BEGIN") ()
         "reset the Pass-1 known-values GPR fold for a new block"
         ,@(when (integerp zreg) `((setf (aref *rec-kv* ,zreg) 0)))
         (setq *rec-kn* ,zmask)
         nil)
       ,@(when jfn
           (let ((pt (if (<= pc-width 32) 'u32 'u64)))
             `((defun ,(rec-known-name prefix "FOLD-JUMP") (insn pc)
                 "the target of INSN at PC, an unconditional jump whose GPRs the fold knows; +REC-NO-JUMP+ else"
                 (declare (type ,wt insn) (type ,pt pc) (ignorable pc))
                 (let ((npc (wrap ,pc-width (+ pc ,ib))))
                   (declare (type ,pt npc) (ignorable npc))
                   (the u64 (case (,decode insn) ,@(sort jumps #'< :key #'car) (t +rec-no-jump+))))))))
       (defun ,(rec-known-name prefix "FOLD") (insn)
         "advance the Pass-1 known-values GPR fold over INSN"
         (declare (type ,wt insn))
         (case (,decode insn)
           ,@(sort cases #'< :key #'car)
           (t (setq *rec-kn* ,zmask)))
         ,@(when (integerp zreg)
             `((setf (aref *rec-kv* ,zreg) 0)
               (setq *rec-kn* (logior *rec-kn* ,zmask))))
         nil))))
