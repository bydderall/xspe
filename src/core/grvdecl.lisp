;;;; grvdecl.lisp - declarative DEFISA/DEFREGS/DEFINSN derivation and shared backend generator for core:grv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One architecture-neutral declarative framework for grv GPU back ends (issues #3988, #4365):
;;;;   1. DEFREGS register-file derivation: GPR count/width/zero-register/allocatable ceiling and
;;;;      predicate-file count queried directly from each target ISA's DEFREGS declarations.
;;;;   2. DEFINSN operand/result register-file & encoding derivation (GRV-INSN-REG-FILES,
;;;;      GRV-INSN-ASM-HEAD, GRV-DECL-ENC-WORD): derives EVERY written destination and EVERY
;;;;      read operand register-file class directly from DEFINSN bodies + DEFREGS, refusing any
;;;;      operand encoding field whose class cannot be resolved at build time.
;;;;      Note on unification with isel's OPERAND-FILES (src/isel/host.lisp) and
;;;;      GUEST-REGISTER-FIELDS (src/isel/guest.lisp): both files are plan-searched across all
;;;;      machines and rely on XSPE_ISEL_CORE's insn-canon/symexec; OPERAND-FILES skips :gpr and
;;;;      ISA-keyed DEFREGS entries, and GUEST-REGISTER-FIELDS returns a flat field list without
;;;;      splitting destinations from sources or handling raw (aref (<slot> cpu) ...) bodies.
;;;;      Keeping the full derivation here in :core lets backends run without XSPE_ISEL_CORE and
;;;;      allows host.lisp/guest.lisp to layer over core:grv-insn-reg-files in a later plan group.
;;;;   3. Shared build-time tile projection, tile-derived operand kinds cross-checked against
;;;;      DEFINSN register classes (GRV-DECL-TILE-OKINDS), leaf predicate, and recursive plan-tree
;;;;      codegen (GRV-DECL-PLAN-FORM, GRV-DECL-KIND-FORM).
;;;;   4. Declarative static-subset backend generator (DEFINE-GRV-BACKEND): owns expand tables,
;;;;      plan-switch generation (via core:define-grv-plans), refusal/value state, register-allocated
;;;;      parallel moves & operand materializers (swallowing core:grvalloc's DEFINE-GRV-RA-MOVES),
;;;;      structured region/gamma/theta traversal (swallowing core:grvwalk's DEFINE-GRV-WALK and
;;;;      optional DEFINE-GRV-SLOT-ALLOC), common IR node dispatch, and the compile driver.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-isa-reg-files grv-isa-gpr-file grv-isa-gpr-count grv-isa-gpr-width
            grv-isa-zero-reg grv-isa-alloc-regs grv-isa-pred-file grv-isa-pred-count
            grv-isa-has-insn-p grv-insn-reg-files grv-insn-asm-head grv-decl-enc-word
            grv-decl-bits grv-decl-project-tiles grv-decl-tile-okinds grv-decl-leaf-p
            grv-decl-plan-form grv-decl-kind-form
            grv-decl-const-addr define-grv-backend)
          :core)

  ;;; ---- 1. DEFREGS register-file layout derivation ----------------------------------------

  (defun grv-isa-reg-files (isa)
    "Register files declared by DEFREGS for ISA (checks ISA's state key via FIND-REGS and ISA directly)."
    (or (find-regs isa nil)
        (gethash isa *regs*)))

  (defun grv-isa-gpr-file (isa)
    "Primary general-purpose register file (:role :gpr) declared by DEFREGS for ISA, or nil."
    (find :gpr (grv-isa-reg-files isa) :key #'rf-role))

  (defun grv-isa-gpr-count (isa)
    "Register count of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (rf-count rf))))

  (defun grv-isa-gpr-width (isa)
    "Bit width of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (rf-width rf))))

  (defun grv-isa-zero-reg (isa)
    "Hardwired zero register index of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (or (rf-zero-reads rf) (rf-zero rf)))))

  (defun grv-isa-alloc-regs (isa &key (pair-align 1))
    "Usable allocatable GPR ceiling for ISA from DEFREGS (excluding a top zero register and
     rounded down to a multiple of PAIR-ALIGN)."
    (let ((n (grv-isa-gpr-count isa)))
      (when n
        (let* ((z (grv-isa-zero-reg isa))
               (usable (if (and z (= z (1- n))) (1- n) n)))
          (* pair-align (floor usable pair-align))))))

  (defun grv-isa-pred-field (rf)
    "Repeated 1-bit field entry (name lsb 1 count ...) in register file RF, or nil."
    (find-if (lambda (fld)
               (and (consp fld) (>= (length fld) 4)
                    (eql (third fld) 1) (integerp (fourth fld)) (> (fourth fld) 1)))
             (rf-fields rf)))

  (defun grv-isa-pred-file-p (rf)
    "T when register file RF is a non-uniform 1-bit predicate register file or bitfield bank."
    (and (not (rf-uniform rf))
         (not (member (rf-role rf) '(:gpr :flags :end :discard :lane)))
         (or (and (eql (rf-width rf) 1) (integerp (rf-count rf)) (> (rf-count rf) 0))
             (and (grv-isa-pred-field rf) t))))

  (defun grv-isa-pred-file (isa)
    "Primary non-uniform predicate register file declared by DEFREGS for ISA, or nil."
    (find-if #'grv-isa-pred-file-p (grv-isa-reg-files isa)))

  (defun grv-isa-pred-count (isa)
    "Number of predicate registers declared by DEFREGS for ISA (0 when absent)."
    (let ((pf (grv-isa-pred-file isa)))
      (cond ((null pf) 0)
            ((and (eql (rf-width pf) 1) (integerp (rf-count pf))) (rf-count pf))
            (t (let ((fld (grv-isa-pred-field pf)))
                 (if fld (fourth fld) 0))))))

  ;;; ---- 2. DEFINSN operand/result register-file & encoding derivation ---------------------

  (defun %grv-rf-class (rf)
    "Canonical register-file class keyword (:gpr, :pred, or file name keyword) for RF."
    (cond ((eq (rf-role rf) :gpr) :gpr)
          ((grv-isa-pred-file-p rf) :pred)
          (t (intern (symbol-name (rf-name rf)) :keyword))))

  (defun %grv-resolve-idx (idx env field-alist &optional (depth 0))
    "Resolve register index form IDX through local let-bindings ENV to an encoding field symbol
     from FIELD-ALIST, or an integer constant slot index when no field is named."
    (when (> depth 16) (return-from %grv-resolve-idx nil))
    (cond
      ((integerp idx) idx)
      ((symbolp idx)
       (let ((hit (assoc (symbol-name idx) field-alist :test #'string-equal)))
         (if hit
             (cdr hit)
             (let ((bound (assoc idx env :test #'eq)))
               (and bound (%grv-resolve-idx (cdr bound) env field-alist (1+ depth)))))))
      ((and (consp idx) (symbolp (car idx))
            (member (symbol-name (car idx)) '("WRAP" "THE") :test #'string-equal)
            (= (length idx) 3))
       (%grv-resolve-idx (third idx) env field-alist (1+ depth)))
      ;; An adjacent register in a pair still comes from the same field.
      ((and (consp idx) (symbolp (car idx))
            (member (symbol-name (car idx)) '("1+" "1-") :test #'string-equal)
            (= (length idx) 2))
       (let ((base (%grv-resolve-idx (second idx) env field-alist (1+ depth))))
         (if (integerp base)
             (if (string-equal (symbol-name (car idx)) "1+") (1+ base) (1- base))
             base)))
      ((and (consp idx) (symbolp (car idx))
            (member (symbol-name (car idx)) '("LOGAND" "+") :test #'string-equal)
            (= (length idx) 3))
       (or (%grv-resolve-idx (second idx) env field-alist (1+ depth))
           (%grv-resolve-idx (third idx) env field-alist (1+ depth))))
      ((and (consp idx) (symbolp (car idx))
            (string-equal (symbol-name (car idx)) "IF")
            (= (length idx) 4))
       (let ((a (%grv-resolve-idx (third idx) env field-alist (1+ depth)))
             (b (%grv-resolve-idx (fourth idx) env field-alist (1+ depth))))
         (cond ((equal a b) a)
               ((and (symbolp a) (integerp b)) a)
               ((and (symbolp b) (integerp a)) b)
               (t nil))))
      (t nil)))

  (defparameter *%grv-special-heads*
    '("SETF" "LET" "LET*" "IF" "COND" "CASE" "ECASE" "WHEN" "UNLESS" "PROGN" "PROG1"
      "BLOCK" "RETURN-FROM" "LAMBDA" "AND" "OR" "NOT" "DOTIMES" "DOLIST" "LOOP" "SETQ"
      "QUOTE" "DECLARE" "THE" "AREF" "REG" "SET-REG" "REG-FIELD" "SET-REG-FIELD" "SET-REG-FIELDS"
      "RAISE" "VALUES")
    "Form heads walked structurally by GRV-INSN-REG-FILES without macroexpansion.")

  (defun %grv-find-insn (isa name)
    "Resolve instruction NAME (symbol or string) in ISA."
    (find-insn isa (if (symbolp name) name (intern (string-upcase name) (symbol-package isa)))))

  (defun grv-isa-has-insn-p (isa name)
    "True when ISA and its DEFINSN entry NAME are loaded in the current image."
    (let ((def (gethash isa *isas*)))
      (and def
           (let ((sym (if (symbolp name) name (intern (string-upcase name) (symbol-package isa)))))
             (and (gethash sym (isa-insns-by-name def)) t)))))

  (defun %grv-key-member-p (key list)
    "True when field symbol or slot integer KEY matches an entry in LIST (case-insensitive for symbols)."
    (member key list
            :test (lambda (a b)
                    (if (and (symbolp a) (symbolp b))
                        (string-equal (symbol-name a) (symbol-name b))
                        (equal a b)))))

  (defun grv-insn-reg-files (isa name &key expect-fields expect-dsts expect-arity require-dst (error-p t))
    "Derive (values dst-classes arg-classes arg-fields dst-fields) for DEFINSN NAME of ISA
     directly from its body and ISA's DEFREGS declarations:
       - DST-CLASSES / DST-FIELDS list EVERY register destination written by NAME in body order
         (e.g. dual-output arithmetic, add-with-carry, compare writing both mask and register);
       - ARG-CLASSES / ARG-FIELDS list every source operand read by NAME in body order.
     Build-time refusal guards (signal ERROR when ERROR-P is true, default; else return
     (values nil nil nil nil reason)):
       - refuses if the body accesses an undeclared register file;
       - refuses if any field in EXPECT-FIELDS or EXPECT-DSTS has no derived class;
       - refuses if REQUIRE-DST is true and no destination register file is written, or
         if EXPECT-ARITY is given and does not match (length arg-classes)."
    (let* ((insn (%grv-find-insn isa name))
           (rfs (grv-isa-reg-files isa))
           (slot-map (loop for rf in rfs when (rf-slot rf)
                           collect (cons (rf-slot rf) (%grv-rf-class rf))))
           (name-map (loop for rf in rfs
                           collect (cons (symbol-name (rf-name rf)) (%grv-rf-class rf))))
           (field-alist (loop for f in (insn-fields insn)
                              collect (cons (symbol-name (first f)) (first f))))
           (writes nil)
           (reads nil))
      (labels ((fail (reason fmt &rest args)
                 (if error-p
                     (apply #'error fmt args)
                     (return-from grv-insn-reg-files (values nil nil nil nil reason))))
               (class-of-slot (sym)
                 (and (symbolp sym)
                      (or (cdr (assoc sym slot-map :test #'eq))
                          (cdr (assoc (symbol-name sym) slot-map :key #'symbol-name :test #'string-equal)))))
               (class-of-file (sym)
                 (and (symbolp sym)
                      (or (cdr (assoc (symbol-name sym) name-map :test #'string-equal))
                          (fail :undeclared-file "grvdecl: ~A of ~S references undeclared DEFREGS file ~S"
                                name isa sym))))
               (note-write (key cls idx-form)
                 (when cls
                   (unless key
                     (fail :unresolved-index "grvdecl: ~A of ~S has unresolved destination index ~S"
                           name isa idx-form))
                   (let ((entry (cons key cls)))
                     (unless (member entry writes :test #'equal)
                       (push entry writes)))))
               (note-read (key cls idx-form)
                 (when cls
                   (unless key
                     (fail :unresolved-index "grvdecl: ~A of ~S has unresolved operand index ~S"
                           name isa idx-form))
                   (unless (assoc key reads :test #'equal)
                     (push (cons key cls) reads))))
               (walk (form env depth)
                 (when (atom form) (return-from walk nil))
                 (when (> depth 32)
                   (fail :too-deep "grvdecl: ~A of ~S exceeded body walk depth limit (~D)"
                         name isa depth))
                 (let* ((head (car form))
                        (hname (and (symbolp head) (symbol-name head))))
                   (cond
                     ((null hname)
                      (dolist (sub form) (walk sub env (1+ depth))))
                     ((member hname '("QUOTE" "DECLARE") :test #'string-equal)
                      nil)
                     ((member hname '("CASE" "ECASE") :test #'string-equal)
                      (walk (second form) env (1+ depth))
                      (dolist (clause (cddr form))
                        (when (consp clause)
                          (dolist (sub (cdr clause)) (walk sub env (1+ depth))))))
                     ((string-equal hname "COND")
                      (dolist (clause (cdr form))
                        (when (consp clause)
                          (dolist (sub clause) (walk sub env (1+ depth))))))
                     ((string-equal hname "SETF")
                      (loop for (place val) on (cdr form) by #'cddr do
                        (when (and (consp place) (symbolp (car place))
                                   (string-equal (symbol-name (car place)) "AREF")
                                   (consp (second place)) (symbolp (car (second place))))
                          (let ((cls (class-of-slot (car (second place)))))
                            (when cls
                              (note-write (%grv-resolve-idx (third place) env field-alist) cls (third place)))))
                        (walk val env (1+ depth))))
                     ((string-equal hname "SET-REG")
                      (let ((cls (class-of-file (second form))))
                        (if (cdddr form)
                            (progn
                              (note-write (%grv-resolve-idx (third form) env field-alist) cls (third form))
                              (dolist (sub (cdddr form)) (walk sub env (1+ depth))))
                            (progn
                              (note-write (second form) cls (second form))
                              (dolist (sub (cddr form)) (walk sub env (1+ depth)))))))
                     ((string-equal hname "SET-REG-FIELD")
                      (let* ((cls (class-of-file (second form)))
                             (spec (third form)))
                        (if (consp spec)
                            (note-write (%grv-resolve-idx (second spec) env field-alist) cls (second spec))
                            (note-write spec cls spec)))
                      (dolist (sub (cdddr form)) (walk sub env (1+ depth))))
                     ((string-equal hname "SET-REG-FIELDS")
                      (let ((cls (class-of-file (second form))))
                        (loop for (spec val) on (cddr form) by #'cddr do
                          (if (consp spec)
                              (note-write (%grv-resolve-idx (second spec) env field-alist) cls (second spec))
                              (note-write spec cls spec))
                          (walk val env (1+ depth)))))
                     ((string-equal hname "AREF")
                      (let ((cls (and (consp (second form)) (class-of-slot (car (second form))))))
                        (if cls
                            (note-read (%grv-resolve-idx (third form) env field-alist) cls (third form))
                            (dolist (sub (cdr form)) (walk sub env (1+ depth))))))
                     ((string-equal hname "REG")
                      (let ((cls (class-of-file (second form))))
                        (when (and cls (third form))
                          (note-read (%grv-resolve-idx (third form) env field-alist) cls (third form)))))
                     ((string-equal hname "REG-FIELD")
                      (let ((cls (class-of-file (second form))))
                        (when (and cls (fourth form))
                          (note-read (%grv-resolve-idx (fourth form) env field-alist) cls (fourth form)))))
                     ((string-equal hname "LET")
                      (let ((next-env env))
                        (dolist (b (second form))
                          (when (consp b)
                            (walk (second b) env (1+ depth))
                            (push (cons (first b) (second b)) next-env)))
                        (dolist (sub (cddr form)) (walk sub next-env (1+ depth)))))
                     ((string-equal hname "LET*")
                      (let ((cur-env env))
                        (dolist (b (second form))
                          (when (consp b)
                            (walk (second b) cur-env (1+ depth))
                            (push (cons (first b) (second b)) cur-env)))
                        (dolist (sub (cddr form)) (walk sub cur-env (1+ depth)))))
                     ((and (macro-function head)
                           (not (member hname *%grv-special-heads* :test #'string-equal)))
                      (multiple-value-bind (exp expanded-p) (macroexpand-1 form)
                        (if expanded-p
                            (walk exp env (1+ depth))
                            (dolist (sub (cdr form)) (walk sub env (1+ depth))))))
                     (t
                      (dolist (sub (cdr form)) (walk sub env (1+ depth))))))))
        (dolist (form (insn-body insn))
          (walk form nil 0))
        (let* ((ord-r (nreverse reads))
               (sym-r (remove-if-not (lambda (p) (symbolp (car p))) ord-r))
               (kept-r (if sym-r sym-r ord-r))
               (ord-w (nreverse writes))
               (sym-w (remove-if-not (lambda (p) (symbolp (car p))) ord-w))
               (kept-w (if sym-w sym-w ord-w))
               (dst-classes (mapcar #'cdr kept-w))
               (dst-fields (mapcar #'car kept-w))
               (arg-classes (mapcar #'cdr kept-r))
               (arg-fields (mapcar #'car kept-r)))
          (when (and require-dst (null dst-classes))
            (fail :missing-dst "grvdecl: ~A of ~S writes no declared DEFREGS destination" name isa))
          (when (and expect-arity (/= (length arg-classes) expect-arity))
            (fail :arity-mismatch
                  "grvdecl: ~A of ~S operand register-file arity mismatch (~D derived vs ~D expected)"
                  name isa (length arg-classes) expect-arity))
          (dolist (ef expect-fields)
            (unless (or (%grv-key-member-p ef arg-fields) (%grv-key-member-p ef dst-fields))
              (fail :unclassified-field
                    "grvdecl: ~A of ~S has no derived register-file class for operand field ~S"
                    name isa ef)))
          (dolist (df expect-dsts)
            (unless (%grv-key-member-p df dst-fields)
              (fail :unclassified-dst
                    "grvdecl: ~A of ~S has no derived register-file class for destination field ~S"
                    name isa df)))
          (values dst-classes arg-classes arg-fields dst-fields)))))

  (defun grv-insn-asm-head (isa name)
    "Primary assembly mnemonic head declared by (:asm ...) on DEFINSN NAME of ISA, or nil."
    (let ((asm (insn-asm (%grv-find-insn isa name))))
      (and (consp asm) (first asm))))

  ;;; ---- 3. Shared build-time tile projection, tile okinds & plan-tree codegen -------------

  (defun grv-decl-bits (kind &optional wide64)
    "Project float tile kind KIND onto integer bit-pattern kind (:f32 -> :u32, :f64 -> :u64)."
    (cond ((eq kind :f32) :u32)
          ((and wide64 (eq kind :f64)) :u64)
          (t kind)))

  (defun grv-decl-project-tiles (raw-tiles &key approx-p wide64 dedup-op orig-rkind-key orig-okinds-key filter)
    "Normalize host RAW-TILES for core:grv matching: map :f32 -> :u32 (and :f64 -> :u64 when
     WIDE64), preserve original kinds under ORIG-RKIND-KEY / ORIG-OKINDS-KEY, tag :approx t
     when APPROX-P holds, and deduplicate by :op (when DEDUP-OP) or (:op :rkind :okinds)."
    (let ((seen nil)
          (out nil)
          (rkey (or orig-rkind-key :orig-rkind))
          (okey orig-okinds-key))
      (dolist (tl raw-tiles (nreverse out))
        (let* ((op (getf tl :op))
               (rk (getf tl :rkind))
               (oks (getf tl :okinds))
               (brk (grv-decl-bits rk wide64))
               (boks (mapcar (lambda (k) (grv-decl-bits k wide64)) oks))
               (dkey (if dedup-op op (list op brk boks))))
          (when (and (or (null filter) (funcall filter tl))
                     (not (member dkey seen :test #'equal)))
            (push dkey seen)
            (push (append (list :op op :rkind brk :okinds boks rkey rk)
                          (when okey (list okey oks))
                          (when (and approx-p (funcall approx-p op rk oks tl)) (list :approx t))
                          (loop for (k v) on tl by #'cddr
                                unless (member k '(:op :rkind :okinds))
                                  append (list k v)))
                  out))))))

  (defun grv-decl-tile-okinds (tiles op &optional isa &key insn-name (error-p t))
    "Return operand kinds for OP directly from its tile in TILES (preserving :u64/:f64/:u32/:f32/:bool).
     When ISA is given, cross-checks arity, destination class, and every operand's register-file class
     against GRV-INSN-REG-FILES, signalling an error at build time on any mismatch (or returning
     (values nil reason) when ERROR-P is nil)."
    (flet ((fail (reason fmt &rest args)
             (if error-p
                 (apply #'error fmt args)
                 (return-from grv-decl-tile-okinds (values nil reason)))))
      (let* ((tl (or (find op tiles :key (lambda (entry) (getf entry :op)) :test #'equal)
                     (fail :missing-tile "grvdecl: no tile for op ~S" op)))
             (rk (getf tl :rkind))
             (oks (getf tl :okinds)))
        (when isa
          (let ((has-pred (> (grv-isa-pred-count isa) 0))
                (iname (or insn-name (if (consp op) (first op) op))))
            (multiple-value-bind (dst-clss arg-clss af df why)
                (grv-insn-reg-files isa iname :expect-arity (length oks) :require-dst t :error-p error-p)
              (declare (ignore af df))
              (when why (return-from grv-decl-tile-okinds (values nil why)))
              (when has-pred
                (let ((want-dst (if (eq rk :bool) :pred :gpr)))
                  (unless (member want-dst dst-clss)
                    (fail :kind-mismatch
                          "grvdecl: tile ~S result kind ~S disagrees with DEFINSN ~S destinations ~S"
                          op rk iname dst-clss)))
                (loop for ok in oks for cls in arg-clss for i from 0
                      for want = (if (eq ok :bool) :pred :gpr)
                      unless (eq cls want)
                        do (fail :kind-mismatch
                                 "grvdecl: tile ~S operand ~D kind ~S disagrees with DEFINSN ~S class ~S"
                                 op i ok iname cls))))))
        oks)))

  (defun grv-decl-leaf-p (expr kind leaves &key bool-mask wide64)
    "Arch-neutral leaf predicate for grv host tables: leaf symbol or bounded integer constant."
    (cond
      ((eq kind :u32)
       (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF))))
      ((eq kind :bool)
       (if bool-mask
           (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF)))
           (or (member expr leaves) (eql expr 0) (eql expr 1))))
      ((and wide64 (eq kind :u64))
       (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFFFFFFFFFF))))
      (t nil)))

  (defun grv-decl-plan-form (plan &key leaf-fn const-fn call-fn okinds-fn (ekind :u32))
    "Recursively compile a proved grv PLAN (operand index, (:const n), or (op sub-plan ...))
     into static-subset Lisp code. LEAF-FN takes (index ekind), CONST-FN takes (value ekind),
     OKINDS-FN takes (op) -> operand kind list, and CALL-FN takes (op arg-vars okinds)."
    (cond
      ((integerp plan) (funcall leaf-fn plan ekind))
      ((and (consp plan) (eq (car plan) :const)) (funcall const-fn (second plan) ekind))
      ((consp plan)
       (let* ((op (first plan))
              (sub-plans (rest plan))
              (oks (if okinds-fn
                       (funcall okinds-fn op)
                       (make-list (length sub-plans) :initial-element :u32)))
              (vars (loop for i below (length sub-plans) collect (gensym "A"))))
         `(let* ,(loop for v in vars for sp in sub-plans for ok in oks
                       collect `(,v ,(grv-decl-plan-form sp :leaf-fn leaf-fn :const-fn const-fn
                                                         :call-fn call-fn :okinds-fn okinds-fn :ekind ok)))
            (declare (type u32 ,@vars))
            ,(funcall call-fn op vars oks))))
      (t (error "grvdecl: malformed plan ~S" plan))))

  (defun grv-decl-kind-form (name plan &key gen-fn canon-nan-fn dst-place)
    "Build the per-kind emission form for grv kind NAME and proved PLAN, wrapping with
     CANON-NAN-FN when exact-model NaN canonicalization applies and storing into DST-PLACE."
    (let* ((raw (funcall gen-fn plan (grv-kind-prop name :type)))
           (val (if (and canon-nan-fn
                         (not (eq *grv-float-model* :unsafe))
                         (grv-kind-makes-nan-p name))
                    (funcall canon-nan-fn raw)
                    raw)))
      (if dst-place `(setf ,dst-place ,val) val))))

;;; ---- 4. Static-subset encoding & backend generator macros --------------------------------

(defmacro grv-decl-enc-word (isa name &rest pairs)
  "Encode DEFINSN NAME of ISA from distinct FIELD VALUE pairs via core:grvenc:
   returns a u64 expression for <= 64-bit ISAs (GRV-ENC-WORD-U64) or a list of u32
   template words for wider ISAs (GRV-ENC-TEMPLATE)."
  (if (<= (grv-enc-word-bits isa) 64)
      `(grv-enc-word-u64 ,isa ,name ,@pairs)
      `(quote ,(apply #'grv-enc-template isa name pairs))))

(defmacro grv-decl-const-addr (node refuse-fn &optional (shift 0))
  "Extract constant byte/word offset of binding-0 load/store NODE, shifted right by SHIFT;
   calls (REFUSE-FN 3 kind) and returns 0 when binding /= 0 or address is non-constant."
  (let ((xv (gensym "X")) (av (gensym "A")))
    `(let* ((,xv ,node)
            (,av (grv-arg-of ,xv 1)))
       (declare (type u32 ,xv ,av))
       (if (and (= (grv-imm-of ,xv) 0) (grv-const-p ,av))
           ,(if (= shift 0)
                `(grv-imm-of ,av)
                `(ash (grv-imm-of ,av) ,(- shift)))
           (progn (,refuse-fn 3 (aref *grv-kind* ,xv)) 0)))))

(defmacro define-grv-backend
    (prefix &key short backend isa (mode :linear) (value-mode :ssa)
                 wide64 count-insns
                 ;; plan switch & expansion
                 (define-expand-table t) (populate-plans t) (plan-return-one t)
                 expand-table expand-slot kind-fn emit-fn (loop-division 0)
                 ;; refusal / status (omit for generated *<PREFIX>-WHY* / <SHORT>-REFUSE)
                 why-var why-kind-var refuse-fn (refuse-arity 2)
                 (unknown-refuse 1) (wide-refuse 2) (stage-refuse 2)
                 ;; SSA / linear / node hooks
                 const-u32 const-bool addr load store stage-node extra-node
                 ;; RA (core:grvalloc) declarative rows (used when :value-mode :ra)
                 (ra-scratch-regs 0) ra-max-regs ra-zero-reg (ra-pred-scratch 0) (ra-pair-align 2)
                 ra-copy ra-pred-copy ra-reg-to-pred ra-pred-to-reg ra-const-to-reg ra-const-to-pred
                 ra-optimize ra-prolog
                 ;; Structured walk (core:define-grv-walk) declarative rows (used when :mode :structured)
                 pc (tmps-cap 64) (max-carry 64) (carry-refuse 5)
                 walk-use walk-def
                 sched-pure sched-run sched-in sched-out (sched-cap 512)
                 move gamma-sel-max gamma-sel-pred gamma-sel gamma-vars gamma-then gamma-else gamma-end
                 theta-vars theta-enter theta-body theta-pred-save
                 theta-save theta-restore theta-branch theta-exit theta-extend-hook
                 ;; Two-pass slot allocator (core:define-grv-slot-alloc) declarative plist (optional)
                 slot-alloc
                 ;; Compile lifecycle
                 begin overflow-p finish compile-name)
  "Generate a complete static-subset grv backend from declarative rows:
     - expand table (+<PREFIX>-EXPAND-SLOT+, *<PREFIX>-EXPANDED*) and DEFINE-<PREFIX>-PLANS
       (via core:define-grv-plans);
     - value table (*<SHORT>-ID* for :ssa) or full core:grvalloc integration for :ra (deriving
       allocatable GPR ceiling and zero register from DEFREGS, generating DEFINE-GRV-RA-MOVES,
       <SHORT>-FLUSH-MOVES, and operand materializers <SHORT>-IN-GPR / -IN-PAIR / -AS-PRED /
       -BOOL-TARGET-PRED / -FINISH-BOOL / -BOOL-IN-GPR);
     - structured region/gamma/theta walk directly via core:define-grv-walk (and optional
       core:define-grv-slot-alloc when :slot-alloc is supplied) with zero escape hooks;
     - common IR node dispatcher (<SHORT>-NODE) and compile driver (<PREFIX>-COMPILE)."
  (labels ((sym (&rest parts) (intern (format nil "~{~A~}" parts) (symbol-package prefix)))
           (hook (h &rest args)
             (cond ((null h) nil)
                   ((null (first h)) `(progn ,@(rest h)))
                   (t `(let ,(mapcar #'list (first h) args)
                         (declare (ignorable ,@(first h)) (type u32 ,@(first h)))
                         ,@(rest h))))))
    (let* ((sh (or short prefix))
           (own-why (null why-var))
           (wvar (or why-var (sym "*" prefix "-WHY*")))
           (wkvar (or why-kind-var (sym "*" prefix "-WHY-KIND*")))
           (rfn (or refuse-fn (sym sh "-REFUSE")))
           (r-arity (if refuse-fn refuse-arity 2))
           (id-var (sym "*" sh "-ID*"))
           (bytes-var (sym "*" sh "-BYTES*"))
           (insns-var (sym "*" sh "-INSNS*"))
           (exp-var (or expand-table (sym "*" prefix "-EXPANDED*")))
           (exp-slot (or expand-slot (sym "+" prefix "-EXPAND-SLOT+")))
           (plans-mac (sym "DEFINE-" prefix "-PLANS"))
           (emit-kind-fn (sym prefix "-EMIT-KIND"))
           (val-fn (sym sh "-VAL"))
           (inc-fn (sym sh "-INC"))
           (addr-fn (sym sh "-ADDR"))
           (node-fn (sym sh "-NODE"))
           (compile-fn (or compile-name (sym prefix "-COMPILE")))
           (walk-mode-var (sym "*" sh "-WALK-MODE*"))
           (walk-pos-var (sym "*" sh "-WALK-POS*"))
           (walk-tmps-var (sym "*" sh "-WALK-TMPS*"))
           (walk-rfn (if (= r-arity 1) rfn (sym sh "-WALK-REFUSE")))
           (moves-fn (sym sh "-MOVES"))
           (flush-fn (sym sh "-FLUSH-MOVES"))
           (as-pred-fn (sym sh "-AS-PRED"))
           (finish-bool-fn (sym sh "-FINISH-BOOL"))
           (bool-target-fn (sym sh "-BOOL-TARGET-PRED"))
           (in-gpr-fn (sym sh "-IN-GPR"))
           (in-pair-fn (sym sh "-IN-PAIR"))
           (bool-in-gpr-fn (sym sh "-BOOL-IN-GPR"))
           (eff-max-regs (or ra-max-regs (and isa (grv-isa-alloc-regs isa :pair-align ra-pair-align))))
           (eff-zero-reg (or ra-zero-reg (and isa (grv-isa-zero-reg isa))))
           (eff-walk-use (or walk-use (when (eq value-mode :ra) 'grv-ra-node-of)))
           (eff-walk-def (or walk-def (when (eq value-mode :ra) 'grv-ra-node-of)))
           (eff-move (or move
                         (when (eq value-mode :ra)
                           `((o src)
                             (when (and (= ,wvar 0) (grv-live-p o) (/= (aref *grv-type* o) +grv-state+))
                               (grv-ra-pm-add o src))))))
           (xv (gensym "X")) (kv (gensym "K")) (nv (gensym "N")))
      (flet ((refuse-call (code &optional (kind 0))
               (if (= r-arity 1) `(,rfn ,code) `(,rfn ,code ,kind))))
        `(progn
           ,@(when define-expand-table
               `((define-grv-expand-table ,prefix ,backend)))
           (defmacro ,plans-mac (host kinds fusions &optional expand)
             (declare (ignore host fusions))
             `(define-grv-plans ,',prefix ,',backend ,kinds nil ,expand
                :populate ,',populate-plans
                :return-one ,',plan-return-one
                ,@',(when kind-fn `(:kind-fn ,kind-fn))
                ,@',(when emit-fn `(:emit-fn ,emit-fn))))
           ,@(when (eq value-mode :ssa)
               `((define-grv-tables u32 0 (,id-var :nodes "a node's lowered SSA/virtual register value"))))
           ,@(when own-why
               `((declaim (type u32 ,wvar ,wkvar ,bytes-var ,@(when count-insns `(,insns-var))))
                 (defparameter ,wvar 0 "0, or why the last graph was refused")
                 (defparameter ,wkvar 0 "the kind refused")
                 (defparameter ,bytes-var 0 "output size written by the last compile")
                 ,@(when count-insns
                     `((defparameter ,insns-var 0 "instruction count written by the last compile")))
                 (defun ,rfn (why kind)
                   (declare (type u32 why kind))
                   (when (= ,wvar 0) (setq ,wvar why ,wkvar kind))
                   nil)))
           ,@(when (eq value-mode :ssa)
               `((defun ,val-fn (x) (declare (type u32 x)) (aref ,id-var x))))
           ,@(when count-insns
               `((defun ,inc-fn () (setq ,insns-var (wrap 32 (+ ,insns-var 1))))))
           ,@(when addr
               `((defun ,addr-fn (x)
                   (declare (type u32 x))
                   ,(hook addr 'x))))
           ;; ---- Register-allocated backend glue (core:grvalloc + DEFREGS) ----
           ,@(when (eq value-mode :ra)
               `((define-grv-ra-moves ,moves-fn
                   :copy ,ra-copy :pred-copy ,ra-pred-copy
                   :reg-to-pred ,ra-reg-to-pred :pred-to-reg ,ra-pred-to-reg
                   :const-to-reg ,ra-const-to-reg :const-to-pred ,ra-const-to-pred)
                 (defun ,flush-fn ()
                   (when (= ,wvar 0) (,moves-fn))
                   (grv-ra-pm-reset)
                   nil)
                 (defun ,as-pred-fn (x scratch-p)
                   (declare (type u32 x scratch-p))
                   (let ((n (grv-ra-node-of x)))
                     (declare (type u32 n))
                     (when (= (aref *grv-kind* n) (grv-kind "const"))
                       (,ra-const-to-pred scratch-p (grv-imm-of n))
                       (return-from ,as-pred-fn scratch-p))
                     (let ((p (aref *grv-ra-pred* n)))
                       (declare (type u32 p))
                       (if (/= p #xFF)
                           p
                           (progn (,ra-reg-to-pred scratch-p (aref *grv-ra-reg* n)) scratch-p)))))
                 (defun ,finish-bool-fn (x scratch-p)
                   (declare (type u32 x scratch-p))
                   (let ((n (grv-ra-node-of x)))
                     (declare (type u32 n))
                     (when (= (aref *grv-ra-pred* n) #xFF)
                       (,ra-pred-to-reg (aref *grv-ra-reg* n) scratch-p)))
                   0)
                 (defun ,bool-target-fn (x)
                   (declare (type u32 x))
                   (let ((p (aref *grv-ra-pred* (grv-ra-node-of x))))
                     (declare (type u32 p))
                     (the u32 (if (/= p #xFF) p ,ra-pred-scratch))))
                 (defun ,in-gpr-fn (x tmp)
                   (declare (type u32 x tmp))
                   (let ((n (grv-ra-node-of x)))
                     (declare (type u32 n))
                     (the u32 (if (= (aref *grv-kind* n) (grv-kind "const"))
                                  (let ((v (grv-imm-of n)))
                                    (declare (type u32 v))
                                    ,(if eff-zero-reg
                                         `(if (= v 0) ,eff-zero-reg (progn (,ra-const-to-reg tmp v) tmp))
                                         `(progn (,ra-const-to-reg tmp v) tmp)))
                                  (aref *grv-ra-reg* n)))))
                 (defun ,in-pair-fn (x tmp-even)
                   (declare (type u32 x tmp-even))
                   (let ((n (grv-ra-node-of x)))
                     (declare (type u32 n))
                     (the u32 (if (= (aref *grv-kind* n) (grv-kind "const"))
                                  (let ((v (grv-imm64-of n)))
                                    (declare (type u64 v))
                                    (,ra-const-to-reg tmp-even (wrap 32 v))
                                    (,ra-const-to-reg (1+ tmp-even) (wrap 32 (ash v -32)))
                                    tmp-even)
                                  (aref *grv-ra-reg* n)))))
                 (defun ,bool-in-gpr-fn (x tmp)
                   (declare (type u32 x tmp))
                   (let ((n (grv-ra-node-of x)))
                     (declare (type u32 n))
                     (the u32 (cond
                                ((= (aref *grv-kind* n) (grv-kind "const"))
                                 (if (/= (grv-imm-of n) 0)
                                     (progn (,ra-const-to-reg tmp 1) tmp)
                                     ,(or eff-zero-reg `(progn (,ra-const-to-reg tmp 0) tmp))))
                                ((/= (aref *grv-ra-pred* n) #xFF)
                                 (,ra-pred-to-reg tmp (aref *grv-ra-pred* n))
                                 tmp)
                                (t (aref *grv-ra-reg* n))))))))
           ;; ---- Structured control-flow walk & optional slot allocator (core:grvwalk) ----
           ,@(when (eq mode :structured)
               `(,@(unless (= r-arity 1)
                     `((defun ,walk-rfn (why)
                         (declare (type u32 why))
                         (,rfn why 0))))
                 (declaim (type u32 ,walk-mode-var ,walk-pos-var)
                          (type (simple-array (unsigned-byte 32) (,tmps-cap)) ,walk-tmps-var))
                 (defvar ,walk-mode-var ,(if (eq value-mode :ra) 1 0))
                 (defvar ,walk-pos-var 0)
                 (defvar ,walk-tmps-var (make-array ,tmps-cap :element-type 'u32 :initial-element +grv-none+))
                 ,@(when slot-alloc
                     `((define-grv-slot-alloc ,sh :mode ,walk-mode-var :pos ,walk-pos-var :refuse ,walk-rfn ,@slot-alloc)))
                 (define-grv-walk ,sh
                   :mode ,walk-mode-var :pos ,walk-pos-var :pc ,pc
                   :tmps ,walk-tmps-var :tmps-cap ,tmps-cap :max-carry ,max-carry :carry-refuse ,carry-refuse
                   :node ,node-fn :use ,eff-walk-use :def ,eff-walk-def :refuse ,walk-rfn
                   ,@(when eff-move `(:move ,eff-move))
                   ,@(when sched-pure `(:sched-pure ,sched-pure :sched-run ,sched-run
                                        :sched-in ,sched-in :sched-out ,sched-out :sched-cap ,sched-cap))
                   ,@(when gamma-sel-max `(:gamma-sel-max ,gamma-sel-max))
                   ,@(when gamma-sel-pred `(:gamma-sel-pred ,gamma-sel-pred))
                   ,@(when gamma-sel `(:gamma-sel ,gamma-sel))
                   ,@(when gamma-vars `(:gamma-vars ,gamma-vars))
                   ,@(when gamma-then `(:gamma-then ,gamma-then))
                   ,@(when gamma-else `(:gamma-else ,gamma-else))
                   ,@(when gamma-end `(:gamma-end ,gamma-end))
                   ,@(when theta-vars `(:theta-vars ,theta-vars))
                   ,@(when theta-enter `(:theta-enter ,theta-enter))
                   ,@(when theta-body `(:theta-body ,theta-body))
                   ,@(when theta-pred-save `(:theta-pred-save ,theta-pred-save))
                   ,@(when theta-save `(:theta-save ,theta-save))
                   ,@(when theta-restore `(:theta-restore ,theta-restore))
                   ,@(when theta-branch `(:theta-branch ,theta-branch))
                   ,@(when theta-exit `(:theta-exit ,theta-exit))
                   ,@(when theta-extend-hook `(:theta-extend-hook ,theta-extend-hook)))))
           ;; ---- Common IR node dispatcher ----
           (defun ,node-fn (,xv)
             (declare (type u32 ,xv))
             ,@(when (eq mode :structured)
                 `((when (/= ,wvar 0) (return-from ,node-fn nil))))
             (let ((,kv (aref *grv-kind* ,xv)))
               (declare (type u32 ,kv))
               (cond
                 ((or (= ,kv (grv-kind "state0")) (= ,kv (grv-kind "join"))
                      ,@(when (eq mode :structured) `((= ,kv (grv-kind "arg")) (= ,kv (grv-kind "out"))))
                      ,@(when (eq value-mode :ra) `((= ,kv (grv-kind "const")))))
                  nil)
                 ,@(when (eq mode :structured)
                     `(((= ,kv (grv-kind "gamma")) (,(sym sh "-GAMMA") ,xv))
                       ((= ,kv (grv-kind "theta")) (,(sym sh "-THETA") ,xv))))
                 ,@(unless wide64
                     `(((or (= (aref *grv-type* ,xv) +grv-u64+) (= (aref *grv-kind-wide* ,kv) 1))
                        ,(refuse-call wide-refuse kv))))
                 ,@(when (and (eq value-mode :ssa) (or const-u32 const-bool))
                     `(((= ,kv (grv-kind "const"))
                        (setf (aref ,id-var ,xv)
                              (if (= (aref *grv-type* ,xv) +grv-bool+)
                                  ,(hook const-bool `(grv-imm-of ,xv))
                                  ,(hook const-u32 `(grv-imm-of ,xv)))))))
                 ,@(when load
                     `(((= ,kv (grv-kind "load"))
                        ,(let ((lexpr (hook load xv (if addr `(,addr-fn ,xv) `(grv-arg-of ,xv 1)))))
                           (if (eq value-mode :ssa) `(setf (aref ,id-var ,xv) ,lexpr) lexpr)))))
                 ,@(when store
                     `(((= ,kv (grv-kind "store"))
                        ,(hook store xv
                               (if addr `(,addr-fn ,xv) `(grv-arg-of ,xv 1))
                               (if (eq value-mode :ssa) `(,val-fn (grv-arg-of ,xv 2)) `(grv-arg-of ,xv 2))))))
                 ,@(when (and (eq mode :linear) (null extra-node))
                     `(((grv-stage-kind-p ,kv)
                        ,(if stage-node (hook stage-node xv kv) (refuse-call stage-refuse kv)))))
                 ((/= (,emit-kind-fn ,xv) 0) nil)
                 ,@(when extra-node
                     `(((/= ,(hook extra-node xv kv) 0) nil)))
                 (t ,(refuse-call unknown-refuse kv))))
             nil)
           ;; ---- Common compile driver ----
           ,(if (eq value-mode :ra)
                `(defun ,compile-fn ()
                   "Lower the current core:grv graph (roots set) using core:grvalloc + structured walk -> output size, or 0."
                   ,@(when own-why
                       `((setq ,wvar 0 ,wkvar 0 ,bytes-var 0 ,@(when count-insns `(,insns-var 0)))))
                   ,(when begin (hook begin))
                   (when (/= *grv-full* 0) (return-from ,compile-fn (progn ,(refuse-call 4 0) 0)))
                   ,@(if ra-optimize
                         `((grv-p-optimize)
                           (when (/= (grv-expand-graph ,exp-var ,exp-slot 1 ,loop-division) 0) (grv-p-optimize)))
                         `((grv-expand-graph ,exp-var ,exp-slot 0 ,loop-division)))
                   (when (/= *grv-full* 0) (return-from ,compile-fn (progn ,(refuse-call 4 0) 0)))
                   (grv-uniform)
                   (grv-dead)
                   (setq *grv-ra-pm-full* 0)
                   (let ((,nv (grv-ra-alloc ,ra-scratch-regs ,eff-max-regs)))
                     (declare (type u32 ,nv))
                     (when (/= ,nv 0) (return-from ,compile-fn (progn ,(refuse-call nv 0) 0))))
                   ,(when ra-prolog (hook ra-prolog))
                   (dotimes (,xv *grv-n*) (setf (aref *grv-p-absorbed* ,xv) 0))
                   (grv-ra-pm-reset)
                   (,(sym sh "-REGION") 0 (aref *grv-rg-first* 0) *grv-n*)
                   (when (/= *grv-ra-pm-full* 0) ,(refuse-call 4 0))
                   (when (/= ,wvar 0) (return-from ,compile-fn 0))
                   (let ((,nv ,(if finish (hook finish) 1)))
                     (declare (type u32 ,nv))
                     ,@(when own-why `((when (/= ,nv 0) (setq ,bytes-var ,nv))))
                     ,nv))
                `(defun ,compile-fn ()
                   "Lower the current core:grv graph (roots set) -> output size, or 0 on refusal."
                   ,@(when own-why
                       `((setq ,wvar 0 ,wkvar 0 ,bytes-var 0 ,@(when count-insns `(,insns-var 0)))))
                   (grv-expand-graph ,exp-var ,exp-slot 0 ,loop-division)
                   (when (/= *grv-full* 0) ,(refuse-call 4 0) (return-from ,compile-fn 0))
                   (grv-dead)
                   ,(when begin (hook begin))
                   ,(ecase mode
                      (:linear
                       `(dotimes (,xv *grv-n*)
                          (when (and (= ,wvar 0) (grv-live-p ,xv))
                            (,node-fn ,xv))))
                      (:structured
                       `(,(sym sh "-REGION") 0 (aref *grv-rg-first* 0) *grv-n*)))
                   (when (/= ,wvar 0) (return-from ,compile-fn 0))
                   ,@(when overflow-p
                       `((when ,(hook overflow-p) ,(refuse-call 4 0) (return-from ,compile-fn 0))))
                   (let ((,nv ,(if finish (hook finish) 1)))
                     (declare (type u32 ,nv))
                     (when (= ,nv 0) ,(refuse-call 4 0) (return-from ,compile-fn 0))
                     ,@(when own-why `((setq ,bytes-var ,nv)))
                     ,nv))))))))
