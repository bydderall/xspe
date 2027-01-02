;;;; emitflagbranch.lisp - declarative multi-host adapter for adjacent flag-producer + branch fusion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-layer counterpart of src/rec/flagbranch.lisp (following src/rec/emitidiom.lisp).
;;;; Isolates all host ISA introspection and emission for every supported host (:x86-64 from DEFX86,
;;;; :a64 from DEFA64 + DEFREGS NZCV) so src/rec/flagbranch.lisp stays strictly guest- and host-neutral.
;;;; On hosts without flag-branch support, the neutral stubs in src/rec/emit.lisp stay in place and
;;;; FB-HOST-SUPPORTED-P returns NIL.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun fb-sym (pkg name)
    "Resolve symbol NAME in package PKG when PKG is loaded, else nil."
    (let ((p (find-package pkg)))
      (and p (find-symbol name p))))

  (defun fb-call (pkg name &rest args)
    "Invoke function NAME in package PKG with ARGS."
    (apply (or (fb-sym pkg name)
               (error "emitflagbranch: missing ~A::~A" pkg name))
           args))

  (defun fb-host-supported-p ()
    "True when the active build host supports declarative flag-producer + conditional-branch fusion."
    (case (and (fboundp 'rec-host-key) (rec-host-key))
      (:x86-64 (let ((fn (fb-sym :isa.x86 "X86-FORM-LIST")))
                 (and fn (fboundp fn) t)))
      (:a64    (let ((fn (fb-sym :isel "A64-DERIVE-CC-CONSUMERS")))
                 (and (fb-sym :isa.a64 "A64") fn (fboundp fn) t)))
      (t nil)))

  ;;; ---- x86-64 declarative discovery (from DEFX86) -------------------------------------------

  (defvar *fb-x86-host-info* nil "Cached plist of x86-64 jcc/setcc/invert mappings from DEFX86.")
  (defvar *fb-x86-prod-cache* (make-hash-table :test 'eq) "x86 form name -> (width flag-alist writes-dest-p) or :no")

  (defun fb-x86-jcc-condition (f)
    "Extract boolean flag predicate from x86-64 Jcc rel32 form F via symexec, or nil."
    (let ((ops (fb-call :isa.x86 "X86F-OPERANDS" f)))
      (when (and (= (length ops) 1)
                 (eq (third (first ops)) (fb-sym :isa.x86 "REL"))
                 (eql (fourth (first ops)) 32)
                 (fb-call :isa.x86 "X86-FORM-HOST-P" f)
                 (fb-call :isa.x86 "X86F-BODY" f)
                 (null (fb-call :isa.x86 "X86F-UNREAD" f)))
        (let* ((mode (fb-call :isa.x86 "X86-MODE" :x86))
               (pc (fb-call :isa.x86 "X86-MODE-PC" mode))
               (src (first (first ops)))
               (flags (mapcar (lambda (n) (fb-sym :isa.x86 n)) '("CF" "ZF" "SF" "OF" "PF")))
               (env (cons (cons src src) (cons (cons pc pc) (mapcar (lambda (fl) (cons fl fl)) flags)))))
          (multiple-value-bind (ws fenv) (isel::symexec (fb-call :isa.x86 "X86F-BODY" f) env)
            (declare (ignore ws))
            (let ((v (second (assoc pc fenv))))
              (when (and (consp v) (eq (car v) 'if) (= (length v) 4)
                         (equal (fourth v) pc)
                         (not (equal (third v) pc)))
                (let ((c (isel::simp (second v))))
                  (when (and c (null (core:flagcc-free-atoms c flags)))
                    c)))))))))

  (defun fb-x86-host-info ()
    "Discover all x86-64 Jcc rel32 forms, SAT-proved SETcc counterparts, and SAT-proved inversions from DEFX86."
    (or *fb-x86-host-info*
        (let* ((forms (sort (copy-list (fb-call :isa.x86 "X86-FORM-LIST"))
                            (lambda (a b)
                              (let ((na (symbol-name (fb-call :isa.x86 "X86F-NAME" a)))
                                    (nb (symbol-name (fb-call :isa.x86 "X86F-NAME" b))))
                                (if (/= (length na) (length nb))
                                    (< (length na) (length nb))
                                    (string< na nb))))))
               (flag-syms (mapcar (lambda (n) (fb-sym :isa.x86 n)) '("CF" "ZF" "SF" "OF" "PF")))
               (flag-fields (mapcar (lambda (s) (cons s 1)) flag-syms))
               (prove-fl (lambda (e1 e2)
                           (eq (car (isel::prove-same e1 e2 :fields flag-fields :reg-width 64 :isa nil)) :proved)))
               (jccs nil)
               (setccs nil)
               (jcc-setcc nil))
          (dolist (f forms)
            (let ((c (fb-x86-jcc-condition f)))
              (when (and c (not (rassoc c jccs :test #'equal)))
                (push (cons (fb-call :isa.x86 "X86F-NAME" f) c) jccs)))
            (let ((sc (fb-call :isel "X86-CC-CONDITION" f)))
              (when (and sc (= (length (fb-call :isa.x86 "X86F-OPERANDS" f)) 1)
                         (null (core:flagcc-free-atoms sc flag-syms))
                         (not (rassoc sc setccs :test #'equal)))
                (push (cons (fb-call :isa.x86 "X86F-NAME" f) sc) setccs))))
          (setq jccs (nreverse jccs) setccs (nreverse setccs))
          (let ((samples (loop for k below (ash 1 (length flag-syms))
                               collect (loop for i below (length flag-syms) collect (ldb (byte 1 i) k)))))
            (let ((sb (loop for s in setccs
                            for b = (core:flagcc-eval-pred (cdr s) flag-syms samples)
                            when b collect (list (car s) (cdr s) b))))
              (dolist (j jccs)
                (let ((jb (core:flagcc-eval-pred (cdr j) flag-syms samples)))
                  (when jb
                    (dolist (s sb)
                      (when (and (every #'= jb (third s))
                                 (funcall prove-fl `(b2i ,(cdr j)) `(b2i ,(second s))))
                        (push (cons (car j) (first s)) jcc-setcc)
                        (return))))))))
          (let ((inv (core:flagcc-derive-invert-map jccs flag-syms prove-fl)))
            (setq *fb-x86-host-info*
                  (list :jccs jccs :setcc (nreverse jcc-setcc) :invert inv :flag-syms flag-syms))))))

  (defun x86-trap-cc-jcc (plan)
    "the x86-64 host hook of a single-comparison :trap plan: Jcc rel32 on its live EFLAGS"
    (when (and (consp plan) (eq (car plan) :op) (eq (third plan) :i64)
               (consp (second plan)) (eq (car (second plan)) :cc))
      (let ((steps (op-steps (second plan))))
        (when (= (length steps) 2)
          (let* ((s0 (first steps)) (s1 (second steps))
                 (c0 (isel::x86-constraints (getf s0 :form))))
            (when (and (null (getf s0 :to)) (getf c0 :flags-out)
                       (null (getf s0 :ins)) (null (getf s0 :setup)) (null (getf s0 :from))
                       (eq (getf s1 :to) :out))
              (let* ((info (fb-x86-host-info))
                     (setcc (fb-call :isa.x86 "X86F-NAME" (getf s1 :form)))
                     (pred (car (rassoc setcc (getf info :setcc) :test #'eq)))
                     (jcc (and pred (assoc pred (getf info :jccs)) pred)))
                (when jcc
                  `(rec-trap-jcc (rec-form ,jcc))))))))))

  (when (eq (rec-host-key) :x86-64)
    (setq *rec-gen-trap-cc-fn* #'x86-trap-cc-jcc))

  (defun fb-x86-producer-info (form-name)
    "If x86-64 FORM-NAME is a 2-operand 32/64-bit integer flag-setting form (no mem/fixed/trap),
     return (values width flag-alist writes-dest-p); else nil."
    (when (symbolp form-name)
      (let ((hit (gethash form-name *fb-x86-prod-cache*)))
        (when hit
          (return-from fb-x86-producer-info (if (eq hit :no) nil (values-list hit)))))
      (let* ((f (and (fb-call :isa.x86 "X86-FORM-HOST-P" form-name)
                     (fb-call :isa.x86 "FIND-X86-FORM" form-name)))
             (ops (and f (fb-call :isa.x86 "X86F-OPERANDS" f)))
             (gpr-sym (fb-sym :isa.x86 "GPR"))
             (imm-sym (fb-sym :isa.x86 "IMM"))
             (res nil))
        (when (and f (= (length ops) 2)
                   (null (fb-call :isa.x86 "X86F-UNREAD" f))
                   (not (fb-call :isa.x86 "X86F-FLOAT" f))
                   (fb-call :isa.x86 "X86F-BODY" f))
          (let* ((o0 (first ops)) (o1 (second ops))
                 (w (fourth o0)))
            (when (and (member w '(32 64))
                       (or (and (eq (second o0) :rm) (eq (third o0) gpr-sym)
                                (or (and (eq (second o1) :reg) (eq (third o1) gpr-sym) (eql (fourth o1) w))
                                    (and (eq (second o1) :imm) (eq (third o1) imm-sym) (<= (fourth o1) 32))))
                           (and (eq (second o0) :reg) (eq (third o0) gpr-sym)
                                (eq (second o1) :rm) (eq (third o1) gpr-sym) (eql (fourth o1) w))))
              (let* ((fx (multiple-value-list (ignore-errors (fb-call :isel "X86-FIXED-P" f))))
                     (c (and (null (second fx)) (null (first fx))
                             (ignore-errors (fb-call :isel "X86-CONSTRAINTS" f))))
                     (fout (getf c :flags-out))
                     (fin (getf c :flags-in)))
                (when (and c (null fin)
                           (every (lambda (fn) (member fn fout :test #'string=)) '("CF" "ZF" "SF" "OF")))
                  (let* ((raw-fl (ignore-errors (fb-call :isel "X86-FLAG-VALUES" f)))
                         (n0 (first o0)) (n1 (first o1))
                         (imm-p (eq (second o1) :imm))
                         (sext-p (and imm-p (member :sext (nthcdr 5 o1))))
                         (iw (fourth o1))
                         (pa '%pa) (pb '%pb)
                         (sub-alist (if imm-p
                                        (append (when sext-p (list (cons `(sext ,iw ,n1) `(wrap ,w ,pb))
                                                                   (cons `(wrap ,w (sext ,iw ,n1)) `(wrap ,w ,pb))))
                                                (list (cons n0 `(wrap ,w ,pa))
                                                      (cons n1 `(wrap ,w ,pb))))
                                        (list (cons n0 `(wrap ,w ,pa))
                                              (cons n1 `(wrap ,w ,pb)))))
                         (fl (and raw-fl
                                  (loop for (k . v) in raw-fl
                                        for sv = (isel::simp (sublis sub-alist v :test #'equal))
                                        collect (cons k sv))))
                         (writes-dest (and (member (fifth o0) '(:w :rw)) t)))
                    (when (and fl (every (lambda (kv) (null (core:flagcc-free-atoms (cdr kv) (list pa pb)))) fl))
                      (setq res (list w fl writes-dest)))))))))
        (setf (gethash form-name *fb-x86-prod-cache*) (or res :no))
        (when res (values-list res)))))

  (defun fb-x86-find-nondestructive-peer (host-op)
    "Declaratively find a non-destructive DEFX86 peer of HOST-OP (same width, operand kinds, and exact
     EFLAGS formulas, but writes-dest = nil — e.g. sub->cmp, and->test) for rd-less flag producers."
    (multiple-value-bind (w fl wd) (fb-x86-producer-info host-op)
      (when (and w wd)
        (let* ((f0 (fb-call :isa.x86 "FIND-X86-FORM" host-op))
               (ops0 (and f0 (fb-call :isa.x86 "X86F-OPERANDS" f0)))
               (sig0 (and ops0 (list (second (first ops0)) (fourth (first ops0))
                                     (second (second ops0)) (fourth (second ops0))
                                     (and (member :sext (nthcdr 5 (second ops0))) t)))))
          (when sig0
            (dolist (f (fb-call :isa.x86 "X86-FORM-LIST"))
              (let ((ops1 (fb-call :isa.x86 "X86F-OPERANDS" f)))
                (when (and (= (length ops1) 2) (eq (fifth (first ops1)) :r))
                  (let ((sig1 (list (second (first ops1)) (fourth (first ops1))
                                    (second (second ops1)) (fourth (second ops1))
                                    (and (member :sext (nthcdr 5 (second ops1))) t))))
                    (when (equal sig1 sig0)
                      (let ((nm (fb-call :isa.x86 "X86F-NAME" f)))
                        (multiple-value-bind (w1 fl1 wd1) (fb-x86-producer-info nm)
                          (when (and (eql w1 w) (not wd1) (equal fl1 fl))
                            (return-from fb-x86-find-nondestructive-peer nm))))))))))))))

  ;;; ---- AArch64 declarative discovery (from DEFA64 + DEFREGS NZCV) ---------------------------

  (defvar *fb-a64-host-info* nil "Cached plist of A64 B.cond/CSINC/invert mappings from DEFA64.")
  (defvar *fb-a64-prod-cache* (make-hash-table :test 'equal) "A64 host-op -> (width flag-alist writes-dest-p) or :no")
  (defvar *fb-a64-twin-cache* (make-hash-table :test 'equal) "A64 tile-op string -> flag-setting twin insn-name or :no")

  (defun fb-a64-nzcv-bits ()
    "Return ((flag-sym . bit-pos) ...) for A64 NZCV fields from DEFREGS."
    (let* ((isa (fb-sym :isa.a64 "A64"))
           (nzcv (fb-sym :isa.a64 "NZCV")))
      (loop for nm in '("N" "Z" "C" "V")
            for sym = (fb-sym :isa.a64 nm)
            collect (multiple-value-bind (fw pos) (core:field-position isa (list :flag nzcv sym))
                      (unless (and (eql fw 1) (integerp pos))
                        (error "emitflagbranch: missing 1-bit NZCV.~A in DEFREGS" nm))
                      (cons sym pos)))))

  (defun fb-a64-host-info ()
    "Discover A64 B.cond/CSINC predicates and SAT-proved inversions from DEFA64 + DEFREGS NZCV."
    (or *fb-a64-host-info*
        (let* ((isa (fb-sym :isa.a64 "A64"))
               (bits (fb-a64-nzcv-bits))
               (flag-syms (mapcar #'car bits))
               (flag-fields (mapcar (lambda (s) (cons s 1)) flag-syms))
               (prove-fl (lambda (e1 e2)
                           (eq (car (isel::prove-same e1 e2 :fields flag-fields :reg-width 64 :isa nil)) :proved)))
               (nzcv-pack (isel::simp `(logior ,@(loop for (s . pos) in bits
                                                       collect (if (= pos 0) s `(ash ,s ,pos))))))
               (nzcv-sym (fb-sym :isel "NZCV")))
          (multiple-value-bind (cset-name csel-name cond-preds)
              (fb-call :isel "A64-DERIVE-CC-CONSUMERS" isa)
            (declare (ignore csel-name))
            (when (and cset-name cond-preds (core:find-insn isa (fb-sym :isa.a64 "B-COND")))
              (let* ((jccs (loop for (code . pred) in cond-preds
                                 for p = (isel::simp (subst nzcv-pack nzcv-sym pred))
                                 when (null (core:flagcc-free-atoms p flag-syms))
                                   collect (cons code p)))
                     (setcc (mapcar (lambda (j) (cons (car j) (car j))) jccs))
                     (inv (core:flagcc-derive-invert-map jccs flag-syms prove-fl)))
                (setq *fb-a64-host-info*
                      (list :jccs jccs :setcc setcc :invert inv
                            :flag-syms flag-syms :cset-insn cset-name))))))))

  (defun fb-a64-producer-info (host-op)
    "If A64 HOST-OP (DEFA64 insn-sym for writes-dest=t, or (:a64-cmp insn-sym) for writes-dest=nil)
     is a 2-operand 32/64-bit integer NZCV-setting instruction (reg-reg or imm12),
     return (values width flag-alist writes-dest-p); else nil."
    (let ((hit (gethash host-op *fb-a64-prod-cache*)))
      (when hit
        (return-from fb-a64-producer-info (if (eq hit :no) nil (values-list hit)))))
    (let* ((writes-dest (not (and (consp host-op) (eq (car host-op) :a64-cmp))))
           (iname (if writes-dest host-op (second host-op)))
           (isa (fb-sym :isa.a64 "A64"))
           (i (and (symbolp iname) (core:find-insn isa iname)))
           (res nil))
      (when (and i (core:insn-body i))
        (let* ((fnames (mapcar #'first (core:insn-fields i)))
               (rd (fb-sym :isa.a64 "RD")) (rn (fb-sym :isa.a64 "RN")) (rm (fb-sym :isa.a64 "RM"))
               (shift (fb-sym :isa.a64 "SHIFT")) (imm6 (fb-sym :isa.a64 "IMM6"))
               (sh (fb-sym :isa.a64 "SH")) (imm12 (fb-sym :isa.a64 "IMM12"))
               (nzcv (fb-sym :isa.a64 "NZCV"))
               (imm-fields (remove-if (lambda (f) (member f (list rd rn rm))) fnames))
               (reg-p (and (member rd fnames) (member rn fnames) (member rm fnames)
                           (fb-call :isel "A64-HAS-FIELDS-P" imm-fields (list shift imm6))))
               (imm-p (and (member rd fnames) (member rn fnames)
                           (fb-call :isel "A64-HAS-FIELDS-P" imm-fields (list sh imm12)))))
          (when (or reg-p imm-p)
            (let* ((fixed (if imm-p
                              (list (cons rd 31) (cons sh 0))
                              (list (cons rd 31) (cons shift 0) (cons imm6 0))))
                   (base (remove-if (lambda (a) (assoc (car a) fixed)) (isel::guest-assumptions i)))
                   (nzcv-raw (fb-call :isel "A64-EXTRACT-NZCV-WRITE"
                                      (isel::latest-writes (isel::guest-writes i (append fixed base))))))
              (when nzcv-raw
                (let* ((sub0 (append (if imm-p
                                         (list (cons (list :reg rn) '%pa)
                                               (cons (list 'wrap 12 imm12) '%pb)
                                               (cons (list 'zext 12 imm12) '%pb)
                                               (cons imm12 '%pb))
                                         (list (cons (list :reg rn) '%pa)
                                               (cons (list :reg rm) '%pb)))
                                     (list (cons (list :rf nzcv) 'old-nzcv))))
                       (nzcv-old (fb-call :isel "A64-FOLD"
                                          (isel::let-inline (sublis (append sub0 fixed) nzcv-raw :test #'equal)))))
                  (when (null (core:flagcc-free-atoms nzcv-old '(%pa %pb old-nzcv)))
                    (let ((fn-old (ignore-errors (eval `(function (lambda (%pa %pb old-nzcv) (wrap 4 ,nzcv-old)))))))
                      (when (and fn-old
                                 (= (funcall fn-old 0 0 0) (funcall fn-old 0 0 15))
                                 (= (funcall fn-old 7 3 0) (funcall fn-old 7 3 15)))
                        (let* ((nzcv-0 (isel::simp (subst 0 'old-nzcv nzcv-old)))
                               (fn0 (ignore-errors (eval `(function (lambda (%pa %pb) (wrap 4 ,nzcv-0))))))
                               (w (and fn0
                                       (if (or (/= (funcall fn0 (ash 1 32) 0) (funcall fn0 0 0))
                                               (/= (funcall fn0 (ash 1 32) (ash 1 32)) (funcall fn0 0 0)))
                                           64 32)))
                               (nzcv-w (and w (isel::simp (sublis (list (cons '%pa `(wrap ,w %pa))
                                                                        (cons '%pb `(wrap ,w %pb)))
                                                                  nzcv-0 :test #'eq))))
                               (fl (and nzcv-w
                                        (loop for (fs . pos) in (fb-a64-nzcv-bits)
                                              collect (cons fs (isel::simp `(bit-at ,nzcv-w ,pos)))))))
                          (when (and fl (every (lambda (kv) (null (core:flagcc-free-atoms (cdr kv) '(%pa %pb)))) fl))
                            (setq res (list w fl writes-dest)))))))))))))
      (setf (gethash host-op *fb-a64-prod-cache*) (or res :no))
      (when res (values-list res))))

  (defun fb-a64-find-flag-twin (tile-op)
    "Declaratively find a DEFA64 flag-setting twin (e.g. sub->subs, add->adds, and->ands) for A64
     2-operand GPR tile TILE-OP by SAT-proving identical GPR result semantics."
    (when (stringp tile-op)
      (let ((hit (gethash tile-op *fb-a64-twin-cache*)))
        (when hit
          (return-from fb-a64-find-flag-twin (if (eq hit :no) nil hit))))
      (let* ((tile (safe-tile-of tile-op))
             (params (and tile (getf tile :params)))
             (okinds (and tile (getf tile :okinds)))
             (body0 (and tile (getf tile :body)))
             (isa (fb-sym :isa.a64 "A64"))
             (rd (fb-sym :isa.a64 "RD")) (rn (fb-sym :isa.a64 "RN")) (rm (fb-sym :isa.a64 "RM"))
             (shift (fb-sym :isa.a64 "SHIFT")) (imm6 (fb-sym :isa.a64 "IMM6"))
             (sh (fb-sym :isa.a64 "SH")) (imm12 (fb-sym :isa.a64 "IMM12"))
             (found nil))
        (when (and tile (= (length params) 2) (= (length okinds) 2)
                   (not (getf tile :mem)) (not (getf tile :traps))
                   (eq (first okinds) :i64)
                   (or (eq (second okinds) :i64)
                       (equal (second okinds) '(:imm 12 :zext))))
          (let* ((want-imm (consp (second okinds)))
                 (b0 (isel::simp (sublis (list (cons (first params) '%pa)
                                               (cons (second params) '%pb))
                                         body0 :test #'eq)))
                 (samples (if want-imm
                              (mapcar (lambda (ab) (list (first ab) (logand (second ab) #xFFF)))
                                      (core:flagcc-int-samples 64 :nrand 16))
                              (core:flagcc-int-samples 64 :nrand 16)))
                 (fn0 (ignore-errors (eval `(function (lambda (%pa %pb) (wrap 64 ,b0)))))))
            (when (and fn0 (null (core:flagcc-free-atoms b0 '(%pa %pb))))
              (let ((vals0 (ignore-errors (mapcar (lambda (ab) (apply fn0 ab)) samples))))
                (when vals0
                  (dolist (i (core:isa-insn-list isa))
                    (let* ((nm (core:insn-name i))
                           (fnames (mapcar #'first (core:insn-fields i)))
                           (has-imm (and (member sh fnames) (member imm12 fnames))))
                      (when (and (eq (not (null has-imm)) (not (null want-imm)))
                                 (fb-a64-producer-info nm))
                        (let* ((fixed (if want-imm
                                          (list (cons sh 0))
                                          (list (cons shift 0) (cons imm6 0))))
                               (base (remove-if (lambda (a) (assoc (car a) fixed)) (isel::guest-assumptions i)))
                               (ws (isel::latest-writes (isel::guest-writes i (append fixed base))))
                               (gw (find (list :reg rd) ws :key #'car :test #'equal)))
                          (when gw
                            (let* ((sub (if want-imm
                                            (list (cons (list :reg rn) '%pa) (cons imm12 '%pb))
                                            (list (cons (list :reg rn) '%pa) (cons (list :reg rm) '%pb))))
                                   (b1 (isel::simp (fb-call :isel "A64-FOLD"
                                                            (isel::let-inline (sublis (append sub fixed) (cdr gw) :test #'equal)))))
                                   (fn1 (and (null (core:flagcc-free-atoms b1 '(%pa %pb)))
                                             (ignore-errors (eval `(function (lambda (%pa %pb) (wrap 64 ,b1)))))))
                                   (vals1 (and fn1 (ignore-errors (mapcar (lambda (ab) (apply fn1 ab)) samples)))))
                              (when (and vals1 (every #'= vals0 vals1)
                                         (eq (car (isel::prove-same `(wrap 64 ,b0) `(wrap 64 ,b1)
                                                                    :fields (list (cons '%pa 64) (cons '%pb (if want-imm 12 64)))
                                                                    :reg-width 64 :isa nil))
                                             :proved))
                                (setq found nm)
                                (return)))))))))))))
        (setf (gethash tile-op *fb-a64-twin-cache*) (or found :no))
        found)))

  (defun fb-a64-find-nondestructive-peer (host-op)
    "A64 non-destructive peer of flag-setting instruction HOST-OP writes RD = XZR."
    (when (and (symbolp host-op) (fb-a64-producer-info host-op))
      (let ((peer (list :a64-cmp host-op)))
        (when (fb-a64-producer-info peer) peer))))

  ;;; ---- Host-neutral dispatch API consumed by src/rec/flagbranch.lisp ------------------------

  (defun fb-host-info ()
    "Return declarative host condition-jump/setcc/invert table plist for the active build host."
    (case (rec-host-key)
      (:x86-64 (fb-x86-host-info))
      (:a64    (fb-a64-host-info))
      (t nil)))

  (defun fb-host-producer-info (host-op)
    "Return (values width flag-alist writes-dest-p) for HOST-OP on the active build host, or nil."
    (case (rec-host-key)
      (:x86-64 (fb-x86-producer-info host-op))
      (:a64    (fb-a64-producer-info host-op))
      (t nil)))

  (defun fb-host-find-nondestructive-peer (host-op)
    "Return non-destructive peer of HOST-OP (same flags, no GPR dest write) on the active host, or nil."
    (case (rec-host-key)
      (:x86-64 (fb-x86-find-nondestructive-peer host-op))
      (:a64    (fb-a64-find-nondestructive-peer host-op))
      (t nil)))

  (defun fb-host-plan-producer-op (plan-op okinds from-gpr)
    "Extract (values host-op op-okinds) from an isel plan node's PLAN-OP and OKINDS, or nil."
    (case (rec-host-key)
      (:x86-64
       (if from-gpr
           (when (and (symbolp plan-op) (fb-x86-producer-info plan-op))
             (values plan-op okinds))
           (cond
             ((and (consp plan-op) (member (car plan-op) '(:cc :cfout1 :ofout1))
                   (fb-x86-producer-info (second plan-op)))
              (values (second plan-op) (list (first okinds) (second okinds))))
             ((and (symbolp plan-op) (fb-x86-producer-info plan-op))
              (values plan-op okinds)))))
      (:a64
       (if from-gpr
           (let ((twin (and (stringp plan-op) (fb-a64-find-flag-twin plan-op))))
             (when twin (values twin okinds)))
           (when (and (consp plan-op) (eq (car plan-op) :cc))
             (let* ((tile (ignore-errors (tile-of plan-op)))
                    (insn (and tile (getf tile :insn)))
                    (cand (and insn (list :a64-cmp insn))))
               (when (and cand (fb-a64-producer-info cand))
                 (values cand (list (first okinds) (second okinds))))))))))

  (defun fb-host-imm-operand-value (okind val)
    "Resolve immediate operand VAL under host operand kind OKIND for symbolic plan evaluation."
    (case (rec-host-key)
      (:x86-64 (fb-call :isel "X86-MODE-OPERAND-VALUE" 64 okind val))
      (t val)))

  (defun fb-host-cc-code (host-info target)
    "Encode host branch condition TARGET as a runtime u32 table entry for REC-EMIT-HOST-JCC."
    (declare (ignore host-info))
    (case (rec-host-key)
      (:x86-64 (fb-call :isa.x86 "X86F-INDEX" (fb-call :isa.x86 "FIND-X86-FORM" target)))
      (:a64    target)))

  (defun fb-host-setcc-code (host-info target)
    "Encode host SETcc for condition TARGET as a runtime u32 table entry for REC-EMIT-HOST-SETCC."
    (let ((sc (cdr (assoc target (getf host-info :setcc) :test #'eql))))
      (when sc
        (case (rec-host-key)
          (:x86-64 (fb-call :isa.x86 "X86F-INDEX" (fb-call :isa.x86 "FIND-X86-FORM" sc)))
          (:a64    sc)))))

  (defun fb-host-pack4-code-form (host-info target)
    "Compile-time u32 expression encoding TARGET as a nonzero argument to REC-EMIT-FUSED-PACK4 (0 omitted)."
    (let ((sc (cdr (assoc target (getf host-info :setcc) :test #'eql))))
      (when sc
        (case (rec-host-key)
          (:x86-64 `(x86-form-index ,sc))
          (:a64    (1+ sc))))))

  (defun fb-host-emit-producer-call (host-op okinds writes-dest dst-want ra rb dst)
    "Return runtime Lisp form emitting HOST-OP on operands RA/RB (producing DST when WRITES-DEST) and freeing temps."
    (let ((imm-b-p (and (consp (second okinds)) (eq (car (second okinds)) :imm))))
      (case (rec-host-key)
        (:x86-64
         (let* ((form (fb-call :isa.x86 "FIND-X86-FORM" host-op))
                (fops (fb-call :isa.x86 "X86F-OPERANDS" form))
                (o0-is-reg (eq (second (first fops)) :reg)))
           (flet ((x86-call (a-arg b-arg)
                    (cond (imm-b-p `(rec-x86 (rec-form-exact ,host-op) 0 ,a-arg 0 (wrap 64 ,b-arg)))
                          (o0-is-reg `(rec-x86 (rec-form-exact ,host-op) ,a-arg ,b-arg 0 0))
                          (t `(rec-x86 (rec-form-exact ,host-op) ,b-arg ,a-arg 0 0)))))
             (if writes-dest
                 (if imm-b-p
                     `(progn
                        (setq ,dst (rec-dest ,dst-want ,ra 255 255))
                        ,(x86-call dst rb)
                        (rec-temp-free ,ra ,dst))
                     `(progn
                        (setq ,dst (rec-dest ,dst-want ,ra ,rb 255))
                        ,(x86-call dst rb)
                        (rec-temp-free ,ra ,dst)
                        (rec-temp-free ,rb ,dst)))
                 (if imm-b-p
                     `(progn
                        ,(x86-call ra rb)
                        (rec-temp-free ,ra 255))
                     `(progn
                        ,(x86-call ra rb)
                        (rec-temp-free ,ra 255)
                        (rec-temp-free ,rb 255)))))))
        (:a64
         (let* ((insn (if (consp host-op) (second host-op) host-op))
                (rd-expr (if writes-dest dst '+a64-zr+))
                (word (if imm-b-p
                          `(a64w ,insn :rd ,rd-expr :rn ,ra :sh 0 :imm12 (ldb (byte 12 0) ,rb))
                          `(a64w ,insn :rd ,rd-expr :rn ,ra :rm ,rb :shift 0 :imm6 0))))
           (if writes-dest
               `(progn
                  (setq ,dst (rec-dest ,dst-want 255 255 255))
                  (rec-a64 ,word)
                  (rec-temp-free ,ra ,dst)
                  ,@(unless imm-b-p `((rec-temp-free ,rb ,dst))))
               `(progn
                  (rec-a64 ,word)
                  (rec-temp-free ,ra 255)
                  ,@(unless imm-b-p `((rec-temp-free ,rb 255)))))))))))

;;; ---- Host runtime hooks (overriding neutral stubs in emit.lisp for active supported hosts) ---

(defmacro define-rec-fb-host-ops ()
  (when (fb-host-supported-p)
    (case (rec-host-key)
      (:x86-64
       `(progn
          (defun rec-emit-host-jcc (form-idx)
            "emit x86-64 conditional jump Jcc rel32 (FORM-IDX) reading live EFLAGS -> patch pos"
            (declare (type u32 form-idx))
            (rec-x86 form-idx 0 0 0 0)
            *rec-pos*)

          (defun rec-emit-host-setcc (form-idx r)
            "emit x86-64 SETcc r8 + MOVZX r32, r8 without modifying EFLAGS"
            (declare (type u32 form-idx) (type u8 r))
            (rec-x86 form-idx 0 r 0 0)
            (rec-x86 (rec-form movzx.r32.r/m8) r r 0 0)
            nil)

          (defun rec-emit-host-cond-branch (r invert)
            "emit x86-64 TEST r32, r32 + JNZ/JZ rel32 -> patch pos"
            (declare (type u8 r invert))
            (rec-x86 (rec-form test.r/m32.r32) r r 0 0)
            (rec-x86 (if (= invert 0) (rec-form jne.rel32) (rec-form je.rel32)) 0 0 0 0)
            *rec-pos*)

          (defun rec-emit-fused-pack4 (off width f0 f1 f2 f3 cmask)
            "pack up to 4 EFLAGS bits (SETcc form indices F0..F3, 0 omitted) plus constant mask CMASK into
             [context + OFF] (WIDTH bits) using SETcc + MOVZX + LEA + MOV without clobbering EFLAGS"
            (declare (type u32 off f0 f1 f2 f3) (type u8 width cmask))
            (let ((lo +no-reg+) (hi +no-reg+) (cm cmask) (store (rec-slot-bytes width)))
              (declare (type u8 lo hi cm store))
              (when (rec-track-p off) (setq *rec-field-commits* (+ *rec-field-commits* 1)))
              (cond
                ((and (/= f0 0) (/= f1 0))
                 (let ((r0 (rec-temp)) (r1 (rec-temp)))
                   (declare (type u8 r0 r1))
                   (rec-emit-host-setcc f0 r0)
                   (rec-emit-host-setcc f1 r1)
                   (rec-emit-m (rec-form lea.r32.m) r0 r0 r1 2 cm 0 0)
                   (rec-temp-free r1 r0)
                   (setq lo r0 cm 0)))
                ((/= f0 0)
                 (let ((r0 (rec-temp)))
                   (declare (type u8 r0))
                   (rec-emit-host-setcc f0 r0)
                   (when (/= cm 0)
                     (rec-emit-m (rec-form lea.r32.m) r0 r0 (rec-no-index) 1 cm 0 0)
                     (setq cm 0))
                   (setq lo r0)))
                ((/= f1 0)
                 (let ((r1 (rec-temp)))
                   (declare (type u8 r1))
                   (rec-emit-host-setcc f1 r1)
                   (rec-emit-m (rec-form lea.r32.m) r1 r1 r1 1 cm 0 0)
                   (setq lo r1 cm 0))))
              (cond
                ((and (/= f2 0) (/= f3 0))
                 (let ((r2 (rec-temp)) (r3 (rec-temp)))
                   (declare (type u8 r2 r3))
                   (rec-emit-host-setcc f2 r2)
                   (rec-emit-host-setcc f3 r3)
                   (rec-emit-m (rec-form lea.r32.m) r2 r2 r3 2 0 0 0)
                   (rec-temp-free r3 r2)
                   (setq hi r2)))
                ((/= f2 0)
                 (let ((r2 (rec-temp)))
                   (declare (type u8 r2))
                   (rec-emit-host-setcc f2 r2)
                   (setq hi r2)))
                ((/= f3 0)
                 (let ((r3 (rec-temp)))
                   (declare (type u8 r3))
                   (rec-emit-host-setcc f3 r3)
                   (rec-emit-m (rec-form lea.r32.m) r3 r3 r3 1 0 0 0)
                   (setq hi r3))))
              (cond
                ((and (/= lo +no-reg+) (/= hi +no-reg+))
                 (rec-emit-m (rec-form lea.r32.m) lo lo hi 4 0 0 0)
                 (rec-temp-free hi lo)
                 (rec-ctx-access store 0 lo off)
                 (rec-temp-free lo 255))
                ((/= lo +no-reg+)
                 (rec-ctx-access store 0 lo off)
                 (rec-temp-free lo 255))
                ((/= hi +no-reg+)
                 (rec-emit-m (rec-form lea.r32.m) hi hi hi 1 0 0 0)
                 (rec-emit-m (rec-form lea.r32.m) hi hi hi 1 cm 0 0)
                 (rec-ctx-access store 0 hi off)
                 (rec-temp-free hi 255))
                (t
                 (rec-store-state-imm off width cm))))
            nil)))
      (:a64
       (let* ((info (fb-a64-host-info))
              (cset-insn (or (getf info :cset-insn) 'csinc-64)))
         `(progn
            (defun rec-emit-host-jcc (cond-code)
              "emit A64 B.cond (COND-CODE 0..13) reading live NZCV -> patch pos"
              (declare (type u32 cond-code))
              (rec-a64-bcond (ldb (byte 4 0) cond-code)))

            (defun rec-emit-host-setcc (cond-code r)
              "emit A64 CSET (CSINC Xr, XZR, XZR, inv(COND-CODE)) without modifying NZCV"
              (declare (type u32 cond-code) (type u8 r))
              (rec-a64 (a64w ,cset-insn :rd r :rn +a64-zr+ :rm +a64-zr+
                             :cond (logxor (ldb (byte 4 0) cond-code) 1)))
              nil)

            (defun rec-emit-host-cond-branch (r invert)
              "emit A64 CBNZ/CBZ Wr, rel19 -> patch pos"
              (declare (type u8 r invert))
              (rec-a64 (if (= invert 0)
                           (a64w cbnz-32 :rt r :imm19 0)
                           (a64w cbz-32 :rt r :imm19 0)))
              *rec-pos*)

            (defun rec-emit-fused-pack4 (off width f0 f1 f2 f3 cmask)
              "pack up to 4 NZCV bits (F0..F3 encoded as 1+cond, 0 omitted) plus constant mask CMASK into
               [context + OFF] (WIDTH bits) using NZCV-preserving CSINC + ORR + STR"
              (declare (type u32 off f0 f1 f2 f3) (type u8 width cmask))
              (when (rec-track-p off) (setq *rec-field-commits* (+ *rec-field-commits* 1)))
              (if (and (= f0 0) (= f1 0) (= f2 0) (= f3 0))
                  (rec-store-state-imm off width cmask)
                  (let ((acc (rec-temp)) (tmp (rec-temp)) (has 0) (store (rec-slot-bytes width)))
                    (declare (type u8 acc tmp has store))
                    (when (/= cmask 0)
                      (rec-a64 (a64w movz-32 :rd acc :hw 0 :imm16 cmask))
                      (setq has 1))
                    (when (/= f0 0)
                      (if (= has 0)
                          (progn
                            (rec-emit-host-setcc (wrap 32 (- f0 1)) acc)
                            (setq has 1))
                          (progn
                            (rec-emit-host-setcc (wrap 32 (- f0 1)) tmp)
                            (rec-a64 (a64w orr-log-shift-32 :rd acc :rn acc :rm tmp :shift 0 :imm6 0)))))
                    (when (/= f1 0)
                      (rec-emit-host-setcc (wrap 32 (- f1 1)) tmp)
                      (if (= has 0)
                          (progn
                            (rec-a64 (a64w orr-log-shift-32 :rd acc :rn +a64-zr+ :rm tmp :shift 0 :imm6 1))
                            (setq has 1))
                          (rec-a64 (a64w orr-log-shift-32 :rd acc :rn acc :rm tmp :shift 0 :imm6 1))))
                    (when (/= f2 0)
                      (rec-emit-host-setcc (wrap 32 (- f2 1)) tmp)
                      (if (= has 0)
                          (progn
                            (rec-a64 (a64w orr-log-shift-32 :rd acc :rn +a64-zr+ :rm tmp :shift 0 :imm6 2))
                            (setq has 1))
                          (rec-a64 (a64w orr-log-shift-32 :rd acc :rn acc :rm tmp :shift 0 :imm6 2))))
                    (when (/= f3 0)
                      (rec-emit-host-setcc (wrap 32 (- f3 1)) tmp)
                      (if (= has 0)
                          (progn
                            (rec-a64 (a64w orr-log-shift-32 :rd acc :rn +a64-zr+ :rm tmp :shift 0 :imm6 3))
                            (setq has 1))
                          (rec-a64 (a64w orr-log-shift-32 :rd acc :rn acc :rm tmp :shift 0 :imm6 3))))
                    (rec-temp-free tmp acc)
                    (rec-ctx-access store 0 acc off)
                    (rec-temp-free acc 255)))
              nil)))))))

(define-rec-fb-host-ops)
