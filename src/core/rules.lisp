;;;; rules.lisp - identities of the normalized vocabulary: a table of proved rewrites that the selectors share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defidentity NAME VARS PATTERN REPLACEMENT [:when (PREDICATE VAR ...)] [:simp T] [:cover T]): PATTERN,
;;;; over the variables VARS, equals REPLACEMENT with each variable's value put in, for every value of them
;;;; where (PREDICATE value ...) holds (each with no WHEN). Each one is proved (prove-same, for every value of
;;;; 64-bit variables and for both truth values of a test: tests/isel/corerules.lisp). Nothing here names an
;;;; ISA or a host. Two readers:
;;;;
;;;;   :simp t    a normal form: the selectors' simplifier (isel's SIMP) puts each match in the replacement's
;;;;              form (IDENTITY-REWRITE), so a rule must take a form one way only, to one no rule takes back;
;;;;   :cover t   one more form a cover may try (isel's *REWRITES*, IDENTITY-COVER-REWRITES), the
;;;;              expression kept as it was too; such a rule has no WHEN.
;;;;
;;;; The normal forms push a NOT down to the tests (De Morgan, a comparison's flip under it): a guard the
;;;; front writes as "raise unless (and A B C)" (isel's address maps, frontmem.lisp) is then an OR of
;;;; flipped comparisons, as a host's compares and flags cover it, where a NOT of a choice has no form. A
;;;; range of a 64-bit value between two constants is one unsigned compare of the value less the low bound.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *identities* nil
    "((name vars pattern replacement when simp cover widths) ...), in the order DEFIDENTITY gave them")

  (defvar *simp-identities-by-head* (make-hash-table :test 'eq)
    "pattern head symbol -> :simp identities whose pattern starts with that head, in DEFIDENTITY order")

  (defun register-identity (entry)
    ;; in the vocabulary that the forms it is matched against are in; what defines a word of the other one stays as it is
    (let* ((plain (desugar-1-step entry)) (entry (if (equal (third plain) (fourth plain)) entry plain)) (name (first entry)))
      (setq *identities* (append (remove name *identities* :key #'first) (list entry)))
      (clrhash *simp-identities-by-head*)
      (dolist (r *identities*)
        (when (and (sixth r) (consp (third r)))
          (push r (gethash (car (third r)) *simp-identities-by-head*))))
      (maphash (lambda (k v) (setf (gethash k *simp-identities-by-head*) (nreverse v)))
               *simp-identities-by-head*)
      name))

  (defmacro defidentity (name vars pattern replacement &key when simp cover widths)
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (register-identity (list ',name ',vars ',pattern ',replacement ',when ,simp ,cover ',widths))))

  (defun identity-match (pattern x vars b)
    "the bindings B extended so that PATTERN (over VARS) is X, else :fail; a variable met twice binds one value"
    (cond ((eq b :fail) :fail)
          ((member pattern vars)
           (let ((e (assoc pattern b)))
             (cond ((null e) (acons pattern x b))
                   ((equal (cdr e) x) b)
                   (t :fail))))
          ((atom pattern) (if (eql pattern x) b :fail))
          ((atom x) :fail)
          ((/= (length pattern) (length x)) :fail)
          (t (loop for p in pattern for y in x
                   do (setq b (identity-match p y vars b))
                   until (eq b :fail)
                   finally (return b)))))

  (defun identity-apply (rule x)
    "RULE's replacement of X, or nil when its pattern or its WHEN does not hold"
    (destructuring-bind (name vars pattern replacement when &rest more) rule
      (declare (ignore name more))
      (let ((b (if (and (consp x) (listp (cdr (last x)))) (identity-match pattern x vars nil) :fail)))
        (and (not (eq b :fail))
             (or (null when) (apply (car when) (mapcar (lambda (v) (cdr (assoc v b))) (cdr when))))
             (sublis b replacement)))))

  (defvar *identity-rewrite-hooks* nil
    "((name heads fn) ...) of solver rewrite hooks registered by later core modules (dioph, lperm)")

  (defvar *identity-rewrite-hooks-by-head* (make-hash-table :test 'eq)
    "head-symbol -> list of hook fns for O(1) dispatch inside IDENTITY-REWRITE")

  (defvar *dioph-rewrite-fn* nil
    "late-bound solver callback populated by src/core/dioph.lisp for DIOPH-TRY-REWRITE")

  (defvar *lperm-fuse-fn* nil
    "late-bound solver callback populated by src/core/lperm.lisp for LPERM-TRY-FUSE")

  (defvar *non2c-rewrite-fn* nil
    "late-bound solver callback populated by src/core/non2c.lisp for NON2C-TRY-REWRITE")

  (defvar *affine-rewrite-fn* nil
    "late-bound solver callback populated by src/core/affine.lisp for AFFINE-TRY-REWRITE")

  (defvar *gf-rewrite-fn* nil
    "late-bound solver callback populated by src/core/gf.lisp for GF-TRY-REWRITE")

  (defun register-identity-rewrite-hook (name heads fn)
    "register (or replace) rewrite hook NAME dispatched only when (car x) is in HEADS.
     Hooks must be O(1)/bounded-cost, domain-exact, and strictly simplifying."
    (setq *identity-rewrite-hooks*
          (append (remove name *identity-rewrite-hooks* :key #'first)
                  (list (list name heads fn))))
    (clrhash *identity-rewrite-hooks-by-head*)
    (dolist (entry *identity-rewrite-hooks*)
      (destructuring-bind (hname hheads hfn) entry
        (declare (ignore hname))
        (dolist (hd hheads)
          (setf (gethash hd *identity-rewrite-hooks-by-head*)
                (append (gethash hd *identity-rewrite-hooks-by-head*) (list hfn))))))
    name)

  (defvar *desugar-memo* nil "optional EQ hash table caching DESUGAR-1-STEP over shared DAGs")

  (defun desugar-1-head (op args)
    "O(1) single-node desugaring of 1-arg sugar (1+/1-/evenp/oddp/zerop/plusp/minusp) when ARGS are already normalized."
    (if (and (consp args) (null (cdr args)))
        (case op
          (1+ (list '+ (car args) 1))
          (1- (list '- (car args) 1))
          (evenp (list '= (list 'logand (car args) 1) 0))
          (oddp (list '/= (list 'logand (car args) 1) 0))
          (zerop (list '= (car args) 0))
          (plusp (list '> (car args) 0))
          (minusp (list '< (car args) 0))
          (t (cons op args)))
        (cons op args)))

  (defun desugar-1-step (form)
    "Rewrite 1-arg syntactic sugar (1+ x) -> (+ x 1), (1- x) -> (- x 1),
     (evenp x) -> (= (logand x 1) 0), (oddp x) -> (/= (logand x 1) 0), and ZEROP, PLUSP, MINUSP
     -> a comparison with 0, recursively (skipping QUOTE). Structurally shares unchanged subtrees and memoizes shared DAG nodes."
    (when (atom form) (return-from desugar-1-step form))
    (when (and *desugar-memo* (>= (hash-table-count *desugar-memo*) 16384))
      (clrhash *desugar-memo*))
    (let ((memo *desugar-memo*) (n 0))
      (labels ((walk (f)
                 (cond ((atom f) f)
                       ((eq (car f) 'quote) f)
                       (t (when memo
                            (multiple-value-bind (hit ok) (gethash f memo)
                              (when ok (return-from walk hit))))
                          (when (and (null memo) (> (setq n (1+ n)) 64))
                            (setq memo (make-hash-table :test 'eq)))
                          (let ((res
                                  (if (and (consp (cdr f)) (null (cddr f))
                                           (member (car f) '(1+ 1- evenp oddp zerop plusp minusp)))
                                      (desugar-1-head (car f) (list (walk (second f))))
                                      (let ((a (walk (car f))) (d (walk (cdr f))))
                                        (if (and (eq a (car f)) (eq d (cdr f))) f (cons a d))))))
                            (when memo (setf (gethash f memo) res))
                            res)))))
        (walk form))))

  (defun identity-rewrite (x)
    "X in the replacement's form of the first :simp identity or registered core rewrite hook
     that takes it, else nil (only X's own node: the simplifier calls it once X's operands are simplified)"
    (and (consp x)
         (or (loop for r in (gethash (car x) *simp-identities-by-head*)
                   do (let ((y (identity-apply r x))) (when y (return y))))
             (let ((hooks (gethash (car x) *identity-rewrite-hooks-by-head*)))
               (when hooks
                 (loop for fn in hooks
                       do (let ((y (funcall fn x))) (when y (return y)))))))))

  (defun dioph-try-rewrite (expr &key (domain :exact) (bit-lower nil) (dioph-domain nil) (ring nil) width)
    "O(1)/bounded-cost algebraic, IEEE 754 float bit-hack, and Diophantine rational-interpolation
     rewrite entry point backed by src/core/dioph.lisp; returns rewritten IR or nil."
    (and *dioph-rewrite-fn*
         (funcall *dioph-rewrite-fn* expr
                  :domain domain :bit-lower bit-lower
                  :dioph-domain dioph-domain :ring ring :width width)))

  (defun lperm-try-fuse (expr)
    "O(1)/bounded-cost vector shuffle-chain cancellation and fusion entry point backed by
     src/core/lperm.lisp; returns simplified/fused IR or nil."
    (and *lperm-fuse-fn*
         (funcall *lperm-fuse-fn* expr)))

  (defparameter *alg-context-fields*
    '((width nil) (num-repr :twos-complement) (bias nil) (neg-zero-canon nil)
      (carry-mode :wrap) (borrow-mode :standard) (endian :little)
      (stack-align nil) (addr-bits nil) (var-bounds nil) (var-align nil)
      (gf-deg nil) (gf-poly nil) (has-clmul nil) (os-invariants nil))
    "Canonical (slot default) specification for ALG-CONTEXT.")

  (defmacro define-alg-context ()
    "Define ALG-CONTEXT struct and ALG-CTX-COERCE from *ALG-CONTEXT-FIELDS*."
    `(progn
       (defstruct (alg-context (:conc-name alg-ctx-)) ,@*alg-context-fields*)
       (defun alg-ctx-coerce (context)
         "coerce CONTEXT (NIL, ALG-CONTEXT struct, or plist) to an ALG-CONTEXT struct or NIL"
         (cond ((null context) nil)
               ((alg-context-p context) context)
               ((consp context)
                (make-alg-context
                 ,@(loop for (slot default) in *alg-context-fields*
                         for key = (intern (symbol-name slot) :keyword)
                         append (list key (if default `(getf context ,key ,default) `(getf context ,key))))))
               (t (error "alg-ctx-coerce: unsupported context ~S" context))))))

  (defmacro alg-ctx-merge-plist (plist &key by-member sets appends)
    "Merge fields from PLIST into local context variables; BY-MEMBER tests (member KEY PLIST) so NIL overrides."
    (flet ((parse-spec (spec)
             (if (consp spec) spec (list spec (intern (symbol-name spec) :keyword)))))
      `(progn
         ,@(mapcar (lambda (spec)
                     (destructuring-bind (var key) (parse-spec spec)
                       `(when ,(if by-member `(member ,key ,plist) `(getf ,plist ,key))
                          (setq ,var (getf ,plist ,key)))))
                   sets)
         ,@(mapcar (lambda (spec)
                     (destructuring-bind (var key) (parse-spec spec)
                       `(when ,(if by-member `(member ,key ,plist) `(getf ,plist ,key))
                          (setq ,var (append (getf ,plist ,key) ,var)))))
                   appends))))

  (define-alg-context)

  (defun alg-ctx-pow2-log (n)
    "exact log2(N) when N is a positive power of 2, else NIL"
    (when (and (integerp n) (> n 0) (= (logand n (1- n)) 0))
      (loop for k from 0
            for v = n then (ash v -1)
            when (= v 1) return k)))

  (defun derive-alg-context (&key isa abi mem model os-desc overrides)
    "derive an arch-neutral ALG-CONTEXT from live Lisp ISA, register-file, ABI, memory,
     model, and OS descriptors (never hardcoding any ISA, host, or OS name).
     Explicit OVERRIDES plist takes precedence over derived defaults."
    (let ((width nil) (num-repr :twos-complement) (bias nil) (neg-zero-canon nil)
          (carry-mode :wrap) (borrow-mode :standard) (endian :little)
          (stack-align nil) (addr-bits nil) (var-bounds nil) (var-align nil)
          (gf-deg nil) (gf-poly nil) (has-clmul nil) (os-invariants nil))
      ;; 0. Unified ahead-of-time solver context (src/core/context.lisp)
      (when (fboundp 'derive-solver-context)
        (let ((sctx (ignore-errors
                      (funcall 'derive-solver-context
                               :isa isa :abi abi
                               :os (and (consp os-desc) (getf os-desc :os))))))
          (when (consp sctx)
            (alg-ctx-merge-plist sctx
              :sets ((width :word-bits) (num-repr :number-rep) endian stack-align))
            (when (getf sctx :pointer-bytes) (setq addr-bits (* 8 (getf sctx :pointer-bytes))))
            (when (getf sctx :has-red-zone-p)
              (setq os-invariants (append (list :red-zone (getf sctx :red-zone)) os-invariants))))))
      ;; 1. Derive from ISA and its register-file description if present
      (when (and isa (fboundp 'find-isa))
        (let ((info (ignore-errors (funcall 'find-isa isa))))
          (when info
            (when (fboundp 'isa-endian)
              (let ((e (funcall 'isa-endian info)))
                (when e (setq endian e))))
            (when (fboundp 'isa-width)
              (let ((iw (funcall 'isa-width info)))
                (when (and (integerp iw) (> iw 0)) (setq width iw)))))))
      (when (and isa (fboundp 'find-regs) (fboundp 'regs-files))
        (let ((rfs (ignore-errors (funcall 'regs-files isa))))
          (when rfs
            (let ((gpr (or (find :gpr rfs :key (lambda (f) (and (fboundp 'rf-role) (funcall 'rf-role f))))
                           (first rfs))))
              (when (and gpr (fboundp 'rf-width))
                (let ((rw (funcall 'rf-width gpr)))
                  (when (and (integerp rw) (> rw 0)) (setq width rw))))))))
      ;; 2. Derive from ABI description (word width, stack alignment, pointer width, SP alignment)
      (when (and abi (fboundp 'abi))
        (let ((wb (ignore-errors (funcall 'abi abi :word-bits)))
              (sa (ignore-errors (funcall 'abi abi :align)))
              (sp (ignore-errors (funcall 'abi abi :sp)))
              (ae (ignore-errors (funcall 'abi abi :endian)))
              (rz (ignore-errors (funcall 'abi abi :red-zone))))
          (when (and (integerp wb) (> wb 0) (null width)) (setq width wb))
          (when ae (setq endian ae))
          (when (and (integerp sa) (> sa 0))
            (setq stack-align sa)
            (let ((p2 (alg-ctx-pow2-log sa)))
              (when (and p2 sp)
                (push (cons sp p2) var-align))))
          (when rz (setq os-invariants (append (list :red-zone rz) os-invariants)))))
      (when (and abi (fboundp 'abi-c-model))
        (let ((cm (ignore-errors (funcall 'abi-c-model abi))))
          (when (consp cm)
            (let ((pb (or (getf cm :ptr) (getf cm :pointer))))
              (when (and (integerp pb) (> pb 0))
                (setq addr-bits (* 8 pb)))))))
      (when (and abi (fboundp 'abi-fixed-regs))
        (let ((fr (ignore-errors (funcall 'abi-fixed-regs abi))))
          (when fr (setq os-invariants (append (list :fixed-regs fr) os-invariants)))))
      ;; 3. Derive from memory description if present
      (when (and mem (fboundp 'find-mem))
        (let ((minfo (ignore-errors (funcall 'find-mem mem))))
          (when (consp minfo)
            (alg-ctx-merge-plist minfo :sets ((endian :order) addr-bits)))))
      ;; 4. Derive from CPU/host model properties if present
      (when (and model (fboundp 'find-model))
        (let ((mprops (ignore-errors (funcall 'find-model model))))
          (when (consp mprops)
            (alg-ctx-merge-plist mprops
              :sets ((width :word-bits) num-repr bias neg-zero-canon carry-mode borrow-mode has-clmul)))))
      ;; 5. Derive from OS descriptor plist if supplied
      (when (consp os-desc)
        (alg-ctx-merge-plist os-desc
          :sets ((width :word-bits) (addr-bits :ptr-bits) endian stack-align)
          :appends (var-bounds var-align))
        (let ((ps (getf os-desc :page-size)))
          (when (and (integerp ps) (alg-ctx-pow2-log ps))
            (dolist (pv (getf os-desc :page-base-vars))
              (push (cons pv (alg-ctx-pow2-log ps)) var-align))))
        (setq os-invariants (append os-desc os-invariants)))
      ;; 6. Apply explicit caller overrides
      (when (consp overrides)
        (alg-ctx-merge-plist overrides :by-member t
          :sets (width num-repr bias neg-zero-canon carry-mode borrow-mode endian
                 stack-align addr-bits gf-deg gf-poly has-clmul)
          :appends (var-bounds var-align os-invariants)))
      (make-alg-context
       :width width :num-repr num-repr :bias bias :neg-zero-canon neg-zero-canon
       :carry-mode carry-mode :borrow-mode borrow-mode :endian endian
       :stack-align stack-align :addr-bits (or addr-bits width)
       :var-bounds var-bounds :var-align var-align
       :gf-deg gf-deg :gf-poly gf-poly :has-clmul has-clmul
       :os-invariants os-invariants)))

  (defun non2c-try-rewrite (expr &key (lower nil) context)
    "O(1)/bounded-cost non-two's-complement algebraic rewrite and lowering entry point backed by
     src/core/non2c.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *non2c-rewrite-fn*
         (funcall *non2c-rewrite-fn* expr :lower lower :context (alg-ctx-coerce context))))

  (defun affine-try-rewrite (expr &key context)
    "O(1)/bounded-cost integer/modular affine fusion and alignment elimination entry point backed
     by src/core/affine.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *affine-rewrite-fn*
         (funcall *affine-rewrite-fn* expr :context (alg-ctx-coerce context))))

  (defun gf-try-rewrite (expr &key context)
    "O(1)/bounded-cost finite-field and GF(2) affine rewrite entry point backed by
     src/core/gf.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *gf-rewrite-fn*
         (funcall *gf-rewrite-fn* expr :context (alg-ctx-coerce context))))

  (defun core-cas-simplify (expr &key (domain :exact) (bit-lower nil) (dioph-domain nil) (ring nil) width (non2c-lower nil) context)
    "bottom-up fixed-point arch-neutral simplifier combining IDENTITY-REWRITE, DIOPH-TRY-REWRITE,
     NON2C-TRY-REWRITE, AFFINE-TRY-REWRITE, GF-TRY-REWRITE, and LPERM-TRY-FUSE over core's IR,
     optionally guided by structured contextual facts CONTEXT (ALG-CONTEXT or plist)."
    (let* ((ctx (alg-ctx-coerce context))
           (eff-width (or width (and ctx (alg-ctx-width ctx))))
           (eff-dioph (or dioph-domain (and ctx (alg-ctx-var-bounds ctx)))))
      (labels ((step-node (x depth)
                 (if (or (not (consp x)) (eq (car x) 'quote) (> depth 16))
                     x
                     (let* ((args (mapcar (lambda (a) (step-node a 0)) (cdr x)))
                            (cur (cons (car x) args))
                            (next (or (and ctx
                                           (or (non2c-try-rewrite cur :lower non2c-lower :context ctx)
                                               (affine-try-rewrite cur :context ctx)
                                               (gf-try-rewrite cur :context ctx)))
                                      (identity-rewrite cur)
                                      (and (not ctx)
                                           (or (non2c-try-rewrite cur :lower non2c-lower)
                                               (affine-try-rewrite cur)
                                               (gf-try-rewrite cur)))
                                      (dioph-try-rewrite cur :domain domain :bit-lower bit-lower
                                                             :dioph-domain eff-dioph
                                                             :ring ring :width eff-width)
                                      (lperm-try-fuse cur))))
                       (if (and next (not (equal next cur)))
                           (step-node next (1+ depth))
                           cur)))))
        (step-node expr 0))))

  (defun identity-cover-rewrites ()
    "the :cover identities as isel's rewrites ((name vars pattern replacement [widths]) ...)"
    (loop for r in *identities*
          when (seventh r)
            collect (if (eighth r)
                        (list (first r) (second r) (third r) (fourth r) (eighth r))
                        (list (first r) (second r) (third r) (fourth r)))))

  (defun rewrite-widths-hold-p (widths value-of width-of)
    "do WIDTHS ((var w) ...) hold: VALUE-OF (var) -> the variable's integer, or nil; WIDTH-OF (var) -> its
     value's unsigned width, or nil (not known)"
    (every (lambda (g)
             (let ((w (if (integerp (second g)) (second g) (funcall value-of (second g))))
                   (u (funcall width-of (first g))))
               (and (integerp w) u (<= u w))))
           widths))

  (defvar *own-rewrites* nil
    "((set . rewrite) ...): the rewrites that only who names their set tries, each as IDENTITY-COVER-REWRITES gives them")

  (defvar *plain-rules* nil "((rules . result) ...): what PLAIN-RULES made of a list, the newest first")

  (defun plain-rules (rules)
    "RULES ((name vars pattern replacement ...) ...) in the vocabulary that the forms they are matched against are in
     (DESUGAR-1-STEP), a rule in which nothing changes as it is: who reads a table of rules reads it here, whoever made it,
     and meets the same list again"
    (cdr (or (assoc rules *plain-rules* :test #'eq)
             (let ((plain (mapcar #'desugar-1-step rules)))
               (setq *plain-rules* (cons (cons rules (if (every #'eq plain rules) rules plain))
                                         (loop for e in *plain-rules* repeat 31 collect e)))
               (first *plain-rules*)))))

  (defvar *own-rewrites-memo* nil
    "((rewrites own sets . result) ...): what REWRITES-WITH-SETS made of OWN, *OWN-REWRITES* then, so that an index of a list
     meets the same list again")

  (defun rewrites-with-sets (rewrites sets)
    "REWRITES with those of *OWN-REWRITES* that are of SETS and without the other own ones; REWRITES itself where
     that changes nothing"
    (dolist (s sets)
      (unless (assoc s *own-rewrites*)
        (error "no rewrite is of the set ~S: the sets are ~S" s (remove-duplicates (mapcar #'car *own-rewrites*)))))
    (flet ((own-p (r) (rassoc r *own-rewrites* :test #'eq)))
      (if (and (null sets) (notany #'own-p rewrites))
          rewrites
          (let ((hit (find-if (lambda (m) (and (eq (first m) rewrites) (eq (second m) *own-rewrites*) (equal (third m) sets)))
                            *own-rewrites-memo*)))
            (unless hit
              (setq hit (list* rewrites *own-rewrites* sets
                               (append (remove-if #'own-p rewrites)
                                       (loop for (s . r) in *own-rewrites* when (member s sets) collect r))))
              (push hit *own-rewrites-memo*))
            (cdddr hit)))))

  (defmacro defidentity-group (opts &rest entries)
    "Register a group of identities sharing keyword options OPTS (in exact entry order)."
    `(progn ,@(mapcar (lambda (e) `(defidentity ,@e ,@opts)) entries)))

  (defun identity-mask-within-p (w m)
    "is M a non-negative integer whose bits all lie below bit W (0 <= M < 2^W)?"
    (and (integerp w) (> w 0) (integerp m) (>= m 0) (< m (ash 1 w))))

  (defun identity-range-p (lo hi a)
    "are LO and HI integers of 64 bits, and A a value of 64 bits at most (a WRAP of 64 or fewer)?"
    (and (integerp lo) (integerp hi) (<= 0 lo) (< lo (ash 1 64)) (<= 0 hi) (< hi (ash 1 64))
         (consp a) (eq (car a) 'wrap) (integerp (second a)) (<= (second a) 64))))

;;; ---- a 0/1 value tested (once isel's rewrites, tile.lisp: tried by the cover beside the form) ----

;; a test of a 0/1 value against 1 is the test itself
(defidentity b2i-is-one (tt) (b2i (= (b2i tt) 1)) (b2i tt) :cover t)
;; 1 - a is 1 exactly when a is 0
(defidentity one-minus-is-one (a) (b2i (= (- 1 a) 1)) (b2i (= a 0)) :cover t)
;; a 0/1 value is 0 exactly when its test fails (one way: no identity makes (= (b2i x) 0))
(defidentity b2i-is-zero (tt) (b2i (= (b2i tt) 0)) (b2i (not tt)) :cover t)
(defidentity not-equal (a b) (b2i (not (= a b))) (b2i (/= a b)) :cover t)
;; a conjunction or disjunction of tests (as AND / OR expand to choices, or written directly)
(defidentity b2i-of-and-choice (a b) (b2i (if a b nil)) (logand (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-or-choice (a b) (b2i (if a t b)) (logior (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-and (a b) (b2i (and a b)) (logand (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-or (a b) (b2i (or a b)) (logior (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-logbitp (k x) (b2i (logbitp k x)) (bit-at x k) :when (and (integerp k) (>= k 0)) :cover t)

;;; ---- NOT pushed down to the tests (normal forms) ----

(defidentity not-not (a) (not (not a)) a :simp t)
;; an AND and an OR as the choices AND and OR expand to
(defidentity not-of-and-choice (a b) (not (if a b nil)) (or (not a) (not b)) :simp t)
(defidentity not-of-or-choice (a b) (not (if a a b)) (and (not a) (not b)) :simp t)
(defidentity not-of-or-choice-t (a b) (not (if a t b)) (and (not a) (not b)) :simp t)
(defidentity not-of-and (a b) (not (and a b)) (or (not a) (not b)) :simp t)
(defidentity not-of-or (a b) (not (or a b)) (and (not a) (not b)) :simp t)
(defidentity not-less (a b) (not (< a b)) (>= a b) :simp t)
(defidentity not-less-equal (a b) (not (<= a b)) (> a b) :simp t)
(defidentity not-greater (a b) (not (> a b)) (<= a b) :simp t)
(defidentity not-greater-equal (a b) (not (>= a b)) (< a b) :simp t)
(defidentity not-equal-test (a b) (not (= a b)) (/= a b) :simp t)
(defidentity not-unequal (a b) (not (/= a b)) (= a b) :simp t)

;;; ---- a range between constants: one unsigned compare (normal forms) ----

;; LO <= A <= HI is A - LO, wrapped, below HI - LO + 1 (none when LO > HI: below a number not above 0)
(defidentity range-as-unsigned-below (a lo hi) (if (<= lo a) (<= a hi) nil)
  (< (wrap 64 (- a lo)) (- (1+ hi) lo)) :when (identity-range-p lo hi a) :simp t)
(defidentity range-as-unsigned-below-and (a lo hi) (and (<= lo a) (<= a hi))
  (< (wrap 64 (- a lo)) (- (1+ hi) lo)) :when (identity-range-p lo hi a) :simp t)
;; and outside it (the NOT of either, pushed down)
(defidentity outside-range-as-unsigned-at-least (a lo hi) (or (> lo a) (> a hi))
  (>= (wrap 64 (- a lo)) (- (1+ hi) lo)) :when (identity-range-p lo hi a) :simp t)

;;; ---- redundant wraps on bitwise operations ----

;; a shift count masked by M (< 2^W) makes (wrap W X) redundant on the count
(defidentity ash-logand-wrap-mask (v w x m)
  (ash v (logand (wrap w x) m)) (ash v (logand x m))
  :when (identity-mask-within-p w m) :simp t)
(defidentity ash-neg-logand-wrap-mask (v w x m)
  (ash v (- (logand (wrap w x) m))) (ash v (- (logand x m)))
  :when (identity-mask-within-p w m) :simp t)

;; bitwise ops with wrapped sign-extended operands: when A fits in W unsigned bits,
;; (wrap W (sext K B)) is redundant under LOGAND and hoists outside LOGIOR/LOGXOR
(defidentity logand-wrap-sext-r (w k a b) (logand a (wrap w (sext k b))) (logand a (sext k b))
  :widths ((a w)) :cover t)
(defidentity logior-wrap-sext-r (w k a b) (logior a (wrap w (sext k b))) (wrap w (logior a (sext k b)))
  :widths ((a w)) :cover t)
(defidentity logxor-wrap-sext-r (w k a b) (logxor a (wrap w (sext k b))) (wrap w (logxor a (sext k b)))
  :widths ((a w)) :cover t)
(defidentity logior-wrap-sext-both (w k a b) (logior (wrap w a) (wrap w (sext k b))) (wrap w (logior a (sext k b)))
  :cover t)
(defidentity logxor-wrap-sext-both (w k a b) (logxor (wrap w a) (wrap w (sext k b))) (wrap w (logxor a (sext k b)))
  :cover t)

;;; ---- modular 3-term add / subtract-of-sum regrouping ----

;; modular addition and subtraction: wrap the inner pair at width W so narrow-width
;; immediate forms (e.g. 32-bit unsigned imm32) match directly without a wider load
(defidentity wrap-add-wrap-l (w a b c) (wrap w (+ (+ a b) c)) (wrap w (+ (wrap w (+ a b)) c)) :cover t)
(defidentity sub-three-is-sub-sum (a b c) (- a b c) (- a (+ b c)) :cover t)
(defidentity wrap-sub-add-r (w a b c) (wrap w (- a (+ b c))) (wrap w (- (wrap w (- a b)) c)) :cover t)
(defidentity wrap-sub-add-rc (w a b c) (wrap w (- a (+ b c))) (wrap w (- (wrap w (- a c)) b)) :cover t)

;;; ---- compound two-flag conditional selects (1-bit boolean algebra) ----

;; Two 1-bit flag tests combined in a choice collapse to a single test against 1
;; (matching explicit-conditions's (= cond 1) form directly for both CPU and GPU hosts).
(defidentity-group (:widths ((a 1) (b 1)) :cover t)
  (if-and-both-zero (a b x y) (if (if (= a 0) (= b 0) nil) x y) (if (= (logior a b) 1) y x))
  (if-or-both-one   (a b x y) (if (if (= a 1) (= a 1) (= b 1)) x y) (if (= (logior a b) 1) x y))
  (if-and-both-one  (a b x y) (if (if (= a 1) (= b 1) nil) x y) (if (= (logand a b) 1) x y))
  (if-or-both-zero  (a b x y) (if (if (= a 0) (= a 0) (= b 0)) x y) (if (= (logand a b) 1) y x))
  (if-and-one-zero  (a b x y) (if (if (= a 1) (= b 0) nil) x y) (if (= (- a b) 1) x y))
  (if-and-zero-one  (a b x y) (if (if (= a 0) (= b 1) nil) x y) (if (= (- b a) 1) x y))
  (if-or-zero-one   (a b x y) (if (if (= a 0) (= a 0) (= b 1)) x y) (if (= (- a b) 1) y x))
  (if-or-one-zero   (a b x y) (if (if (= a 1) (= a 1) (= b 0)) x y) (if (= (- b a) 1) y x)))

;;; ---- IEEE 754 subnormal, sign and denormal-flush identities ----

(defidentity-group (:cover t)
  (fsubnormal-p-32-bits (x a b) (if (fsubnormal-p :f32 x) a b)
    (if (if (/= (logand x #x7FFFFFFF) 0) (< (logand x #x7FFFFFFF) #x00800000) nil) a b))
  (fsubnormal-p-64-bits (x a b) (if (fsubnormal-p :f64 x) a b)
    (if (if (/= (logand x #x7FFFFFFFFFFFFFFF) 0) (< (logand x #x7FFFFFFFFFFFFFFF) #x0010000000000000) nil) a b))
  (b2i-fsubnormal-p-32-bits (x) (b2i (fsubnormal-p :f32 x))
    (b2i (if (/= (logand x #x7FFFFFFF) 0) (< (logand x #x7FFFFFFF) #x00800000) nil)))
  (b2i-fsubnormal-p-64-bits (x) (b2i (fsubnormal-p :f64 x))
    (b2i (if (/= (logand x #x7FFFFFFFFFFFFFFF) 0) (< (logand x #x7FFFFFFFFFFFFFFF) #x0010000000000000) nil)))
  (fsign-32-is-bit-31 (x) (fsign :f32 x) (bit-at x 31))
  (fsign-64-is-bit-63 (x) (fsign :f64 x) (bit-at x 63)))

;;; ---- 1-bit flag tests and signed overflow without carry/borrow in ----

;; a 1-bit value equals 1 exactly when it is itself
(defidentity bit-is-one (x)
  (b2i (= x 1))
  x
  :widths ((x 1)) :cover t)

;; signed overflow of a + b (no carry in): operands' signs agree and sum's differs [HD13, 2-13]
(defidentity add-overflow-no-cin-signs (w a b)
  (add-overflow w a b)
  (ash (wrap w (logand (logxor (wrap w a) (wrap w (+ a b))) (logxor (wrap w b) (wrap w (+ a b))))) (- 1 w))
  :cover t)

;; same without pre-wrapping a and b: bit w-1 of a xor (a+b) and b xor (a+b) ignores bits >= w
(defidentity add-overflow-no-cin-wide (w a b)
  (add-overflow w a b)
  (ash (wrap w (logand (logxor a (wrap w (+ a b))) (logxor b (wrap w (+ a b))))) (- 1 w))
  :cover t)

;; signed overflow of a - b (no borrow in): operands' signs differ and difference's differs from a's [HD13, 2-13]
(defidentity sub-overflow-no-borrow-signs (w a b)
  (sub-overflow w a b)
  (ash (wrap w (logand (logxor (wrap w a) (wrap w b)) (logxor (wrap w a) (wrap w (- a b))))) (- 1 w))
  :cover t)

;; same without pre-wrapping a and b: bit w-1 of a xor b and a xor (a-b) ignores bits >= w
(defidentity sub-overflow-no-borrow-wide (w a b)
  (sub-overflow w a b)
  (ash (wrap w (logand (logxor a b) (logxor a (wrap w (- a b))))) (- 1 w))
  :cover t)

;; signed overflow of a + ~b + 1 = sub-overflow of a - b (3-arg form)
(defidentity add-overflow-complement-is-sub (w a b)
  (add-overflow w a (wrap w (lognot b)) 1)
  (sub-overflow w a b)
  :cover t)

;;; ---- universal boolean, ring, and modular bitvector algebraic identities ----

;; Boolean / bitwise lattice, ring, shift, and modular wrap normal forms (:simp t)
(defidentity-group (:simp t)
  (one-plus-to-add (a) (1+ a) (+ a 1))
  (one-minus-to-sub (a) (1- a) (- a 1))
  (evenp-to-logand (a) (evenp a) (= (logand a 1) 0))
  (oddp-to-logand (a) (oddp a) (/= (logand a 1) 0))
  (lognot-lognot (a) (lognot (lognot a)) a)
  (logand-self (a) (logand a a) a)
  (logior-self (a) (logior a a) a)
  (logand-complement (a) (logand a (lognot a)) 0)
  (logior-complement (a) (logior a (lognot a)) -1)
  (logxor-complement (a) (logxor a (lognot a)) -1)
  (logior-absorb-and (a b) (logior a (logand a b)) a)
  (logand-absorb-ior (a b) (logand a (logior a b)) a)
  (neg-neg (a) (- (- a)) a)
  (mul-zero-r (a) (* a 0) 0)
  (mul-zero-l (a) (* 0 a) 0)
  (mul-one-r (a) (* a 1) a)
  (mul-one-l (a) (* 1 a) a)
  (ash-zero-count (a) (ash a 0) a)
  (wrap-wrap-same (w a) (wrap w (wrap w a)) (wrap w a))
  (wrap-neg-wrap (w a) (wrap w (- (wrap w a))) (wrap w (- a)))
  (wrap-lognot-wrap (w a) (wrap w (lognot (wrap w a))) (wrap w (lognot a)))
  (wrap-logand-wrap-r (w a b) (wrap w (logand a (wrap w b))) (wrap w (logand a b)))
  (wrap-logior-wrap-r (w a b) (wrap w (logior a (wrap w b))) (wrap w (logior a b)))
  (wrap-logxor-wrap-r (w a b) (wrap w (logxor a (wrap w b))) (wrap w (logxor a b))))

;; Compound, non-cyclic bitwise & modular equivalences (:cover t)
(defidentity-group (:cover t)
  (de-morgan-lognot-and (a b) (lognot (logand a b)) (logior (lognot a) (lognot b)))
  (de-morgan-lognot-ior (a b) (lognot (logior a b)) (logand (lognot a) (lognot b)))
  (wrap-add-wrap-r-drop (w a b) (wrap w (+ a (wrap w b))) (wrap w (+ a b)))
  (wrap-sub-wrap-r-drop (w a b) (wrap w (- a (wrap w b))) (wrap w (- a b)))
  (wrap-sub-wrap-l-drop (w a b) (wrap w (- (wrap w a) b)) (wrap w (- a b)))
  (add-sub-swap (a b c) (- (+ a b) c) (+ a (- b c))))

;; Opt-in expansive ring/boolean/complement bridge rewrites (in *OWN-REWRITES* under :alg-bridge
;; so generic covers never suffer exponential expansion on bare +, -, logxor, logior)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (entry '((:alg-bridge xor-as-ior-minus-and (a b) (logxor a b) (- (logior a b) (logand a b)))
                   (:alg-bridge logior-as-xor-plus-and (a b) (logior a b) (+ (logxor a b) (logand a b)))
                   (:alg-bridge add-as-xor-plus-carry (a b) (+ a b) (+ (logxor a b) (ash (logand a b) 1)))
                   (:alg-bridge neg-as-lognot-plus-one (a) (- a) (+ (lognot a) 1))
                   (:alg-bridge sub-as-add-lognot-one (a b) (- a b) (+ a (lognot b) 1))
                   (:alg-bridge lognot-as-sub-neg1 (w a) (wrap w (lognot a)) (wrap w (- -1 a)))))
    (setq *own-rewrites*
          (append (remove (second entry) *own-rewrites* :key (lambda (e) (first (cdr e))))
                  (list (cons (first entry) (cdr entry)))))))
