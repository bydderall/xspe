;;;; atomic.lisp - architectural atomicity facts on DEFINSN and cheapest guaranteed-atomic selection.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each ISA's instructions declare their guaranteed single-copy atomicity or
;;;; read-modify-write semantics directly on DEFINSN via (:atomic ...):
;;;;
;;;;   :op      :load :store :ll :sc :cas :swap :add :and :clr :or :xor :smax :smin :umax :umin
;;;;   :width   access width in bits (8, 16, 32, 64, 128)
;;;;   :align   minimum alignment in bytes for guaranteed atomicity (default: width / 8)
;;;;   :order   fixed memory order: :relaxed (default), :acquire, :release, :acq-rel, :seq-cst
;;;;   :fields  encoding bitfields controlling order: ((:acquire FIELD) (:release FIELD))
;;;;   :rcsc    T when acquire+release fields (or :seq-cst) give RCsc sequential consistency
;;;;   :when    optional model feature keyword (or list) required for the guarantee
;;;;   :no-mask T when atomicity holds only with no write mask applied
;;;;   :prefix  optional prefix keyword required for the atomic guarantee (e.g. :lock)
;;;;   :cost    relative cost when no cost model is given (plain load/store 1, RMW/CAS 2, LL/SC 3)
;;;;   :unaligned-atomic T when the instruction remains atomic on unaligned addresses (e.g. x86 LOCK RMW)
;;;;   :unaligned-cost   relative cost when used on the unaligned sad path
;;;;   :ref     specification citation string (docs/refs.md)
;;;;
;;;; ATOMIC-STRATEGY derives how a host ISA implements a requested atomic access
;;;; at the lowest price: a direct guaranteed-atomic instruction (or :clr with
;;;; inverted operand for :and), a plain single-copy load/store plus fence, a
;;;; same-width LL/SC pair, a wider-container subword LL/SC loop, or a
;;;; same-width CAS loop, together with the required ordering fields and fences.
;;;; ATOMIC-ACCESS-PLAN combines DEFISA's memory-ordering model (:keeps), DEFINSN
;;;; :barrier encodings and :atomic alignment preconditions into a complete lowering:
;;;; statically proved aligned accesses emit the direct fast path (e.g. plain MOV on
;;;; x86-64 TSO, lwz/stw + derived lwsync on PPC), while accesses without proved
;;;; alignment emit an explicit alignment guard and unaligned sad path.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun insn-atomic (insn)
    "the :atomic fact plist declared on INSN, or nil"
    (getf (insn-props insn) :atomic))

  (defun declare-insn-atomic (isa name &rest spec)
    "attach architectural :atomic fact SPEC to instruction NAME of ISA"
    (let ((insn (find-insn isa name)))
      (unless (and (getf spec :op) (integerp (getf spec :width)) (stringp (getf spec :ref)))
        (error "declare-insn-atomic ~S/~S: :op, integer :width and string :ref are required, got ~S"
               isa name spec))
      (setf (getf (insn-props insn) :atomic) spec)))

  (defun atomic-spec-align (spec)
    "required alignment in bytes for atomic SPEC (natural alignment when omitted)"
    (or (getf spec :align) (floor (getf spec :width) 8)))

  (defun atomic-spec-cost (spec)
    "default relative cost of atomic SPEC when no host cost function is supplied"
    (or (getf spec :cost)
        (case (getf spec :op)
          ((:load :store) 1)
          ((:ll :sc) 3)
          (t 2))))

  (defun atomic-when-ok-p (isa spec features)
    "true when SPEC's :when feature requirement holds under FEATURES (:model queries ISA's active model)"
    (let ((need (getf spec :when)))
      (if (null need)
          t
          (let ((reqs (if (listp need) need (list need))))
            (case features
              (:model
                (let ((m (isa-model isa nil)))
                  (and m (model-has-all m reqs))))
              (:all t)
              (t (every (lambda (f) (member f features)) reqs)))))))

  (defun atomic-cond-ok-p (spec masked)
    "true when SPEC's non-feature conditions hold (e.g. :no-mask rejects masked accesses)"
    (not (and masked (getf spec :no-mask))))

  (defun atomic-field-kw (sym)
    (intern (symbol-name sym) :keyword))

  (defun atomic-order-satisfies-p (have want)
    "true when fixed memory order HAVE is at least as strong as WANT"
    (ecase want
      (:relaxed t)
      (:acquire (member have '(:acquire :acq-rel :seq-cst)))
      (:release (member have '(:release :acq-rel :seq-cst)))
      (:acq-rel (member have '(:acq-rel :seq-cst)))
      (:seq-cst (eq have :seq-cst))))

  (defun atomic-effective-order (isa spec)
    "effective memory order of SPEC on ISA, combining SPEC's :order with DEFISA's :keeps
     memory model on plain single-copy atomic loads and stores (e.g. TSO gives aligned loads
     :acquire and aligned stores :release automatically)"
    (let ((base (or (getf spec :order) :relaxed))
          (op (getf spec :op)))
      (if (and isa (member op '(:load :store)))
          (let* ((keeps (order-mask (isa-memory-keeps isa)))
                 (has-all (= keeps 15))
                 (has-acq (= (logand keeps 3) 3))
                 (has-rel (= (logand keeps 6) 6)))
            (cond (has-all :seq-cst)
                  ((and (eq op :load) has-acq (eq base :relaxed)) :acquire)
                  ((and (eq op :store) has-rel (eq base :relaxed)) :release)
                  (t base)))
          base)))

  (defun atomic-order-fields (spec want-order &optional isa)
    "-> (values ok field-plist) when SPEC can satisfy WANT-ORDER directly"
    (let ((fields (getf spec :fields)))
      (if fields
          (let* ((af (second (assoc :acquire fields)))
                 (rf (second (assoc :release fields)))
                 (ak (and af (atomic-field-kw af)))
                 (rk (and rf (atomic-field-kw rf))))
            (ecase want-order
              (:relaxed (values t (append (when ak (list ak 0)) (when rk (list rk 0)))))
              (:acquire (if ak (values t (append (list ak 1) (when rk (list rk 0)))) (values nil nil)))
              (:release (if rk (values t (append (when ak (list ak 0)) (list rk 1))) (values nil nil)))
              (:acq-rel (if (and ak rk) (values t (list ak 1 rk 1)) (values nil nil)))
              (:seq-cst (if (and ak rk (getf spec :rcsc)) (values t (list ak 1 rk 1)) (values nil nil)))))
          (let ((have (atomic-effective-order isa spec)))
            (if (atomic-order-satisfies-p have want-order)
                (values t nil)
                (values nil nil))))))

  (defun isa-atomic-insns (isa &key op width align (order :relaxed) (features :model) cost-fn masked)
    "all instructions of ISA whose :atomic fact satisfies OP, WIDTH, ALIGN, ORDER, FEATURES and MASKED,
     returned as ((insn fields cost spec) ...) sorted by ascending cost then instruction index"
    (let ((req-align (or align (and width (floor width 8))))
          (out nil))
      (dolist (insn (isa-insn-list isa))
        (let ((spec (insn-atomic insn)))
          (when (and spec
                     (or (null op) (eq (getf spec :op) op))
                     (or (null width) (eql (getf spec :width) width))
                     (or (null req-align) (<= (atomic-spec-align spec) req-align))
                     (atomic-when-ok-p isa spec features)
                     (atomic-cond-ok-p spec masked))
            (multiple-value-bind (ok fvals) (atomic-order-fields spec order isa)
              (when ok
                (let ((c (if cost-fn (funcall cost-fn insn spec) (atomic-spec-cost spec))))
                  (push (list insn fvals c spec) out)))))))
      (sort out (lambda (a b)
                  (if (/= (third a) (third b))
                      (< (third a) (third b))
                      (< (insn-index (first a)) (insn-index (first b))))))))

  (defun choose-atomic-insn (isa &key op width align (order :relaxed) (features :model) cost-fn masked)
    "cheapest instruction of ISA satisfying OP, WIDTH, ALIGN, ORDER, FEATURES and MASKED -> (values insn fields spec)"
    (let ((hit (first (isa-atomic-insns isa :op op :width width :align align :order order
                                        :features features :cost-fn cost-fn :masked masked))))
      (when hit (values (first hit) (second hit) (fourth hit)))))

  (defun atomic-ll-sc-pair (isa width align order features cost-fn &optional masked)
    "find the best LL/SC pair of ISA at WIDTH for ORDER -> (values ll ll-f sc sc-f fence)"
    ;; Prefer RCsc LL/SC when seq-cst is requested and supported, then acquire LL +
    ;; release SC (needs trailing fence for seq-cst), then relaxed LL/SC (needs full fences).
    (let ((trials (ecase order
                    (:relaxed '((:relaxed :relaxed nil)))
                    (:acquire '((:acquire :relaxed nil) (:relaxed :relaxed :after)))
                    (:release '((:relaxed :release nil) (:relaxed :relaxed :before)))
                    (:acq-rel '((:acquire :release nil) (:relaxed :relaxed :both)))
                    (:seq-cst '((:seq-cst :seq-cst nil) (:acquire :release :after) (:relaxed :relaxed :both))))))
      (dolist (tr trials (values nil nil nil nil nil))
        (multiple-value-bind (ll ll-f)
            (choose-atomic-insn isa :op :ll :width width :align align :order (first tr)
                                :features features :cost-fn cost-fn :masked masked)
          (when ll
            (multiple-value-bind (sc sc-f)
                (choose-atomic-insn isa :op :sc :width width :align align :order (second tr)
                                    :features features :cost-fn cost-fn :masked masked)
              (when sc
                (return-from atomic-ll-sc-pair (values ll ll-f sc sc-f (third tr))))))))))

  (defun atomic-cas-fallback (isa width align order features cost-fn &optional masked)
    "find the best same-width CAS instruction for a CAS-loop fallback -> (values insn fields spec fence)"
    (multiple-value-bind (cas cas-f cas-spec)
        (choose-atomic-insn isa :op :cas :width width :align align :order order
                            :features features :cost-fn cost-fn :masked masked)
      (if cas
          (values cas cas-f cas-spec nil)
          (multiple-value-bind (rcas rcas-f rcas-spec)
              (choose-atomic-insn isa :op :cas :width width :align align :order :relaxed
                                  :features features :cost-fn cost-fn :masked masked)
            (if rcas
                (values rcas rcas-f rcas-spec order)
                (values nil nil nil nil))))))

  (defun atomic-strategy (isa &key op width align (order :seq-cst) (features :model) cost-fn masked)
    "derive the lowest-cost guaranteed-atomic implementation strategy on ISA for OP at WIDTH:
       (:kind :direct :insn I :fields F :spec S :fence KIND)
       (:kind :direct-clr :insn I :fields F :spec S :fence KIND)     ; :and via inverted :clr
       (:kind :ll-sc :width W :ll I1 :ll-fields F1 :sc I2 :sc-fields F2 :fence KIND)
       (:kind :subword-ll-sc :width W :ll I1 :ll-fields F1 :sc I2 :sc-fields F2 :fence KIND)
       (:kind :cas-loop :width W :insn I :fields F :spec S :fence KIND)
     or nil when ISA declares no guaranteed-atomic mechanism covering WIDTH"
    (let ((eff-align (or align (floor width 8))))
      ;; 1. Direct single instruction at requested order
      (multiple-value-bind (insn fvals spec)
          (choose-atomic-insn isa :op op :width width :align eff-align :order order
                              :features features :cost-fn cost-fn :masked masked)
        (when insn
          (return-from atomic-strategy
            (list :kind :direct :insn insn :fields fvals :spec spec :fence nil))))
      ;; 2. Direct :clr (and-not) for :and at requested order
      (when (eq op :and)
        (multiple-value-bind (insn fvals spec)
            (choose-atomic-insn isa :op :clr :width width :align eff-align :order order
                                :features features :cost-fn cost-fn :masked masked)
          (when insn
            (return-from atomic-strategy
              (list :kind :direct-clr :insn insn :fields fvals :spec spec :fence nil)))))
      ;; 3. Plain single-copy atomic load/store + barrier when ordering exceeds the instruction's own
      (when (member op '(:load :store))
        (multiple-value-bind (insn fvals spec)
            (choose-atomic-insn isa :op op :width width :align eff-align :order :relaxed
                                :features features :cost-fn cost-fn :masked masked)
          (when insn
            (return-from atomic-strategy
              (list :kind :direct :insn insn :fields fvals :spec spec :fence order)))))
      ;; 4. Same-width LL/SC pair
      (multiple-value-bind (ll ll-f sc sc-f fence)
          (atomic-ll-sc-pair isa width eff-align order features cost-fn masked)
        (when ll
          (return-from atomic-strategy
            (list :kind :ll-sc :width width :ll ll :ll-fields ll-f :sc sc :sc-fields sc-f :fence fence))))
      ;; 5. Wider-container subword LL/SC (e.g. 8/16-bit via aligned 32-bit container)
      (dolist (cw '(32 64))
        (when (> cw width)
          (multiple-value-bind (ll ll-f sc sc-f fence)
              (atomic-ll-sc-pair isa cw (floor cw 8) order features cost-fn masked)
            (when ll
              (return-from atomic-strategy
                (list :kind :subword-ll-sc :width cw :ll ll :ll-fields ll-f
                      :sc sc :sc-fields sc-f :fence fence))))))
      ;; 6. Same-width CAS-loop fallback (e.g. wide load/store or fetch-op via locked CAS)
      (multiple-value-bind (cas cas-f cas-spec fence)
          (atomic-cas-fallback isa width eff-align order features cost-fn masked)
        (when cas
          (list :kind :cas-loop :width width :insn cas :fields cas-f :spec cas-spec :fence fence)))))

  (defun atomic-order-barriers (isa op order &key (features :model) cost-fn)
    "derive (:before BARRIERS :after BARRIERS) for an atomic OP needing ORDER on ISA when
     the underlying access instruction itself does not carry ORDER, using DEFISA :keeps and
     DEFINSN :barrier encodings via ISA-BARRIER-COVER"
    (let* ((keeps (order-mask (isa-memory-keeps isa)))
           (tso-p (= (logand keeps 7) 7)))
      (flet ((cov (need) (isa-barrier-cover isa need :features features :cost-fn cost-fn)))
        (case op
          (:load
           (ecase order
             (:relaxed (list :before nil :after nil))
             (:acquire (list :before nil :after (cov :acquire)))
             (:release (list :before (cov :release) :after nil))
             (:acq-rel (list :before (cov :release) :after (cov :acquire)))
             (:seq-cst (if tso-p
                           ;; Under TSO (with trailing barrier/RMW on seq_cst stores), plain aligned loads keep seq_cst
                           (list :before nil :after nil)
                           (list :before (cov :seq-cst) :after (cov :acquire))))))
          (:store
           (ecase order
             (:relaxed (list :before nil :after nil))
             (:acquire (list :before nil :after (cov :acquire)))
             (:release (list :before (cov :release) :after nil))
             (:acq-rel (list :before (cov :release) :after (cov :acquire)))
             (:seq-cst (if tso-p
                           (list :before nil :after (cov :seq-cst))
                           (list :before (cov :seq-cst) :after nil)))))
          (t
           (case order
             ((nil :relaxed) (list :before nil :after nil))
             (:before (list :before (cov :release) :after nil))
             (:after (list :before nil :after (cov :acquire)))
             (:both (list :before (cov :seq-cst) :after (cov :acquire)))
             (:acquire (list :before nil :after (cov :acquire)))
             (:release (list :before (cov :release) :after nil))
             (:acq-rel (list :before (cov :release) :after (cov :acquire)))
             (t (list :before (cov :seq-cst) :after (cov :acquire)))))))))

  (defun atomic-strategy-align (strat)
    "minimum byte alignment required for atomic strategy STRAT to hold without tearing or faulting"
    (when strat
      (let ((spec (getf strat :spec)))
        (cond (spec (atomic-spec-align spec))
              ((getf strat :width) (floor (getf strat :width) 8))
              (t 1)))))

  (defun atomic-unaligned-insns (isa &key op width (order :relaxed) (features :model) cost-fn masked)
    "instructions of ISA declaring :unaligned-atomic T for OP at WIDTH, sorted by unaligned cost"
    (let ((out nil))
      (dolist (insn (isa-insn-list isa))
        (let ((spec (insn-atomic insn)))
          (when (and spec
                     (getf spec :unaligned-atomic)
                     (or (null op) (eq (getf spec :op) op))
                     (or (null width) (eql (getf spec :width) width))
                     (atomic-when-ok-p isa spec features)
                     (atomic-cond-ok-p spec masked))
            (multiple-value-bind (ok fvals) (atomic-order-fields spec order isa)
              (when ok
                (let ((c (if cost-fn
                             (funcall cost-fn insn spec)
                             (or (getf spec :unaligned-cost) (+ 100 (atomic-spec-cost spec))))))
                  (push (list insn fvals c spec) out)))))))
      (sort out (lambda (a b)
                  (if (/= (third a) (third b))
                      (< (third a) (third b))
                      (< (insn-index (first a)) (insn-index (first b))))))))

  (defun atomic-unaligned-strategy (isa &key op width (order :seq-cst) (features :model) cost-fn masked (writable t))
    "derive the sad-path strategy for an unaligned atomic OP at WIDTH on ISA:
       (:kind :hw-unaligned :op-kind KIND :insn I :fields F :spec S :barriers B)
         when ISA declares an unaligned-safe hardware atomic instruction (e.g. x86 LOCK RMW / XCHG),
       (:kind :lock-fallback :width W :order O :reason REASON)
         on strict-alignment ISAs where unaligned hardware atomics fault or tear, or on read-only loads.
     Note: :hw-unaligned :rmw-load (e.g. an atomic compare-exchange RMW) issues a memory write cycle and faults
     on read-only pages; pass :writable nil when the target page may be read-only to select :lock-fallback."
    (flet ((pick (want-op want-ord)
             (first (atomic-unaligned-insns isa :op want-op :width width :order want-ord
                                            :features features :cost-fn cost-fn :masked masked))))
      ;; 1. Direct unaligned hardware atomic for OP
      (let ((hit (pick op order)))
        (when hit
          (return-from atomic-unaligned-strategy
            (list :kind :hw-unaligned :op-kind :direct :insn (first hit) :fields (second hit)
                  :spec (fourth hit) :barriers '(:before nil :after nil)))))
      ;; 2. Unaligned :store via unaligned locked :swap (e.g. x86 XCHG)
      (when (eq op :store)
        (let ((hit (pick :swap order)))
          (when hit
            (return-from atomic-unaligned-strategy
              (list :kind :hw-unaligned :op-kind :swap-store :insn (first hit) :fields (second hit)
                    :spec (fourth hit) :barriers '(:before nil :after nil))))))
      ;; 3. Unaligned :load via unaligned locked :cas or :add-0 (e.g. x86 LOCK CMPXCHG / LOCK XADD);
      ;;    requires a writable page because locked RMW performs a write cycle and faults on read-only pages.
      (when (eq op :load)
        (unless writable
          (return-from atomic-unaligned-strategy
            (list :kind :lock-fallback :width width :order order :reason :read-only-unaligned-load)))
        (let ((hit (or (pick :cas order) (pick :add order))))
          (when hit
            (return-from atomic-unaligned-strategy
              (list :kind :hw-unaligned :op-kind :rmw-load :insn (first hit) :fields (second hit)
                    :spec (fourth hit) :barriers '(:before nil :after nil))))))
      ;; 4. Any other RMW via unaligned locked :cas loop
      (let ((hit (pick :cas order)))
        (when hit
          (return-from atomic-unaligned-strategy
            (list :kind :hw-unaligned :op-kind :cas-loop :insn (first hit) :fields (second hit)
                  :spec (fourth hit) :barriers '(:before nil :after nil)))))
      ;; 5. Strict-alignment ISA (PPC, A64, RV64, m68k, x86 128-bit): explicit serialized lock fallback
      (list :kind :lock-fallback :width width :order order :reason :no-unaligned-hw-atomic)))

  (defun atomic-access-plan (isa &key op width (align :unknown) misaligned (order :seq-cst)
                                      (features :model) cost-fn masked (writable t))
    "derive an alignment-conditioned atomic lowering plan on ISA from DEFISA :keeps and DEFINSN
     :atomic / :barrier facts:
       - Statically proved aligned (ALIGN >= required alignment, e.g. atomic u32 with align 4):
           (:mode :aligned :align-req A :fast FAST :sad nil)
       - Unknown or smaller static alignment:
           (:mode :guarded :align-req A :check (zerop (logand addr (1- A))) :fast FAST :sad SAD)
       - Known misaligned (MISALIGNED true) or no aligned hardware atomic at WIDTH:
           (:mode :unaligned :align-req A :fast nil :sad SAD)
     FAST carries derived :barriers (:before ... :after ...) from ISA-BARRIER-COVER.
     Pass :writable nil for loads whose target page may be read-only (avoids write-cycle LOCK CMPXCHG)."
    (let* ((nat-align (max 1 (floor width 8)))
           (fast-raw (atomic-strategy isa :op op :width width :align nat-align :order order
                                      :features features :cost-fn cost-fn :masked masked))
           (req-align (if fast-raw (atomic-strategy-align fast-raw) nat-align))
           (fast (when fast-raw
                   (let* ((need-fence (getf fast-raw :fence))
                          (bars (if need-fence
                                    (atomic-order-barriers isa op need-fence :features features :cost-fn cost-fn)
                                    '(:before nil :after nil))))
                     (append fast-raw (list :barriers bars))))))
      (cond
        ((or misaligned (null fast))
         (list :mode :unaligned :align-req req-align :fast nil
               :sad (atomic-unaligned-strategy isa :op op :width width :order order
                                               :features features :cost-fn cost-fn :masked masked
                                               :writable writable)))
        ((or (<= req-align 1) (and (integerp align) (>= align req-align)))
         (list :mode :aligned :align-req req-align :fast fast :sad nil))
        (t
         (list :mode :guarded :align-req req-align
               :check `(zerop (logand addr ,(1- req-align)))
               :fast fast
               :sad (atomic-unaligned-strategy isa :op op :width width :order order
                                               :features features :cost-fn cost-fn :masked masked
                                               :writable writable))))))

  ;;; ---- Host-neutral guarded CAS-MEM and DEFCALL lowering helpers (shared by isel & rec) ----

  (defun call-slot-form-p (x slot-sym isa)
    "does X read state slot SLOT-SYM of ISA?"
    (or (and (consp x) (eq (car x) :slot) (same-name-p (second x) slot-sym))
        (and (consp x) (symbolp (car x)) (= (length x) 2)
             (let* ((info (find-isa isa))
                    (st (and info (isa-state info)))
                    (pref (and st (concatenate 'string (symbol-name st) "-")))
                    (sn (symbol-name (car x))))
               (and pref (> (length sn) (length pref))
                    (string= sn pref :end1 (length pref))
                    (string= (subseq sn (length pref)) (symbol-name slot-sym)))))))

  (defun call-exit-test-kind (test slot-sym mask isa)
    "-> :exit-true when TEST holds iff (logtest slot mask), :exit-false when negated, else nil"
    (labels ((mask-val-p (x) (or (eql x mask) (and (symbolp x) (boundp x) (eql (symbol-value x) mask))))
             (mask-pair-p (a b)
               (or (and (call-slot-form-p a slot-sym isa) (mask-val-p b))
                   (and (call-slot-form-p b slot-sym isa) (mask-val-p a))))
             (flip (k) (case k (:exit-true :exit-false) (:exit-false :exit-true) (t nil))))
      (cond ((atom test) nil)
            ((and (eq (car test) 'not) (= (length test) 2))
             (flip (call-exit-test-kind (second test) slot-sym mask isa)))
            ((and (symbolp (car test)) (string= (symbol-name (car test)) "LOGTEST") (= (length test) 3))
             (and (mask-pair-p (second test) (third test)) :exit-true))
            ((and (member (car test) '(/= =)) (= (length test) 3))
             (let ((a (second test)) (b (third test)))
               (when (or (eql a 0) (eql b 0))
                 (let ((lg (if (eql a 0) b a)))
                   (when (and (consp lg) (eq (car lg) 'logand) (= (length lg) 3)
                              (mask-pair-p (second lg) (third lg)))
                     (if (eq (car test) '/=) :exit-true :exit-false)))))))))

  (defun strip-call-exit-guard (expr target place call isa)
    "if EXPR is (if test a b) guarding post-call write TARGET with CALL's :exit-mask and leaving
     TARGET/PLACE unchanged on exit, return the continuing branch; else EXPR unchanged"
    (let ((em (call-exit-mask call)))
      (if (and em (consp expr) (eq (car expr) 'if) (= (length expr) 4))
          (let ((kind (call-exit-test-kind (second expr) (first em) (second em) isa))
                (unchanged (if (eq (car target) :gpr) (list :reg (second target)) place)))
            (cond ((and (eq kind :exit-true) (equal (third expr) unchanged)) (fourth expr))
                  ((and (eq kind :exit-false) (equal (fourth expr) unchanged)) (third expr))
                  (t expr)))
          expr)))

  (defun subst-call-expr (x call-form repl)
    "replace every subtree EQUAL to CALL-FORM inside X with REPL (skipping QUOTE)"
    (cond ((equal x call-form) repl)
          ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (cons (subst-call-expr (car x) call-form repl)
                   (subst-call-expr (cdr x) call-form repl)))))

  (defun atomic-mem-form-p (sym)
    "true when SYM names a native-lowerable atomic memory effect (CAS-MEM or RMW-MEM)"
    (and (symbolp sym) (member (symbol-name sym) '("CAS-MEM" "RMW-MEM") :test #'string=)))

  (defun atomic-mem-effect-p (p)
    "true when symexec write entry P is an (:effect cas-mem) or (:effect rmw-mem)"
    (and (consp (car p)) (eq (caar p) :effect) (atomic-mem-form-p (second (car p)))))

  (defun atomic-mem-call-tag-p (fn)
    "true when call target tag FN is :cas-mem or :rmw-mem"
    (or (eq fn :cas-mem) (eq fn :rmw-mem)))

  (defun rmw-mem-kw (form key &optional default)
    "read keyword argument KEY from (rmw-mem N addr op val &key cmp atomic), or DEFAULT"
    (let ((tail (nthcdr 5 form)))
      (loop while (consp (cdr tail))
            when (eq (car tail) key) return (cadr tail)
            do (setq tail (cddr tail))
            finally (return default))))

  (defun extract-atomic-mem (expr)
    "unwrap guarded (cas-mem N addr old new) or (rmw-mem N addr op val ...) from EXPR
     -> (values cond-expr form tag) where tag is :cas-mem or :rmw-mem, or nil"
    (cond ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "CAS-MEM") (= (length expr) 5))
           (values t expr :cas-mem))
          ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "RMW-MEM") (>= (length expr) 5))
           (values t expr :rmw-mem))
          ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
           (cond ((eq (fourth expr) :none)
                  (multiple-value-bind (c f tag) (extract-atomic-mem (third expr))
                    (when f (values (if (eq c t) (second expr) `(and ,(second expr) ,c)) f tag))))
                 ((eq (third expr) :none)
                  (multiple-value-bind (c f tag) (extract-atomic-mem (fourth expr))
                    (when f (values (if (eq c t) `(not ,(second expr)) `(and (not ,(second expr)) ,c)) f tag))))))))

  (defun extract-cas-mem (expr)
    "unwrap guarded (cas-mem N addr old new) from EXPR -> (values cond-expr form) or nil"
    (multiple-value-bind (c f tag) (extract-atomic-mem expr)
      (when (eq tag :cas-mem) (values c f))))

  (defun guest-has-cas-spill-p (isa &optional (min-slots 2))
    "true when ISA's state struct declares a REC-SPILL array of >= MIN-SLOTS 16-byte slots"
    (let* ((st (isa-state (find-isa isa)))
           (sp (and st (find "REC-SPILL" (struct-slot-specs st)
                             :key (lambda (s) (symbol-name (first s))) :test #'string=))))
      (and sp (consp (second sp)) (eq (car (second sp)) 'simple-array)
           (equal (second (second sp)) '(unsigned-byte 128)) (>= (first (third (second sp))) min-slots))))

  (defun atomic-mem-lowering-spec (isa host-key host-isa gpr-width host-mem mapped-p expr)
    "when EXPR is a guarded (cas-mem ...) or (rmw-mem ...) safe to lower natively on HOST-ISA
     (64-bit host declaring atomic-strategy :cas, LE host & guest for n > 8, no bus/slot/explicit write-hook/MMU,
     :space-read on wide-space hosts, :flat host map on flat memory, and sufficient guest REC-SPILL),
     return (tag cond-expr form width eff-addr-bits op); else nil"
    (declare (ignore host-key))
    (when (and (not mapped-p) (eql gpr-width 64) host-isa)
      (multiple-value-bind (cc cf tag) (extract-atomic-mem expr)
        (let* ((n (and cf (second cf)))
               (op (if (eq tag :rmw-mem) (fourth cf) :cas))
               (need-slots (if (member op '(:smax :smin :umax :umin)) 3 2))
               (addr-width (if (consp host-mem) (getf host-mem :address-width) host-mem))
               (space-read-p (if (consp host-mem) (getf host-mem :space-read) t))
               (m (find-mem isa nil))
               (sp (and m (getf m :space)))
               (gb (build-value :guest-space-bits nil))
               (gord (and m (let ((*isa-context* isa)) (mem-order-key (getf m :order) nil)))))
          (when (and cf (member n '(8 16 32 64))
                     (member op *rmw-ops*)
                     (guest-has-cas-spill-p isa need-slots)
                     (atomic-strategy host-isa :op :cas :width n :order :seq-cst)
                     m (not (mem-bus m nil)) (null (getf m :slot)) (not (getf m :write-hook-explicit))
                     (if sp space-read-p (eq (host-map-kind) :flat))
                     (or (= n 8) (and (eq gord :le) (eq (isa-endian (find-isa host-isa)) :little))))
            (let ((eff-ab (if (and (integerp sp) (integerp gb) (< 0 gb sp)) gb (or sp addr-width 32))))
              (list tag cc cf n eff-ab op)))))))

  (defun atomic-mem-call-tag (spec) (first spec))
  (defun atomic-mem-form (spec) (third spec))

  (defun atomic-mem-subst-form (spec)
    "expression replacing CAS-MEM (0/1 predicate) or RMW-MEM (old value) in post-atomic writes"
    (destructuring-bind (tag cc cf n eff-ab op) spec
      (declare (ignore eff-ab op))
      (if (eq tag :cas-mem)
          (let ((hit `(= (:call-result :cas-mem ,n) (wrap ,n ,(fourth cf)))))
            (if (eq cc t) `(b2i ,hit) `(b2i (and ,cc ,hit))))
          `(wrap ,n (:call-result :rmw-mem ,n)))))

  (defun atomic-mem-call-args (spec)
    "return ((bits . expr) ...) for (:call-arg tag k bits): (cond, addr, old, new) for CAS, (cond, addr, val) for RMW"
    (destructuring-bind (tag cc cf n eff-ab op) spec
      (let ((head (list (cons 64 (if (eq cc t) 1 `(b2i ,cc)))
                        (cons 64 `(wrap ,eff-ab ,(third cf))))))
        (cond ((eq tag :cas-mem)
               (append head (list (cons n (fourth cf)) (cons n (fifth cf)))))
              ((eq op :cas)
               (append head (list (cons n (rmw-mem-kw cf :cmp 0)) (cons n (fifth cf)))))
              (t
               (append head (list (cons n (fifth cf)))))))))

  (defun atomic-mem-call-plan (spec)
    "return the canonical (:call ...) plan form for SPEC"
    (destructuring-bind (tag cc cf n eff-ab op) spec
      (declare (ignore cc cf))
      (if (eq tag :cas-mem)
          (list :call :cas-mem eff-ab n :mem)
          (list :call :rmw-mem eff-ab n op :mem))))

  (defun atomic-mem-verify-step (call-plan call-args read-byte-at)
    "evaluate (:call :cas-mem ...) or (:call :rmw-mem ...) on CALL-ARGS -> (values prev write-spec)"
    (let* ((tag (second call-plan))
           (width (fourth call-plan))
           (op (if (eq tag :rmw-mem) (fifth call-plan) :cas))
           (cc (first call-args))
           (ca (second call-args)))
      (if (= cc 0)
          (values 0 nil)
          (let ((prev 0))
            (dotimes (i (floor width 8))
              (setq prev (logior prev (ash (funcall read-byte-at (+ ca i)) (* 8 i)))))
            (if (eq op :cas)
                (let ((co (ldb (byte width 0) (third call-args)))
                      (cn (ldb (byte width 0) (fourth call-args))))
                  (values prev (and (= prev co) (list width ca cn))))
                (let* ((cv (ldb (byte width 0) (third call-args)))
                       (next (rmw-op-code (rmw-code op) width prev cv 0)))
                  (values prev (list width ca next)))))))))
