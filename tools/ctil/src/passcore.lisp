;;;; passcore.lisp - the engine of the lowering's passes in Lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ctil's lowering calls these entries through the engine table (tools/ctil/c/passhost.c), with the function being
;;;; lowered known to the host. btil lowers this engine as it does the others, so ctil2 has it: the engines of the next
;;;; stage are lowered by the same passes as ctil's own.

(in-package :ctil)

(define-engine-entry passcore pas-loop "loop" (form)
  "the form that the loop FORM, a DOTIMES of COMMON-LISP, is lowered as, or ABSENT for the loop itself"
  (declare (type u32 form))
  (pass-names-ready)
  (let ((r (unswitch-rewrite form)))
    (declare (type u32 r))
    (when (= r +absent+) (setq r (be-loop-rewrite form)))
    (when (= r +absent+) (setq r (copy-rewrite form)))
    (when (= r +absent+) (setq r (fission-rewrite form)))
    (when (= r +absent+) (setq r (widen-rewrite form)))
    r))

(define-engine-entry passcore pas-promo "promo" (form)
  "the form that FORM, a DOTIMES, is lowered as when it keeps array elements in variables, or ABSENT"
  (declare (type u32 form))
  (pass-names-ready)
  (promo-rewrite form))

(define-engine-entry passcore pas-let "let" (form)
  "the form that FORM, a LET*, is lowered as, or ABSENT for itself"
  (declare (type u32 form))
  (pass-names-ready)
  (vmap-rewrite form))

(define-engine-entry passcore pas-pure "pure" (form fenv bound depth)
  "1 when FORM has no effect (PURE-P), for the passes that are C still"
  (declare (type u32 form fenv bound depth))
  (pass-names-ready)
  (if (pure-p form fenv bound depth) 1 0))

(define-engine-entry passcore pas-exits "exits" (form)
  "1 when FORM may leave itself by a RETURN-FROM or GO to a block or tag it does not make"
  (declare (type u32 form))
  (pass-names-ready)
  (if (pg-exits form (cur-fenv) (hp-empty) (hp-empty) (hp-length (hp-empty))) 1 0))

(define-engine-entry passcore pas-paged "paged" (form)
  "the form that FORM, a DOTIMES, is lowered as when it calls DEFINE-PAGED functions without storing, or ABSENT"
  (declare (type u32 form))
  (pass-names-ready)
  (paged-scope-rewrite form))

(define-engine-entry passcore pas-ieee-dir "ieee_dir" (form flags)
  "the %IEEE-DIR form for an IEEE directed-rounding or FFLAGS form, or ABSENT"
  (declare (type u32 form flags))
  (pass-names-ready)
  (ieee-dir-form form (/= flags 0)))

(define-engine-entry passcore pas-wait-hoist "wait_hoist" (body)
  "BODY with the start of its first weak WAIT-FOR hoisted to its head, or BODY"
  (declare (type u32 body))
  (pass-names-ready)
  (weak-wait-hoist body))

(define-engine-entry passcore pas-parts "parts" (nparts part0-bytes specs)
  "LPT min-load assignment ((idx . part) ...) of SPECS across NPARTS seeded with PART0-BYTES on part 0"
  (declare (type u32 nparts part0-bytes specs))
  (assign-kit-parts nparts part0-bytes specs))

(define-engine-entry passcore pas-seq-let "seq_let" (form)
  "LET/LET* with single-use pure sequence-view bindings fused, or ABSENT"
  (declare (type u32 form))
  (pass-names-ready)
  (seq-let-fuse-rewrite form))

(define-engine-entry passcore pas-seq-or "seq_or" (form)
  "(OR (POSITION-IF/FIND-IF ...) fallback) lowered as a fused loop, or ABSENT"
  (declare (type u32 form))
  (pass-names-ready)
  (seq-or-rewrite form))

(define-engine-entry passcore pas-seq-find-bool "seq_find_bool" (expr)
  "boolean-context FIND-IF/POSITION-IF lowered as a fused loop, or ABSENT"
  (declare (type u32 expr))
  (pass-names-ready)
  (seq-find-pos-bool-memo expr))

(define-engine-entry passcore pas-seq-op "seq_op" (form)
  "fused sequence consumer (MAP-INTO, MAP, REDUCE, COUNT-IF, SOME, EVERY, NREVERSE, SCAN-INTO), or ABSENT"
  (declare (type u32 form))
  (pass-names-ready)
  (seq-op-rewrite form))

(define-engine-entry passcore pas-recog-check "recog_check" (form)
  "run recognition on a declared independent DOTIMES FORM and report via --indep-debug"
  (declare (type u32 form))
  (pass-names-ready)
  (recog-check form))

(define-engine-entry passcore pas-recog-rewrite "recog_rewrite" (form apply)
  "recognise DOTIMES FORM as independent and rewrite under guards, or ABSENT"
  (declare (type u32 form apply))
  (pass-names-ready)
  (recog-rewrite form (/= apply 0)))

(define-engine-entry passcore pas-text-host-p "text_host_p" (op)
  "1 when OP is a text host listed in *CTIL-TEXT-HOSTS*"
  (declare (type u32 op))
  (pass-names-ready)
  (if (text-host-p op) 1 0))

(define-engine-entry passcore pas-text-form-p "text_form_p" (form)
  "1 when FORM is an output form taken by a text run"
  (declare (type u32 form))
  (pass-names-ready)
  (if (text-form-p form) 1 0))

(define-engine-entry passcore pas-text-rewrite "text_rewrite" (forms)
  "the buffered output form for a run of output forms FORMS"
  (declare (type u32 forms))
  (pass-names-ready)
  (text-rewrite forms))

(define-engine-entry passcore pas-weak-check "weak_check" (lock body fsym)
  "check BODY of a weakened (WEAK-SECTION (LOCK) ...) inside function FSYM"
  (declare (type u32 lock body fsym))
  (pass-names-ready)
  (weak-walk lock body (cur-fenv) (hp-list fsym) (hp-length (hp-empty))))

(define-engine-entry passcore pas-lock-nevers "lock_nevers" (esyms)
  "check every DEFLOCK :never invariant across entry symbols ESYMS"
  (declare (type u32 esyms))
  (pass-names-ready)
  (refuse-lock-nevers esyms))

#+ctil (%engine 'passcore)
