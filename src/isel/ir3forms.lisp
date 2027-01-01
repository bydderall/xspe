;;;; ir3forms.lisp - the ir3 forms grv's Adreno plans name: each form's instruction and condition (ir3.lisp's tiles, grvadreno.lisp's emission).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The run time (grvadreno.lisp, its plans file) reads it without isel's core; ir3.lisp makes the tiles from it at
;;;; build time.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ir3-tile ir3-tiles ir3-tile-cost ir3-tile-emit))

  ;; the tiles: an instruction's name, or (op &key name cond bool cost mods approx): the instruction NAME where OP is
  ;; not it, with COND a compare's #cond and MODS its sources' modifiers; BOOL, a logic operation on bools; APPROX, the
  ;; grv kind whose meaning the form takes for the approximate match. IR3-FORM reads the rest from the semantics
  ;; (src/isa/adreno/alu.lisp)
  (defparameter *ir3-tile-specs*
    (flet ((compares (name)
             (loop for (value cond) in (rest (assoc "#cond" isa.adreno::*ir3-enums* :test #'string=))
                   collect (list (format nil "~A.~A" name cond) :name name :cond value))))
      (append
       '("add.u" "sub.u" "min.u" "max.u" "min.s" "max.s" "and.b" "or.b" "xor.b" "not.b" "shl.b" "shr.b" "ashr.b"
         "bfrev.b" "clz.b" ("mull.u" :cost 2) ("madsh.m16" :cost 2) "sel.b32"
         ("and.bool" :name "and.b" :bool t) ("or.bool" :name "or.b" :bool t) ("xor.bool" :name "xor.b" :bool t))
       (loop for u in (compares "cmps.u") for s in (compares "cmps.s") collect u collect s)
       '("add.f" ("sub.f" :name "add.f" :mods (nil (:fneg))) "mul.f" "min.f" "max.f" "mad.f32"
         "floor.f" "ceil.f" "rndne.f" "trunc.f"
         ;; the SFU's functions (cat4), approximate: each is the grv kind it computes near (:approx), a plan only for a
         ;; kind of :approx-ok under the unsafe float model, the Adreno's own (DraVee, 09/12: "Tudo nativo, de
         ;; preferencia pra GPU"); the CPU's draws keep the exact ones
         ("rcp" :approx "frcp" :cost 4) ("rsq" :approx "frsq" :cost 4) ("sqrt" :approx "fsqrt" :cost 4)
         ("log2" :approx "flg2" :cost 4) ("exp2" :approx "fex2" :cost 4) ("sin" :approx "fsin" :cost 4)
         ("cos" :approx "fcos" :cost 4))
       (compares "cmps.f"))))

  (defun ir3-form-options (op)
    "the options of form OP"
    (let ((s (or (find op *ir3-tile-specs* :key (lambda (e) (if (consp e) (car e) e)) :test #'string=)
                 (error "ir3.lisp: no form ~A" op))))
      (if (consp s) (cdr s) nil)))

  (defun ir3-form (op)
    "form OP -> its instruction's name, its result's kind, its operands' kinds in the semantics' order (s0 s1 s2), and
     whether it is a float form, which takes no immediate: ir3 reads one as no f32. A compare gives a :bool, and what
     an instruction of class :sel chooses by, its second source, is one"
    (let* ((options (ir3-form-options op))
           (name (getf options :name op)) (cond (getf options :cond)) (bool (getf options :bool))
           (sem (or (isa.adreno:find-ir3-sem name 32) (error "ir3.lisp: ~A has no semantics at 32 bits" name)))
           (class (isa.adreno:ir3s-class sem)) (sources 0))
      (labels ((walk (form)
                 (cond ((atom form) nil)
                       ((eq (car form) 'isa.adreno:ir3-s) (setq sources (max sources (1+ (second form)))))
                       (t (mapc #'walk form)))))
        (walk (isa.adreno:ir3s-body sem)))
      (values name (if (or cond bool) :bool :u32)
              (loop for i below sources collect (if (or bool (and (eq class :sel) (= i 1))) :bool :u32))
              (and (member class '(:float :fneg)) t))))

  (defun ir3-tile-emit (op)
    "(ir3-name cond float negs) of form OP: the instruction grvadreno.lisp writes, its #cond (nil: none), 1 when it
     is a float form (no immediate), its sources' (neg) as bits (1 the first, 2 the second, 4 the third)"
    (multiple-value-bind (name rkind okinds float) (ir3-form op)
      (declare (ignore rkind okinds))
      (list name (getf (ir3-form-options op) :cond) (if float 1 0)
            (loop for m in (getf (ir3-form-options op) :mods) for i from 0
                  sum (if (member :fneg m) (ash 1 i) 0))))))
