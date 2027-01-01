;;;; object.lisp - .NET CIL memory, arrays, objects, fields, value types, tokens and typed references.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An instruction whose type is in its opcode is described here as its access. One that takes a type or a field
;;;; from a token is a function of slots.lisp's kinds: what it reads of the record decides what it does.

(in-package :isa.cil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ptr-bits () (* 8 (cil-model-ptr-bytes)))
  (defun ptr-shift () (if (= (cil-model-ptr-bytes) 8) 3 2)))

;;; ---- indirect loads and stores (III.3.42, III.3.62) ---------------------------------------------
(defmacro defldind (name bits body)
  `(defcil ,name (addr) (:trap ((= addr 0) :null-ref))
     (let ((x (mem ,bits addr))) ,body)))
(defmacro defstind (name bits)
  `(defcil ,name (addr v) (:trap ((= addr 0) :null-ref))
     (set-mem ,bits addr (wrap ,bits v))))

(defldind ldind.i1 8  (wrap 64 (sext 8 x)))
(defldind ldind.u1 8  x)
(defldind ldind.i2 16 (wrap 64 (sext 16 x)))
(defldind ldind.u2 16 x)
(defldind ldind.i4 32 (wrap 64 (sext 32 x)))
(defldind ldind.u4 32 (wrap 64 (sext 32 x)))   ; an int32 on the stack, as every other (III.1.1.1)
(defldind ldind.i8 64 x)
(defldind ldind.r4 32 x)
(defldind ldind.r8 64 x)

(defstind stind.i1 8)
(defstind stind.i2 16)
(defstind stind.i4 32)
(defstind stind.i8 64)
(defstind stind.r4 32)
(defstind stind.r8 64)

(defmacro define-pointer-indirects ()
  `(progn
     (defldind ldind.i ,(ptr-bits) (int-value x))
     (defldind ldind.ref ,(ptr-bits) x)
     (defstind stind.i ,(ptr-bits))
     (defstind stind.ref ,(ptr-bits))))
(define-pointer-indirects)

;;; ---- arrays (III.4.8 to 12, III.4.20, III.4.26) --------------------------------------------------
(defcil newarr () (:raw) (cil-do-newarr cpu tok))

(defcil ldlen (arr)
  (:trap ((= arr 0) :null-ref))
  (mem 32 (+ arr +obj-len+)))

(defmacro elem-addr (arr idx shift) `(+ ,arr +obj-header+ (ash (wrap 32 ,idx) ,shift)))
(defmacro elem-bad-p (arr idx) `(>= ,idx (mem 32 (+ ,arr +obj-len+))))

(defmacro defldelem (name bits shift body)
  `(defcil ,name (arr idx)
     (:trap ((= arr 0) :null-ref) ((elem-bad-p arr idx) :bounds))
     (let ((x (mem ,bits (elem-addr arr idx ,shift)))) ,body)))

(defmacro defstelem (name bits shift)
  `(defcil ,name (arr idx v)
     (:trap ((= arr 0) :null-ref) ((elem-bad-p arr idx) :bounds))
     (set-mem ,bits (elem-addr arr idx ,shift) (wrap ,bits v))))

(defldelem ldelem.i1  8  0 (wrap 64 (sext 8 x)))
(defldelem ldelem.u1  8  0 x)
(defldelem ldelem.i2  16 1 (wrap 64 (sext 16 x)))
(defldelem ldelem.u2  16 1 x)
(defldelem ldelem.i4  32 2 (wrap 64 (sext 32 x)))
(defldelem ldelem.u4  32 2 (wrap 64 (sext 32 x)))
(defldelem ldelem.i8  64 3 x)
(defldelem ldelem.r4  32 2 x)
(defldelem ldelem.r8  64 3 x)

(defstelem stelem.i1  8  0)
(defstelem stelem.i2  16 1)
(defstelem stelem.i4  32 2)
(defstelem stelem.i8  64 3)
(defstelem stelem.r4  32 2)
(defstelem stelem.r8  64 3)

(defmacro define-pointer-elements ()
  `(progn
     (defldelem ldelem.i ,(ptr-bits) ,(ptr-shift) (int-value x))
     (defldelem ldelem.ref ,(ptr-bits) ,(ptr-shift) x)
     (defstelem stelem.i ,(ptr-bits) ,(ptr-shift))))
(define-pointer-elements)

(defcil stelem.ref () (:raw) (cil-do-stelem cpu 0))
(defcil ldelem ()     (:raw) (cil-do-ldelem cpu tok))
(defcil stelem ()     (:raw) (cil-do-stelem cpu tok))
(defcil ldelema ()    (:raw) (cil-do-ldelema cpu tok))

;;; ---- fields, values and types -------------------------------------------------------------------
(defcil ldfld ()     (:raw) (cil-do-ldfld cpu tok))
(defcil stfld ()     (:raw) (cil-do-stfld cpu tok))
(defcil ldflda ()    (:raw) (cil-do-ldflda cpu tok))
(defcil ldsfld ()    (:raw) (cil-do-ldsfld cpu tok))
(defcil stsfld ()    (:raw) (cil-do-stsfld cpu tok))
(defcil ldsflda ()   (:raw) (cil-do-ldsflda cpu tok))
(defcil ldobj ()     (:raw) (cil-do-ldobj cpu tok))
(defcil stobj ()     (:raw) (cil-do-stobj cpu tok))
(defcil cpobj ()     (:raw) (cil-do-cpobj cpu tok))
(defcil initobj ()   (:raw) (cil-do-initobj cpu tok))
(defcil box ()       (:raw) (cil-do-box cpu tok))
(defcil unbox ()     (:raw) (cil-do-unbox cpu tok))
(defcil unbox.any () (:raw) (cil-do-unbox-any cpu tok))
(defcil castclass () (:raw) (cil-do-cast cpu tok 1))
(defcil isinst ()    (:raw) (cil-do-cast cpu tok 0))
(defcil sizeof ()    (:raw) (cil-do-sizeof cpu tok))
(defcil ldtoken ()   (:raw) (cil-do-ldtoken cpu tok))
(defcil ldstr ()     (:raw) (cil-do-ldstr cpu tok))
(defcil mkrefany ()    (:raw) (cil-do-mkrefany cpu tok))
(defcil refanyval ()   (:raw) (cil-do-refanyval cpu tok))
(defcil refanytype ()  (:raw) (cil-do-refanytype cpu))

;;; ---- addresses of slots and blocks of memory ------------------------------------------------------
(defcil ldloca ()   (:raw) (cil-do-ldloca cpu index))
(defcil ldloca.s () (:raw) (cil-do-ldloca cpu index))
(defcil ldarga ()   (:raw) (cil-do-ldarga cpu index))
(defcil ldarga.s () (:raw) (cil-do-ldarga cpu index))
(defcil localloc () (:raw) (cil-do-localloc cpu))
;; the variable arguments of a vararg method: no frame here has any (README.md, Gaps)
(defcil arglist ()  (:raw) (raise :refused :address (insn-pc)))
(defcil cpblk (to from n)
  (:trap ((and (/= (wrap 32 n) 0) (or (= to 0) (= from 0))) :null-ref))
  (cil-copy-block cpu to from (wrap 32 n)))
(defcil initblk (to v n)
  (:trap ((and (/= (wrap 32 n) 0) (= to 0)) :null-ref))
  (cil-fill-block cpu to (wrap 8 v) (wrap 32 n)))
