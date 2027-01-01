;;;; tests/isa/cil/flt.lisp - CIL arithmetic by operand type: int32, native int, float32, float64 (ECMA-335 III.1.5).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defconstant +nan+ #x7FF8000000000000)

(defun r8 (name want &rest code) (chk name (run-code (append code '((ret))) :result 'r8t) (list :ok want +k-r8+)))
(defun i4 (name want &rest code) (chk name (run-code (append code '((ret))) :result 'i4t) (list :ok (wrap 64 want) +k-i4+)))
(defun i8 (name want &rest code) (chk name (run-code (append code '((ret))) :result 'i8t) (list :ok (wrap 64 want) +k-i8+)))
(defun trap (name want &rest code) (chk name (run-code (append code '((ret))) :result 'i4t) (list :exc want)))

(r8 "add-r8" #x400E000000000000 '(ldc.r8 #x3FF8000000000000) '(ldc.r8 #x4002000000000000) '(add))
(chk "add-r4" (run-code '((ldc.r4 #x3FC00000) (ldc.r4 #x3F000000) (add) (ret)) :result 'r4t) (list :ok #x40000000 +k-r4+))
(r8 "add-mixed" #x400E000000000000 '(ldc.r4 #x3FC00000) '(ldc.r8 #x4002000000000000) '(add))
(r8 "neg-r8" #xBFF8000000000000 '(ldc.r8 #x3FF8000000000000) '(neg))
;; C's fmod, not the IEEE remainder: 7 rem 4 is 3, -7 rem 4 is -3, 8 rem -4 is 0, -8 rem 4 is -0
(r8 "rem" #x4008000000000000 '(ldc.r8 #x401C000000000000) '(ldc.r8 #x4010000000000000) '(rem))
(r8 "rem-negative" #xC008000000000000 '(ldc.r8 #xC01C000000000000) '(ldc.r8 #x4010000000000000) '(rem))
(r8 "rem-zero" 0 '(ldc.r8 #x4020000000000000) '(ldc.r8 #xC010000000000000) '(rem))
(r8 "rem-minus-zero" #x8000000000000000 '(ldc.r8 #xC020000000000000) '(ldc.r8 #x4010000000000000) '(rem))

(i4 "ceq-nan" 0 `(ldc.r8 ,+nan+) `(ldc.r8 ,+nan+) '(ceq))
(i4 "cgt-nan" 0 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(cgt))
(i4 "cgt.un-nan" 1 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(cgt.un))
(i4 "clt-nan" 0 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(clt))
(i4 "clt.un-nan" 1 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(clt.un))
(i4 "ceq-zeros" 1 '(ldc.r8 0) '(ldc.r8 #x8000000000000000) '(ceq))
(i4 "bge-nan" 1 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(bge.s over) '(ldc.i4.1) '(ret) 'over '(ldc.i4.2))
(i4 "bge.un-nan" 2 `(ldc.r8 ,+nan+) '(ldc.r8 0) '(bge.un over) '(ldc.i4.1) '(ret) 'over '(ldc.i4.2))
(i4 "bne.un-nan" 2 `(ldc.r8 ,+nan+) `(ldc.r8 ,+nan+) '(bne.un.s over) '(ldc.i4.1) '(ret) 'over '(ldc.i4.2))

(i4 "conv.i4" -2 '(ldc.r8 #xC006000000000000) '(conv.i4))
(i4 "conv.ovf.u1" 255 '(ldc.r8 #x406FFCCCCCCCCCCD) '(conv.ovf.u1))
(trap "conv.ovf.u1-256" +exc-overflow+ '(ldc.r8 #x4070000000000000) '(conv.ovf.u1))
(trap "conv.ovf.i8-nan" +exc-overflow+ `(ldc.r8 ,+nan+) '(conv.ovf.i8) '(conv.i4))
(trap "conv.ovf.u4-negative" +exc-overflow+ '(ldc.i4.m1) '(conv.ovf.u4))
(i4 "conv.ovf.u4.un" -1 '(ldc.i4.m1) '(conv.ovf.u4.un))
(r8 "conv.r8" #x4014000000000000 '(ldc.i4.5) '(conv.r8))
(r8 "conv.r.un" #x41EFFFFFFFE00000 '(ldc.i4.m1) '(conv.r.un))
(i8 "conv.u8-i4" #xFFFFFFFF '(ldc.i4.m1) '(conv.u8))
(i8 "conv.i8-i4" -1 '(ldc.i4.m1) '(conv.i8))
(r8 "ckfinite" #x3FF8000000000000 '(ldc.r8 #x3FF8000000000000) '(ckfinite))
(trap "ckfinite-inf" +exc-not-finite+ '(ldc.r8 #x7FF0000000000000) '(ckfinite) '(conv.i4))
(trap "and-r8" +exc-illegal+ '(ldc.r8 0) '(ldc.r8 0) '(and))

(i4 "add-wraps" #x-80000000 '(ldc.i4 #x7FFFFFFF) '(ldc.i4.1) '(add))
(trap "add.ovf-i4" +exc-overflow+ '(ldc.i4 #x7FFFFFFF) '(ldc.i4.1) '(add.ovf))
(i8 "add-i8" #x80000000 '(ldc.i8 #x7FFFFFFF) '(ldc.i4.1) '(conv.i8) '(add))
(trap "mul.ovf.un-i4" +exc-overflow+ '(ldc.i4.m1) '(ldc.i4.2) '(mul.ovf.un))
(trap "sub.ovf.un-i4" +exc-overflow+ '(ldc.i4.1) '(ldc.i4.2) '(sub.ovf.un))
(i4 "div.un-i4" #x7FFFFFFF '(ldc.i4.m1) '(ldc.i4.2) '(div.un))
(trap "div-min-i4" +exc-overflow+ '(ldc.i4 #x-80000000) '(ldc.i4.m1) '(div))
(i4 "shr.un-i4" 15 '(ldc.i4.m1) '(ldc.i4.s 28) '(shr.un))
(i4 "shl-i4" #x-80000000 '(ldc.i4.1) '(ldc.i4.s 31) '(shl))
(i4 "cgt.un-i4" 1 '(ldc.i4.m1) '(ldc.i4.1) '(cgt.un))

(chk-done "cil_flt")
