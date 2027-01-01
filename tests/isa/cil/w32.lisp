;;;; tests/isa/cil/w32.lisp - a CIL model with 32-bit pointers: native int, references, conversions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defun gives (name want code &rest keys)
  (chk name (apply #'run-code code :result 'i8t keys) (list :ok (wrap 64 want) +k-i8+)))

(chk "ptr-bytes" (cil-ptr-bytes) 4)
(gives "sizeof" 8 '((sizeof nintt) (sizeof objectt) (add) (conv.i8) (ret)))
(gives "native-wraps" #x-80000000 '((ldc.i4 #x7FFFFFFF) (conv.i) (ldc.i4.1) (add) (conv.i8) (ret)))
(gives "native-unsigned" #xFFFFFFFF '((ldc.i4.m1) (conv.u) (conv.u8) (ret)))
(chk "conv.ovf.i" (run-code '((ldc.i8 #x100000000) (conv.ovf.i) (conv.i8) (ret)) :result 'i8t) (list :exc +exc-overflow+))
;; references are 4 bytes apart in a vector
(gives "ref-stride" 4
       '((ldc.i4.2) (newarr objectt) (stloc.0) (ldloc.0) (ldc.i4.1) (ldelema objectt) (ldloc.0) (ldc.i4.0) (ldelema objectt)
         (sub) (conv.i8) (ret))
       :locals '(objectt))
(gives "ref-element" 1
       '((ldc.i4.2) (newarr objectt) (stloc.0) (ldloc.0) (ldc.i4.1) (ldloc.0) (stelem.i)
         (ldloc.0) (ldc.i4.1) (ldelem.ref) (ldloc.0) (ceq) (conv.i8) (ret))
       :locals '(objectt))

(chk-done "cil_w32")
