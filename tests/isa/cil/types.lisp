;;;; tests/isa/cil/types.lisp - value types, boxes, casts, addresses, calls through types and pointers (ECMA-335 III.4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(a-type 'et +et-valuetype+ 12 :flags (logior +typf-value+ +typf-enum+) :elem 'i4t)
(a-type 'st +et-valuetype+ 24 :flags +typf-value+ :parent 'objectt)
(a-type 'nt +et-valuetype+ 16 :flags (logior +typf-value+ +typf-nullable+))
(a-type 'ct +et-class+ 24 :parent 'objectt)
(a-type 'dt +et-class+ 24 :parent 'ct)
(a-field 'sa 8 'i4t)
(a-field 'sb 16 'r8t)
(a-field 'cs 8 'st)
(a-field 'nhas 8 'booleant)
(a-field 'nval 12 'i4t)
(with-isa (cil)
  (words (+ (token 'nt) #x60) (list (token 'nhas) (token 'nval)))
  (set-mem 32 (+ (token 'nt) +typ-fields+) (+ (token 'nt) #x60))
  (set-mem 32 (+ (token 'nt) +typ-n-fields+) 2))

(defun gives (name want code &rest keys)
  (chk name (apply #'run-code code :result 'i4t keys) (list :ok (wrap 64 want) +k-i4+)))
(defun traps (name want code &rest keys)
  (chk name (apply #'run-code code :result 'i4t keys) (list :exc want)))

;; a struct on the stack and in a local is a value: a store copies it
(gives "struct-copy" 59
       '((ldloca.s 0) (ldc.i4.5) (stfld sa) (ldloc.0) (stloc.1) (ldloca.s 0) (ldc.i4.s 9) (stfld sa)
         (ldloc.1) (ldfld sa) (ldc.i4.s 10) (mul) (ldloc.0) (ldfld sa) (add) (ret))
       :locals '(st st))
(gives "struct-dup" 5
       '((ldloca.s 0) (ldc.i4.5) (stfld sa) (ldloc.0) (dup) (stloc.1) (ldfld sa) (ret)) :locals '(st st))
;; a struct in an object, and a field of it by address
(gives "struct-field" 12
       '((newobj ct) (stloc.0) (ldloc.0) (ldflda cs) (ldc.i4.s 12) (stfld sa)
         (ldloc.0) (ldfld cs) (stloc.1) (ldloca.s 1) (ldfld sa) (ret))
       :locals '(ct st))
;; a local whose address is taken
(gives "ldloca-i4" 300 '((ldloca.s 0) (ldc.i4 300) (stind.i4) (ldloc.0) (ret)) :locals '(i4t))
(gives "ldloca-store" 301 '((ldloca.s 0) (pop) (ldc.i4 301) (stloc.0) (ldloca.s 0) (ldind.i4) (ret)) :locals '(i4t))
(gives "initobj" 0 '((ldloca.s 0) (ldc.i4.5) (stfld sa) (ldloca.s 0) (initobj st) (ldloc.0) (ldfld sa) (ret)) :locals '(st))
(gives "ldobj-stobj" 6
       '((ldloca.s 0) (ldc.i4.6) (stfld sa) (ldloca.s 1) (ldloca.s 0) (ldobj st) (stobj st) (ldloc.1) (ldfld sa) (ret))
       :locals '(st st))
(gives "cpobj" 6
       '((ldloca.s 0) (ldc.i4.6) (stfld sa) (ldloca.s 1) (ldloca.s 0) (cpobj st) (ldloc.1) (ldfld sa) (ret))
       :locals '(st st))
(gives "sizeof" 20 '((sizeof st) (sizeof et) (add) (ret)))
(gives "volatile" 7 '((ldloca.s 0) (ldc.i4.7) (volatile.) (unaligned. 1) (stind.i4) (ldloca.s 0) (volatile.) (ldind.i4) (ret))
       :locals '(i4t))

;; boxes: an enumeration's is one of its underlying type too; a Nullable's is its value's or null
(gives "box-enum" 7 '((ldc.i4.7) (box et) (unbox.any i4t) (ret)))
(gives "unbox" 7 '((ldc.i4.7) (box i4t) (unbox i4t) (ldind.i4) (ret)))
(traps "unbox-other" +exc-cast+ '((ldc.i4.7) (box i4t) (unbox.any r4t) (conv.i4) (ret)))
(traps "unbox-null" +exc-null-ref+ '((ldnull) (unbox.any i4t) (ret)))
(gives "box-struct" 8 '((ldloca.s 0) (ldc.i4.8) (stfld sa) (ldloc.0) (box st) (unbox.any st) (stloc.0) (ldloc.0) (ldfld sa) (ret))
       :locals '(st))
(gives "nullable-null" 1 '((ldnull) (unbox.any nt) (box nt) (ldnull) (ceq) (ret)))
(gives "nullable-value" 5 '((ldc.i4.5) (box i4t) (unbox.any nt) (box nt) (unbox.any i4t) (ret)))

(gives "isinst" 1 '((newobj dt) (isinst ct) (ldnull) (cgt.un) (ret)))
(gives "isinst-not" 0 '((newobj ct) (isinst dt) (ldnull) (cgt.un) (ret)))
(traps "castclass" +exc-cast+ '((newobj ct) (castclass dt) (pop) (ldc.i4.0) (ret)))

;; arrays of structs, element addresses, covariance
(gives "array-struct" 3
       '((ldc.i4.2) (newarr st) (stloc.0) (ldloc.0) (ldc.i4.1) (ldelema st) (ldc.i4.3) (stfld sa)
         (ldloc.0) (ldc.i4.1) (ldelem st) (stloc.1) (ldloc.0) (ldc.i4.0) (ldelem st) (ldfld sa) (ldloc.1) (ldfld sa) (add) (ret))
       :locals '(objectt st))
(traps "stelem-covariant" +exc-array-store+
       '((ldc.i4.1) (newarr dt) (ldc.i4.0) (newobj ct) (stelem.ref) (ldc.i4.0) (ret)))
(traps "newarr-negative" +exc-overflow+ '((ldc.i4.m1) (newarr i4t) (pop) (ldc.i4.0) (ret)))

(gives "localloc" #x11111111 '((ldc.i4.8) (conv.u) (localloc) (dup) (ldc.i4 #x11) (ldc.i4.8) (initblk) (ldind.i4) (ret)))
(gives "cpblk" #x22222222
       '((ldc.i4.8) (conv.u) (localloc) (stloc.0) (ldloc.0) (ldc.i4 #x22) (ldc.i4.4) (initblk)
         (ldloc.0) (ldc.i4.4) (add) (ldloc.0) (ldc.i4.4) (cpblk) (ldloc.0) (ldc.i4.4) (add) (ldind.i4) (ret))
       :locals '(nintt))

;; constructors: of a struct, of a class
(a-method 's-new '((ldarg.0) (ldarg.1) (stfld sa) (ret)) :args '(nintt i4t) :owner 'st)
(a-method 'c-new '((ldarg.0) (ldflda cs) (ldarg.1) (stfld sa) (ret)) :args '(ct i4t) :owner 'ct)
(gives "newobj-struct" 21 '((ldc.i4.s 21) (newobj s-new) (stloc.0) (ldloca.s 0) (ldfld sa) (ret)) :locals '(st))
(gives "newobj-class" 22 '((ldc.i4.s 22) (newobj c-new) (ldflda cs) (ldfld sa) (ret)))

;; virtual calls: on a box, and constrained. on the value itself
(a-method 'o-get '((ldc.i4.m1) (ret)) :args '(objectt) :result 'i4t :owner 'objectt :flags +mthf-virtual+ :vslot 0)
(a-method 's-get '((ldarg.0) (ldfld sa) (ret)) :args '(nintt) :result 'i4t :owner 'st :flags +mthf-virtual+ :vslot 0)
(set-vtable 'objectt '(o-get))
(set-vtable 'st '(s-get))
(set-vtable 'ct '(o-get))
(gives "callvirt-box" 4 '((ldloca.s 0) (ldc.i4.4) (stfld sa) (ldloc.0) (box st) (callvirt o-get) (ret)) :locals '(st))
(gives "constrained" 4 '((ldloca.s 0) (ldc.i4.4) (stfld sa) (ldloca.s 0) (constrained. st) (callvirt o-get) (ret)) :locals '(st))
(gives "callvirt-class" -1 '((newobj ct) (callvirt o-get) (ret)))
(traps "callvirt-null" +exc-null-ref+ '((ldnull) (callvirt o-get) (ret)))

;; method pointers, tail calls, jmp
(with-isa (cil) (set-mem 32 #x7000 #x00010108))
(name-record 'sig #x7001)
(with-isa (cil) (set-mem 8 #x7001 0))
(a-method 'inc '((ldarg.0) (ldc.i4.1) (add) (ret)) :args '(i4t) :result 'i4t)
(gives "ldftn-calli" 4 '((ldc.i4.3) (ldftn inc) (calli sig) (ret)))
(a-method 'five '((ldc.i4.5) (starg.s 0) (jmp inc)) :args '(i4t) :result 'i4t)
(gives "jmp" 6 '((ldc.i4.0) (call five) (ret)))
(name-record 'down (next-method))
(a-method 'down '((ldarg.0) (brtrue.s more) (ldc.i4.s 77) (ret) more (ldarg.0) (ldc.i4.1) (sub) (tail.) (call down) (ret))
          :args '(i4t) :result 'i4t)
;; without the frame's reuse this needs more slots than the file has
(gives "tail" 77 '((ldc.i4 6000) (call down) (ret)))
(name-record 'deep (next-method))
(a-method 'deep '((ldarg.0) (call deep) (ret)) :args '(i4t) :result 'i4t)
(traps "stack-overflow" +exc-stack+ '((ldc.i4.0) (call deep) (ret)))

(chk-done "cil_types")
