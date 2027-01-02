;;;; tests/os/clr/object.lisp - objects: casts, interfaces, enumerations, delegates, exceptions, reflection, the collector.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

;;; casts (ECMA-335 I.8.7, III.4.3): vectors are covariant, generic interfaces as their parameters say
(defun fits (from to) (type-fits (rec from) (rec to)))
(chk= "array-up" (fits '(:array :string) '(:array :object)) 1)
(chk= "array-down" (fits '(:array :object) '(:array :string)) 0)
(chk= "array-ints" (fits '(:array :i4) '(:array :object)) 0)
(chk= "sequence" (fits '(:array :string) '(:inst "System.Collections.Generic.IEnumerable`1" :object)) 1)
(chk= "list" (fits '(:array :i4) '(:inst "System.Collections.Generic.IList`1" :i4)) 1)
(chk= "compare-in" (fits '(:inst "System.Comparison`1" :object) '(:inst "System.Comparison`1" :string)) 1)
(chk= "one-instance" (= (rec '(:inst "System.Collections.Generic.List`1" :i4)) (rec '(:inst "System.Collections.Generic.List`1" :i4))) t)

(chk= "equals" (int (call :object "Equals" '(:object :object) (boxed :i4 5) (boxed :i4 5))) 1)
(chk= "equals-types" (int (call :object "Equals" '(:object :object) (boxed :i4 5) (boxed :i8 5))) 0)
(chk= "null-box" (boxed '(:inst "System.Nullable`1" :i4) (new-obj *cpu* (rec '(:inst "System.Nullable`1" :i4)))) 0)

(chk= "enum" (txt (let ((cpu *cpu*)) (declare (ignorable cpu)) (to-string *cpu* (boxed "System.DayOfWeek" 3)))) "Wednesday")
(chk= "enum-unnamed" (txt (to-string *cpu* (boxed "System.DayOfWeek" 9))) "9")

;;; delegates: a list runs in its order and gives the last result (II.14.6.2)
(defparameter *unary* '(:inst "System.Func`2" :i4 :i4))
(let* ((d (a-delegate *unary* "System.Math" "Abs" '(:i4))) (both (call "System.Delegate" "Combine" '("System.Delegate" "System.Delegate") d d)))
  (chk= "invoke" (int (call *unary* "Invoke" '((:var 0)) d -7)) 7)
  (chk= "invoke-list" (int (call *unary* "Invoke" '((:var 0)) both -8)) 8)
  (chk= "list" (len-of (call "System.Delegate" "GetInvocationList" () both)) 2)
  (chk= "remove" (int (call "System.Delegate" "Equals" '(:object) (call "System.Delegate" "Remove" '("System.Delegate" "System.Delegate") both d) d)) 1)
  (chk= "invoke-null" (call *unary* "Invoke" '((:var 0)) 0 1) '(:exc "NullReferenceException")))
;; no system: a native function is refused, not guessed at
(let ((d (call "System.Runtime.InteropServices.Marshal" "GetDelegateForFunctionPointer" '(:i "System.Type") #x1000 (type-object *cpu* (rec "System.Action")))))
  (chk= "native-delegate" (call "System.Action" "Invoke" () d) '(:exc "PlatformNotSupportedException")))

(chk= "message" (txt (call "System.Exception" "get_Message" () (new "System.DivideByZeroException" ()))) "Attempted to divide by zero.")
(chk= "message-own" (txt (call "System.Exception" "get_Message" () (new "System.InvalidOperationException" '(:string) (str "no")))) "no")

;;; reflection
(defun type-of-rec (type) (type-object *cpu* (rec type)))
(chk= "type-name" (txt (call "System.Type" "get_Name" () (type-of-rec '(:array :i4)))) "Int32[]")
(chk= "type-same" (= (type-of-rec :i4) (type-of-rec :i4)) t)
(chk= "type-by-name" (= (call "System.Type" "GetType" '(:string) (str "System.Int32")) (type-of-rec :i4)) t)
(chk= "type-by-name-not" (call "System.Type" "GetType" '(:string) (str "System.Nothing")) 0)
(let ((o (call "System.Activator" "CreateInstance" '("System.Type") (type-of-rec "System.Text.StringBuilder"))))
  (chk= "activator" (= (type-of o) (rec "System.Text.StringBuilder")) t))

;;; the collector: what a root reaches stays, a weak reference to the rest is cleared (README.md, "The heap")
(defconstant +root-slot+ #x7F00)
(let ((keep (an-array :object (list (str "kept")))) (weak 0) (kept 0))
  (wr64 +root-slot+ keep)
  (chk= "root" (clr-root-add +root-slot+) 1)
  (setq weak (han-new +han-weak+ (str "dropped")) kept (han-new +han-weak+ (rd-ref (+ keep 8))))
  (pins-back 0 0)
  (clr-collect *cpu*)
  (chk= "swept" (han-get weak) 0)
  (chk= "marked" (txt (han-get kept)) "kept")
  ;; memory is used again: more than the heap holds, one at a time
  (dotimes (i 64) (new-array *cpu* (rec :i8) 8192) (pins-back 0 0))
  (chk= "reused" (outcome 0) 0)
  (chk= "collected" (> (clr-collections) 1) t)
  (clr-root-remove +root-slot+)
  (chk= "marked-still" (txt (rd-ref (+ keep 8))) "kept"))

;; guard zero/sub-header allocations and u32 wrap in gc-start
(chk= "gc-new-zero" (gc-new *cpu* 0 0 0) 0)
(chk= "gc-new-subhdr" (gc-new *cpu* 0 (- +obj-header+ 1) 0) 0)
(chk= "gc-start-wrap" (gc-start #xFFFF0000 #xFFFFFFFF) 0)
(chk= "gc-start-inverted" (gc-start #x200000 #x100000) 0)

(chk-done "clr_object")
