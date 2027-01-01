;;;; seq.lisp - the collections' interfaces, and how the library's own bodies go through a sequence.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

(defmacro defclr-abstract (type &rest methods)
  "the methods of an interface: (name ((arg type)...) result)"
  `(progn ,@(loop for (name args ret) in methods collect `(defclr-method ,type ,name ,args ,ret (:abstract)))))

(defclr-abstract "System.IComparable" ("CompareTo" ((obj :object)) :i4))
(defclr-abstract "System.IComparable`1" ("CompareTo" ((other (:var 0))) :i4))
(defclr-abstract "System.IEquatable`1" ("Equals" ((other (:var 0))) :bool))
(defclr-abstract "System.IFormattable" ("ToString" ((format :string) (provider "System.IFormatProvider")) :string))
(defclr-abstract "System.IFormatProvider" ("GetFormat" ((type "System.Type")) :object))
(defclr-abstract "System.IDisposable" ("Dispose" () :void))
(defclr-abstract "System.ICloneable" ("Clone" () :object))
(defclr-abstract "System.Collections.IEnumerator" ("MoveNext" () :bool) ("get_Current" () :object) ("Reset" () :void))
(defclr-abstract "System.Collections.IEnumerable" ("GetEnumerator" () "System.Collections.IEnumerator"))
(defclr-abstract "System.Collections.ICollection" ("CopyTo" ((array "System.Array") (index :i4)) :void) ("get_Count" () :i4)
  ("get_SyncRoot" () :object) ("get_IsSynchronized" () :bool))
(defclr-abstract "System.Collections.IList" ("get_Item" ((index :i4)) :object) ("set_Item" ((index :i4) (value :object)) :void)
  ("Add" ((value :object)) :i4) ("Contains" ((value :object)) :bool) ("Clear" () :void) ("get_IsReadOnly" () :bool)
  ("get_IsFixedSize" () :bool) ("IndexOf" ((value :object)) :i4) ("Insert" ((index :i4) (value :object)) :void)
  ("Remove" ((value :object)) :void) ("RemoveAt" ((index :i4)) :void))
(defclr-abstract "System.Collections.IDictionary" ("get_Item" ((key :object)) :object)
  ("set_Item" ((key :object) (value :object)) :void) ("Contains" ((key :object)) :bool)
  ("Add" ((key :object) (value :object)) :void) ("Remove" ((key :object)) :void) ("Clear" () :void))
(defclr-abstract "System.Collections.IComparer" ("Compare" ((x :object) (y :object)) :i4))
(defclr-abstract "System.Collections.IEqualityComparer" ("Equals" ((x :object) (y :object)) :bool) ("GetHashCode" ((obj :object)) :i4))
(defclr-abstract "System.Collections.Generic.IEnumerator`1" ("get_Current" () (:var 0)))
(defclr-abstract "System.Collections.Generic.IEnumerable`1" ("GetEnumerator" () (:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
(defclr-abstract "System.Collections.Generic.IReadOnlyCollection`1" ("get_Count" () :i4))
(defclr-abstract "System.Collections.Generic.IReadOnlyList`1" ("get_Item" ((index :i4)) (:var 0)))
(defclr-abstract "System.Collections.Generic.ICollection`1" ("get_Count" () :i4) ("get_IsReadOnly" () :bool)
  ("Add" ((item (:var 0))) :void) ("Clear" () :void) ("Contains" ((item (:var 0))) :bool)
  ("CopyTo" ((array (:array (:var 0))) (index :i4)) :void) ("Remove" ((item (:var 0))) :bool))
(defclr-abstract "System.Collections.Generic.IList`1" ("get_Item" ((index :i4)) (:var 0)) ("set_Item" ((index :i4) (value (:var 0))) :void)
  ("IndexOf" ((item (:var 0))) :i4) ("Insert" ((index :i4) (item (:var 0))) :void) ("RemoveAt" ((index :i4)) :void))
(defclr-abstract "System.Collections.Generic.ISet`1" ("UnionWith" ((other (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :void))
(defclr-abstract "System.Collections.Generic.IDictionary`2" ("get_Item" ((key (:var 0))) (:var 1))
  ("set_Item" ((key (:var 0)) (value (:var 1))) :void) ("get_Keys" () (:inst "System.Collections.Generic.ICollection`1" (:var 0)))
  ("get_Values" () (:inst "System.Collections.Generic.ICollection`1" (:var 1))) ("ContainsKey" ((key (:var 0))) :bool)
  ("Add" ((key (:var 0)) (value (:var 1))) :void) ("Remove" ((key (:var 0))) :bool)
  ("TryGetValue" ((key (:var 0)) (value (:ref (:var 1)))) :bool))
(defclr-abstract "System.Collections.Generic.IReadOnlyDictionary`2" ("get_Item" ((key (:var 0))) (:var 1))
  ("ContainsKey" ((key (:var 0))) :bool) ("TryGetValue" ((key (:var 0)) (value (:ref (:var 1)))) :bool)
  ("get_Keys" () (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))
  ("get_Values" () (:inst "System.Collections.Generic.IEnumerable`1" (:var 1))))
(defclr-abstract "System.Collections.Generic.IComparer`1" ("Compare" ((x (:var 0)) (y (:var 0))) :i4))
(defclr-abstract "System.Collections.Generic.IEqualityComparer`1" ("Equals" ((x (:var 0)) (y (:var 0))) :bool) ("GetHashCode" ((obj (:var 0))) :i4))

;;; ---- a sequence from a body -------------------------------------------------------------------------------------

(defmacro owner () "the type of the method at work" '(fld mth +mth-owner+))
(defmacro instance (name &rest types)
  "the instance of the library's NAME with TYPES"
  `(instance-of cpu (type-rec ,name) ,(length types) ,(first types) ,(or (second types) 0)))
(defhelper instance-of ((open u32) (n u32) (a u32) (b u32)) u32
  (wr32 *one-arg* a)
  (wr32 (+ *one-arg* 4) b)
  (let ((type (clr-type-instance cpu open n *one-arg*)))
    (declare (type u32 type))
    (when (= type 0) (throw-new :memory))
    type))

(defhelper seq-start ((seq u32) (type u32)) u32
  "the enumerator of SEQ, an IEnumerable<TYPE>"
  (when (= seq 0) (throw-new :argument-null))
  (let ((e (wrap 32 (chk (call-iface cpu seq (chk (instance "System.Collections.Generic.IEnumerable`1" type)) 0)))))
    (gc-pin e)
    e))
(defhelper seq-next ((e u32)) u32
  (wrap 32 (chk (call-iface cpu e (type-rec "System.Collections.IEnumerator") 0))))
(defhelper seq-current ((e u32) (type u32)) u64
  (call-iface cpu e (chk (instance "System.Collections.Generic.IEnumerator`1" type)) 0))
(defmacro do-seq ((x seq type) &body body)
  "BODY with the slot X of each element of SEQ, an IEnumerable<TYPE>; what a step makes is pinned for that step"
  (let ((e (gensym "E")) (ty (gensym "TYPE")) (more (gensym "MORE")))
    `(let* ((,ty ,type) (,e (chk (seq-start cpu ,seq ,ty))) (,more 1))
       (declare (type u32 ,ty ,e ,more))
       (loop while (= ,more 1) do
         (with-pins
           (setq ,more (chk (seq-next cpu ,e)))
           (when (= ,more 1)
             (let ((,x (chk (seq-current cpu ,e ,ty))))
               (declare (type u64 ,x) (ignorable ,x))
               ;; a struct or an object that only the enumerator gave
               (when (or (ref-type-p ,ty) (struct-type-p ,ty)) (gc-pin (wrap 32 ,x)))
               ,@body))))
       nil)))

(defhelper span-of ((type u32) (at u32) (n u32)) u32
  "the Span or ReadOnlySpan of the closed TYPE over N elements at AT"
  (let ((o (chk (new-obj cpu type))))
    (wr-ref (+ o (foff-of type 0)) at)
    (wr32 (+ o (foff-of type 1)) n)
    o))

;;; ---- the enumerator of an array, or of a String's characters ----------------------------------------------------

(defhelper array-enumerator ((elem u32) (array u32)) u32
  (let ((e (chk (new-obj cpu (chk (instance "System.ArrayEnumerator`1" elem))))))
    (set-ref e "System.ArrayEnumerator`1" "_array" array)
    (set-i4 e "System.ArrayEnumerator`1" "_index" -1)
    e))
(defclr-method "System.ArrayEnumerator`1" "MoveNext" () :bool (:virtual)
  (let ((i (+ 1 (get-i4 this "System.ArrayEnumerator`1" "_index"))) (n (len-of (get-ref this "System.ArrayEnumerator`1" "_array"))))
    (declare (type s64 i) (type u32 n))
    (if (< i n)
        (progn (set-i4 this "System.ArrayEnumerator`1" "_index" i) 1)
        (progn (set-i4 this "System.ArrayEnumerator`1" "_index" n) 0))))
(defhelper array-current ((e u32) (type u32)) u64
  (let ((a (get-ref e "System.ArrayEnumerator`1" "_array")) (i (get-i4 e "System.ArrayEnumerator`1" "_index")))
    (declare (type u32 a) (type s32 i))
    (when (or (< i 0) (>= i (len-of a))) (throw-new :invalid-op "Enumeration has either not started or has already finished."))
    (load-value cpu (w+ a (array-data (type-of a)) (* i (value-bytes type))) type)))
(defclr-method "System.ArrayEnumerator`1" "get_Current" () (:var 0) (:virtual) (array-current cpu this (targ 0)))
(defclr-method "System.ArrayEnumerator`1" "get_Current" () :object (:virtual (:impl "System.Collections.IEnumerator"))
  (box-value cpu (targ 0) (chk (array-current cpu this (targ 0)))))
(defclr-method "System.ArrayEnumerator`1" "Reset" () :void (:virtual) (set-i4 this "System.ArrayEnumerator`1" "_index" -1))
(defclr-method "System.ArrayEnumerator`1" "Dispose" () :void (:virtual) 0)
