;;;; dict.lisp - Dictionary, its views and enumerators, KeyValuePair, HashSet, and the enumerators of Stack and Queue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Chained hashing (D. E. Knuth, "The Art of Computer Programming", volume 3, 2nd edition, Addison-Wesley 1998, 6.4):
;;;; the entries lie in rows in the order that they came, each with the next of its chain. _buckets has the first entry
;;;; of a chain, _next an entry's successor, both as a number + 1 with 0 for none; _next of a free entry is
;;;; -1 - (the next free one, as a number + 1).

(in-package :os.clr)

(defmacro d-ref (d field) `(get-ref ,d "System.Collections.Generic.Dictionary`2" ,field))
(defmacro set-d-ref (d field v) `(set-ref ,d "System.Collections.Generic.Dictionary`2" ,field ,v))
(defmacro d-i4 (d field) `(get-i4 ,d "System.Collections.Generic.Dictionary`2" ,field))
(defmacro set-d-i4 (d field v) `(set-i4 ,d "System.Collections.Generic.Dictionary`2" ,field ,v))
(defmacro word-at (array i) `(rd32 (elem-at ,array ,i 4)))
(defmacro set-word-at (array i v) `(wr32 (elem-at ,array ,i 4) (wrap 32 ,v)))
(defmacro d-touch (d) `(set-d-i4 ,d "_version" (+ 1 (d-i4 ,d "_version"))))
(defmacro d-size (d) `(- (d-i4 ,d "_count") (d-i4 ,d "_freeCount")))

(defhelper dict-find ((d u32) (kt u32) (key u64)) s32
  "the entry of KEY, or -1"
  (lets ((buckets u32 (d-ref d "_buckets")) (by u32 (d-ref d "_comparer")) (h u32 0) (i u32 0) (size u32 (value-bytes kt)) (same u32 0))
    (when (or (= buckets 0) (= (len-of buckets) 0)) (ret -1))
    (setq h (chk (comparer-hash cpu by kt key))
          i (word-at buckets (rem h (len-of buckets))))
    (loop while (/= i 0) do
      (when (= (word-at (d-ref d "_hashes") (- i 1)) h)
        (with-pins
          (setq same (chk (comparer-equal cpu by kt (chk (load-value cpu (elem-at (d-ref d "_keys") (- i 1) size) kt)) key))))
        (when (= same 1) (ret (wrap 31 (- i 1)))))
      (setq i (word-at (d-ref d "_next") (- i 1))))
    -1))

(defhelper dict-room ((d u32) (kt u32) (vt u32) (n u32)) u32
  "room for N entries, all chained anew"
  (lets ((count u32 (wrap 32 (d-i4 d "_count"))) (i4 u32 (type-rec "System.Int32")) (buckets u32 (chk (new-array cpu i4 n)))
         (hashes u32 (chk (new-array cpu i4 n))) (next u32 (chk (new-array cpu i4 n))) (keys u32 (chk (new-array cpu kt n)))
         (vals u32 (chk (new-array cpu vt n))))
    (when (> count 0)
      (copy-bytes (row-of hashes) (row-of (d-ref d "_hashes")) (* 4 count))
      (copy-bytes (row-of next) (row-of (d-ref d "_next")) (* 4 count))
      (copy-bytes (row-of keys) (row-of (d-ref d "_keys")) (* count (value-bytes kt)))
      (copy-bytes (row-of vals) (row-of (d-ref d "_values")) (* count (value-bytes vt))))
    (dotimes (e count)
      (when (>= (sext 32 (word-at next e)) 0)
        (let ((b (rem (word-at hashes e) n)))
          (declare (type u32 b))
          (set-word-at next e (word-at buckets b))
          (set-word-at buckets b (+ e 1)))))
    (set-d-ref d "_buckets" buckets) (set-d-ref d "_hashes" hashes) (set-d-ref d "_next" next)
    (set-d-ref d "_keys" keys) (set-d-ref d "_values" vals)
    0))

(defhelper dict-put ((d u32) (kt u32) (vt u32) (key u64) (value u64) (replace u32)) u32
  "KEY with VALUE -> 1 when the key is new; else 0, its value changed when REPLACE is 1"
  (lets ((at s32 (chk (dict-find cpu d kt key))) (e u32 0) (h u32 0) (b u32 0))
    (when (>= at 0)
      (when (= replace 1)
        (store-value (elem-at (d-ref d "_values") at (value-bytes vt)) vt value)
        (d-touch d))
      (ret 0))
    (setq h (chk (comparer-hash cpu (d-ref d "_comparer") kt key)))
    (if (> (d-i4 d "_freeCount") 0)
        (progn
          (setq e (wrap 32 (- (d-i4 d "_free") 1)))
          (set-d-i4 d "_free" (- -1 (sext 32 (word-at (d-ref d "_next") e))))
          (set-d-i4 d "_freeCount" (- (d-i4 d "_freeCount") 1)))
        (progn
          (setq e (wrap 32 (d-i4 d "_count")))
          (when (or (= (d-ref d "_keys") 0) (>= e (len-of (d-ref d "_keys"))))
            (chk (dict-room cpu d kt vt (max 4 (* 2 e)))))
          (set-d-i4 d "_count" (+ e 1))))
    (setq b (rem h (len-of (d-ref d "_buckets"))))
    (set-word-at (d-ref d "_hashes") e h)
    (set-word-at (d-ref d "_next") e (word-at (d-ref d "_buckets") b))
    (set-word-at (d-ref d "_buckets") b (+ e 1))
    (store-value (elem-at (d-ref d "_keys") e (value-bytes kt)) kt key)
    (store-value (elem-at (d-ref d "_values") e (value-bytes vt)) vt value)
    (d-touch d)
    1))

(defhelper dict-remove ((d u32) (kt u32) (vt u32) (key u64)) u32
  "-> 1 when KEY was there"
  (lets ((at s32 (chk (dict-find cpu d kt key))) (e u32 0) (b u32 0) (i u32 0) (next u32 (d-ref d "_next")) (buckets u32 (d-ref d "_buckets")))
    (when (< at 0) (ret 0))
    (setq e (wrap 32 at) b (rem (word-at (d-ref d "_hashes") e) (len-of buckets)) i (word-at buckets b))
    (if (= i (+ e 1))
        (set-word-at buckets b (word-at next e))
        (progn
          (loop while (/= (word-at next (- i 1)) (+ e 1)) do (setq i (word-at next (- i 1))))
          (set-word-at next (- i 1) (word-at next e))))
    (set-word-at next e (- -1 (d-i4 d "_free")))
    (set-d-i4 d "_free" (+ e 1))
    (set-d-i4 d "_freeCount" (+ 1 (d-i4 d "_freeCount")))
    (row-clear (elem-at (d-ref d "_keys") e (value-bytes kt)) (value-bytes kt))
    (row-clear (elem-at (d-ref d "_values") e (value-bytes vt)) (value-bytes vt))
    (d-touch d)
    1))

(defun dict-clear (d)
  (declare (type u32 d))
  (set-d-ref d "_buckets" 0) (set-d-ref d "_hashes" 0) (set-d-ref d "_next" 0) (set-d-ref d "_keys" 0) (set-d-ref d "_values" 0)
  (set-d-i4 d "_count" 0) (set-d-i4 d "_free" 0) (set-d-i4 d "_freeCount" 0)
  (d-touch d)
  nil)

(defun dict-next (d i)
  "the first entry in use from I on, or -1"
  (declare (type u32 d i))
  (loop while (< i (d-i4 d "_count")) do
    (when (>= (sext 32 (word-at (d-ref d "_next") i)) 0) (return-from dict-next (wrap 31 i)))
    (inc i))
  -1)

(defmacro do-dict ((e d) &body body)
  "BODY with the number E of each entry of D"
  (let ((at (gensym "AT")))
    `(let ((,at (dict-next ,d 0)))
       (declare (type s32 ,at))
       (loop while (>= ,at 0) do
         (let ((,e (wrap 32 ,at)))
           (declare (type u32 ,e))
           ,@body
           (setq ,at (dict-next ,d (+ ,e 1)))))
       nil)))

(defhelper dict-column ((d u32) (type u32) (which u32) (e u32)) u64
  "the key (WHICH 0) or the value (1) of entry E"
  (load-value cpu (elem-at (if (= which 0) (d-ref d "_keys") (d-ref d "_values")) e (value-bytes type)) type))

(defhelper pair-new ((kt u32) (vt u32) (k-at u32) (v-at u32)) u32
  "a KeyValuePair of the key and the value stored at K-AT and V-AT"
  (let* ((type (chk (instance "System.Collections.Generic.KeyValuePair`2" kt vt))) (p (chk (new-obj cpu type))))
    (declare (type u32 type p))
    (copy-bytes (+ p (foff-of type 0)) k-at (value-bytes kt))
    (copy-bytes (+ p (foff-of type 1)) v-at (value-bytes vt))
    p))
(defhelper dict-pair ((d u32) (kt u32) (vt u32) (e u32)) u32
  (pair-new cpu kt vt (elem-at (d-ref d "_keys") e (value-bytes kt)) (elem-at (d-ref d "_values") e (value-bytes vt))))

(defhelper check-key ((kt u32) (key u64)) u32
  (when (and (ref-type-p kt) (= key 0)) (throw-new :argument-null))
  0)
(defhelper check-copy ((array u32) (index s32) (n u32)) u32
  (when (= array 0) (throw-new :argument-null))
  (when (< index 0) (throw-new :range))
  (when (> (+ index n) (len-of array)) (throw-new :argument "Destination array is not long enough to copy all the items in the collection."))
  0)

;;; ---- KeyValuePair -----------------------------------------------------------------------------------------------

(defmacro pair-at (i) `(w+ this (w- (foff-of (owner) ,i) +obj-header+)))
(defclr-method "System.Collections.Generic.KeyValuePair`2" ".ctor" ((key (:var 0)) (value (:var 1))) :void ()
  (store-value (pair-at 0) (targ 0) key)
  (store-value (pair-at 1) (targ 1) value))
(defclr-method "System.Collections.Generic.KeyValuePair`2" "get_Key" () (:var 0) () (load-value cpu (pair-at 0) (targ 0)))
(defclr-method "System.Collections.Generic.KeyValuePair`2" "get_Value" () (:var 1) () (load-value cpu (pair-at 1) (targ 1)))
(defclr-method "System.Collections.Generic.KeyValuePair`2" "Deconstruct" ((key (:ref (:var 0))) (value (:ref (:var 1)))) :void ()
  (copy-bytes key (pair-at 0) (value-bytes (targ 0)))
  (copy-bytes value (pair-at 1) (value-bytes (targ 1))))
(defclr-method "System.Collections.Generic.KeyValuePair`2" "ToString" () :string (:virtual)
  (let ((sb (chk (sb-new cpu))))
    (declare (type u32 sb))
    (chk (sb-char cpu sb 91))
    (chk (sb-str cpu sb (chk (to-string cpu (chk (box-value cpu (targ 0) (chk (load-value cpu (pair-at 0) (targ 0)))))))))
    (chk (sb-lit sb ", "))
    (chk (sb-str cpu sb (chk (to-string cpu (chk (box-value cpu (targ 1) (chk (load-value cpu (pair-at 1) (targ 1)))))))))
    (chk (sb-char cpu sb 93))
    (sb-string cpu sb)))

;;; ---- Dictionary -------------------------------------------------------------------------------------------------

(defmacro defclr-dict (name args ret opts &body body)
  `(defclr-method "System.Collections.Generic.Dictionary`2" ,name ,args ,ret ,opts ,@body))

(defhelper dict-add ((d u32) (kt u32) (vt u32) (key u64) (value u64)) u32
  (chk (check-key cpu kt key))
  (when (= (chk (dict-put cpu d kt vt key value 0)) 0)
    (throw-new :argument "An item with the same key has already been added."))
  0)
(defhelper dict-copy ((d u32) (kt u32) (vt u32) (from u32)) u32
  "the entries of the Dictionary FROM added to D"
  (when (= from 0) (throw-new :argument-null))
  (do-dict (e from)
    (with-pins
      (chk (dict-put cpu d kt vt (chk (dict-column cpu from kt 0 e)) (chk (dict-column cpu from vt 1 e)) 1))))
  0)

(defclr-dict ".ctor" () :void () 0)
(defclr-dict ".ctor" ((capacity :i4)) :void ()
  (when (< capacity 0) (throw-new :range))
  (when (> capacity 0) (chk (dict-room cpu this (targ 0) (targ 1) (wrap 32 capacity)))))
(defclr-dict ".ctor" ((comparer (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)))) :void () (set-d-ref this "_comparer" comparer))
(defclr-dict ".ctor" ((capacity :i4) (comparer (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)))) :void ()
  (when (< capacity 0) (throw-new :range))
  (set-d-ref this "_comparer" comparer)
  (when (> capacity 0) (chk (dict-room cpu this (targ 0) (targ 1) (wrap 32 capacity)))))
(defclr-dict ".ctor" ((dictionary (:inst "System.Collections.Generic.IDictionary`2" (:var 0) (:var 1)))) :void ()
  (when (= dictionary 0) (throw-new :argument-null))
  (let* ((pair (chk (instance "System.Collections.Generic.KeyValuePair`2" (targ 0) (targ 1)))) (kt (targ 0)) (vt (targ 1)))
    (declare (type u32 pair kt vt))
    (do-seq (x dictionary pair)
      (chk (dict-add cpu this kt vt (chk (load-value cpu (w+ x (foff-of pair 0)) kt)) (chk (load-value cpu (w+ x (foff-of pair 1)) vt)))))))
(defclr-dict "get_Count" () :i4 (:virtual) (d-size this))
(defclr-dict "get_Comparer" () (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)) ()
  (if (= (d-ref this "_comparer") 0)
      (new-obj cpu (chk (instance "System.Collections.Generic.EqualityComparer`1" (targ 0))))
      (d-ref this "_comparer")))
(defclr-dict "get_Item" ((key (:var 0))) (:var 1) (:virtual)
  (chk (check-key cpu (targ 0) key))
  (let ((e (chk (dict-find cpu this (targ 0) key))))
    (declare (type s32 e))
    (when (< e 0) (throw-new :key))
    (dict-column cpu this (targ 1) 1 (wrap 32 e))))
(defclr-dict "set_Item" ((key (:var 0)) (value (:var 1))) :void (:virtual)
  (chk (check-key cpu (targ 0) key))
  (chk (dict-put cpu this (targ 0) (targ 1) key value 1)))
(defclr-dict "Add" ((key (:var 0)) (value (:var 1))) :void (:virtual) (chk (dict-add cpu this (targ 0) (targ 1) key value)))
(defclr-dict "TryAdd" ((key (:var 0)) (value (:var 1))) :bool ()
  (chk (check-key cpu (targ 0) key))
  (dict-put cpu this (targ 0) (targ 1) key value 0))
(defclr-dict "ContainsKey" ((key (:var 0))) :bool (:virtual)
  (chk (check-key cpu (targ 0) key))
  (if (< (chk (dict-find cpu this (targ 0) key)) 0) 0 1))
(defclr-dict "ContainsValue" ((value (:var 1))) :bool ()
  (let ((vt (targ 1)) (hit 0))
    (declare (type u32 vt hit))
    (do-dict (e this)
      (with-pins (setq hit (chk (equal-slots cpu vt value (chk (dict-column cpu this vt 1 e))))))
      (when (= hit 1) (ret 1)))
    0))
(defclr-dict "TryGetValue" ((key (:var 0)) (value (:ref (:var 1)))) :bool (:virtual)
  (chk (check-key cpu (targ 0) key))
  (let ((e (chk (dict-find cpu this (targ 0) key))) (size (value-bytes (targ 1))))
    (declare (type s32 e) (type u32 size))
    (if (< e 0)
        (progn (row-clear value size) 0)
        (progn (copy-bytes value (elem-at (d-ref this "_values") e size) size) 1))))
(defclr-dict "Remove" ((key (:var 0))) :bool (:virtual)
  (chk (check-key cpu (targ 0) key))
  (dict-remove cpu this (targ 0) (targ 1) key))
(defclr-dict "Remove" ((key (:var 0)) (value (:ref (:var 1)))) :bool ()
  (chk (check-key cpu (targ 0) key))
  (let ((e (chk (dict-find cpu this (targ 0) key))) (size (value-bytes (targ 1))))
    (declare (type s32 e) (type u32 size))
    (if (< e 0)
        (progn (row-clear value size) 0)
        (progn (copy-bytes value (elem-at (d-ref this "_values") e size) size)
               (dict-remove cpu this (targ 0) (targ 1) key)))))
(defclr-dict "Clear" () :void (:virtual) (dict-clear this))
(defclr-dict "EnsureCapacity" ((capacity :i4)) :i4 ()
  (when (< capacity 0) (throw-new :range))
  (let ((have (if (= (d-ref this "_keys") 0) 0 (len-of (d-ref this "_keys")))))
    (declare (type u32 have))
    (if (>= have capacity)
        have
        (progn (chk (dict-room cpu this (targ 0) (targ 1) (wrap 32 capacity))) capacity))))

;; ICollection<KeyValuePair<K, V>>
(defmacro defclr-dict-pairs (&rest methods)
  (let ((iface '(:inst "System.Collections.Generic.ICollection`1" (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))))
    `(progn ,@(loop for (name args ret . body) in methods
                    collect `(defclr-dict ,name ,args ,ret (:virtual (:impl ,iface)) ,@body)))))
(defmacro item-key () '(chk (load-value cpu (w+ item (foff-of (type-of item) 0)) (targ 0))))
(defmacro item-value () '(chk (load-value cpu (w+ item (foff-of (type-of item) 1)) (targ 1))))
(defhelper dict-has-pair ((d u32) (kt u32) (vt u32) (key u64) (value u64)) u32
  (let ((e (chk (dict-find cpu d kt key))))
    (declare (type s32 e))
    (if (< e 0) 0 (equal-slots cpu vt value (chk (dict-column cpu d vt 1 (wrap 32 e)))))))
(defclr-dict-pairs
  ("get_IsReadOnly" () :bool 0)
  ("Add" ((item (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))) :void
         (chk (dict-add cpu this (targ 0) (targ 1) (item-key) (item-value))))
  ("Contains" ((item (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))) :bool
              (dict-has-pair cpu this (targ 0) (targ 1) (item-key) (item-value)))
  ("Remove" ((item (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))) :bool
            (if (= (chk (dict-has-pair cpu this (targ 0) (targ 1) (item-key) (item-value))) 0)
                0
                (dict-remove cpu this (targ 0) (targ 1) (item-key))))
  ("CopyTo" ((array (:array (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))) (index :i4)) :void
            (chk (check-copy cpu array index (wrap 32 (d-size this))))
            (let ((i (wrap 32 index)) (type (elem-of array)))
              (declare (type u32 i type))
              (do-dict (e this)
                (with-pins (store-value (elem-at array i (value-bytes type)) type (chk (dict-pair cpu this (targ 0) (targ 1) e))))
                (inc i)))))

;;; the three enumerators and the two views: a struct of the dictionary, the next entry, the version and the entry at

(defmacro de-at (i) "field I of the enumerator at work: 0 the dictionary, 1 the next entry, 2 the version, 3 the entry"
  `(w+ this (w- (foff-of (owner) ,i) +obj-header+)))
(defhelper dict-enumerator ((d u32) (type u32)) u32
  (when (= d 0) (throw-new :null))
  (let ((o (chk (new-obj cpu type))))
    (wr-ref (+ o (foff-of type 0)) d)
    (wr32 (+ o (foff-of type 2)) (wrap 32 (d-i4 d "_version")))
    (wr32 (+ o (foff-of type 3)) #xFFFFFFFF)
    o))
(defhelper dict-step ((d u32) (index-at u32) (version u32) (at-at u32)) u32
  "MoveNext of an enumerator of D whose index is at INDEX-AT"
  (when (= d 0) (throw-new :null))
  (when (/= version (wrap 32 (d-i4 d "_version")))
    (throw-new :invalid-op "Collection was modified; enumeration operation may not execute."))
  (let ((e (dict-next d (rd32 index-at))))
    (declare (type s32 e))
    (wr32 at-at (wrap 32 e))
    (if (< e 0)
        (progn (wr32 index-at (wrap 32 (d-i4 d "_count"))) 0)
        (progn (wr32 index-at (+ e 1)) 1))))
(defhelper dict-here ((d u32) (kt u32) (vt u32) (e u32) (what u32)) u64
  "Current: the key (WHAT 0), the value (1) or the pair (2) of entry E; before the first one, the type's default"
  (let ((type (case what (0 kt) (1 vt) (t (chk (instance "System.Collections.Generic.KeyValuePair`2" kt vt))))))
    (declare (type u32 type))
    (cond ((= e #xFFFFFFFF) (default-value cpu type))
          ((= what 2) (dict-pair cpu d kt vt e))
          (t (dict-column cpu d type what e)))))

(defmacro defclr-dict-enumerators (&rest rows)
  "(type, what its Current is, WHAT of DICT-HERE)"
  `(progn
     ,@(loop for (name current what) in rows
             append
             `((defclr-method ,name "MoveNext" () :bool (:virtual)
                 (dict-step cpu (rd-ref (de-at 0)) (de-at 1) (rd32 (de-at 2)) (de-at 3)))
               (defclr-method ,name "get_Current" () ,current (:virtual)
                 (dict-here cpu (rd-ref (de-at 0)) (targ 0) (targ 1) (rd32 (de-at 3)) ,what))
               (defclr-method ,name "get_Current" () :object (:virtual (:impl "System.Collections.IEnumerator"))
                 (let ((x (chk (dict-here cpu (rd-ref (de-at 0)) (targ 0) (targ 1) (rd32 (de-at 3)) ,what))))
                   (declare (type u64 x))
                   ,(if (= what 2) '(wrap 32 x) `(box-value cpu (targ ,what) x))))
               (defclr-method ,name "Reset" () :void (:virtual) (wr32 (de-at 1) 0) (wr32 (de-at 3) #xFFFFFFFF))
               (defclr-method ,name "Dispose" () :void (:virtual) 0)))))
(defclr-dict-enumerators
  ("System.Collections.Generic.Dictionary`2+Enumerator" (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)) 2)
  ("System.Collections.Generic.Dictionary`2+KeyCollection+Enumerator" (:var 0) 0)
  ("System.Collections.Generic.Dictionary`2+ValueCollection+Enumerator" (:var 1) 1))

(defmacro new-enumerator (name d) `(dict-enumerator cpu ,d (chk (instance ,name (targ 0) (targ 1)))))
(defclr-dict "GetEnumerator" () (:inst "System.Collections.Generic.Dictionary`2+Enumerator" (:var 0) (:var 1)) ()
  (new-enumerator "System.Collections.Generic.Dictionary`2+Enumerator" this))
(defclr-dict "GetEnumerator" ()
    (:inst "System.Collections.Generic.IEnumerator`1" (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))
    (:virtual (:impl (:inst "System.Collections.Generic.IEnumerable`1" (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))))
  (new-enumerator "System.Collections.Generic.Dictionary`2+Enumerator" this))
(defclr-dict "GetEnumerator" () "System.Collections.IEnumerator" (:virtual (:impl "System.Collections.IEnumerable"))
  (new-enumerator "System.Collections.Generic.Dictionary`2+Enumerator" this))

(defhelper dict-view ((d u32) (type u32)) u32
  (let ((v (chk (new-obj cpu type)))) (wr-ref (+ v (foff-of type 0)) d) v))
(defmacro defclr-dict-views ()
  `(progn
     ,@(loop for (get view i both) in '(("get_Keys" "System.Collections.Generic.Dictionary`2+KeyCollection" 0 "System.Collections.Generic.ICollection`1")
                                        ("get_Values" "System.Collections.Generic.Dictionary`2+ValueCollection" 1 "System.Collections.Generic.ICollection`1"))
             for enum = (concatenate 'string view "+Enumerator")
             for elem = (list :var i)
             append
             `((defclr-dict ,get () (:inst ,view (:var 0) (:var 1)) () (dict-view cpu this (chk (instance ,view (targ 0) (targ 1)))))
               (defclr-dict ,get () (:inst ,both ,elem) (:virtual (:impl (:inst "System.Collections.Generic.IDictionary`2" (:var 0) (:var 1))))
                 (dict-view cpu this (chk (instance ,view (targ 0) (targ 1)))))
               (defclr-dict ,get () (:inst "System.Collections.Generic.IEnumerable`1" ,elem)
                 (:virtual (:impl (:inst "System.Collections.Generic.IReadOnlyDictionary`2" (:var 0) (:var 1))))
                 (dict-view cpu this (chk (instance ,view (targ 0) (targ 1)))))
               (defclr-method ,view ".ctor" ((dictionary (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1)))) :void ()
                 (when (= dictionary 0) (throw-new :argument-null))
                 (set-ref this ,view "_dictionary" dictionary))
               (defclr-method ,view "get_Count" () :i4 (:virtual) (d-size (get-ref this ,view "_dictionary")))
               (defclr-method ,view "get_IsReadOnly" () :bool (:virtual) 1)
               (defclr-method ,view "GetEnumerator" () (:inst ,enum (:var 0) (:var 1)) () (new-enumerator ,enum (get-ref this ,view "_dictionary")))
               (defclr-method ,view "GetEnumerator" () (:inst "System.Collections.Generic.IEnumerator`1" ,elem)
                 (:virtual (:impl (:inst "System.Collections.Generic.IEnumerable`1" ,elem)))
                 (new-enumerator ,enum (get-ref this ,view "_dictionary")))
               (defclr-method ,view "GetEnumerator" () "System.Collections.IEnumerator" (:virtual (:impl "System.Collections.IEnumerable"))
                 (new-enumerator ,enum (get-ref this ,view "_dictionary")))
               (defclr-method ,view "Contains" ((item ,elem)) :bool (:virtual)
                 ,(if (= i 0)
                      '(if (< (chk (dict-find cpu (get-ref this "System.Collections.Generic.Dictionary`2+KeyCollection" "_dictionary") (targ 0) item)) 0) 0 1)
                      '(let ((d (get-ref this "System.Collections.Generic.Dictionary`2+ValueCollection" "_dictionary")) (hit 0))
                        (declare (type u32 d hit))
                        (do-dict (e d)
                          (with-pins (setq hit (chk (equal-slots cpu (targ 1) item (chk (dict-column cpu d (targ 1) 1 e))))))
                          (when (= hit 1) (ret 1)))
                        0)))
               (defclr-method ,view "CopyTo" ((array (:array ,elem)) (index :i4)) :void (:virtual)
                 (let ((d (get-ref this ,view "_dictionary")) (i (wrap 32 index)) (size (value-bytes (targ ,i))))
                   (declare (type u32 d i size))
                   (chk (check-copy cpu array index (wrap 32 (d-size d))))
                   (do-dict (e d)
                     (copy-bytes (elem-at array i size) (elem-at (d-ref d ,(if (= i 0) "_keys" "_values")) e size) size)
                     (inc i))))
               ,@(loop for (name args ret) in `(("Add" ((item ,elem)) :void) ("Clear" () :void) ("Remove" ((item ,elem)) :bool))
                       collect `(defclr-method ,view ,name ,args ,ret (:virtual (:impl (:inst "System.Collections.Generic.ICollection`1" ,elem)))
                                  (throw-new :not-supported "Mutating a key collection derived from a dictionary is not allowed.")))))))
(defclr-dict-views)

;;; ---- HashSet: the keys of a Dictionary<T, bool> -----------------------------------------------------------------

(defmacro defclr-set (name args ret opts &body body)
  `(defclr-method "System.Collections.Generic.HashSet`1" ,name ,args ,ret ,opts ,@body))
(defmacro set-dict (&optional (set 'this)) `(get-ref ,set "System.Collections.Generic.HashSet`1" "_d"))
(defmacro bool-type () '(type-rec "System.Boolean"))
(defhelper set-ready ((set u32) (type u32) (comparer u32)) u32
  (let ((d (chk (new-obj cpu (chk (instance "System.Collections.Generic.Dictionary`2" type (bool-type)))))))
    (set-d-ref d "_comparer" comparer)
    (set-ref set "System.Collections.Generic.HashSet`1" "_d" d)
    d))
(defhelper set-add-all ((d u32) (type u32) (seq u32)) u32
  (do-seq (x seq type) (chk (dict-put cpu d type (bool-type) x 1 0)))
  0)
(defhelper set-of ((seq u32) (type u32) (comparer u32)) u32
  "a Dictionary whose keys are the elements of SEQ"
  (let ((d (chk (new-obj cpu (chk (instance "System.Collections.Generic.Dictionary`2" type (bool-type)))))))
    (declare (type u32 d))
    (set-d-ref d "_comparer" comparer)
    (chk (set-add-all cpu d type seq))
    d))
(defhelper set-within ((a u32) (b u32) (type u32)) u32
  "1 when every key of A is one of B"
  (let ((at -1))
    (declare (type s32 at))
    (do-dict (e a)
      (with-pins (setq at (chk (dict-find cpu b type (chk (dict-column cpu a type 0 e))))))
      (when (< at 0) (ret 0)))
    1))
(defhelper set-keep ((d u32) (other u32) (type u32) (want u32)) u32
  "remove the keys of D that are in OTHER (WANT 0) or are not (1)"
  (let ((in 0))
    (declare (type u32 in))
    (do-dict (e d)
      (with-pins
        (let ((x (chk (dict-column cpu d type 0 e))))
          (declare (type u64 x))
          (setq in (if (< (chk (dict-find cpu other type x)) 0) 0 1))
          (when (/= in want) (chk (dict-remove cpu d type (bool-type) x))))))
    0))

(defclr-set ".ctor" () :void () (chk (set-ready cpu this (targ 0) 0)))
(defclr-set ".ctor" ((comparer (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)))) :void () (chk (set-ready cpu this (targ 0) comparer)))
(defclr-set ".ctor" ((collection (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :void ()
  (chk (set-add-all cpu (chk (set-ready cpu this (targ 0) 0)) (targ 0) collection)))
(defclr-set ".ctor" ((collection (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))
                     (comparer (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)))) :void ()
  (chk (set-add-all cpu (chk (set-ready cpu this (targ 0) comparer)) (targ 0) collection)))
(defclr-set "get_Count" () :i4 (:virtual) (d-size (set-dict)))
(defclr-set "get_IsReadOnly" () :bool (:virtual (:impl (:inst "System.Collections.Generic.ICollection`1" (:var 0)))) 0)
(defclr-set "Add" ((item (:var 0))) :bool () (dict-put cpu (set-dict) (targ 0) (bool-type) item 1 0))
(defclr-set "Add" ((item (:var 0))) :void (:virtual (:impl (:inst "System.Collections.Generic.ICollection`1" (:var 0))))
  (chk (dict-put cpu (set-dict) (targ 0) (bool-type) item 1 0)))
(defclr-set "Contains" ((item (:var 0))) :bool (:virtual) (if (< (chk (dict-find cpu (set-dict) (targ 0) item)) 0) 0 1))
(defclr-set "Remove" ((item (:var 0))) :bool (:virtual) (dict-remove cpu (set-dict) (targ 0) (bool-type) item))
(defclr-set "Clear" () :void (:virtual) (dict-clear (set-dict)))
(defclr-set "CopyTo" ((array (:array (:var 0))) (index :i4)) :void (:virtual)
  (let ((d (set-dict)) (i (wrap 32 index)) (size (value-bytes (targ 0))))
    (declare (type u32 d i size))
    (chk (check-copy cpu array index (wrap 32 (d-size d))))
    (do-dict (e d) (copy-bytes (elem-at array i size) (elem-at (d-ref d "_keys") e size) size) (inc i))))
(defclr-set "UnionWith" ((other (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :void (:virtual)
  (chk (set-add-all cpu (set-dict) (targ 0) other)))
(defclr-set "ExceptWith" ((other (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :void ()
  (chk (set-keep cpu (set-dict) (chk (set-of cpu other (targ 0) (d-ref (set-dict) "_comparer"))) (targ 0) 0)))
(defclr-set "IntersectWith" ((other (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :void ()
  (chk (set-keep cpu (set-dict) (chk (set-of cpu other (targ 0) (d-ref (set-dict) "_comparer"))) (targ 0) 1)))
(defmacro defclr-set-tests (&rest rows)
  "tests of this set, A, against the elements of OTHER, B"
  `(progn ,@(loop for (name test) in rows
                  collect `(defclr-set ,name ((other (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) :bool ()
                             (let* ((a (set-dict)) (type (targ 0)) (b (chk (set-of cpu other type (d-ref a "_comparer")))))
                               (declare (type u32 a b type))
                               ,test)))))
(defclr-set-tests
  ("IsSubsetOf" (set-within cpu a b type))
  ("IsSupersetOf" (set-within cpu b a type))
  ("SetEquals" (if (= (d-size a) (d-size b)) (set-within cpu a b type) 0))
  ("Overlaps" (let ((hit 0))
                (declare (type u32 hit))
                (do-dict (e b)
                  (with-pins (when (>= (chk (dict-find cpu a type (chk (dict-column cpu b type 0 e)))) 0) (setq hit 1)))
                  (when (= hit 1) (ret 1)))
                0)))

;; its enumerator has the fields of the dictionary's
(defmacro set-enumerator-here () '(dict-enumerator cpu (set-dict) (chk (instance "System.Collections.Generic.HashSet`1+Enumerator" (targ 0)))))
(defclr-set "GetEnumerator" () (:inst "System.Collections.Generic.HashSet`1+Enumerator" (:var 0)) () (set-enumerator-here))
(defclr-set "GetEnumerator" () (:inst "System.Collections.Generic.IEnumerator`1" (:var 0))
  (:virtual (:impl (:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))) (set-enumerator-here))
(defclr-set "GetEnumerator" () "System.Collections.IEnumerator" (:virtual (:impl "System.Collections.IEnumerable")) (set-enumerator-here))
(defclr-method "System.Collections.Generic.HashSet`1+Enumerator" "MoveNext" () :bool (:virtual)
  (dict-step cpu (rd-ref (de-at 0)) (de-at 1) (rd32 (de-at 2)) (de-at 3)))
(defclr-method "System.Collections.Generic.HashSet`1+Enumerator" "get_Current" () (:var 0) (:virtual)
  (dict-here cpu (rd-ref (de-at 0)) (targ 0) (bool-type) (rd32 (de-at 3)) 0))
(defclr-method "System.Collections.Generic.HashSet`1+Enumerator" "get_Current" () :object (:virtual (:impl "System.Collections.IEnumerator"))
  (box-value cpu (targ 0) (chk (dict-here cpu (rd-ref (de-at 0)) (targ 0) (bool-type) (rd32 (de-at 3)) 0))))
(defclr-method "System.Collections.Generic.HashSet`1+Enumerator" "Reset" () :void (:virtual) (wr32 (de-at 1) 0) (wr32 (de-at 3) #xFFFFFFFF))
(defclr-method "System.Collections.Generic.HashSet`1+Enumerator" "Dispose" () :void (:virtual) 0)

;;; ---- the struct enumerators of Stack and Queue, over a copy of the elements --------------------------------------

(defmacro defclr-row-enumerators ()
  `(progn
     ,@(loop for (owner stack) in '(("System.Collections.Generic.Stack`1" 1) ("System.Collections.Generic.Queue`1" 0))
             for name = (concatenate 'string owner "+Enumerator")
             append
             `((defclr-method ,owner "GetEnumerator" () (:inst ,name (:var 0)) ()
                 (let* ((a (chk (row-array cpu this (targ 0) ,stack))) (type (chk (instance ,name (targ 0)))) (o (chk (new-obj cpu type))))
                   (declare (type u32 a type o))
                   (wr-ref (+ o (foff-of type 0)) a)
                   (wr32 (+ o (foff-of type 1)) #xFFFFFFFF)
                   o))
               (defclr-method ,name "MoveNext" () :bool (:virtual)
                 (let ((i (w+ (rd32 (de-at 1)) 1)) (n (len-of (rd-ref (de-at 0)))))
                   (declare (type u32 i n))
                   (wr32 (de-at 1) (min i n))
                   (if (< i n) 1 0)))
               (defclr-method ,name "get_Current" () (:var 0) (:virtual)
                 (let ((i (rd32 (de-at 1))) (a (rd-ref (de-at 0))))
                   (declare (type u32 i a))
                   (when (>= i (len-of a)) (throw-new :invalid-op "Enumeration has either not started or has already finished."))
                   (load-value cpu (elem-at a i (value-bytes (targ 0))) (targ 0))))
               (defclr-method ,name "get_Current" () :object (:virtual (:impl "System.Collections.IEnumerator"))
                 (let ((i (rd32 (de-at 1))) (a (rd-ref (de-at 0))))
                   (declare (type u32 i a))
                   (when (>= i (len-of a)) (throw-new :invalid-op "Enumeration has either not started or has already finished."))
                   (box-value cpu (targ 0) (chk (load-value cpu (elem-at a i (value-bytes (targ 0))) (targ 0))))))
               (defclr-method ,name "Reset" () :void (:virtual) (wr32 (de-at 1) #xFFFFFFFF))
               (defclr-method ,name "Dispose" () :void (:virtual) 0)))))
(defclr-row-enumerators)
