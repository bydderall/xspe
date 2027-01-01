;;;; object.lisp - objects: allocation, values in memory, casts, virtual and interface calls, class constructors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The functions of ISA.CIL that are defined again here are what CIL's instructions ask of a class library
;;;; (src/isa/cil/hooks.lisp).

(in-package :os.clr)

;;; ---- exceptions thrown by the runtime ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *exc-kinds*
    '((:argument "System.ArgumentException") (:argument-null "System.ArgumentNullException")
      (:range "System.ArgumentOutOfRangeException") (:arithmetic "System.ArithmeticException")
      (:array-store "System.ArrayTypeMismatchException") (:bounds "System.IndexOutOfRangeException")
      (:cast "System.InvalidCastException") (:div-zero "System.DivideByZeroException")
      (:format "System.FormatException") (:invalid-op "System.InvalidOperationException")
      (:io "System.IO.IOException") (:file "System.IO.FileNotFoundException")
      (:key "System.Collections.Generic.KeyNotFoundException") (:memory "System.OutOfMemoryException")
      (:not-implemented "System.NotImplementedException") (:not-supported "System.NotSupportedException")
      (:null "System.NullReferenceException") (:disposed "System.ObjectDisposedException")
      (:overflow "System.OverflowException") (:platform "System.PlatformNotSupportedException")
      (:rank "System.RankException") (:stack "System.StackOverflowException")
      (:sync "System.Threading.SynchronizationLockException") (:thread-state "System.Threading.ThreadStateException")
      (:type-init "System.TypeInitializationException") (:canceled "System.Threading.Tasks.TaskCanceledException")
      (:aggregate "System.AggregateException") (:type-load "System.TypeLoadException")
      (:missing "System.MissingMethodException") (:program "System.InvalidProgramException")
      (:dll "System.DllNotFoundException") (:entry "System.EntryPointNotFoundException"))
    "a short name for each exception that the library throws")
  (defun exc-name (kind)
    (or (second (assoc kind *exc-kinds*)) (error "os.clr: no exception ~S" kind))))

(defmacro throw-new (kind &optional text)
  "leave the body with a new exception; TEXT is its message, the type's own without one"
  `(progn (throw-type cpu (type-rec ,(exc-name kind)) ,(if text `(lit ,text) 0))
          (return-from body 0)))

(defmacro catch-pending ()
  "the exception on its way, taken out of it -> the object"
  `(let ((x (wrap 32 (cil-exo cpu))))
     (setf (cil-exc cpu) +exc-none+ (cil-exo cpu) 0 (cil-xarg cpu) 0)
     x))

(defun clr-throw-ref (cpu ref)
  "make the exception object REF pending, as the instruction throw does"
  (declare (type cil cpu) (type u32 ref))
  (isa.cil::cil-throw cpu ref)
  nil)

(defun throw-type (cpu type message)
  "make a new exception of TYPE with the String MESSAGE, 0 for none, pending"
  (declare (type cil cpu) (type u32 type message))
  (lets ((o u32 (gc-new cpu type (fld type +typ-size+) 0)))
    (if (= o 0)
        ;; not even room for that: the exception made at the start
        (setq o *oom*)
        (set-ref o "System.Exception" "_message" message))
    (with-pins
      (gc-pin o)
      (note-throw cpu o)
      (clr-throw-ref cpu o)))
  nil)

(defun clr-throw-type (cpu type message) (throw-type cpu type message))

;;; ---- allocation -------------------------------------------------------------------------------------------------

(declaim (type u32 *oom*))
(defparameter *oom* 0 "an OutOfMemoryException made while there was room")

(defhelper new-sized ((type u32) (bytes u64) (len u32)) u32
  "a new object, pinned until the body returns; 0 with an OutOfMemoryException pending"
  (let ((o (gc-new cpu type bytes len)))
    (declare (type u32 o))
    (when (= o 0) (throw-new :memory))
    (gc-pin o)
    o))

(defun new-obj (cpu type)
  (declare (type cil cpu) (type u32 type))
  (new-sized cpu type (fld type +typ-size+) 0))

(defhelper new-array ((elem u32) (n s64)) u32
  "a vector of N elements of ELEM"
  (when (< n 0) (throw-new :overflow))
  (when (> n #x7FFFFFC7) (throw-new :memory "Array dimensions exceeded supported range."))
  (let ((type (clr-array-of cpu elem)))
    (declare (type u32 type))
    (when (= type 0) (throw-new :memory))
    (when (= (fld type +typ-elem-size+) 0) (set-element type elem))
    (new-sized cpu type (+ (array-data type) (* (wrap 32 n) (fld type +typ-elem-size+))) (wrap 32 n))))

(defhelper new-string ((units u32)) u32
  "a String of UNITS characters, to be filled; a 0 follows them"
  (when (> units #x3FFFFFDF) (throw-new :memory))
  (new-sized cpu (type-rec "System.String") (+ 10 (* 2 units)) units))

(defmacro char-at (s i) `(rd16 (+ ,s 8 (* 2 ,i))))
(defmacro set-char-at (s i c) `(wr16 (+ ,s 8 (* 2 ,i)) ,c))

(defhelper clr-string-new ((ea u32) (units u32)) u32
  "a String of the UTF-16 units at EA"
  (let ((s (chk (new-string cpu units))))
    (copy-bytes (+ s 8) ea (* 2 units))
    s))

(defhelper string-of-utf8 ((ea u32) (n u32)) u32
  "a String of the N bytes of UTF-8 at EA; what is no UTF-8 is U+FFFD"
  (let ((s (chk (new-string cpu (utf8-unit-count ea n)))))
    (utf8-decode ea n (w+ s 8))
    s))

;;; ---- a value in memory and in a slot ----------------------------------------------------------------------------

(defun slot-kind-of (type)
  "the kind of a slot that holds a value of TYPE (+K-*+)"
  (declare (type u32 type))
  (if (= type 0)
      +k-i8+
      (let ((k (prim-kind type)))
        (declare (type u32 k))
        (cond ((struct-type-p type) +k-struct+)
              ((= k +et-byref+) +k-byref+)
              ((ref-type-p type) +k-ref+)
              ((or (= k +et-i8+) (= k +et-u8+)) +k-i8+)
              ((= k +et-r4+) +k-r4+)
              ((= k +et-r8+) +k-r8+)
              ((or (= k +et-i+) (= k +et-u+) (= k +et-ptr+) (= k +et-fnptr+)) +k-i+)
              (t +k-i4+)))))

(defhelper load-value ((at u32) (type u32)) u64
  "the slot of the value of TYPE stored at AT; a struct's is a new box"
  (let ((k (prim-kind type)))
    (declare (type u32 k))
    (cond ((struct-type-p type)
           (let ((o (chk (new-obj cpu type))))
             (copy-bytes (+ o +obj-header+) at (- (fld type +typ-size+) +obj-header+))
             o))
          ((ref-type-p type) (rd-ref at))
          ((or (= k +et-boolean+) (= k +et-u1+)) (rd8 at))
          ((= k +et-i1+) (wrap 64 (sext 8 (rd8 at))))
          ((or (= k +et-char+) (= k +et-u2+)) (rd16 at))
          ((= k +et-i2+) (wrap 64 (sext 16 (rd16 at))))
          ((or (= k +et-i4+) (= k +et-u4+)) (wrap 64 (sext 32 (rd32 at))))
          ((= k +et-r4+) (rd32 at))
          ((or (= k +et-i8+) (= k +et-u8+) (= k +et-r8+)) (rd64 at))
          ((= (ptr-bytes) 8) (rd64 at))
          (t (wrap 64 (sext 32 (rd32 at)))))))

(defun store-value (at type x)
  "store the slot X as a value of TYPE at AT"
  (declare (type u32 at type) (type u64 x))
  (cond ((struct-type-p type)
         (if (= x 0)
             (dotimes (i (value-bytes type)) (wr8 (+ at i) 0))
             (copy-bytes at (w+ x +obj-header+) (value-bytes type))))
        ((ref-type-p type) (wr-ref at (wrap 32 x)))
        (t (case (value-bytes type)
             (1 (wr8 at (wrap 8 x)))
             (2 (wr16 at (wrap 16 x)))
             (4 (wr32 at (wrap 32 x)))
             (t (wr64 at x)))))
  nil)

(defmacro elem-at (array i size) `(w+ ,array +obj-header+ (* (wrap 32 ,i) ,size)))

(defhelper box-value ((type u32) (x u64)) u32
  "the object of the slot X of TYPE, as the instruction box gives it (III.4.1): a Nullable without a value is null"
  (cond ((not (flagp (fld type +typ-flags+) +typf-value+)) (wrap 32 x))
        ((flagp (fld type +typ-flags+) +typf-nullable+)
         (let ((v (nth32 (fld type +typ-inst+) 1)) (o (wrap 32 x)))
           (declare (type u32 v o))
           (if (or (= o 0) (= (rd8 (+ o (foff-of type 0))) 0))
               0
               (let ((b (chk (new-obj cpu v))))
                 (copy-bytes (+ b +obj-header+) (+ o (foff-of type 1)) (value-bytes v))
                 b))))
        ;; a slot's box is private; the object must be its own
        (t (let ((b (chk (new-obj cpu type))))
             (store-value (+ b +obj-header+) type x)
             b))))

;;; ---- is a type a type (I.8.7, III.1.8.1.2.3) --------------------------------------------------------------------

(defun reduced-kind (type)
  "the element type of TYPE as an array's element compares it: signed and unsigned are one (I.8.7.1)"
  (declare (type u32 type))
  (let ((k (prim-kind type)))
    (declare (type u32 k))
    (cond ((= k +et-u1+) +et-i1+) ((= k +et-u2+) +et-i2+) ((= k +et-u4+) +et-i4+) ((= k +et-u8+) +et-i8+)
          ((= k +et-u+) +et-i+) ((= k +et-boolean+) +et-boolean+) (t k))))

(defun element-fits-p (from to)
  "T when an array of FROM is an array of TO"
  (declare (type u32 from to))
  (cond ((= from to) t)
        ((or (= from 0) (= to 0)) nil)
        ((and (ref-type-p from) (ref-type-p to)) (= (type-fits from to) 1))
        ((or (ref-type-p from) (ref-type-p to) (struct-type-p from) (struct-type-p to)) nil)
        (t (= (reduced-kind from) (reduced-kind to)))))

(defun args-fit-p (from to array)
  "T when the instances FROM and TO of one open type differ only as variance allows (II.9.11), or, for an ARRAY's
interface, as its elements do"
  (declare (type u32 from to array))
  (let ((open (open-of to)) (a (fld from +typ-inst+)) (b (fld to +typ-inst+)))
    (declare (type u32 open a b))
    (when (or (= open 0) (/= open (open-of from))) (return-from args-fit-p nil))
    (let ((var (ash (fld open +typh-arity+) -8)))
      (declare (type u32 var))
      (dotimes (k (rd32 b))
        (let ((x (nth32 a (+ k 1))) (y (nth32 b (+ k 1))))
          (declare (type u32 x y))
          (unless (or (= x y)
                      (and (= array 1) (element-fits-p x y))
                      (and (= (bit-at var k) 1) (ref-type-p x) (ref-type-p y) (= (type-fits x y) 1))
                      (and (= (bit-at var (+ k 8)) 1) (ref-type-p x) (ref-type-p y) (= (type-fits y x) 1)))
            (return-from args-fit-p nil)))))
    t))

(defun iface-entry (type iface)
  "the address of TYPE's pair for the interface IFACE, one that variance allows when it has not that very one, or 0"
  (declare (type u32 type iface))
  (lets ((at u32 type) (array u32 (if (flagp (fld type +typ-flags+) +typf-array+) 1 0)))
    (loop while (/= at 0) do
      (let ((t0 (fld at +typ-ifaces+)))
        (declare (type u32 t0))
        (dotimes (k (fld at +typ-n-ifaces+))
          (when (= (nth32 t0 (* 2 k)) iface) (return-from iface-entry (w+ t0 (* 8 k))))))
      (setq at (fld at +typ-parent+)))
    (when (/= (open-of iface) 0)
      (setq at type)
      (loop while (/= at 0) do
        (let ((t0 (fld at +typ-ifaces+)))
          (declare (type u32 t0))
          (dotimes (k (fld at +typ-n-ifaces+))
            (when (args-fit-p (nth32 t0 (* 2 k)) iface array) (return-from iface-entry (w+ t0 (* 8 k))))))
        (setq at (fld at +typ-parent+))))
    0))

(defun type-fits (from to)
  "1 when an object of FROM is an instance of TO"
  (declare (type u32 from to))
  (when (or (= from to) (= to (type-rec "System.Object"))) (return-from type-fits 1))
  (lets ((ff u32 (fld from +typ-flags+)) (tf u32 (fld to +typ-flags+)) (at u32 from))
    (cond ((flagp tf +typf-interface+) (if (= (iface-entry from to) 0) 0 1))
          ((flagp tf +typf-nullable+) (if (= from (nth32 (fld to +typ-inst+) 1)) 1 0))
          ((flagp tf +typf-array+)
           (if (and (flagp ff +typf-array+) (= (fld from +typ-kind+) (fld to +typ-kind+))
                    (= (array-data from) (array-data to)) (element-fits-p (fld from +typ-elem+) (fld to +typ-elem+)))
               1 0))
          ((and (flagp tf +typf-delegate+) (args-fit-p from to 0)) 1)
          (t (loop while (/= at 0) do
               (when (= at to) (return-from type-fits 1))
               (setq at (fld at +typ-parent+)))
             0))))

(defun isa.cil::cil-cast-p (cpu obj type)
  (declare (type cil cpu) (type u64 obj) (type u32 type) (ignore cpu))
  (type-fits (type-of (wrap 32 obj)) type))

(defun isa.cil::cil-array-type (cpu elem)
  (declare (type cil cpu) (type u32 elem))
  (let ((type (clr-array-of cpu elem)))
    (declare (type u32 type))
    (when (= type 0) (throw-type cpu (type-rec "System.OutOfMemoryException") 0))
    (when (and (/= type 0) (= (fld type +typ-elem-size+) 0)) (set-element type elem))
    type))

(defun isa.cil::cil-alloc-object (cpu type bytes len)
  (declare (type cil cpu) (type u32 type len) (type u64 bytes))
  (let ((o (gc-new cpu type bytes len)))
    (declare (type u32 o))
    (when (= o 0) (throw-type cpu (type-rec "System.OutOfMemoryException") 0))
    o))

;;; ---- virtual calls (I.12.4.1.3, III.4.2) ------------------------------------------------------------------------

(defun find-virtual (cpu type mth)
  "the method that a virtual call of MTH on an object of TYPE runs, or 0"
  (declare (type cil cpu) (type u32 type mth))
  (lets ((slot u32 (fld mth +mth-vslot+)) (owner u32 (fld mth +mth-owner+)) (found u32 0))
    (when (or (not (flagp (fld mth +mth-flags+) +mthf-virtual+)) (= slot +vslot-none+)) (return-from find-virtual mth))
    (if (and (/= owner 0) (flagp (fld owner +typ-flags+) +typf-interface+))
        (let ((e (iface-entry type owner)))
          (declare (type u32 e))
          (when (and (/= e 0) (/= (rd32 (+ e 4)) 0)) (setq found (nth32 (rd32 (+ e 4)) slot)))
          ;; a method of the interface itself with a body stands for one that the type has not
          (when (and (= found 0) (not (flagp (fld mth +mth-flags+) +mthf-no-body+))) (setq found mth)))
        (when (< slot (fld type +typ-n-vtable+)) (setq found (nth32 (fld type +typ-vtable+) slot))))
    (when (and (/= found 0) (/= (fld mth +mth-inst+) 0) (= (fld found +mth-inst+) 0))
      ;; a generic virtual method: the one found with the call's arguments
      (setq found (if (= (fld found +mth-module+) +lib-module+)
                      (clr-method-instance cpu found (rd32 (fld mth +mth-inst+)) (+ (fld mth +mth-inst+) 4))
                      (clr-module-method-instance cpu found (fld mth +mth-inst+)))))
    found))

(defun isa.cil::cil-find-virtual (cpu obj mth)
  (declare (type cil cpu) (type u64 obj) (type u32 mth))
  (let ((found (find-virtual cpu (type-of (wrap 32 obj)) mth)))
    (declare (type u32 found))
    (when (and (= found 0) (not (pending-p)))
      (throw-type cpu (type-rec "System.EntryPointNotFoundException") 0))
    found))

(defun invoke-mth (cpu mth)
  "run MTH, its arguments pushed -> its result's slot, 0 for none; an exception that left it is pending"
  (declare (type cil cpu) (type u32 mth))
  (when (= mth 0)
    (throw-type cpu (type-rec "System.EntryPointNotFoundException") 0)
    (return-from invoke-mth 0))
  (let ((ok (if (flagp (fld mth +mth-flags+) +mthf-internal+)
                (progn (isa.cil::cil-internal-call cpu mth) (if (pending-p) 0 1))
                (isa.cil::cil-invoke cpu mth))))
    (declare (type u32 ok))
    (if (or (= ok 0) (= (fld mth +mth-ret-kind+) +ret-void+))
        0
        (let ((sp (wrap 16 (- (cil-sp cpu) 1))))
          (setf (cil-sp cpu) sp)
          (aref (cil-slots cpu) sp)))))

;; (invoke mth (slot kind)...) run MTH on the slots -> its result's slot; (chk (invoke ...)) leaves on an exception
(defmacro invoke (mth &rest args)
  `(progn ,@(loop for (x kind) in args collect `(push-slot ,x ,kind))
          (invoke-mth cpu ,mth)))

;; the slots of System.Object's virtual methods, in the order of their declarations (lib/object.lisp)
(defconstant +vs-to-string+ 0)
(defconstant +vs-equals+ 1)
(defconstant +vs-hash+ 2)
(defconstant +vs-finalize+ 3)

(defmacro push-this (obj mth)
  "the receiver OBJ of MTH: a method of a value type takes the address of the data (II.13.3)"
  (let ((o (gensym "O")) (m (gensym "M")))
    `(let ((,o ,obj) (,m ,mth))
       (declare (type u32 ,o ,m))
       (if (and (/= ,m 0) (flagp (fld (fld ,m +mth-owner+) +typ-flags+) +typf-value+))
           (push-slot (w+ ,o +obj-header+) +k-byref+)
           (push-slot ,o +k-ref+)))))

(defhelper to-string ((obj u32)) u32
  "obj.ToString(), the empty string for null"
  (if (= obj 0)
      (lit "")
      (let ((m (nth32 (fld (type-of obj) +typ-vtable+) +vs-to-string+)))
        (declare (type u32 m))
        (push-this obj m)
        (let ((s (wrap 32 (chk (invoke-mth cpu m)))))
          (gc-pin s)
          (if (= s 0) (lit "") s)))))

(defhelper equal-objects ((a u32) (b u32)) u32
  "Object.Equals(a, b)"
  (cond ((= a b) 1)
        ((or (= a 0) (= b 0)) 0)
        (t (let ((m (nth32 (fld (type-of a) +typ-vtable+) +vs-equals+)))
             (declare (type u32 m))
             (push-this a m)
             (push-ref b)
             (if (= (wrap 32 (chk (invoke-mth cpu m))) 0) 0 1)))))

(defhelper hash-object ((a u32)) u32
  "a.GetHashCode(), 0 for null"
  (if (= a 0)
      0
      (let ((m (nth32 (fld (type-of a) +typ-vtable+) +vs-hash+)))
        (declare (type u32 m))
        (push-this a m)
        (wrap 32 (chk (invoke-mth cpu m))))))

(defhelper call-iface ((obj u32) (iface u32) (slot u32)) u64
  "call method SLOT, which takes no argument, of the interface IFACE of OBJ"
  (when (= obj 0) (throw-new :null))
  (let ((e (iface-entry (type-of obj) iface)))
    (declare (type u32 e))
    (when (or (= e 0) (= (rd32 (+ e 4)) 0)) (throw-new :cast))
    (let ((m (nth32 (rd32 (+ e 4)) slot)))
      (declare (type u32 m))
      (push-this obj m)
      (chk (invoke-mth cpu m)))))

;;; ---- class constructors (II.10.5.3) -----------------------------------------------------------------------------
;;; +TYP-CCTOR-STATE+: 0 not run, 1 done, 2 failed, 16 + N at work in the thread N

(defun isa.cil::cil-run-cctor (cpu type)
  "1 when TYPE's class constructor has run, or is at work in this thread; 0 with an exception pending"
  (declare (type cil cpu) (type u32 type))
  (let ((ok 0))
    (declare (type u32 ok))
    (with-pins (setq ok (run-cctor cpu type)))
    ok))

(defhelper run-cctor ((type u32)) u32
  (when (= type 0) (ret 1))
  (lets ((m u32 (fld type +typ-cctor+)) (state u32 (fld type +typ-cctor-state+)) (me u32 (+ 16 (clr-os-self))))
    (when (or (= m 0) (= state 1)) (ret 1))
    ;; the rules of II.10.5.3.3: a thread that is at work on it sees what there is; another one waits
    (loop
      (setq state (fld type +typ-cctor-state+))
      (when (or (= state 1) (= state me)) (ret 1))
      (when (= state 0) (return))
      (when (= state 2)
        (throw-type cpu (type-rec "System.TypeInitializationException") 0)
        (ret 0))
      ;; no thread that could end it: to wait would be for ever (the deadlock that the rules avoid)
      (when (= (clr-os-pause 100) 0) (ret 1)))
    (set-fld type +typ-cctor-state+ me)
    (invoke-mth cpu m)
    (when (pending-p)
      (let ((inner (catch-pending)) (x 0))
        (declare (type u32 inner x))
        (gc-pin inner)
        (set-fld type +typ-cctor-state+ 2)
        (setq x (new-obj cpu (type-rec "System.TypeInitializationException")))
        (when (/= x 0)
          (set-ref x "System.Exception" "_innerException" inner)
          (set-ref x "System.TypeInitializationException" "_typeName" (type-full-name cpu type))
          (unless (pending-p) (note-throw cpu x) (clr-throw-ref cpu x)))
        (ret 0)))
    (set-fld type +typ-cctor-state+ 1)
    1))

;;; ---- the instructions' exceptions -------------------------------------------------------------------------------

(defhelper isa.cil::cil-throw-kind ((kind u8)) u64
  "the object of the exception that the instructions raised (III.1.7.5)"
  (lets ((type u32 0) (text u32 0) (o u32 0))
    (cond ((= kind +exc-null-ref+) (setq type (type-rec "System.NullReferenceException")
                                         text (lit "Object reference not set to an instance of an object.")))
          ((= kind +exc-bounds+) (setq type (type-rec "System.IndexOutOfRangeException")
                                       text (lit "Index was outside the bounds of the array.")))
          ((= kind +exc-div-zero+) (setq type (type-rec "System.DivideByZeroException")
                                         text (lit "Attempted to divide by zero.")))
          ((= kind +exc-overflow+) (setq type (type-rec "System.OverflowException")
                                         text (lit "Arithmetic operation resulted in an overflow.")))
          ((= kind +exc-stack+) (setq type (type-rec "System.StackOverflowException")))
          ((= kind +exc-cast+) (setq type (type-rec "System.InvalidCastException")
                                     text (lit "Specified cast is not valid.")))
          ((= kind +exc-array-store+) (setq type (type-rec "System.ArrayTypeMismatchException")
                                            text (lit "Attempted to access an element as a type incompatible with the array.")))
          ((= kind +exc-not-finite+) (setq type (type-rec "System.ArithmeticException"))))
    (when (/= type 0)
      (setq o (gc-new cpu type (fld type +typ-size+) 0))
      (if (= o 0)
          (setq o *oom*)
          (set-ref o "System.Exception" "_message" text))
      (with-pins
        (gc-pin o)
        (note-throw cpu o)))
    o))

;;; ---- internal calls ---------------------------------------------------------------------------------------------

(defhelper refuse-far-pointer () u32 (throw-new :platform "A managed pointer above 4 GiB."))

(defun isa.cil::cil-internal-call (cpu mth)
  "run the library's body of MTH: its arguments are the top slots, its result replaces them"
  (declare (type cil cpu) (type u32 mth))
  (lets ((n u32 (fld mth +mth-nargs+)) (sp u16 (cil-sp cpu)) (base u16 (wrap 16 (- (cil-sp cpu) (fld mth +mth-nargs+))))
         (th u32 (logand (clr-os-self) 255)) (pins u32 (aref *pin-top* th)) (r u64 0))
    (dotimes (k n)
      ;; the library reads low memory alone: a managed pointer above 4 GiB is refused, not cut
      (let ((i (wrap 16 (+ base k))))
        (when (and (= (logand (aref (cil-kinds cpu) i) #x7F) +k-byref+) (>= (aref (cil-slots cpu) i) #x100000000))
          (refuse-far-pointer cpu)
          (return-from isa.cil::cil-internal-call nil))))
    (setq r (lib-call cpu mth))
    (pins-back th pins)
    (unless (pending-p)
      (setf (cil-sp cpu) (wrap 16 (- sp n)))
      (when (= (fld mth +mth-ret-kind+) +ret-val+)
        (push-slot r (slot-kind-of (nth32 (fld mth +mth-locals-sig+) n))))))
  nil)

(defhelper clr-special ((mth u32)) u64
  "the methods that the runtime provides for any delegate or array type; any other number is refused"
  (let ((n (fld mth +mth-native+)))
    (declare (type u32 n))
    (cond ((= n +ic-delegate-new+) (delegate-new cpu))
          ((= n +ic-delegate-invoke+) (delegate-invoke cpu mth))
          ((and (>= n +ic-array-new+) (<= n +ic-array-address+)) (array-special cpu mth n))
          (t (throw-type cpu (type-rec "System.MissingMethodException") 0) 0))))

(defmacro arg-slot (k) "slot K of the arguments of the method at work" `(aref (cil-slots cpu) (wrap 16 (+ base ,k))))

(defhelper array-special ((mth u32) (what u32)) u64
  "a multi-dimensional array's .ctor, Get, Set and Address (II.14.2). Its lengths, then its lower bounds lie before
its elements, which are in row-major order"
  (lets ((nargs u32 (fld mth +mth-nargs+)) (base u16 (wrap 16 (- (cil-sp cpu) nargs))) (type u32 (fld mth +mth-owner+))
         (rank u32 (ash (fld type +typh-arity+) -24)) (elem u32 (fld type +typ-elem+))
         (size u32 (fld type +typ-elem-size+)) (arr u32 (wrap 32 (arg-slot 0))) (total u64 1) (i u32 0) (at u32 0))
    (when (= size 0) (set-element type elem) (setq size (fld type +typ-elem-size+)))
    (when (= what +ic-array-new+)
      ;; n lengths, or n pairs of a lower bound and a length
      (let ((pairs (if (= nargs (+ 1 (* 2 rank))) 1 0)))
        (declare (type u32 pairs))
        (dotimes (k rank)
          (let ((len (sext 32 (wrap 32 (arg-slot (if (= pairs 1) (+ 2 (* 2 k)) (+ 1 k)))))))
            (declare (type s32 len))
            (when (< len 0) (throw-new :overflow))
            (setq total (* total len))
            (when (> total #x7FFFFFC7) (throw-new :memory))))
        (setq arr (chk (if (= rank 1)
                           (new-array cpu elem total)
                           (new-sized cpu type (+ (array-data type) (* total size)) (wrap 32 total)))))
        (when (> rank 1)
          (dotimes (k rank)
            (wr32 (+ arr 8 (* 4 k)) (wrap 32 (arg-slot (if (= pairs 1) (+ 2 (* 2 k)) (+ 1 k)))))
            (when (= pairs 1) (wr32 (+ arr 8 (* 4 (+ rank k))) (wrap 32 (arg-slot (+ 1 (* 2 k))))))))
        (ret arr)))
    (when (= arr 0) (throw-new :null))
    (dotimes (k rank)
      (let* ((len (if (= rank 1) (len-of arr) (rd32 (+ arr 8 (* 4 k)))))
             (low (if (= rank 1) 0 (rd32 (+ arr 8 (* 4 (+ rank k))))))
             (x (w- (wrap 32 (arg-slot (+ 1 k))) low)))
        (declare (type u32 len low x))
        (when (>= x len) (throw-new :bounds))
        (setq i (w+ (* i len) x))))
    (setq at (w+ arr (array-data type) (* i size)))
    (cond ((= what +ic-array-get+) (load-value cpu at elem))
          ((= what +ic-array-address+) at)
          (t (store-value at elem (arg-slot (+ 1 rank))) 0))))
