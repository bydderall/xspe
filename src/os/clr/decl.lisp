;;;; decl.lisp - DEFCLR-TYPE, DEFCLR-ENUM and DEFCLR-METHOD: the base class library declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A type and its methods are declared here once. Every assembly name that a program may refer them by (mscorlib,
;;;; System.Runtime, System.Private.CoreLib, a facade) gives the same records (image.lisp, CLR-TYPE-NAMED).
;;;;
;;;;   (defclr-type "Namespace.Name`arity" (option...) (field type option...)...)
;;;;     :parent TYPE        the base type (System.Object; System.ValueType for a :value; none for an interface)
;;;;     :ifaces (TYPE...)   the interfaces named; those they inherit are found
;;;;     :kind KEYWORD       the element type of ECMA-335 II.23.1.16 when it is not a class or a value type
;;;;     :flags (KEYWORD...) :value :interface :abstract :sealed :delegate :finalizer :byref-like
;;;;     :variance (KEYWORD...) :in, :out or :none for each generic parameter (II.9.5)
;;;;     a field's options   :static
;;;;   (defclr-enum "Namespace.Name" UNDERLYING ("Name" value)...)
;;;;   (defclr-method "Type" "Name" ((arg type)...) RESULT (option...) body...)
;;;;     THIS is bound in an instance method. Options:
;;;;     :makes a constructor of a string or an array: no receiver is made, the body's value is the new object
;;;;     :static :virtual (a new slot unless a parent's method has the name and the signature) :new (always a new
;;;;     slot) :abstract (no body) (:impl "Interface") explicit (II.22.27) (:gen N) generic parameters
;;;;
;;;; A type in a signature: :void :bool :char :i1 :u1 :i2 :u2 :i4 :u4 :i8 :u8 :r4 :r8 :i :u :string :object, a
;;;; declared type's name, (:array T), (:array T RANK), (:ref T), (:ptr T), (:inst "Open`n" T...), (:var N) and
;;;; (:mvar N), and the function pointer :fnptr.
;;;;
;;;; In a body an integer argument is the Lisp integer, a :bool is 0 or 1, :r4 and :r8 are their bits, a reference or
;;;; a managed pointer is a u32, (:var N) is the 64-bit slot. A struct is the reference to its boxed copy
;;;; (README.md, "Conventions"). Words: (ret v) leaves; (throw-new KIND ["text"]) leaves with an exception;
;;;; (chk form) leaves when FORM left one pending. A body's value is the result; a :void method's is dropped.

(in-package :os.clr)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *ct* nil "the types, newest first: (name . plist)")
  (defvar *cm* nil "the methods, newest first: (key . plist)")
  (defvar *cm-index* (make-hash-table :test #'equal) "a method's key -> its entry")
  (defvar *cm-by-type* nil "a hash table: a type's name -> its methods, while the image is built")
  (defvar *ct-names* nil "every type's name, newest first; its number is its place from the end")
  (defvar *cl-texts* nil "the literal texts of the bodies, newest first")

  (defparameter *ct-prims*
    '((:void #x01 "System.Void") (:bool #x02 "System.Boolean") (:char #x03 "System.Char")
      (:i1 #x04 "System.SByte") (:u1 #x05 "System.Byte") (:i2 #x06 "System.Int16") (:u2 #x07 "System.UInt16")
      (:i4 #x08 "System.Int32") (:u4 #x09 "System.UInt32") (:i8 #x0A "System.Int64") (:u8 #x0B "System.UInt64")
      (:r4 #x0C "System.Single") (:r8 #x0D "System.Double") (:string #x0E "System.String")
      (:i #x18 "System.IntPtr") (:u #x19 "System.UIntPtr") (:object #x1C "System.Object"))
    "the signature's short forms [ECMA-335 II.23.1.16]")

  (defun ct-norm (type)
    "TYPE with each primitive's full name as its keyword"
    (cond ((stringp type)
           (let ((p (find type *ct-prims* :key #'third :test #'string=))) (if p (first p) type)))
          ((consp type)
           (case (first type)
             ((:var :mvar) type)
             (:inst (list* :inst (second type) (mapcar #'ct-norm (cddr type))))
             (:array (list :array (ct-norm (second type)) (or (third type) 1)))
             (t (cons (first type) (mapcar #'ct-norm (rest type))))))
          (t type)))

  (defun ct-number (name)
    "the number of the declared type NAME"
    (let ((tail (member name *ct-names* :test #'string=)))
      (unless tail (error "os.clr: the type ~A is used before its declaration" name))
      (- (length tail) 1)))

  (defun ct-find (name) (assoc name *ct* :test #'string=))
  (defun ct-get (name key)
    (let ((e (ct-find name)))
      (unless e (error "os.clr: the type ~A is used before its declaration" name))
      (getf (cdr e) key)))
  (defun ct-put (name plist)
    (unless (member name *ct-names* :test #'string=) (setq *ct-names* (cons name *ct-names*)))
    (let ((e (ct-find name)))
      (if e (setf (cdr e) plist) (setq *ct* (cons (cons name plist) *ct*))))
    name)

  (defun ct-arity (name)
    (let ((p (position #\` name :from-end t)))
      (if p
          (parse-integer name :start (+ p 1) :junk-allowed t)
          0)))

  (defun ct-subst (type args)
    "TYPE with (:var n) replaced by ARGS"
    (cond ((atom type) type)
          ((eq (first type) :var) (if (< (second type) (length args)) (nth (second type) args) type))
          ((eq (first type) :mvar) type)
          ((eq (first type) :inst) (list* :inst (second type) (mapcar (lambda (x) (ct-subst x args)) (cddr type))))
          ((eq (first type) :array) (list :array (ct-subst (second type) args) (third type)))
          (t (cons (first type) (mapcar (lambda (x) (ct-subst x args)) (rest type))))))

  (defun ct-head (type)
    "the declared name and the arguments of a named type or an instance"
    (cond ((stringp type) (values type nil))
          ((keywordp type) (values (third (assoc type *ct-prims*)) nil))
          ((eq (first type) :inst) (values (second type) (cddr type)))
          (t (error "os.clr: ~S names no declared type" type))))

  (defun cm-key (type name args ret static)
    (list type name args ret static))

  (defun cm-put (type name args ret plist)
    "declare a method -> its number, kept when it is declared again"
    (let* ((key (cm-key type name args ret (and (getf plist :static) t)))
           (e (gethash key *cm-index*)))
      (if e
          (setf (cdr e) (list* :number (getf (cdr e) :number) plist))
          (progn
            (setq *cm* (cons (list* key :number (+ 1 (length *cm*)) plist) *cm*) e (first *cm*))
            (setf (gethash key *cm-index*) e)))
      (getf (cdr e) :number)))

  (defun cm-of (type)
    "the methods declared for the type named TYPE, in order"
    (if *cm-by-type*
        (values (gethash type *cm-by-type*))
        (let ((out nil))
          (dolist (e *cm* out)
            (when (string= (first (car e)) type) (push e out))))))

  (defun text-number (text)
    (let ((tail (member text *cl-texts* :test #'string=)))
      (unless tail (setq *cl-texts* (cons text *cl-texts*) tail *cl-texts*))
      (- (length tail) 1)))

  (defun note-texts (form)
    "give each literal text of the body FORM its number now: a body may be expanded after the image is made"
    (when (consp form)
      (when (and (eq (car form) 'lit) (consp (cdr form)) (stringp (second form))) (text-number (second form)))
      (when (and (eq (car form) 'throw-new) (consp (cddr form)) (stringp (third form))) (text-number (third form)))
      (loop while (consp form) do (note-texts (car form)) (setq form (cdr form)))))

  (defun foff-number (type field)
    "the number of FIELD of the declared TYPE among all fields: the types' in order of declaration"
    (let ((n 0))
      (dolist (e (reverse *ct*) (error "os.clr: no type ~A" type))
        (let ((fs (getf (cdr e) :fields)))
          (when (string= (car e) type)
            (let ((p (position field fs :key #'first :test #'string=)))
              (unless p (error "os.clr: no field ~A of ~A" field type))
              (return (+ n p))))
          (setq n (+ n (length fs)))))))

  (defun cm-fn (number name)
    "the Lisp function of a method: its number, and its name's letters to read it by"
    (intern (format nil "M~D-~A" number
                    (string-upcase (remove-if-not #'alphanumericp name)))
            :os.clr)))

;; a delegate type: its constructor and its Invoke are the runtime's (II.14.6; delegate.lisp), as an array's methods
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +ic-delegate-new+ #x10000)
  (defconstant +ic-delegate-invoke+ #x10001)
  (defconstant +ic-array-new+ #x10002)
  (defconstant +ic-array-get+ #x10003)
  (defconstant +ic-array-set+ #x10004)
  (defconstant +ic-array-address+ #x10005))

(defmacro defclr-delegate (name args ret &optional variance)
  `(progn
     (defclr-type ,name (:parent "System.MulticastDelegate" :flags (:sealed :delegate) :variance ,variance))
     (defclr-method ,name ".ctor" ((object :object) (method :i)) :void ((:native ,+ic-delegate-new+)))
     (defclr-method ,name "Invoke" ,args ,ret (:virtual (:native ,+ic-delegate-invoke+)))))

(defmacro defclr-type (name (&key parent ifaces kind flags variance) &rest fields)
  (let ((plist (list :parent (cond (parent (ct-norm parent))
                                   ((or (member :interface flags) (string= name "System.Object")) nil)
                                   ((member :value flags) "System.ValueType")
                                   (t :object))
                     :ifaces (mapcar #'ct-norm ifaces) :kind kind :flags flags :variance variance
                     :fields (mapcar (lambda (f) (list* (first f) (ct-norm (second f)) (cddr f))) fields))))
    (ct-put name plist)
    `(eval-when (:compile-toplevel :load-toplevel :execute) (ct-put ,name ',plist))))

(defmacro defclr-enum (name underlying &rest values)
  (let ((plist (list :parent "System.Enum" :flags '(:value :enum :sealed) :underlying underlying
                     :fields (cons (list "value__" underlying)
                                   (mapcar (lambda (v) (list (first v) name :literal (second v))) values)))))
    (ct-put name plist)
    `(eval-when (:compile-toplevel :load-toplevel :execute) (ct-put ,name ',plist))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ct-shape (type)
    "how a value of TYPE is in a slot: a primitive's keyword, :ref, :addr or :raw"
    (let ((ty (ct-norm type)))
      (cond ((member ty '(:string :object)) :ref)
            ((keywordp ty) ty)
            ((stringp ty) (if (getf (cdr (ct-find ty)) :underlying) (getf (cdr (ct-find ty)) :underlying) :ref))
            ((member (first ty) '(:array :inst)) :ref)
            ((member (first ty) '(:ref)) :addr)
            (t :raw)))))                             ; a native pointer, a generic parameter: all 64 bits

(defmacro slot-in (shape x)
  "the Lisp value of the slot X of SHAPE"
  (ecase shape
    ((:bool :u1) `(wrap 8 ,x))
    ((:char :u2) `(wrap 16 ,x))
    (:i1 `(sext 8 (wrap 8 ,x)))
    (:i2 `(sext 16 (wrap 16 ,x)))
    (:i4 `(sext 32 (wrap 32 ,x)))
    (:u4 `(wrap 32 ,x))
    ((:i8 :i) `(sext 64 ,x))
    ((:ref :addr) `(wrap 32 ,x))
    (:r4 `(wrap 32 ,x))
    (:u `(native-in ,x))
    ((:u8 :r8 :raw) x)))

(defmacro slot-out (shape x)
  "the slot of the Lisp value X of SHAPE: an int32 is sign-extended, as the evaluation stack has it"
  (ecase shape
    ((:bool :u1 :char :u2 :ref :addr) `(wrap 32 ,x))
    (:u4 `(wrap 64 (sext 32 (wrap 32 ,x))))
    ((:i1 :i2 :i4 :i8) `(wrap 64 ,x))
    (:r4 `(wrap 32 ,x))
    ((:i :u) `(native-out (wrap 64 ,x)))
    ((:u8 :r8 :raw) `(wrap 64 ,x))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun shape-lisp (shape)
    (ecase shape
      ((:bool :u1) 'u8) ((:char :u2) 'u16) (:i1 's8) (:i2 's16) (:i4 's32) ((:u4 :ref :addr :r4) 'u32)
      ((:i8 :i) 's64) ((:u8 :u :raw :r8) 'u64))))

(defmacro ret (&optional (x 0)) "leave the body with X" `(return-from body ,x))
(defmacro pending-p () "an exception is on its way" `(/= (cil-exc cpu) +exc-none+))
(defmacro chk (form)
  "FORM's value; the body ends here when it left an exception pending"
  (let ((v (gensym "V")))
    `(let ((,v ,form)) (when (pending-p) (return-from body 0)) ,v)))
(defmacro chk-do (&body forms) "the same for forms of no value" `(progn ,@forms (when (pending-p) (return-from body 0)) nil))

;; (defhelper name (cpu (a u32)...) TYPE body...): a function that a body calls; (ret v) and (chk form) work in it
(defmacro defhelper (name args type &body body)
  (let ((doc (when (stringp (first body)) (list (pop body)))))
    (note-texts body)
    `(defun ,name (cpu ,@(mapcar #'first args))
       ,@doc
       (declare (type cil cpu) (ignorable cpu) ,@(mapcar (lambda (a) `(type ,(second a) ,(first a))) args))
       (the ,type (block body ,@body)))))

(defmacro defclr-method (type name args ret (&rest options) &body body)
  (let* ((ty (progn (or (ct-find type) (error "os.clr: no type ~A" type)) type))
         (static (and (member :static options) t))
         (args (mapcar (lambda (a) (list (first a) (ct-norm (second a)))) args))
         (ret (ct-norm ret))
         (plist (list :static static
                      :virtual (and (or (member :virtual options) (member :new options) (member :abstract options)) t)
                      :new (and (member :new options) t)
                      :abstract (and (member :abstract options) t)
                      :impl (second (find-if (lambda (o) (and (consp o) (eq (first o) :impl))) options))
                      :gen (or (second (find-if (lambda (o) (and (consp o) (eq (first o) :gen))) options)) 0)
                      :makes (and (member :makes options) t)
                      :native (second (find-if (lambda (o) (and (consp o) (eq (first o) :native))) options))))
         (types (mapcar #'second args))
         (number (cm-put ty name types ret plist))
         (register `(eval-when (:compile-toplevel :load-toplevel :execute)
                      (cm-put ,ty ,name ',types ',ret ',plist)))
         (shape (if (getf plist :makes) :ref (ct-shape ret))))
    (note-texts body)
    (if (or (getf plist :abstract) (getf plist :native))
        register
        (let* ((all (if static args (cons (list 'this (this-type ty)) args)))
               (n (length all)) (fn (cm-fn number name)))
          `(progn
             ,register
             (defun ,fn (cpu mth)
               (declare (type cil cpu) (type u32 mth) (ignorable mth))
               (let* ((sp0 (wrap 16 (- (cil-sp cpu) ,n)))
                      ,@(loop for (a ty) in all for k from 0
                              collect `(,a (slot-in ,(ct-shape ty) (aref (cil-slots cpu) (wrap 16 (+ sp0 ,k)))))))
                 (declare (type u16 sp0) (ignorable sp0 ,@(mapcar #'first all))
                          ,@(loop for (a ty) in all collect `(type ,(shape-lisp (ct-shape ty)) ,a)))
                 ,(if (and (eq ret :void) (not (getf plist :makes)))
                      `(progn (block body ,@body 0) 0)
                      `(let ((result (block body ,@body)))
                         (if (pending-p) 0 (slot-out ,shape result)))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun this-type (name)
    "the type of a method's receiver: a managed pointer to a value type's data (II.13.3), else a reference"
    (if (member :value (ct-get name :flags)) (list :ref name) name)))

;;; ---- words of the bodies ----------------------------------------------------------------------------------------

(declaim (type u32 *clr-types* *clr-texts*))
(defparameter *clr-types* 0 "the table of the library's type records, by number")
(defparameter *clr-texts* 0 "the table of the literal strings, by number")
(declaim (type (simple-array u32 (2048)) *clr-foff*))
(defparameter *clr-foff* (make-array 2048 :element-type 'u32 :initial-element 0)
  "each declared field's offset, by number")

(defmacro type-rec (name) "the record of the declared type NAME" `(nth32 *clr-types* ,(ct-number name)))
(defmacro lit (text) "the String object of the literal TEXT" `(nth32 *clr-texts* ,(text-number text)))

;; FIELD of TYPE, of an object or a managed pointer's data. An offset is from the object's address; the methods of a
;; value type have the data's address, so FAT-V takes the header away. An instance of a generic type may lie
;; otherwise than its open type: FOFF-OF reads its own record
(defmacro foff (type field) `(aref *clr-foff* ,(foff-number type field)))
(defmacro fat (obj type field) `(w+ ,obj (foff ,type ,field)))
(defmacro fat-v (data type field) `(w+ ,data (w- (foff ,type ,field) +obj-header+)))
(defmacro foff-of (rec index) "the offset of field INDEX of the type record REC" `(rd32 (nth32 (fld ,rec +typ-fields+) ,index)))

(defmacro get-ref (obj type field) `(rd-ref (fat ,obj ,type ,field)))
(defmacro set-ref (obj type field v) `(wr-ref (fat ,obj ,type ,field) ,v))
(defmacro get-i4 (obj type field) `(sext 32 (rd32 (fat ,obj ,type ,field))))
(defmacro set-i4 (obj type field v) `(wr32 (fat ,obj ,type ,field) (wrap 32 ,v)))
(defmacro get-u4 (obj type field) `(rd32 (fat ,obj ,type ,field)))
(defmacro get-u8 (obj type field) `(rd64 (fat ,obj ,type ,field)))
(defmacro set-u8 (obj type field v) `(wr64 (fat ,obj ,type ,field) (wrap 64 ,v)))

;; the type arguments of the method at work: its owner's instance's, and its own
(defmacro targ (i) `(nth32 (fld (fld mth +mth-owner+) +typ-inst+) ,(+ i 1)))
(defmacro marg (i) `(nth32 (fld mth +mth-inst+) ,(+ i 1)))
