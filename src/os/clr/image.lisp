;;;; image.lisp - the library's records, built from its declarations when the kit is built and relocated when it starts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFINE-CLR-LIBRARY, the last form of the last file, makes one image of every declaration: the types, methods,
;;;; fields, vtables, interface tables, names, signatures and literal strings, as 32-bit words with the places that
;;;; hold an address in the image listed (*LIB-RELOC*). CLR-START copies it into guest memory. Offsets, sizes and
;;;; reference maps depend on the pointer width and on the type arguments, so LAYOUT works them out there.
;;;;
;;;; A vtable is ECMA-335 II.12.2's: a virtual method takes the slot of the parent's method of its name and
;;;; signature, or a new one. An interface's table has the type's method for each of the interface's, found by an
;;;; explicit declaration (:impl), then by name and signature, from the type up its parents (II.12.2).
;;;;
;;;; A type that a declaration mentions with type arguments is a record of kind +ET-GENERICINST+: its open type at
;;;; +TYP-ELEM+ and its arguments at +TYP-INST+. CLR-SUBST (types.lisp) makes the real type of it.

(in-package :os.clr)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +sig-internal+ #x21 "ELEMENT_TYPE_INTERNAL [ECMA-335 II.23.1.16]: a type record follows")

  ;; the image at work
  (defvar *im-bytes* nil "a hash table: place -> byte")
  (defvar *im-at* 0)
  (defvar *im-reloc* nil)
  (defvar *im-labels* nil "a hash table: key -> place")
  (defvar *im-fix* nil "((place . key) ...): an address known when everything has its place")
  (defvar *im-extra* nil "the constructed types mentioned, in order: (key . type)")

  (defun im-byte (b) (setf (gethash *im-at* *im-bytes*) b) (setq *im-at* (+ *im-at* 1)))
  (defun im-word (w) (dotimes (i 4) (im-byte (ldb (byte 8 (* 8 i)) w))))
  (defun im-align (n) (loop until (= (mod *im-at* n) 0) do (im-byte 0)))
  (defun im-label (key)
    (when (gethash key *im-labels*) (error "os.clr: ~S twice in the image" key))
    (setf (gethash key *im-labels*) *im-at*))
  (defun im-addr (key)
    "a word with the address of KEY, 0 for none"
    (when key (push (cons *im-at* key) *im-fix*))
    (im-word 0))
  (defun im-text (key text)
    (unless (gethash key *im-labels*)
      (im-label key)
      (loop for c across text do (im-byte (char-code c)))
      (im-byte 0)))

  (defun type-key (type)
    "the label of a mentioned type's record; a constructed one is noted to be made"
    (let ((ty (ct-norm type)))
      (cond ((null ty) nil)
            ((stringp ty)
             (unless (ct-find ty) (error "os.clr: ~A is mentioned but not declared" ty))
             (list :type ty))
            ((keywordp ty)
             (let ((name (if (eq ty :fnptr) "System.IntPtr" (third (assoc ty *ct-prims*)))))
               (unless (ct-find name) (error "os.clr: ~A is mentioned but not declared" name))
               (list :type name)))
            (t (let ((key (list :type ty)))
                 (unless (assoc key *im-extra* :test #'equal)
                   (mapc #'type-key (case (first ty)
                                      (:inst (cons (second ty) (cddr ty)))
                                      ((:array :ref :ptr) (list (second ty)))))
                   (setq *im-extra* (append *im-extra* (list (cons key ty)))))
                 key)))))

  (defun sig-type (type)
    "a type of a signature: bytes, and the keys of addresses [ECMA-335 II.23.2.12]"
    (let ((ty (ct-norm type)))
      (cond ((eq ty :fnptr) (list #x18))
            ((keywordp ty) (list (second (assoc ty *ct-prims*))))
            ((stringp ty) (list +sig-internal+ (type-key ty)))
            (t (ecase (first ty)
                 (:var (list #x13 (second ty)))
                 (:mvar (list #x1E (second ty)))
                 (:ref (cons #x10 (sig-type (second ty))))
                 (:ptr (cons #x0F (sig-type (second ty))))
                 (:array (if (= (third ty) 1)
                             (cons #x1D (sig-type (second ty)))
                             (append (list #x14) (sig-type (second ty)) (list (third ty) 0 0))))
                 (:inst (append (list #x15 +sig-internal+ (type-key (second ty)) (length (cddr ty)))
                                (mapcan (lambda (x) (copy-list (sig-type x))) (cddr ty)))))))))

  (defun im-signature (e)
    "the MethodDefSig of the method E [ECMA-335 II.23.2.1]"
    (destructuring-bind (nil nil args ret static) (car e)
      (let ((gen (getf (cdr e) :gen)))
        (dolist (x (append (list (logior (if static 0 #x20) (if (> gen 0) #x10 0)))
                           (when (> gen 0) (list gen))
                           (list (length args))
                           (sig-type ret)
                           (loop for a in args append (sig-type a))))
          (if (integerp x) (im-byte x) (im-addr x))))))

  ;;; ---- the tables of virtual methods ------------------------------------------------------------------------

  (defun cm-type (e) (first (car e)))
  (defun cm-name (e) (second (car e)))
  (defun cm-args (e) (third (car e)))
  (defun cm-ret (e) (fourth (car e)))
  (defun cm-number (e) (getf (cdr e) :number))

  (defun cm-like (e args name want-args want-ret)
    "the method E of a type of arguments ARGS has this name and signature"
    (and (string= (cm-name e) name)
         (not (fifth (car e)))
         (equal (mapcar (lambda (a) (ct-subst a args)) (cm-args e)) want-args)
         (equal (ct-subst (cm-ret e) args) want-ret)))

  (defvar *vtables* nil "a hash table: a type -> its vtable, while the image is built")

  (defun ct-vtable (type)
    "the methods in the vtable of TYPE, a name or an instance: ((method . arguments of its owner) ...)"
    (let ((key (if (keywordp type) (ct-head type) type)))
      (multiple-value-bind (v found) (gethash key *vtables*)
        (if found v (setf (gethash key *vtables*) (ct-vtable-made key))))))

  (defun ct-vtable-made (type)
    (multiple-value-bind (name args) (ct-head type)
      (let* ((iface (member :interface (ct-get name :flags)))
             (parent (ct-get name :parent))
             (vt (when parent (copy-list (ct-vtable (ct-subst parent args))))))
        (dolist (e (cm-of name) vt)
          (when (or iface (getf (cdr e) :virtual))
            (let ((at (and (not iface) (not (getf (cdr e) :new))
                           (position-if (lambda (s)
                                          (cm-like (car s) (cdr s) (cm-name e)
                                                   (mapcar (lambda (a) (ct-subst a args)) (cm-args e))
                                                   (ct-subst (cm-ret e) args)))
                                        vt))))
              (if at
                  (setf (nth at vt) (cons e args))
                  (setq vt (append vt (list (cons e args)))))))))))

  (defun ct-vslot (e)
    (position e (ct-vtable (cm-type e)) :key #'car :test #'eq))

  (defun ct-all-ifaces (type)
    "every interface of TYPE, the inherited ones too"
    (multiple-value-bind (name args) (ct-head type)
      (let ((out nil))
        (labels ((add (i)
                   (let ((i (ct-norm i)))
                     (unless (member i out :test #'equal)
                       (setq out (append out (list i)))
                       (mapc #'add (ct-all-ifaces i))))))
          (when (ct-get name :parent)
            (mapc #'add (ct-all-ifaces (ct-subst (ct-get name :parent) args))))
          (dolist (i (ct-get name :ifaces)) (add (ct-subst i args))))
        out)))

  (defun ct-implementation (type iface m iargs)
    "TYPE's method for the method M of the interface IFACE, of arguments IARGS"
    (let ((want (mapcar (lambda (a) (ct-subst a iargs)) (cm-args m)))
          (ret (ct-subst (cm-ret m) iargs))
          (at type))
      (loop
        (multiple-value-bind (name args) (ct-head at)
          (let ((ms (cm-of name)))
            (dolist (explicit '(t nil))
              (dolist (e ms)
                (let ((impl (getf (cdr e) :impl)))
                  (when (and (if explicit
                                 (and impl (equal (ct-norm (ct-subst (ct-norm impl) args)) (ct-norm iface)))
                                 (not impl))
                             (cm-like e args (cm-name m) want ret))
                    (return-from ct-implementation e))))))
          (let ((p (ct-get name :parent)))
            (unless p
              (error "os.clr: ~A has no ~A ~S of ~S" type (cm-name m) want iface))
            (setq at (ct-subst p args)))))))

  ;;; ---- the image -----------------------------------------------------------------------------------------------

  (defun split-name (name)
    "the namespace and the name of a type; a nested type's name has its enclosing type's and a + before it"
    (let ((dot (position #\. name :from-end t)))
      (if dot (values (subseq name 0 dot) (subseq name (+ dot 1))) (values "" name))))

  (defun flag-word (flags)
    (let ((w 0))
      (loop for (k bit) in '((:value 1) (:interface 2) (:abstract 4) (:sealed 8) (:array 16) (:enum 32) (:delegate 64)
                             (:finalizer 128) (:byref-like 256) (:nullable 512))
            do (when (member k flags) (setq w (logior w bit))))
      w))

  (defun variance-word (type)
    (let ((w (ct-arity type)))
      (loop for v in (ct-get type :variance) for i from 0
            do (case v
                 (:out (setq w (logior w (ash 1 (+ 8 i)))))
                 (:in (setq w (logior w (ash 1 (+ 16 i)))))))
      w))

  (defun im-type-record (type key)
    "a declared type's record"
    (multiple-value-bind (ns name) (split-name type)
      (let* ((flags (ct-get type :flags)) (ms (cm-of type)) (fs (ct-get type :fields))
             (iface (member :interface flags)) (ifs (ct-all-ifaces type))
             (vt (ct-vtable type))
             (prim (find type *ct-prims* :key #'third :test #'string=))
             (cctor (find-if (lambda (e) (string= (cm-name e) ".cctor")) ms)))
        (im-align 16)
        (im-word 0) (im-word 0) (im-word (variance-word type)) (im-word (ct-number type))
        (im-label key)
        (im-word 0)                                                    ; size: LAYOUT
        (im-word (flag-word flags))
        (im-word (cond (prim (second prim)) ((member :value flags) #x11) (t #x12)))
        (im-addr (type-key (ct-get type :parent)))
        (im-addr (when vt (list :vtable type))) (im-word (length vt))
        (im-addr (when ifs (list :ifaces type))) (im-word (length ifs))
        (im-addr (when (ct-get type :underlying) (type-key (ct-get type :underlying)))) (im-word 0)
        (im-word 0) (im-word 0)                                        ; reference map, statics: LAYOUT
        (im-addr (when cctor (list :method (cm-number cctor)))) (im-word 0)
        (im-word 0) (im-word #xFFFFFFFF)
        (im-addr (when (> (ct-arity type) 0) (list :params type)))
        (im-addr (list :text name)) (im-addr (list :text ns))
        (im-addr (when fs (list :fields type))) (im-word (length fs))
        (im-addr (when ms (list :methods type))) (im-word (length ms))
        (im-word 0)                                                    ; align: LAYOUT
        (when iface (when (ct-get type :parent) (error "os.clr: the interface ~A has a parent" type))))))

  (defun im-extra-record (key type)
    "the record of a constructed type that a declaration mentions"
    (im-align 16)
    (im-word 0) (im-word 0) (im-word (if (eq (first type) :array) (ash (third type) 24) 0)) (im-word #xFFFFFFFF)
    (im-label key)
    (let ((kind (ecase (first type) (:var #x13) (:mvar #x1E) (:inst #x15) (:ref #x10) (:ptr #x0F)
                  (:array (if (= (third type) 1) #x1D #x14)))))
      (dotimes (i 24)
        (case (* 4 i)
          (8 (im-word kind))
          (32 (if (member (first type) '(:var :mvar)) (im-word 0) (im-addr (type-key (second type)))))
          (56 (im-word (if (member (first type) '(:var :mvar)) (second type) 0)))
          (60 (im-word #xFFFFFFFF))
          (64 (if (eq (first type) :inst) (im-addr (list :args key)) (im-word 0)))
          (t (im-word 0)))))
    (when (eq (first type) :inst)
      (im-label (list :args key))
      (im-word (length (cddr type)))
      (dolist (a (cddr type)) (im-addr (type-key a)))))

  (defun im-methods (type)
    (let ((ms (cm-of type)) (iface (member :interface (ct-get type :flags))))
      (when ms
        (im-align 4)
        (dolist (e ms)
          (let* ((static (fifth (car e))) (p (cdr e))
                 (virtual (or iface (getf p :virtual))) (n (cm-number e)))
            (im-addr (list :text (if (getf p :impl)
                                     (format nil "~A.~A" (ct-head (ct-norm (getf p :impl))) (cm-name e))
                                     (cm-name e))))
            (im-label (list :method n))
            (im-word 0) (im-word 0)
            (im-word (+ (length (cm-args e)) (if static 0 1))) (im-word 0)
            (im-word (if (and (eq (cm-ret e) :void) (not (getf p :makes))) 0 1))
            (im-word (logior (if static 1 0) (if virtual 2 0) (if (getf p :abstract) 32 8)))
            (im-addr (list :type type))
            (im-word (if virtual (ct-vslot e) #xFFFFFFFF))
            (im-word 0) (im-word 0)
            (im-addr (list :sig n))
            (im-word (or (getf p :native) n)) (im-word 0) (im-word #xFFFFFFFF) (im-word 0)
            (im-addr (list :slots n))))
        ;; the types of the slots: the arguments, the receiver first, and the result
        (dolist (e ms)
          (im-label (list :slots (cm-number e)))
          (unless (fifth (car e))
            (im-addr (type-key (this-type type))))
          (dolist (a (cm-args e)) (im-addr (type-key a)))
          (im-addr (cond ((getf (cdr e) :makes) (type-key type))
                         ((eq (cm-ret e) :void) nil)
                         (t (type-key (cm-ret e))))))
        (im-label (list :methods type))
        (dolist (e ms) (im-addr (list :method (cm-number e))))
        (dolist (e ms)
          (im-label (list :sig (cm-number e)))
          (im-signature e)))))

  (defun im-fields (type)
    (let ((fs (ct-get type :fields)) (at nil))
      (when fs
        (im-align 4)
        (dolist (f fs)
          (destructuring-bind (name ftype &rest opts) f
            (im-addr (list :text name))
            (push *im-at* at)
            (im-label (list :field type name))
            (if (member :literal opts)
                (let ((v (ldb (byte 64 0) (second (member :literal opts)))))
                  (im-word (ldb (byte 32 0) v)) (im-word (ldb (byte 32 32) v)))
                (progn (im-word 0) (im-word 0)))
            (im-addr (type-key ftype))
            (im-word (logior (if (or (member :static opts) (member :literal opts)) 1 0) (if (member :literal opts) 2 0)))
            (im-word 0)
            (im-addr (list :type type))))
        (im-label (list :fields type))
        (dolist (f fs) (im-addr (list :field type (first f)))))))

  (defun im-tables (type)
    (let ((vt (ct-vtable type)) (ifs (ct-all-ifaces type)) (iface (member :interface (ct-get type :flags))))
      (im-align 4)
      (when vt
        (im-label (list :vtable type))
        (dolist (s vt) (im-addr (list :method (cm-number (car s))))))
      (when (> (ct-arity type) 0)
        (im-label (list :params type))
        (im-word (ct-arity type))
        (dotimes (i (ct-arity type)) (im-addr (type-key (list :var i)))))
      (when ifs
        (im-label (list :ifaces type))
        (loop for i in ifs for k from 0
              do (im-addr (type-key i))
                 (if (or iface (member :abstract (ct-get type :flags)))
                     (im-word 0)
                     (im-addr (list :itab type k))))
        (unless (or iface (member :abstract (ct-get type :flags)))
          (loop for i in ifs for k from 0
                do (im-label (list :itab type k))
                   (multiple-value-bind (iname iargs) (ct-head i)
                     (dolist (m (cm-of iname))
                       (im-addr (list :method (cm-number (ct-implementation type i m iargs)))))))))))

  (defun build-library ()
    "the image -> (values words relocations places): the vector of its words, the places of its addresses, and the
places of the tables of types and texts"
    (let ((*im-bytes* (make-hash-table)) (*im-at* 0) (*im-reloc* nil) (*im-labels* (make-hash-table :test #'equal))
          (*im-fix* nil) (*im-extra* nil) (types (reverse *ct*))
          (*vtables* (make-hash-table :test #'equal)) (*cm-by-type* (make-hash-table :test #'equal)))
      (dolist (e *cm*) (push e (gethash (cm-type e) *cm-by-type*)))
      (dolist (e types) (im-type-record (car e) (list :type (car e))))
      (dolist (e types) (im-fields (car e)) (im-methods (car e)) (im-tables (car e)))
      (let ((done 0))
        (loop while (< done (length *im-extra*))
              do (let ((x (nth done *im-extra*)))
                   (setq done (+ done 1))
                   (im-extra-record (car x) (cdr x)))))
      (dolist (f (reverse *im-fix*))
        (when (eq (second f) :text)
          (im-text (cdr f) (third f))))
      ;; the literal strings: objects outside the collected heap
      (loop for text in (reverse *cl-texts*) for i from 0
            do (im-align 8)
               (im-label (list :literal i))
               (im-addr (list :type "System.String"))
               (im-word (length text))
               (loop for c across text
                     do (im-byte (ldb (byte 8 0) (char-code c))) (im-byte (ldb (byte 8 8) (char-code c))))
               (im-byte 0) (im-byte 0))
      (im-align 4)
      (let ((type-table *im-at*) (names (reverse *ct-names*)) (text-table 0))
        (dolist (n names) (im-addr (list :type n)))
        (setq text-table *im-at*)
        (dotimes (i (length *cl-texts*)) (im-addr (list :literal i)))
        (im-align 16)
        ;; an address is its place in the image now, and is listed
        (dolist (f *im-fix*)
          (let ((to (gethash (cdr f) *im-labels*)))
            (unless to (error "os.clr: nothing at ~S" (cdr f)))
            (dotimes (i 4) (setf (gethash (+ (car f) i) *im-bytes*) (ldb (byte 8 (* 8 i)) to)))
            (push (car f) *im-reloc*)))
        (let ((words (loop for at from 0 below *im-at* by 4
                           collect (loop for i below 4
                                         sum (ash (gethash (+ at i) *im-bytes* 0) (* 8 i))))))
          (values words *im-reloc* (list type-table (length names) text-table (length *cl-texts*)
                                         (loop for e in types sum (length (getf (cdr e) :fields))))))))))

(defmacro define-clr-library ()
  "the image of all that is declared, and the dispatch of its bodies by number (+MTH-NATIVE+)"
  (multiple-value-bind (words reloc places) (build-library)
    (let ((nw (length words)) (nr (length reloc)))
      (when (> (fifth places) 2048) (error "os.clr: ~D fields: more than *CLR-FOFF* holds" (fifth places)))
      `(progn
         (declaim (type (simple-array u32 (,nw)) *lib-words*) (type (simple-array u32 (,nr)) *lib-reloc*))
         (defparameter *lib-words* (make-array ,nw :element-type 'u32 :initial-contents ',words))
         (defparameter *lib-reloc* (make-array ,nr :element-type 'u32 :initial-contents ',reloc))
         (defun lib-bytes () ,(* 4 nw))
         (defun lib-type-count () ,(second places))
         (defun lib-copy (base)
           "the image at BASE, 16-aligned, its addresses made"
           (declare (type u32 base))
           (dotimes (i ,nw) (wr32 (+ base (* 4 i)) (aref *lib-words* i)))
           (dotimes (i ,nr)
             (let ((at (w+ base (aref *lib-reloc* i))))
               (wr32 at (w+ base (rd32 at)))))
           (setq *clr-types* (w+ base ,(first places)) *clr-texts* (w+ base ,(third places)))
           nil)
         (defun lib-note-offsets ()
           "*CLR-FOFF* from the records, once they are laid out"
           ,@(let ((n 0))
               (loop for e in (reverse *ct*)
                     for fs = (getf (cdr e) :fields)
                     when fs
                       collect (let ((first n))
                                 (setq n (+ n (length fs)))
                                 `(note-offsets (type-rec ,(car e)) ,first ,(length fs)))))
           nil)
         (defun lib-call (cpu mth)
           "run the body of the library's method MTH -> its result's slot"
           (declare (type cil cpu) (type u32 mth))
           (case (fld mth +mth-native+)
             ,@(loop for e in (reverse *cm*)
                     unless (or (getf (cdr e) :abstract) (getf (cdr e) :native))
                       collect `(,(cm-number e) (,(cm-fn (cm-number e) (cm-name e)) cpu mth)))
             (otherwise (clr-special cpu mth))))))))
