;;;; tests/os/clr/kit.lisp - the class library started in guest memory, and its methods called by name from a test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

(defvar *failed* 0)
(defun chk= (name got want)
  (let ((*print-pretty* nil))
    (unless (equal got want)
      (format t "FAIL ~A: got ~S want ~S~%" name got want)
      (setq *failed* (+ *failed* 1)))))
(defun chk-done (test)
  (format t "~A: ~:[failed~;all passed~]~%" test (= *failed* 0))
  (when (/= *failed* 0) (error "~A failed" test)))

(defvar *cpu* nil)
(defun start-library ()
  "a new machine with the library and its heap from 100000h to 400000h"
  (setq *cpu* (make-cil))
  (cil-reset *cpu*)
  (setf (cil-lmem *cpu*) #xF000 (cil-lend *cpu*) #xF800)
  (chk= "start" (clr-start *cpu* #x100000 #x400000) 1))

;;; ---- values -----------------------------------------------------------------------------------------------------

(defconstant +scratch+ #x8000)
(defun str (text)
  "a String object of a Lisp string, or of a list of UTF-16 units (the evaluator's characters are bytes)"
  (loop for c in (coerce text 'list) for i from 0 do (wr16 (+ +scratch+ (* 2 i)) (if (integerp c) c (char-code c))))
  (clr-string-new *cpu* +scratch+ (length text)))
(defun text-of (ref)
  (if (= ref 0) :null (let ((n (len-of ref))) (coerce (loop for i below n collect (code-char (char-at ref i))) 'string))))
(defun rec (type)
  "the record of a declared type's name, a short form, (:array T) or (:inst \"Open`n\" T...)"
  (let ((ty (ct-norm type)))
    (cond ((stringp ty) (nth32 *clr-types* (ct-number ty)))
          ((keywordp ty) (nth32 *clr-types* (ct-number (third (assoc ty *ct-prims*)))))
          ((eq (first ty) :array) (clr-array-of *cpu* (rec (second ty))))
          (t (let ((args (mapcar #'rec (cddr ty))) (at (meta-new *cpu* (* 4 (length (cddr ty))))))
               (loop for a in args for i from 0 do (set-nth32 at i a))
               (clr-type-instance *cpu* (rec (second ty)) (length args) at))))))
(defun boxed (type v) (box-value *cpu* (rec type) (wrap 64 v)))
(defun an-array (type values)
  (let* ((elem (rec type)) (a (new-array *cpu* elem (length values))))
    (loop for v in values for i from 0 do (store-value (elem-at a i (value-bytes elem)) elem (wrap 64 v)))
    a))
(defun elements (a)
  "the elements of an array as integers"
  (let* ((elem (elem-of a)) (size (value-bytes elem))) (loop for i below (len-of a) collect (load-value *cpu* (elem-at a i size) elem))))

;;; ---- calls ------------------------------------------------------------------------------------------------------

(defun c-text (at) "the ASCII text at AT, up to its zero" (coerce (loop for i from at until (= (rd8 i) 0) collect (code-char (rd8 i))) 'string))
(defun method-of (type name args)
  "the record of the method NAME of the type record TYPE, whose declaration has the argument types ARGS"
  (let ((at type) (want (mapcar #'ct-norm args)))
    (loop until (= at 0)
          do (dotimes (i (fld at +typ-n-methods+))
               (let* ((m (nth32 (fld at +typ-methods+) i)) (e (find (fld m +mth-native+) *cm* :key #'cm-number)))
                 ;; a delegate's Invoke is the runtime's for every type: it has no number, and there is one
                 (when (if e (and (string= (cm-name e) name) (equal (cm-args e) want))
                           (string= (c-text (fld m +member-name+)) name))
                   (return-from method-of m))))
             (setq at (fld at +typ-parent+)))
    (error "no method ~A ~S" name args)))
(defun outcome (r)
  "R, or (:exc \"Type\") when an exception is pending, which is then taken out"
  (pins-back 0 0)
  (if (= (cil-exc *cpu*) +exc-none+)
      r
      (let ((x (wrap 32 (cil-exo *cpu*))))
        (setf (cil-exc *cpu*) +exc-none+ (cil-exo *cpu*) 0 (cil-sp *cpu*) 0)
        (list :exc (let ((name (fld (type-of x) +typ-name+))) (coerce (loop for i from name until (= (rd8 i) 0) collect (code-char (rd8 i))) 'string))))))
(defun run-method (m values)
  "M on VALUES, whose kinds are those of its record's types -> the result's slot"
  (let ((cpu *cpu*))
    (loop for v in values for i from 0
          do (push-slot (wrap 64 v) (slot-kind-of (nth32 (fld m +mth-locals-sig+) (+ (fld m +mth-nlocals+) i)))))
    (outcome (invoke-mth cpu m))))
(defun call (type name args &rest values) (run-method (method-of (rec type) name args) values))
(defun call-gen (type name args margs &rest values)
  "a generic method with the type arguments MARGS"
  (let ((at (meta-new *cpu* (* 4 (length margs)))))
    (loop for a in margs for i from 0 do (set-nth32 at i (rec a)))
    (run-method (clr-method-instance *cpu* (method-of (rec type) name args) (length margs) at) values)))
(defun new (type args &rest values)
  "a new object of a class by its constructor"
  (let* ((type (rec type)) (o (new-obj *cpu* type)) (r (run-method (method-of type ".ctor" args) (cons o values))))
    (if (consp r) r o)))
(defun txt (r) "the text of a call's result" (if (consp r) r (text-of (wrap 32 r))))
(defun int (r) (if (consp r) r (sext 32 (wrap 32 r))))
(defun a-delegate (type target-type name args)
  "a delegate of TYPE on a static method of the library"
  (let ((d (new-obj *cpu* (rec type)))) (set-u8 d "System.Delegate" "_method" (method-of (rec target-type) name args)) d))

(start-library)
