;;;; mathbind.lisp - ISO C's elementary functions (src/lib/libc/math.lisp) as functions of 64-bit patterns.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/lib/libc declares each function once; with no binding loaded a declaration is a record (form.lisp). Here the
;;;; records of the functions named, and of those that they call, become functions LIBC:LC-NAME. A result through a
;;;; pointer, (addr v) in a call and (place-set p x) in its callee, goes through a global: these functions do not
;;;; call themselves, and a caller takes the results at once.

(in-package :os.clr)

(deftype libc::libc-int () '(signed-byte 64))
(libc::libc-choose :edom 33)
(libc::libc-choose :erange 34)
(defmacro libc::math-errno (number) "no errno: System.Math has the value alone" (declare (ignore number)) nil)

(declaim (type u64 *mp-d0* *mp-d1* *mp-d2*) (type s64 *mp-i0* *mp-i1*))
(defparameter *mp-d0* 0 "the first result of a double through a pointer")
(defparameter *mp-d1* 0)
(defparameter *mp-d2* 0)
(defparameter *mp-i0* 0 "the first one of an integer")
(defparameter *mp-i1* 0)
(define-tls *mp-d0* *mp-d1* *mp-d2* *mp-i0* *mp-i1*)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mb-entry (symbol)
    "the record of the function that the symbol LC-NAME calls"
    (when (and (symbolp symbol) symbol (> (length (symbol-name symbol)) 3)
               (string= (subseq (symbol-name symbol) 0 3) "LC-"))
      (find (subseq (symbol-name symbol) 3) libc::*libc-table* :test #'string-equal :key #'first)))

  (defun mb-places (entry)
    "the global of each argument that is a pointer, nil for the others"
    (let ((ds '(*mp-d0* *mp-d1* *mp-d2*)) (is '(*mp-i0* *mp-i1*)))
      (mapcar (lambda (a)
                (case (second a)
                  (:dplace (or (pop ds) (error "os.clr: too many places in ~A" (first entry))))
                  ((:iplace :lplace) (or (pop is) (error "os.clr: too many places in ~A" (first entry))))
                  (t nil)))
              (second entry))))

  (defun mb-walk (form own)
    "FORM with its calls' pointers replaced; OWN: (parameter . global) of the function at work"
    (if (atom form)
        form
        (let* ((e (mb-entry (car form))) (places (when e (mb-places e))))
          (cond ((and e (some #'identity places))
                 `(let ((mb-r (,(car form) ,@(loop for a in (cdr form) for p in places
                                                   unless p collect (mb-walk a own)))))
                    (declare (type u64 mb-r))
                    ,@(loop for a in (cdr form) for p in places
                            for to = (when p (if (consp a) (second a) (cdr (assoc a own))))
                            when (and p (not (eq to p))) collect `(setq ,to ,p))
                    mb-r))
                ((eq (car form) 'libc::place-set)
                 (let ((to (or (cdr (assoc (second form) own)) (error "os.clr: no place ~S" (second form))))
                       (x (mb-walk (third form) own)))
                   ;; an :lplace is given a u64
                   `(setq ,to ,(if (member to '(*mp-i0* *mp-i1*)) `(sext 64 (wrap 64 ,x)) x))))
                (t (mapcar (lambda (x) (mb-walk x own)) form))))))

  (defun mb-calls (form)
    "the names of the functions that FORM calls, in what math.lisp's statements (its macros) make of it as well"
    (cond ((and (consp form) (member (car form) '(let let*)))
           ;; a binding (k 0) is not a call of a macro K
           (append (mapcan (lambda (b) (copy-list (when (consp b) (mb-calls (second b))))) (copy-list (second form)))
                   (mapcan #'mb-calls (copy-list (cddr form)))))
          ((and (consp form) (symbolp (car form)) (car form) (not (eq (car form) 'libc::ret))
                (eq (symbol-package (car form)) (find-package :libc)) (macro-function (car form)))
           (append (mb-calls (macroexpand-1 form)) (mapcan #'mb-calls (copy-list (cdr form)))))
          ((consp form) (append (mb-calls (car form)) (mapcan #'mb-calls (copy-list (cdr form)))))
          ((eq form 'libc::ret-tiny) (list "__xm_tinymul"))
          ((mb-entry form) (list (first (mb-entry form))))
          (t nil)))

  (defun mb-closure (names)
    (let ((out nil) (todo (copy-list names)))
      (loop while todo do
        (let ((n (pop todo)))
          (unless (member n out :test #'string=)
            (push n out)
            (let ((e (find n libc::*libc-table* :test #'string= :key #'first)))
              (unless e (error "os.clr: src/lib/libc declares no ~A" n))
              (setq todo (append todo (mb-calls (fifth e))))))))
      out)))

(defmacro define-clr-math (&rest names)
  `(progn
     ,@(loop for n in (mb-closure names)
             for e = (find n libc::*libc-table* :test #'string= :key #'first)
             for places = (mb-places e)
             for own = (loop for a in (second e) for p in places when p collect (cons (first a) p))
             for args = (loop for a in (second e) for p in places unless p collect a)
             collect `(defun ,(libc::libc-fn n) ,(mapcar #'first args)
                        (declare ,@(loop for (v type) in args collect `(type ,(libc::libc-type-name type) ,v)))
                        (block libc::libc ,@(mb-walk (fifth e) own))))))

(define-clr-math "sin" "cos" "tan" "asin" "acos" "atan" "atan2" "sinh" "cosh" "tanh" "asinh" "acosh" "atanh"
  "exp" "log" "log2" "log10" "pow" "cbrt" "fmod" "fma")
