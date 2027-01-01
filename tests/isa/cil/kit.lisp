;;;; tests/isa/cil/kit.lisp - records, methods and runs for the CIL tests: everything through CIL-INVOKE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defvar *failed* 0)
(defun chk (name got want)
  (let ((*print-pretty* nil))
    (unless (equal got want)
      (format t "FAIL ~A: got ~S want ~S~%" name got want)
      (incf *failed*))))
(defun chk-done (test)
  (format t "~A: ~:[failed~;all passed~]~%" test (= *failed* 0))
  (when (/= *failed* 0) (error "~A failed" test)))

(defun fresh ()
  (let ((cpu (make-cil)))
    (cil-reset cpu)
    (setf (cil-heap cpu) #x8000
          (cil-hend cpu) #xF000
          (cil-lmem cpu) #xF000
          (cil-lend cpu) #xF800)
    cpu))

;;; records: types and fields at #x4000, methods at #x20000 (#x100 apart), their code at #x30000 (#x200 apart)
(defvar *types* #x4000)
(defvar *methods* 0)
(defvar *tokens* nil "name -> record")

(defun words (at list) (with-isa (cil) (loop for x in list for a from at by 4 do (set-mem 32 a x))))
(defun token (name) (if (integerp name) name (or (cdr (assoc name *tokens*)) (error "no record ~S" name))))
(defun name-record (name at) (push (cons name at) *tokens*) at)

(defun a-type (name kind size &key (flags 0) (parent 0) (elem 0) (vtable nil))
  (let ((at *types*))
    (incf *types* #xC0)
    (words at (loop repeat 48 collect 0))
    (with-isa (cil)
      (set-mem 32 (+ at +typ-size+) size)
      (set-mem 32 (+ at +typ-kind+) kind)
      (set-mem 32 (+ at +typ-flags+) flags)
      (set-mem 32 (+ at +typ-parent+) (token parent))
      (set-mem 32 (+ at +typ-elem+) (token elem)))
    (when vtable (set-vtable at vtable))
    (name-record name at)))

(defun set-vtable (type methods)
  (let ((at (token type)))
    (words (+ at #x60) (mapcar #'token methods))
    (with-isa (cil)
      (set-mem 32 (+ at +typ-vtable+) (+ at #x60))
      (set-mem 32 (+ at +typ-n-vtable+) (length methods)))))

(defun a-field (name off type &optional (flags 0))
  (let ((at *types*))
    (incf *types* #x20)
    (words at (list off 0 (token type) flags #x04000001 0))
    (name-record name at)))

(defun next-method () "where the next method's record goes" (+ #x20000 (* #x100 *methods*)))
(defun a-method (name code &key locals args result (owner 0) (flags 0) (vslot +vslot-none+) eh)
  "LOCALS, ARGS and RESULT are types' names. EH: (kind try end handler end class-or-filter), places as labels"
  (let* ((i *methods*) (at (next-method)) (code-at (+ #x30000 (* #x200 i))))
    (incf *methods*)
    (name-record name at)
    (multiple-value-bind (bytes labels) (cil-assemble (car (last (cil-models))) code *tokens*)
      (cil-seed-method at code-at (length locals) (length args) 8 (if result +ret-val+ +ret-void+) bytes)
      (words (+ at #x40) (mapcar #'token (append locals args (and result (list result)))))
      (with-isa (cil)
        (set-mem 32 (+ at +mth-locals-sig+) (+ at #x40))
        (set-mem 32 (+ at +mth-owner+) (token owner))
        (set-mem 32 (+ at +mth-flags+) flags)
        (set-mem 32 (+ at +mth-vslot+) vslot)
        (when eh
          (set-mem 32 (+ at +mth-eh+) (+ at #x80))
          (set-mem 32 (+ at +mth-n-eh+) (length eh))))
      (flet ((place (l) (or (cdr (assoc l labels)) (error "no label ~S" l))))
        (loop for (kind try try-end handler handler-end class) in eh
              for a from (+ at #x80) by +ehc-size+
              do (words a (list kind (place try) (- (place try-end) (place try))
                                (place handler) (- (place handler-end) (place handler))
                                (cond ((= kind +eh-filter+) (place class)) (class (token class)) (t 0)))))))
    at))

(defun call-it (method &rest args)
  "(:ok VALUE KIND) of METHOD on ARGS, int32s; (:exc CODE) when it did not return. And the machine"
  (let ((cpu (fresh)))
    (with-isa (cil) (dolist (a args) (push-typed (wrap 64 a) +k-i4+)))
    (values (if (= (cil-invoke cpu (token method)) 1)
                (list :ok (aref (cil-slots cpu) 0) (aref (cil-kinds cpu) 0))
                (list :exc (cil-exc cpu)))
            cpu)))

(defvar *anon* 0)
(defun run-code (code &rest keys)
  (let ((name (intern (format nil "ANON~D" (incf *anon*)) :isa.cil)))
    (apply #'a-method name code keys)
    (call-it name)))

(a-type 'i4t +et-i4+ 12 :flags +typf-value+)
(a-type 'i8t +et-i8+ 16 :flags +typf-value+)
(a-type 'r4t +et-r4+ 12 :flags +typf-value+)
(a-type 'r8t +et-r8+ 16 :flags +typf-value+)
(a-type 'booleant +et-boolean+ 9 :flags +typf-value+)
(a-type 'nintt +et-i+ 16 :flags +typf-value+)
(a-type 'objectt +et-object+ 8)
