;;;; sxgrv_sugar.lisp - CL sugar desugaring and non-:cl passthrough in sx (src/present/sxgrv.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *sxs-in* (make-array 8 :element-type 'u32 :initial-contents '(#xFFFFFFFD #xFFFFFFFF 0 1 2 4 5 7)))
(defparameter *sxs-out* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *sxs-frame* (make-array 8192 :element-type 'u32 :initial-element 0))
(defvar *sxs-banks* (make-array 4096 :element-type 'u32 :initial-element 0))

(defun isel::grvrun-load (binding addr)
  (declare (type u32 binding addr))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (if (and (= binding 3) (< w 8)) (aref *sxs-in* w) 0)))

(defun isel::grvrun-store (binding addr val)
  (declare (type u32 binding addr val))
  (let ((w (ash addr -2)))
    (declare (type u32 w))
    (when (and (= binding 2) (< w 8)) (setf (aref *sxs-out* w) val)))
  nil)

(defun sxs-run (label build expected)
  (sx-begin)
  (let* ((lane (sx-gid 0))
         (x (sx (up lane)))
         (res (funcall build x)))
    (sxg-store 2 (sx (ash lane 2)) res))
  (sx-end)
  (dotimes (i 8) (setf (aref *sxs-out* i) 0))
  (setf (aref *sxs-frame* isel::+gf-ctl+) 255
        (aref *sxs-frame* isel::+gf-param+) 0)
  (isel::grvrun-prepare)
  (let ((why (isel::grvrun-wave *sxs-frame* *sxs-banks* 0 0 0 0)))
    (unless (= why 0)
      (error "present_sxgrv_sugar: ~A grvrun-wave why=~D" label why)))
  (dotimes (i 8)
    (let ((got (aref *sxs-out* i))
          (want (ldb (byte 32 0) (nth i expected))))
      (unless (= got want)
        (error "present_sxgrv_sugar: ~A lane ~D: got ~D, want ~D" label i got want))))
  (format t "~A: ok~%" label))

(sxs-run "1+" (lambda (x) (sx (1+ x))) '(-2 0 1 2 3 5 6 8))
(sxs-run "1-" (lambda (x) (sx (1- x))) '(-4 -2 -1 0 1 3 4 6))
(sxs-run "zerop" (lambda (x) (sx (if (zerop x) 1 0))) '(0 0 1 0 0 0 0 0))
(sxs-run "plusp" (lambda (x) (sx (if (plusp x) 1 0))) '(0 0 0 1 1 1 1 1))
(sxs-run "minusp" (lambda (x) (sx (if (minusp x) 1 0))) '(1 1 0 0 0 0 0 0))
(sxs-run "evenp" (lambda (x) (sx (if (evenp x) 1 0))) '(0 0 1 0 1 1 0 0))
(sxs-run "oddp" (lambda (x) (sx (if (oddp x) 1 0))) '(1 1 0 1 0 0 1 1))
(sxs-run "cond" (lambda (x) (sx (cond ((zerop x) 10) ((evenp x) 20) (t 30)))) '(30 30 10 30 20 20 30 30))
(sxs-run "case" (lambda (x) (sx (case x (0 100) ((1 2) 200) (otherwise 300)))) '(300 300 100 200 200 300 300 300))

;; Legitimate non-:cl host passthrough still returns the form untouched
(assert (equal (sxg-compile '(sxg-const 7)) '(sxg-const 7)))
(format t "passthrough: ok~%")
