;;;; recog_snap.lisp - regression for passrecog snapshot pool exhaustion (256 live bindings + 9 nested IFs)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(declaim (type (simple-array (unsigned-byte 32) (256)) *rgs-flag* *rgs-out*))
(defvar *rgs-flag* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *rgs-out* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))

(defmacro rgs-deep-if-body ()
  (let* ((vars1 (loop for k from 0 below 128 collect (intern (format nil "V~D" k) :core)))
         (vars2 (loop for k from 128 below 256 collect (intern (format nil "V~D" k) :core)))
         (binds1 (loop for v in vars1 for k from 0 collect `(,v (logand (+ i ,k) #xFFFF))))
         (binds2 (loop for v in vars2 for k from 128 collect `(,v (logand (+ i ,k) #xFFFF))))
         (nested `(setf (aref *rgs-out* i) ,(car vars1))))
    (loop for lvl from 8 downto 0 do
      (setq nested `(if (= (aref *rgs-flag* i) ,lvl)
                        (setf (aref *rgs-out* i) ,(nth lvl vars1))
                        ,nested)))
    `(let ,binds1
       (declare (type (unsigned-byte 32) ,@vars1))
       (let ,binds2
         (declare (type (unsigned-byte 32) ,@vars2))
         ,nested))))

(defun rc-deep-if (n)
  (declare (type (unsigned-byte 8) n))
  (dotimes (i n)
    (rgs-deep-if-body))
  (aref *rgs-out* 0))

(define-entry main "main" ()
  (host-write-udec (rc-deep-if 4))
  (host-newline))
