;;;; dump.lisp - what the lifter's tests share: code put in an image by hand, and the function in the tables as text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(defun op-name (n) (first (nth n *dec-ops*)))

(defun dump-operand (x)
  (case (op-name (dv-op x))
    (const (format nil "$~X" (dv-imm x)))
    (addr (format nil "&~X" (dv-imm x)))
    (t (format nil "v~D" x))))

(defun dump ()
  "the blocks and values of the function in the tables"
  (loop for b from 1 to (db-count) unless (= (db-end b) 0)
        do (format t "B~D @~X preds ~D ~A~A~{ B~D~}~%" b (db-pc b) (db-npreds b) (nth (db-end b) '(none goto if switch return never))
                   (if (= (db-cond b) 0) "" (format nil " ~A" (dump-operand (db-cond b))))
                   (loop for k below (dec-nsuccs b) collect (dec-succ b k)))
           (loop with v = (db-first b) until (= v 0)
                 do (format t "   v~D:~D ~(~A~)" v (dv-width v) (op-name (dv-op v)))
                    (unless (= (dv-imm v) 0) (format t " #~X" (dv-imm v)))
                    (when (= (dv-op v) (dop call)) (format t " ~A of" (dump-operand (dv-a v))))
                    (dotimes (k (dec-nargs v)) (format t " ~A" (dump-operand (dec-arg v k))))
                    (terpri)
                    (setq v (dv-next v)))))

(defun put-code (addr words)
  "the 32-bit big-endian WORDS as a segment of code at ADDR"
  (let ((at *dec-bytes-end*))
    (dolist (w words)
      (dotimes (k 4)
        (setf (aref *dec-bytes* *dec-bytes-end*) (ldb (byte 8 (if (= *dec-big-endian* 1) (- 24 (* 8 k)) (* 8 k))) w))
        (incf *dec-bytes-end*)))
    (dec-image-add addr (* 4 (length words)) at +dec-seg-exec+ 0)))

(defun show-functions (lift walks)
  "every function lifted WALKS times by LIFT, the last time shown"
  (dotimes (p walks)
    (loop for f from 1 to (df-count)
          do (let ((r (funcall lift f)))
               (when (= p (1- walks))
                 (format t "== ~X size ~X ~A, arguments ~B ~B ~D, gives ~B~%" (df-addr f) (df-size f)
                         (if (= r 1) "lifted" (format nil "refused ~D" (df-why f)))
                         (aref *lf-sig-int* f) (aref *lf-sig-float* f) (aref *lf-sig-stack* f) (dec-lf-gives-back f))
                 (dump))))))
