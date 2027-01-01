;;;; media_used.lisp - a program that opens one decoder, for media_used.cmake: the others are not in its object.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :lib)

(defun main ()
  (let ((h (media-lisp-open media-jpeg)) (sum 0))
    (declare (type s32 h) (type u32 sum))
    (when (>= h 0)
      (let ((hu (the u32 h)))
        (when (= (media-lisp-decode hu 0) 1)
          (setq sum (media-lisp-pic-word hu 0 0))
          (media-lisp-flush hu))
        (media-lisp-close hu)))
    (format t "~D~%" sum)))
