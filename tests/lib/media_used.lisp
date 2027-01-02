;;;; media_used.lisp - a program that opens one decoder, for media_used.cmake: the others are not in its object.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :lib)

(define-entry main "main" ()
  (let ((h (media-lisp-open media-jpeg)) (sum 0))
    (declare (type s32 h) (type u32 sum))
    (when (>= h 0)
      (let ((hu (wrap 32 h)) (n (mem-read 32 4 :le)))
        (declare (type u32 hu n))
        (media-lisp-input hu 8 n)
        (when (= (media-lisp-decode hu n) 1)
          (setq sum (media-lisp-pic-word hu 4 0))
          (media-lisp-flush hu))
        (media-lisp-close hu)))
    (host-write-udec sum)
    nil))
