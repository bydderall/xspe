;;;; surface.lisp - win32_surface: what windows draw, and the frame made of them (src/os/win32/nt/surface.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A window of 60 by 40 at (100, 100) with a child of 30 by 30 at (50, 20) in it, which reaches past its right side and
;;;; its bottom, and a second top-level window of 20 by 10 at (110, 105). No host window: the frame is the first one's.

(in-package :os.win32)

(defvar *t-fail* 0)
(defun t-check (what got want)
  (unless (equal got want)
    (incf *t-fail*)
    (format t "FAIL: ~A: got ~S, want ~S~%" what got want)))

(defvar *t-shown* nil)
(defparameter *d3-presents* 0)                       ; d3d/d3dobj.lisp's, which is not loaded
(defun w3d-hook-picture (ea width height)
  (push (list (if (= ea *surf-frame*) 1 0) width height) *t-shown*)
  1)

(defun t-window (s parent left top width height)
  "window slot S, shown -> its HWND"
  (setf (aref *wn-used* s) 1 (aref *wn-parent* s) parent (aref *wn-owner* s) 0 (aref *wn-style* s) +wnd-ws-visible+
        (aref *wn-exstyle* s) 0 (aref *wn-class* s) 0)
  (wnd-rect-set s left top width height)
  (surf-shown s)
  (wnd-handle s))
(defun t-fill (hwnd x0 y0 x1 y1 color)
  (let ((dc (gdi-get-dcex hwnd +dcx-usestyle+)))
    (g32-ensure-init)
    (g32-fill-box (gdi-dc-ptr dc) x0 y0 x1 y1 color)
    (gdi-release-dc dc)))
(defun t-at (x y w) (mem-read 32 (+ *surf-frame* (* 4 (+ x (* y w)))) :le))

(obj-reset) (thread-reset) (vm-reset) (sy-reset) (file-reset) (wnd-reset) (surf-reset)
(let* ((a (t-window 1 +wnd-desktop+ 100 100 60 40)) (child (t-window 2 a 50 20 30 30)) (b (t-window 3 +wnd-desktop+ 110 105 20 10)))
  ;; COLORREF is 00BBGGRR, the frame R, G, B, A from the low byte up
  (t-fill a 0 0 1000 1000 #x000080)
  (t-fill child 0 0 1000 1000 #x00FF00)
  (t-fill b -5 -5 1000 1000 #xFF0000)
  (surf-present)
  (t-check "a frame shown, as large as the first window" *t-shown* '((1 60 40)))
  (t-check "the first window" (list (t-at 0 0 60) (t-at 49 39 60)) '(#xFF000080 #xFF000080))
  (t-check "the child, cut at the window's sides" (list (t-at 50 20 60) (t-at 59 39 60) (t-at 50 19 60))
           '(#xFF00FF00 #xFF00FF00 #xFF000080))
  (t-check "the second window on it" (list (t-at 10 5 60) (t-at 29 14 60) (t-at 30 14 60) (t-at 9 5 60))
           '(#xFFFF0000 #xFFFF0000 #xFF000080 #xFF000080))
  (surf-present)
  (t-check "nothing drawn, nothing shown" (length *t-shown*) 1)
  ;; the pointer: the highest window at a place, its innermost child, and the message with the place in it
  (flet ((hit (x y) (wnd-handle (surf-hit x y)))
         (click (x y)
           (setq *msg-n* 0)
           (msg-pointer (logior (ash 1 32) (ash (ceiling (* x 65536) 60) 16) (ceiling (* y 65536) 40)) 0 0)
           (msg-pointer 0 0 0)
           (loop for i below *msg-n*
                 collect (list (aref *msg-hwnd* i) (aref *msg-msg* i) (aref *msg-lp* i) (aref *msg-x* i) (aref *msg-y* i)))))
    (t-check "the windows at a place" (list (hit 100 100) (hit 110 105) (hit 155 125) (hit 99 100) (hit 160 125))
             (list a b child (wnd-handle 0) (wnd-handle 0)))
    (t-check "a click on the second window" (click 15 8)
             (list (list b #x200 (logior 5 (ash 3 16)) 115 108) (list b #x201 (logior 5 (ash 3 16)) 115 108)
                   (list b #x202 (logior 5 (ash 3 16)) 115 108)))
    (t-check "a click on the child" (mapcar #'third (click 52 23)) (loop repeat 3 collect (logior 2 (ash 3 16))))
    (setf (aref *wn-style* 2) (logior +wnd-ws-visible+ +wnd-ws-disabled+))
    (t-check "a disabled child's is its parent's" (mapcar #'first (click 53 23)) (list a a a))
    (setf (aref *wn-style* 1) (logior +wnd-ws-visible+ +wnd-ws-disabled+))
    (t-check "a disabled window has none" (click 2 2) nil)
    (setq *msg-cap* b)
    (t-check "the capture has all" (mapcar #'first (click 3 3)) (list b b b))
    (t-check "left of it and above" (third (first (click 4 4))) (logior #xFFFA (ash #xFFFF 16)))
    (setq *msg-cap* 0)
    (setf (aref *wn-style* 1) +wnd-ws-visible+ (aref *wn-style* 2) +wnd-ws-visible+))
  ;; the second window hidden: what was under it is there, without a new drawing
  (setf (aref *wn-style* 3) 0) (setq *surf-dirty* 1)
  (surf-present)
  (t-check "the window under it" (t-at 10 5 60) #xFF000080)
  ;; a memory DC's picture on a window, past the window's corner
  (let ((dc (gdi-get-dcex a +dcx-usestyle+)) (mem (gdi-create-compatible-dc 0)) (bmp (g32-bmp-create 8 8 1 32 0 1 0)))
    (g32-select-bitmap (gdi-dc-ptr mem) bmp)
    (g32-fill-box (gdi-dc-ptr mem) 0 0 8 8 #x112233)
    (t-check "BitBlt" (g32-bitblt dc -4 36 8 8 mem 0 0 #x00CC0020) 1)
    (gdi-release-dc dc))
  ;; a new size keeps the picture; the rest is black
  (wnd-rect-set 1 100 100 80 50)
  (t-fill a 79 49 80 50 #xFFFFFF)
  (surf-present)
  (t-check "the larger frame" (car *t-shown*) '(1 80 50))
  (t-check "its picture" (list (t-at 0 36 80) (t-at 3 39 80) (t-at 4 39 80) (t-at 0 35 80)) '(#xFF112233 #xFF112233 #xFF000080 #xFF000080))
  (t-check "the new room" (list (t-at 70 10 80) (t-at 79 49 80)) '(#xFF000000 #xFFFFFFFF))
  ;; left of the window: refused, and no byte before the surface is written
  (wnd-rect-set 2 -5 0 30 30)
  (t-fill child 0 0 10 10 #x123456)
  (surf-present)
  (t-check "a child left of the window" (t-at 0 0 80) #xFF000080)
  (surf-free 1)
  (t-check "a window that is no more" (aref *surf-bmp* 1) 0))

(if (= *t-fail* 0)
    (format t "PASS: the windows' surfaces~%")
    (format t "FAIL: ~D checks~%" *t-fail*))
