;;;; surface.lisp - the windows' pictures: a surface for each top-level window, and the frame made of them
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A window's DC draws on the surface of the top-level window that it is in, from the window's own corner on. The
;;;; surface is a bitmap of 32 bits a pixel, first row first, made at the first drawing; a new size keeps what both sizes
;;;; have. To GDI a window's DC has a bitmap as a memory DC has one: a view (SURF-VIEW), the surface's pixels from the
;;;; window's corner on, as wide and high as both the window and the surface allow. So no drawing call knows of windows.
;;;;
;;;; The frame (SURF-PRESENT) is the client area of the host window's window, or with no host window (--headless) of the
;;;; top-level window shown first. The other top-level windows that are shown lie on it, the one shown last on top, each
;;;; where it is on the screen: the host has one window, and a program's dialogs are seen in it. It is made when
;;;; something was drawn, and goes to the presenter (W3D-HOOK-PICTURE, src/sys/win32/w32gfx); once a swap chain has shown
;;;; a picture, the window is its own.
;;;;
;;;; This is Wine's window surface ([WINE1118] dlls/win32u/dce.c, struct window_surface) with a desktop that composes.
;;;; Not done: a child that begins left of its top-level window or above it is not drawn (said once); a parent's drawing
;;;; is not cut out where its children are; a layered window's alpha.

(in-package :os.win32)

(declaim (type (simple-array u64 (#.+wnd-max+)) *surf-bmp*)
         (type (simple-array u32 (#.+wnd-max+)) *surf-order*)
         (type (simple-array u64 (#.+gdi-dce-max+)) *surf-views*)
         (type u32 *surf-clock* *surf-dirty* *surf-frame-bytes* *surf-said*)
         (type u64 *surf-frame* *surf-frames*))
(defparameter *surf-bmp* (make-array +wnd-max+ :element-type 'u64 :initial-element 0))       ; a top-level's surface
(defparameter *surf-order* (make-array +wnd-max+ :element-type 'u32 :initial-element 0))     ; when it was shown
(defparameter *surf-views* (make-array +gdi-dce-max+ :element-type 'u64 :initial-element 0)) ; a window DC's view
(defparameter *surf-clock* 0)
(defparameter *surf-dirty* 0)                        ; 1: something was drawn, shown or hidden
(defparameter *surf-frame* 0)                        ; the frame's pixels, R8G8B8A8
(defparameter *surf-frame-bytes* 0)
(defparameter *surf-frames* 0)                       ; the frames made
(defparameter *surf-said* 0)

(defun surf-reset ()
  (dotimes (i +wnd-max+) (setf (aref *surf-bmp* i) 0 (aref *surf-order* i) 0))
  (dotimes (i +gdi-dce-max+) (setf (aref *surf-views* i) 0))
  (setq *surf-clock* 0 *surf-dirty* 0 *surf-frame* 0 *surf-frame-bytes* 0 *surf-frames* 0 *surf-said* 0)
  nil)

(defun surf-size (s)
  "window S's client size, w | h << 16: the host's for the host window's"
  (declare (type u32 s))
  (if (= *wnd-host* s) (wrap 32 (host-win-get 0 win-size)) (wrap 32 (wnd-logical-size s))))

(defun surf-shown (s)
  "top-level window S is shown or raised: above all others"
  (declare (type u32 s))
  (incf *surf-clock*)
  (setf (aref *surf-order* s) *surf-clock*)
  (setq *surf-dirty* 1)
  nil)

(defun surf-free (s)
  "window S is no more"
  (declare (type u32 s))
  (when (/= (aref *surf-bmp* s) 0)
    (g32-delete-object (aref *surf-bmp* s))
    (setf (aref *surf-bmp* s) 0))
  (setf (aref *surf-order* s) 0)
  (setq *surf-dirty* 1)
  nil)

(defun surf-of (s)
  "the slot of top-level window S's surface, made or made anew at the window's size; +GDI-OBJ-MAX+ when there is none"
  (declare (type u32 s))
  (let* ((size (surf-size s)) (w (logand size #xFFFF)) (h (ash size -16)) (old (gdi-slot-of (aref *surf-bmp* s))))
    (declare (type u32 size w h old))
    (cond ((or (= w 0) (= h 0)) +gdi-obj-max+)
          ((and (< old +gdi-obj-max+) (= (aref *go-width* old) w) (= (aref *go-height* old) h)) old)
          (t (let* ((bmp (g32-bmp-create (sext 32 w) (sext 32 h) 1 32 0 1 0)) (new (gdi-slot-of bmp)))
               (declare (type u64 bmp) (type u32 new))
               (cond ((= bmp 0) +gdi-obj-max+)
                     ((= (aref *g32-bmp-bits* new) 0) (g32-delete-object bmp) +gdi-obj-max+)
                     (t (when (< old +gdi-obj-max+)
                          (let ((n (* 4 (min w (aref *go-width* old)))))
                            (declare (type u32 n))
                            (dotimes (y (min h (aref *go-height* old)))
                              (guest-move (g32-bmp-row-addr new (sext 32 y)) (g32-bmp-row-addr old (sext 32 y)) n)))
                          (g32-delete-object (aref *surf-bmp* s)))
                        (setf (aref *surf-bmp* s) bmp)
                        new)))))))

(defun surf-view (dc)
  "the slot of the bitmap that the window DC in slot DC draws on, +GDI-OBJ-MAX+ for the screen's and a window of no size"
  (declare (type u32 dc))
  (let* ((d (aref *go-dce* dc)) (win (if (= d 0) 0 (wnd-slot (aref *dce-hwnd* (- d 1))))) (s win) (x 0) (y 0))
    (declare (type u32 d win s) (type s32 x y))
    (when (or (= win 0) (= win +wnd-max+)) (return-from surf-view +gdi-obj-max+))
    ;; up to the top-level window, whose parent is the desktop (slot 0) or none (HWND_MESSAGE's)
    (dotimes (k +wnd-max+)
      (let ((p (wnd-parent-slot s)))
        (declare (type u32 p))
        (when (or (= p 0) (= p +wnd-max+)) (return))
        (setq x (+ x (aref *wn-left* s)) y (+ y (aref *wn-top* s)) s p)))
    (when (or (< x 0) (< y 0))
      (when (= *surf-said* 0)
        (setq *surf-said* 1)
        (say 0 "win32: a child window left of its top-level window or above it is not drawn"))
      (return-from surf-view +gdi-obj-max+))
    (let ((surf (surf-of s)) (size (surf-size win)))
      (declare (type u32 surf size))
      (when (or (= surf +gdi-obj-max+) (>= (wrap 32 x) (aref *go-width* surf)) (>= (wrap 32 y) (aref *go-height* surf)))
        (return-from surf-view +gdi-obj-max+))
      (when (= (aref *surf-views* (- d 1)) 0) (setf (aref *surf-views* (- d 1)) (gdi-bitmap-new 0 0)))
      (let ((v (gdi-slot-of (aref *surf-views* (- d 1)))))
        (declare (type u32 v))
        (when (< v +gdi-obj-max+)
          (setf (aref *go-width* v) (min (logand size #xFFFF) (- (aref *go-width* surf) (wrap 32 x)))
                (aref *go-height* v) (min (ash size -16) (- (aref *go-height* surf) (wrap 32 y)))
                (aref *g32-bmp-bpp* v) 32
                (aref *g32-bmp-planes* v) 1
                (aref *g32-bmp-topdown* v) 1
                (aref *g32-bmp-dib* v) 0
                (aref *g32-bmp-stride* v) (aref *g32-bmp-stride* surf)
                (aref *g32-bmp-size* v) 0
                (aref *g32-bmp-bits* v) (+ (aref *g32-bmp-bits* surf) (* (wrap 32 y) (aref *g32-bmp-stride* surf))
                                           (* 4 (wrap 32 x))))
          (setq *surf-dirty* 1))
        v))))

;;; ---- the frame ----------------------------------------------------------------------------------------

(defun surf-top-p (s)
  "window S is a top-level window that is shown"
  (declare (type u32 s))
  (and (/= s 0) (= (aref *wn-used* s) 1) (= (wnd-visible s) 1) (= (wnd-parent-slot s) 0)))

(defun surf-next (after)
  "the top-level window shown next after the order AFTER, +WND-MAX+ for none"
  (declare (type u32 after))
  (let ((best +wnd-max+))
    (declare (type u32 best))
    (dotimes (s +wnd-max+)
      (when (and (surf-top-p s) (> (aref *surf-order* s) after)
                 (or (= best +wnd-max+) (< (aref *surf-order* s) (aref *surf-order* best))))
        (setq best s)))
    best))

(defun surf-main ()
  "the window whose client area is the frame: the host window's, else the top-level window shown first, +WND-MAX+ for none"
  (if (< *wnd-host* +wnd-max+) *wnd-host* (surf-next 0)))

;; [WINESRC] server/window.c, window_from_point and child_window_from_point: a disabled child leaves the point to its
;; parent, and a layered transparent window to what is under it
(defun surf-hit-p (s x y)
  "the point X, Y of the screen is in window S, which takes it"
  (declare (type u32 s) (type s32 x y))
  (let ((left (wnd-screen-x s)) (top (wnd-screen-y s)) (through (logior +wnd-ws-ex-layered+ +wnd-ws-ex-transparent+)))
    (declare (type s32 left top) (type u32 through))
    (and (>= x left) (>= y top)
         (< x (+ left (- (aref *wn-right* s) (aref *wn-left* s)))) (< y (+ top (- (aref *wn-bottom* s) (aref *wn-top* s))))
         (/= (logand (aref *wn-exstyle* s) through) through))))
(defun surf-hit (x y)
  "the window seen at X, Y of the screen: of the top-level windows the highest, in it the innermost child -> its slot, 0
   (the desktop) for none. A child made later is taken to be the higher"
  (declare (type s32 x y))
  (let ((best 0) (main (surf-main)) (order 0))
    (declare (type u32 best main order))
    (dotimes (s +wnd-max+)
      (when (and (surf-top-p s) (surf-hit-p s x y)
                 ;; the frame's own window is under all others (SURF-FRAME)
                 (or (= best 0) (and (/= s main) (or (= best main) (> (aref *surf-order* s) order)))))
        (setq best s order (aref *surf-order* s))))
    (when (/= best 0)
      (dotimes (depth +wnd-max+)
        (let ((in 0))
          (declare (type u32 in))
          (dotimes (s +wnd-max+)
            (when (and (/= s 0) (= (aref *wn-used* s) 1) (= (wnd-visible s) 1) (= (wnd-parent-slot s) best)
                       (= (logand (aref *wn-style* s) +wnd-ws-disabled+) 0) (surf-hit-p s x y))
              (setq in s)))
          (when (= in 0) (return))
          (setq best in))))
    best))

(defun surf-compose (s x y w h)
  "window S's surface on the frame of W by H pixels, its corner at (X, Y)"
  (declare (type u32 s w h) (type s32 x y))
  (let ((surf (gdi-slot-of (aref *surf-bmp* s))))
    (declare (type u32 surf))
    (when (< surf +gdi-obj-max+)
      (let* ((x0 (max 0 x)) (y0 (max 0 y)) (x1 (min (sext 32 w) (+ x (sext 32 (aref *go-width* surf)))))
             (y1 (min (sext 32 h) (+ y (sext 32 (aref *go-height* surf))))))
        (declare (type s32 x0 y0 x1 y1))
        (loop for j of-type s32 from y0 below y1
              do (let ((from (+ (g32-bmp-row-addr surf (- j y)) (* 4 (wrap 32 (- x0 x)))))
                       (to (+ *surf-frame* (* 4 (+ (* (wrap 32 j) w) (wrap 32 x0))))))
                   (declare (type u64 from to))
                   ;; B, G, R, unused to R, G, B and an opaque alpha
                   (dotimes (i (wrap 32 (max 0 (- x1 x0))))
                     (let ((v (mem-read 32 (+ from (* 4 i)) :le)))
                       (declare (type u32 v))
                       (mem-write 32 (+ to (* 4 i))
                                  (logior #xFF000000 (logand v #xFF00) (ash (logand v #xFF) 16) (logand (ash v -16) #xFF))
                                  :le))))))))
  nil)

(defun surf-frame ()
  "the frame made -> its size, w | h << 16, 0 when no window is shown"
  (let* ((main (surf-main)) (size (if (= main +wnd-max+) 0 (surf-size main)))
         (w (logand size #xFFFF)) (h (ash size -16)) (need (* 4 w h)) (at 0))
    (declare (type u32 main size w h need at))
    (when (or (= need 0) (> need #x4000000)) (return-from surf-frame 0))
    (when (> need *surf-frame-bytes*)
      (when (/= *surf-frame* 0) (vm-free *surf-frame*))
      (setq *surf-frame* (vm-alloc need) *surf-frame-bytes* (if (= *surf-frame* 0) 0 need))
      (when (= *surf-frame* 0) (return-from surf-frame 0)))
    (dotimes (i (* w h)) (mem-write 32 (+ *surf-frame* (* 4 i)) #xFF000000 :le))
    (surf-compose main 0 0 w h)
    (dotimes (k +wnd-max+)
      (let ((s (surf-next at)))
        (declare (type u32 s))
        (when (= s +wnd-max+) (return))
        (setq at (aref *surf-order* s))
        (when (/= s main)
          (surf-compose s (- (aref *wn-left* s) (aref *wn-left* main)) (- (aref *wn-top* s) (aref *wn-top* main)) w h))))
    size))

(defun surf-present ()
  "between two slices of the run: what was drawn since is shown"
  (when (= *surf-dirty* 1)
    (setq *surf-dirty* 0)
    (when (= *d3-presents* 0)
      (let ((size (surf-frame)))
        (declare (type u32 size))
        (when (/= size 0)
          (setq *surf-frames* (wrap 64 (+ *surf-frames* 1)))
          (w3d-hook-picture *surf-frame* (logand size #xFFFF) (ash size -16))))))
  nil)
