;;;; dwrite.lisp - win32_dwrite: the Unix library of dwrite.dll (src/os/win32/nt/dwrite.lisp) on testfont.lisp's font
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parameters are laid out as a 64-bit dwrite.dll lays them out.

(in-package :os.win32)

(defvar *t-fail* 0)
(defun t-check (what got want)
  (unless (equal got want)
    (incf *t-fail*)
    (format t "FAIL: ~A: got ~S, want ~S~%" what got want)))

(defmacro t-unix (code)
  "the call CODE with the parameters at +T-ARGS+"
  `(let ((args +t-args+))
     (declare (ignorable args))
     ,@(third (find-if (lambda (e) (and (string-equal (first e) "dwrite.dll") (eql (second e) code))) *win32-unix*))))

(defconstant +t-args+ #x12000)
(defconstant +t-out+ #x12100)
(defconstant +t-font+ #x20000)
(defun u32s (off &rest vs) (loop for v in vs for k from 0 do (mem-write 32 (+ +t-args+ off (* 4 k)) (wrap 32 v) :le)))
(defun u64s (off &rest vs) (loop for v in vs for k from 0 do (mem-write 64 (+ +t-args+ off (* 8 k)) v :le)))
(defun floats (off &rest vs) (loop for v in vs for k from 0 do (mem-write 32 (+ +t-args+ off (* 4 k)) (f32-bits v) :le)))
(defun longs (a n) (loop for i below n collect (sext 32 (mem-read 32 (+ a (* 4 i)) :le))))
(defun reals (a n) (loop for i below n collect (bits-f32 (mem-read 32 (+ a (* 4 i)) :le))))
(defun row (a n) (loop for i below n collect (mem-read 8 (+ a i))))

(obj-reset) (thread-reset) (vm-reset) (sy-reset) (file-reset) (font-reset) (dw-reset)
(t-check "process_attach" (t-unix 0) 0)
(defvar *t-bytes* (make-font "Symbols" 400 0 0))
(loop for b across *t-bytes* for i from 0 do (mem-write 8 (+ +t-font+ i) b))
(u64s 0 +t-font+ (length *t-bytes*) 0 +t-out+)
(t-check "a font of symbols" (list (t-unix 2) (mem-read 64 +t-out+ :le)) '(0 1))
(u64s 0 +t-font+ 40 0 +t-out+)
(t-check "no font" (list (t-unix 2) (mem-read 64 +t-out+ :le)) '(#xC0000001 0))
(u64s 0 1 +t-out+)
(t-check "the glyphs' count" (list (t-unix 5) (longs +t-out+ 1)) '(0 (3)))
(u64s 0 7 +t-out+)
(t-check "no such object" (t-unix 5) #xC0000001)

;; get_glyph_advance: object, glyph, mode, em size, where
(u64s 0 1) (u32s 8 1 0) (floats 16 20.75) (u64s 24 +t-out+ (+ +t-out+ 4))
(t-check "an advance, of whole pixels" (list (t-unix 6) (longs +t-out+ 2)) '(0 (12 1)))
(u32s 8 2)
(t-check "a space's" (list (t-unix 6) (longs +t-out+ 2)) '(0 (5 0)))

;; get_design_glyph_metrics: object, simulations, glyph, units to the em, ascent
(u64s 0 1) (u32s 8 0 1 1000 800) (u64s 24 +t-out+)
(t-check "a glyph's metrics" (list (t-unix 9) (longs +t-out+ 7)) '(0 (50 600 50 100 1000 200 800)))

;; get_glyph_bbox: object, simulations, glyph, em size, matrix
(defun t-box (simulations m11 m12 m21 m22)
  (u64s 0 1) (u32s 8 simulations 1) (floats 16 20.0 m11 m12 m21 m22) (u64s 40 +t-out+)
  (list (t-unix 7) (longs +t-out+ 4)))
(t-check "a box" (t-box 0 1.0 0.0 0.0 1.0) '(0 (1 -14 11 0)))
(t-check "a box three times as wide" (t-box 0 3.0 0.0 0.0 1.0) '(0 (3 -14 33 0)))
(t-check "a box turned right" (t-box 0 0.0 1.0 -1.0 0.0) '(0 (0 1 14 11)))
(t-check "a box slanted by a third" (t-box 2 1.0 0.0 0.0 1.0) '(0 (1 -14 16 0)))

;; get_glyph_bitmap: object, simulations, glyph, mode, em size, matrix, box, pitch, bitmap, is_1bpp
(defun t-draw (mode left top right bottom pitch)
  (u64s 0 1) (u32s 8 0 1 mode) (floats 20 20.0 1.0 0.0 0.0 1.0) (u32s 40 left top right bottom pitch)
  (u64s 64 +t-out+ (+ +t-out+ 2048))
  (guest-zero +t-out+ 2048)
  (list (t-unix 8) (mem-read 32 (+ +t-out+ 2048) :le)))
(t-check "greys" (t-draw 5 0 -15 12 1 16) '(0 0))
(t-check "its rows" (list (row +t-out+ 12) (row (+ +t-out+ 16) 13) (row (+ +t-out+ (* 16 14)) 2) (row (+ +t-out+ (* 16 15)) 2))
         '((0 0 0 0 0 0 0 0 0 0 0 0) (0 255 255 255 255 255 255 255 255 255 255 0 0) (0 255) (0 0)))
(t-check "one bit" (list (t-draw 1 1 -14 11 0 4) (row +t-out+ 5)) '((0 1) (255 192 0 0 255)))
(t-check "a box smaller than the glyph" (list (t-draw 5 3 -4 5 -2 4) (row +t-out+ 9)) '((0 0) (255 255 0 0 255 255 0 0 0)))
(t-check "rows that are too short" (car (t-draw 5 0 0 9 9 8)) #xC000000D)

;; get_glyph_outline: object, simulations, glyph, em size, where
(u64s 0 1) (u32s 8 0 1) (floats 16 20.0) (u64s 24 +t-out+)
(guest-zero +t-out+ 48)
(t-check "the counts" (list (t-unix 4) (mem-read 64 (+ +t-out+ 8) :le) (mem-read 64 (+ +t-out+ 32) :le)) '(0 6 5))
(loop for (off v) in `((0 ,(+ +t-out+ 64)) (8 0) (16 6) (24 ,(+ +t-out+ 128)) (32 0) (40 5)) do (mem-write 64 (+ +t-out+ off) v :le))
(t-check "the tags" (list (t-unix 4) (row (+ +t-out+ 64) 6)) '(0 (0 2 2 2 2 1)))
(t-check "the points" (reals (+ +t-out+ 128) 10) '(1.0 0.0 1.0 -14.0 11.0 -14.0 11.0 0.0 1.0 0.0))
(u64s 0 1)
(t-check "release_font_object" (t-unix 3) 0)
(u64s 0 1 +t-out+)
(t-check "it is no more" (t-unix 5) #xC0000001)

(if (= *t-fail* 0)
    (format t "PASS: dwrite's outlines~%")
    (format t "FAIL: ~D checks~%" *t-fail*))
