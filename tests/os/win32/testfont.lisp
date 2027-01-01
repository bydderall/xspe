;;;; testfont.lisp - a TrueType font made for win32_font and win32_dwrite
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 1000 units to the em, 800 above the base line and 200 below. Glyph 0 is a block; 1, "A", a block 500 wide and 700
;;;; high, 50 from the pen, 600 to the next character; 2, the space, has no outline. MORE units are added to the "A".
;;;; KIND is the encoding of its table of characters: 1 Unicode's, 0 the symbols'.

(in-package :os.win32)

(defun be (n v) (loop for i from (- n 1) downto 0 collect (logand (ash v (* -8 i)) 255)))
(defun w (&rest vs) (loop for v in vs append (be 2 v)))
(defun pad (bytes) (append bytes (loop repeat (mod (- (length bytes)) 4) collect 0)))
(defun block-glyph (x0 y0 x1 y1)
  (append (w 1 x0 y0 x1 y1) (w 3) (w 0) '(1 1 1 1) (w x0 0 (- x1 x0) 0) (w y0 (- y1 y0) 0 (- y0 y1))))
(defun name-table (names)
  (let ((at 0) (records nil) (text nil))
    (loop for (id s) in names
          do (setq records (append records (w 3 1 #x409 id (* 2 (length s)) at))
                   text (append text (loop for c across s append (w (char-code c)))))
             (incf at (* 2 (length s))))
    (append (w 0 (length names) (+ 6 (* 12 (length names)))) records text)))
(defun make-font (style weight more &optional (kind 1))
  (let* ((glyphs (list (pad (block-glyph 100 0 300 400)) (pad (block-glyph 50 0 (+ 550 more) 700)) nil))
         (loca (loop with at = 0 for g in (append glyphs '(nil)) append (be 4 at) do (incf at (length g))))
         (tables
           (list (list "OS/2" (append (w 4 500 weight 5 0) (w 1 2 3 4 5 6 7 8 50 300 0) '(2 11 6 4 3 5 4 4 2 4) (be 4 1) (be 4 0)
                                      (be 4 0) (be 4 0) (be 4 0) (w (if (> weight 600) #x20 #x40) 32 65 750 -250 90 800 200)
                                      (be 4 5) (be 4 0) (w 510 710 0 32 1)))
                 (list "cmap" (append (w 0 1 3 kind) (be 4 12)
                                      (w 4 40 0 6 4 1 2) (w 32 65 #xFFFF 0) (w 32 65 #xFFFF) (w (- 2 32) (- 1 65) 1) (w 0 0 0)))
                 (list "glyf" (apply #'append glyphs))
                 (list "head" (append (be 4 #x10000) (be 4 0) (be 4 0) (be 4 #x5F0F3CF5) (w 0 1000) (be 8 0) (be 8 0)
                                      (w 50 0 (+ 550 more) 700 0 8 2 1 0)))
                 (list "hhea" (append (be 4 #x10000) (w 800 -200 90 600 50 -10 600 1 0 0 0 0 0 0 0) (w 3)))
                 (list "hmtx" (w 400 100 (+ 600 more) 50 250 0))
                 (list "loca" loca)
                 (list "maxp" (append (be 4 #x10000) (w 3) (loop repeat 26 collect 0)))
                 (list "name" (name-table `((1 "Test Sans") (2 ,style) (3 "unique") (4 ,(concatenate 'string "Test Sans " style)))))
                 (list "post" (append (be 4 #x30000) (be 4 0) (w -100 50) (be 4 0) (loop repeat 16 collect 0)))))
         (at (+ 12 (* 16 (length tables)))) (dir nil) (data nil))
    (loop for (tag bytes) in tables
          do (setq dir (append dir (map 'list #'char-code tag) (be 4 0) (be 4 at) (be 4 (length bytes)))
                   data (append data (pad bytes)))
             (incf at (length (pad bytes))))
    (coerce (append (be 4 #x10000) (w (length tables) 0 0 0) dir data) 'vector)))
