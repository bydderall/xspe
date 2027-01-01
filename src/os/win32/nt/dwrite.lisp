;;;; dwrite.lisp - the Unix library of Wine's dwrite.dll: the fonts' outlines, for DirectWrite
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wine's dwrite.dll reads a font's tables itself and asks its Unix library, which is FreeType there, for what needs the
;;;; outlines ([WINE1118] dlls/dwrite/unixlib.h, the structures and the calls' numbers; dlls/dwrite/freetype.c, what they
;;;; give). Here it is src/lib/truetype.lisp on the font as the program has it in memory. A font object is its number, 1
;;;; and on. The parameters are laid out for the program's word: W is its bytes, and what stands before a pointer is
;;;; padded to it. An em size is whole pixels, as there.
;;;;
;;;; Not done: hinting, a font of a collection but its first, made-up bold (DWRITE_FONT_SIMULATIONS_BOLD, said once).

(in-package :os.win32)

(defconstant +dw-faces+ 256)
(declaim (type (simple-array u32 (256)) *dw-ea* *dw-size*) (type u32 *dw-open* *dw-said*))
(defparameter *dw-ea* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *dw-size* (make-array 256 :element-type 'u32 :initial-element 0)) ; 0: not in use
(defparameter *dw-ttf* (make-ttf))      ; the object used last
(defparameter *dw-open* 0)              ; its number, 0 for none
(defparameter *dw-said* 0)

(defun dw-reset ()
  (dotimes (i +dw-faces+) (setf (aref *dw-size* i) 0))
  (setq *dw-open* 0 *dw-said* 0)
  nil)

(defun dw-use (args)
  "the font object that the call's parameters begin with is the one in *DW-TTF* -> 1, 0 when there is none such"
  (declare (type u64 args))
  (let ((n (mem-read 64 args :le)))
    (declare (type u64 n))
    (cond ((or (= n 0) (> n +dw-faces+) (= (aref *dw-size* (- n 1)) 0)) 0)
          ((= n *dw-open*) 1)
          (t (ttf-named *dw-ttf* 0 0)
             (setq *dw-open* 0)
             (if (= (ttf-open *dw-ttf* (aref *dw-ea* (- n 1)) (aref *dw-size* (- n 1))) 0)
                 (progn (setq *dw-open* (wrap 32 n)) 1)
                 0)))))

(defun dw-fixed (ea)
  "the float at EA in 1/65536, 16 at most"
  (declare (type u64 ea))
  (let ((v (bits-f32 (mem-read 32 ea :le))))
    (declare (type single-float v))
    (cond ((> v 16.0) 1048576) ((< v -16.0) -1048576) ((= v v) (floor (* v 65536.0))) (t 0))))

(defun dw-pixels (ea)
  "the em size at EA, a float, in whole pixels; 0 for what is no size"
  (declare (type u64 ea))
  (let ((v (bits-f32 (mem-read 32 ea :le))))
    (declare (type single-float v))
    (if (and (>= v 1.0) (<= v 65536.0)) (wrap 32 (floor v)) 0)))

(defun dw-matrix (simulations m11 m12 m21 m22)
  "the reader's matrix for DirectWrite's, whose y goes down, and the simulations: 1 bold, 2 slanted by a third"
  (declare (type u32 simulations) (type s64 m11 m12 m21 m22))
  (when (and (logbitp 0 simulations) (= *dw-said* 0))
    (setq *dw-said* 1)
    (say 0 "win32: dwrite: no face is made bold"))
  (setq *ttf-xx* m11 *ttf-xy* m12 *ttf-yx* (- m21) *ttf-yy* (- m22))
  (when (logbitp 1 simulations)
    (setq *ttf-yx* (+ *ttf-yx* (floor m11 3)) *ttf-yy* (+ *ttf-yy* (floor m12 3))))
  nil)

(defun dw-matrix-at (simulations ea)
  (declare (type u32 simulations) (type u64 ea))
  (dw-matrix simulations (dw-fixed ea) (dw-fixed (+ ea 4)) (dw-fixed (+ ea 8)) (dw-fixed (+ ea 12)))
  nil)

(defun dw-create (data size index object)
  (declare (type u64 data size object) (type u32 index))
  (when (or (/= index 0) (= size 0) (>= (+ data size) #x100000000)) (return-from dw-create #xC0000001))
  (dotimes (i +dw-faces+ #xC0000001)
    (when (= (aref *dw-size* i) 0)
      (setf (aref *dw-ea* i) (wrap 32 data) (aref *dw-size* i) (wrap 32 size))
      (mem-write 64 object (+ i 1) :le)
      (when (= (dw-use object) 1) (return 0))
      (setf (aref *dw-size* i) 0)
      (mem-write 64 object 0 :le)
      (return #xC0000001))))

(defun dw-outline (px simulations glyph outline)
  "get_glyph_outline: a struct dwrite_outline, which is tags (a byte each) and points (two floats each), for both a
   pointer, a count and a size; with no points' pointer the counts that are enough"
  (declare (type u32 px simulations glyph) (type u64 outline))
  (dw-matrix simulations 65536 0 0 65536)
  (let* ((w (nt-fact-word-bytes)) (points (nt-ptr (+ outline (* 3 w)))) (tags (nt-ptr outline)) (path *font-work*)
         (n (floor (ttf-path *dw-ttf* glyph px (wrap 32 path) +font-work-bytes+) 12)) (nt 0) (np 0) (x 0.0) (y 0.0)
         (max-tags (nt-ptr (+ outline (* 2 w)))) (max-points (nt-ptr (+ outline (* 5 w)))))
    (declare (type u32 w n nt np) (type u64 points tags path max-tags max-points) (type single-float x y))
    (ttf-upright)
    (when (> (* 12 n) +font-work-bytes+) (return-from dw-outline #xC0000001))
    (macrolet ((coordinate (i k) `(/ (float (sext 32 (mem-read 32 (+ path (* 12 ,i) ,(* 4 k)) :le)) 1.0) 256.0))
               (tag (v) `(progn (when (and (/= points 0) (< nt max-tags)) (mem-write 8 (+ tags nt) ,v)) (incf nt)))
               (point (px py)
                 `(progn (when (and (/= points 0) (< np max-points))
                           (mem-write 32 (+ points (* 8 np)) (f32-bits ,px) :le)
                           (mem-write 32 (+ points (* 8 np) 4) (f32-bits ,py) :le))
                         (incf np))))
      ;; the tags: 0 a figure begins, 1 it ends, 2 a line, 3 a cubic curve
      (let ((i 0))
        (declare (type u32 i))
        (loop while (< i n)
              do (let ((kind (mem-read 32 (+ path (* 12 i)) :le)) (ax (coordinate i 1)) (ay (coordinate i 2)))
                   (declare (type u32 kind) (type single-float ax ay))
                   (case kind
                     (0 (tag 0) (point ax ay))
                     (1 (point ax ay) (tag 2))
                     (2 (let ((bx (coordinate (+ i 1) 1)) (by (coordinate (+ i 1) 2)))
                          (declare (type single-float bx by))
                          ;; the cubic curve that is this quadratic one
                          (point (/ (+ x ax ax) 3.0) (/ (+ y ay ay) 3.0))
                          (point (/ (+ bx ax ax) 3.0) (/ (+ by ay ay) 3.0))
                          (point bx by)
                          (tag 3)
                          (setq ax bx ay by)
                          (incf i)))
                     (t (tag 1)))
                   (setq x ax y ay)
                   (incf i)))))
    (nt-set-ptr (+ outline w) nt)
    (nt-set-ptr (+ outline (* 4 w)) np)
    0))

(defun dw-bitmap (px simulations glyph mode matrix bbox pitch bitmap one-bit)
  "get_glyph_bitmap: what of the glyph is in the box BBOX, one byte a pixel, or for MODE 1 (aliased) one bit"
  (declare (type u32 px simulations glyph mode) (type u64 matrix bbox bitmap one-bit) (type s32 pitch))
  (let* ((left (sext 32 (mem-read 32 bbox :le))) (top (sext 32 (mem-read 32 (+ bbox 4) :le)))
         (w (- (sext 32 (mem-read 32 (+ bbox 8) :le)) left)) (h (- (sext 32 (mem-read 32 (+ bbox 12) :le)) top))
         (bits (if (= mode 1) 1 0)) (r 0))
    (declare (type s32 left top w h r) (type u32 bits))
    (mem-write 32 one-bit bits :le)
    (when (or (<= pitch 0) (> (if (= bits 1) (ash (+ w 7) -3) w) pitch)) (return-from dw-bitmap #xC000000D))
    (dw-matrix-at simulations matrix)
    (setq r (ttf-draw *dw-ttf* glyph px (wrap 32 *font-work*) +font-work-bytes+))
    (ttf-upright)
    (when (/= r 0) (return-from dw-bitmap #xC0000001))
    (dotimes (j *ttf-h*)
      (let ((y (- (+ *ttf-top* (sext 32 j)) top)))
        (declare (type s32 y))
        (when (and (>= y 0) (< y h))
          (dotimes (i *ttf-w*)
            (let ((x (- (+ *ttf-left* (sext 32 i)) left)) (v (mem-read 8 (+ *font-work* (* j *ttf-w*) i)))
                  (row (+ bitmap (* (wrap 32 y) (wrap 32 pitch)))))
              (declare (type s32 x) (type u32 v) (type u64 row))
              (when (and (>= x 0) (< x w))
                (if (= bits 0)
                    (mem-write 8 (+ row (wrap 32 x)) v)
                    (when (>= v 128)
                      (let ((b (+ row (ash (wrap 32 x) -3))))
                        (mem-write 8 b (logior (mem-read 8 b) (ash #x80 (- (logand x 7))))))))))))))
    0))

(defun dw-design-metrics (glyph upem ascent dst)
  "get_design_glyph_metrics: a DWRITE_GLYPH_METRICS in the font's units. The height of a line is the typographic one, as
   FreeType takes it for a font with no vertical metrics"
  (declare (type u32 glyph upem ascent) (type u64 dst))
  (let* ((f *dw-ttf*) (advance (ttf-advance f glyph upem))
         (os2 (ttf-table f (if (= (ttf-u32 f 0) #x74746366) (ttf-u32 f 12) 0) #x4F532F32)) ; OS/2
         (height (if (= os2 0) (- (ttf-ascent f) (ttf-descent f)) (- (ttf-s16 f (+ os2 68)) (ttf-s16 f (+ os2 70))))))
    (declare (type s32 advance height) (type u32 os2))
    (ttf-measure f glyph upem)
    (let ((tsb (+ (sext 32 ascent) *ttf-top*)))
      (declare (type s32 tsb))
      (macrolet ((put (&rest vs) `(progn ,@(loop for v in vs for k from 0
                                                 collect `(mem-write 32 (+ dst ,(* 4 k)) (wrap 32 ,v) :le)))))
        (put *ttf-left* advance (- advance *ttf-left* (sext 32 *ttf-w*)) tsb height (- height (sext 32 *ttf-h*) tsb)
             ascent))))
  0)

(defmacro dw-arg (before index)
  "where the pointer INDEX of a call's parameters is, after BEFORE bytes of others"
  `(+ args (align-up ,before (nt-fact-word-bytes)) (* ,index (nt-fact-word-bytes))))
(defmacro dw-u32 (off) `(mem-read 32 (+ args ,off) :le))
(defmacro with-dw-object (&body body) `(if (= (dw-use args) 0) #xC0000001 (progn ,@body)))
