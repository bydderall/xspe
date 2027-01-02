;;;; tex.lisp - the Mii's texture parts drawn in code: distance functions, each part's texels, the GPU's block formats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/common/utilities/mii_model.c ([SCARLETNX]):
;;;; every texture a drawing of distance functions, in white on black or in
;;;; the channels the SDK's shaders read (an eye's white, iris and outline; a
;;;; mouth's lips, teeth and inside), each in the console's format: BC4 for
;;;; one channel, BC5 for two, ASTC 4x4 for four, laid out block-linear in
;;;; GOBs of 64 bytes by 8 rows, a full mip chain. model.lisp has the part
;;;; list and each part's size (MM-TEX-GEOM).

(in-package :lib.mii)

;;; ---- distances ----------------------------------------------------------------------------------

(defun mm-cover (d aa)
  "a distance's coverage of a texel AA wide: 1 inside, 0 outside"
  (declare (type single-float d aa))
  (mm-clamp (- 0.5 (/ d aa)) 0.0 1.0))
(defun mm-sd-circle (x y cx cy r)
  (declare (type single-float x y cx cy r))
  (- (mm-hypot (- x cx) (- y cy)) r))
(defun mm-sd-ellipse (x y cx cy rx ry rot)
  "an ellipse, rotated by ROT, as a distance near enough its edge"
  (declare (type single-float x y cx cy rx ry rot))
  (let* ((c (cos rot)) (s (sin rot)) (dx (- x cx)) (dy (- y cy))
         (lx (+ (* dx c) (* dy s))) (ly (+ (- (* dx s)) (* dy c))) (k (mm-hypot (/ lx rx) (/ ly ry))))
    (declare (type single-float c s dx dy lx ly k))
    (* (- k 1.0) (min rx ry))))
(defun mm-sd-capsule (x y ax ay bx by r)
  (declare (type single-float x y ax ay bx by r))
  (let* ((px (- x ax)) (py (- y ay)) (dx (- bx ax)) (dy (- by ay))
         (h (mm-clamp (/ (+ (* px dx) (* py dy)) (+ (* dx dx) (* dy dy))) 0.0 1.0)))
    (declare (type single-float px py dx dy h))
    (- (mm-hypot (- px (* dx h)) (- py (* dy h))) r)))
(defun mm-sd-arc (x y cx cy rad a0 a1 r)
  "a stroke R thick along a circle's arc from angle A0 to A1 (y down: pi/2 is the circle's bottom)"
  (declare (type single-float x y cx cy rad a0 a1 r))
  (let* ((a (atan (- y cy) (- x cx))) (mid (* 0.5 (+ a0 a1))) (half (* 0.5 (- a1 a0))) (da (- a mid)))
    (declare (type single-float a mid half da))
    (loop while (> da mm-pi) do (setq da (- da (* 2.0 mm-pi))))
    (loop while (< da (- mm-pi)) do (setq da (+ da (* 2.0 mm-pi))))
    (if (<= (abs da) half)
        (- (abs (- (mm-hypot (- x cx) (- y cy)) rad)) r)
        (let ((e (+ mid (if (> da 0.0) half (- half)))))
          (declare (type single-float e))
          (- (mm-hypot (- x (+ cx (* rad (cos e)))) (- y (+ cy (* rad (sin e))))) r)))))
(defun mm-sd-box (x y cx cy hx hy round)
  (declare (type single-float x y cx cy hx hy round))
  (let* ((dx (+ (- (abs (- x cx)) hx) round)) (dy (+ (- (abs (- y cy)) hy) round))
         (ox (max dx 0.0)) (oy (max dy 0.0)))
    (declare (type single-float dx dy ox oy))
    (- (+ (mm-hypot ox oy) (if (> dx dy) (min dx 0.0) (min dy 0.0))) round)))
(defun mm-speckle (x y)
  "a texel's value from a hash of where it is: stubble"
  (declare (type single-float x y))
  (let ((h (logxor (wrap 32 (* (wrap 32 (truncate (* x 977.0))) 73856093))
                   (wrap 32 (* (wrap 32 (truncate (* y 977.0))) 19349663)))))
    (declare (type (unsigned-byte 32) h))
    (setq h (logxor h (ash h -13)))
    (setq h (wrap 32 (* h #x5BD1E995)))
    (/ (float (logand (ash h -8) #xFF)) 255.0)))

;;; ---- the drawings -------------------------------------------------------------------------------

;; a texel's four channels, in [0, 1]
(declaim (type (simple-array single-float (4)) *mm-c*))
(defparameter *mm-c* (make-array 4 :element-type 'single-float :initial-element 0.0))

(defun mm-tex-eye (v x y aa)
  "the eye: G its white, B its iris (the pupil in it left black, a catchlight in it white toward the outer corner),
   A all of it with its outline and lashes; a plush's, big, right of the middle as the SDK places it, and low"
  (declare (type (unsigned-byte 32) v) (type single-float x y aa))
  (let* ((cx 0.69) (cy 0.58) (rx (+ 0.36 (* 0.015 (float (mod v 3)))))
         (ry (+ 0.27 (* 0.015 (float (mod (floor v 3) 3)))))
         (tilt (* 0.08 (- (float (mod v 4)) 1.5))) (ir (* ry (+ 0.95 (* 0.08 (float (mod v 2))))))
         (d (mm-sd-ellipse x y cx cy rx ry tilt)) (lid (mm-cover d aa))
         (iris (* (mm-cover (mm-sd-circle x y (+ cx 0.02) (+ cy 0.01) ir) aa) lid))
         (pupil (* (mm-cover (mm-sd-circle x y (+ cx 0.02) (+ cy 0.01) (* ir 0.42)) aa) lid))
         (glint (* (mm-cover (mm-sd-circle x y (- (+ cx 0.02) (* 0.4 ir)) (- (+ cy 0.01) (* 0.4 ir)) (* ir 0.26)) aa)
                   iris))
         ;; the outline, its upper lid twice as thick as its lower
         (all (mm-cover (- d (mm-mix 0.035 0.075 (mm-smooth cy (- cy (* 0.6 ry)) y))) aa)))
    (declare (type single-float cx cy rx ry tilt ir d lid iris pupil glint all))
    (when (oddp v)                         ; a lash at the outer corner
      (let ((ex (- cx (* rx (cos tilt)))) (ey (- cy (* rx (sin tilt)))))
        (declare (type single-float ex ey))
        (setq all (max all (mm-cover (mm-sd-capsule x y (+ ex 0.03) ey (- ex 0.09) (- ey 0.10) 0.022) aa)))))
    (setf (aref *mm-c* 0) 0.0
          (aref *mm-c* 1) (+ (max 0.0 (- lid iris)) glint)
          (aref *mm-c* 2) (max 0.0 (- iris pupil glint))
          (aref *mm-c* 3) all))
  nil)

;; the mouths' kinds: 0 a closed smile, 1 an open smile, 2 an O, 3 a flat line, 4 a wide grin, 5 the smile turned down
(declaim (type (simple-array (unsigned-byte 8) (10)) *mm-mouth-kind*))
(defparameter *mm-mouth-kind* (make-array 10 :element-type '(unsigned-byte 8) :initial-contents '(0 3 1 0 3 4 5 2 0 1)))

(defun mm-tex-mouth (v x y aa)
  "the mouth: R its lips and tongue, G its teeth, A all of it; what A has without R or G is its dark inside and
   outline. Ten mouths, most of them closed"
  (declare (type (unsigned-byte 32) v) (type single-float x y aa))
  (let ((kind (aref *mm-mouth-kind* v)) (cx 0.6875) (cy 0.5)
        (w (+ (if (< v 5) 0.30 0.22) (* 0.02 (float (mod v 2))))) (all 0.0) (lips 0.0) (teeth 0.0) (d 0.0))
    (declare (type (unsigned-byte 32) kind) (type single-float cx cy w all lips teeth d))
    (case (mod kind 5)
      (0 (setq d (if (/= kind 5)
                     (mm-sd-arc x y cx (- cy 0.30) 0.36 (- (* mm-pi 0.5) (/ w 0.36)) (+ (* mm-pi 0.5) (/ w 0.36)) 0.028)
                     (mm-sd-arc x y cx (+ cy 0.36) 0.36 (- (* mm-pi -0.5) (/ w 0.36)) (+ (* mm-pi -0.5) (/ w 0.36))
                                0.028))
               all (mm-cover d aa)))
      (1 ;; an open smile: teeth above, the tongue below
       (setq d (max (max (mm-sd-circle x y cx (- cy 0.30) (+ w 0.10)) (- (- cy 0.03) y)) (- (abs (- x cx)) w))
             all (mm-cover (- d 0.03) aa)
             teeth (* (mm-cover d aa) (mm-cover (- y (+ cy 0.03)) aa))
             lips (* (mm-cover d aa) (mm-cover (- (+ cy 0.09) y) aa))))
      (2 (setq d (mm-sd-ellipse x y cx cy (* w 0.45) 0.11 0.0)
               all (mm-cover (- d 0.03) aa)
               lips (* (mm-cover d aa) (mm-cover (- (+ cy 0.03) y) aa))))
      (3 (setq all (mm-cover (mm-sd-capsule x y (- cx w) cy (+ cx w) cy 0.025) aa)))
      (t ;; a wide grin, all teeth
       (setq d (max (mm-sd-ellipse x y cx (+ cy 0.02) (* w 1.1) 0.13 0.0) (- (- cy 0.06) y))
             all (mm-cover (- d 0.03) aa)
             teeth (* (mm-cover d aa) (mm-cover (- y (+ cy 0.09)) aa))
             lips (* (mm-cover d aa) (mm-cover (- (+ cy 0.10) y) aa)))))
    (setf (aref *mm-c* 0) lips (aref *mm-c* 1) teeth (aref *mm-c* 2) 0.0 (aref *mm-c* 3) all))
  nil)

(defun mm-tex-value (kind v x y aa ar)
  "one channel's value of a part drawn in white on black; X and Y in the image's height, X up to AR"
  (declare (type (unsigned-byte 32) kind v) (type single-float x y aa ar))
  (case kind
    (0 (cond ((= v 1) (+ 0.65 (if (> (sin (* x 60.0)) 0.0) 0.35 0.0))) ; stripes
             ((= v 2) (if (and (> y 0.25) (< y 0.75)) 1.0 0.7))         ; a band
             (t 1.0)))
    (2 ;; an arch, thicker at its inner end (the right)
     (let ((arch (+ 0.08 (* 0.03 (float (mod v 3))))) (th (+ 0.09 (* 0.02 (float (mod (floor v 3) 3)))))
           (tilt (* 0.04 (- (float (mod v 4)) 1.5))) (d 1e9))
       (declare (type single-float arch th tilt d))
       (dotimes (k 8)
         (let* ((t0 (/ (float k) 8.0)) (t1 (/ (float (1+ k)) 8.0))
                (x0 (/ (* (mm-mix 0.20 1.02 t0) ar) 1.125)) (x1 (/ (* (mm-mix 0.20 1.02 t1) ar) 1.125))
                (y0 (+ (- 0.42 (* arch (sin (* mm-pi t0)))) (* tilt (- t0 0.5))))
                (y1 (+ (- 0.42 (* arch (sin (* mm-pi t1)))) (* tilt (- t1 0.5))))
                (dk (mm-sd-capsule x y x0 y0 x1 y1 (* th (mm-mix 0.55 1.0 t0)))))
           (declare (type single-float t0 t1 x0 x1 y0 y1 dk))
           (when (< dk d) (setq d dk))))
       (mm-cover d aa)))
    (3 ;; the jaw of a half face, up the side to the ear, the mouth left open; the second a stubble. u 0 the face's
     ;; side and 1 its middle; v (y) 0 the hairline and 1 the chin
     (let* ((u (/ x ar)) (d (max (- (+ 0.46 (* 0.20 u)) y) (- 0.22 u)))
            (full (* (mm-cover d aa) (mm-cover (- (mm-sd-ellipse x y ar 0.70 0.14 0.075 0.0)) aa))))
       (declare (type single-float u d full))
       (if (/= v 0) (* full (if (> (mm-speckle x y) 0.45) 0.55 0.25)) full)))
    (4 ;; lines at the eye's corner, beside the nose to the mouth, or across the forehead, in the half face's u and v
     (let* ((u (/ x ar))
            (d (cond ((= v 0) (min (mm-sd-capsule u y 0.42 0.31 0.33 0.28 0.006)
                                   (mm-sd-capsule u y 0.42 0.34 0.33 0.37 0.006)))
                     ((= v 1) (mm-sd-capsule u y 0.80 0.54 0.72 0.72 0.006))
                     (t (min (mm-sd-capsule u y 0.55 0.10 1.02 0.09 0.005)
                             (mm-sd-capsule u y 0.60 0.15 1.02 0.14 0.005))))))
       (declare (type single-float u d))
       (* 0.8 (mm-cover d aa))))
    (7 (mm-cover (mm-sd-circle x y 0.5 0.5 0.36) aa))
    (9 ;; half a mustache, the face's middle at the right edge
     (mm-cover (case v
                 (0 (mm-sd-ellipse x y 0.36 0.52 0.14 0.045 0.15))
                 (1 (mm-sd-arc x y 0.5 0.40 0.16 0.6 2.2 0.025))
                 (2 (min (mm-sd-ellipse x y 0.38 0.52 0.12 0.04 0.0) (mm-sd-arc x y 0.22 0.47 0.05 0.0 3.4 0.016)))
                 (3 (mm-sd-capsule x y 0.5 0.52 0.24 0.60 0.03))
                 (t (mm-sd-ellipse x y 0.37 0.53 0.16 0.07 0.1)))
               aa))
    (10 ;; drawn inside the middle of the image, where the noseline's quad maps
     (mm-cover (case v
                 (0 (mm-sd-arc x y 0.5 0.45 0.10 0.4 2.7 0.022))
                 (1 (mm-sd-arc x y 0.5 0.40 0.17 0.6 2.5 0.022))
                 (2 (min (mm-sd-arc x y 0.40 0.52 0.06 1.2 3.6 0.02) (mm-sd-arc x y 0.60 0.52 0.06 -0.5 1.9 0.02)))
                 (3 (min (mm-sd-capsule x y 0.56 0.30 0.60 0.58 0.02) (mm-sd-capsule x y 0.60 0.58 0.44 0.60 0.02)))
                 (4 (min (mm-sd-circle x y 0.42 0.56 0.03) (mm-sd-circle x y 0.58 0.56 0.03)))
                 (t (min (mm-sd-capsule x y 0.38 0.48 0.5 0.6 0.02) (mm-sd-capsule x y 0.5 0.6 0.62 0.48 0.02))))
               aa))
    (t 0.0)))

;; the glasses' lens half-width and half-height
(declaim (type (simple-array single-float (6)) *mm-glass-hx* *mm-glass-hy*))
(defparameter *mm-glass-hx*
  (make-array 6 :element-type 'single-float :initial-contents '(0.25 0.30 0.30 0.30 0.25 0.31)))
(defparameter *mm-glass-hy*
  (make-array 6 :element-type 'single-float :initial-contents '(0.25 0.20 0.20 0.18 0.25 0.21)))

(defun mm-texel (kind v x y aa ar)
  "*MM-C*: a texel of a part of KIND drawn VARIANT, its four channels in [0, 1]; X and Y in the image's height, X up
   to its width over height (AR); AA a texel's width"
  (declare (type (unsigned-byte 32) kind v) (type single-float x y aa ar))
  (dotimes (i 4) (setf (aref *mm-c* i) 0.0))
  (case kind
    (1 (mm-tex-eye v x y aa))
    (8 (mm-tex-mouth v x y aa))
    (5 ;; blush on the cheek, shadow over the eye, or both, in their own colours
     (let* ((bx (/ (- x (* 0.62 ar)) 0.12)) (by (/ (- y 0.58) 0.06)) (sx (/ (- x (* 0.55 ar)) 0.10))
            (sy (/ (- y 0.30) 0.035))
            (blush (if (= v 1) 0.0 (exp (- (- (* bx bx)) (* by by)))))
            (shadow (if (= v 0) 0.0 (exp (- (- (* sx sx)) (* sy sy))))))
       (declare (type single-float bx by sx sy blush shadow))
       (setf (aref *mm-c* 0) (if (> blush shadow) 0.95 0.55)
             (aref *mm-c* 1) (if (> blush shadow) 0.45 0.35)
             (aref *mm-c* 2) (if (> blush shadow) 0.50 0.75)
             (aref *mm-c* 3) (* 0.6 (max blush shadow)))))
    (6 ;; R the frame's shade (1, or a dark lens), G its coverage: one lens and half the bridge
     (let* ((hx (aref *mm-glass-hx* v)) (hy (aref *mm-glass-hy* v)) (cx 0.59) (cy 0.49) (th (if (= v 4) 0.05 0.028))
            (bridge (mm-sd-capsule x y (- (+ cx hx) 0.02) (- cy 0.06) 1.02 (- cy 0.06) 0.022))
            (hinge (mm-sd-capsule x y (+ (- cx hx) 0.02) (- cy 0.08) (- (- cx hx) 0.06) (- cy 0.10) 0.02))
            (d (case v
                 ((0 4) (mm-sd-circle x y cx cy hx))
                 (1 (mm-sd-ellipse x y cx cy hx hy 0.0))
                 (3 (mm-sd-ellipse x y cx cy hx hy -0.25))
                 (t (mm-sd-box x y cx cy hx hy 0.06)))))
       (declare (type single-float hx hy cx cy th bridge hinge d))
       (setf (aref *mm-c* 1) (max (mm-cover (- (abs d) th) aa) (max (mm-cover bridge aa) (mm-cover hinge aa)))
             (aref *mm-c* 0) 1.0)
       (when (and (= v 5) (< d 0.0))             ; sunglasses: a dark lens
         (setf (aref *mm-c* 0) (if (> (aref *mm-c* 1) 0.5) 1.0 0.15)
               (aref *mm-c* 1) (max (aref *mm-c* 1) 0.85)))))
    (t (setf (aref *mm-c* 0) (mm-tex-value kind v x y aa ar))))
  nil)

;;; ---- block encoders: BC4 (one channel), BC5 (two), ASTC 4x4 (four) -----------------------------

;; a block's sixteen texels (four bytes each), its two channels for BC4 and BC5, the block made
(declaim (type (simple-array (unsigned-byte 8) (64)) *mm-tx*)
         (type (simple-array (unsigned-byte 8) (32)) *mm-ch*)
         (type (simple-array (unsigned-byte 8) (16)) *mm-blk* *mm-w*)
         (type (simple-array (unsigned-byte 8) (8)) *mm-pal*))
(defparameter *mm-tx* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mm-ch* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mm-blk* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mm-w* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mm-pal* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))

(defun mm-unorm8 (v)
  (declare (type single-float v))
  (mm-lround (* (mm-clamp v 0.0 1.0) 255.0)))

(defun mm-bc4 (ch out)
  "channel CH's sixteen values (*MM-CH*) as a BC4 block at OUT of *MM-BLK*: its largest and smallest as the
   endpoints, eight levels between, each the nearest"
  (declare (type (unsigned-byte 32) ch out))
  (let ((lo 255) (hi 0) (bits 0))
    (declare (type (unsigned-byte 32) lo hi) (type (unsigned-byte 64) bits))
    (dotimes (i 16)
      (let ((v (aref *mm-ch* (+ (* 16 ch) i))))
        (declare (type (unsigned-byte 32) v))
        (setq lo (min lo v) hi (max hi v))))
    (setf (aref *mm-blk* out) hi (aref *mm-blk* (1+ out)) lo)
    (if (= hi lo)
        (dotimes (i 6) (setf (aref *mm-blk* (+ out 2 i)) 0))
        (progn
          (setf (aref *mm-pal* 0) hi (aref *mm-pal* 1) lo)
          (loop for k from 2 below 8
                do (setf (aref *mm-pal* k) (floor (+ (* (- 8 k) hi) (* (1- k) lo) 3) 7)))
          (dotimes (i 16)
            (let ((best 0) (bd 999) (v (aref *mm-ch* (+ (* 16 ch) i))))
              (declare (type (unsigned-byte 32) best bd v))
              (dotimes (k 8)
                (let ((d (abs (- (aref *mm-pal* k) v))))
                  (declare (type (unsigned-byte 32) d))
                  (when (< d bd) (setq bd d best k))))
              (setq bits (logior bits (ash best (* 3 i))))))
          (dotimes (i 6) (setf (aref *mm-blk* (+ out 2 i)) (ldb (byte 8 (* 8 i)) bits))))))
  nil)

(defun mm-put-bits (at n v)
  "N bits of V into *MM-BLK* from bit AT"
  (declare (type (unsigned-byte 32) at n v))
  (dotimes (i n)
    (when (logbitp i v)
      (let ((b (+ at i)))
        (declare (type (unsigned-byte 32) b))
        (setf (aref *mm-blk* (ash b -3)) (logior (aref *mm-blk* (ash b -3)) (ash 1 (logand b 7)))))))
  nil)

(defun mm-astc ()
  "the sixteen RGBA texels of *MM-TX* as an ASTC 4x4 block in *MM-BLK*: one partition, LDR RGBA direct endpoints
   (8 bits each), a 4x4 grid of 2-bit weights; the endpoints the two texels farthest apart, each texel the nearest
   of the four colours between"
  (let ((a 0) (b 0) (best 0) (len2 0.0) (swap 0))
    (declare (type (unsigned-byte 32) a b best swap) (type single-float len2))
    (dotimes (i 16) (setf (aref *mm-blk* i) 0))
    (dotimes (i 16)
      (loop for j from (1+ i) below 16 do
        (let ((d 0))
          (declare (type (unsigned-byte 32) d))
          (dotimes (k 4)
            (let ((e (- (aref *mm-tx* (+ (* 4 i) k)) (aref *mm-tx* (+ (* 4 j) k)))))
              (declare (type (signed-byte 32) e))
              (setq d (+ d (* e e)))))
          (when (> d best) (setq best d a i b j)))))
    (dotimes (k 4)
      (let ((e (float (- (aref *mm-tx* (+ (* 4 b) k)) (aref *mm-tx* (+ (* 4 a) k))))))
        (declare (type single-float e))
        (setq len2 (+ len2 (* e e)))))
    (dotimes (i 16)
      (let ((p 0.0))
        (declare (type single-float p))
        (dotimes (k 4)
          (setq p (+ p (* (float (- (aref *mm-tx* (+ (* 4 i) k)) (aref *mm-tx* (+ (* 4 a) k))))
                          (float (- (aref *mm-tx* (+ (* 4 b) k)) (aref *mm-tx* (+ (* 4 a) k))))))))
        (setf (aref *mm-w* i) (if (> len2 0.0) (mm-lround (* (mm-clamp (/ p len2) 0.0 1.0) 3.0)) 0))))
    ;; the decoder swaps endpoints whose second is darker (blue contraction): keep the second the brighter
    (when (< (+ (aref *mm-tx* (* 4 b)) (aref *mm-tx* (+ (* 4 b) 1)) (aref *mm-tx* (+ (* 4 b) 2)))
             (+ (aref *mm-tx* (* 4 a)) (aref *mm-tx* (+ (* 4 a) 1)) (aref *mm-tx* (+ (* 4 a) 2))))
      (setq swap 1)
      (dotimes (i 16) (setf (aref *mm-w* i) (- 3 (aref *mm-w* i)))))
    (mm-put-bits 0 11 #x042)                     ; block mode: a 4x4 grid, weights 0 to 3, one plane
    (mm-put-bits 11 2 0)                         ; one partition
    (mm-put-bits 13 4 12)                        ; colour endpoint mode 12: LDR RGBA direct
    (dotimes (k 4)
      (mm-put-bits (+ 17 (* 16 k)) 8 (aref *mm-tx* (+ (* 4 (if (= swap 1) b a)) k)))
      (mm-put-bits (+ 25 (* 16 k)) 8 (aref *mm-tx* (+ (* 4 (if (= swap 1) a b)) k))))
    (dotimes (i 16)                              ; the weights from the block's top bit down
      (dotimes (k 2)
        (when (logbitp k (aref *mm-w* i))
          (let ((bit (- 127 (+ (* 2 i) k))))
            (declare (type (unsigned-byte 32) bit))
            (setf (aref *mm-blk* (ash bit -3)) (logior (aref *mm-blk* (ash bit -3)) (ash 1 (logand bit 7))))))))))

;;; ---- the block-linear layout of a texture's levels ----------------------------------------------

;; a GOB is 64 bytes by 8 rows; lib.surface:gob-x-off and gob-y-off place byte x of row y, at SWAP56 0
;; (the GM20B/T210 form this writer uses; the Mii layout is not model-switched)
(defun mm-gobs-x (width-bytes)
  (declare (type (unsigned-byte 32) width-bytes))
  (floor (+ width-bytes 63) 64))
(defun mm-block-rows (rows bh)
  (declare (type (unsigned-byte 32) rows bh))
  (ash (+ (floor (+ rows 7) 8) (ash 1 bh) -1) (- bh)))

(defun mm-level-bh (rows0 rows)
  "a level's block height (log2 GOBs): level 0's the least that holds its rows, at most 16 GOBs; a smaller level's
   halves while half of it still holds the level's rows"
  (declare (type (unsigned-byte 32) rows0 rows))
  (let ((bh 0))
    (declare (type (unsigned-byte 32) bh))
    (loop while (and (< bh 4) (< (ash 8 bh) rows0)) do (setq bh (1+ bh)))
    (loop while (and (> bh 0) (<= rows (floor (ash 8 bh) 2))) do (setq bh (1- bh)))
    bh))

(defun mm-tex-bpb (fmt)
  (declare (type (unsigned-byte 32) fmt))
  (if (= fmt mm-fmt-bc4) 8 16))

(defun mm-level-size (l)
  "the bytes of level L of the texture of *MM-TW*, *MM-TH*, *MM-TFMT*"
  (declare (type (unsigned-byte 32) l))
  (let* ((w (max 1 (ash *mm-tw* (- l)))) (h (max 1 (ash *mm-th* (- l)))) (bx (floor (+ w 3) 4)) (by (floor (+ h 3) 4))
         (bh (mm-level-bh (floor (+ *mm-th* 3) 4) by)))
    (declare (type (unsigned-byte 32) w h bx by bh))
    (* (mm-gobs-x (* bx (mm-tex-bpb *mm-tfmt*))) 64 (mm-block-rows by bh) (ash 8 bh))))

(defun mm-tex-raw-size ()
  "the decompressed bytes of the texture of MM-TEX-GEOM: its levels"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (l *mm-tlevels*) (setq n (+ n (mm-level-size l))))
    n))

(defun mm-tex-write (kind v raw)
  "the texture of MM-TEX-GEOM, KIND drawn VARIANT V, its levels at RAW (zeroed before), each drawn at its own size
   and laid out block-linear"
  (declare (type (unsigned-byte 32) kind v raw))
  (let ((ar (/ (float *mm-tw*) (float *mm-th*))) (bpb (mm-tex-bpb *mm-tfmt*)) (at0 raw))
    (declare (type single-float ar) (type (unsigned-byte 32) bpb at0))
    (dotimes (l *mm-tlevels*)
      (let* ((w (max 1 (ash *mm-tw* (- l)))) (h (max 1 (ash *mm-th* (- l)))) (bx (floor (+ w 3) 4))
             (by (floor (+ h 3) 4)) (bh (mm-level-bh (floor (+ *mm-th* 3) 4) by)) (gobs-x (mm-gobs-x (* bx bpb)))
             (aa (/ 1.4 (float h))))
        (declare (type (unsigned-byte 32) w h bx by bh gobs-x) (type single-float aa))
        (dotimes (j by)
          (dotimes (i bx)
            (dotimes (p 16)
              (let ((x (* (/ (+ (float (+ (* i 4) (mod p 4))) 0.5) (float w)) ar))
                    (y (/ (+ (float (+ (* j 4) (floor p 4))) 0.5) (float h))))
                (declare (type single-float x y))
                (mm-texel kind v x y aa ar)
                (dotimes (k 4) (setf (aref *mm-tx* (+ (* 4 p) k)) (mm-unorm8 (aref *mm-c* k))))
                (setf (aref *mm-ch* p) (aref *mm-tx* (* 4 p)) (aref *mm-ch* (+ 16 p)) (aref *mm-tx* (+ (* 4 p) 1)))))
            (if (= *mm-tfmt* mm-fmt-astc)
                (mm-astc)
                (progn (mm-bc4 0 0) (when (= *mm-tfmt* mm-fmt-bc5) (mm-bc4 1 8))))
            ;; the block's bytes: whole in one 16-byte run of a GOB row
            (let* ((xb (* i bpb))
                   (at (+ (ash (+ (* (ash j (- (+ 3 bh))) gobs-x) (ash xb -6)) (+ 9 bh))
                          (ash (logand (ash j -3) (- (ash 1 bh) 1)) 9)
                          (lib.surface:gob-x-off (logand xb 63) 0)
                          (lib.surface:gob-y-off (logand j 7) 0))))
              (declare (type (unsigned-byte 32) xb at))
              (dotimes (k bpb) (mem-write 8 (+ at0 at k) (aref *mm-blk* k))))))
        (setq at0 (+ at0 (mm-level-size l))))))
  nil)
