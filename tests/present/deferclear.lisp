;;;; deferclear.lisp - regression tests for deferred LOAD_OP_CLEAR target visibility,
;;;; pr-sampled invalidation, skip clearing, and present-pass color-target count sync.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defconstant +test-color-fmt+ #x1F100)
(defconstant +test-depth-fmt+ #x1F101)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun set-targets (g caddr cfmt daddr dfmt w h)
  (declare (type gfx g) (type u64 caddr daddr) (type u32 cfmt dfmt w h))
  (setf (gfx-ref g color-target count) (if (/= cfmt 0) 1 0)
        (gfx-ref g color-target 0 format) cfmt
        (gfx-ref g attachment 0 address) caddr
        (gfx-ref g depth-target format) dfmt
        (gfx-ref g depth-target stencil-format) dfmt
        (gfx-ref g depth-attachment address) daddr
        (gfx-ref g pass x) 0 (gfx-ref g pass y) 0
        (gfx-ref g pass width) w (gfx-ref g pass height) h
        (gfx-ref g pass layers) 1)
  nil)

(defun deferclear-main ()
  (let* ((model (make-vk-model))
         (p *present*)
         (g (make-gfx)))
    (setq *present-arena* (vkm-arena model)
          *vk-reference-model* model)
    (check "present-open" (present-open 64 32 2) 0)

    ;; 0. A clear makes the images of what it clears alone: the depth surface, new too, waits for its own
    (set-targets g #x100000 +test-color-fmt+ #x200000 +test-depth-fmt+ 64 32)
    (setf (gfx-ref g clear layer) 0 (gfx-ref g clear stencil-mask) #xFF)
    (gfx-clear-masked g 1 0 #xF 1.0 0.0 0.0 1.0 1.0 0 0 0 64 32)
    (present-clear p g)
    (check "colour's clear makes no depth image" (pr-pass-depth p) 0)
    (gfx-clear-masked g 7 0 #xF 1.0 0.0 0.0 1.0 1.0 0 0 0 64 32)
    (present-clear p g)
    (check "the clear of both makes it" (> (pr-pass-depth p) 0) t)
    (present-end-pass p)

    ;; 1. Full-target colour + depth clears defer into pclear while exposing target IDs via pr-pass-*
    (gfx-clear-masked g 1 0 #xF 1.0 0.0 0.0 1.0 1.0 0 0 0 64 32)
    (setf (gfx-ref g clear layer) 0 (gfx-ref g clear stencil-mask) #xFF)
    (present-clear p g)
    (let ((cimg0 (aref (pr-pass-color p) 0))
          (dimg0 (pr-pass-depth p)))
      (check "defer color keeps pass closed" (pr-pass-open p) 0)
      (check "defer color sets pclear-valid" (pr-pclear-valid p) 1)
      (check "defer color exposes pr-pass-color[0]" (> cimg0 0) t)
      (check "defer color matches pclear-color[0]" cimg0 (aref (pr-pclear-color p) 0))
      (check "defer color exposes pr-pass-depth" (> dimg0 0) t)
      (check "defer color matches pclear-depth" dimg0 (pr-pclear-depth p))
      (check "defer color sets pr-pass-count" (pr-pass-count p) 1)
      (check "defer color sets pr-pass-width" (pr-pass-width p) 64)
      (check "defer color sets pr-pass-height" (pr-pass-height p) 32)

      ;; Merge depth clear into same pending pclear
      (gfx-clear-masked g 6 0 #xF 0.0 0.0 0.0 0.0 0.5 #x5A 0 0 64 32)
      (present-clear p g)
      (check "merge depth keeps pass closed" (pr-pass-open p) 0)
      (check "merge depth keeps pclear-valid" (pr-pclear-valid p) 1)
      (check "merge depth keeps pr-pass-color[0]" (aref (pr-pass-color p) 0) cimg0)
      (check "merge depth keeps pr-pass-depth" (pr-pass-depth p) dimg0)

      ;; 2. End-pass materializes both clears in one folded pass; sampling then defer-clearing resets pr-sampled
      (let ((folded0 (pr-pp-clears-folded p)))
        (present-end-pass p)
        (check "end-pass clears pclear-valid" (pr-pclear-valid p) 0)
        (check "end-pass folded one pass" (- (pr-pp-clears-folded p) folded0) 1))
      (setf (aref (pr-sampled p) cimg0) 1
            (aref (pr-sampled p) dimg0) 1)
      (gfx-clear-masked g 1 0 #xF 0.0 1.0 0.0 1.0 1.0 0 0 0 64 32)
      (present-clear p g)
      (check "defer clear resets color pr-sampled" (aref (pr-sampled p) cimg0) 0)
      (check "defer clear resets depth pr-sampled" (aref (pr-sampled p) dimg0) 0)

      ;; 3. Deferring a clear on a second target materializes the first and updates pr-pass-color/depth
      (let ((folded1 (pr-pp-clears-folded p)))
        (set-targets g #x300000 +test-color-fmt+ 0 0 64 32)
        (gfx-clear-masked g 1 0 #xF 0.0 0.0 1.0 1.0 1.0 0 0 0 64 32)
        (present-clear p g)
        (let ((cimg1 (aref (pr-pass-color p) 0)))
          (check "second target materializes first" (- (pr-pp-clears-folded p) folded1) 1)
          (check "second target exposes new color img" (and (> cimg1 0) (/= cimg1 cimg0)) t)
          (check "second target clears pr-pass-depth" (pr-pass-depth p) 0)))

      ;; 4. Skipped clear with no open/pending pass clears stale pr-pass-color/depth
      (present-end-pass p)
      (let ((sk0 (pr-skipped p)))
        (set-targets g 0 0 0 0 64 32)
        (setf (gfx-ref g color-target count) 1)
        (gfx-clear-masked g 1 0 #xF 0.0 0.0 0.0 1.0 1.0 0 0 0 64 32)
        (present-clear p g)
        (check "skipped clear increments pr-skipped" (- (pr-skipped p) sk0) 1)
        (check "skipped clear zeroes pr-pass-color[0]" (aref (pr-pass-color p) 0) 0)
        (check "skipped clear zeroes pr-pass-depth" (pr-pass-depth p) 0)
        (check "skipped clear zeroes pr-pass-count" (pr-pass-count p) 0))

      ;; 5. Deferred clear folds into subsequent present-pass on the same target
      (let ((folded2 (pr-pp-clears-folded p)))
        (set-targets g #x100000 +test-color-fmt+ #x200000 +test-depth-fmt+ 64 32)
        (gfx-clear-masked g 1 0 #xF 0.25 0.5 0.75 1.0 1.0 0 0 0 64 32)
        (present-clear p g)
        (check "present-pass opens folded pass" (present-pass p g) 1)
        (check "folded pass is open" (pr-pass-open p) 1)
        (check "folded pass clears pclear-valid" (pr-pclear-valid p) 0)
        (check "folded pass increments folded count" (- (pr-pp-clears-folded p) folded2) 1))

      ;; 6. present-pass fast-path restores *present-gfx* color-target count if scratch was clobbered
      (let ((hits0 (pr-pass-hits p)))
        (setf (gfx-ref *present-gfx* color-target count) 0)
        (check "present-pass fast-path succeeds" (present-pass p g) 1)
        (check "present-pass fast-path increments hits" (- (pr-pass-hits p) hits0) 1)
        (check "present-pass fast-path syncs *present-gfx* ct count"
               (gfx-ref *present-gfx* color-target count) 1)))

    ;; 7. A caller that clears or fills a surface by its own hand gets every surface of the state, whatever the
    ;; state's draw touches: the depth of a draw that tests none (a scene's background depth)
    (present-end-pass p)
    (set-targets g #x400000 +test-color-fmt+ #x500000 +test-depth-fmt+ 64 32)
    (setf (gfx-ref g blend 0 write-enable) 1 (gfx-ref g blend 0 write-mask) #xF
          (gfx-ref g depth test) 0 (gfx-ref g stencil test) 0 (gfx-ref g depth bounds-test) 0)
    (check "a draw without a depth test opens" (present-pass p g) 1)
    (check "and makes no depth image" (pr-pass-depth p) 0)
    (check "the whole state opens" (present-pass p g +present-pass-whole+) 1)
    (check "with the depth image" (> (pr-pass-depth p) 0) t)
    ;; and the colour of a draw that only tests depth, in the pass that is open for it
    (present-end-pass p)
    (set-targets g #x600000 +test-color-fmt+ #x700000 +test-depth-fmt+ 64 32)
    (setf (gfx-ref g blend 0 write-mask) 0 (gfx-ref g depth test) 1)
    (check "a draw that writes no colour opens" (present-pass p g) 1)
    (check "and makes no colour image" (aref (pr-pass-color p) 0) 0)
    (check "the whole state opens over it" (present-pass p g +present-pass-whole+) 1)
    (check "with the colour image" (> (aref (pr-pass-color p) 0) 0) t)

    ;; 8. the key of a state's targets holds their size, which the pass's corner is part of
    (present-end-pass p)
    (let ((at-zero (gfx-pass-targets-key g 0 0)))
      (setf (gfx-ref g pass x) 16)
      (check "another corner, another key" (= (gfx-pass-targets-key g 0 0) at-zero) nil)
      (setf (gfx-ref g pass x) 0 (gfx-ref g pass y) 16)
      (check "another row, another key" (= (gfx-pass-targets-key g 0 0) at-zero) nil))

    ;; 9. an output picture of a new size: the host submits the frame for it, so the pass that is open ends before
    (setf (gfx-ref g pass y) 0)
    (check "a pass opens" (present-pass p g +present-pass-whole+) 1)
    (present-raster-output 32 16)
    (check "a new output picture ends it" (pr-pass-open p) 0)
    (check "and the command buffer" (pr-cb p) 0)

    (present-close)))

(deferclear-main)
