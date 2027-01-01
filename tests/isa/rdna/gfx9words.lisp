;;;; gfx9words.lisp - gfx9's export, interpolation and sample words (gfx.lisp) against the format tables' bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The words wanted are put together by hand from the encodings of the Vega ISA's sections 13.4.1, 13.7.1 and
;;;; 13.9.1 (the same sections as gen/fmt-gfx9.lisp's): EXP's prefix is 110001 and VINTRP's 110101, where RDNA's
;;;; are 111110 and 110010, and MIMG has no DIM. A line each: "ok", or both words.

(in-package :isa.rdna)

(defun g9w-check (what got want)
  (if (= got want)
      (format t "~A: ok~%" what)
      (format t "~A: got ~16,'0X, want ~16,'0X~%" what got want)))

;; exp mrt0 v1, v2, v3, v4 done vm
(let ((a 1) (b 2) (c 3) (d 4))
  (g9w-check "exp mrt0" (rdna-gfx-exp 0 15 0 1 1 a b c d) #x04030201C400180F))
;; v_interp_p1_f32 v5, v7, attr3.z
(let ((d 5) (attr 3) (chan 2) (s 7))
  (g9w-check "v_interp_p1_f32" (rdna-gfx-vintrp v_interp_p1_f32 d attr chan s) #xD4140E07))
;; image_sample_lz v[8:11], v[2:3], s[88:95], s[96:99] dmask:0xf
(let ((d 8) (v 2) (tt 22) (s 24))
  (g9w-check "image_sample_lz" (rdna-gfx-mimg-sample-2d d v tt s) #x03160802F09C0F00))
