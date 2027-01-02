;;;; review.lisp - regression tests for table/image/cxx/names/idiom/struct/types/emit review fixes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(defun put-bytes (addr list)
  (let ((at *dec-bytes-end*))
    (dolist (b list)
      (setf (aref *dec-bytes* *dec-bytes-end*) b)
      (incf *dec-bytes-end*))
    (dec-image-add addr (length list) at 0 0)))

(defun test-flags-and-image ()
  (dec-begin-program)
  (setq *dec-bytes-end* 0)
  (format t "db-flags-disjoint: ~A~%" (if (and (/= +dec-block-pad+ 0) (/= +dec-blk-irreducible+ 0)
                                              (= (logand +dec-block-pad+ +dec-blk-irreducible+) 0)) 1 0))
  (format t "image-oob-at: ~D~%" (dec-image-add #x1000 16 (1+ +dec-image-cap+) 0 0))
  (format t "image-oob-size: ~D~%" (dec-image-add #x1000 32 (- +dec-image-cap+ 16) 0 0))
  (format t "image-zero-ok: ~A~%" (if (/= (dec-image-add #x2000 (+ +dec-image-cap+ 64) 0 +dec-seg-zero+ 0) 0) 1 0)))

(defun test-nul-guards ()
  (dec-begin-program)
  (setq *dec-bytes-end* 0)
  ;; MSVC name missing '@' before NUL, followed by "@@" after NUL: must return 0
  (put-bytes #x1000 (list 46 63 65 86 70 111 111 0 64 64 0))
  (format t "msvc-nul-stop: ~D~%" (dec-cx-msvc-name #x1000))
  ;; Format string with trailing '%' before NUL followed by "secret %d": must not read past NUL
  (put-bytes #x2000 (list 118 97 108 32 37 0 115 101 99 114 101 116 32 37 100 0))
  (let* ((b (dec-new-block 0))
         (fmt (dec-append b (dec-new-value (dop addr) 32 0 0 0 #x2000)))
         (a1 (dec-append b (dec-new-value (dop arg) 32 0 0 0 0)))
         (a2 (dec-append b (dec-new-value (dop arg) 32 0 0 0 1)))
         (v1 (dx-alloc)) (v2 (dx-alloc))
         (c (dec-new-list (dop call) 0 (dec-const 32 #x9000) 3 0)))
    (declare (type (unsigned-byte 32) b fmt a1 a2 v1 v2 c))
    (setf (dv-var a1) v1 (dv-var a2) v2 (aref *dec-nm-word* v1) 0 (aref *dec-nm-word* v2) 0)
    (dec-set-arg c 0 fmt) (dec-set-arg c 1 a1) (dec-set-arg c 2 a2)
    (dec-append b c)
    (dec-nm-format c 0)
    (format t "fmt-trailing-pct-stop: ~D ~D~%" (aref *dec-nm-word* v1) (aref *dec-nm-word* v2))))

(defun test-idiom-fixes ()
  (dec-begin-program)
  (let* ((b (dec-new-block 0))
         (x (dec-append b (dec-new-value (dop arg) 32 0 0 0 0)))
         (m0 (dec-append b (dec-new-value (dop mulhs) 32 x (dec-const 32 0) 0 0)))
         (sub0 (dec-append b (dec-new-value (dop sub) 32 m0 x 0 0))))
    (declare (type (unsigned-byte 32) b x m0 sub0))
    (multiple-value-bind (rx rm neg s) (dec-id-sfloor sub0)
      (declare (ignore rm neg s))
      (format t "sfloor-m0-rejected: ~A~%" (if (= rx 0) 1 0))))
  ;; 64-bit load must not strip zext(32->64) address
  (dec-begin-program)
  (setq *dec-address-bits* 64)
  (let* ((b (dec-new-block 0))
         (a32 (dec-append b (dec-new-value (dop arg) 32 0 0 0 0)))
         (a64 (dec-append b (dec-new-value (dop zext) 64 a32 0 0 0)))
         (ld (dec-append b (dec-new-value (dop load) 32 a64 0 0 0))))
    (declare (type (unsigned-byte 32) b a32 a64 ld))
    (setf (db-end b) +dec-end-return+ (db-cond b) ld)
    (dec-id-step ld)
    (format t "load64-keeps-zext: ~A~%" (if (= (dv-a ld) a64) 1 0))
    (setq *dec-address-bits* 32)
    (dec-id-step ld)
    (format t "load32-strips-zext: ~A~%" (if (= (dv-a ld) a32) 1 0))))

(defun test-struct-dead-phi ()
  (dec-begin-program)
  (let* ((b1 (dec-new-block 0))
         (b2 (dec-new-block 4))
         (b3 (dec-new-block 8))
         (x (dec-append b1 (dec-new-value (dop arg) 32 0 0 0 0)))
         (p (dec-new-list (dop phi) 32 0 2 0)))
    (declare (type (unsigned-byte 32) b1 b2 b3 x p))
    (dec-set-arg p 0 x)
    (dec-set-arg p 1 x)
    (dec-append b3 p)
    (setf (db-end b1) +dec-end-goto+ (db-s0 b1) b3
          (db-end b2) +dec-end-goto+ (db-s0 b2) b3
          (db-end b3) +dec-end-return+ (db-cond b3) 0)
    (dec-link-preds)
    ;; b1 and b3 are reachable, b2 is unreachable (db-order 0)
    (setf (db-order b1) 1 (db-order b2) 0 (db-order b3) 2)
    (dec-sr-count-uses)
    (let ((before (aref *dec-sr-uses* x)))
      (declare (type (unsigned-byte 32) before))
      (dec-sr-hold-value p b3)
      (format t "dead-phi-no-underflow: ~D -> ~D~%" before (aref *dec-sr-uses* x)))))

(defun test-types-fixes ()
  ;; dec-ty-join must not coalesce float and int webs
  (dec-begin-program)
  (let* ((b (dec-new-block 0))
         (vf (dec-append b (dec-new-value (dop arg) 32 0 0 0 0)))
         (vi (dec-append b (dec-new-value (dop arg) 32 0 0 0 1)))
         (tf (dt-alloc)) (ti (dt-alloc)))
    (declare (type (unsigned-byte 32) b vf vi tf ti))
    (setf (dt-kind tf) +dec-ty-float+ (dt-size tf) 4
          (dt-kind ti) +dec-ty-int+ (dt-size ti) 4
          (dv-type vf) tf (dv-type vi) ti
          *dec-ty-nvals* 2 *dec-ty-words* 1
          (aref *dec-ty-id* vf) 1 (aref *dec-ty-id* vi) 2
          (aref *dec-ty-web* 1) 1 (aref *dec-ty-web* 2) 2
          (aref *dec-ty-clash* 1) 0 (aref *dec-ty-clash* 2) 0
          (aref *dec-ty-group* 1) 2 (aref *dec-ty-group* 2) 4)
    (dec-ty-join vf vi)
    (format t "join-float-int-apart: ~A~%" (if (/= (dec-ty-web-of 1) (dec-ty-web-of 2)) 1 0)))
  ;; dec-ty-stack-objects clamps open negative slot at sp+0 when positive slot follows
  (dec-begin-program)
  (tl-reset) (tn-reset) (tc-reset)
  (let ((s1 (tl-alloc)) (s2 (tl-alloc)) (n1 (tn-alloc)) (n2 (tn-alloc)))
    (declare (type (unsigned-byte 32) s1 s2 n1 n2))
    (setf (tn-up n1) n1 (tn-first n1) 0 (tn-step n1) 0 (tn-ext n1) 4 (tn-limit n1) 0 (tn-flags n1) 0
          (tn-up n2) n2 (tn-first n2) 0 (tn-step n2) 0 (tn-ext n2) 4 (tn-limit n2) 0 (tn-flags n2) 0
          (tl-imm s1) -16 (tl-size s1) 4 (tl-open s1) 1 (tl-node s1) n1
          (tl-imm s2) 8 (tl-size s2) 4 (tl-open s2) 0 (tl-node s2) n2)
    (dec-ty-stack-objects)
    (format t "stack-clamp-sp0: ~D~%" (tl-size s1))))

(defun test-emit-fixes ()
  ;; dec-em-frame-byte tracks sub(stack, const) and chained add
  (dec-begin-program)
  (setq *dec-em-frame-lo* 0 *dec-em-frame-hi* 0)
  (let* ((b (dec-new-block 0))
         (st (dec-append b (dec-new-value (dop stack) 32 0 0 0 (wrap 64 -16))))
         (s1 (dec-append b (dec-new-value (dop sub) 32 st (dec-const 32 8) 0 0)))
         (s2 (dec-append b (dec-new-value (dop add) 32 s1 (dec-const 32 4) 0 0))))
    (declare (type (unsigned-byte 32) b st s1 s2))
    (dec-em-frame-byte s1)
    (dec-em-frame-byte s2)
    (format t "frame-sub-range: ~D..~D~%" *dec-em-frame-lo* *dec-em-frame-hi*))
  ;; dec-em-fields must not emit invalid mid-struct []
  (dec-begin-program)
  (dec-out-reset)
  (let ((st (dt-alloc)) (u32 (dt-alloc)) (fam (dt-alloc)) (m1 (dm-alloc)) (m2 (dm-alloc)))
    (declare (type (unsigned-byte 32) st u32 fam m1 m2))
    (setf (dt-kind u32) +dec-ty-uint+ (dt-size u32) 4
          (dt-kind fam) +dec-ty-array+ (dt-elem fam) u32 (dt-len fam) 0 (dt-size fam) 0
          (dm-offset m1) 0 (dm-type m1) fam (dm-name m1) (dec-text "a") (dm-next m1) m2
          (dm-offset m2) 4 (dm-type m2) u32 (dm-name m2) (dec-text "b") (dm-next m2) 0
          (dt-kind st) +dec-ty-struct+ (dt-size st) 8 (dt-fields st) m1 (dt-name st) (dec-text "S") (dt-base st) 0)
    (dec-em-fields st)
    (let ((has-empty-brack 0))
      (declare (type (unsigned-byte 8) has-empty-brack))
      (loop for i of-type (unsigned-byte 32) from 0 below (if (> *dec-out-end* 1) (1- *dec-out-end*) 0)
            do (when (and (= (aref *dec-out-text* i) 91) (= (aref *dec-out-text* (1+ i)) 93))
                 (setq has-empty-brack 1)))
      (format t "struct-no-mid-fam: ~D~%" (if (= has-empty-brack 0) 1 0))))
  ;; dec-em-compound must not double-scale pointer += huge constant (|n| > 1073741824)
  (dec-begin-program)
  (dec-out-reset)
  (let* ((b (dec-new-block 0))
         (u32 (dt-alloc)) (ptr (dt-alloc)) (x (dx-alloc))
         (v0 (dec-append b (dec-new-value (dop arg) 64 0 0 0 0)))
         (huge (dec-const 64 #x1DCDF6500)) ; 4 * 2000000000
         (sum (dec-append b (dec-new-value (dop add) 64 v0 huge 0 0))))
    (declare (type (unsigned-byte 32) b u32 ptr x v0 huge sum))
    (setf (dt-kind u32) +dec-ty-uint+ (dt-size u32) 4
          (dt-kind ptr) +dec-ty-ptr+ (dt-size ptr) 8 (dt-elem ptr) u32
          (dx-kind x) +dec-var-local+ (dx-size x) 8 (dx-type x) ptr (dx-name x) (dec-text "p")
          (aref *dec-em-type* x) ptr
          (dv-var v0) x)
    (format t "ptr-compound-huge-rejected: ~A~%" (if (dec-em-compound x 0 0 ptr sum) 0 1))))

(test-flags-and-image)
(test-nul-guards)
(test-idiom-fixes)
(test-struct-dead-phi)
(test-types-fixes)
(test-emit-fixes)
