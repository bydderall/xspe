;;;; mtl_upload_batches.lisp - Metal presenter upload capacity across
;;;; consecutive batches before present (issue #6271).
;;;;
;;;; GPU-free eval/trace test against src/present/mtlframe.lisp and
;;;; src/present/mtlhosts.lisp (live Apple silicon HW execution is
;;;; UNVERIFIED on non-Apple hosts). Exercises:
;;;;   1. Two consecutive batches without present + 16-byte alignment
;;;;   2. Exact fit, 1 byte over capacity, and present-picture refusal
;;;;   3. Request larger than an entire slot
;;;;   4. Safe multi-slot rotation via present-flush vs premature overwrite
;;;;   5. Exact 32 MiB / 3-slot (11,184,640 B slice) #6271 arithmetic
;;;;   6. High-water mark and allocation failure accounting
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *mtlub-pass* 0)
(defparameter *mtlub-fail* 0)
(defparameter *mtlub-alloc-fail* 0)
(defparameter *mtlub-high-water* 0)
(defparameter *mtlub-slot-base* 0)

(defun mtlub-check (label ok)
  (if ok
      (setq *mtlub-pass* (+ *mtlub-pass* 1))
      (progn
        (setq *mtlub-fail* (+ *mtlub-fail* 1))
        (format t "FAIL ~A~%" label))))

(defun mtlub-trace-count (tag)
  (let ((n 0))
    (dolist (e *present-mtl-trace* n)
      (when (and (consp e) (string= (car e) tag))
        (setq n (+ n 1))))))

(defun mtlub-fill-words (base count tag)
  (declare (type u32 base count tag))
  (dotimes (i count)
    (host-mtlp-put32 (+ base (* 4 i))
                     (logior (ash tag 16) (logand i #xFFFF))))
  nil)

(defun mtlub-verify-words (base count tag)
  (declare (type u32 base count tag))
  (let ((ok t))
    (dotimes (i count ok)
      (let ((got (host-mtlp-get (+ base (* 4 i)) 4))
            (want (logior (ash tag 16) (logand i #xFFFF))))
        (unless (= got want)
          (setq ok nil))))))

(defun mtlub-try-alloc (p bytes)
  (declare (type present p) (type u32 bytes))
  (present-upload-room p bytes)
  (let ((at (pr-upload p))
        (sz (pr-upload-size p)))
    (declare (type u32 at sz))
    (if (<= (+ at bytes) sz)
        (let ((next (+ at bytes)))
          (declare (type u32 next))
          (setf (pr-upload p) next)
          (let ((used (- next *mtlub-slot-base*)))
            (when (> used *mtlub-high-water*)
              (setq *mtlub-high-water* used)))
          at)
        (progn
          (setq *mtlub-alloc-fail* (+ *mtlub-alloc-fail* 1))
          #xFFFFFFFF))))

(defun run-mtl-upload-batches-test ()
  (present-mtl-trace-reset t)
  (let* ((m (make-mtl-model :arena *present-arena*))
         (*mtl-reference-model* m)
         (*mtl-trace* nil)
         (rc (present-open 64 64 2))
         (p *present*)
         (compact-hw 0)
         (compact-fail 0)
         (ring32-hw 0)
         (ring32-fail 0))
    (mtlub-check "open succeeds" (= rc 0))

    ;; ---- 1. Compact 3-slot ring (3 x 4096 B inside 64 KiB ref buf) ----
    ;; Allows real synthetic byte writes/reads across all 3 slots.
    (setf (pr-upload-total p) 12288
          (pr-upload-chunk p) 12288
          (pr-in-flight p) 3
          (pr-slot p) 0
          (pr-cb p) 0)
    (setq *mtlub-alloc-fail* 0
          *mtlub-high-water* 0
          *mtlub-slot-base* 0)

    (present-frame p)
    (mtlub-check "slot0 begin cursor=0" (= (pr-upload p) 0))
    (mtlub-check "slot0 begin limit=4096" (= (pr-upload-limit p) 4096))
    (mtlub-check "slot0 begin size=4096" (= (pr-upload-size p) 4096))

    ;; Batch 1: 1024 B aligned words + 5 odd tail bytes -> cursor 1029
    (let ((b1 (mtlub-try-alloc p 1024))
          (odd (mtlub-try-alloc p 5)))
      (mtlub-check "batch1 offset=0" (= b1 0))
      (mtlub-check "batch1 odd offset=1024" (= odd 1024))
      (mtlub-fill-words b1 256 #x1100)
      (dotimes (k 5)
        (host-mtlp-put8 (+ odd k) (+ #xA0 k))))

    ;; Batch 2 (same slot, NO present): align 1029 -> 1040, alloc 1024 B
    (let ((a1 (present-align p))
          (a2 (present-align p)))
      (mtlub-check "align 1029->1040" (= a1 1040))
      (mtlub-check "align idempotent" (= a2 1040))
      (mtlub-check "align keeps size=4096" (= (pr-upload-size p) 4096)))
    (let ((b2 (mtlub-try-alloc p 1024)))
      (mtlub-check "batch2 offset=1040" (= b2 1040))
      (mtlub-fill-words b2 256 #x2200))
    (mtlub-check "batch1 words survive batch2"
                 (mtlub-verify-words 0 256 #x1100))
    (mtlub-check "batch1 odd bytes survive batch2"
                 (and (= (host-mtlp-get 1024 1) #xA0)
                      (= (host-mtlp-get 1028 1) #xA4)))
    (mtlub-check "batch2 words intact"
                 (mtlub-verify-words 1040 256 #x2200))
    (mtlub-check "no frame presented after 2 batches"
                 (and (= (pr-frames p) 0)
                      (= (mtlub-trace-count "frame-end") 0)))

    ;; ---- 2. One byte over capacity, picture refusal, and exact fit ----
    ;; Cursor is 2064, limit is 4096, remaining is 2032 B.
    (let ((over1 (mtlub-try-alloc p 2033))
          (pic-over (present-picture 32 16)))
      (mtlub-check "1-byte over refused" (= over1 #xFFFFFFFF))
      (mtlub-check "present-picture over refused" (= pic-over 0))
      (mtlub-check "cursor unchanged after over" (= (pr-upload p) 2064))
      (mtlub-check "batch1 survives over-cap"
                   (mtlub-verify-words 0 256 #x1100))
      (mtlub-check "batch2 survives over-cap"
                   (mtlub-verify-words 1040 256 #x2200))
      (mtlub-check "no frame presented on over-cap"
                   (and (= (pr-frames p) 0)
                        (= (mtlub-trace-count "frame-end") 0))))

    ;; Exact fit: 2032 B (508 u32 words) fills slot 0 to 4096
    (let ((fit (mtlub-try-alloc p 2032)))
      (mtlub-check "exact fit offset=2064" (= fit 2064))
      (mtlub-check "exact fit cursor=4096" (= (pr-upload p) 4096))
      (mtlub-fill-words fit 508 #x3300))
    (mtlub-check "batch1 survives exact fit"
                 (mtlub-verify-words 0 256 #x1100))
    (mtlub-check "batch2 survives exact fit"
                 (mtlub-verify-words 1040 256 #x2200))
    (mtlub-check "batch3 exact-fit words intact"
                 (mtlub-verify-words 2064 508 #x3300))

    ;; 1 byte over on full slot + 1x1 picture refusal
    (mtlub-check "full slot +1B refused"
                 (= (mtlub-try-alloc p 1) #xFFFFFFFF))
    (mtlub-check "full slot 1x1 picture refused"
                 (= (present-picture 1 1) 0))
    (mtlub-check "full slot cursor stays 4096" (= (pr-upload p) 4096))

    ;; ---- 3. Flush without present -> slot 1, request > slot size ----
    (present-flush p)
    (mtlub-check "flush advances slot 0->1" (= (pr-slot p) 1))
    (mtlub-check "flush clears cb" (= (pr-cb p) 0))
    (mtlub-check "flush presents no frame"
                 (and (= (pr-frames p) 0)
                      (= (mtlub-trace-count "frame-end") 0)
                      (= (mtlub-trace-count "flush") 1)))

    (setq *mtlub-slot-base* 4096)
    (present-frame p)
    (mtlub-check "slot1 begin cursor=4096" (= (pr-upload p) 4096))
    (mtlub-check "slot1 begin limit=8192" (= (pr-upload-limit p) 8192))

    ;; Request larger than an entire slot (4097 B > 4096 B)
    (mtlub-check "request > slot refused"
                 (= (mtlub-try-alloc p 4097) #xFFFFFFFF))
    (mtlub-check "picture > slot refused"
                 (= (present-picture 32 33) 0))
    (mtlub-check "slot1 cursor stays 4096 after >slot"
                 (= (pr-upload p) 4096))
    (mtlub-check "slot0 data survives slot1 >slot refusal"
                 (and (mtlub-verify-words 0 256 #x1100)
                      (mtlub-verify-words 1040 256 #x2200)
                      (mtlub-verify-words 2064 508 #x3300)))

    ;; ---- 4. Safe multi-slot rotation vs premature overwrite ----
    ;; Populate slot 1, flush to slot 2, populate slot 2 via exact-fit
    ;; present-picture, flush back to slot 0 (safe reuse after 3 slots).
    (let ((s1 (mtlub-try-alloc p 2048)))
      (mtlub-check "slot1 alloc offset=4096" (= s1 4096))
      (mtlub-fill-words s1 512 #x4400))
    (mtlub-check "slot0 survives slot1 write (no premature overwrite)"
                 (and (mtlub-verify-words 0 256 #x1100)
                      (mtlub-verify-words 2064 508 #x3300)))

    (present-flush p)
    (mtlub-check "flush advances slot 1->2" (= (pr-slot p) 2))
    (setq *mtlub-slot-base* 8192)
    (present-frame p)
    (mtlub-check "slot2 begin cursor=8192" (= (pr-upload p) 8192))
    (mtlub-check "slot2 begin limit=12288" (= (pr-upload-limit p) 12288))
    (mtlub-check "slot2 exact-fit 32x32 picture succeeds"
                 (= (present-picture 32 32) 1))
    (dotimes (i 1024)
      (present-picture-put i (logior #x55000000 i)))
    (mtlub-check "slot0 survives slot2 write"
                 (mtlub-verify-words 0 256 #x1100))
    (mtlub-check "slot1 survives slot2 write"
                 (mtlub-verify-words 4096 512 #x4400))
    (mtlub-check "slot2 picture bytes intact"
                 (and (= (host-mtlp-get 8192 4) #x55000000)
                      (= (host-mtlp-get 12284 4) #x550003FF)))

    (present-flush p)
    (mtlub-check "3rd flush wraps slot 2->0" (= (pr-slot p) 0))
    (mtlub-check "still zero frames presented across 3 flushes"
                 (and (= (pr-frames p) 0)
                      (= (mtlub-trace-count "frame-end") 0)
                      (= (mtlub-trace-count "flush") 3)))

    ;; Safe reuse of slot 0 after full 3-slot rotation
    (setq *mtlub-slot-base* 0)
    (present-frame p)
    (let ((r0 (mtlub-try-alloc p 512)))
      (mtlub-check "slot0 safe reuse offset=0" (= r0 0))
      (mtlub-fill-words r0 128 #x6600))
    (mtlub-check "slot0 reused data intact"
                 (mtlub-verify-words 0 128 #x6600))
    (mtlub-check "slot1 untouched by slot0 reuse"
                 (mtlub-verify-words 4096 512 #x4400))
    (mtlub-check "slot2 untouched by slot0 reuse"
                 (= (host-mtlp-get 8192 4) #x55000000))

    (setq compact-hw *mtlub-high-water*
          compact-fail *mtlub-alloc-fail*)
    (mtlub-check "compact high-water=4096" (= compact-hw 4096))
    (mtlub-check "compact alloc failures=3" (= compact-fail 3))

    ;; ---- 5. Issue #6271 32 MiB / 3-slot (11,184,640 B slice) ----
    (present-flush p)
    (setf (pr-upload-total p) 33554432
          (pr-upload-chunk p) 33554432
          (pr-in-flight p) 3
          (pr-slot p) 0
          (pr-cb p) 0)
    (setq *mtlub-alloc-fail* 0
          *mtlub-high-water* 0
          *mtlub-slot-base* 0)
    (present-frame p)
    (mtlub-check "32M slot0 limit=11184640"
                 (= (pr-upload-limit p) 11184640))
    (mtlub-check "32M batch1 8394304 B fits"
                 (= (mtlub-try-alloc p 8394304) 0))
    (mtlub-check "32M batch2 4147200 B refused"
                 (= (mtlub-try-alloc p 4147200) #xFFFFFFFF))
    (mtlub-check "32M picture 1280x810 refused"
                 (= (present-picture 1280 810) 0))
    (mtlub-check "32M cursor stays 8394304"
                 (= (pr-upload p) 8394304))
    (mtlub-check "32M exact remaining 2790336 B fits"
                 (= (mtlub-try-alloc p 2790336) 8394304))
    (mtlub-check "32M +1B over 11184640 refused"
                 (= (mtlub-try-alloc p 1) #xFFFFFFFF))
    (mtlub-check "32M still zero frames presented"
                 (and (= (pr-frames p) 0)
                      (= (mtlub-trace-count "frame-end") 0)))

    ;; Flush into slot 1: fresh 11,184,640 B slice accepts 4,147,200 B
    (present-flush p)
    (setq *mtlub-slot-base* 11184640)
    (present-frame p)
    (mtlub-check "32M slot1 base=11184640" (= (pr-upload p) 11184640))
    (mtlub-check "32M slot1 limit=22369280"
                 (= (pr-upload-limit p) 22369280))
    (mtlub-check "32M slot1 1280x810 picture succeeds"
                 (= (present-picture 1280 810) 1))
    (mtlub-check "32M slot1 >slot request refused"
                 (= (mtlub-try-alloc p 11184641) #xFFFFFFFF))

    (setq ring32-hw *mtlub-high-water*
          ring32-fail *mtlub-alloc-fail*)
    (mtlub-check "32M high-water=11184640" (= ring32-hw 11184640))
    (mtlub-check "32M alloc failures=3" (= ring32-fail 3))

    ;; One explicit present-frame-end presents exactly 1 frame
    (present-frame-end p 0)
    (mtlub-check "explicit present increments frames to 1"
                 (and (= (pr-frames p) 1)
                      (= (mtlub-trace-count "frame-end") 1)))
    (present-close)

    (format t "mtl_upload_batches: ~D passed, ~D failed, compact-hw=~D, compact-fail=~D, ring32-hw=~D, ring32-fail=~D, flushes=~D, presents=~D~%"
            *mtlub-pass* *mtlub-fail* compact-hw compact-fail
            ring32-hw ring32-fail
            (mtlub-trace-count "flush")
            (mtlub-trace-count "frame-end"))
    (assert (= *mtlub-fail* 0))))

(run-mtl-upload-batches-test)
