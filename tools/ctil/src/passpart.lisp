;;;; passpart.lisp - deterministic neighbour-run Longest-Processing-Time part assignment for --emit-parts
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Groups contiguous specs in declaration/call-discovery order into neighbour runs of target budget
;;;; max(1, total_bytes / (8 * nparts)) so adjacent helpers stay in the same translation unit (preserving
;;;; intra-TU static inlining and keeping _shared.h compact), while any outlier function (>= run budget)
;;;; becomes a 1-function run placed first by in-place O(R log R) LPT min-load bin-packing seeded with
;;;; part 0's globals/init/wrappers byte weight.

(in-package :ctil)

(defconstant +part-max+ 64)

(defstore prt *prt*
  (load +part-max+ (unsigned-byte 64)))

(defun part-name-cmp (na nb)
  "lexicographic comparison of interned name positions NA and NB: -1, 0, or 1"
  (declare (type u32 na nb))
  (if (= na nb)
      0
      (let* ((la (nm-len na))
             (lb (nm-len nb))
             (lim (if (< la lb) la lb))
             (res 0)
             (k 0))
        (declare (type u32 la lb lim k) (type (signed-byte 32) res))
        (loop while (and (= res 0) (< k lim))
              do (let ((ca (nm-at na k))
                       (cb (nm-at nb k)))
                   (declare (type u32 ca cb))
                   (cond ((< ca cb) (setq res -1))
                         ((> ca cb) (setq res 1))))
                 (setq k (+ k 1)))
        (cond
          ((/= res 0) res)
          ((< la lb) -1)
          ((> la lb) 1)
          (t 0)))))

(defun part-spec-before-p (a b)
  "T when spec/run header entry A ((idx bytes . cname-nm)) precedes B in LPT order:
   descending bytes, tie-broken by ascending first cname then ascending start idx"
  (declare (type u32 a b))
  (let ((sa (hp-u64 (hp-car (hp-cdr a))))
        (sb (hp-u64 (hp-car (hp-cdr b)))))
    (declare (type u64 sa sb))
    (cond ((> sa sb) t)
          ((< sa sb) nil)
          (t (let* ((na (logand (hp-u64 (hp-cdr (hp-cdr a))) #xFFFFFFFF))
                    (nb (logand (hp-u64 (hp-cdr (hp-cdr b))) #xFFFFFFFF))
                    (c (part-name-cmp na nb)))
               (declare (type u32 na nb) (type (signed-byte 32) c))
               (cond ((< c 0) t)
                     ((> c 0) nil)
                     (t (< (hp-u64 (hp-car a)) (hp-u64 (hp-car b))))))))))

(defun part-run-before-p (ra rb)
  "T when run sublist RA precedes RB in LPT order"
  (declare (type u32 ra rb))
  (part-spec-before-p (hp-car ra) (hp-car rb)))

(defun part-store-run-bytes (run-start run-bytes)
  "store total RUN-BYTES into the header spec entry of RUN-START for LPT run ordering"
  (declare (type u32 run-start) (type u64 run-bytes))
  (let ((capped (if (> run-bytes #x7FFFFFFFFFFFFFFF) #x7FFFFFFFFFFFFFFF run-bytes)))
    (declare (type u64 capped))
    (hp-set-car (hp-cdr (hp-car run-start)) (hp-int (the s64 capped))))
  0)

(defun part-group-runs (specs np)
  "group contiguous SPECS into neighbour runs of target budget max(1, floor(total_bytes / (8 * NP))),
   keeping at least min(fn_count, NP) runs while isolating any outlier (>= budget) into its own run"
  (declare (type u32 specs np))
  (if (not (h-consp specs))
      +nil+
      (let ((fn-count 0)
            (total-bytes 0)
            (scan specs))
        (declare (type u32 fn-count scan) (type u64 total-bytes))
        (loop while (h-consp scan)
              do (let ((sz (hp-u64 (hp-car (hp-cdr (hp-car scan))))))
                   (declare (type u64 sz))
                   (setq total-bytes (+ total-bytes sz)
                         fn-count (+ fn-count 1)
                         scan (hp-cdr scan))))
        (let* ((denom (the u64 (* 8 np)))
               (q (floor total-bytes denom))
               (run-budget (if (> q 0) q 1))
               (runs-head +nil+)
               (runs-tail +nil+)
               (runs-made 0)
               (run-start +nil+)
               (run-end +nil+)
               (run-bytes 0)
               (cur specs)
               (i 0))
          (declare (type u64 denom q run-budget run-bytes)
                   (type u32 runs-head runs-tail runs-made run-start run-end cur i))
          (loop while (h-consp cur)
                do (let* ((nxt (hp-cdr cur))
                          (fn-sz (hp-u64 (hp-car (hp-cdr (hp-car cur))))))
                     (declare (type u32 nxt) (type u64 fn-sz))
                     (hp-set-cdr cur +nil+)
                     (cond ((= run-start +nil+)
                            (setq run-start cur
                                  run-end cur
                                  run-bytes fn-sz))
                           ((or (and (> run-bytes 0) (> (+ run-bytes fn-sz) run-budget))
                                (< (+ runs-made (the u32 (- fn-count i))) np))
                            (part-store-run-bytes run-start run-bytes)
                            (let ((rcell (hp-cons run-start +nil+)))
                              (declare (type u32 rcell))
                              (if (= runs-head +nil+)
                                  (setq runs-head rcell runs-tail rcell)
                                  (progn
                                    (hp-set-cdr runs-tail rcell)
                                    (setq runs-tail rcell))))
                            (setq runs-made (+ runs-made 1)
                                  run-start cur
                                  run-end cur
                                  run-bytes fn-sz))
                           (t
                            (hp-set-cdr run-end cur)
                            (setq run-end cur
                                  run-bytes (+ run-bytes fn-sz))))
                     (setq cur nxt
                           i (+ i 1))))
          (when (h-consp run-start)
            (part-store-run-bytes run-start run-bytes)
            (let ((rcell (hp-cons run-start +nil+)))
              (declare (type u32 rcell))
              (if (= runs-head +nil+)
                  (setq runs-head rcell runs-tail rcell)
                  (progn
                    (hp-set-cdr runs-tail rcell)
                    (setq runs-tail rcell)))))
          runs-head))))

(defun part-sort-runs (head)
  "in-place iterative bottom-up merge sort of run spine HEAD (0 cons allocations, O(1) stack)"
  (declare (type u32 head))
  (let ((total (hp-length head)))
    (declare (type u32 total))
    (if (<= total 1)
        head
        (let ((width 1))
          (declare (type u32 width))
          (loop while (< width total)
                do (let ((new-head +nil+)
                         (new-tail +nil+)
                         (cur head))
                     (declare (type u32 new-head new-tail cur))
                     (loop while (h-consp cur)
                           do (let ((left cur)
                                    (right +nil+)
                                    (step 1))
                                (declare (type u32 left right step))
                                (loop while (and (< step width) (h-consp (hp-cdr cur)))
                                      do (setq cur (hp-cdr cur) step (+ step 1)))
                                (setq right (hp-cdr cur))
                                (hp-set-cdr cur +nil+)
                                (setq cur right)
                                (when (h-consp right)
                                  (setq step 1)
                                  (loop while (and (< step width) (h-consp (hp-cdr cur)))
                                        do (setq cur (hp-cdr cur) step (+ step 1)))
                                  (let ((next-pair (hp-cdr cur)))
                                    (declare (type u32 next-pair))
                                    (hp-set-cdr cur +nil+)
                                    (setq cur next-pair)))
                                (loop while (and (h-consp left) (h-consp right))
                                      do (let ((pick +nil+))
                                           (declare (type u32 pick))
                                           (if (part-run-before-p (hp-car left) (hp-car right))
                                               (setq pick left left (hp-cdr left))
                                               (setq pick right right (hp-cdr right)))
                                           (hp-set-cdr pick +nil+)
                                           (if (= new-head +nil+)
                                               (setq new-head pick new-tail pick)
                                               (progn
                                                 (hp-set-cdr new-tail pick)
                                                 (setq new-tail pick)))))
                                (let ((rem (if (h-consp left) left right)))
                                  (declare (type u32 rem))
                                  (when (h-consp rem)
                                    (if (= new-head +nil+)
                                        (setq new-head rem new-tail rem)
                                        (hp-set-cdr new-tail rem))
                                    (loop while (h-consp (hp-cdr new-tail))
                                          do (setq new-tail (hp-cdr new-tail)))))))
                     (setq head new-head
                           width (+ width width))))
          head))))

(defun assign-kit-parts (nparts part0-bytes-h specs)
  "Assign SPECS ((idx sbytes . cname-nm) ...) across NPARTS (1..64) by neighbour-run
   LPT min-load bin-packing seeded with PART0-BYTES-H on part 0. Rewrites SPECS into
   ((idx . part) ...) and returns it."
  (declare (type u32 nparts part0-bytes-h specs))
  (if (not (h-consp specs))
      +nil+
      (let ((np (cond
                  ((< nparts 1) 1)
                  ((> nparts +part-max+) +part-max+)
                  (t nparts)))
            (p0 (if (h-intp part0-bytes-h) (hp-u64 part0-bytes-h) 0)))
        (declare (type u32 np) (type u64 p0))
        (setf (aref (prt-load *prt*) 0) p0)
        (loop for p of-type u32 from 1 below np
              do (setf (aref (prt-load *prt*) p) 0))
        (let* ((runs (part-group-runs specs np))
               (sorted (part-sort-runs runs))
               (rnode sorted)
               (out-head +nil+)
               (out-tail +nil+))
          (declare (type u32 runs sorted rnode out-head out-tail))
          (loop while (h-consp rnode)
                do (let* ((sub (hp-car rnode))
                          (sz (hp-u64 (hp-car (hp-cdr (hp-car sub)))))
                          (best 0)
                          (best-load (aref (prt-load *prt*) 0)))
                     (declare (type u32 sub best) (type u64 sz best-load))
                     (loop for p of-type u32 from 1 below np
                           do (let ((ld (aref (prt-load *prt*) p)))
                                (declare (type u64 ld))
                                (when (< ld best-load)
                                  (setq best p best-load ld))))
                     (setf (aref (prt-load *prt*) best) (+ best-load sz))
                     (let ((best-h (hp-int best))
                           (fnode sub)
                           (last-fnode +nil+))
                       (declare (type u32 best-h fnode last-fnode))
                       (loop while (h-consp fnode)
                             do (let ((entry (hp-car fnode)))
                                  (declare (type u32 entry))
                                  (hp-set-cdr entry best-h)
                                  (setq last-fnode fnode
                                        fnode (hp-cdr fnode))))
                       (when (h-consp sub)
                         (if (= out-head +nil+)
                             (setq out-head sub out-tail last-fnode)
                             (progn
                               (hp-set-cdr out-tail sub)
                               (setq out-tail last-fnode)))))
                     (setq rnode (hp-cdr rnode))))
          out-head))))
