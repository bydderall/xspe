;;;; main.lisp - xdec: a program's segments in, its functions and their C out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(defun say-number (x base)
  (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) base))
  (let ((unit 1))
    (declare (type (unsigned-byte 64) unit))
    (loop (when (< (floor x unit) base) (return)) (setq unit (* unit base)))
    (loop (let ((d (mod (floor x unit) base))) (declare (type (unsigned-byte 8) d)) (host-write-char (if (< d 10) (+ 48 d) (+ 87 d))))
          (when (= unit 1) (return))
          (setq unit (floor unit base))))
  nil)

(defun say-field (x base) (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) base)) (host-write-char 32) (say-number x base) nil)

(defun lift-all ()
  "every function lifted until what they pass each other changes no more -> how many walks that took"
  (let ((walks 0))
    (declare (type (unsigned-byte 32) walks))
    (loop
      (setq *lf-sig-changed* 0 *lf-phase* walks walks (1+ walks))
      (dr-reset) (dc-reset)
      (loop for f of-type (unsigned-byte 32) from 1 to (df-count) do (guest-lift f))
      (when (or (= *lf-sig-changed* 0) (>= walks 12)) (return walks)))))

(defun say-functions ()
  "a line for each function: F, its address, its size, why it was refused, its arguments (integer, float, stack), its result, its unit"
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (host-write-char 70) (say-field (df-addr f) 16) (say-field (df-size f) 16) (say-field (df-why f) 10)
           (say-field (aref *lf-sig-int* f) 16) (say-field (aref *lf-sig-float* f) 16) (say-field (aref *lf-sig-stack* f) 10)
           (say-field (dec-lf-gives-back f) 16) (say-field (df-unit f) 10) (host-write-char 10))
  nil)

(defun say-values ()
  "the function in the tables, a line for each block and value: for whoever works on the lifter"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (/= (db-end b) 0)
             (host-write-string "B") (say-number b 10) (say-field (db-pc b) 16) (host-write-string " end") (say-field (db-end b) 10)
             (say-field (db-cond b) 10) (say-field (db-s0 b) 10) (say-field (db-s1 b) 10) (host-write-char 10)
             (let ((v (db-first b)))
               (declare (type (unsigned-byte 32) v))
               (loop
                 (when (= v 0) (return))
                 (host-write-string "  ") (say-field v 10) (host-write-string " op") (say-field (dv-op v) 10) (say-field (dv-width v) 10)
                 (host-write-string " #") (say-number (dv-imm v) 16) (host-write-string " :")
                 (dotimes (k (dec-nargs v))
                   (let ((x (dec-arg v k)))
                     (declare (type (unsigned-byte 32) x))
                     (if (or (dec-const-p x) (= (dv-op x) (dop addr)))
                         (progn (host-write-string " $") (say-number (dv-imm x) 16))
                         (say-field x 10))))
                 (host-write-char 10)
                 (setq v (dv-next v))))))
  nil)

(define-entry main "main" ()
  (dec-begin-program)
  (guest-setup)
  (when (= (load-segments 0) 0) (host-write-string "xdec: the segments cannot be read") (host-write-char 10) (return-from main nil))
  (loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
        do (when (logtest (dg-flags g) +dec-seg-exec+) (guest-sweep (dg-addr g) (+ (dg-addr g) (dg-size g)))))
  (dec-sort-funcs)
  (let ((walks (lift-all)))
    (declare (type (unsigned-byte 32) walks))
    (host-write-string "walks") (say-field walks 10) (host-write-string " functions") (say-field (df-count) 10) (host-write-char 10))
  (dec-units)
  (if (>= (host-arg-byte 1 0) 0)
      ;; one function's values: its address, hexadecimal
      (let ((x 0) (k 0))
        (declare (type (unsigned-byte 64) x) (type (unsigned-byte 32) k))
        (loop (let ((c (host-arg-byte 1 k)))
                (declare (type (signed-byte 32) c))
                (when (< c 0) (return))
                (setq x (logior (wrap 64 (ash x 4)) (wrap 8 (if (<= c 57) (- c 48) (- c 87)))) k (1+ k))))
        (let ((f (dec-func-at x))) (declare (type (unsigned-byte 32) f)) (when (/= f 0) (guest-lift f) (say-values))))
      (say-functions))
  nil)
