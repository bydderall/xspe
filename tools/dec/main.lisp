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
      (when (or (= *lf-sig-changed* 0) (>= walks 16)) (return walks)))))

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

;;; ---- the whole program --------------------------------------------------------------------------------------------

(defun analyse (f)
  "function F in the tables, its values plain, its blocks in order, its variables typed -> 1, or 0: it was refused"
  (declare (type (unsigned-byte 32) f))
  (guest-lift f)
  (cond ((/= (df-why f) 0) 0)
        (t (dec-idioms) (dec-flow) (dec-types f)
           (if (dec-full-p) (progn (setf (df-why f) +lf-why-full+) 0) 1))))

(defun analyse-all ()
  "the first walk: what each function says of types, names and classes, then all of it together"
  (dec-cxx-begin)
  (dr-reset) (dc-reset)
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (and (= (df-why f) 0) (= (analyse f) 1)) (dec-names-note f) (dec-cxx f)))
  (dec-types-program)
  (dec-cxx-program)
  (dec-names-program)
  nil)

(defun say-text ()
  "what DEC-OUT has written so far, and the text empty again"
  (dotimes (k *dec-out-end*) (host-write-char (aref *dec-out-text* k)))
  (dec-out-reset)
  nil)

(defun say-function (f)
  "the C of function F"
  (declare (type (unsigned-byte 32) f))
  (if (and (= (df-why f) 0) (= (analyse f) 1))
      (progn (dec-cxx f) (dec-names f) (dec-emit-func f (dec-structure)))
      (dec-emit-func f 0))
  (say-text)
  nil)

(defun say-program ()
  "every unit, then the header that they include, each after a line that names its file"
  (dec-out-reset)
  (loop for u of-type (unsigned-byte 32) from 1 to (du-count)
        do (host-write-string "//// unit_") (say-number (df-addr (du-first u)) 16) (host-write-string ".c") (host-write-char 10)
           (dec-emit-unit u) (say-text)
           (loop for f of-type (unsigned-byte 32) from (du-first u) to (du-last u) do (say-function f)))
  (host-write-string "//// types.h") (host-write-char 10)
  (dec-emit-types) (say-text)
  nil)

(defun parse-hex-byte (c)
  "hexadecimal digit value 0..15 of ASCII byte C, or 255 if not a hex digit"
  (declare (type (signed-byte 32) c))
  (cond ((and (>= c 48) (<= c 57)) (wrap 8 (- c 48)))
        ((and (>= c 65) (<= c 70)) (wrap 8 (- c 55)))
        ((and (>= c 97) (<= c 102)) (wrap 8 (- c 87)))
        (t 255)))

(defun arg-address (n)
  "the hexadecimal argument N (optional 0x/0X prefix, upper or lower case); 0 if invalid"
  (declare (type (unsigned-byte 32) n))
  (let ((x 0) (k 0) (digits 0))
    (declare (type (unsigned-byte 64) x) (type (unsigned-byte 32) k digits))
    (when (and (= (host-arg-byte n 0) 48)
               (let ((c1 (host-arg-byte n 1)))
                 (declare (type (signed-byte 32) c1))
                 (or (= c1 120) (= c1 88))))
      (setq k 2))
    (loop
      (let ((c (host-arg-byte n k)))
        (declare (type (signed-byte 32) c))
        (when (< c 0) (return (if (> digits 0) x 0)))
        (let ((d (parse-hex-byte c)))
          (declare (type (unsigned-byte 8) d))
          (when (= d 255) (return 0))
          (setq x (logior (wrap 64 (ash x 4)) d) k (1+ k) digits (1+ digits)))))))

(define-entry main "main" ()
  (dec-begin-program)
  (guest-setup)
  (when (= (load-segments 0) 0) (host-write-string "xdec: the segments cannot be read") (host-write-char 10) (return-from main nil))
  (loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
        do (when (logtest (dg-flags g) +dec-seg-exec+) (guest-sweep (dg-addr g) (+ (dg-addr g) (dg-size g)))))
  (dec-sort-funcs)
  (let ((walks (lift-all)) (what (host-arg-byte 1 0)) (f 0))
    (declare (type (unsigned-byte 32) walks f) (type (signed-byte 32) what))
    (dec-units)
    (when (>= (host-arg-byte 2 0) 0) (setq f (dec-func-at (arg-address 2))))
    (cond ((= what 118) (when (/= f 0) (guest-lift f) (say-values)))                      ; v
          ((= what 112) (when (/= f 0) (guest-lift f) (dec-idioms) (say-values)))         ; p
          ((= what 99) (analyse-all) (if (/= f 0) (say-function f) (say-program)))        ; c
          (t (host-write-string "walks") (say-field walks 10) (host-write-string " functions") (say-field (df-count) 10)
             (host-write-char 10)
             (say-functions))))
  nil)
