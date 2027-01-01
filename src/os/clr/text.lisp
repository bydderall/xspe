;;;; text.lisp - UTF-8 and UTF-16, and text built in a StringBuilder, for the library's own use.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; UTF-8 is RFC 3629's: an ill-formed sequence gives one U+FFFD for each of its maximal parts (The Unicode
;;;; Standard, 3.9, "U+FFFD Substitution of Maximal Subparts").

(in-package :os.clr)

(declaim (type u32 *u8-next*))
(defparameter *u8-next* 0 "where UTF8-CODE ended")

(defun utf8-code (at end)
  "the code point at AT, before END; *U8-NEXT* is past it"
  (declare (type u32 at end))
  (lets ((b u32 (rd8 at)) (n u32 0) (lo u32 #x80) (hi u32 #xBF) (c u32 0))
    (inc at)
    (cond ((< b #x80) (setq *u8-next* at) (return-from utf8-code b))
          ((and (>= b #xC2) (<= b #xDF)) (setq n 1 c (logand b #x1F)))
          ((and (>= b #xE0) (<= b #xEF))
           (setq n 2 c (logand b #x0F))
           (when (= b #xE0) (setq lo #xA0))
           (when (= b #xED) (setq hi #x9F)))                          ; no surrogates
          ((and (>= b #xF0) (<= b #xF4))
           (setq n 3 c (logand b #x07))
           (when (= b #xF0) (setq lo #x90))
           (when (= b #xF4) (setq hi #x8F))))
    (when (= n 0) (setq *u8-next* at) (return-from utf8-code #xFFFD))
    (loop while (> n 0) do
      (let ((x (if (< at end) (rd8 at) 0)))
        (declare (type u32 x))
        (when (or (< x lo) (> x hi)) (setq *u8-next* at) (return-from utf8-code #xFFFD))
        (setq c (wrap 32 (logior (ash c 6) (logand x #x3F))) lo #x80 hi #xBF n (- n 1))
        (inc at)))
    (setq *u8-next* at)
    c))

(defun utf8-unit-count (at n)
  "the UTF-16 units of the N bytes of UTF-8 at AT"
  (declare (type u32 at n))
  (lets ((end u32 (w+ at n)) (units u32 0))
    (loop while (< at end) do
      (inc units (if (> (utf8-code at end) #xFFFF) 2 1))
      (setq at *u8-next*))
    units))

(defun utf8-decode (at n to)
  (declare (type u32 at n to))
  (lets ((end u32 (w+ at n)))
    (loop while (< at end) do
      (let ((c (utf8-code at end)))
        (declare (type u32 c))
        (if (> c #xFFFF)
            (progn (wr16 to (+ #xD800 (ash (- c #x10000) -10)))
                   (wr16 (+ to 2) (+ #xDC00 (logand (- c #x10000) #x3FF)))
                   (inc to 4))
            (progn (wr16 to c) (inc to 2))))
      (setq at *u8-next*)))
  nil)

(declaim (type u32 *u16-next*))
(defparameter *u16-next* 0)
(defun utf16-code (at end)
  "the code point of the UTF-16 units at AT; *U16-NEXT* is past it; half a surrogate pair is U+FFFD"
  (declare (type u32 at end))
  (lets ((c u32 (rd16 at)))
    (inc at 2)
    (setq *u16-next* at)
    (cond ((or (< c #xD800) (> c #xDFFF)) c)
          ((and (< c #xDC00) (< at end) (= (logand (rd16 at) #xFC00) #xDC00))
           (setq *u16-next* (w+ at 2))
           (+ #x10000 (ash (- c #xD800) 10) (- (rd16 at) #xDC00)))
          (t #xFFFD))))

(defun utf8-bytes-of (at units)
  "the bytes of UTF-8 of the UNITS UTF-16 units at AT"
  (declare (type u32 at units))
  (lets ((end u32 (w+ at (* 2 units))) (n u32 0))
    (loop while (< at end) do
      (let ((c (utf16-code at end)))
        (declare (type u32 c))
        (inc n (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))
      (setq at *u16-next*))
    n))

(defun utf8-encode (at units to)
  "the UNITS UTF-16 units at AT as UTF-8 at TO -> the bytes"
  (declare (type u32 at units to))
  (lets ((end u32 (w+ at (* 2 units))) (start u32 to))
    (loop while (< at end) do
      (let ((c (utf16-code at end)))
        (declare (type u32 c))
        (cond ((< c #x80) (wr8 to c) (inc to))
              ((< c #x800) (wr8 to (logior #xC0 (ash c -6))) (wr8 (+ to 1) (logior #x80 (logand c #x3F))) (inc to 2))
              ((< c #x10000)
               (wr8 to (logior #xE0 (ash c -12))) (wr8 (+ to 1) (logior #x80 (logand (ash c -6) #x3F)))
               (wr8 (+ to 2) (logior #x80 (logand c #x3F))) (inc to 3))
              (t (wr8 to (logior #xF0 (ash c -18))) (wr8 (+ to 1) (logior #x80 (logand (ash c -12) #x3F)))
                 (wr8 (+ to 2) (logior #x80 (logand (ash c -6) #x3F))) (wr8 (+ to 3) (logior #x80 (logand c #x3F)))
                 (inc to 4))))
      (setq at *u16-next*))
    (wrap 32 (- to start))))

;;; ---- a StringBuilder (lib/types.lisp): _chars, a char[] with room, and _length ----------------------------------

(defhelper sb-new () u32
  (let ((sb (chk (new-obj cpu (type-rec "System.Text.StringBuilder")))))
    (set-ref sb "System.Text.StringBuilder" "_chars" (chk (new-array cpu (type-rec "System.Char") 32)))
    sb))

(defhelper sb-room ((sb u32) (more u32)) u32
  "room for MORE characters -> the address of the first free one, or 0 with an exception pending"
  (lets ((chars u32 (get-ref sb "System.Text.StringBuilder" "_chars")) (n u32 (get-u4 sb "System.Text.StringBuilder" "_length"))
         (cap u32 (if (= chars 0) 0 (len-of chars))))
    (when (> (+ n more) cap)
      (let ((to (chk (new-array cpu (type-rec "System.Char") (max (* 2 cap) (+ n more))))))
        (when (> n 0) (copy-bytes (+ to 8) (+ chars 8) (* 2 n)))
        (set-ref sb "System.Text.StringBuilder" "_chars" to)
        (setq chars to)))
    (w+ chars 8 (* 2 n))))

(defhelper sb-units ((sb u32) (ea u32) (n u32)) u32
  "append N UTF-16 units at EA"
  (let ((to (chk (sb-room cpu sb n))))
    (copy-bytes to ea (* 2 n))
    (set-i4 sb "System.Text.StringBuilder" "_length" (+ n (get-u4 sb "System.Text.StringBuilder" "_length")))
    0))

(defhelper sb-char ((sb u32) (c u32)) u32
  (let ((to (chk (sb-room cpu sb 1))))
    (wr16 to (wrap 16 c))
    (set-i4 sb "System.Text.StringBuilder" "_length" (+ 1 (get-u4 sb "System.Text.StringBuilder" "_length")))
    0))

(defhelper sb-str ((sb u32) (s u32)) u32
  "append the String S; null is nothing"
  (if (= s 0) 0 (sb-units cpu sb (w+ s 8) (len-of s))))

(defmacro sb-lit (sb text) `(sb-str cpu ,sb (lit ,text)))

(defhelper sb-utf8 ((sb u32) (ea u32)) u32
  "append the NUL-ended UTF-8 at EA, 0 for nothing"
  (if (= ea 0)
      0
      (lets ((n u32 (cstr-units ea)) (units u32 (utf8-unit-count ea (cstr-units ea))) (to u32 (chk (sb-room cpu sb units))))
        (utf8-decode ea n to)
        (set-i4 sb "System.Text.StringBuilder" "_length" (+ units (get-u4 sb "System.Text.StringBuilder" "_length")))
        0)))

(defhelper sb-udec ((sb u32) (v u64) (digits u32)) u32
  "append V in decimal, with zeros before it up to DIGITS digits"
  (lets ((n u32 1) (x u64 v) (to u32 0))
    (loop while (>= x 10) do (setq x (truncate x 10)) (inc n))
    (when (< n digits) (setq n digits))
    (setq to (chk (sb-room cpu sb n)) x v)
    (loop for k from (- n 1) downto 0 do
      (wr16 (+ to (* 2 k)) (+ 48 (rem x 10)))
      (setq x (truncate x 10)))
    (set-i4 sb "System.Text.StringBuilder" "_length" (+ n (get-u4 sb "System.Text.StringBuilder" "_length")))
    0))

(defhelper sb-dec ((sb u32) (v s64)) u32
  (when (< v 0) (chk (sb-char cpu sb 45)))
  (sb-udec cpu sb (wrap 64 (abs v)) 1))

(defhelper sb-hex ((sb u32) (v u64) (digits u32) (upper u32)) u32
  (lets ((n u32 (max 1 (truncate (+ (integer-length v) 3) 4))) (to u32 0))
    (when (< n digits) (setq n digits))
    (setq to (chk (sb-room cpu sb n)))
    (dotimes (k n)
      (let* ((shift (* 4 (- n 1 k))) (d (if (> shift 60) 0 (logand (ash v (- shift)) 15))))
        (declare (type u32 shift d))
        (wr16 (+ to (* 2 k)) (if (< d 10) (+ 48 d) (+ (if (= upper 1) 55 87) d)))))
    (set-i4 sb "System.Text.StringBuilder" "_length" (+ n (get-u4 sb "System.Text.StringBuilder" "_length")))
    0))

(defhelper sb-string ((sb u32)) u32
  "the text as a String"
  (let ((n (get-u4 sb "System.Text.StringBuilder" "_length")))
    (declare (type u32 n))
    (if (= n 0) (lit "") (clr-string-new cpu (w+ 8 (get-ref sb "System.Text.StringBuilder" "_chars")) n))))

(defun str-eq (a b)
  "1 when the Strings A and B, neither null, have the same characters"
  (declare (type u32 a b))
  (let ((n (len-of a)))
    (declare (type u32 n))
    (when (= a b) (return-from str-eq 1))
    (when (/= n (len-of b)) (return-from str-eq 0))
    (dotimes (i n) (when (/= (char-at a i) (char-at b i)) (return-from str-eq 0)))
    1))

(defun units-hash (ea n)
  "a hash of N UTF-16 units (FNV-1a: G. Fowler, L. C. Noll, K.-P. Vo, IETF draft-eastlake-fnv, 32 bits)"
  (declare (type u32 ea n))
  (lets ((h u32 #x811C9DC5))
    (dotimes (i n)
      (let ((c (rd16 (+ ea (* 2 i)))))
        (setq h (wrap 32 (* (logxor h (logand c 255)) #x01000193)))
        (setq h (wrap 32 (* (logxor h (ash c -8)) #x01000193)))))
    h))
