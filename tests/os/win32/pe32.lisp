;;;; pe32.lisp - win32_pe32: a PE32 image made here, mapped, relocated and bound by the loader of the NT target x86.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The image ([PECOFF]): ImageBase 10000000h, one section of 200h bytes at RVA 1000h that holds a word of each
;;;; relocation kind x86 has here (HIGHLOW, HIGH, LOW), an import by ordinal and one by name, a TLS directory and the
;;;; relocation block. The loader's range starts at 400000h: the difference is F0400000h.

(in-package :sys.x64)

(defvar *t-bad* 0)
(defun t-want (what got want)
  (unless (eql got want)
    (incf *t-bad*)
    (format t "FAIL: ~A: ~X, not ~X~%" what got want)))

(defvar *img* (make-array #x400 :element-type '(unsigned-byte 8) :initial-element 0))
(defun put (bytes at v) (dotimes (i bytes) (setf (aref *img* (+ at i)) (ldb (byte 8 (* 8 i)) v))))
(defun put-text (at s) (dotimes (i (length s)) (setf (aref *img* (+ at i)) (char-code (char s i)))))
(defun rva (x) (+ #x200 (- x #x1000)))

(defun make-image (machine magic)
  (fill *img* 0)
  (put 2 0 #x5A4D) (put 4 #x3C #x40) (put 4 #x40 #x4550)
  (put 2 #x44 machine) (put 2 #x46 1) (put 2 #x54 #xE0) (put 2 #x56 #x102)
  (let ((opt #x58))
    (put 2 opt magic) (put 4 (+ opt #x10) #x1010) (put 4 (+ opt #x1C) #x10000000)
    (put 4 (+ opt #x20) #x1000) (put 4 (+ opt #x24) #x200) (put 4 (+ opt #x38) #x2000) (put 4 (+ opt #x3C) #x200)
    (put 4 (+ opt #x5C) 16)
    (flet ((dir (d at n) (put 4 (+ opt #x60 (* 8 d)) at) (put 4 (+ opt #x64 (* 8 d)) n)))
      (dir 1 #x1020 40) (dir 5 #x1100 20) (dir 9 #x10B0 24)))
  (let ((s #x138))
    (put-text s ".data") (put 4 (+ s 8) #x200) (put 4 (+ s 12) #x1000) (put 4 (+ s 16) #x200) (put 4 (+ s 20) #x200))
  (put 4 (rva #x1000) #x10001010) (put 2 (rva #x1004) #x1000) (put 2 (rva #x1006) #x1234)
  ;; the import descriptor: lookup table, name, IAT
  (put 4 (rva #x1020) #x1060) (put 4 (rva #x102C) #x1090) (put 4 (rva #x1030) #x1070)
  (put 4 (rva #x1060) #x80000007) (put 4 (rva #x1064) #x10A0)
  (put-text (rva #x1090) "x.dll") (put-text (rva #x10A2) "Foo")
  ;; the TLS directory: the template, its end, the index's place, no callbacks, 8 zero bytes
  (put 4 (rva #x10B0) #x100010C8) (put 4 (rva #x10B4) #x100010CC) (put 4 (rva #x10B8) #x100010D0) (put 4 (rva #x10C0) 8)
  (put 4 (rva #x10D0) 99)
  (put 4 (rva #x1100) #x1000) (put 4 (rva #x1104) 20)
  (loop for e in '(#x3000 #x1004 #x2006 #x30B0 #x30B4 #x30B8) for i from 0 do (put 2 (rva (+ #x1108 (* 2 i))) e))
  (lib:ref-host-file-put "/t/a.exe" (copy-seq *img*)))

(defun load-it ()
  (stage-reset)
  (pe-reset)
  (let ((p "/t/a.exe"))
    (dotimes (i (length p)) (mem-write 8 (+ +kdata-base+ #x80000 i) (char-code (char p i))))
    (pe-load (+ +kdata-base+ #x80000) (length p))))

(make-image #x14C #x10B)
(t-want "the image loads" (load-it) 0)
(t-want "its base" (aref *mod-base* 0) #x400000)
(t-want "its entry" (aref *mod-entry* 0) #x401010)
(t-want "its header's ImageBase" (mem-read 32 (+ #x400058 #x1C) :le) #x400000)
(t-want "HIGHLOW" (mem-read 32 #x401000 :le) #x401010)
(t-want "HIGH" (mem-read 16 #x401004 :le) #x0040)
(t-want "LOW" (mem-read 16 #x401006 :le) #x1234)
(t-want "the TLS template" (aref *mod-tls-start* 0) #x4010C8)
(t-want "its end" (aref *mod-tls-end* 0) #x4010CC)
(t-want "its zero bytes" (aref *mod-tls-zero* 0) 8)
(t-want "its index, written" (mem-read 32 #x4010D0 :le) 0)
(pe-link 0)
(t-want "two imports nothing has" *unk-count* 2)
(t-want "the first by ordinal" (aref *unk-ordinal* 0) 7)
(t-want "the first slot of the IAT" (mem-read 32 #x401070 :le) (+ +thunk-base+ (* 16 +hle-max+)))
(t-want "the second, 4 bytes on" (mem-read 32 #x401074 :le) (+ +thunk-base+ (* 16 (+ +hle-max+ 1))))
(t-want "the second's name" (aref *unk-name* 1) #x4010A2)
(t-want "the tables' end is left" (mem-read 32 #x401078 :le) 0)

;; an image without a relocation directory has nothing to relocate and is loaded anywhere (one of a DLL of data alone);
;; one whose header says that its relocations were stripped is refused away from its own base
(defun without-relocs (flags)
  (make-image #x14C #x10B)
  (put 2 #x56 flags) (put 4 (+ #x58 #x60 40) 0) (put 4 (+ #x58 #x64 40) 0)
  (lib:ref-host-file-put "/t/a.exe" (copy-seq *img*)))
(without-relocs #x102)
(t-want "an image with nothing to relocate" (load-it) 0)
(t-want "its base" (aref *mod-base* 0) #x400000)
(t-want "its words as they were" (mem-read 32 #x401000 :le) #x10001010)
(without-relocs #x103)
(t-want "an image with its relocations stripped" (load-it) lib:fmt-e-unsupported)

;; an x86-64 image, and a PE32+ header in an x86 one, are refused
(make-image #x8664 #x10B)
(t-want "another CPU's image" (load-it) lib:fmt-e-unsupported)
(make-image #x14C #x20B)
(t-want "another width's header" (load-it) lib:fmt-e-unsupported)

(if (= *t-bad* 0) (format t "PASS: PE32 images~%") (format t "~D failed~%" *t-bad*))
