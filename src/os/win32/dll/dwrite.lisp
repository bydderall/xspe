;;;; dwrite.lisp - dwrite.dll, a virtual DLL: its exports, the stubs made from Wine's spec (tools/winspec).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Patched by tools/winspec (XSPE_REGEN, cmake/win32.cmake): the header and the stubs after the line
;;;; STUBS are made again from Wine 957ac7cfa dlls/dwrite/dwrite.spec ([WINESRC]: names, ordinals, argument
;;;; kinds, forwards; facts only), the forms between them are kept. Filling a function: its form moved
;;;; above STUBS with its :ret and :args from the documentation and a body (src/os/win32/README.md).

(in-package :os.win32)

(defwin32-dll "dwrite.dll" :path "C:\\Windows\\System32\\dwrite.dll")

;;; The Unix library ([WINE1118] dlls/dwrite/unixlib.h, enum font_backend_funcs): nt/dwrite.lisp has what the calls do.
(defwin32-unix 0 (progn args (font-ensure) 0)) ; process_attach
(defwin32-unix 1 (progn args 0))               ; process_detach
(defwin32-unix 2 (dw-create (nt-ptr args) (mem-read 64 (+ args 8) :le) (dw-u32 16) (nt-ptr (dw-arg 20 0))))
(defwin32-unix 3
  (let ((n (mem-read 64 args :le)))
    (declare (type u64 n))
    (when (and (> n 0) (<= n +dw-faces+)) (setf (aref *dw-size* (- n 1)) 0))
    (when (= n *dw-open*) (setq *dw-open* 0))
    0))
(defwin32-unix 4
  (with-dw-object (let ((px (dw-pixels (+ args 16))))
                    (if (= px 0) #xC0000001 (dw-outline px (dw-u32 8) (dw-u32 12) (nt-ptr (dw-arg 20 0)))))))
(defwin32-unix 5 (with-dw-object (mem-write 32 (nt-ptr (+ args 8)) (ttf-glyphs *dw-ttf*) :le) 0))
(defwin32-unix 6
  (let ((advance (nt-ptr (dw-arg 20 0))) (contours (nt-ptr (dw-arg 20 1))) (px (dw-pixels (+ args 16))))
    (declare (type u64 advance contours) (type u32 px))
    (mem-write 32 advance 0 :le)
    (mem-write 32 contours 0 :le)
    (with-dw-object
      (if (= px 0)
          #xC0000001
          (progn (mem-write 32 advance (wrap 32 (ttf-advance *dw-ttf* (dw-u32 8) px)) :le)
                 (ttf-measure *dw-ttf* (dw-u32 8) px)
                 (mem-write 32 contours (if (= *ttf-w* 0) 0 1) :le)
                 0)))))
(defwin32-unix 7
  (let ((bbox (nt-ptr (dw-arg 36 0))) (px (dw-pixels (+ args 16))) (r 0))
    (declare (type u64 bbox) (type u32 px) (type s32 r))
    (mem-write 64 bbox 0 :le)
    (mem-write 64 (+ bbox 8) 0 :le)
    (with-dw-object
      (when (= px 0) (setq r -1))
      (when (= r 0)
        (dw-matrix-at (dw-u32 8) (+ args 20))
        (setq r (ttf-measure *dw-ttf* (dw-u32 12) px))
        (ttf-upright)
        (wnd-put-rect bbox *ttf-left* *ttf-top* (+ *ttf-left* (sext 32 *ttf-w*)) (+ *ttf-top* (sext 32 *ttf-h*))))
      (if (= r 0) 0 #xC0000001))))
(defwin32-unix 8
  (with-dw-object
    (let ((px (dw-pixels (+ args 20))))
      (declare (type u32 px))
      (if (= px 0)
          #xC0000001
          (dw-bitmap px (dw-u32 8) (dw-u32 12) (dw-u32 16) (+ args 24) (+ args 40) (sext 32 (dw-u32 56))
                     (nt-ptr (dw-arg 60 0)) (nt-ptr (dw-arg 60 1)))))))
(defwin32-unix 9 (with-dw-object (dw-design-metrics (dw-u32 12) (dw-u32 16) (dw-u32 20) (nt-ptr (+ args 24)))))

;;; STUBS (tools/winspec): 1. A stub says its name at its first call and returns 0.
(defwin32-stdcall "DWriteCreateFactory" :ret :u64 :args ((long1 :i64) (ptr2 :addr) (ptr3 :addr)))
