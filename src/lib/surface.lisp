;;;; surface.lisp - a 2D surface's layout in the standard swizzle modes: the element offsets, the DXGI element bytes, the block and the padded size.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The one copy of the standard tile rule and of the DXGI element sizes. src/isa/rdna (tile.lisp's std-tile-offset),
;;;; src/isa/dx12 (surf.lisp) and src/os/xbox/hle (xgtile.lisp, which xone loads with neither ISA) call it and keep no copy.
;;;; Package LIB.SURFACE. Loaded by src/lib/files.cmake, so every build has it, and by the test lists that load one of its
;;;; users without XSPE_LIB (tests/isa/rdna/tests.cmake, tests/isa/dx12/tests.cmake, tests/present/tests.cmake).
;;;;
;;;; The standard modes 1, 5 and 9 (SW_256B_S, SW_4KB_S, SW_64KB_S) of RDNA 2's gfx10 addressing: the modes of Mesa's
;;;; addrlib [MESAADDR] (gfx10SwizzlePattern.h), KytyPS5's kStandard256B, kStandard4KB and kStandard64KB [KYTYPS5]. An
;;;; element's byte offset in a block has bit i from the coordinate bit named at place i of its bytes' pattern:
;;;; GFX10_SW_64K_S_PATINFO's nibbles for one pipe (the standard modes take no pipe XOR), NIBBLE01 then NIBBLE2 then
;;;; NIBBLE3. A block of 2^8 bytes takes places 0..7, one of 2^12 0..11, one of 2^16 all 16; the block's width and height
;;;; are the coordinate bits its places name. Blocks lie in rows, the surface's width rounded up to the block's
;;;; (Gfx10Lib::ComputeSurfaceInfoMicroTiled and MacroTiled, PowTwoAlign). One level alone: a mip chain and its tail are
;;;; not described.
;;;;
;;;; The DXGI element bytes are those of [DXHEADERS] (dxgiformat.idl); a block-compressed format counts 4x4 texels an
;;;; element.
;;;;
;;;; Not described, so the callers refuse them: a mip chain, an array of slices, a sample count above 1, a 1D or 3D
;;;; surface, a mode other than 1, 5 or 9, and a format the table does not hold (dxgi-element-bytes gives 0 for it).

(defpackage :lib.surface
  (:use :cl :core)
  (:export #:std-tile-offset #:dxgi-element-bytes #:dxgi-compressed-p #:surface-block-bytes
           #:surface-block-dims #:surface-elements #:surface-size
           #:surface-staging-stride #:surface-staging-size
           #:std-tile-deswizzle-2d #:gob-x-off #:gob-y-off #:gob-row-base #:gob-col-off
           #:gob-offset-2d #:gob-deswizzle-2d #:gob-swizzle-2d))

(in-package :lib.surface)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *std-tile-bits*
    ;; bytes an element -> the source of byte-offset bits 0..15 (0: none)
    '((1 (x0 x1 x2 x3 y0 y1 y2 y3  y4 x4 y5 x5  y6 x6 y7 x7))
      (2 (0 x0 x1 x2 y0 y1 y2 x3   y3 x4 y4 x5  y5 x6 y6 x7))
      (4 (0 0 x0 x1 y0 y1 y2 x2    y3 x3 y4 x4  y5 x5 y6 x6))
      (8 (0 0 0 x0 y0 y1 x1 x2     y2 x3 y3 x4  y4 x5 y5 x6))
      (16 (0 0 0 0 y0 y1 x0 x1     y2 x2 y3 x3  y4 x4 y5 x5))))

  (defun std-tile-source (s)
    "(axis . bit) of a pattern entry, nil for 0"
    (unless (eql s 0)
      (let ((n (symbol-name s)))
        (cons (if (char-equal (char n 0) #\x) 'x 'y) (parse-integer n :start 1)))))

  (defun std-tile-side (bits places axis)
    "log2 of the block's side along AXIS: the highest bit of AXIS its first PLACES name, plus 1"
    (1+ (loop for s in (subseq bits 0 places)
              for src = (std-tile-source s)
              when (and src (eq (car src) axis)) maximize (cdr src))))

  (defun std-tile-lut-name (axis b)
    (intern (format nil "*STD-TILE-~A~D*" axis b) :lib.surface))

  (defun std-tile-lut-entries (bits axis)
    "Compile-time u16 LUT mapping coordinate bits 0..(side-1) along AXIS to their byte-offset bits in a 64 KiB block."
    (let* ((lw (std-tile-side bits 16 axis))
           (n (ash 1 lw)))
      ;; Verify monotonicity so modes 1 (8 places) and 5 (12 places) share the exact same LUT prefix.
      (dolist (places '(8 12))
        (let ((sub-side (std-tile-side bits places axis)))
          (loop for s in (subseq bits places)
                for src = (std-tile-source s)
                when (and src (eq (car src) axis) (< (cdr src) sub-side))
                  do (error "std-tile pattern non-monotonic for axis ~A at places ~D" axis places))))
      (loop for coord below n
            collect (let ((r 0))
                      (loop for s in bits for i from 0
                            for src = (std-tile-source s)
                            when (and src (eq (car src) axis))
                              do (setq r (logior r (ash (ldb (byte 1 (cdr src)) coord) i))))
                      r)))))

(defmacro define-std-tile-tables ()
  `(progn
     ,@(loop for (b bits) in *std-tile-bits*
             for xlen = (ash 1 (std-tile-side bits 16 'x))
             for ylen = (ash 1 (std-tile-side bits 16 'y))
             for xsym = (std-tile-lut-name 'x b)
             for ysym = (std-tile-lut-name 'y b)
             for xent = (std-tile-lut-entries bits 'x)
             for yent = (std-tile-lut-entries bits 'y)
             collect `(declaim (type (simple-array u16 (,xlen)) ,xsym)
                               (type (simple-array u16 (,ylen)) ,ysym))
             collect `(defvar ,xsym (make-array ,xlen :element-type 'u16 :initial-contents ',xent))
             collect `(defvar ,ysym (make-array ,ylen :element-type 'u16 :initial-contents ',yent)))))

(define-std-tile-tables)

(defmacro define-std-tile-offset ()
  `(defun std-tile-offset (mode bytes x y width)
     "the byte offset of element (X, Y) of a surface of standard tile MODE (1, 5 or 9), WIDTH elements wide,
      of BYTES (1, 2, 4, 8 or 16) an element, from its first byte; 0 for another mode or size"
     (declare (type u32 mode bytes x y width))
     (case mode
       ,@(loop for (mode places) in '((1 8) (5 12) (9 16))
               collect
               `(,mode
                 (case bytes
                   ,@(loop for (b bits) in *std-tile-bits*
                           collect
                           (let ((lw (std-tile-side bits places 'x))
                                 (lh (std-tile-side bits places 'y))
                                 (xsym (std-tile-lut-name 'x b))
                                 (ysym (std-tile-lut-name 'y b)))
                             `(,b (let ((bx (ash x ,(- lw))) (by (ash y ,(- lh))))
                                    (declare (type u32 bx by))
                                    (wrap 32 (+ (ash (+ bx (* by (ash (+ width ,(1- (ash 1 lw))) ,(- lw)))) ,places)
                                                (logior (the u32 (aref ,xsym (logand x ,(1- (ash 1 lw)))))
                                                        (the u32 (aref ,ysym (logand y ,(1- (ash 1 lh))))))))))))
                   (otherwise 0))))
       (otherwise 0))))

(define-std-tile-offset)

(declaim (type (simple-array u8 (116)) *dxgi-element-bytes-lut*))
(defvar *dxgi-element-bytes-lut*
  (let ((v (make-array 116 :element-type 'u8 :initial-element 0)))
    (dotimes (code 116 v)
      (setf (aref v code)
            (cond ((<= 1 code 4) 16)
                  ((<= 5 code 8) 12)
                  ((<= 9 code 22) 8)
                  ((<= 23 code 47) 4)
                  ((<= 48 code 59) 2)
                  ((<= 60 code 65) 1)
                  ((<= 70 code 72) 8)
                  ((<= 73 code 78) 16)
                  ((<= 79 code 81) 8)
                  ((<= 82 code 84) 16)
                  ((<= 85 code 86) 2)
                  ((<= 87 code 93) 4)
                  ((<= 94 code 99) 16)
                  ((= code 115) 2)
                  (t 0))))))

(defun dxgi-element-bytes (code)
  "bytes an element of DXGI format CODE (per 4x4 block when block-compressed); 0 for a format the table does not hold"
  (declare (type u32 code))
  (if (< code 116) (aref *dxgi-element-bytes-lut* code) 0))

(defun dxgi-compressed-p (code)
  "true for a BC format (its element is a 4x4 block of texels)"
  (declare (type u32 code))
  (or (<= 70 code 84) (<= 94 code 99)))

(defun surface-block-bytes (mode)
  "the swizzle block of MODE in bytes (1, 5 or 9 only; 0 for another mode)"
  (declare (type u32 mode))
  (case mode (1 256) (5 4096) (9 65536) (t 0)))

(defmacro define-surface-block-dims ()
  `(defun surface-block-dims (mode bpe)
     "the block's width and height in elements, derived directly from *STD-TILE-BITS*"
     (declare (type u32 mode bpe))
     (case mode
       ,@(loop for (mode places) in '((1 8) (5 12) (9 16))
               collect
               `(,mode
                 (case bpe
                   ,@(loop for (b bits) in *std-tile-bits*
                           collect `(,b (values ,(ash 1 (std-tile-side bits places 'x))
                                                ,(ash 1 (std-tile-side bits places 'y)))))
                   (otherwise (values 0 0)))))
       (otherwise (values 0 0)))))

(define-surface-block-dims)

(defun surface-elements (w h code)
  "the surface's width and height in elements (a block-compressed element is 4x4 texels) -> (values ew eh)"
  (declare (type u32 w h code))
  (if (dxgi-compressed-p code)
      (values (max 1 (ceiling w 4)) (max 1 (ceiling h 4)))
      (values w h)))

(defun surface-size (w h code mode)
  "the surface's size in bytes and its padded width and height in elements -> (values size pw ph)"
  (declare (type u32 w h code mode))
  (let ((bpe (dxgi-element-bytes code)))
    (multiple-value-bind (ew eh) (surface-elements w h code)
      (multiple-value-bind (bw bh) (surface-block-dims mode bpe)
        (let* ((cols (ceiling ew bw)) (rows (ceiling eh bh)))
          (values (* cols rows (surface-block-bytes mode)) (* cols bw) (* rows bh)))))))

;;; ---- bulk standard-tile deswizzle (16-byte horizontal micro-run 64-bit transfers) ---------------

(defmacro define-std-tile-deswizzle-2d ()
  `(defun std-tile-deswizzle-2d (mode bpe src dst width height)
     "Bulk-deswizzle a 2D standard-tiled surface (MODE 1, 5 or 9; BPE 1, 2, 4, 8 or 16) of WIDTH x HEIGHT elements
      from guest SRC to linear row-major guest DST using 16-byte micro-run 64-bit transfers and hoisted Y LUTs."
     (declare (type u32 mode bpe width height) (type u64 src dst))
     (when (or (= width 0) (= height 0))
       (return-from std-tile-deswizzle-2d nil))
     (case mode
       ,@(loop for (mode places) in '((1 8) (5 12) (9 16))
               collect
               `(,mode
                 (case bpe
                   ,@(loop for (b bits) in *std-tile-bits*
                           for lw = (std-tile-side bits places 'x)
                           for lh = (std-tile-side bits places 'y)
                           for xmask = (1- (ash 1 lw))
                           for ymask = (1- (ash 1 lh))
                           for xsym = (std-tile-lut-name 'x b)
                           for ysym = (std-tile-lut-name 'y b)
                           for step = (floor 16 b)
                           for step-mask = (lognot (1- step))
                           collect
                           `(,b
                             (let* ((bcols (ash (+ width ,xmask) ,(- lw)))
                                    (row-bytes (* width ,b))
                                    (w16 (logand width ,step-mask)))
                               (declare (type u32 bcols row-bytes w16))
                               (dotimes (y height)
                                 (let* ((by (ash y ,(- lh)))
                                        (y-base (wrap 64 (+ src
                                                            (ash (* (the u64 by) bcols) ,places)
                                                            (the u32 (aref ,ysym (logand y ,ymask))))))
                                        (drow (wrap 64 (+ dst (* (the u64 y) row-bytes))))
                                        (x 0))
                                   (declare (type u32 by x) (type u64 y-base drow))
                                   ;; Every standard tile mode has 16-byte contiguous horizontal micro-runs (bits 0..3).
                                   (loop while (< x w16) do
                                     (let ((sa (wrap 64 (+ y-base
                                                           (ash (the u64 (ash x ,(- lw))) ,places)
                                                           (the u32 (aref ,xsym (logand x ,xmask))))))
                                           (da (wrap 64 (+ drow (* (the u64 x) ,b)))))
                                       (declare (type u64 sa da))
                                       (mem-write 64 da (mem-read 64 sa))
                                       (mem-write 64 (wrap 64 (+ da 8)) (mem-read 64 (wrap 64 (+ sa 8)))))
                                     (setq x (+ x ,step)))
                                   (loop while (< x width) do
                                     (let ((sa (wrap 64 (+ y-base
                                                           (ash (the u64 (ash x ,(- lw))) ,places)
                                                           (the u32 (aref ,xsym (logand x ,xmask))))))
                                           (da (wrap 64 (+ drow (* (the u64 x) ,b)))))
                                       (declare (type u64 sa da))
                                       ,@(ecase b
                                           (1 `((mem-write 8 da (mem-read 8 sa))))
                                           (2 `((mem-write 16 da (mem-read 16 sa))))
                                           (4 `((mem-write 32 da (mem-read 32 sa))))
                                           (8 `((mem-write 64 da (mem-read 64 sa))))
                                           (16 `((mem-write 64 da (mem-read 64 sa))
                                                 (mem-write 64 (wrap 64 (+ da 8)) (mem-read 64 (wrap 64 (+ sa 8))))))))
                                     (setq x (1+ x))))))))
                   (otherwise nil))))
       (otherwise nil))
     nil))

(define-std-tile-deswizzle-2d)

;;; ---- bulk 64B x 8-row GOB (16B x 8 sector) block-linear deswizzle and swizzle -------------------
;;;
;;; A GOB is 64 bytes wide by 8 rows tall (512 bytes), composed of four 16-byte contiguous sectors per row:
;;;   swap56 = 0: x-sector bases (0, 32, 256, 288), y-row bases (0, 16, 64, 80, 128, 144, 192, 208)
;;;   swap56 = 1: x-sector bases (0, 64, 256, 320), y-row bases (0, 16, 32, 48, 128, 144, 160, 176)
;;; Blocks stack 2^BH GOBs vertically before advancing horizontally across GOB columns.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun gob-row-y-off (y swap56)
    (if (= swap56 0)
        (logior (ash (ash y -1) 6) (ash (logand y 1) 4))
        (logior (ash (logand y 4) 5) (ash (logand y 3) 4))))

  (defun gob-sec-x-off (sec swap56)
    (let ((x (* sec 16)))
      (if (= swap56 0)
          (logior (ash (logand x 32) 3) (ash (logand x 16) 1))
          (logior (ash (logand x 32) 3) (ash (logand x 16) 2))))))

(declaim (inline gob-x-off gob-y-off gob-row-base gob-col-off gob-offset-2d))

(defun gob-x-off (x swap56)
  "byte offset bits from byte column X (bits 5:0) inside a 64B x 8-row GOB (SWAP56: 0 GM20B/T210, 1 GA10F/T239)"
  (declare (type u32 x) (type u8 swap56))
  (if (= swap56 0)
      (logior (ash (logand x 32) 3) (ash (logand x 16) 1) (logand x 15))
      (logior (ash (logand x 32) 3) (ash (logand x 16) 2) (logand x 15))))

(defun gob-y-off (y swap56)
  "byte offset bits from row Y (bits 2:0) inside a 64B x 8-row GOB (SWAP56: 0 GM20B/T210, 1 GA10F/T239)"
  (declare (type u32 y) (type u8 swap56))
  (if (= swap56 0)
      (logior (ash (ash (logand y 7) -1) 6) (ash (logand y 1) 4))
      (logior (ash (logand y 4) 5) (ash (logand y 3) 4))))

(defun gob-row-base (y wb bh swap56)
  "byte base of row Y in a block-linear surface WB bytes wide, 2^BH GOBs high: the row of blocks, the GOB row in its
   block and the row's place in the GOB. The row and column parts stay apart so a caller's inner loop takes this once
   a row. BH is not clamped here: gob-offset-2d clamps its own BH to 0..5, and a caller whose register field is wider
   keeps the range it has already validated."
  (declare (type u32 y wb bh) (type u8 swap56))
  (let* ((gy (ash y -3))
         (gobs-x (ash (+ (the u64 wb) 63) -6))
         (block-bytes (ash 512 bh))
         (in-block (ash (logand gy (- (ash 1 bh) 1)) 9)))
    (declare (type u32 gy gobs-x block-bytes) (type u64 in-block))
    (+ (* (the u64 (ash gy (- bh))) gobs-x block-bytes) in-block (gob-y-off y swap56))))

(defun gob-col-off (x bh swap56)
  "byte offset of byte column X in a block-linear surface 2^BH GOBs high: the block column and the column's place in
   the GOB row; the column part of gob-offset-2d, beside gob-row-base."
  (declare (type u32 x bh) (type u8 swap56))
  (+ (ash (the u64 (ash x -6)) (+ 9 bh)) (gob-x-off x swap56)))

(defun gob-offset-2d (x y wb bh swap56)
  "byte offset of byte column X, row Y in a 2D block-linear GOB surface WB bytes wide, 2^BH GOBs per block
   (SWAP56: 0 GM20B/T210, 1 GA10F/T239; BH clamped to 0..5); gob-row-base plus gob-col-off at that BH"
  (declare (type u32 x y wb bh) (type u8 swap56))
  (let ((bhc (min bh 5)))
    (declare (type u32 bhc))
    (wrap 64 (+ (gob-row-base y wb bhc swap56) (gob-col-off x bhc swap56)))))

(defmacro gob-copy-full-block (gob-ea lin-ea stride swap56 deswizzle-p)
  "Unrolled 512-byte transfer of one full 64B x 8-row GOB via 64-bit loads/stores (zero per-pixel offset math)."
  `(progn
     ,@(loop for ry below 8
             for yoff = (gob-row-y-off ry swap56)
             collect
             `(let ((lr ,(if (= ry 0) lin-ea `(wrap 64 (+ ,lin-ea (* ,ry ,stride))))))
                (declare (type u64 lr))
                ,@(loop for sec below 4
                        for xoff = (+ yoff (gob-sec-x-off sec swap56))
                        for loff = (* sec 16)
                        append
                        (if deswizzle-p
                            `((mem-write 64 (wrap 64 (+ lr ,loff)) (mem-read 64 (wrap 64 (+ ,gob-ea ,xoff))))
                              (mem-write 64 (wrap 64 (+ lr ,(+ loff 8))) (mem-read 64 (wrap 64 (+ ,gob-ea ,(+ xoff 8))))))
                            `((mem-write 64 (wrap 64 (+ ,gob-ea ,xoff)) (mem-read 64 (wrap 64 (+ lr ,loff))))
                              (mem-write 64 (wrap 64 (+ ,gob-ea ,(+ xoff 8))) (mem-read 64 (wrap 64 (+ lr ,(+ loff 8))))))))))))

(defun gob-copy-sector-partial (gob-sec lin-sec nbytes deswizzle-p)
  "Copy NBYTES (1..16) within one contiguous 16-byte GOB sector."
  (declare (type u64 gob-sec lin-sec) (type u32 nbytes) (type u8 deswizzle-p))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (<= (+ i 8) nbytes) do
      (if (/= deswizzle-p 0)
          (mem-write 64 (wrap 64 (+ lin-sec i)) (mem-read 64 (wrap 64 (+ gob-sec i))))
          (mem-write 64 (wrap 64 (+ gob-sec i)) (mem-read 64 (wrap 64 (+ lin-sec i)))))
      (setq i (+ i 8)))
    (loop while (< i nbytes) do
      (if (/= deswizzle-p 0)
          (mem-write 8 (wrap 64 (+ lin-sec i)) (mem-read 8 (wrap 64 (+ gob-sec i))))
          (mem-write 8 (wrap 64 (+ gob-sec i)) (mem-read 8 (wrap 64 (+ lin-sec i)))))
      (setq i (1+ i))))
  nil)

(defun gob-copy-partial (gob-ea lin-ea stride cols rows swap56 deswizzle-p)
  "Transfer a partial edge GOB (COLS 1..64 bytes, ROWS 1..8 rows) sector by sector."
  (declare (type u64 gob-ea lin-ea) (type u32 stride cols rows) (type u8 swap56 deswizzle-p))
  (let ((s1 (if (= swap56 0) 32 64))
        (s3 (if (= swap56 0) 288 320)))
    (declare (type u32 s1 s3))
    (dotimes (ry rows)
      (let ((yoff (if (= swap56 0)
                      (logior (ash (ash ry -1) 6) (ash (logand ry 1) 4))
                      (logior (ash (logand ry 4) 5) (ash (logand ry 3) 4))))
            (lr (wrap 64 (+ lin-ea (* (the u64 ry) stride)))))
        (declare (type u32 yoff) (type u64 lr))
        (dotimes (sec 4)
          (let ((x0 (* sec 16)))
            (declare (type u32 x0))
            (when (< x0 cols)
              (let ((n (min 16 (- cols x0)))
                    (xoff (case sec (0 0) (1 s1) (2 256) (otherwise s3))))
                (declare (type u32 n xoff))
                (gob-copy-sector-partial (wrap 64 (+ gob-ea yoff xoff))
                                         (wrap 64 (+ lr x0))
                                         n deswizzle-p))))))))
  nil)

(defun gob-deswizzle-2d (src dst wb h bh swap56)
  "Bulk-deswizzle a 2D block-linear GOB surface (WB bytes wide, H rows high, 2^BH GOBs/block, SWAP56 0 or 1)
   from guest SRC into packed linear row-major guest DST using unrolled 64-bit 16-byte sector transfers."
  (declare (type u64 src dst) (type u32 wb h bh) (type u8 swap56))
  (when (or (= wb 0) (= h 0))
    (return-from gob-deswizzle-2d nil))
  (let* ((gobs-x (ash (+ wb 63) -6))
         (gobs-y (ash (+ h 7) -3))
         (blk-bytes (ash 512 bh))
         (row-blk-bytes (* (the u64 gobs-x) blk-bytes))
         (bh-mask (- (ash 1 bh) 1))
         (full-gx (ash wb -6))
         (full-gy (ash h -3)))
    (declare (type u32 gobs-x gobs-y blk-bytes bh-mask full-gx full-gy)
             (type u64 row-blk-bytes))
    (dotimes (gy gobs-y)
      (let* ((by (ash gy (- bh)))
             (gl (logand gy bh-mask))
             (gob-row-ea (wrap 64 (+ src (* (the u64 by) row-blk-bytes) (ash (the u64 gl) 9))))
             (lin-row-base (wrap 64 (+ dst (* (the u64 (ash gy 3)) wb))))
             (full-row-p (< gy full-gy))
             (rows (if full-row-p 8 (- h (ash gy 3)))))
        (declare (type u32 by gl rows) (type u64 gob-row-ea lin-row-base))
        (if full-row-p
            (progn
              (if (= swap56 0)
                  (dotimes (bx full-gx)
                    (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                          (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6)))))
                      (declare (type u64 gea lea))
                      (gob-copy-full-block gea lea wb 0 t)))
                  (dotimes (bx full-gx)
                    (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                          (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6)))))
                      (declare (type u64 gea lea))
                      (gob-copy-full-block gea lea wb 1 t))))
              (when (< full-gx gobs-x)
                (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 full-gx) blk-bytes))))
                      (lea (wrap 64 (+ lin-row-base (ash (the u64 full-gx) 6)))))
                  (declare (type u64 gea lea))
                  (gob-copy-partial gea lea wb (- wb (ash full-gx 6)) 8 swap56 1))))
            (dotimes (bx gobs-x)
              (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                    (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6))))
                    (cols (min 64 (- wb (ash bx 6)))))
                (declare (type u64 gea lea) (type u32 cols))
                (gob-copy-partial gea lea wb cols rows swap56 1)))))))
  nil)

(defun gob-swizzle-2d (src dst wb h bh swap56)
  "Bulk-swizzle a packed linear row-major surface (WB bytes wide, H rows high) at guest SRC into 2D
   block-linear GOB layout (2^BH GOBs/block, SWAP56 0 or 1) at guest DST via unrolled 64-bit sector transfers."
  (declare (type u64 src dst) (type u32 wb h bh) (type u8 swap56))
  (when (or (= wb 0) (= h 0))
    (return-from gob-swizzle-2d nil))
  (let* ((gobs-x (ash (+ wb 63) -6))
         (gobs-y (ash (+ h 7) -3))
         (blk-bytes (ash 512 bh))
         (row-blk-bytes (* (the u64 gobs-x) blk-bytes))
         (bh-mask (- (ash 1 bh) 1))
         (full-gx (ash wb -6))
         (full-gy (ash h -3)))
    (declare (type u32 gobs-x gobs-y blk-bytes bh-mask full-gx full-gy)
             (type u64 row-blk-bytes))
    (dotimes (gy gobs-y)
      (let* ((by (ash gy (- bh)))
             (gl (logand gy bh-mask))
             (gob-row-ea (wrap 64 (+ dst (* (the u64 by) row-blk-bytes) (ash (the u64 gl) 9))))
             (lin-row-base (wrap 64 (+ src (* (the u64 (ash gy 3)) wb))))
             (full-row-p (< gy full-gy))
             (rows (if full-row-p 8 (- h (ash gy 3)))))
        (declare (type u32 by gl rows) (type u64 gob-row-ea lin-row-base))
        (if full-row-p
            (progn
              (if (= swap56 0)
                  (dotimes (bx full-gx)
                    (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                          (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6)))))
                      (declare (type u64 gea lea))
                      (gob-copy-full-block gea lea wb 0 nil)))
                  (dotimes (bx full-gx)
                    (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                          (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6)))))
                      (declare (type u64 gea lea))
                      (gob-copy-full-block gea lea wb 1 nil))))
              (when (< full-gx gobs-x)
                (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 full-gx) blk-bytes))))
                      (lea (wrap 64 (+ lin-row-base (ash (the u64 full-gx) 6)))))
                  (declare (type u64 gea lea))
                  (gob-copy-partial gea lea wb (- wb (ash full-gx 6)) 8 swap56 0))))
            (dotimes (bx gobs-x)
              (let ((gea (wrap 64 (+ gob-row-ea (* (the u64 bx) blk-bytes))))
                    (lea (wrap 64 (+ lin-row-base (ash (the u64 bx) 6))))
                    (cols (min 64 (- wb (ash bx 6)))))
                (declare (type u64 gea lea) (type u32 cols))
                (gob-copy-partial gea lea wb cols rows swap56 0)))))))
  nil)

;;; Linear 2D surface staging stride and buffer size with automatic DRAM channel-decorrelating
;;; padding (core:dram-rt-pad-stride from uarch.lisp). Power-of-two linear pitches like 4096B
;;; or 8192B (1024xRGBA8 / 2048xRGBA8) collapse every row onto a single DRAM channel and bank
;;; group; padding by one channel-interleave quantum restores full multi-channel bandwidth for
;;; linear staging, deswizzle output, and readback buffers.
(defun surface-staging-stride (width bpp)
  "DRAM channel-decorrelated linear row pitch in bytes for a 2D surface of WIDTH elements * BPP bytes."
  (declare (type u32 width bpp))
  (the u32 (dram-rt-pad-stride (the u32 (* width bpp)))))

(defun surface-staging-size (width height bpp)
  "Total byte size of a 2D linear staging buffer using DRAM channel-decorrelated row pitch."
  (declare (type u32 width height bpp))
  (the u64 (* (the u64 (surface-staging-stride width bpp)) (the u64 height))))
