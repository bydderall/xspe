;;;; font.lisp - the fonts of GDI: the TrueType files of a directory, chosen by a LOGFONTW, measured and drawn
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The files are those of --fonts-dir, by default Wine's (/usr/share/wine/fonts); the program sees them as
;;;; C:\windows\Fonts. They are read once, at the program's start (FONT-ENSURE), into pages of the process, and a face is
;;;; what src/lib/truetype.lisp makes of one. What GDI says of a face is from its own tables: the names from name, the
;;;; weight, the character sets and the metrics from OS/2, hhea, head and post ([TRUETYPE], docs/refs.md).
;;;;
;;;; A DC's font is the LOGFONTW of its font object. FONT-SELECT finds the face: by the family's or the face's own name,
;;;; else by the name that HKLM\Software\Microsoft\Windows NT\CurrentVersion\FontSubstitutes gives for it, else the face
;;;; that stands for "MS Shell Dlg"; of a family the one whose slant and weight are nearest. Its size is the em for a
;;;; negative lfHeight, the cell's for a positive one.
;;;;
;;;; The structures and the arithmetic are Wine's ([WINE1118] dlls/win32u/font.c, dlls/win32u/freetype.c;
;;;; include/wingdi.h). Differences: nothing is hinted, so a glyph's box may differ by a pixel; no face is made bold,
;;;; slanted, narrow or turned (said once); bitmap fonts (.fon) and OpenType faces with CFF outlines are not read.

(in-package :os.win32)

(declaim (type u32 *opt-fonts-dir* *font-n* *font-ready* *font-face* *font-px* *font-open* *font-cache*)
         (type u64 *font-names* *font-work*)
         (type (simple-array u32 (128)) *font-ea* *font-size* *font-said*))
(defparameter *opt-fonts-dir* #xFFFFFFFF)            ; --fonts-dir: the argument's index, #xFFFFFFFF none
(defconstant +font-max+ 128)
(defconstant +font-bytes-max+ #x8000000 "the bytes of all files")
(defconstant +font-name-bytes+ 128 "a name: 63 UTF-16 units and a NUL")
(defconstant +font-names+ 5 "a face's names: the family, the style, the face's own, the unique one; the file's")
(defconstant +font-work-bytes+ #x400000 "the room of a glyph's picture")
(defconstant +gdi-error+ #xFFFFFFFF)
(defconstant +font-file-time+ 132223104000000000 "the FILETIME of every font file, 2020-01-01: 0 is no file to DirectWrite")

(defparameter *font-n* 0)
(defparameter *font-ready* 0)
(defparameter *font-ea* (make-array 128 :element-type 'u32 :initial-element 0))      ; a face's file
(defparameter *font-size* (make-array 128 :element-type 'u32 :initial-element 0))
(defparameter *font-said* (make-array 128 :element-type 'u32 :initial-element 0))    ; the gaps said, by number
(defparameter *font-names* 0)
(defparameter *font-work* 0)
(defparameter *font-ttf* (make-ttf))                 ; the face read last
(defparameter *font-open* #xFFFFFFFF)                ; its number
(defparameter *font-face* 0)                         ; FONT-SELECT's results: the face, the pixels to the em
(defparameter *font-px* 0)
(defparameter *font-cache* 0)                        ; the realized fonts counted (font_realization_info.cache_num)

(defmacro font-gap (k &rest items)
  `(when (= (aref *font-said* ,k) 0)
     (setf (aref *font-said* ,k) 1)
     (say 0 "win32: fonts: " ,@items)))

(defun gdi-lf-get-u8 (slot off)
  (declare (type u32 slot off))
  (aref *go-font* (+ (* slot +gdi-lf-size+) off)))

(defun gdi-lf-get-u16 (slot off)
  (declare (type u32 slot off))
  (logior (gdi-lf-get-u8 slot off) (ash (gdi-lf-get-u8 slot (+ off 1)) 8)))

(defun font-name (face k)
  "the guest address of the name K of FACE"
  (declare (type u32 face k))
  (+ *font-names* (* +font-name-bytes+ (+ (* face +font-names+) k))))

(defun font-units (ea)
  "the UTF-16 units of the name at EA before its NUL"
  (declare (type u64 ea))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (< n 63) (/= (mem-read 16 (+ ea (* 2 n)) :le) 0)) do (incf n))
    n))

(defun font-use (face)
  "FACE is the one *FONT-TTF* has -> 1, 0 when its file is not read"
  (declare (type u32 face))
  (if (= face *font-open*)
      1
      (progn (ttf-named *font-ttf* 0 0)
             (setq *font-open* (if (= (ttf-open *font-ttf* (aref *font-ea* face) (aref *font-size* face)) 0) face #xFFFFFFFF))
             (if (= *font-open* face) 1 0))))

(defmacro font-table (tag)
  "where the table named by the four characters TAG begins in the open face, 0 for none"
  `(ttf-table *font-ttf* (if (= (ttf-u32 *font-ttf* 0) #x74746366) (ttf-u32 *font-ttf* 12) 0)
              ,(loop with v = 0 for c across tag do (setq v (logior (ash v 8) (char-code c))) finally (return v))))

;;; ---- the files ----------------------------------------------------------------------------------------

(defun font-name-read (id dst)
  "the name ID of the open face as UTF-16 at DST (63 units at most and a NUL): Windows' in English (409h), else Windows'
   in any language -> its units"
  (declare (type u32 id) (type u64 dst))
  (let* ((f *font-ttf*) (name (font-table "name")) (strings (+ name (ttf-u16 f (+ name 4)))) (best 0))
    (declare (type u32 name strings best))
    (when (/= name 0)
      (dotimes (i (ttf-u16 f (+ name 2)))
        (let ((r (+ name 6 (* 12 i))))
          (declare (type u32 r))
          (when (and (= (ttf-u16 f r) 3) (<= (ttf-u16 f (+ r 2)) 1) (= (ttf-u16 f (+ r 6)) id)
                     (or (= best 0) (= (ttf-u16 f (+ r 4)) #x409)))
            (setq best r)))))
    (let ((n (if (= best 0) 0 (min 63 (floor (ttf-u16 f (+ best 8)) 2)))))
      (declare (type u32 n))
      (dotimes (i n) (mem-write 16 (+ dst (* 2 i)) (ttf-u16 f (+ strings (ttf-u16 f (+ best 10)) (* 2 i))) :le))
      (mem-write 16 (+ dst (* 2 n)) 0 :le)
      n)))

(defun font-add (path dir len)
  "the file at PATH, its directory's name DIR bytes and LEN in all, is a face when it is a TrueType font"
  (declare (type u32 path dir len))
  (let ((h (host-file-open path len)))
    (declare (type s32 h))
    (when (>= h 0)
      (let* ((size (host-file-size h)) (ea (if (< 0 size +font-bytes-max+) (vm-alloc (wrap 32 size)) 0)) (i *font-n*))
        (declare (type s64 size) (type u64 ea) (type u32 i))
        (when (and (> ea 0) (< ea #xF0000000) (= (host-file-read h 0 (wrap 32 ea) (wrap 32 size)) size))
          (ttf-named *font-ttf* path len)
          (setq *font-open* #xFFFFFFFF)
          (when (= (ttf-open *font-ttf* (wrap 32 ea) (wrap 32 size)) 0)
            (setf (aref *font-ea* i) (wrap 32 ea) (aref *font-size* i) (wrap 32 size))
            (setq *font-open* i)
            (if (or (= (font-table "OS/2") 0) (= (font-name-read 1 (font-name i 0)) 0))
                (font-gap 0 "a file with no OS/2 table or no Windows name is left out")
                (let ((n (min 63 (- len dir 1))) (to (font-name i 4)))
                  (declare (type u32 n) (type u64 to))
                  (font-name-read 2 (font-name i 1))
                  (font-name-read 4 (font-name i 2))
                  (font-name-read 3 (font-name i 3))
                  (dotimes (k n) (mem-write 16 (+ to (* 2 k)) (mem-read 8 (+ path dir 1 k)) :le))
                  (mem-write 16 (+ to (* 2 n)) 0 :le)
                  (setq *font-n* (+ i 1))))))
        (host-file-close h))))
  nil)

(defmacro font-wide (ea text)
  "TEXT as UTF-16 at EA -> its units"
  (let ((a (gensym "A")))
    `(let ((,a ,ea))
       (declare (type u64 ,a))
       ,@(loop for c across text for k from 0 collect `(mem-write 16 (+ ,a ,(* 2 k)) ,(char-code c) :le))
       ,(length text))))

(defmacro font-key (ea name create)
  "the key NAME of HKLM\\Software\\Microsoft\\Windows NT\\CurrentVersion, its path built at EA"
  `(let ((n (font-wide ,ea ,(concatenate 'string "Machine\\Software\\Microsoft\\Windows NT\\CurrentVersion\\" name))))
     (reg-ensure)
     (if ,create (reg-create-walk -1 0 ,ea n) (reg-walk -1 0 ,ea n))))

(defun font-register ()
  "each face is a value of the registry's key Fonts, \"Tahoma (TrueType)\" its file: where DirectWrite looks"
  (let* ((at *font-work*) (key (font-key at "Fonts" t)))
    (declare (type u64 at) (type s32 key))
    (when (>= key 0)
      (dotimes (i *font-n*)
        (let ((n (font-units (font-name i 2))) (file (font-name i 4)))
          (declare (type u32 n) (type u64 file))
          (guest-move at (font-name i 2) (* 2 n))
          (setq n (+ n (font-wide (+ at (* 2 n)) " (TrueType)")))
          (reg-value-set key at n 1 file (* 2 (+ 1 (font-units file))))))))
  nil)

(defun font-dir (dst)
  "the fonts' directory at DST -> its length"
  (declare (type u32 dst))
  (let ((n (if (= *opt-fonts-dir* #xFFFFFFFF) -1 (host-arg *opt-fonts-dir* dst 1024))))
    (declare (type s32 n))
    (if (> n 0) (wrap 32 n) (put-literal dst "/usr/share/wine/fonts"))))

(defun font-ensure ()
  "the files of the directory read, once"
  (when (= *font-ready* 0)
    (setq *font-ready* 1 *font-n* 0
          *font-names* (vm-alloc (* +font-max+ +font-names+ +font-name-bytes+))
          *font-work* (vm-alloc +font-work-bytes+))
    (let* ((path (+ +buf-base+ #xC0000)) (dir (font-dir path)) (i 0) (r 0))
      (declare (type u32 path dir i) (type s32 r))
      (if (or (= *font-names* 0) (= *font-work* 0) (>= (+ *font-work* +font-work-bytes+) #x100000000))
          (font-gap 1 "no room for them")
          (progn
            (loop while (and (>= r 0) (< *font-n* +font-max+))
                  do (setq r (host-file-dirent path dir i (+ path dir 1) 255))
                     (incf i)
                     (when (and (> r 4) (< r #x10000))
                       (let ((e (+ path dir 1 (wrap 32 r) -4)))
                         (declare (type u32 e))
                         (when (= (logior (mem-read 32 e :be) #x202020) #x2E747466) ; .ttf
                           (mem-write 8 (+ path dir) 47)
                           (font-add path dir (+ dir 1 (wrap 32 r)))))))
            (if (= *font-n* 0)
                (say 1 "win32: no TrueType font in " (text path dir) " (--fonts-dir)")
                (progn (say 1 "win32: " (udec *font-n*) " TrueType fonts in " (text path dir))
                       (font-register)))))))
  nil)

(defun font-reset ()
  (setq *font-ready* 0 *font-n* 0 *font-open* #xFFFFFFFF *font-cache* 0)
  (dotimes (i 128) (setf (aref *font-said* i) 0))
  nil)

;;; ---- a face's facts -----------------------------------------------------------------------------------

(defmacro font-os2 (off &optional signed)
  (if signed `(ttf-s16 *font-ttf* (+ (font-table "OS/2") ,off)) `(ttf-u16 *font-ttf* (+ (font-table "OS/2") ,off))))

(defun font-csb ()
  "the open face's code pages (fsCsb[0]): OS/2's, or those of a font without them: the symbols', else Latin 1"
  (let ((v (if (>= (font-os2 0) 1) (ttf-u32 *font-ttf* (+ (font-table "OS/2") 78)) 0)))
    (declare (type u32 v))
    (cond
      ((/= v 0) v)
      ((<= #xF000 (font-os2 64) #xF0FF) #x80000000)
      (t 1))))

(defun font-italic () (logand (font-os2 62) 1))

;; the character set of each bit of fsCsb[0] ([WINE1118] dlls/win32u/font.c, charset_info)
(defmacro font-charset-of (bit)
  `(case ,bit ,@(loop for (b c) in '((0 0) (1 238) (2 204) (3 161) (4 162) (5 177) (6 178) (7 186) (8 163) (16 222) (17 128)
                                     (18 134) (19 129) (20 136) (21 130) (31 2))
                      collect `(,b ,c))
     (t #xFFFFFFFF)))

(defun font-charset-mask (charset)
  "the bit of fsCsb[0] that is CHARSET, 0 for DEFAULT_CHARSET and what is none"
  (declare (type u32 charset))
  (dotimes (bit 32 0) (when (= (font-charset-of bit) charset) (return (ash 1 bit)))))

;;; ---- a LOGFONTW's face --------------------------------------------------------------------------------

(defun font-same-name (a b)
  "the names at A and B are the same, case aside"
  (declare (type u64 a b))
  (let ((i 0))
    (declare (type u32 i))
    (loop (let ((x (mem-read 16 (+ a (* 2 i)) :le)) (y (mem-read 16 (+ b (* 2 i)) :le)))
            (cond ((/= (wchar-lower x) (wchar-lower y)) (return nil))
                  ((or (= x 0) (>= i 63)) (return t)))
            (incf i)))))

(defun font-find (name weight italic mask)
  "the face named NAME, or of the family NAME whose slant and weight are nearest; MASK: of this code page, 0 any
   -> its number, +FONT-MAX+ for none"
  (declare (type u64 name) (type u32 weight italic mask))
  (let ((best +font-max+) (cost #xFFFFFFFF))
    (declare (type u32 best cost))
    (dotimes (i *font-n*)
      (when (and (or (font-same-name name (font-name i 0)) (font-same-name name (font-name i 2))) (= (font-use i) 1)
                 (or (= mask 0) (/= (logand mask (font-csb)) 0)))
        (let ((c (+ (abs (- (font-os2 4) (sext 32 weight))) (if (= (font-italic) italic) 0 10000))))
          (declare (type u32 c))
          (when (< c cost) (setq best i cost c)))))
    best))

(defun font-substitute (name dst)
  "the family that the registry's FontSubstitutes gives for NAME at DST -> 1, 0 when it gives none"
  (declare (type u64 name dst))
  (let* ((key (font-key dst "FontSubstitutes" nil)) (v (if (< key 0) -1 (reg-value-find key name (font-units name)))) (n 0))
    (declare (type s32 key v) (type u32 n))
    (if (< v 0)
        0
        (progn
          (loop while (and (< n 63) (< (+ (* 2 n) 1) (aref *rv-data-len* v)))
                do (let* ((at (+ (aref *rv-data-off* v) (* 2 n)))
                          (c (logior (aref *reg-pool* at) (ash (aref *reg-pool* (+ at 1)) 8))))
                     (when (or (= c 0) (= c 44)) (return)) ; "Arial,186": the character set is not read
                     (mem-write 16 (+ dst (* 2 n)) c :le)
                     (incf n)))
          (mem-write 16 (+ dst (* 2 n)) 0 :le)
          1))))

(defun font-em (height)
  "the pixels to the open face's em for lfHeight HEIGHT: below 0 the em's own, above it the cell's, 0 the default's 16
   ([WINE1118] dlls/win32u/freetype.c, calc_ppem_for_height)"
  (declare (type s32 height))
  (let ((cell (+ (font-os2 74) (font-os2 76))) (h (if (= height 0) 16 height)))
    (declare (type u32 cell) (type s32 h))
    (max 1 (min 2048 (if (or (< h 0) (= cell 0))
                         (abs h)
                         (floor (+ (* 2 (ttf-upem *font-ttf*) h) cell) (* 2 cell)))))))

(defun font-select (hdc)
  "the face of HDC's font is open: *FONT-FACE*, *FONT-PX* -> the font's slot, +GDI-OBJ-MAX+ when there is none"
  (declare (type u64 hdc))
  (font-ensure)
  (let* ((s (gdi-dc-ptr hdc)) (fs (if (= s +gdi-obj-max+) s (gdi-slot-of (aref *go-hfont* s)))) (name (+ *font-work* 1024)))
    (declare (type u32 s fs) (type u64 name))
    (when (or (= *font-n* 0) (= fs +gdi-obj-max+)) (return-from font-select +gdi-obj-max+))
    (dotimes (i 32)
      (mem-write 16 (+ name (* 2 i)) (if (= i 31) 0 (wrap 16 (gdi-lf-get-u16 fs (+ 28 (* 2 i))))) :le))
    (let* ((weight (let ((w (gdi-lf-get-s32 fs 16))) (if (<= w 0) 400 (wrap 32 w))))
           (italic (if (= (gdi-lf-get-u8 fs 20) 0) 0 1)) (mask (font-charset-mask (gdi-lf-get-u8 fs 23)))
           (at (if (= (mem-read 16 name :le) 64) (+ name 2) name)) (face (font-find at weight italic mask)))
      (declare (type u32 weight italic mask face) (type u64 at))
      (when (and (= face +font-max+) (= (font-substitute at *font-work*) 1))
        (setq face (font-find *font-work* weight italic mask)))
      (when (and (= face +font-max+) (= mask #x80000000)) ; the symbols asked for: the first face that has them
        (dotimes (i *font-n*)
          (when (and (= face +font-max+) (= (font-use i) 1) (/= (logand mask (font-csb)) 0)) (setq face i))))
      (when (= face +font-max+)
        (mem-write 16 (+ *font-work* (* 2 (font-wide *font-work* "MS Shell Dlg"))) 0 :le)
        (when (= (font-substitute *font-work* (+ *font-work* 512)) 1)
          (setq face (font-find (+ *font-work* 512) weight italic 0))))
      (when (= face +font-max+) (setq face 0))
      (when (= (font-use face) 0) (return-from font-select +gdi-obj-max+))
      (when (and (= italic 1) (= (font-italic) 0)) (font-gap 2 "no face is slanted for lfItalic"))
      (when (and (>= weight 600) (< (font-os2 4) 600)) (font-gap 3 "no face is made bold for lfWeight"))
      (when (/= (gdi-lf-get-s32 fs 4) 0) (font-gap 4 "lfWidth: a face keeps its own widths"))
      (when (/= (gdi-lf-get-s32 fs 8) 0) (font-gap 5 "lfEscapement: text is not turned"))
      (setq *font-face* face *font-px* (font-em (gdi-lf-get-s32 fs 0)))
      fs)))

;;; ---- the metrics --------------------------------------------------------------------------------------

(defun font-scale (units px) (declare (type s32 units) (type u32 px)) (ttf-pixels *font-ttf* units px))

(defun font-charset (fs)
  "the character set of the font in slot FS on the open face: the one asked for, where the face has it"
  (declare (type u32 fs))
  (let ((mask (font-csb)) (want (if (= fs +gdi-obj-max+) 1 (gdi-lf-get-u8 fs 23))))
    (declare (type u32 mask want))
    (cond ((/= (logand mask (font-charset-mask want)) 0) want)
          ((/= (logand mask 1) 0) 0)
          (t (dotimes (bit 32 0) (when (logbitp bit mask) (return (logand 255 (font-charset-of bit)))))))))

(defun font-pitch ()
  "tmPitchAndFamily ([WINE1118] dlls/win32u/freetype.c, freetype_set_outline_text_metrics)"
  (let* ((f *font-ttf*) (os2 (font-table "OS/2")) (post (font-table "post"))
         (kind (ttf-u8 f (+ os2 32))) (serif (ttf-u8 f (+ os2 33))) (proportion (ttf-u8 f (+ os2 35)))
         (fixed (or (= proportion 9) (and (/= post 0) (/= (ttf-u32 f (+ post 12)) 0)))))
    (declare (type u32 os2 post kind serif proportion))
    ;; TMPF_TRUETYPE | TMPF_VECTOR, and TMPF_FIXED_PITCH, which says that the pitch is not fixed
    (logior 6 (if fixed 0 1)
            (cond ((= kind 3) #x40) ((= kind 4) #x50) (fixed #x30)
                  ((<= 2 serif 10) #x10) ((<= 11 serif 15) #x20) (t 0)))))

(defun font-text-metrics (dst fs px)
  "the TEXTMETRICW (60 bytes) of the open face at PX pixels to the em, for the font in slot FS or +GDI-OBJ-MAX+"
  (declare (type u64 dst) (type u32 fs px))
  (let* ((f *font-ttf*) (head (font-table "head")) (wa (font-os2 74)) (wd (font-os2 76))
         (up (if (= (+ wa wd) 0) (ttf-ascent f) wa)) (down (if (= (+ wa wd) 0) (- (ttf-descent f)) wd))
         (ascent (font-scale up px)) (descent (font-scale down px)) (first (font-os2 64)) (last (font-os2 66))
         (symbol (/= (logand (font-csb) #x80000000) 0))
         (break (cond (symbol 32) ((<= first 1) (+ first 2)) ((> first 255) 32) (t first))))
    (declare (type u32 head wa wd first last break) (type s32 up down ascent descent))
    (macrolet ((longs (&rest vs) `(progn ,@(loop for v in vs for k from 0 collect `(mem-write 32 (+ dst ,(* 4 k)) (wrap 32 ,v) :le))))
               (wides (&rest vs) `(progn ,@(loop for v in vs for k from 0 collect `(mem-write 16 (+ dst ,(+ 44 (* 2 k))) (wrap 16 ,v) :le))))
               (bytes (&rest vs) `(progn ,@(loop for v in vs for k from 0 collect `(mem-write 8 (+ dst ,(+ 52 k)) (logand 255 ,v))))))
      (longs (+ ascent descent) ascent descent
             (font-scale (- (+ up down) (sext 32 (ttf-upem f))) px)
             (max 0 (font-scale (- (ttf-gap f) (- (+ up down) (- (ttf-ascent f) (ttf-descent f)))) px))
             (max 1 (font-scale (font-os2 2 t) px))
             (font-scale (- (ttf-s16 f (+ head 40)) (ttf-s16 f (+ head 36))) px)
             (font-os2 4) 0 96 96)
      (wides (if symbol 0 first) (if symbol #xF0FF last) (if symbol 31 (- break 1)) break)
      (bytes (if (= (font-italic) 1) 255 0)
             (if (or (= fs +gdi-obj-max+) (= (gdi-lf-get-u8 fs 21) 0)) 0 255)
             (if (or (= fs +gdi-obj-max+) (= (gdi-lf-get-u8 fs 22) 0)) 0 255)
             (font-pitch) (font-charset fs) 0 0 0)))
  nil)

(defun font-get-text-metrics (hdc dst)
  "NtGdiGetTextMetricsW with a face -> 1, 0 when there is none"
  (declare (type u64 hdc dst))
  (let ((fs (font-select hdc)))
    (declare (type u32 fs))
    (if (or (= fs +gdi-obj-max+) (= dst 0)) 0 (progn (font-text-metrics dst fs *font-px*) 1))))

(defun font-outline-metrics (hdc size dst)
  "NtGdiGetOutlineTextMetricsInternalW: the OUTLINETEXTMETRICW with its four names after it -> its bytes, 0 for an error"
  (declare (type u64 hdc dst) (type u32 size))
  (let* ((fs (font-select hdc)) (px *font-px*) (w (nt-fact-word-bytes)) (fixed (+ 200 (* 4 w))) (need fixed))
    (declare (type u32 fs px w fixed need))
    (when (= fs +gdi-obj-max+) (return-from font-outline-metrics 0))
    (dotimes (k 4) (setq need (+ need (* 2 (+ 1 (font-units (font-name *font-face* k)))))))
    (cond ((= dst 0) need)
          ((< size need) 0)
          (t
           (let* ((f *font-ttf*) (os2 (font-table "OS/2")) (head (font-table "head")) (hhea (font-table "hhea"))
                  (post (font-table "post")) (at fixed))
             (declare (type u32 os2 head hhea post at))
             (guest-zero dst need)
             (mem-write 32 dst need :le)
             (font-text-metrics (+ dst 4) fs px)
             (dotimes (i 10) (mem-write 8 (+ dst 65 i) (ttf-u8 f (+ os2 32 i))))
             (macrolet ((put (&rest vs) `(progn ,@(loop for v in vs for k from 0
                                                        collect `(mem-write 32 (+ dst ,(+ 76 (* 4 k))) (wrap 32 ,v) :le))))
                        (os (off) `(font-scale (ttf-s16 f (+ os2 ,off)) px))
                        (hd (off) `(font-scale (ttf-s16 f (+ head ,off)) px)))
               (put (font-os2 62) (font-os2 8) (ttf-s16 f (+ hhea 18)) (ttf-s16 f (+ hhea 20))
                    (if (= post 0) 0 (floor (* 10 (sext 32 (ttf-u32 f (+ post 4)))) 65536))
                    (ttf-upem f) (os 68) (os 70) (os 72)
                    (if (>= (font-os2 0) 2) (os 88) 0) (if (>= (font-os2 0) 2) (os 86) 0)
                    (hd 36) (hd 42) (hd 40) (hd 38)
                    (sext 32 (mem-read 32 (+ dst 8) :le)) (- (sext 32 (mem-read 32 (+ dst 12) :le))) (font-scale (ttf-gap f) px) 0
                    (os 10) (os 12) (os 14) (os 16) (os 18) (os 20) (os 22) (os 24) (os 26) (os 28)
                    (if (= post 0) 0 (font-scale (ttf-s16 f (+ post 10)) px))
                    (if (= post 0) 0 (font-scale (ttf-s16 f (+ post 8)) px))))
             ;; otmpFamilyName, otmpFaceName, otmpStyleName, otmpFullName: where each is from the structure's start
             (macrolet ((name (field k)
                          `(let ((n (* 2 (+ 1 (font-units (font-name *font-face* ,k))))))
                             (declare (type u32 n))
                             (guest-move (+ dst at) (font-name *font-face* ,k) n)
                             (nt-set-ptr (+ dst 200 (* ,field w)) at)
                             (setq at (+ at n)))))
               (name 0 0) (name 1 2) (name 2 1) (name 3 3)))
           need))))

;;; ---- the glyphs' widths ------------------------------------------------------------------------------

(defun font-glyph (code)
  "the open face's glyph of the UTF-16 unit CODE; a symbol font's characters are at F000h too"
  (declare (type u32 code))
  (let ((g (ttf-glyph *font-ttf* code)))
    (declare (type u32 g))
    (if (and (= g 0) (< code 256)) (ttf-glyph *font-ttf* (+ code #xF000)) g)))

(defun font-box (glyph)
  "GLYPH's box at *FONT-PX* in *TTF-LEFT*, *TTF-TOP*, *TTF-W*, *TTF-H*; one pixel for an empty glyph, as Windows says"
  (declare (type u32 glyph))
  (ttf-measure *font-ttf* glyph *font-px*)
  (when (or (= *ttf-w* 0) (= *ttf-h* 0)) (setq *ttf-left* 0 *ttf-top* 0 *ttf-w* 1 *ttf-h* 1))
  nil)

(defmacro font-do-glyphs ((g i) (first count chars indices) &body body)
  "BODY for each glyph G: of the COUNT units at CHARS, or from FIRST on where CHARS is 0; INDICES: they are glyphs"
  `(dotimes (,i ,count)
     (let* ((c (if (= ,chars 0) (+ ,first ,i) (mem-read 16 (+ ,chars (* 2 ,i)) :le))) (,g (if ,indices c (font-glyph (wrap 16 c)))))
       (declare (type u32 c ,g))
       ,@body)))

(defmacro font-put-width (at v integer)
  `(mem-write 32 ,at (if ,integer (wrap 32 ,v) (f32-bits (float ,v 1.0))) :le))

(defun font-abc-widths (hdc first last chars flags dst)
  "NtGdiGetCharABCWidthsW: FLAGS 1 for integers (else floats), 2 for glyphs; with CHARS, LAST is their count"
  (declare (type u64 hdc chars dst) (type u32 first last flags))
  (let ((count (if (or (/= chars 0) (logbitp 1 flags)) last (wrap 32 (+ 1 (- last first))))))
    (declare (type u32 count))
    (if (or (= dst 0) (= (font-select hdc) +gdi-obj-max+) (> count 65536))
        0
        (progn
          (font-do-glyphs (g i) (first count chars (logbitp 1 flags))
            (font-box g)
            (let* ((a *ttf-left*) (b (sext 32 *ttf-w*)) (c (- (ttf-advance *font-ttf* g *font-px*) a b)) (at (+ dst (* 12 i))))
              (declare (type s32 a b c) (type u64 at))
              (font-put-width at a (logbitp 0 flags))
              (font-put-width (+ at 4) b (logbitp 0 flags))
              (font-put-width (+ at 8) c (logbitp 0 flags))))
          1))))

(defun font-char-widths (hdc first last chars flags dst)
  "NtGdiGetCharWidthW: FLAGS 2 for integers (else floats), 8 for glyphs"
  (declare (type u64 hdc chars dst) (type u32 first last flags))
  (let ((count (if (or (/= chars 0) (logbitp 3 flags)) last (wrap 32 (+ 1 (- last first))))))
    (declare (type u32 count))
    (if (or (= dst 0) (= (font-select hdc) +gdi-obj-max+) (> count 65536))
        0
        (progn
          (font-do-glyphs (g i) (first count chars (logbitp 3 flags))
            (font-put-width (+ dst (* 4 i)) (ttf-advance *font-ttf* g *font-px*) (or (logbitp 1 flags) (logbitp 3 flags))))
          1))))

(defun font-text-extent (hdc str count max-extent fit dxs size flags)
  "NtGdiGetTextExtentExW: the text's width, its place after each unit at DXS, how many fit in MAX-EXTENT at FIT; FLAGS 1:
   the units are glyphs"
  (declare (type u64 hdc str fit dxs size) (type s32 count max-extent) (type u32 flags))
  (let ((fs (font-select hdc)) (x 0) (fits 0) (n (wrap 32 (max count 0))))
    (declare (type u32 fs fits n) (type s32 x))
    (if (or (= fs +gdi-obj-max+) (< count 0))
        0
        (progn
          (font-do-glyphs (g i) (0 n str (logbitp 0 flags))
            (setq x (+ x (ttf-advance *font-ttf* g *font-px*)))
            (when (or (= fit 0) (<= x max-extent)) (setq fits (+ i 1)))
            (when (/= dxs 0) (mem-write 32 (+ dxs (* 4 i)) (wrap 32 x) :le)))
          (when (/= fit 0) (mem-write 32 fit fits :le))
          (when (/= size 0)
            (mem-write 32 size (wrap 32 x) :le)
            (mem-write 32 (+ size 4)
                       (wrap 32 (+ (font-scale (font-os2 74) *font-px*) (font-scale (font-os2 76) *font-px*))) :le))
          1))))

(defun font-glyph-indices (hdc str count dst flags)
  "NtGdiGetGlyphIndicesW: FLAGS 1 marks a missing glyph FFFFh, else it is the default character's -> the count, -1 an error"
  (declare (type u64 hdc str dst) (type s32 count) (type u32 flags))
  (let ((n (wrap 32 (max count 0))))
    (declare (type u32 n))
    (cond ((= (font-select hdc) +gdi-obj-max+) +gdi-error+)
          ((and (= dst 0) (= n 0)) (ttf-glyphs *font-ttf*))
          (t (dotimes (i n n)
               (let ((g (font-glyph (mem-read 16 (+ str (* 2 i)) :le))))
                 (declare (type u32 g))
                 (mem-write 16 (+ dst (* 2 i)) (if (and (= g 0) (logbitp 0 flags)) #xFFFF g) :le)))))))

(defun font-width-info (hdc dst)
  "NtGdiGetCharWidthInfo: the least bearings of the face"
  (declare (type u64 hdc dst))
  (if (or (= (font-select hdc) +gdi-obj-max+) (= dst 0))
      0
      (let ((hhea (font-table "hhea")))
        (declare (type u32 hhea))
        (mem-write 32 dst (wrap 32 (font-scale (ttf-s16 *font-ttf* (+ hhea 12)) *font-px*)) :le)
        (mem-write 32 (+ dst 4) (wrap 32 (font-scale (ttf-s16 *font-ttf* (+ hhea 14)) *font-px*)) :le)
        (mem-write 32 (+ dst 8) 0 :le)
        1)))

;;; ---- the glyphs' pictures ----------------------------------------------------------------------------

(defun font-picture (glyph)
  "GLYPH drawn at *FONT-PX* in the work area, one byte a pixel -> 1, 0 when it is refused or empty"
  (declare (type u32 glyph))
  (if (and (= (ttf-draw *font-ttf* glyph *font-px* (wrap 32 *font-work*) +font-work-bytes+) 0) (> *ttf-w* 0) (> *ttf-h* 0)) 1 0))

(defun font-glyph-outline (hdc ch format metrics size dst mat)
  "NtGdiGetGlyphOutline: the GLYPHMETRICS, and the picture in one bit a pixel (format 1) or in 5, 17 or 65 greys (4 to 6)
   -> its bytes, GDI_ERROR"
  (declare (type u64 hdc metrics dst mat) (type u32 ch format size))
  (when (= (font-select hdc) +gdi-obj-max+) (return-from font-glyph-outline +gdi-error+))
  ;; the identity MAT2: FIXED is a fraction (16 bits), then the value
  (when (and (/= mat 0) (or (/= (mem-read 32 mat :le) #x10000) (/= (mem-read 32 (+ mat 4) :le) 0)
                            (/= (mem-read 32 (+ mat 8) :le) 0) (/= (mem-read 32 (+ mat 12) :le) #x10000)))
    (font-gap 6 "GetGlyphOutline with a matrix is not made")
    (return-from font-glyph-outline +gdi-error+))
  (let* ((g (if (logbitp 7 format) ch (font-glyph (wrap 16 ch)))) (kind (logand format #x7F)))
    (declare (type u32 g kind))
    (font-box g)
    (when (/= metrics 0)
      (mem-write 32 metrics *ttf-w* :le)
      (mem-write 32 (+ metrics 4) *ttf-h* :le)
      (mem-write 32 (+ metrics 8) (wrap 32 *ttf-left*) :le)
      (mem-write 32 (+ metrics 12) (wrap 32 (- *ttf-top*)) :le)
      (mem-write 16 (+ metrics 16) (wrap 16 (ttf-advance *font-ttf* g *font-px*)) :le)
      (mem-write 16 (+ metrics 18) 0 :le))
    (let* ((w *ttf-w*) (h *ttf-h*) (levels (case kind (4 4) (5 16) (6 64) (t 0)))
           (row (if (= kind 1) (* 4 (floor (+ w 31) 32)) (* 4 (floor (+ w 3) 4)))) (need (* row h)))
      (declare (type u32 w h levels row need))
      (cond ((= kind 0) 1)
            ((and (/= kind 1) (= levels 0))
             (font-gap 7 "GetGlyphOutline's outlines (GGO_NATIVE, GGO_BEZIER) are not made")
             +gdi-error+)
            ((or (= dst 0) (= size 0)) need)
            ((< size need) +gdi-error+)
            (t (guest-zero dst need)
               (when (= (font-picture g) 1)
                 (dotimes (y h)
                   (dotimes (x w)
                     (let ((v (mem-read 8 (+ *font-work* (* y w) x))) (at (+ dst (* y row))))
                       (declare (type u32 v) (type u64 at))
                       (if (= kind 1)
                           (when (>= v 128)
                             (let ((b (+ at (ash x -3))))
                               (mem-write 8 b (logior (mem-read 8 b) (ash #x80 (- (logand x 7)))))))
                           (mem-write 8 (+ at x) (floor (+ (* v levels) 127) 255)))))))
               need)))))

(defun font-blend (under color v)
  "COLOR over UNDER where V of 255 is covered, each a COLORREF"
  (declare (type u32 under color v))
  (macrolet ((channel (shift)
               `(ash (floor (+ (* (ldb (byte 8 ,shift) under) (- 255 v)) (* (ldb (byte 8 ,shift) color) v) 127) 255) ,shift)))
    (logior (channel 0) (channel 8) (channel 16))))

(defun font-draw-glyph (s bs glyph x y color l tp r b)
  "GLYPH in COLOR on the bitmap in slot BS of the DC in slot S, its pen at X on the base line Y, inside [L, R) x [TP, B)"
  (declare (type u32 s bs glyph color) (type s32 x y l tp r b) (ignorable s))
  (when (= (font-picture glyph) 1)
    (dotimes (j *ttf-h*)
      (let ((py (+ y *ttf-top* (sext 32 j))))
        (declare (type s32 py))
        (when (and (>= py tp) (< py b))
          (dotimes (i *ttf-w*)
            (let ((px (+ x *ttf-left* (sext 32 i))) (v (mem-read 8 (+ *font-work* (* j *ttf-w*) i))))
              (declare (type s32 px) (type u32 v))
              (when (and (>= px l) (< px r) (> v 0))
                (g32-bmp-set-pixel bs px py (font-blend (g32-bmp-get-pixel bs px py) color v)))))))))
  nil)

(defun font-text-out (hdc x y flags rect str count dxs)
  "NtGdiExtTextOutW: ETO_OPAQUE 2, ETO_CLIPPED 4, ETO_GLYPH_INDEX 10h, ETO_PDY 2000h -> 1, 0 for no DC"
  (declare (type u64 hdc rect str dxs) (type s32 x y) (type u32 flags count))
  (let* ((fs (font-select hdc)) (s (gdi-dc-ptr hdc)))
    (declare (type u32 fs s))
    (when (= s +gdi-obj-max+) (return-from font-text-out 0))
    (let* ((attr (aref *go-attr* s)) (bs (g32-dc-bmp-slot s)) (align (mem-read 32 (+ attr +gdi-a-text-align+) :le))
           (color (mem-read 32 (+ attr +gdi-a-text-color+) :le)) (back (mem-read 32 (+ attr +gdi-a-bk-color+) :le))
           (rl 0) (rt 0) (rr 0) (rb 0) (step (if (logbitp 13 flags) 8 4)))
      (declare (type u64 attr) (type u32 bs align color back step) (type s32 rl rt rr rb))
      (when (/= rect 0)
        (setq rl (sext 32 (mem-read 32 rect :le)) rt (sext 32 (mem-read 32 (+ rect 4) :le))
              rr (sext 32 (mem-read 32 (+ rect 8) :le)) rb (sext 32 (mem-read 32 (+ rect 12) :le)))
        (when (logbitp 1 flags) (g32-fill-box s rl rt rr rb back)))
      (when (or (= fs +gdi-obj-max+) (= count 0) (= str 0) (> count 65536)) (return-from font-text-out 1))
      (let* ((indices (logbitp 4 flags)) (ascent (font-scale (font-os2 74) *font-px*)) (descent (font-scale (font-os2 76) *font-px*))
             (width 0) (update (logbitp 0 align)) (pen 0) (base 0))
        (declare (type s32 ascent descent width pen base))
        (font-do-glyphs (g i) (0 count str indices)
          (setq width (+ width (if (= dxs 0) (ttf-advance *font-ttf* g *font-px*) (sext 32 (mem-read 32 (+ dxs (* i step)) :le))))))
        (when update
          (setq x (sext 32 (mem-read 32 (+ attr +gdi-a-cur-pos+) :le)) y (sext 32 (mem-read 32 (+ attr +gdi-a-cur-pos+ 4) :le))))
        ;; TA_RIGHT 2, TA_CENTER 6; TA_BOTTOM 8, TA_BASELINE 24
        (setq pen (case (logand align 6) (2 (- x width)) (6 (- x (floor width 2))) (t x))
              base (case (logand align 24) (8 (- y descent)) (24 y) (t (+ y ascent))))
        (when update
          (case (logand align 6)
            (0 (mem-write 32 (+ attr +gdi-a-cur-pos+) (wrap 32 (+ x width)) :le))
            (2 (mem-write 32 (+ attr +gdi-a-cur-pos+) (wrap 32 pen) :le))))
        (when (< bs +gdi-obj-max+)
          (let ((l 0) (tp 0) (r (sext 32 (aref *go-width* bs))) (b (sext 32 (aref *go-height* bs))))
            (declare (type s32 l tp r b))
            (when (= (aref *g32-dc-has-clip* s) 1)
              (setq l (max l (aref *g32-dc-cl* s)) tp (max tp (aref *g32-dc-ct* s))
                    r (min r (aref *g32-dc-cr* s)) b (min b (aref *g32-dc-cb* s))))
            (when (and (/= rect 0) (logbitp 2 flags))
              (setq l (max l rl) tp (max tp rt) r (min r rr) b (min b rb)))
            ;; OPAQUE: the text's own cell
            (when (and (= (mem-read 32 (+ attr +gdi-a-bk-mode+) :le) 2) (not (logbitp 1 flags)))
              (g32-fill-box s (max l pen) (max tp (- base ascent)) (min r (+ pen width)) (min b (+ base descent)) back))
            (font-do-glyphs (g i) (0 count str indices)
              (font-draw-glyph s bs g pen base color l tp r b)
              (setq pen (+ pen (if (= dxs 0)
                                   (ttf-advance *font-ttf* g *font-px*)
                                   (sext 32 (mem-read 32 (+ dxs (* i step)) :le)))))
              (when (and (/= dxs 0) (= step 8)) (setq base (- base (sext 32 (mem-read 32 (+ dxs (* i 8) 4) :le)))))))))
      1)))

;;; ---- the files, as a program reads them ---------------------------------------------------------------

(defun font-data (hdc table offset dst size)
  "NtGdiGetFontData: the bytes from OFFSET of the table whose tag is TABLE (its first character the low byte), or of the
   file for 0 -> how many there are or were written, GDI_ERROR"
  (declare (type u64 hdc dst) (type u32 table offset size))
  (when (= (font-select hdc) +gdi-obj-max+) (return-from font-data +gdi-error+))
  (let* ((f *font-ttf*) (at 0) (n (aref *font-size* *font-face*)) (tag (bswap 32 table)))
    (declare (type u32 at n tag))
    (when (and (/= table 0) (/= table #x66637474)) ; not ttcf
      (let ((dir (if (= (ttf-u32 f 0) #x74746366) (ttf-u32 f 12) 0)) (found 0))
        (declare (type u32 dir found))
        (dotimes (i (ttf-u16 f (+ dir 4)))
          (let ((e (+ dir 12 (* 16 i))))
            (when (= (ttf-u32 f e) tag) (setq found 1 at (ttf-u32 f (+ e 8)) n (ttf-u32 f (+ e 12))))))
        (when (= found 0) (return-from font-data +gdi-error+))))
    (cond ((> (+ at n) (aref *font-size* *font-face*)) +gdi-error+)
          ((> offset n) +gdi-error+)
          ((or (= dst 0) (= size 0)) (- n offset))
          (t (let ((k (min size (- n offset))))
               (guest-move dst (+ (aref *font-ea* *font-face*) at offset) k)
               k)))))

(defun font-realization (hdc info)
  "NtGdiGetRealizationInfo: a font_realization_info of 16 or 24 bytes; the instance is the face's number and 1"
  (declare (type u64 hdc info))
  (let ((size (mem-read 32 info :le)))
    (if (or (and (/= size 16) (/= size 24)) (= (font-select hdc) +gdi-obj-max+))
        0
        (progn
          (incf *font-cache*)
          (mem-write 32 (+ info 4) 3 :le) ; scalable
          (mem-write 32 (+ info 8) *font-cache* :le)
          (mem-write 32 (+ info 12) (+ *font-face* 1) :le)
          (when (= size 24)
            (mem-write 32 (+ info 16) 1 :le)  ; file_count
            (mem-write 32 (+ info 20) 0 :le)) ; face_index, simulations
          1))))

(defun font-of-instance (id)
  "the face of the instance ID, +FONT-MAX+ and ERROR_INVALID_PARAMETER for none"
  (declare (type u32 id))
  (if (and (> id 0) (<= id *font-n*)) (- id 1) (progn (wnd-err 87) +font-max+)))

(defun font-file-info (id info size needed)
  "NtGdiGetFontFileInfo: a font_fileinfo, the time written, the size and the path"
  (declare (type u32 id) (type u64 info size needed))
  (let ((face (font-of-instance id)) (need 0) (r 0))
    (declare (type u32 face need r))
    (when (< face +font-max+)
      (let* ((name (font-name face 4)) (n (font-units name)) (dir 17))
        (declare (type u32 n dir) (type u64 name))
        (setq need (+ 24 (* 2 (+ dir n))))
        (if (< size need)
            (wnd-err 122)               ; ERROR_INSUFFICIENT_BUFFER
            (progn (mem-write 64 info +font-file-time+ :le)
                   (mem-write 64 (+ info 8) (aref *font-size* face) :le)
                   (font-wide (+ info 16) "C:\\windows\\Fonts\\")
                   (guest-move (+ info 16 (* 2 dir)) name (* 2 (+ n 1)))
                   (setq r 1)))))
    (when (/= needed 0) (nt-set-ptr needed need))
    r))

(defun font-file-data (id offset dst size)
  "NtGdiGetFontFileData: SIZE bytes of the instance's file from the 64 bits at OFFSET"
  (declare (type u32 id) (type u64 offset dst size))
  (let ((face (font-of-instance id)) (off (mem-read 64 offset :le)))
    (declare (type u32 face) (type u64 off))
    (cond ((= face +font-max+) 0)
          ((or (> off (aref *font-size* face)) (> size (- (aref *font-size* face) off))) (wnd-err 87) 0)
          (t (guest-move dst (+ (aref *font-ea* face) off) (wrap 32 size)) 1))))

(defun font-signature (hdc dst)
  "NtGdiGetTextCharsetInfo: the FONTSIGNATURE at DST (or 0) -> the character set"
  (declare (type u64 hdc dst))
  (let ((fs (font-select hdc)))
    (declare (type u32 fs))
    (if (= fs +gdi-obj-max+)
        1                               ; DEFAULT_CHARSET
        (progn (when (/= dst 0) (font-put-signature dst)) (font-charset fs)))))

(defun font-put-signature (dst)
  (declare (type u64 dst))
  (let ((os2 (font-table "OS/2")))
    (declare (type u32 os2))
    (dotimes (i 4) (mem-write 32 (+ dst (* 4 i)) (ttf-u32 *font-ttf* (+ os2 42 (* 4 i))) :le))
    (mem-write 32 (+ dst 16) (font-csb) :le)
    (mem-write 32 (+ dst 20) (if (>= (font-os2 0) 1) (ttf-u32 *font-ttf* (+ os2 82)) 0) :le))
  nil)

;;; ---- the fonts listed --------------------------------------------------------------------------------

;; struct font_enum_entry ([WINE1118] include/ntgdi.h): the type, an ENUMLOGFONTEXW (a LOGFONTW of 92 bytes, the face's
;; name in 64 units, the style's in 32, the script's in 32), a NEWTEXTMETRICEXW (a TEXTMETRICW of 60 bytes, four words,
;; the FONTSIGNATURE)
(defconstant +font-entry+ 452)

(defun font-entry (dst face bit alias)
  "the entry at DST of FACE, which is open, for the code page BIT; ALIAS: the name to call it by, 0 for its family's"
  (declare (type u64 dst alias) (type u32 face bit))
  (let* ((f *font-ttf*) (upem (ttf-upem f)) (lf (+ dst 4)) (tm (+ dst 352)) (cell (+ (font-os2 74) (font-os2 76)))
         (weight (font-os2 4)) (italic (font-italic)) (charset (logand 255 (font-charset-of bit))))
    (declare (type u32 upem cell weight italic charset) (type u64 lf tm))
    (guest-zero dst +font-entry+)
    (mem-write 32 dst 4 :le)            ; TRUETYPE_FONTTYPE
    ;; the metrics are those of an em of 32 pixels; ntmFlags: NTM_REGULAR 40h, NTM_BOLD 20h, NTM_ITALIC 1
    (font-text-metrics tm +gdi-obj-max+ 32)
    (mem-write 8 (+ tm 56) charset)
    (mem-write 32 (+ tm 60) (logior (if (>= weight 600) #x20 0) italic (if (and (< weight 600) (= italic 0)) #x40 0)) :le)
    (mem-write 32 (+ tm 64) upem :le)
    (mem-write 32 (+ tm 68) cell :le)
    (mem-write 32 (+ tm 72) (wrap 32 (font-os2 2 t)) :le)
    (font-put-signature (+ tm 76))
    (mem-write 32 lf (mem-read 32 tm :le) :le)              ; lfHeight
    (mem-write 32 (+ lf 4) (mem-read 32 (+ tm 20) :le) :le) ; lfWidth
    (mem-write 32 (+ lf 16) weight :le)
    (mem-write 8 (+ lf 20) (if (= italic 1) 255 0))
    (mem-write 8 (+ lf 23) charset)
    (mem-write 8 (+ lf 24) 3)           ; OUT_STROKE_PRECIS, CLIP_STROKE_PRECIS, DRAFT_QUALITY
    (mem-write 8 (+ lf 25) 2)
    (mem-write 8 (+ lf 26) 1)
    (mem-write 8 (+ lf 27) (+ (logand (font-pitch) #xF0) (if (logbitp 0 (font-pitch)) 2 1)))
    (guest-move (+ lf 28) (if (= alias 0) (font-name face 0) alias) 62)
    (guest-move (+ lf 92) (font-name face 2) 126)
    (guest-move (+ lf 220) (font-name face 1) 62)
    (mem-write 16 (+ lf 284) bit :le))  ; gdi32 reads the script's name by it
  nil)

(defun font-enum (hdc n name charset count buf)
  "NtGdiEnumFonts: the entries of the family of N units at NAME, or one face of each family, for CHARSET (1: each that the
   face has) at BUF, whose bytes are at COUNT -> 1, 0 when they do not fit; the bytes of all at COUNT"
  (declare (type u64 hdc name count buf) (type u32 n charset))
  (font-ensure)
  (when (= (gdi-dc-ptr hdc) +gdi-obj-max+) (return-from font-enum 0))
  (let ((room (floor (mem-read 32 count :le) +font-entry+)) (made 0) (want (+ *font-work* 1024)) (family (+ *font-work* 1152))
        (alias 0) (only (font-charset-mask charset)))
    (declare (type u32 room made only) (type u64 want family alias))
    (when (> *font-n* 0)
      (let ((k (min n 31)))
        (declare (type u32 k))
        (when (> k 0) (guest-move want name (* 2 k)))
        (mem-write 16 (+ want (* 2 k)) 0 :le)
        (if (and (> k 0) (= (font-substitute want family) 1)) (setq alias want) (guest-move family want 64))))
    (dotimes (i *font-n*)
      (when (and (if (= (mem-read 16 want :le) 0)
                     (= i (font-find (font-name i 0) 400 0 0))
                     (or (font-same-name family (font-name i 0)) (font-same-name family (font-name i 2))))
                 (= (font-use i) 1))
        (let ((mask (if (= only 0) (font-csb) (logand only (font-csb)))))
          (declare (type u32 mask))
          (dotimes (bit 32)
            (when (and (logbitp bit mask) (/= (font-charset-of bit) #xFFFFFFFF))
              (when (and (/= buf 0) (< made room)) (font-entry (+ buf (* made +font-entry+)) i bit alias))
              (incf made))))))
    (mem-write 32 count (* made +font-entry+) :le)
    (if (and (/= buf 0) (> made room)) 0 1)))
