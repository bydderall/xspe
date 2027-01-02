;;;; patch.lisp - IPS, IPS32 and PCHTXT (IPSwitch) patches over guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Format-generic patch readers shared by any machine that patches a module
;;;; with an IPS/IPS32 binary or a PCHTXT (IPSwitch) text file. Patch offsets
;;;; include HEADER-SKIP bytes before the module's BASE: bytes with an offset
;;;; below HEADER-SKIP are skipped, and a byte at offset >= HEADER-SKIP goes to
;;;; BASE + (offset - HEADER-SKIP) through PATCH-WRITE8 (default: flat guest
;;;; memory; a wide-space OS layer redefines it). Writes past BASE + SIZE are
;;;; refused.
;;;;
;;;;   * IPS:   "PATCH" header, 24-bit big-endian offsets, 16-bit big-endian
;;;;            lengths (0 = RLE), "EOF" end.
;;;;   * IPS32: "IPS32" header, 32-bit big-endian offsets, 16-bit big-endian
;;;;            lengths (0 = RLE), "EEOF" end.
;;;;   * PCHTXT (IPSwitch): @nsobid-<hex>, @enabled, @disabled,
;;;;            @flag offset_shift <n>, @flag print_values, @little, @big,
;;;;            @stop, hex and quoted-string records, // and # comments.

(in-package :lib)

;; Scratch build-ID buffer and parse state (avoids runtime allocation).
(declaim (type (simple-array u8 (32)) *patch-file-bid*)
         (type u32 *patch-staged-size* *patch-parse-ok* *patch-line-start* *patch-line-len* *patch-line-next*))
(defvar *patch-file-bid* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *patch-staged-size* 0)
(defparameter *patch-parse-ok* 0)
(defparameter *patch-line-start* 0)
(defparameter *patch-line-len* 0)
(defparameter *patch-line-next* 0)

;; Write hook: flat guest memory by default; a wide-space OS layer defines it again.
(declaim (notinline patch-write8))
(defun patch-write8 (addr val)
  "write byte VAL to guest address ADDR (default: flat guest memory; wide-space OS layers redefine this)"
  (declare (type u64 addr) (type u8 val))
  (mem-write 8 (wrap 32 addr) val)
  nil)

(defun patch-sep-p (c)
  "T when byte C is '/' or '\\'"
  (declare (type u32 c))
  (or (= c 47) (= c 92)))

(defun patch-space-p (c)
  "T when byte C is ASCII whitespace"
  (declare (type u32 c))
  (or (= c 32) (and (>= c 9) (<= c 13))))

(defun patch-hex-val (c)
  "hex digit value 0..15 for ASCII byte C, or -1"
  (declare (type u32 c))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (cond ((and (>= c 48) (<= c 57)) (setq r (- c 48)))
          ((and (>= c 65) (<= c 70)) (setq r (+ (- c 65) 10)))
          ((and (>= c 97) (<= c 102)) (setq r (+ (- c 97) 10))))
    r))

(defun patch-stage-file (path len)
  "stage host file at flat PATH (LEN bytes) -> flat address (*PATCH-STAGED-SIZE* set), or 0"
  (declare (type u32 path len))
  (let ((h (host-file-open path len)))
    (declare (type (signed-byte 32) h))
    (if (< h 0)
        0
        (let* ((size (host-file-size (wrap 32 h)))
               (f (if (and (> size 0) (< size stage-size)) (stage-alloc (wrap 32 size)) 0)))
          (declare (type (signed-byte 64) size) (type u32 f))
          (when (/= f 0)
            (if (= (host-file-read (wrap 32 h) 0 f (wrap 32 size)) size)
                (setq *patch-staged-size* (wrap 32 size))
                (setq f 0)))
          (host-file-close (wrap 32 h))
          f))))

(defun patch-place-check (size at n header-skip)
  "0 when N bytes at patch offset AT fit within HEADER-SKIP + SIZE, else -1"
  (declare (type u64 size at n header-skip))
  (let ((lim (+ header-skip size)))
    (declare (type u64 lim))
    (if (or (> n lim) (> at (- lim n))) -1 0)))

(defun patch-place (base size at data-p data-ea fill n header-skip)
  "write N bytes at patch offset AT into module BASE (SIZE bytes); bytes below HEADER-SKIP skipped -> 0 or -1"
  (declare (type u64 base size at n header-skip) (type u32 data-p data-ea) (type u8 fill))
  (if (/= (patch-place-check size at n header-skip) 0)
      -1
      (if (<= (+ at n) header-skip)
          0
          (let ((off at) (cnt n) (src data-ea))
            (declare (type u64 off cnt) (type u32 src))
            (when (< off header-skip)
              (let ((skip (- header-skip off)))
                (declare (type u64 skip))
                (when (= data-p 1) (setq src (wrap 32 (+ src skip))))
                (setq cnt (- cnt skip) off header-skip)))
            (let ((dst (+ base (- off header-skip))))
              (declare (type u64 dst))
              (if (= data-p 1)
                  (dotimes (i cnt) (patch-write8 (+ dst i) (mem-read 8 (+ src (wrap 32 i)))))
                  (dotimes (i cnt) (patch-write8 (+ dst i) fill))))
            0))))

(defun patch-be16 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 8) (mem-read 8 (1+ p))))

(defun patch-be24 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 16) (ash (mem-read 8 (1+ p)) 8) (mem-read 8 (+ p 2))))

(defun patch-be32 (p)
  (declare (type u32 p))
  (logior (ash (mem-read 8 p) 24) (ash (mem-read 8 (1+ p)) 16)
          (ash (mem-read 8 (+ p 2)) 8) (mem-read 8 (+ p 3))))

(defun ips-pass (patch patch-size base size header-skip write-p)
  "one pass over IPS (PATCH..EOF) or IPS32 (IPS32..EEOF) staged at PATCH (PATCH-SIZE bytes);
   WRITE-P 0 validates all records before any byte is written, 1 writes -> 0 or -1"
  (declare (type u32 patch patch-size write-p) (type u64 base size header-skip))
  (let ((wide 0) (w 3))
    (declare (type u32 wide w))
    (cond ((and (>= patch-size 5) (bytes= patch "PATCH")) (setq wide 0 w 3))
          ((and (>= patch-size 5) (bytes= patch "IPS32")) (setq wide 1 w 4))
          (t (return-from ips-pass -1)))
    (let ((at 5))
      (declare (type u32 at))
      (loop
        (when (> (+ at w) patch-size) (return -1))
        (when (if (= wide 0) (bytes= (+ patch at) "EOF") (bytes= (+ patch at) "EEOF"))
          (return 0))
        (let ((off (if (= wide 0) (patch-be24 (+ patch at)) (patch-be32 (+ patch at)))))
          (declare (type u64 off))
          (setq at (+ at w))
          (when (> (+ at 2) patch-size) (return -1))
          (let ((n (patch-be16 (+ patch at))))
            (declare (type u32 n))
            (setq at (+ at 2))
            (if (= n 0)
                (progn
                  (when (> (+ at 3) patch-size) (return -1))
                  (let ((rle-n (patch-be16 (+ patch at))) (fill (mem-read 8 (+ patch at 2))))
                    (declare (type u32 rle-n) (type u8 fill))
                    (if (= write-p 0)
                        (when (/= (patch-place-check size off (wrap 64 rle-n) header-skip) 0) (return -1))
                        (when (/= (patch-place base size off 0 0 fill rle-n header-skip) 0) (return -1)))
                    (setq at (+ at 3))))
                (progn
                  (when (> (+ at n) patch-size) (return -1))
                  (if (= write-p 0)
                      (when (/= (patch-place-check size off (wrap 64 n) header-skip) 0) (return -1))
                      (when (/= (patch-place base size off 1 (+ patch at) 0 n header-skip) 0) (return -1)))
                  (setq at (+ at n))))))))))

(defun patch-ips-apply (patch patch-size base size header-skip)
  "validate then apply IPS (PATCH..EOF) or IPS32 (IPS32..EEOF) staged at PATCH (PATCH-SIZE bytes) to module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 patch patch-size) (type u64 base size header-skip))
  (if (/= (ips-pass patch patch-size base size header-skip 0) 0)
      -1
      (ips-pass patch patch-size base size header-skip 1)))

;;; ---- PCHTXT (IPSwitch text patches) ------------------------------------------------------------------

(defun patch-next-line (f fsize pos)
  "scan next line from POS in [F, F+FSIZE), trimming spaces and // or # comments outside quotes.
   Sets *PATCH-LINE-START*, *PATCH-LINE-LEN*, *PATCH-LINE-NEXT* -> 1 if a line was read, 0 at EOF."
  (declare (type u32 f fsize pos))
  (if (>= pos fsize)
      0
      (let ((end pos))
        (declare (type u32 end))
        (loop while (and (< end fsize)
                         (/= (mem-read 8 (+ f end)) 10)
                         (/= (mem-read 8 (+ f end)) 13))
              do (setq end (1+ end)))
        (let ((nxt (1+ end)))
          (declare (type u32 nxt))
          (when (and (< end fsize) (= (mem-read 8 (+ f end)) 13)
                     (< (1+ end) fsize) (= (mem-read 8 (+ f end 1)) 10))
            (setq nxt (+ end 2)))
          (let ((p pos))
            (declare (type u32 p))
            (loop while (and (< p end) (patch-space-p (mem-read 8 (+ f p))))
                  do (setq p (1+ p)))
            (let ((start p) (last p) (quote 0))
              (declare (type u32 start last quote))
              (loop while (< p end) do
                (let ((c (mem-read 8 (+ f p))))
                  (declare (type u32 c))
                  (cond ((patch-space-p c) (setq p (1+ p)))
                        ((and (= quote 0) (or (= c 47) (= c 35))) (return))
                        ((or (= c 34) (= c 39))
                         (setq quote (if (= c quote) 0 c) p (1+ p) last p))
                        ((and (= c 92) (< (1+ p) end))
                         (setq p (+ p 2) last p))
                        (t (setq p (1+ p) last p)))))
              (setq *patch-line-start* (+ f start)
                    *patch-line-len* (- last start)
                    *patch-line-next* nxt)
              1))))))

(defun patch-parse-build-id (p len out)
  "parse up to 64 hex digits at flat P (LEN bytes) into 32-byte array OUT (zero-padded) -> 0 or -1"
  (declare (type u32 p len) (type (simple-array u8 (32)) out))
  (if (or (= len 0) (> len 64))
      -1
      (progn
        (dotimes (i 32) (setf (aref out i) 0))
        (dotimes (i len)
          (let ((v (patch-hex-val (mem-read 8 (+ p i)))))
            (declare (type (signed-byte 32) v))
            (when (< v 0) (return-from patch-parse-build-id -1))
            (let ((idx (ash i -1)))
              (declare (type u32 idx))
              (setf (aref out idx)
                    (logior (aref out idx)
                            (if (= (logand i 1) 0) (ash (wrap 8 v) 4) (wrap 8 v)))))))
        0)))

(defun pchtxt-build-id (text text-size out)
  "extract @nsobid- build ID from PCHTXT staged at TEXT (TEXT-SIZE bytes) into 32-byte OUT -> 1 if found, 0 else"
  (declare (type u32 text text-size) (type (simple-array u8 (32)) out))
  (let ((pos 0))
    (declare (type u32 pos))
    (loop
      (when (= (patch-next-line text text-size pos) 0) (return 0))
      (setq pos *patch-line-next*)
      (let ((ls *patch-line-start*) (ll *patch-line-len*))
        (declare (type u32 ls ll))
        (when (and (>= ll 2) (= (mem-read 8 ls) 64))
          (let ((c1 (upcase8 (mem-read 8 (1+ ls)))))
            (declare (type u32 c1))
            (when (= c1 83) (return 0))
            (when (and (= c1 78) (> ll 8)
                       (= (patch-parse-build-id (+ ls 8) (- ll 8) out) 0))
              (return 1))))))))

(defun patch-parse-s64 (p len)
  "parse signed 64-bit integer (optional +/-, 0x hex, 0 octal, or decimal) -> value, *PATCH-PARSE-OK* 1/0"
  (declare (type u32 p len))
  (setq *patch-parse-ok* 0)
  (let ((i 0) (neg 0) (base 10) (acc 0) (digits 0))
    (declare (type u32 i neg base digits) (type (signed-byte 64) acc))
    (loop while (and (< i len) (patch-space-p (mem-read 8 (+ p i)))) do (setq i (1+ i)))
    (when (>= i len) (return-from patch-parse-s64 0))
    (let ((c (mem-read 8 (+ p i))))
      (declare (type u32 c))
      (cond ((= c 45) (setq neg 1 i (1+ i)))
            ((= c 43) (setq i (1+ i)))))
    (when (>= i len) (return-from patch-parse-s64 0))
    (when (and (= (mem-read 8 (+ p i)) 48) (< (1+ i) len))
      (let ((c1 (mem-read 8 (+ p i 1))))
        (declare (type u32 c1))
        (cond ((or (= c1 120) (= c1 88)) (setq base 16 i (+ i 2)))
              ((and (>= c1 48) (<= c1 55)) (setq base 8 i (1+ i))))))
    (loop while (< i len) do
      (let ((v (patch-hex-val (mem-read 8 (+ p i)))))
        (declare (type (signed-byte 32) v))
        (when (or (< v 0) (>= (wrap 32 v) base)) (return-from patch-parse-s64 0))
        (setq acc (+ (* acc base) v)
              digits (1+ digits)
              i (1+ i))))
    (when (= digits 0) (return-from patch-parse-s64 0))
    (setq *patch-parse-ok* 1)
    (if (= neg 1) (- acc) acc)))

(defun patch-string-len (p end quote)
  "length of decoded C-escaped string starting at flat P before closing QUOTE (< END), or -1 if unclosed"
  (declare (type u32 p end quote))
  (let ((cur p) (n 0))
    (declare (type u32 cur) (type (signed-byte 32) n))
    (loop while (< cur end) do
      (let ((c (mem-read 8 cur)))
        (declare (type u32 c))
        (when (= c quote) (return-from patch-string-len n))
        (if (and (= c 92) (< (1+ cur) end))
            (setq cur (+ cur 2) n (1+ n))
            (setq cur (1+ cur) n (1+ n)))))
    -1))

(defun patch-write-string (base at p end quote header-skip)
  "write C-escaped string starting at flat P before closing QUOTE to module BASE at patch offset AT"
  (declare (type u64 base at header-skip) (type u32 p end quote))
  (let ((cur p) (off at))
    (declare (type u32 cur) (type u64 off))
    (loop while (< cur end) do
      (let ((c (mem-read 8 cur)))
        (declare (type u32 c))
        (when (= c quote) (return))
        (setq cur (1+ cur))
        (when (and (= c 92) (< cur end))
          (let ((e (mem-read 8 cur)))
            (declare (type u32 e))
            (setq cur (1+ cur))
            (setq c (cond ((= e 97) 7)    ; \a
                          ((= e 98) 8)    ; \b
                          ((= e 101) 27)  ; \e
                          ((= e 102) 12)  ; \f
                          ((= e 110) 10)  ; \n
                          ((= e 114) 13)  ; \r
                          ((= e 116) 9)   ; \t
                          ((= e 118) 11)  ; \v
                          (t e)))))
        (when (>= off header-skip)
          (patch-write8 (+ base (- off header-skip)) (wrap 8 c)))
        (setq off (1+ off))))
    nil))

(defun patch-check-hex (p len)
  "0 when flat P (LEN bytes) is a non-empty even-length hex string, else -1"
  (declare (type u32 p len))
  (if (or (= len 0) (/= (logand len 1) 0))
      -1
      (progn
        (dotimes (i len)
          (when (< (patch-hex-val (mem-read 8 (+ p i))) 0)
            (return-from patch-check-hex -1)))
        0)))

(defun patch-write-hex (base at p len header-skip)
  "write decoded hex bytes from flat P (even LEN) to module BASE at patch offset AT"
  (declare (type u64 base at header-skip) (type u32 p len))
  (let ((n (ash len -1)) (off at))
    (declare (type u32 n) (type u64 off))
    (dotimes (i n)
      (let ((hi (patch-hex-val (mem-read 8 (+ p (* i 2)))))
            (lo (patch-hex-val (mem-read 8 (+ p (* i 2) 1)))))
        (declare (type (signed-byte 32) hi lo))
        (when (>= off header-skip)
          (patch-write8 (+ base (- off header-skip)) (logior (ash (wrap 8 hi) 4) (wrap 8 lo))))
        (setq off (1+ off))))
    nil))

(defun pchtxt-pass (text text-size base size header-skip write-p)
  "one pass over PCHTXT staged at TEXT (TEXT-SIZE bytes); WRITE-P 0 validates only, 1 writes -> 0 or -1"
  (declare (type u32 text text-size write-p) (type u64 base size header-skip))
  (let ((pos 0) (has-block 0) (enabled 0) (shift 0))
    (declare (type u32 pos has-block enabled) (type (signed-byte 64) shift))
    (loop
      (when (= (patch-next-line text text-size pos) 0) (return 0))
      (setq pos *patch-line-next*)
      (let ((ls *patch-line-start*) (ll *patch-line-len*))
        (declare (type u32 ls ll))
        (when (> ll 0)
          (if (and (= (mem-read 8 ls) 64) (> ll 2))
              (let ((c1 (upcase8 (mem-read 8 (1+ ls)))))
                (declare (type u32 c1))
                (cond ((= c1 78) ; @nsobid-
                       (when (or (<= ll 8) (/= (patch-parse-build-id (+ ls 8) (- ll 8) *patch-file-bid*) 0))
                         (return -1)))
                      ((= c1 83) ; @stop
                       (return 0))
                      ((= c1 69) ; @enabled
                       (setq has-block 1 enabled 1))
                      ((= c1 68) ; @disabled
                       (setq has-block 1 enabled 0))
                      ((= c1 70) ; @flag
                       (cond ((and (>= ll 18) (bytes= ls "@flag offset_shift"))
                              (let ((v (patch-parse-s64 (+ ls 18) (- ll 18))))
                                (declare (type (signed-byte 64) v))
                                (when (= *patch-parse-ok* 0) (return -1))
                                (setq shift v)))
                             ((and (= ll 18) (bytes= ls "@flag print_values")) nil)
                             (t (return -1))))
                      ((or (= c1 76) (= c1 66)) nil) ; @little / @big
                      (t (return -1))))
              (progn
                (when (= has-block 0) (return -1))
                (when (< (patch-hex-val (mem-read 8 ls)) 0) (return -1))
                ;; Parse hex offset
                (let ((i 0) (offset 0))
                  (declare (type u32 i) (type u64 offset))
                  (loop while (< i ll) do
                    (let ((v (patch-hex-val (mem-read 8 (+ ls i)))))
                      (declare (type (signed-byte 32) v))
                      (when (< v 0) (return))
                      (when (> offset #x07FFFFFFFFFFFFFF) (return-from pchtxt-pass -1))
                      (setq offset (logior (ash offset 4) (wrap 64 v)) i (1+ i))))
                  ;; Apply offset_shift with overflow / negative check
                  (let ((at 0))
                    (declare (type u64 at))
                    (when (> offset #x7FFFFFFFFFFFFFFF) (return -1))
                    (if (>= shift 0)
                        (let ((us (wrap 64 shift)))
                          (declare (type u64 us))
                          (when (> offset (- #x7FFFFFFFFFFFFFFF us)) (return -1))
                          (setq at (+ offset us)))
                        (progn
                          (when (= shift #x-8000000000000000) (return -1))
                          (let ((neg (wrap 64 (- shift))))
                            (declare (type u64 neg))
                            (when (< offset neg) (return -1))
                            (setq at (- offset neg)))))
                    ;; Find quoted string or last space/tab-delimited hex value
                    (let ((qpos ll) (qch 0) (k i))
                      (declare (type u32 qpos qch k))
                      (loop while (< k ll) do
                        (let ((c (mem-read 8 (+ ls k))))
                          (declare (type u32 c))
                          (when (or (= c 34) (= c 39))
                            (setq qpos k qch c)
                            (return))
                          (setq k (1+ k))))
                      (if (< qpos ll)
                          (let ((slen (patch-string-len (+ ls qpos 1) (+ ls ll) qch)))
                            (declare (type (signed-byte 32) slen))
                            (when (< slen 0) (return -1))
                            (when (= enabled 1)
                              (when (/= (patch-place-check size at (wrap 64 slen) header-skip) 0) (return -1))
                              (when (= write-p 1)
                                (patch-write-string base at (+ ls qpos 1) (+ ls ll) qch header-skip))))
                          (let ((vpos 0) (found 0))
                            (declare (type u32 vpos found))
                            (dotimes (j ll)
                              (let ((c (mem-read 8 (+ ls j))))
                                (declare (type u32 c))
                                (when (or (= c 32) (= c 9) (= c 47))
                                  (setq vpos (1+ j) found 1))))
                            (when (= found 0) (return -1))
                            (let ((vlen (- ll vpos)))
                              (declare (type u32 vlen))
                              (when (/= (patch-check-hex (+ ls vpos) vlen) 0) (return -1))
                              (when (= enabled 1)
                                (when (/= (patch-place-check size at (wrap 64 (ash vlen -1)) header-skip) 0) (return -1))
                                (when (= write-p 1)
                                  (patch-write-hex base at (+ ls vpos) vlen header-skip))))))))))))))))

(defun patch-pchtxt-apply (text text-size base size header-skip)
  "validate then apply PCHTXT staged at TEXT (TEXT-SIZE bytes) to module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 text text-size) (type u64 base size header-skip))
  (if (/= (pchtxt-pass text text-size base size header-skip 0) 0)
      -1
      (pchtxt-pass text text-size base size header-skip 1)))

;;; ---- Build-ID matching and patch-name helpers --------------------------------------------------------

(defun patch-ends-with-ips-p (p len)
  (declare (type u32 p len))
  (and (>= len 4)
       (= (mem-read 8 (+ p (- len 4))) 46)
       (= (upcase8 (mem-read 8 (+ p (- len 3)))) 73)
       (= (upcase8 (mem-read 8 (+ p (- len 2)))) 80)
       (= (upcase8 (mem-read 8 (+ p (1- len)))) 83)))

(defun patch-ends-with-pchtxt-p (p len)
  (declare (type u32 p len))
  (and (>= len 7)
       (= (mem-read 8 (+ p (- len 7))) 46)
       (= (upcase8 (mem-read 8 (+ p (- len 6)))) 80)
       (= (upcase8 (mem-read 8 (+ p (- len 5)))) 67)
       (= (upcase8 (mem-read 8 (+ p (- len 4)))) 72)
       (= (upcase8 (mem-read 8 (+ p (- len 3)))) 84)
       (= (upcase8 (mem-read 8 (+ p (- len 2)))) 88)
       (= (upcase8 (mem-read 8 (+ p (1- len)))) 84)))

(defun patch-bid-eq-p (a b)
  "1 when 32-byte build IDs A and B are equal, else 0"
  (declare (type (simple-array u8 (32)) a b))
  (dotimes (i 32)
    (when (/= (aref a i) (aref b i)) (return-from patch-bid-eq-p 0)))
  1)
