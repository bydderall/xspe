;;;; patch.lisp - lib's IPS, IPS32 and PCHTXT readers (src/lib/patch.lisp) on flat guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_patch). Every patch is written here, in guest memory and in a Lisp text at compile time:
;;;; standard and RLE records, IPS32 records, header skip 0 and 0x100, OOB atomicity, the PCHTXT build ID,
;;;; @enabled/@disabled, @flag offset_shift, @little/@big, @stop, quoted strings with escapes, hex records and
;;;; an OOB record. Each line names a check and says ok or WRONG.

(in-package :lib)

(declaim (type u32 *pm-fails*) (type (simple-array u8 (32)) *pm-bid*))
(defparameter *pm-fails* 0)
(defparameter *pm-bid* (make-array 32 :element-type 'u8 :initial-element 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pm-hex-list (s)
    (loop for i from 0 below (length s) by 2
          collect (parse-integer s :start i :end (+ i 2) :radix 16)))
  (defun pm-nl () (string (code-char 10)))
  (defun pm-pchtxt ()
    (let ((nl (pm-nl)))
      (concatenate 'string
                   "@nsobid-0123456789ABCDEF" nl
                   "@flag print_values" nl
                   "@flag offset_shift 0x100" nl
                   "@little" nl
                   "@disabled" nl
                   "00000040 DEADBEEF // disabled must not write" nl
                   "@enabled" nl
                   "00000050 11223344 # comment" nl
                   "00000050 55667788 // overwrites same offset" nl
                   "@big" nl
                   "@flag offset_shift -0x10" nl
                   "00000170 \"hi\\n\"" nl
                   "@stop" nl
                   "00000050 FFFFFFFF" nl
                   "@invalid_after_stop" nl)))
  (defun pm-flat-text ()
    (let ((nl (pm-nl)))
      (concatenate 'string
                   "@enabled" nl
                   "00000008 AABB" nl
                   "0000000A CCDD" nl)))
  (defun pm-oob-text ()
    (let ((nl (pm-nl)))
      (concatenate 'string
                   "@enabled" nl
                   "00000160 CAFE" nl
                   "00000300 BEEF" nl)))
  (defun pm-yml-text ()
    (let ((nl (pm-nl)))
      (concatenate 'string
                   "Version: 1.2" nl
                   "PPU-0123456789abcdef0123456789abcdef01234567:" nl
                   "  60 FPS:" nl
                   "    Enabled: true" nl
                   "    Patch:" nl
                   "      - [ be32, 0x00000010, 0x60000000, 0x11223344 ]" nl
                   "      - [ le16, 0x00000014, 0xBEEF ]" nl
                   "      - [ byte, 0x00000016, 0x7A ]" nl
                   "  Disabled Patch:" nl
                   "    Enabled: false" nl
                   "    Patch:" nl
                   "      - [ be32, 0x00000020, 0xDEADBEEF ]" nl)))
  (defun pm-pnach-text ()
    (let ((nl (pm-nl)))
      (concatenate 'string
                   "gametitle=Synthetic Test" nl
                   "// EE patches" nl
                   "patch=1,EE,20000020,word,CAFEBABE" nl
                   "patch=1,EE,00000024,short,1234" nl
                   "patch=1,EE,00000026,byte,AB" nl)))
  (defun pm-crc32-bytes (bytes)
    (let ((c #xFFFFFFFF))
      (dolist (b bytes (logxor c #xFFFFFFFF))
        (setq c (logxor c b))
        (dotimes (k 8)
          (setq c (if (= (logand c 1) 1)
                      (logxor (ash c -1) #xEDB88320)
                      (ash c -1)))))))
  (defun pm-bps-vlq (n)
    (let ((out nil) (v n))
      (loop
        (let ((x (logand v #x7F)))
          (setq v (ash v -7))
          (when (= v 0)
            (push (logior x #x80) out)
            (return (nreverse out)))
          (push x out)
          (setq v (1- v))))))
  (defun pm-le32-bytes (v)
    (list (logand v #xFF) (logand (ash v -8) #xFF)
          (logand (ash v -16) #xFF) (logand (ash v -24) #xFF)))
  (defun pm-bps-sample ()
    ;; Source (16 bytes): 10 11 12 13 14 15 16 17 18 19 1A 1B 1C 1D 1E 1F
    ;; Target (20 bytes):
    ;;   [0..3]   SourceRead 4  -> 10 11 12 13
    ;;   [4..7]   TargetRead 4  -> AA BB CC DD
    ;;   [8..11]  SourceCopy 4 (rel +12 -> src[12..15]) -> 1C 1D 1E 1F
    ;;   [12..19] TargetCopy 8 (rel +8 -> tgt[8..11] repeated twice via overlap) -> 1C 1D 1E 1F 1C 1D 1E 1F
    (let* ((src (loop for i from 0 below 16 collect (+ #x10 i)))
           (tgt (list #x10 #x11 #x12 #x13 #xAA #xBB #xCC #xDD
                      #x1C #x1D #x1E #x1F #x1C #x1D #x1E #x1F #x1C #x1D #x1E #x1F))
           (body (append (map 'list #'char-code "BPS1")
                         (pm-bps-vlq 16)         ; source size
                         (pm-bps-vlq 20)         ; target size
                         (pm-bps-vlq 0)          ; metadata size
                         (pm-bps-vlq (logior (ash (1- 4) 2) 0)) ; SourceRead 4
                         (pm-bps-vlq (logior (ash (1- 4) 2) 1)) ; TargetRead 4
                         (list #xAA #xBB #xCC #xDD)
                         (pm-bps-vlq (logior (ash (1- 4) 2) 2)) ; SourceCopy 4
                         (pm-bps-vlq (ash 12 1))                ; delta +12
                         (pm-bps-vlq (logior (ash (1- 8) 2) 3)) ; TargetCopy 8
                         (pm-bps-vlq (ash 8 1))                 ; delta +8
                         (pm-le32-bytes (pm-crc32-bytes src))
                         (pm-le32-bytes (pm-crc32-bytes tgt))))
           (pat-crc (pm-crc32-bytes body)))
      (append body (pm-le32-bytes pat-crc)))))

(defmacro pm-put-hex (ea hex)
  (let ((bytes (pm-hex-list hex)))
    `(progn
       ,@(loop for b in bytes for i from 0
               collect `(mem-write 8 (+ ,ea ,i) ,b))
       nil)))

(defmacro pm-hex-len (hex)
  (length (pm-hex-list hex)))

(defmacro pm-put-pchtxt (ea) `(put-literal ,ea ,(pm-pchtxt)))
(defmacro pm-pchtxt-len () (length (pm-pchtxt)))
(defmacro pm-put-flat (ea) `(put-literal ,ea ,(pm-flat-text)))
(defmacro pm-flat-len () (length (pm-flat-text)))
(defmacro pm-put-oob (ea) `(put-literal ,ea ,(pm-oob-text)))
(defmacro pm-oob-len () (length (pm-oob-text)))
(defmacro pm-put-yml (ea) `(put-literal ,ea ,(pm-yml-text)))
(defmacro pm-yml-len () (length (pm-yml-text)))
(defmacro pm-put-pnach (ea) `(put-literal ,ea ,(pm-pnach-text)))
(defmacro pm-pnach-len () (length (pm-pnach-text)))
(defmacro pm-put-bps (ea)
  (let ((bytes (pm-bps-sample)))
    `(progn ,@(loop for b in bytes for i from 0 collect `(mem-write 8 (+ ,ea ,i) ,b)) nil)))
(defmacro pm-bps-len () (length (pm-bps-sample)))

(defun pm-fill (ea n val)
  "set N bytes at EA to VAL"
  (declare (type u64 ea) (type u32 n val))
  (dotimes (i n) (mem-write 8 (+ ea i) val))
  nil)

(defun pm-range-eq (ea n val)
  "T when N bytes at EA are all VAL"
  (declare (type u64 ea) (type u32 n val))
  (let ((bad 0))
    (declare (type u32 bad))
    (dotimes (i n)
      (when (/= (mem-read 8 (+ ea i)) val) (setq bad 1)))
    (= bad 0)))

(defun pm-check (what ok)
  (host-write-string what)
  (if ok
      (host-write-string ": ok")
      (progn (setq *pm-fails* (+ *pm-fails* 1))
             (host-write-string ": WRONG")))
  (host-newline)
  nil)

(define-entry main "main" ()
  (stage-reset)
  (setq *pm-fails* 0)
  (dotimes (i 32) (setf (aref *pm-bid* i) 0))
  (let ((base (stage-alloc #x200)))
    (declare (type u64 base))
    ;; ---- IPS flat (header-skip 0): standard record, RLE record, EOF
    (let ((f (stage-alloc (pm-hex-len "504154434800001000041122334400002000000006AA454F46"))))
      (declare (type u32 f))
      (pm-put-hex f "504154434800001000041122334400002000000006AA454F46")
      (pm-fill base #x200 0)
      (let ((rc (patch-ips-apply f 25 base #x200 0)))
        (declare (type (signed-byte 32) rc))
        (pm-check "ips flat: rc" (= rc 0)))
      (pm-check "ips flat: standard record"
                (and (= (mem-read 8 (+ base #x10)) #x11)
                     (= (mem-read 8 (+ base #x11)) #x22)
                     (= (mem-read 8 (+ base #x12)) #x33)
                     (= (mem-read 8 (+ base #x13)) #x44)
                     (= (mem-read 8 (+ base #x14)) 0)))
      (pm-check "ips flat: RLE record"
                (and (pm-range-eq (+ base #x20) 6 #xAA)
                     (= (mem-read 8 (+ base #x26)) 0)))
      (pm-check "ips flat: header bytes untouched"
                (and (= (mem-read 8 base) 0)
                     (= (mem-read 8 (+ base #x0F)) 0)
                     (= (mem-read 8 (+ base #x1F)) 0))))

    ;; ---- IPS with header-skip 0x100: skipped header write, straddle, standard, RLE
    (let ((f (stage-alloc 41)))
      (declare (type u32 f))
      (pm-put-hex f "50415443480000400002DEAD0000FE00041122334400010400041F2003D500011000000003AA454F46")
      (pm-fill base #x200 0)
      (let ((rc (patch-ips-apply f 41 base #x200 #x100)))
        (declare (type (signed-byte 32) rc))
        (pm-check "ips header-skip: rc" (= rc 0)))
      (pm-check "ips header-skip: straddle record"
                (and (= (mem-read 8 base) #x33)
                     (= (mem-read 8 (+ base 1)) #x44)
                     (= (mem-read 8 (+ base 2)) 0)
                     (= (mem-read 8 (+ base 3)) 0)))
      (pm-check "ips header-skip: standard record"
                (and (= (mem-read 8 (+ base 4)) #x1F)
                     (= (mem-read 8 (+ base 5)) #x20)
                     (= (mem-read 8 (+ base 6)) #x03)
                     (= (mem-read 8 (+ base 7)) #xD5)))
      (pm-check "ips header-skip: RLE record"
                (and (pm-range-eq (+ base #x10) 3 #xAA)
                     (= (mem-read 8 (+ base #x13)) 0)))
      (pm-check "ips header-skip: header bytes untouched"
                (and (= (mem-read 8 (+ base #x40)) 0)
                     (= (mem-read 8 (+ base #x08)) 0))))

    ;; ---- IPS32 (standard record, RLE, EEOF) with header-skip 0x100 and 0
    (let ((f (stage-alloc 27)))
      (declare (type u32 f))
      (pm-put-hex f "4950533332000001200003A1B2C300000130000000045545454F46")
      (pm-fill base #x200 0)
      (let ((rc (patch-ips-apply f 27 base #x200 #x100)))
        (declare (type (signed-byte 32) rc))
        (pm-check "ips32 header-skip: rc" (= rc 0)))
      (pm-check "ips32 header-skip: standard record"
                (and (= (mem-read 8 (+ base #x20)) #xA1)
                     (= (mem-read 8 (+ base #x21)) #xB2)
                     (= (mem-read 8 (+ base #x22)) #xC3)
                     (= (mem-read 8 (+ base #x23)) 0)))
      (pm-check "ips32 header-skip: RLE record"
                (and (pm-range-eq (+ base #x30) 4 #x55)
                     (= (mem-read 8 (+ base #x34)) 0)))
      (pm-fill base #x200 0)
      (let ((rc (patch-ips-apply f 27 base #x200 0)))
        (declare (type (signed-byte 32) rc))
        (pm-check "ips32 flat: rc" (= rc 0)))
      (pm-check "ips32 flat: standard record"
                (and (= (mem-read 8 (+ base #x120)) #xA1)
                     (= (mem-read 8 (+ base #x121)) #xB2)
                     (= (mem-read 8 (+ base #x122)) #xC3)))
      (pm-check "ips32 flat: RLE record"
                (pm-range-eq (+ base #x130) 4 #x55)))

    ;; ---- IPS out-of-bounds: validation pass rejects before any earlier record is written
    (let ((f (stage-alloc 24)))
      (declare (type u32 f))
      (pm-put-hex f "50415443480000100002CAFE0001FF000401020304454F46")
      (pm-fill base #x200 0)
      (let ((rc (patch-ips-apply f 24 base #x200 0)))
        (declare (type (signed-byte 32) rc))
        (pm-check "ips OOB: rc" (= rc -1)))
      (pm-check "ips OOB: earlier record not written"
                (and (= (mem-read 8 (+ base #x10)) 0)
                     (= (mem-read 8 (+ base #x11)) 0)
                     (= (mem-read 8 (+ base #x1FF)) 0))))

    ;; ---- PCHTXT: build ID, @flags, @little/@big, @stop, strings, hex, @disabled
    (let ((f (stage-alloc (pm-pchtxt-len))))
      (declare (type u32 f))
      (pm-put-pchtxt f)
      (dotimes (i 32) (setf (aref *pm-bid* i) 0))
      (let ((r (pchtxt-build-id f (pm-pchtxt-len) *pm-bid*)))
        (declare (type (signed-byte 32) r))
        (pm-check "pchtxt: build ID found" (= r 1)))
      (pm-check "pchtxt: build ID bytes"
                (and (= (aref *pm-bid* 0) #x01)
                     (= (aref *pm-bid* 7) #xEF)
                     (= (aref *pm-bid* 8) 0)
                     (= (aref *pm-bid* 31) 0)))
      (pm-fill base #x200 0)
      (let ((rc (patch-pchtxt-apply f (pm-pchtxt-len) base #x200 #x100)))
        (declare (type (signed-byte 32) rc))
        (pm-check "pchtxt: rc" (= rc 0)))
      (pm-check "pchtxt: @disabled skipped"
                (and (= (mem-read 8 (+ base #x40)) 0)
                     (= (mem-read 8 (+ base #x41)) 0)
                     (= (mem-read 8 (+ base #x42)) 0)
                     (= (mem-read 8 (+ base #x43)) 0)))
      (pm-check "pchtxt: hex overwrite and offset_shift"
                (and (= (mem-read 8 (+ base #x50)) #x55)
                     (= (mem-read 8 (+ base #x51)) #x66)
                     (= (mem-read 8 (+ base #x52)) #x77)
                     (= (mem-read 8 (+ base #x53)) #x88)
                     (= (mem-read 8 (+ base #x54)) 0)))
      (pm-check "pchtxt: string escapes and negative offset_shift"
                (and (= (mem-read 8 (+ base #x60)) #x68)
                     (= (mem-read 8 (+ base #x61)) #x69)
                     (= (mem-read 8 (+ base #x62)) #x0A)
                     (= (mem-read 8 (+ base #x63)) 0)))
      (pm-check "pchtxt: @stop ignored trailing lines"
                (= (mem-read 8 (+ base #x50)) #x55)))

    ;; ---- PCHTXT build ID absent and flat header-skip 0 hex records
    (let ((f (stage-alloc (pm-flat-len))))
      (declare (type u32 f))
      (pm-put-flat f)
      (let ((r (pchtxt-build-id f (pm-flat-len) *pm-bid*)))
        (declare (type (signed-byte 32) r))
        (pm-check "pchtxt: build ID absent" (= r 0)))
      (pm-fill base #x200 0)
      (let ((rc (patch-pchtxt-apply f (pm-flat-len) base #x200 0)))
        (declare (type (signed-byte 32) rc))
        (pm-check "pchtxt flat: rc" (= rc 0)))
      (pm-check "pchtxt flat: hex records"
                (and (= (mem-read 8 (+ base 8)) #xAA)
                     (= (mem-read 8 (+ base 9)) #xBB)
                     (= (mem-read 8 (+ base 10)) #xCC)
                     (= (mem-read 8 (+ base 11)) #xDD)
                     (= (mem-read 8 (+ base 12)) 0))))

    ;; ---- PCHTXT out-of-bounds: validation rejects before an earlier record is written
    (let ((f (stage-alloc (pm-oob-len))))
      (declare (type u32 f))
      (pm-put-oob f)
      (pm-fill base #x200 0)
      (let ((rc (patch-pchtxt-apply f (pm-oob-len) base #x200 #x100)))
        (declare (type (signed-byte 32) rc))
        (pm-check "pchtxt OOB: rc" (= rc -1)))
      (pm-check "pchtxt OOB: earlier record not written"
                (and (= (mem-read 8 (+ base #x60)) 0)
                     (= (mem-read 8 (+ base #x61)) 0))))

    ;; ---- Patch hash: 0 when unpatched, non-zero after patch, distinct per patch
    (patch-hash-reset)
    (pm-check "patch hash: reset is 0" (= *patch-hash* 0))
    (pm-fill base #x200 0)
    (let ((nm (stage-alloc 16)))
      (declare (type u32 nm))
      (put-literal nm "rec.test")
      (patch-records-reset)
      (patch-record-add-be #x10 4 #x12345678 1 #x00000000)
      (patch-record-add-le #x14 2 #xABCD 0 0)
      (let ((rc (patch-records-apply base #x200 0 nm 8)))
        (declare (type (signed-byte 32) rc))
        (pm-check "records: rc" (= rc 2)))
      (pm-check "records: BE and LE written"
                (and (= (mem-read 8 (+ base #x10)) #x12)
                     (= (mem-read 8 (+ base #x13)) #x78)
                     (= (mem-read 8 (+ base #x14)) #xCD)
                     (= (mem-read 8 (+ base #x15)) #xAB)))
      (let ((h1 *patch-hash*))
        (declare (type u64 h1))
        (pm-check "patch hash: non-zero after records" (/= h1 0))
        ;; Expected-before mismatch on 2nd record refuses atomically (1st record not written)
        (patch-records-reset)
        (patch-record-add-be #x20 2 #x9999 0 0)
        (patch-record-add-be #x10 4 #x00000000 1 #xDEADBEEF)
        (let ((rc (patch-records-apply base #x200 0 nm 8)))
          (declare (type (signed-byte 32) rc))
          (pm-check "records expect mismatch: rc" (= rc -1)))
        (pm-check "records expect mismatch: atomic"
                  (and (= (mem-read 8 (+ base #x20)) 0)
                       (= (mem-read 8 (+ base #x21)) 0)))
        (pm-check "patch hash: unchanged on refusal" (= *patch-hash* h1))))

    ;; ---- BPS1: SourceRead, TargetRead, SourceCopy, TargetCopy, CRC checks & refusal
    (let ((f (stage-alloc (pm-bps-len)))
          (nm (stage-alloc 16)))
      (declare (type u32 f nm))
      (pm-put-bps f)
      (put-literal nm "test.bps")
      (pm-fill base #x40 0)
      (dotimes (i 16) (mem-write 8 (+ base i) (+ #x10 i)))
      (patch-hash-reset)
      (let ((rc (patch-bps-apply f (pm-bps-len) base 16 #x40 nm 8)))
        (declare (type (signed-byte 32) rc))
        (pm-check "bps: rc (new size)" (= rc 20)))
      (pm-check "bps: decoded bytes"
                (and (= (mem-read 8 (+ base 0)) #x10)
                     (= (mem-read 8 (+ base 4)) #xAA)
                     (= (mem-read 8 (+ base 7)) #xDD)
                     (= (mem-read 8 (+ base 8)) #x1C)
                     (= (mem-read 8 (+ base 11)) #x1F)
                     (= (mem-read 8 (+ base 12)) #x1C)
                     (= (mem-read 8 (+ base 19)) #x1F)))
      (pm-check "bps: hash updated" (/= *patch-hash* 0))
      ;; Source CRC mismatch refuses without touching base
      (pm-fill base #x40 #x55)
      (let ((rc (patch-bps-apply f (pm-bps-len) base 16 #x40 nm 8)))
        (declare (type (signed-byte 32) rc))
        (pm-check "bps source CRC mismatch: rc" (= rc -1)))
      (pm-check "bps source CRC mismatch: untouched" (pm-range-eq base 16 #x55)))

    ;; ---- PS3 patch.yml: hash match, enabled/disabled, expected-before, hash mismatch refusal
    (let ((f (stage-alloc (pm-yml-len)))
          (nm (stage-alloc 16))
          (hid (stage-alloc 44))
          (bad (stage-alloc 44)))
      (declare (type u32 f nm hid bad))
      (pm-put-yml f)
      (put-literal nm "patch.yml")
      (put-literal hid "PPU-0123456789abcdef0123456789abcdef01234567")
      (put-literal bad "PPU-ffffffffffffffffffffffffffffffffffffffff")
      (pm-fill base #x40 0)
      (mem-write 8 (+ base #x10) #x11)
      (mem-write 8 (+ base #x11) #x22)
      (mem-write 8 (+ base #x12) #x33)
      (mem-write 8 (+ base #x13) #x44)
      (let ((rc (patch-yml-apply f (pm-yml-len) hid 44 base #x40 nm 9)))
        (declare (type (signed-byte 32) rc))
        (pm-check "yml: rc" (= rc 3)))
      (pm-check "yml: applied enabled records"
                (and (= (mem-read 8 (+ base #x10)) #x60)
                     (= (mem-read 8 (+ base #x13)) #x00)
                     (= (mem-read 8 (+ base #x14)) #xEF)
                     (= (mem-read 8 (+ base #x15)) #xBE)
                     (= (mem-read 8 (+ base #x16)) #x7A)))
      (pm-check "yml: disabled skipped" (= (mem-read 8 (+ base #x20)) 0))
      ;; Wrong PPU hash refused
      (pm-fill base #x40 0)
      (let ((rc (patch-yml-apply f (pm-yml-len) bad 44 base #x40 nm 9)))
        (declare (type (signed-byte 32) rc))
        (pm-check "yml hash mismatch: rc" (= rc -1)))
      (pm-check "yml hash mismatch: untouched" (pm-range-eq base #x40 0)))

    ;; ---- PS2 .pnach: EE word/short/byte via auto-detect dispatcher
    (let ((f (stage-alloc (pm-pnach-len)))
          (nm (stage-alloc 16)))
      (declare (type u32 f nm))
      (pm-put-pnach f)
      (put-literal nm "test.pnach")
      (pm-fill base #x40 0)
      (let ((rc (patch-apply-staged f (pm-pnach-len) base #x40 #x40 0 0 0 nm 10)))
        (declare (type (signed-byte 32) rc))
        (pm-check "pnach staged: rc" (= rc 0)))
      (pm-check "pnach staged: bytes"
                (and (= (mem-read 8 (+ base #x20)) #xBE)
                     (= (mem-read 8 (+ base #x21)) #xBA)
                     (= (mem-read 8 (+ base #x22)) #xFE)
                     (= (mem-read 8 (+ base #x23)) #xCA)
                     (= (mem-read 8 (+ base #x24)) #x34)
                     (= (mem-read 8 (+ base #x25)) #x12)
                     (= (mem-read 8 (+ base #x26)) #xAB))))

    ;; ---- Regression: BPS1 tgt-size >= stage-size (0x100000000 wraps u32 stage-alloc) and patch-record-add u32 len overflow
    (let ((p (stage-alloc 32))
          (nm (stage-alloc 16)))
      (declare (type u32 p nm))
      (put-literal nm "wrap.bps")
      ;; BPS1 header: magic (4) + src-size=#x40 (1: #xC0) + tgt-size=#x100000000 (5: 00 7F 7E 7E 8E) + meta=0 (1: #x80) + 12B footer = 23 bytes
      (mem-write 8 (+ p 0) 66) (mem-write 8 (+ p 1) 80) (mem-write 8 (+ p 2) 83) (mem-write 8 (+ p 3) 49)
      (mem-write 8 (+ p 4) #xC0)
      (mem-write 8 (+ p 5) #x00) (mem-write 8 (+ p 6) #x7F) (mem-write 8 (+ p 7) #x7E)
      (mem-write 8 (+ p 8) #x7E) (mem-write 8 (+ p 9) #x8E)
      (mem-write 8 (+ p 10) #x80)
      (dotimes (i 8) (mem-write 8 (+ p 11 i) 0))
      (let ((pcrc (crc32 p 19)))
        (declare (type u32 pcrc))
        (mem-write 8 (+ p 19) (logand pcrc #xFF))
        (mem-write 8 (+ p 20) (logand (ash pcrc -8) #xFF))
        (mem-write 8 (+ p 21) (logand (ash pcrc -16) #xFF))
        (mem-write 8 (+ p 22) (logand (ash pcrc -24) #xFF)))
      (let ((rc (patch-bps-apply p 23 base #x40 #x100000000 nm 8)))
        (declare (type (signed-byte 32) rc))
        (pm-check "bps 4GiB tgt-size wrap refused" (= rc -1))))
    (patch-records-reset)
    (let ((rc (patch-record-add 0 #x80000001 0 1 0)))
      (declare (type (signed-byte 32) rc))
      (pm-check "record-add u32 len*2 overflow refused" (= rc -1))))

  (if (= *pm-fails* 0)
      (host-write-string "lib_patch: 0 failures")
      (progn
        (host-write-string "lib_patch: ")
        (host-write-udec *pm-fails*)
        (host-write-string " failures")))
  (host-newline))
