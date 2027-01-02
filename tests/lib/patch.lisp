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
                   "00000300 BEEF" nl))))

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
                     (= (mem-read 8 (+ base #x61)) 0)))))

  (if (= *pm-fails* 0)
      (host-write-string "lib_patch: 0 failures")
      (progn
        (host-write-string "lib_patch: ")
        (host-write-udec *pm-fails*)
        (host-write-string " failures")))
  (host-newline))
