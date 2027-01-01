;;;; cliasm.lisp - a small assembler of managed PE images (ECMA-335 Partition II), for the tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The tests make their own images: nothing here comes from a compiler or an SDK. The tables' columns and the coded
;;;; indexes are src/lib/cli.lisp's declarations, so a row is given by its columns' names and the widths follow from
;;;; the rows' counts, as II.24.2.6 says.
;;;;
;;;;   (ca-reset [:wide t])              a new image; :wide, every heap index has 4 bytes
;;;;   (ca-row 'typedef :name "P" ...)   a row, its columns by name, one not given 0 -> its number. A string column takes
;;;;                                     a string, a blob a list of bytes, a coded index (TABLE ROW), a GUID 16 bytes
;;;;   (ca-rows 'typedef)                the rows there are; (ca-tok 'typedef row) a token
;;;;   (ca-body bytes :stack n :locals token :init t :eh clauses)  a method body -> its RVA (:tiny t, the tiny header)
;;;;   (ca-data bytes [align])           bytes of the image -> their RVA
;;;;   (ca-us "text")                    a #US string -> its token (70h)
;;;;   (ca-file :pe32 t :flags n :entry token :dll t :machine m :fixups (rva size))  the file's bytes
;;;;   (ca-put path bytes)               a host file of the evaluation
;;;;
;;;; The image: headers of 200h bytes, one section .text at RVA 1000h and file offset 200h that holds the CLI header,
;;;; the bodies and the data as they come, then the metadata ([PECOFF]; [ECMA-335] II.25).

(in-package :os.win32)

(defconstant +ca-rva+ #x1000)
(defconstant +ca-raw+ #x200)
(defconstant +ca-base+ #x400000)

(defvar *ca-rows* nil "(table-number . rows, the last first) each")
(defvar *ca-strs* nil "the #Strings bytes, reversed")
(defvar *ca-str-n* 0)
(defvar *ca-str-at* nil "(string . offset)")
(defvar *ca-blobs* nil)
(defvar *ca-blob-n* 0)
(defvar *ca-uss* nil)
(defvar *ca-us-n* 0)
(defvar *ca-guids* nil)
(defvar *ca-guid-n* 0)
(defvar *ca-text* nil "the section's bytes, reversed")
(defvar *ca-text-n* 0)
(defvar *ca-wide* nil)

(defun ca-le (v n) (loop for i below n collect (ldb (byte 8 (* 8 i)) v)))

(defun ca-packed (n)
  "II.23.2: a compressed unsigned integer, the high byte first"
  (cond ((< n #x80) (list n))
        ((< n #x4000) (list (logior #x80 (ash n -8)) (logand n #xFF)))
        (t (list (logior #xC0 (ash n -24)) (logand (ash n -16) #xFF) (logand (ash n -8) #xFF) (logand n #xFF)))))

(defun ca-ascii (s) (map 'list #'char-code s))

(defun ca-data (bytes &optional (align 4))
  (loop until (= (mod *ca-text-n* align) 0) do (push 0 *ca-text*) (incf *ca-text-n*))
  (let ((rva (+ +ca-rva+ *ca-text-n*)))
    (dolist (b bytes) (push b *ca-text*))
    (incf *ca-text-n* (length bytes))
    rva))

(defun ca-reset (&key wide)
  (setq *ca-rows* nil *ca-strs* (list 0) *ca-str-n* 1 *ca-str-at* nil *ca-blobs* (list 0) *ca-blob-n* 1
        *ca-uss* (list 0) *ca-us-n* 1 *ca-guids* nil *ca-guid-n* 0 *ca-text* nil *ca-text-n* 0 *ca-wide* wide)
  (ca-data (make-list 72 :initial-element 0))           ; the CLI header's place
  nil)

(defun ca-str (s)
  (if (equal s "")
      0
      (let ((old (assoc s *ca-str-at* :test #'equal)))
        (if old
            (cdr old)
            (let ((at *ca-str-n*))
              (dolist (b (ca-ascii s)) (push b *ca-strs*))
              (push 0 *ca-strs*)
              (incf *ca-str-n* (+ (length s) 1))
              (push (cons s at) *ca-str-at*)
              at)))))

(defun ca-blob (bytes)
  (let ((at *ca-blob-n*) (all (append (ca-packed (length bytes)) bytes)))
    (dolist (b all) (push b *ca-blobs*))
    (incf *ca-blob-n* (length all))
    at))

(defun ca-us (s)
  "II.24.2.4: the bytes' count, UTF-16, and a last byte, 1 when a character needs more than plain handling"
  (let* ((at *ca-us-n*)
         (body (append (loop for c across s append (ca-le (char-code c) 2))
                       (list (if (every (lambda (c) (<= 32 (char-code c) 126)) s) 0 1))))
         (all (append (ca-packed (length body)) body)))
    (dolist (b all) (push b *ca-uss*))
    (incf *ca-us-n* (length all))
    (logior #x70000000 at)))

(defun ca-guid (bytes)
  (dolist (b bytes) (push b *ca-guids*))
  (incf *ca-guid-n*))

(defun ca-tok (table row) (logior (ash (lib::cli-table-number table) 24) row))

(defun ca-rows (table) (length (cdr (assoc (lib::cli-table-number table) *ca-rows*))))

(defun ca-coded (name v)
  "the value of the coded index NAME for V, (TABLE ROW) or 0"
  (if (consp v)
      (let* ((c (lib::cli-coded name))
             (tag (position-if (lambda (x) (and x (lib::cli-sym= x (first v)))) (cddr c))))
        (unless tag (error "cliasm: ~S has no table ~S" name (first v)))
        (logior (ash (second v) (second c)) tag))
      v))

(defun ca-row (table &rest columns)
  (let* ((tb (lib::cli-table table)) (n (first tb)) (e (assoc n *ca-rows*)) (row nil))
    (loop for (k) on columns by #'cddr
          do (unless (find k (cddr tb) :key #'first :test #'lib::cli-sym=) (error "cliasm: ~S has no column ~S" table k)))
    (dolist (c (cddr tb))
      (let ((v (loop for (k x) on columns by #'cddr when (lib::cli-sym= k (first c)) return x)) (type (second c)))
        (push (cond ((null v) 0)
                    ((stringp v) (ca-str v))
                    ((eq type :blob) (if (listp v) (ca-blob v) v))
                    ((eq type :guid) (if (listp v) (ca-guid v) v))
                    ((and (consp type) (eq (first type) :coded)) (ca-coded (second type) v))
                    (t v))
              row)))
    (unless e (setq e (list n)) (push e *ca-rows*))
    (push (nreverse row) (cdr e))
    (length (cdr e))))

(defun ca-body (code &key (stack 8) (locals 0) init eh tiny)
  "II.25.4; EH: (flags try-offset try-length handler-offset handler-length token) each, written in the fat form"
  (if tiny
      (ca-data (cons (logior 2 (ash (length code) 2)) code) 1)
      (let ((rva (ca-data (append (ca-le (logior #x3003 (if init #x10 0) (if eh 8 0)) 2) (ca-le stack 2)
                                  (ca-le (length code) 4) (ca-le locals 4) code))))
        (when eh
          (ca-data (append (list #x41) (ca-le (+ 4 (* 24 (length eh))) 3)
                           (loop for c in eh append (loop for w in c append (ca-le w 4))))))
        rva)))

;;; ---- the metadata -----------------------------------------------------------------------------------

(defun ca-count (number) (length (cdr (assoc number *ca-rows*))))

(defun ca-width (type)
  "II.24.2.6, from the rows there are"
  (flet ((idx (n limit) (if (< n limit) 2 4)))
    (cond ((eq type :u16) 2)
          ((eq type :u32) 4)
          ((member type '(:str :guid :blob)) (if *ca-wide* 4 2))
          ((eq (first type) :coded)
           (let ((c (lib::cli-coded (second type))))
             (idx (loop for x in (cddr c) maximize (if x (ca-count (lib::cli-table-number x)) 0)) (ash 1 (- 16 (second c))))))
          (t (let* ((n (lib::cli-table-number (second type)))
                    (p (and (eq (first type) :list) (member n '(4 6 8 #x14 #x17)) (> (ca-count (- n 1)) 0))))
               (idx (ca-count (if p (- n 1) n)) #x10000))))))

(defun ca-tables ()
  (let ((used (sort (mapcar #'car *ca-rows*) #'<)))
    (append (ca-le 0 4) (list 2 0 (if *ca-wide* 7 0) 1)
            (ca-le (loop for n in used sum (ash 1 n)) 8)
            (ca-le 0 8)                                  ; no table is said to be sorted: the rows are in the test's order
            (loop for n in used append (ca-le (ca-count n) 4))
            (loop for n in used
                  for cols = (cddr (find n lib::*cli-tables* :key #'first))
                  append (loop for row in (reverse (cdr (assoc n *ca-rows*)))
                               append (loop for v in row for c in cols append (ca-le v (ca-width (second c)))))))))

(defun ca-pad (bytes) (append bytes (make-list (mod (- (length bytes)) 4) :initial-element 0)))

(defun ca-metadata (&key (tables "#~"))
  (let* ((version (ca-pad (append (ca-ascii "v4.0.30319") '(0))))
         (streams (remove nil (list (cons tables (ca-pad (ca-tables)))
                                    ;; the heap ends at its last NUL, padded with more of them
                                    (cons "#Strings" (ca-pad (reverse *ca-strs*)))
                                    (cons "#US" (ca-pad (reverse *ca-uss*)))
                                    (when *ca-guids* (cons "#GUID" (reverse *ca-guids*)))
                                    (cons "#Blob" (ca-pad (reverse *ca-blobs*))))))
         (names (mapcar (lambda (s) (ca-pad (append (ca-ascii (car s)) '(0)))) streams))
         (at (+ 20 (length version) (loop for n in names sum (+ 8 (length n))))))
    (append (ca-le #x424A5342 4) (ca-le 1 2) (ca-le 1 2) (ca-le 0 4) (ca-le (length version) 4) version
            (ca-le 0 2) (ca-le (length streams) 2)
            (loop for s in streams for n in names
                  append (append (ca-le at 4) (ca-le (length (cdr s)) 4) n)
                  do (incf at (length (cdr s))))
            (loop for s in streams append (cdr s)))))

;;; ---- the file ---------------------------------------------------------------------------------------

(defun ca-set (v at bytes) (loop for b in bytes for i from at do (setf (aref v i) b)))

(defun ca-file (&key pe32 (flags 1) (entry 0) dll (machine (if pe32 #x14C #x8664)) (fixups '(0 0)) (tables "#~"))
  "the image's file, a vector of bytes; the CLI header's flags (ILONLY 1) and entry token"
  (let* ((md (ca-metadata :tables tables)) (md-rva (ca-data md)) (text (reverse *ca-text*)) (n (length text))
         (raw (* #x200 (ceiling n #x200))) (osize (if pe32 224 240)) (o (+ #x40 24))
         (v (make-array (+ +ca-raw+ raw) :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((w (at val bytes) (ca-set v at (ca-le val bytes))))
      (ca-set v 0 (ca-ascii "MZ"))
      (w #x3C #x40 4)
      (ca-set v #x40 (ca-ascii "PE"))
      (w #x44 machine 2) (w #x46 1 2) (w #x54 osize 2)
      ;; EXECUTABLE_IMAGE, LARGE_ADDRESS_AWARE, DLL
      (w #x56 (logior 2 #x20 (if dll #x2000 0)) 2)
      (w o (if pe32 #x10B #x20B) 2)
      (w (+ o 4) raw 4)                                  ; SizeOfCode
      (w (+ o 20) +ca-rva+ 4)                            ; BaseOfCode
      (w (+ o (if pe32 28 24)) +ca-base+ (if pe32 4 8))
      (w (+ o 32) #x1000 4) (w (+ o 36) #x200 4)         ; the section and file alignments
      (w (+ o 40) 4 2) (w (+ o 48) 6 2)                  ; the system and subsystem versions
      (w (+ o 56) (+ +ca-rva+ (* #x1000 (ceiling n #x1000))) 4)
      (w (+ o 60) +ca-raw+ 4) (w (+ o 68) 3 2)           ; SizeOfHeaders; the console subsystem
      (loop for s in '(#x100000 #x1000 #x100000 #x1000) for i from 0
            do (w (+ o 72 (* i (if pe32 4 8))) s (if pe32 4 8)))
      (w (+ o (if pe32 92 108)) 16 4)
      (w (+ o (if pe32 96 112) (* 8 14)) +ca-rva+ 4) (w (+ o (if pe32 96 112) (* 8 14) 4) 72 4)
      (let ((s (+ o osize)))
        (ca-set v s (ca-ascii ".text"))
        (w (+ s 8) n 4) (w (+ s 12) +ca-rva+ 4) (w (+ s 16) raw 4) (w (+ s 20) +ca-raw+ 4)
        (w (+ s 36) #xE0000020 4))                       ; code, read, write (the fixups' slots) and execute
      (ca-set v +ca-raw+ text)
      (let ((c +ca-raw+))
        (w c 72 4) (w (+ c 4) 2 2) (w (+ c 6) 5 2) (w (+ c 8) md-rva 4) (w (+ c 12) (length md) 4)
        (w (+ c 16) flags 4) (w (+ c 20) entry 4)
        (w (+ c 48) (first fixups) 4) (w (+ c 52) (second fixups) 4)))
    v))

(defun ca-map (v base)
  "the file V's headers and section in guest memory at BASE, as a loader maps them -> the image's size"
  (let ((n (- (length v) +ca-raw+)))
    (dotimes (i +ca-raw+) (mem-write 8 (+ base i) (aref v i)))
    (dotimes (i n) (mem-write 8 (+ base +ca-rva+ i) (aref v (+ +ca-raw+ i))))
    (+ +ca-rva+ n)))

(defun ca-put (path v)
  (ref-host-file-put path v))
