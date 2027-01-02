;;;; kept.lisp - translations kept on disk: a guest's blocks as an earlier run of the same kit made them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest asks here before it translates a block, and hands over what it translated: each one through block.lisp's hooks
;;;; (REC-TRANSLATE-KEY, CONTEXT the block's key), and one declared with (define-rec-guest ... :kept CONTEXT). CONTEXT is a form, 64 bits: everything that decides a block's code beside its address and the guest's
;;;; words (a mode, a class of short blocks). The guest's :fetch tells every word it reads (REC-KEPT-WORD).
;;;;
;;;; A record is found by address and CONTEXT, and holds only where every word that its translation read is the same now:
;;;; the address is a hint, the words are the key. It has the words, the translation's results (emit.lisp,
;;;; DEFINE-REC-RESULTS: all of them, by that table alone) and the code, its link cells' addresses 0, and so each address
;;;; of an entry or of a place that the blocks use; a list says where those are and which one of *REC-ENTRY-TAB* it is
;;;; (REC-NOTE-ADDRESS), and the block taken gets this run's. The kit's digest and the host's part (REC-KEPT-HOST) pick the
;;;; files, so a record of another kit or another CPU is never read.
;;;;
;;;; Not kept, and counted: a block with another address of this process in its code (*REC-BLK-HOST-ADDR*), one whose flags were
;;;; decided by pages that another block's walk read (*REC-BLK-CFG-DEP-N*) or whose call's target was found in the program's
;;;; image (*REC-BLK-IMAGE*), one that a page fault looks into (fastmem's table), and one that read more words than
;;;; +REC-KEPT-READS+. In a build whose blocks count themselves (REC-HEAT-P) nothing is kept: this run's numbers are in
;;;; them. While a switch of the whole run is on that changes what is emitted (*REC-MODE-CHECK*, *REC-STACK-CHECK*,
;;;; *REC-CALL-HOOK-ON*), nothing is taken and nothing kept.
;;;;
;;;; The records lie in one array, in parts of 2 MB (+REC-KEPT-PART+), none across two parts. A full part goes to disk on a host thread of
;;;; its own, the last one when the run ends (REC-KEPT-SAVE): a run that is killed loses that one. A file has 64 parts at
;;;; most; the next run to find them all begins it anew with the later half (REC-KEPT-HALVE). The array only grows, so
;;;; a block is looked up with no lock once the disk was read (REC-KEPT-FIRST); records are added under the translation
;;;; lock.
;;;;
;;;; *REC-KEPT-ON* 2, the check: nothing is taken. Each block is translated, and held against the record that would have been
;;;; taken: a word, a context or an address that the record's key forgot shows there as a difference.

(in-package :rec)

(defconstant +rec-kept-part+ +rec-aot-cache-cap+ "the bytes of a part (host-blobcache-kit-get's buffer)")
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-kept-parts ()
    "64, 16 on a 32-bit host, which has fewer addresses to give. A host that says how much memory a program has gives all of
     an array at once: two parts are in what it reckons for the kit, and the code region's rest has the others"
    (let ((left (build-value :room-left)) (most (if (rec-i386-p) 16 64)))
      (if left (min most (+ 2 (floor left +rec-kept-part+))) most))))
(defconstant +rec-kept-parts+ (rec-kept-parts))
(defconstant +rec-kept-bytes+ (* +rec-kept-part+ +rec-kept-parts+))
(defconstant +rec-kept-index+ (ash 1 (rec-slot-bits)) "places of the index, as many as block.lisp's table has: twice the records it may hold")
(defconstant +rec-kept-places+ (if (fboundp 'dram-decorrelated-length) (dram-decorrelated-length +rec-kept-index+ 8) +rec-kept-index+)
  "the index's length, which is the table's (HOST-REC-TAG)")
(defconstant +rec-kept-reads+ 512 "words that one translation may read")
(defconstant +rec-kept-never+ (if (rec-heat-p) 1 0) "1: a build whose blocks count themselves")
(defconstant +rec-kept-magic+ #x5450454B "KEPT")
(defconstant +rec-kept-head+ 16 "a part's head: the magic, the results' digest, the file's generation, the part's bytes")
(defconstant +rec-kept-rec+ 32 "a record's head: its bytes, pc (8), context (8), words read, bytes of code, addresses in it")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-kept-digest (x)
    "32 bits that change with X as it prints"
    (let ((h 5381))
      (loop for c across (format nil "~S" x) do (setq h (mod (+ (* h 33) (char-code c)) 4294967296)))
      h)))

(defmacro rec-kept-version () "the format's: it changes with a row of DEFINE-REC-RESULTS" (rec-kept-digest *rec-results*))
(defmacro rec-kept-owner () "this recompiler among those of the kit, each in a package of its own"
  (rec-kept-digest (package-name (symbol-package 'rec-kept-owner))))

(declaim (type (simple-array u8 (#.+rec-kept-bytes+)) *rec-kept-at*) (type (simple-array u64 (#.+rec-kept-places+)) *rec-kept-index*)
         (type u32 *rec-kept-used* *rec-kept-n* *rec-kept-from* *rec-kept-dirty*
                   *rec-kept-gen* *rec-kept-most*)
         (type u8 *rec-kept-on*) (type (simple-array u32 (1)) *rec-kept-ready* *rec-kept-lock*)
         (type u64 *rec-kept-hits* *rec-kept-none* *rec-kept-other* *rec-kept-hosts* *rec-kept-callee* *rec-kept-faults* *rec-kept-long*
                   *rec-kept-full* *rec-kept-differ*))
(define-valloc :variables (*rec-kept-at* *rec-kept-index*))
(defparameter *rec-kept-at* (make-array +rec-kept-bytes+ :element-type 'u8 :initial-element 0) "the records, part after part")
(defparameter *rec-kept-index* (make-array +rec-kept-places+ :element-type 'u64 :initial-element 0)
  "where a record lies + 1, 0 none: from its address and context's home on")
(defparameter *rec-kept-used* 0 "the bytes used, the last part's end")
(defparameter *rec-kept-n* 0 "records in the index")
(defparameter *rec-kept-from* 0 "of these, from the disk")
(defparameter *rec-kept-dirty* 0 "records added since the last part was written")
(defparameter *rec-kept-gen* 0 "the file's generation: a part of another one is what an older file left behind")
(defparameter *rec-kept-most* +rec-kept-parts+ "the parts that a file may have (a test sets less)")
(defparameter *rec-kept-on* 0 "0: none is looked for, none kept (a machine says 1); 2: every block is translated, and held against its record")
(defparameter *rec-kept-ready* (make-array 1 :element-type 'u32 :initial-element 0) "1 once the disk was read")
(defparameter *rec-kept-lock* (make-array 1 :element-type 'u32 :initial-element 0)
  "held while the disk is read; no other lock is taken under it")
(defparameter *rec-kept-hits* 0 "blocks taken")
(defparameter *rec-kept-none* 0 "blocks with no record at their address and context")
(defparameter *rec-kept-other* 0 "blocks whose records were made from other words")
(defparameter *rec-kept-hosts* 0 "not kept: an address of this process in the code")
(defparameter *rec-kept-callee* 0 "not kept: decided by what is not among its words, as pages that another block's walk read")
(defparameter *rec-kept-faults* 0 "not kept: a page fault looks into the block")
(defparameter *rec-kept-long* 0 "not kept: too many words read")
(defparameter *rec-kept-full* 0 "not kept: no room")
(defparameter *rec-kept-differ* 0 "in the check: blocks that are not as their record says")

;; the translation going on, each host thread's own
(declaim (type u8 *rec-kept-state*) (type u32 *rec-kept-reads-n* *rec-kept-same*) (type u64 *rec-kept-pc* *rec-kept-ctx*)
         (type (simple-array u64 (256)) *rec-kept-seen*) (type (simple-array u32 (#.(* 2 +rec-kept-reads+))) *rec-kept-reads*))
(define-tls *rec-kept-state* *rec-kept-reads-n* *rec-kept-same* *rec-kept-pc* *rec-kept-ctx* *rec-kept-seen* *rec-kept-reads*)
(defparameter *rec-kept-state* 0 "1: a translation goes on whose words are noted")
(defparameter *rec-kept-reads-n* 0 "the words noted")
(defparameter *rec-kept-same* 0 "the check's record + 1, 0 none")
(defparameter *rec-kept-pc* 0)
(defparameter *rec-kept-ctx* 0)
(defparameter *rec-kept-seen* (make-array 256 :element-type 'u64 :initial-element 0)
  "an address + 1 noted already, by its low bits: most words are read more than once")
(defparameter *rec-kept-reads* (make-array (* 2 +rec-kept-reads+) :element-type 'u32 :initial-element 0)
  "each word noted: its distance from the block's start, the word")

(defun rec-kept-get32 (p)
  (declare (type u32 p))
  (logior (the u32 (aref *rec-kept-at* p)) (ash (the u32 (aref *rec-kept-at* (+ p 1))) 8)
          (ash (the u32 (aref *rec-kept-at* (+ p 2))) 16) (ash (the u32 (aref *rec-kept-at* (+ p 3))) 24)))

(defun rec-kept-get64 (p)
  (declare (type u32 p))
  (logior (the u64 (rec-kept-get32 p)) (ash (the u64 (rec-kept-get32 (+ p 4))) 32)))

(defun rec-kept-put32 (p v)
  (declare (type u32 p v))
  (setf (aref *rec-kept-at* p) (wrap 8 v) (aref *rec-kept-at* (+ p 1)) (wrap 8 (ash v -8))
        (aref *rec-kept-at* (+ p 2)) (wrap 8 (ash v -16)) (aref *rec-kept-at* (+ p 3)) (wrap 8 (ash v -24)))
  nil)

(defun rec-kept-put64 (p v)
  (declare (type u32 p) (type u64 v))
  (rec-kept-put32 p (wrap 32 v))
  (rec-kept-put32 (+ p 4) (wrap 32 (ash v -32))))

(defmacro rec-results-bytes ()
  (loop for (nil type) in *rec-results* sum (if (eq type 'u64) 8 4)))

(defmacro rec-results-put (p)
  "every result of the block just translated into the record at P"
  `(progn ,@(loop with at = 0 for (name type) in *rec-results*
                  collect (if (eq type 'u64) `(rec-kept-put64 (+ ,p ,at) ,name) `(rec-kept-put32 (+ ,p ,at) (the u32 ,name)))
                  do (incf at (if (eq type 'u64) 8 4)))))

(defmacro rec-results-get (p)
  "every result from the record at P, as its translation left it"
  `(setq ,@(loop with at = 0 for (name type) in *rec-results*
                 append (list name (ecase type
                                     (u64 `(rec-kept-get64 (+ ,p ,at)))
                                     (u32 `(rec-kept-get32 (+ ,p ,at)))
                                     (u8 `(wrap 8 (rec-kept-get32 (+ ,p ,at))))))
                 do (incf at (if (eq type 'u64) 8 4)))))

(declaim (notinline rec-kept-run))
(defun rec-kept-run ()
  "what the run's options decide in the code of every block, 0 by default (DEFINE-REC-COSTED-STEP :each)"
  0)

(declaim (type u64 *rec-kept-patch-hash*))
(defparameter *rec-kept-patch-hash* 0
  "64-bit hash of applied patches (0 when unpatched), mixed into rec-kept-host")

(defun rec-kept-host ()
  "the files' key: this recompiler, and what of the host, of this run's memory and of its options decides the code of
   every block"
  (logxor (the u64 (rec-kept-owner)) (the u64 (wrap 64 (* *rec-host-features* #x9E3779B97F4A7C15))) (ash (the u64 (rec-aot-cache-flags)) 56)
          (the u64 (wrap 64 (* (the u64 (rec-kept-run)) #xC2B2AE3D27D4EB4F)))
          (the u64 (wrap 64 (* *rec-kept-patch-hash* #x517CC1B727220A95)))))

(defun rec-kept-home (pc ctx)
  "a record's first place in the index"
  (declare (type u64 pc ctx))
  (wrap 32 (ash (wrap 64 (* (logxor pc (wrap 64 (* ctx #xC2B2AE3D27D4EB4F))) #x9E3779B97F4A7C15)) (- (rec-slot-bits) 64))))

(defun rec-kept-enter (at)
  "the record at AT into the index, after every byte of it is there; not when the index is half full"
  (declare (type u32 at))
  (when (>= *rec-kept-n* (ash +rec-kept-index+ -1)) (return-from rec-kept-enter nil))
  (let ((h (rec-kept-home (rec-kept-get64 (+ at 4)) (rec-kept-get64 (+ at 12)))))
    (declare (type u32 h))
    (loop
      (when (= (aref *rec-kept-index* h) 0) (return))
      (setq h (logand (+ h 1) (- +rec-kept-index+ 1))))
    (host-rec-tag-set *rec-kept-index* h (the u64 (+ at 1)))
    (setq *rec-kept-n* (+ *rec-kept-n* 1)))
  nil)

(declaim (type (simple-array u8 (#.+rec-aot-cache-cap+)) *rec-kept-buf*))
(defparameter *rec-kept-buf* (make-array +rec-aot-cache-cap+ :element-type '(unsigned-byte 8) :initial-element 0)
  "a part on its way from the disk")
(define-valloc :variables (*rec-kept-buf*))

(defun rec-kept-part-enter (part)
  "PART's records into the index, their lengths followed and never trusted; they end where it goes on"
  (declare (type u32 part))
  (let* ((base (* part +rec-kept-part+)) (p (+ base +rec-kept-head+)) (end (+ base (rec-kept-get32 (+ base 12)))))
    (declare (type u32 base p end))
    (loop
      (when (< (- end p) (+ +rec-kept-rec+ (rec-results-bytes))) (return))
      (let ((n (rec-kept-get32 p)) (reads (rec-kept-get32 (+ p 20))) (code (rec-kept-get32 (+ p 24))) (places (rec-kept-get32 (+ p 28))))
        (declare (type u32 n reads code places))
        (when (or (> n (- end p)) (not (<= 1 reads +rec-kept-reads+)) (not (<= 1 code +rec-aot-code-max+))
                  (> places +rec-places+) (/= n (+ +rec-kept-rec+ (rec-results-bytes) (* 8 reads) code (* 8 places))))
          (return))
        (rec-kept-enter p)
        (setq p (+ p n))))
    (setq *rec-kept-used* p))
  nil)

(defun rec-kept-part-in (part got)
  "the GOT bytes of *REC-KEPT-BUF* as PART -> is it one, of this format and the file's generation, as long as it says?"
  (declare (type u32 part got))
  (when (or (< got +rec-kept-head+) (> got +rec-kept-part+)) (return-from rec-kept-part-in nil))
  (let ((base (* part +rec-kept-part+)))
    (declare (type u32 base))
    (dotimes (i got) (setf (aref *rec-kept-at* (+ base i)) (aref *rec-kept-buf* i)))
    (when (or (/= (rec-kept-get32 base) +rec-kept-magic+) (/= (rec-kept-get32 (+ base 4)) (rec-kept-version))
              (/= (rec-kept-get32 (+ base 12)) got) (and (> part 0) (/= (rec-kept-get32 (+ base 8)) *rec-kept-gen*)))
      (return-from rec-kept-part-in nil))
    (setq *rec-kept-gen* (rec-kept-get32 (+ base 8))))
  (rec-kept-part-enter part)
  t)

(defun rec-kept-part-head (part end)
  "PART's head, its records up to END"
  (declare (type u32 part end))
  (let ((base (* part +rec-kept-part+)))
    (declare (type u32 base))
    (rec-kept-put32 base +rec-kept-magic+)
    (rec-kept-put32 (+ base 4) (rec-kept-version))
    (rec-kept-put32 (+ base 8) *rec-kept-gen*)
    (rec-kept-put32 (+ base 12) (- end base))))

(defhost host-blobcache-kit-put-beside ((kit u64) (key-lo u64) (key-hi u64)
                                        (src (simple-array u8 (#.+rec-kept-bytes+))) (at u32) (len u32)) s32
  (declare (ignore kit key-lo key-hi src at len))
  0)
(host-does :blobcache host-blobcache-kit-put-beside)

(declaim (notinline rec-kept-part-out)) ; a test redefines it: nothing of it goes to the disk
(defun rec-kept-part-out (part)
  "PART, as long as its head says, to the disk, on a host thread of its own -> is it on its way?"
  (declare (type u32 part))
  (let ((base (* part +rec-kept-part+)))
    (declare (type u32 base))
    (> (host-blobcache-kit-put-beside (rec-aot-disk-kit) (rec-kept-host) (the u64 part) *rec-kept-at* base
                                      (rec-kept-get32 (+ base 12)))
       0)))

(defun rec-kept-halve ()
  "a file with no part left: the older half of it goes, the other one begins a file of the next generation"
  (let ((half (ash *rec-kept-most* -1)))
    (declare (type u32 half))
    (dotimes (i +rec-kept-index+) (setf (aref *rec-kept-index* i) 0))
    (setq *rec-kept-n* 0 *rec-kept-gen* (wrap 32 (+ *rec-kept-gen* 1)))
    (dotimes (k half)
      (let* ((to (* k +rec-kept-part+)) (from (+ to (* half +rec-kept-part+))))
        (declare (type u32 to from))
        (dotimes (i (min +rec-kept-part+ (rec-kept-get32 (+ from 12))))
          (setf (aref *rec-kept-at* (+ to i)) (aref *rec-kept-at* (+ from i))))
        (rec-kept-part-enter k)
        (rec-kept-part-head k *rec-kept-used*))))
  nil)

(defun rec-kept-part-now ()
  "the part that the next record goes to, which may be full to its last byte"
  (floor (- *rec-kept-used* 1) +rec-kept-part+))

(defun rec-kept-load ()
  "every part that the disk has, until one is missing or is not whole: its records' lengths are followed, never trusted"
  (setq *rec-kept-used* +rec-kept-head+)
  (let ((part 0))
    (declare (type u32 part))
    (loop
      (when (>= part *rec-kept-most*)
        (rec-kept-halve)
        (setq part (ash *rec-kept-most* -1))
        (dotimes (k part) (rec-kept-part-out k))
        (return))
      (let ((got (host-blobcache-kit-get (rec-aot-disk-kit) (rec-kept-host) (the u64 part) *rec-kept-buf* +rec-aot-cache-cap+)))
        (declare (type s32 got))
        (when (or (<= got 0) (not (rec-kept-part-in part (the u32 got)))) (return))
        (setq part (+ part 1))))
    ;; the last part goes on where it ended
    (setq *rec-kept-from* *rec-kept-n* *rec-kept-dirty* 0))
  nil)

(defun rec-kept-first ()
  "the disk is read once, by the first thread that translates; the others wait for it. Some guests translate outside the
   translation lock, so this has a lock of its own"
  (when (= (host-rec-entry-flag-load *rec-kept-ready*) 0)
    (host-rec-entry-lock *rec-kept-lock*)
    (when (= (host-rec-entry-flag-load *rec-kept-ready*) 0)
      (rec-kept-load)
      (host-rec-entry-flag-store *rec-kept-ready* 1))
    (host-rec-entry-unlock *rec-kept-lock*))
  nil)

(defun rec-kept-save ()
  "the last part to the disk, as the run ends"
  (rec-lock)
  (when (> *rec-kept-dirty* 0)
    (let ((part (rec-kept-part-now)))
      (declare (type u32 part))
      (rec-kept-part-head part *rec-kept-used*)
      (rec-kept-part-out part))
    (setq *rec-kept-dirty* 0))
  (host-rec-unlock)
  nil)

(defun rec-kept-word (at word)
  "a translation found WORD at AT: noted while one goes on. A record's words have 32 bits: a block with a longer one is
   not kept"
  (declare (type u64 at word))
  (when (= *rec-kept-state* 1)
    (if (= (ash word -32) 0)
        (rec-kept-note-word at (wrap 32 word))
        (setq *rec-kept-reads-n* (+ +rec-kept-reads+ 1))))
  nil)

(defun rec-kept-note-word (a w)
  (declare (type u64 a) (type u32 w))
  (let ((h (wrap 32 (logand (ash a -1) 255))))
    (declare (type u32 h))
    (unless (= (aref *rec-kept-seen* h) (wrap 64 (+ a 1)))
      (setf (aref *rec-kept-seen* h) (wrap 64 (+ a 1)))
      ;; a word too far away for a distance of 32 bits: none such is kept
      (unless (= (sext 32 (wrap 32 (- a *rec-kept-pc*))) (sext 64 (wrap 64 (- a *rec-kept-pc*))))
        (setq *rec-kept-reads-n* +rec-kept-reads+))
      (when (< *rec-kept-reads-n* +rec-kept-reads+)
        (setf (aref *rec-kept-reads* (* 2 *rec-kept-reads-n*)) (wrap 32 (- a *rec-kept-pc*))
              (aref *rec-kept-reads* (+ (* 2 *rec-kept-reads-n*) 1)) w))
      (setq *rec-kept-reads-n* (+ *rec-kept-reads-n* 1))))
  nil)

(defun rec-kept-begin (pc ctx)
  "a translation begins whose words are to be noted"
  (declare (type u64 pc ctx))
  (dotimes (i 256) (setf (aref *rec-kept-seen* i) 0))
  (setq *rec-kept-state* 1 *rec-kept-reads-n* 0 *rec-kept-pc* pc *rec-kept-ctx* ctx)
  nil)

(defun rec-kept-places (p n code)
  "the N addresses of the record's list at P into *REC-CODE*, CODE bytes long, as this run has them"
  (declare (type u32 p n code))
  (dotimes (i n)
    (let ((at (rec-kept-get32 (+ p (* 8 i)))) (v (aref *rec-entry-tab* (logand (rec-kept-get32 (+ p (* 8 i) 4)) (- +rec-entry-tab-cap+ 1)))))
      (declare (type u32 at) (type u64 v))
      (when (<= at (- code (min code (rec-cell-imm-bytes))))
        (dotimes (k (rec-cell-imm-bytes)) (setf (aref *rec-code* (+ at k)) (wrap 8 (ash v (- (* 8 k)))))))))
  nil)

(defun rec-places-there-p ()
  "does each address noted still lie where it was written, within the block? Code that was moved since is not kept"
  (dotimes (i *rec-blk-place-n* t)
    (unless (and (<= (+ (aref *rec-blk-place-at* i) (rec-cell-imm-bytes)) *rec-pos*)
                 (= (rec-code-address (aref *rec-blk-place-at* i) (rec-cell-imm-bytes)) (aref *rec-entry-tab* (aref *rec-blk-place-slot* i))))
      (return nil))))

(defun rec-kept-take (pc ctx)
  "is the block at PC under CTX in *REC-CODE* now, its results set, as its translation left them? Else its words are
   noted from here on"
  (declare (type u64 pc ctx))
  (setq *rec-kept-state* 0 *rec-kept-same* 0)
  (when (or (= +rec-kept-never+ 1) (= *rec-kept-on* 0) (= *rec-aot* 1)
            (/= (logior *rec-mode-check* *rec-stack-check* *rec-call-hook-on*) 0) (not (rec-host-ready-p)))
    (return-from rec-kept-take nil))
  (rec-kept-first)
  (rec-place-entries)
  (let ((h (rec-kept-home pc ctx)) (other 0))
    (declare (type u32 h) (type u8 other))
    (loop
      (let ((e (host-rec-tag *rec-kept-index* h)))
        (declare (type u64 e))
        (when (= e 0) (return))
        (let ((at (wrap 32 (- e 1))))
          (declare (type u32 at))
          (when (and (= (rec-kept-get64 (+ at 4)) pc) (= (rec-kept-get64 (+ at 12)) ctx))
            (let* ((reads (rec-kept-get32 (+ at 20))) (r (+ at +rec-kept-rec+ (rec-results-bytes))) (same 1))
              (declare (type u32 reads r) (type u8 same))
              (dotimes (i reads)
                (unless (= (rec-fetch (wrap 64 (+ pc (sext 32 (rec-kept-get32 (+ r (* 8 i))))))) (rec-kept-get32 (+ r (* 8 i) 4)))
                  (setq same 0)
                  (return)))
              (when (= same 1)
                (when (= *rec-kept-on* 2) (setq *rec-kept-same* (+ at 1)) (return))
                (let ((code (rec-kept-get32 (+ at 24))) (c (+ r (* 8 reads))))
                  (declare (type u32 code c))
                  (dotimes (i code) (setf (aref *rec-code* i) (aref *rec-kept-at* (+ c i))))
                  (rec-kept-places (+ c code) (rec-kept-get32 (+ at 28)) code)
                  (rec-results-get (+ at +rec-kept-rec+))
                  (setq *rec-pos* code *rec-kept-hits* (+ *rec-kept-hits* 1)))
                (return-from rec-kept-take t))
              (setq other 1)))))
      (setq h (logand (+ h 1) (- +rec-kept-index+ 1))))
    (when (= *rec-kept-same* 0)
      (if (= other 1) (setq *rec-kept-other* (+ *rec-kept-other* 1)) (setq *rec-kept-none* (+ *rec-kept-none* 1)))))
  (rec-kept-begin pc ctx)
  nil)

(defun rec-kept-blank (code imm)
  "the address which ends at IMM of the code at CODE, as 0: a link cell's, which the commit writes, or a place's"
  (declare (type u32 code imm))
  (when (>= imm (rec-cell-imm-bytes))
    (dotimes (i (rec-cell-imm-bytes)) (setf (aref *rec-kept-at* (+ code (- imm (rec-cell-imm-bytes)) i)) 0)))
  nil)

(defun rec-kept-note ()
  "the block just translated, before its cells are written into its code, as a record (the translation lock held)"
  (when (= *rec-kept-state* 0) (return-from rec-kept-note nil))
  (setq *rec-kept-state* 0)
  (let* ((n (+ +rec-kept-rec+ (rec-results-bytes) (* 8 *rec-kept-reads-n*) *rec-pos* (* 8 *rec-blk-place-n*))) (at *rec-kept-used*)
         (part (rec-kept-part-now)) (room (- (* (+ part 1) +rec-kept-part+) at)))
    (declare (type u32 n at part room))
    (cond ((rec-no-room-p *rec-pos* 0) (return-from rec-kept-note nil))
          ((or (/= *rec-blk-host-addr* 0) (not (rec-places-there-p))) (setq *rec-kept-hosts* (+ *rec-kept-hosts* 1)) (return-from rec-kept-note nil))
          ((or (/= *rec-blk-cfg-dep-n* 0) (/= *rec-blk-image* 0)) (setq *rec-kept-callee* (+ *rec-kept-callee* 1)) (return-from rec-kept-note nil))
          ((/= (rec-fm-active-p) 0) (setq *rec-kept-faults* (+ *rec-kept-faults* 1)) (return-from rec-kept-note nil))
          ((or (> *rec-kept-reads-n* +rec-kept-reads+) (> *rec-pos* +rec-aot-code-max+))
           (setq *rec-kept-long* (+ *rec-kept-long* 1))
           (return-from rec-kept-note nil))
          ((or (>= *rec-kept-n* (ash +rec-kept-index+ -1)) (and (> n room) (>= (+ part 1) *rec-kept-most*)))
           (setq *rec-kept-full* (+ *rec-kept-full* 1))
           (return-from rec-kept-note nil)))
    (when (> n room)
      (when (> *rec-kept-dirty* 0) (rec-kept-part-head part at) (rec-kept-part-out part))
      (setq *rec-kept-dirty* 0 at (+ (* (+ part 1) +rec-kept-part+) +rec-kept-head+) *rec-kept-used* at))
    (let* ((r (+ at +rec-kept-rec+ (rec-results-bytes))) (c (+ r (* 8 *rec-kept-reads-n*))))
      (declare (type u32 r c))
      (rec-kept-put32 at n)
      (rec-kept-put64 (+ at 4) *rec-kept-pc*)
      (rec-kept-put64 (+ at 12) *rec-kept-ctx*)
      (rec-kept-put32 (+ at 20) *rec-kept-reads-n*)
      (rec-kept-put32 (+ at 24) *rec-pos*)
      (rec-kept-put32 (+ at 28) *rec-blk-place-n*)
      (rec-results-put (+ at +rec-kept-rec+))
      (dotimes (i (* 2 *rec-kept-reads-n*)) (rec-kept-put32 (+ r (* 4 i)) (aref *rec-kept-reads* i)))
      (dotimes (i *rec-pos*) (setf (aref *rec-kept-at* (+ c i)) (aref *rec-code* i)))
      (dotimes (i *rec-blk-place-n*)
        (let ((p (+ c *rec-pos* (* 8 i))) (to (aref *rec-blk-place-at* i)))
          (declare (type u32 p to))
          (rec-kept-blank c (+ to (rec-cell-imm-bytes)))
          (rec-kept-put32 p to)
          (rec-kept-put32 (+ p 4) (aref *rec-blk-place-slot* i))))
      (rec-kept-blank c *rec-cell-imm*)
      (rec-kept-blank c *rec-cell-imm2*)
      (rec-kept-blank c *rec-dv-cell-imm*)
      (rec-kept-blank c *rec-reg-cell-imm*)
      (if (= *rec-kept-same* 0)
          (progn (setq *rec-kept-used* (+ at n) *rec-kept-dirty* (+ *rec-kept-dirty* 1))
                 (rec-kept-enter at))
          ;; the check: the record that is there says the same, or the key forgot something
          (let ((old (- *rec-kept-same* 1)) (same 1))
            (declare (type u32 old) (type u8 same))
            (dotimes (i n)
              (unless (= (aref *rec-kept-at* (+ old i)) (aref *rec-kept-at* (+ at i))) (setq same 0) (return)))
            (when (= same 0) (setq *rec-kept-differ* (+ *rec-kept-differ* 1)))))))
  nil)

(defun rec-kept-say ()
  (host-write-string "kept translations: ") (host-write-udec *rec-kept-from*)
  (host-write-string " from disk, ") (host-write-udec *rec-kept-hits*)
  (host-write-string " taken, ") (host-write-udec (- *rec-kept-n* *rec-kept-from*))
  (host-write-string " new; translated: ") (host-write-udec *rec-kept-none*)
  (host-write-string " unknown, ") (host-write-udec *rec-kept-other*)
  (host-write-string " of other words; not kept: ") (host-write-udec *rec-kept-hosts*)
  (host-write-string " host address, ") (host-write-udec *rec-kept-callee*)
  (host-write-string " callee, ") (host-write-udec *rec-kept-faults*)
  (host-write-string " fault table, ") (host-write-udec *rec-kept-long*)
  (host-write-string " long, ") (host-write-udec *rec-kept-full*)
  (host-write-string " no room; bytes ") (host-write-udec *rec-kept-used*)
  (when (= *rec-kept-on* 2)
    (host-write-string "; differ ") (host-write-udec *rec-kept-differ*))
  (host-newline)
  nil)
