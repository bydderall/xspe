;;;; lcode.lisp - blocks of a guest whose code lives in a writable memory of its own: found by content.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Some guests run code from a small memory of their own that is written
;;;; while they run: the SPU from its local store, which the SPURS kernel
;;;; fills with one job after another at the same address, and which DMA,
;;;; the HLE and the SPU's own stores change. A block there cannot be keyed
;;;; by its address alone (block.lisp's table, for code in main memory that
;;;; does not change once run). DEFINE-LOCAL-CODE makes the block table of
;;;; such a guest (one per build), from its DEFMEM (the space's size, its
;;;; instances) and DEFCONTROL (the word):
;;;;
;;;;   - an *instance* is one copy of the memory (one SPU of the HLE's pool);
;;;;     the run loop names it, so the table needs nothing in the guest's
;;;;     state struct (a save state holds that struct, by size);
;;;;   - a block is kept with its words; it is found at an address when the
;;;;     memory there holds the same words, compared (no hash: two jobs whose
;;;;     hashes collide never share code). Its words decide where it ends, so
;;;;     equal words are the same block. Jobs loaded again, or the same job
;;;;     in two instances, find the block translated once;
;;;;   - each instance has an *epoch* and a fast table (address -> block,
;;;;     with the epoch it was checked in): a hit at the instance's current
;;;;     epoch needs no compare. An instance's epoch only grows, so a value is
;;;;     never current twice for it;
;;;;   - each instance has a mask of the *code pages* (the memory in 64
;;;;     pages) that hold a block checked since that page was last written.
;;;;     What such a page holds is an *image*: the words of the blocks
;;;;     checked on it, and which words those are. A write that touches a
;;;;     word of the page's image starts a new epoch, stamps the page and
;;;;     sends the image away; one beside its words (data in the same
;;;;     page, even in the same quadword) costs nothing;
;;;;   - a page's images are kept. When a page that was written is next
;;;;     entered, the memory is compared with the images the page has held,
;;;;     the last one first, word by word and only where they have code (no
;;;;     hash). The one that holds is the page's again, with all that was
;;;;     known of its blocks: the same code loaded once more, or a job that
;;;;     comes back after another, costs one compare a page and no lookup
;;;;     a block. Else the page begins a new image. An instance keeps as
;;;;     many as the name of a page in a link's cell can tell apart (a
;;;;     byte: 256, less the 64 pages), and the one gone for longest makes
;;;;     room;
;;;;   - a fast entry, and a link (hosts.lisp), holds while the images of
;;;;     its block's pages are the ones it was filled on. An image's stamp
;;;;     is the epoch it began in while the page holds it, and all ones
;;;;     while not, so the test is the one of a page's stamp: no later than
;;;;     the epoch of the entry or the link.
;;;;
;;;; Writes are told with their range: (lcode-wrote instance addr nbytes)
;;;; by whoever writes outside a run (the HLE's loader of jobs), and
;;;; (lcode-written addr nbytes) by the guest's own writers (its stores
;;;; and its DMA, through the ISA's write hook), which counts for the
;;;; instance the run loop armed on this host thread (host-lcode-arm) and
;;;; marks the thread to leave (host-lcode-leave) and returns true when it
;;;; hit a code page: the block that made the write leaves after it (an
;;;; interpreter entry by the mark, a native store by the hook's result), so
;;;; the rest of a block changed under it never runs.
;;;;
;;;; Several host threads may run instances at once (block.lisp): an
;;;; instance's epoch, pages and fast table are written only by the thread
;;;; that runs it, or by the HLE while it is stopped; lcode-find reads the
;;;; shared table with no lock, and lcode-commit runs under the translation
;;;; lock, its tag stored last. The counters are each thread's own.
;;;;
;;;; With *lcode-check* 1 (the lockstep harness) every entry compares the
;;;; block's words, and a block whose memory changed with no write told is
;;;; said with its instance and address, counted (lcode-stale-count), and
;;;; found again by content: such a write is a writer the table was not
;;;; told of, which this mode exists to find.
;;;;
;;;; The code itself is in the region block.lisp shares (hosts.lisp): a
;;;; full region or a full table drops every block of every guest
;;;; (rec-reset, which drops this table's through rec-reset-others).

(in-package :rec)

(defconstant +lcode-none+ #xFFFFFFFF)

;; the instance the run loop of this host thread armed (+lcode-none+ for
;; none), and its mark to leave the block: each thread's own (unix resolute)
(defvar *ref-lcode-unit* +lcode-none+ "reference only")
(defvar *ref-lcode-leave* 0 "reference only")

(defhost host-lcode-unit () u32
  *ref-lcode-unit*)

(defhost host-lcode-arm ((inst u32)) nil
  (setq *ref-lcode-unit* inst *ref-lcode-leave* 0)
  nil)

(defhost host-lcode-leave () u8
  *ref-lcode-leave*)

(defhost host-lcode-leave-set ((v u8)) nil
  (setq *ref-lcode-leave* v)
  nil)

;; the counters of a local table (host-rec-count-add's, after block.lisp's)
(defconstant +lcode-count-found+ 3 "blocks found by content (compared and equal) where the fast table had none")
(defconstant +lcode-count-bumps+ 4 "new epochs: writes that hit code")
(defconstant +lcode-count-stale+ 5 "check mode: blocks whose memory changed with no write told")
(defconstant +lcode-count-entered+ 6 "blocks run")
(defconstant +lcode-count-ran+ 7 "guest instructions run by blocks")
(defconstant +lcode-count-ran-native+ 8 "of those, natively")
(defconstant +lcode-count-linked+ 10 "runs that went on through a link past their first block (after block.lisp's 9)")
(defconstant +lcode-count-told+ 11 "writes of a run's own stores and DMA told to the table")
(defconstant +lcode-count-probed+ 13 "local-code exits whose cells named other blocks and went on through the fast table")

(defconstant +lcode-count-back+ 14 "code pages whose image came back after a write into its code")

(defun lcode-found () (host-rec-count +lcode-count-found+))
(defun lcode-bumps () (host-rec-count +lcode-count-bumps+))
(defun lcode-stale-count () (host-rec-count +lcode-count-stale+))
(defun lcode-entered () (host-rec-count +lcode-count-entered+))
(defun lcode-ran () (host-rec-count +lcode-count-ran+))
(defun lcode-ran-native () (host-rec-count +lcode-count-ran-native+))
(defun lcode-linked () (host-rec-count +lcode-count-linked+))
(defun lcode-told () (host-rec-count +lcode-count-told+))
(defun lcode-probed () (host-rec-count +lcode-count-probed+))
(defun lcode-back () (host-rec-count +lcode-count-back+))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *lcode-mem-type* nil "the type of the build's local code memory (define-local-code's :mem-type)"))

(defmacro define-local-code (isa &key instances machine fetch mem-type space (fast-bits 10) (slot-bits 16)
                                     (pool-bits 20))
  "the block table of the guest ISA whose code is in memories of its own:
   INSTANCES of them (else its DEFMEM's :instances), each MEM-TYPE, read by
   (FETCH mem addr) -> the instruction word at ADDR. The memory's size is
   2^ SPACE bits, else its DEFMEM's :space bits (else DEFCONTROL's
   :addr-width): SPACE for a memory smaller than what the ISA addresses
   (the N64's RSP, a MIPS whose code is its 4 KiB IMEM), its words
   DEFCONTROL's :insn-bytes wide. MACHINE, the instances the machine runs
   (a count known at build time: the HLE's pool), is refused when the table
   has fewer"
  (let* ((c (find-control isa))
         (m (find-mem isa nil))
         (machine (and machine (eval machine)))
         (aw (or space (getf m :space) (getf c :addr-width)))
         (ib (getf c :insn-bytes))
         (from (if instances ":instances" "DEFMEM's :instances"))
         (instances (or instances (getf m :instances)
                        (error "define-local-code: ~S declares no :instances (DEFMEM) and none is given" isa)))
         (word (if (<= ib 4) 'u32 'u64))
         (word-shift (and (integerp ib) (> ib 0) (integer-length (1- ib))))
         (page-words (if (and (integerp aw) word-shift (>= (- aw 6) word-shift)) (ash 1 (- aw 6 word-shift)) 0))
         (group-words (min 64 page-words))
         (groups (if (= page-words 0) 0 (floor page-words group-words)))
         (nfast (* instances (ash 1 fast-bits)))
         (slots (ash 1 slot-bits))
         (pool (ash 1 pool-bits)))
    (when (and machine (> machine instances))
      (error "define-local-code: ~S runs ~D instances (the machine's), its table has ~D (~A)"
             isa machine instances from))
    (setq *lcode-mem-type* mem-type)
    (when (= page-words 0)
      (error "define-local-code: ~S needs a fixed :insn-bytes (~S) and an :addr-width (~S) whose 64th part holds one" isa ib aw))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute) (setq *lcode-mem-type* ',mem-type))
       (defconstant +lcode-instances+ ,instances)
       (defconstant +lcode-addr-mask+ ,(1- (ash 1 aw)) "the memory's addresses wrap")
       (defconstant +lcode-insn-bytes+ ,ib)
       (defconstant +lcode-word-shift+ ,word-shift)
       (defconstant +lcode-page-shift+ ,(- aw 6) "64 code pages")
       (defconstant +lcode-page-words+ ,page-words)
       (defconstant +lcode-names+ 256 "what a byte of a link's cell names: a page (0 to 63: its stamp) or an image")
       (defconstant +lcode-images+ (- +lcode-names+ 64) "the images an instance keeps, named from 64 on")
       (defconstant +lcode-fast-bits+ ,fast-bits)
       (defconstant +lcode-slot-bits+ ,slot-bits)
       (defconstant +lcode-slots+ ,slots)
       ;; at most half full, as block.lisp's table
       (defconstant +lcode-held-max+ ,(ash slots -1))
       (defconstant +lcode-pool-words+ ,pool)

       (declaim (type (simple-array u64 (,instances)) *lcode-epoch* *lcode-pages*)
                (type (simple-array u64 (,(* instances 256))) *lcode-stamp* *lcode-born* *lcode-left*)
                (type (simple-array u8 (,(* instances 256))) *lcode-image* *lcode-image-page*)
                (type (simple-array u32 (,instances)) *lcode-images*)
                (type (simple-array u64 (,(* instances 256 groups))) *lcode-image-bits*)
                (type (simple-array ,word (,(* instances 192 page-words))) *lcode-image-words*)
                (type (simple-array u16 (,nfast)) *lcode-fnames*)
                (type (simple-array u32 (,nfast)) *lcode-ftag* *lcode-fslot*)
                (type (simple-array u64 (,nfast)) *lcode-fepoch*)
                (type (simple-array u32 (,slots)) *lcode-tag* *lcode-at* *lcode-entry* *lcode-cell*)
                (type (simple-array u8 (,slots)) *lcode-len* *lcode-noprobe* *lcode-known*)
                (type (simple-array u32 (,(ash slots -1))) *lcode-held-at*)
                (type (simple-array u64 (,slots)) *lcode-mask*)
                (type (simple-array ,word (,pool)) *lcode-pool*)
                (type u64 *lcode-blocks*)
                (type u32 *lcode-used* *lcode-held*)
                (type u8 *lcode-check*))
       ;; a fast table is the instance's own, so an epoch only has to be new
       ;; for its instance: values only grow
       (defparameter *lcode-epoch* (make-array ,instances :element-type '(unsigned-byte 64) :initial-element 0)
         "each instance's current epoch")
       (defparameter *lcode-pages* (make-array ,instances :element-type '(unsigned-byte 64) :initial-element 0)
         "each instance's code pages: bit p, a block checked since page p was last written lies in it")
       (defparameter *lcode-stamp* (make-array ,(* instances 256) :element-type '(unsigned-byte 64) :initial-element 0)
         "each instance's names, 256 after 256: a page's, the epoch the page's code was last written in; an image's,
          *lcode-born* while its page holds it, else all ones")
       (defparameter *lcode-born* (make-array ,(* instances 256) :element-type '(unsigned-byte 64) :initial-element 0)
         "the epoch each image began in: what was filled earlier was of another image of its name")
       (defparameter *lcode-left* (make-array ,(* instances 256) :element-type '(unsigned-byte 64) :initial-element 0)
         "the epoch in which each image that its page does not hold went away")
       (defparameter *lcode-image* (make-array ,(* instances 256) :element-type '(unsigned-byte 8) :initial-element 0)
         "a page's: the image it holds, or held last (0: none yet); an image's: the one its page held before it")
       (defparameter *lcode-image-page* (make-array ,(* instances 256) :element-type '(unsigned-byte 8) :initial-element 0)
         "each image's page")
       (defparameter *lcode-images* (make-array ,instances :element-type '(unsigned-byte 32) :initial-element 0)
         "the images each instance has begun, up to +lcode-images+")
       (defparameter *lcode-image-bits* (make-array ,(* instances 256 groups) :element-type '(unsigned-byte 64)
                                                                              :initial-element 0)
         "each image's words that are code, a bit a word of the page")
       (defparameter *lcode-image-words* (make-array ,(* instances 192 page-words)
                                                     :element-type '(unsigned-byte ,(* 8 (if (<= ib 4) 4 8))) :initial-element 0)
         "each image's words, those that are code")
       (defparameter *lcode-ftag* (make-array ,nfast :element-type '(unsigned-byte 32) :initial-element 0)
         "the fast tables, an instance's after another: the address + 1 of the entry's block (0: none)")
       (defparameter *lcode-fepoch* (make-array ,nfast :element-type '(unsigned-byte 64) :initial-element 0)
         "the epoch the entry's block was checked in")
       (defparameter *lcode-fnames* (make-array ,nfast :element-type '(unsigned-byte 16) :initial-element 0)
         "the images of the entry's block: its first page's | its last page's << 8")
       (defparameter *lcode-fslot* (make-array ,nfast :element-type '(unsigned-byte 32) :initial-element 0)
         "the entry's block (a slot of the table)")
       (defparameter *lcode-tag* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
         "the address + 1 of the block in each slot (0: none); blocks at one address follow each other")
       (defparameter *lcode-at* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
         "where the block's words start in *lcode-pool*")
       (defparameter *lcode-len* (make-array ,slots :element-type '(unsigned-byte 8) :initial-element 0)
         "the block's guest instructions")
       (defparameter *lcode-noprobe* (make-array ,slots :element-type '(unsigned-byte 8) :initial-element 0)
         "1 where the block must not be entered through a link or fast-table probe")
       (defparameter *lcode-known* (make-array ,slots :element-type '(unsigned-byte 8) :initial-element 0)
         "1 where the block's exit goes to one known pc: it has one link cell per instance, else two")
       (defparameter *lcode-entry* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
         "the block's entry, an offset in the code region")
       (defparameter *lcode-mask* (make-array ,slots :element-type '(unsigned-byte 64) :initial-element 0)
         "which of the block's guest instructions are native (bit i: the i-th)")
       (defparameter *lcode-cell* (make-array ,slots :element-type '(unsigned-byte 32) :initial-element 0)
         "the first of the block's link cells, one per instance (a linking guest's: hosts.lisp)")
       (defparameter *lcode-pool* (make-array ,pool :element-type '(unsigned-byte ,(* 8 (if (<= ib 4) 4 8)))
                                              :initial-element 0)
         "the words of every block, one block after another")
       (defparameter *lcode-held-at* (make-array ,(ash slots -1) :element-type '(unsigned-byte 32) :initial-element 0)
         "the slot of each block put in since the last drop, in order (the first *lcode-held*): a drop empties
          these alone (block.lisp's *rec-held-at*)")
       (defparameter *lcode-used* 0 "words of *lcode-pool* in use")
       (defparameter *lcode-held* 0 "blocks in the table")
       (defparameter *lcode-check* 0 "1: compare a block's words on every entry (the lockstep harness; set
         before any thread runs)")
       (defparameter *lcode-blocks* 0 "blocks put in the table (translated, under the translation lock)")

       ;; a translated block's tag is stored after its fields and read before
       ;; them (block.lisp's rule, on this table's tags)
       (defhost host-lcode-tag ((tags (simple-array u32 (,slots))) (i u32)) u32
         (aref tags i))
       (defhost host-lcode-tag-set ((tags (simple-array u32 (,slots))) (i u32) (v u32)) nil
         (setf (aref tags i) v)
         nil)
       (defhost host-code-chain-ctx ((inst u32) (stamps (simple-array u64 (,(* instances 256))))) nil
         (declare (ignore stamps))
         (setq *ref-chain-inst* inst)
         nil)
       (defhost host-lcode-fast-u32-at ((a (simple-array u32 (,nfast)))) u64
         (declare (ignore a))
         0)
       (defhost host-lcode-fast-u16-at ((a (simple-array u16 (,nfast)))) u64
         (declare (ignore a))
         0)
       (defhost host-lcode-fast-u64-at ((a (simple-array u64 (,nfast)))) u64
         (declare (ignore a))
         0)
       (defhost host-lcode-entries-at ((e (simple-array u32 (,slots)))) u64
         (declare (ignore e))
         0)
       (defhost host-lcode-bytes-at ((b (simple-array u8 (,slots)))) u64
         (declare (ignore b))
         0)

       ,@(when (and (fboundp 'rec-lcode-probe-stub-write-at) (fboundp 'rec-host-key)
                    (host-layer (rec-host-key) :lcode-chain))
           '((defun rec-lcode-probe-stub-write ()
               "local-code fast-table probe stub in *rec-code* from 0 -> its length"
               (rec-lcode-probe-stub-write-at
                 (host-lcode-fast-u32-at *lcode-ftag*) (host-lcode-fast-u16-at *lcode-fnames*)
                 (host-lcode-fast-u64-at *lcode-fepoch*)
                 (host-lcode-fast-u32-at *lcode-fslot*) (host-lcode-entries-at *lcode-entry*)
                 (host-lcode-bytes-at *lcode-len*) (host-lcode-bytes-at *lcode-noprobe*)
                 (host-code-base) +lcode-fast-bits+ +lcode-word-shift+ +lcode-addr-mask+))
             (defun rec-lcode-probe-stub-ensure-locked ()
               "ensure the local-code fast-table probe stub is materialized once per run (*rec-code* free, caller holds rec-lock)"
               (when (= *rec-lcode-probe-stub* 0)
                 (when (= *rec-lcode-probe-stub-global* 0)
                   (setq *rec-lcode-probe-stub-global*
                         (host-code-stub *rec-code* (rec-lcode-probe-stub-write))
                         *rec-pos* 0)
                   (when (/= *rec-lcode-probe-stub-global* 0)
                     (rec-entry-put +rec-ent-lcode-probe+ *rec-lcode-probe-stub-global*)))
                 (setq *rec-lcode-probe-stub* *rec-lcode-probe-stub-global*))
               nil)
             (defun rec-lcode-probe-stub-ensure ()
               "ensure the local-code fast-table probe stub is materialized once per run (*rec-code* free)"
               (when (= *rec-lcode-probe-stub* 0)
                 (rec-lock)
                 (rec-lcode-probe-stub-ensure-locked)
                 (host-rec-unlock))
               nil)))

       (defun lcode-bump-pages (inst pages)
         "a new epoch for instance INST that stamps PAGES (a mask) and sends
          their images away: the memory there is compared before a block on
          them is entered again; the others keep their fast entries"
         (declare (type u32 inst) (type u64 pages))
         (let* ((e (wrap 64 (+ (aref *lcode-epoch* inst) 1))) (base (* inst +lcode-names+)) (held (aref *lcode-pages* inst)))
           (declare (type u64 e held) (type u32 base))
           (setf (aref *lcode-epoch* inst) e
                 (aref *lcode-pages* inst) (logand held (lognot pages)))
           (dotimes (g 8)
             (let ((b (logand (ash pages (- (* g 8))) #xFF)))
               (declare (type u8 b))
               (unless (= b 0)
                 (dotimes (k 8)
                   (when (logbitp k b)
                     (let ((p (+ (* g 8) k)))
                       (declare (type u32 p))
                       (setf (aref *lcode-stamp* (+ base p)) e)
                       (when (logbitp p held)
                         (let ((v (+ base (aref *lcode-image* (+ base p)))))
                           (declare (type u32 v))
                           (setf (aref *lcode-stamp* v) #xFFFFFFFFFFFFFFFF (aref *lcode-left* v) e))))))))))
         (host-rec-count-add +lcode-count-bumps+ 1)
         nil)

       (defun lcode-bump (inst)
         "a new epoch for instance INST that stamps every page: all its blocks
          are compared again"
         (declare (type u32 inst))
         (lcode-bump-pages inst #xFFFFFFFFFFFFFFFF))

       (defun lcode-reset ()
         "drop every block (their code is gone with the region, or the table
          is full); every instance starts a new epoch. With rec-reset: no
          other thread runs or looks up a block"
         (dotimes (i *lcode-held*) (setf (aref *lcode-tag* (aref *lcode-held-at* i)) 0))
         (setq *lcode-used* 0 *lcode-held* 0)
         (dotimes (i +lcode-instances+)
           (let ((e (wrap 64 (+ (aref *lcode-epoch* i) 1))) (base (* i +lcode-names+)))
             (declare (type u64 e) (type u32 base))
             (setf (aref *lcode-epoch* i) e (aref *lcode-pages* i) 0 (aref *lcode-images* i) 0)
             (dotimes (v +lcode-names+)
               (setf (aref *lcode-stamp* (+ base v)) (if (< v 64) e #xFFFFFFFFFFFFFFFF)
                     (aref *lcode-image* (+ base v)) 0))))
         nil)

       ;; a full region drops this table's blocks with block.lisp's
       (defun rec-reset-others () (lcode-reset))

       (defun lcode-range-pages (addr nbytes)
         "the code pages NBYTES (> 0) at ADDR cover, wrapping at the memory's end"
         (declare (type u32 addr nbytes))
         (if (> nbytes +lcode-addr-mask+)
             #xFFFFFFFFFFFFFFFF
             (let ((p0 (ash (logand addr +lcode-addr-mask+) (- +lcode-page-shift+)))
                   (p1 (ash (logand (+ addr (1- nbytes)) +lcode-addr-mask+) (- +lcode-page-shift+))))
               (declare (type u8 p0 p1))
               (let ((from (wrap 64 (ash #xFFFFFFFFFFFFFFFF p0)))     ; pages p0 .. 63
                     (to (ash #xFFFFFFFFFFFFFFFF (- p1 63))))          ; pages 0 .. p1
                 (declare (type u64 from to))
                 (if (<= p0 p1) (logand from to) (logior from to))))))

       (defun lcode-code-p (inst p w0 w1)
         "does the image that page P of INST holds have code in the page's
          words W0 to W1?"
         (declare (type u32 inst p w0 w1))
         (let* ((base (* inst +lcode-names+)) (at (* (+ base (aref *lcode-image* (+ base p))) ,groups))
                (g (ash w0 -6)) (end (ash w1 -6)) (m (wrap 64 (ash #xFFFFFFFFFFFFFFFF (logand w0 63)))) (code 0))
           (declare (type u32 base at g end) (type u64 m code))
           (loop
             (when (= g end) (setq m (logand m (ash #xFFFFFFFFFFFFFFFF (- (logand w1 63) 63)))))
             (setq code (logior code (logand m (aref *lcode-image-bits* (+ at g)))))
             (when (or (>= g end) (/= code 0)) (return))
             (setq g (1+ g) m #xFFFFFFFFFFFFFFFF))
           (/= code 0)))

       (defun lcode-wrote (inst addr nbytes)
         "NBYTES were written at ADDR of instance INST's memory -> t when
          they touched a word of code (a new epoch began, those pages stamped)"
         (declare (type u32 inst addr nbytes))
         (if (= nbytes 0)
             nil
             (let* ((start (logand addr +lcode-addr-mask+))
                    (end (logand (+ start (1- nbytes)) +lcode-addr-mask+))
                    (p0 (ash start (- +lcode-page-shift+)))
                    (p1 (ash end (- +lcode-page-shift+)))
                    ;; round the memory's end back into its first page, or all of it: no page is only partly written
                    (round (or (> nbytes +lcode-addr-mask+) (and (= p0 p1) (> start end))))
                    (one (and (= p0 p1) (not round)))
                    (pages (cond (one (wrap 64 (ash 1 p0)))
                                 (round #xFFFFFFFFFFFFFFFF)
                                 (t (lcode-range-pages addr nbytes))))
                    (hit (logand (aref *lcode-pages* inst) pages))
                    (w0 (logand (ash start (- +lcode-word-shift+)) (- +lcode-page-words+ 1)))
                    (w1 (logand (ash end (- +lcode-word-shift+)) (- +lcode-page-words+ 1))))
               (declare (type u32 start end w0 w1) (type u8 p0 p1) (type u64 pages hit))
               (cond ((or (= hit 0) round) nil)
                     (one (unless (lcode-code-p inst p0 w0 w1) (setq hit 0)))
                     (t (when (and (logbitp p0 hit) (not (lcode-code-p inst p0 w0 (- +lcode-page-words+ 1))))
                          (setq hit (logxor hit (wrap 64 (ash 1 p0)))))
                        (when (and (logbitp p1 hit) (not (lcode-code-p inst p1 0 w1)))
                          (setq hit (logxor hit (wrap 64 (ash 1 p1)))))))
               (if (= hit 0) nil (progn (lcode-bump-pages inst hit) t)))))

       (defun lcode-written (addr nbytes)
         "the guest's own write (a store, its DMA), for the instance armed by
          the run loop: a hit on a code page leaves the block after it ->
          t then (the ISA's write hook: a native store's block leaves on t)"
         (declare (type u32 addr nbytes))
         (let ((inst (host-lcode-unit)))
           (unless (= inst +lcode-none+) (host-rec-count-add +lcode-count-told+ 1))
           (if (and (/= inst +lcode-none+) (lcode-wrote inst addr nbytes))
               (progn (host-lcode-leave-set 1) t)
               nil)))

       (defun lcode-same-p (slot mem pc &optional (start 0))
         "does MEM hold block SLOT's words at PC from index START?"
         (declare (type u32 slot pc start) (type ,mem-type mem))
         (let ((at (aref *lcode-at* slot)) (len (aref *lcode-len* slot)) (i start) (same t))
           (declare (type u32 at len i))
           (loop
             (when (>= i len) (return))
             (unless (= (aref *lcode-pool* (+ at i))
                        (,fetch mem (logand (+ pc (* +lcode-insn-bytes+ i)) +lcode-addr-mask+)))
               (setq same nil)
               (return))
             (setq i (1+ i)))
           same))

       (defun lcode-home (pc w0)
         "the first slot the blocks at PC starting with instruction word W0 are
          probed from: mixing W0 spreads different jobs loaded at the same
          address across separate slots instead of clustering them"
         (declare (type u32 pc) (type ,word w0))
         (ash (wrap 64 (* (logxor (ash pc ,(- word-shift)) (wrap 64 (* w0 #x517CC1B727220A95)))
                          #x9E3779B97F4A7C15))
              (- +lcode-slot-bits+ 64)))

       (defun lcode-probe (mem pc)
         "the block whose words MEM holds at PC, or none"
         (declare (type ,mem-type mem) (type u32 pc))
         (let* ((w0 (,fetch mem (logand pc +lcode-addr-mask+)))
                (s (lcode-home pc w0)) (key (1+ pc)))
           (declare (type ,word w0) (type u32 s key))
           (loop
             (let ((tag (host-lcode-tag *lcode-tag* s)))
               (when (= tag 0) (return +lcode-none+))
               (when (and (= tag key)
                          (= (aref *lcode-pool* (aref *lcode-at* s)) w0)
                          (lcode-same-p s mem pc 1))
                 (return s)))
             (setq s (logand (1+ s) (- +lcode-slots+ 1))))))

       (defun lcode-fast (inst pc)
         "INST's fast entry for PC"
         (declare (type u32 inst pc))
         (logior (ash inst +lcode-fast-bits+)
                 (logand (ash pc ,(- word-shift)) (- (ash 1 +lcode-fast-bits+) 1))))

       (defun lcode-image-holds-p (mem inst p v)
         "does MEM hold image V of page P of INST, in every word that is code?"
         (declare (type ,mem-type mem) (type u32 inst p v))
         (let ((bits (* (+ (* inst +lcode-names+) v) ,groups))
               (words (* (+ (* inst +lcode-images+) (- v 64)) +lcode-page-words+))
               (from (ash p +lcode-page-shift+)) (same t))
           (declare (type u32 bits words from))
           (dotimes (g ,groups)
             (let ((m (aref *lcode-image-bits* (+ bits g))))
               (declare (type u64 m))
               (unless (= m 0)
                 (let ((at (+ words (* g ,group-words))) (a (+ from (* g ,(* group-words ib)))) (differ 0))
                   (declare (type u32 at a) (type ,word differ))
                   (dotimes (i ,group-words)
                     (setq differ (logior differ (logand (if (logbitp i m) ,(1- (ash 1 (* 8 (if (<= ib 4) 4 8)))) 0)
                                                         (logxor (aref *lcode-image-words* (+ at i))
                                                                 (,fetch mem (+ a (* +lcode-insn-bytes+ i))))))))
                   (unless (= differ 0) (setq same nil) (return))))))
           same))

       (defun lcode-image-new (inst p)
         "an image with no code yet for page P of INST, the page's first: a name
          not used, else that of the image gone for longest"
         (declare (type u32 inst p))
         (let* ((base (* inst +lcode-names+)) (n (aref *lcode-images* inst)) (v (+ 64 n)))
           (declare (type u32 base n v))
           (if (< n +lcode-images+)
               (setf (aref *lcode-images* inst) (1+ n))
               (let ((least #xFFFFFFFFFFFFFFFF) (x 0))
                 (declare (type u64 least) (type u32 x))
                 ;; at most 64 are held, one a page: one that is not is found
                 (dotimes (k +lcode-images+)
                   (let ((i (+ base 64 k)))
                     (declare (type u32 i))
                     (when (and (= (aref *lcode-stamp* i) #xFFFFFFFFFFFFFFFF) (< (aref *lcode-left* i) least))
                       (setq least (aref *lcode-left* i) v (+ 64 k)))))
                 (setq x (aref *lcode-image-page* (+ base v)))
                 (loop (when (= (aref *lcode-image* (+ base x)) v) (return))
                       (setq x (aref *lcode-image* (+ base x))))
                 (setf (aref *lcode-image* (+ base x)) (aref *lcode-image* (+ base v)))))
           (dotimes (g ,groups) (setf (aref *lcode-image-bits* (+ (* (+ base v) ,groups) g)) 0))
           (setf (aref *lcode-born* (+ base v)) (aref *lcode-epoch* inst)
                 (aref *lcode-image-page* (+ base v)) p
                 (aref *lcode-image* (+ base v)) (aref *lcode-image* (+ base p))
                 (aref *lcode-image* (+ base p)) v)
           v))

       (defun lcode-settle (mem inst p create)
         "the image that page P of INST holds. After a write into its code: the
          one of the page's images that MEM holds, else a new one where CREATE
          is 1 (the caller has code for it: LCODE-CHECKED), and where it is 0
          none, 0, and the page stays one that was written. An image with no
          code in it would be held by any memory and hide the page's others"
         (declare (type ,mem-type mem) (type u32 inst p) (type u8 create))
         (let* ((base (* inst +lcode-names+)) (v (aref *lcode-image* (+ base p))) (before p))
           (declare (type u32 base v before))
           (unless (logbitp p (aref *lcode-pages* inst))
             (loop
               (when (or (= v 0) (lcode-image-holds-p mem inst p v)) (return))
               (setq before v v (aref *lcode-image* (+ base v))))
             (when (and (= v 0) (= create 0)) (return-from lcode-settle 0))
             (cond ((= v 0) (setq v (lcode-image-new inst p)))
                   (t (host-rec-count-add +lcode-count-back+ 1)
                      (unless (= before p)
                        (setf (aref *lcode-image* (+ base before)) (aref *lcode-image* (+ base v))
                              (aref *lcode-image* (+ base v)) (aref *lcode-image* (+ base p))
                              (aref *lcode-image* (+ base p)) v))))
             (setf (aref *lcode-stamp* (+ base v)) (aref *lcode-born* (+ base v))
                   (aref *lcode-pages* inst) (logior (aref *lcode-pages* inst) (wrap 64 (ash 1 p)))))
           v))

       (defun lcode-image-code (inst v w from n)
         "the N words of the pool from FROM are code in image V of INST, from the
          page's word W on -> nil, and nothing is changed, when one of them is
          code there already with another value"
         (declare (type u32 inst v w from n))
         (let ((bits (* (+ (* inst +lcode-names+) v) ,groups))
               (words (+ (* (+ (* inst +lcode-images+) (- v 64)) +lcode-page-words+) w)) (differ 0))
           (declare (type u32 bits words) (type ,word differ))
           (dotimes (i n)
             (when (logbitp (logand (+ w i) 63) (aref *lcode-image-bits* (+ bits (ash (+ w i) -6))))
               (setq differ (logior differ (logxor (aref *lcode-image-words* (+ words i)) (aref *lcode-pool* (+ from i)))))))
           (when (= differ 0)
             (dotimes (i n)
               (let ((g (+ bits (ash (+ w i) -6))))
                 (declare (type u32 g))
                 (setf (aref *lcode-image-words* (+ words i)) (aref *lcode-pool* (+ from i))
                       (aref *lcode-image-bits* g)
                       (logior (aref *lcode-image-bits* g) (wrap 64 (ash 1 (logand (+ w i) 63)))))))
             t)))

       (defun lcode-checked (inst mem pc slot)
         "block SLOT at PC is INST's in its current epoch, MEM holds its words:
          they are code in the images of its pages; the fast entry. A page whose
          image has another word there was written and nobody told it (VU1's
          writers do not): it is, here, so that a word of an image never changes
          and an image that holds is right for every block on it"
         (declare (type u32 inst pc slot) (type ,mem-type mem))
         (let ((f (lcode-fast inst pc)) (from (aref *lcode-at* slot)) (left (aref *lcode-len* slot))
               (a (logand pc +lcode-addr-mask+)) (names 0) (first t))
           (declare (type u32 f from left a names))
           (loop
             (let* ((p (ash a (- +lcode-page-shift+)))
                    (w (logand (ash a (- +lcode-word-shift+)) (- +lcode-page-words+ 1)))
                    (n (min left (- +lcode-page-words+ w)))
                    (v (lcode-settle mem inst p 1)))
               (declare (type u32 p w n v))
               (unless (lcode-image-code inst v w from n)
                 (lcode-bump-pages inst (wrap 64 (ash 1 p)))
                 (setq v (lcode-settle mem inst p 1))
                 (lcode-image-code inst v w from n))
               (setq names (logior (if first v (logand names #xFF)) (ash v 8))
                     first nil from (+ from n) left (- left n)
                     a (logand (+ a (* +lcode-insn-bytes+ n)) +lcode-addr-mask+)))
             (when (= left 0) (return)))
           (setf (aref *lcode-ftag* f) (1+ pc)
                 (aref *lcode-fepoch* f) (aref *lcode-epoch* inst)
                 (aref *lcode-fnames* f) names
                 (aref *lcode-fslot* f) slot))
         slot)

       (defun lcode-names (inst pc)
         "the images of the block INST was just found to have at PC, as a link's
          cell names them: its first page's | its last page's << 8"
         (declare (type u32 inst pc))
         (aref *lcode-fnames* (lcode-fast inst pc)))

       (defun lcode-stale (inst pc)
         "check mode: the block at PC of INST changed with no write told"
         (declare (type u32 inst pc))
         (host-rec-count-add +lcode-count-stale+ 1)
         (host-write-string "local code: instance ") (host-write-udec inst)
         (host-write-string ", block at ") (host-write-hex pc 8)
         (host-write-string ": its memory changed and no write was told")
         (host-newline)
         nil)

       (defun lcode-fresh-p (inst mem f pc)
         "does fast entry F (for PC, its tag checked) hold: at the instance's
          current epoch immediately, or when its block's pages hold the images
          it was filled on (in which case refresh the entry's epoch to the
          current one so later hits take the 1-compare path)?"
         (declare (type u32 inst f pc) (type ,mem-type mem))
         (let ((e (aref *lcode-fepoch* f))
               (cur (aref *lcode-epoch* inst)))
           (declare (type u64 e cur))
           (or (= e cur)
               (let* ((end (+ pc (- (* +lcode-insn-bytes+ (aref *lcode-len* (aref *lcode-fslot* f))) 1)))
                      (p0 (ash (logand pc +lcode-addr-mask+) (- +lcode-page-shift+)))
                      (p1 (ash (logand end +lcode-addr-mask+) (- +lcode-page-shift+)))
                      (names (aref *lcode-fnames* f)) (base (* inst +lcode-names+)) (held t))
                 (declare (type u32 end p0 p1 names base))
                 ;; an image that its page does not hold has a stamp later than any entry's
                 (lcode-settle mem inst p0 0)
                 (when (> (aref *lcode-stamp* (+ base (logand names #xFF))) e) (setq held nil))
                 (when held
                   (unless (= p1 p0) (lcode-settle mem inst p1 0))
                   (when (> (aref *lcode-stamp* (+ base (ash names -8))) e) (setq held nil)))
                 ;; the pages between, where a page is shorter than a block may be: not written since
                 ,@(when (< page-words 255)
                     `((loop (when (or (= p0 p1) (not held)) (return))
                             (setq p0 (logand (+ p0 1) 63))
                             (when (and (/= p0 p1) (> (aref *lcode-stamp* (+ base p0)) e)) (setq held nil)))))
                 (when held
                   (setf (aref *lcode-fepoch* f) cur)
                   t)))))

       (defun lcode-find (inst mem pc)
         "the block of instance INST at PC (its memory MEM), or none: it is
          to be translated (lcode-commit)"
         (declare (type u32 inst pc) (type ,mem-type mem))
         (let* ((f (lcode-fast inst pc))
                (hit (and (= (aref *lcode-ftag* f) (1+ pc)) (lcode-fresh-p inst mem f pc))))
           (when (and hit (= *lcode-check* 1) (not (lcode-same-p (aref *lcode-fslot* f) mem pc)))
             (lcode-stale inst pc)
             (lcode-bump-pages inst (lcode-range-pages pc (* +lcode-insn-bytes+ (aref *lcode-len* (aref *lcode-fslot* f)))))
             (setq hit nil))
           (if hit
               (aref *lcode-fslot* f)
               (let ((s (lcode-probe mem pc)))
                 (if (= s +lcode-none+)
                     s
                     (progn (host-rec-count-add +lcode-count-found+ 1)
                            (lcode-checked inst mem pc s)))))))

       (defun lcode-reference-probe (inst pc left)
         "reference of the local-code fast-table probe for instance INST at PC within LEFT instructions:
          returns the target slot when the fast entry matches PC, is not marked noprobe, fits in LEFT,
          and its pages hold the images it was filled on; else +lcode-none+"
         (declare (type u32 inst pc left))
         (let* ((mpc (logand pc +lcode-addr-mask+))
                (f (lcode-fast inst mpc)))
           (declare (type u32 mpc f))
           (if (/= (aref *lcode-ftag* f) (1+ mpc))
               +lcode-none+
               (let* ((slot (aref *lcode-fslot* f))
                      (e (aref *lcode-fepoch* f))
                      (len (aref *lcode-len* slot)))
                 (declare (type u32 slot) (type u64 e) (type u8 len))
                 (if (or (/= (aref *lcode-noprobe* slot) 0) (= len 0) (> len left))
                     +lcode-none+
                     (let ((names (aref *lcode-fnames* f)) (base (* inst +lcode-names+)))
                       (declare (type u32 names base))
                       (if (and (<= (aref *lcode-stamp* (+ base (logand names #xFF))) e)
                                (<= (aref *lcode-stamp* (+ base (ash names -8))) e))
                           (progn (setq *ref-chain-probed* (+ *ref-chain-probed* 1)) slot)
                           +lcode-none+)))))))

       (defun lcode-room-p (n)
         "can a block of N words go in without dropping every block?"
         (declare (type u32 n))
         (and (< *lcode-held* +lcode-held-max+) (<= (+ *lcode-used* n) +lcode-pool-words+)))

       (defun lcode-insert (inst mem pc n entry mask cell &optional (noprobe 0))
         "the block of N words at PC of INST, its code at ENTRY in the region,
          MASK its native instructions, CELL its first link cell, and NOPROBE
          (1 when links and probes must not enter it) -> its slot"
         (declare (type u32 inst pc n entry cell) (type u64 mask) (type u8 noprobe) (type ,mem-type mem))
         (let* ((w0 (,fetch mem (logand pc +lcode-addr-mask+)))
                (s (lcode-home pc w0)) (at *lcode-used*))
           (declare (type ,word w0) (type u32 s at))
           (loop (when (= (aref *lcode-tag* s) 0) (return))
                 (setq s (logand (1+ s) (- +lcode-slots+ 1))))
           (dotimes (i n)
             (setf (aref *lcode-pool* (+ at i)) (,fetch mem (logand (+ pc (* +lcode-insn-bytes+ i)) +lcode-addr-mask+))))
           (setf (aref *lcode-held-at* *lcode-held*) s
                 (aref *lcode-at* s) at
                 (aref *lcode-len* s) n
                 (aref *lcode-noprobe* s) noprobe
                 (aref *lcode-entry* s) entry
                 (aref *lcode-mask* s) mask
                 (aref *lcode-cell* s) cell
                 (aref *lcode-known* s) *rec-blk-known*)
           (host-lcode-tag-set *lcode-tag* s (1+ pc))
           (setq *lcode-used* (+ at n)
                 *lcode-held* (+ *lcode-held* 1)
                 *lcode-blocks* (wrap 64 (+ *lcode-blocks* 1)))
           (lcode-checked inst mem pc s)))

       (defun lcode-commit (inst mem pc n entry mask &optional (cell 0) (noprobe 0))
         "the block just written in *rec-code* (*rec-pos* bytes, ENTRY its
          entry in them) for the N words at PC of INST, CELL its first link
          cell (a linking guest's; 0: none), NOPROBE 1 when links and probes
          must not enter it: copied to the region and put in the table -> its
          slot, or +rec-no-room+ when the region or a table is full. The
          translation lock held"
         (declare (type u32 inst pc n entry cell) (type u64 mask) (type u8 noprobe) (type ,mem-type mem))
         (if (rec-no-room-p *rec-pos* (if (lcode-room-p n) 2 1))
             +rec-no-room+
             (progn (rec-bytes-block pc)
                    (lcode-insert inst mem pc n (+ (rec-code-commit +rec-by-content+) entry) mask cell noprobe))))

       (defun lcode-count-run (slot n)
         "count a run of block SLOT that ran N guest instructions (the first N)"
         (declare (type u32 slot n))
         (host-rec-count-add +lcode-count-entered+ 1)
         (host-rec-count-add +lcode-count-ran+ n)
         (host-rec-count-add +lcode-count-ran-native+
                             (logcount (if (>= n 64)
                                           (aref *lcode-mask* slot)
                                           (logand (aref *lcode-mask* slot) (- (ash 1 n) 1)))))
         n))))
