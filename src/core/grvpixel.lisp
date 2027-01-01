;;;; grvpixel.lisp - a pixel's instructions as grv nodes: each body cut at its memory reads, its values proved plans, its reads the host's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's pixel is a program of instructions (src/isa/psxgpu/pixel.lisp is the example): a word is a stage's number
;;;; and a register of the machine, the state a DEFREGS, a memory a file of it by its name. From the same bodies that
;;;; DEFINE-EXECUTOR runs, this makes the graph:
;;;;
;;;;   (define-pixel-nodes NAME ISA :read READ)   the function (NAME word nodes): what the instruction WORD writes, each
;;;;                                              register's node in NODES in the place of its old one
;;;;   (pixel-register NAME file [number])        a register's place in NODES
;;;;   *PIXEL-STORE-N*                            how many stores the program made since (PIXEL-BEGIN), in their order, and of
;;;;                                              each *PIXEL-STORE-PLACE*, -VALUE* and -WHEN*, a node (WHEN 0 or 1), and
;;;;                                              *PIXEL-STORE-STORAGE*, the number of its memory
;;;;   *PIXEL-STORE-KEEP*                         and of each the bits of its word that are not this pixel's, a node: 0 where
;;;;                                              the word is all its own (*PIXEL-MERGE*)
;;;;   (pixel-storage NAME file)                  that number for a memory, by any of its names
;;;;
;;;;   (NAME-kind word)                           which instruction WORD is, a number, or -1
;;;;
;;;; *PIXEL-WHY* is 0 after a program, or why it is no graph.
;;;;
;;;; A word's fields are constants of the graph, so that each word is a program of its own. Where many words of one
;;;; instruction come by (a primitive's colour, its texture's page), the host gives the word as nodes instead, 32 bits each
;;;; from the lowest: *PIXEL-WORD-N* how many, *PIXEL-WORD-NODES* what they are. Then the fields are read from those, WORD
;;;; only chooses the instruction, and programs of the same NAME-KINDs are one graph.
;;;;
;;;; READ is the host's: (READ memory place) is the form of the node of the word of MEMORY at the node PLACE, MEMORY the
;;;; name that the body uses. A buffer, a texture, a constant bank or the target itself: the same body serves each.
;;;; PIXEL-BUFFER-WORD is the reading of a buffer.
;;;;
;;;; A kit has no search in it: the function is written out for it once a build (cmake/pixelnodes.lisp), its reads calls of
;;;; PIXEL-WORD, which the host defines again.
;;;;
;;;; Which instruction a word is, DECODE-TREE says, as for the executor: of two that take it, the more exact one. All of a
;;;; body is known when this is expanded: BODY-CUT's steps, each value's plan by BODY-PLAN on the ranges of
;;;; its operands, a register's and a memory's from its width (DEFREGS), a step's from the step itself. So a register says
;;;; its width as the machine has it: 5 bits for a channel of 5 bits, whatever holds it. A write that can be wider than
;;;; that stops the build, as does a place that can leave its memory, and a body that is refused.
;;;;
;;;; A store is not made here, since a host writes its target in its own way. But a later instruction of the same pixel
;;;; that reads that storage, by whatever name, must see it (the GS's depth and colour may be one word): the read is then
;;;; the value stored where the places are equal and the store is made.
;;;;
;;;; A pixel can be a part of a word, whose other pixels a graphics chip draws at the same time. A rule says so by its value,
;;;; (logior (logand OLD KEEP) NEW), OLD the word read at the store's own place. *PIXEL-MERGE* 1 has OLD be 0 there: the value
;;;; is NEW, and the host changes the word's other bits in one step with whoever else does (an AND and an OR), or stores the
;;;; whole word where KEEP is 0.
;;;;
;;;; Another pixel's store is another matter, since a graphics chip runs them at once. A memory that is stored to is read by
;;;; the same name only at the store's own place; at any other it has another name, a view, and is what it was before the
;;;; program began (the PS1 draws into TARGET and reads its texels from VRAM). So all the places of a program under a name
;;;; that it stores by have to be one node, equal places being that; else the program is no graph (*PIXEL-WHY* 3).

(in-package :core)

(defconstant +pixel-stores+ 8 "the stores of one pixel's program at most")
(declaim (type (simple-array u32 (8)) *pixel-store-storage* *pixel-store-place* *pixel-store-value* *pixel-store-when* *pixel-store-keep*)
         (type bit *pixel-merge*)
         (type (simple-array u32 (16)) *pixel-own-place* *pixel-own-use*) (type u32 *pixel-store-n* *pixel-why*))
(defvar *pixel-store-storage* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *pixel-store-place* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *pixel-store-value* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *pixel-store-when* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *pixel-store-keep* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *pixel-merge* 0 "1: the host puts a store's value and the word's other bits together, so the rules do not read them")
(defvar *pixel-own-place* (make-array 16 :element-type 'u32 :initial-element 0) "the place of each memory name that is stored by, its node + 1")
(defvar *pixel-own-use* (make-array 16 :element-type 'u32 :initial-element 0) "bit 0 the program stores by that name, bit 1 it has two places")
(defparameter *pixel-store-n* 0)
(defparameter *pixel-why* 0 "0, or why a program is no graph: 1 a word of no instruction, 2 too many stores, 3 a memory that it stores
 to has a second place under the same name, 4 no host reads its memories, 5 it reads
 a register that has no value, *PIXEL-UNSET*, 6 the place it draws by does not give it a memory that it reads")
(defconstant +pixel-unset+ #xFFFFFFFF "what NODES has for a register without a value, where the caller wants that seen")
(declaim (type u32 *pixel-unset*))
(defparameter *pixel-unset* 0 "the number (PIXEL-REGISTER) of the register that was read without a value")

(defun pixel-given (node number)
  "NODE, the register NUMBER's; a register without a value is said by *PIXEL-WHY* 5"
  (declare (type u32 node number))
  (if (/= node +pixel-unset+)
      node
      (progn (when (= *pixel-why* 0) (setq *pixel-why* 5 *pixel-unset* number))
             (grv "const" :imm 0))))

(defun pixel-begin ()
  "a new pixel's program: no stores yet"
  (setq *pixel-store-n* 0 *pixel-why* 0)
  (dotimes (i 16) (setf (aref *pixel-own-place* i) 0 (aref *pixel-own-use* i) 0))
  nil)

(defun pixel-own (name place use)
  "the program stores to (USE 1) or reads (0) the memory NAME (a number), which some instruction stores to, at the node PLACE"
  (declare (type u32 name place use))
  (let ((p (aref *pixel-own-place* name)))
    (declare (type u32 p))
    (cond ((= p 0) (setf (aref *pixel-own-place* name) (1+ place)))
          ((/= p (1+ place)) (setf (aref *pixel-own-use* name) (logior (aref *pixel-own-use* name) 2))))
    (setf (aref *pixel-own-use* name) (logior (aref *pixel-own-use* name) use))
    ;; a program that stores to none of it may read wherever it likes
    (when (and (= (aref *pixel-own-use* name) 3) (= *pixel-why* 0)) (setq *pixel-why* 3)))
  nil)

(defun pixel-store (storage place value when keep)
  (declare (type u32 storage place value when keep))
  (if (>= *pixel-store-n* +pixel-stores+)
      (setq *pixel-why* 2)
      (let ((i *pixel-store-n*))
        (declare (type u32 i))
        (setf (aref *pixel-store-storage* i) storage (aref *pixel-store-place* i) place
              (aref *pixel-store-value* i) value (aref *pixel-store-when* i) when (aref *pixel-store-keep* i) keep)
        (setq *pixel-store-n* (1+ i))))
  nil)

(defun pixel-seen (storage place word)
  "WORD, read from STORAGE at PLACE, or what this pixel stored there before"
  (declare (type u32 storage place word))
  (dotimes (i *pixel-store-n*)
    (when (= (aref *pixel-store-storage* i) storage)
      (setq word (grv "select" (grv "band" (grv "eq" place (aref *pixel-store-place* i))
                                    (grv "ne" (aref *pixel-store-when* i) (grv "const" :imm 0)))
                      (aref *pixel-store-value* i) word))))
  word)

(declaim (notinline pixel-word))
(defun pixel-word (memory width place)
  "the node of the word of WIDTH bits at the node PLACE of the memory number MEMORY (its place among the storages of
   *PIXEL-PROGRAMS*): the host's, defined again by the presenter that has the memories"
  (declare (type u32 memory width place) (ignore memory width place))
  (host-write-string "pixel-word: no host of a pixel's memories is loaded") (host-newline)
  (setq *pixel-why* 4)
  0)

(defun pixel-const (x) (declare (type u32 x)) (grv-node (grv-kind "const") +grv-u32+ x 0 0 0 0))

(declaim (type (simple-array u32 (4)) *pixel-word-nodes*) (type (integer 0 4) *pixel-word-n*))
(defvar *pixel-word-nodes* (make-array 4 :element-type 'u32 :initial-element 0) "the nodes of the instruction's word, the lowest 32 bits first")
(defparameter *pixel-word-n* 0 "how many of them there are, or 0: the word's fields are constants")

(defun pixel-field (value at width)
  "the node of a field of the instruction's word, WIDTH bits from bit AT on, whose value in the word itself is VALUE"
  (declare (type u32 value) (type (integer 0 127) at) (type (integer 1 32) width))
  (if (= *pixel-word-n* 0)
      (pixel-const value)
      (let* ((k (ash at -5)) (s (logand at 31)) (low (grv "shr" (aref *pixel-word-nodes* k) (pixel-const s)))
             (all (if (> (+ s width) 32) (grv "or" low (grv "shl" (aref *pixel-word-nodes* (1+ k)) (pixel-const (- 32 s)))) low)))
        (declare (type u32 k s low all))
        (if (= width 32) all (grv "and" all (pixel-const (- (ash 1 width) 1)))))))

(defun pixel-buffer-word (binding width place)
  "the node of the word of WIDTH bits (8, 16, 32) number PLACE of the buffer BINDING: a load is a dword, the lowest first"
  (declare (type u32 binding width place))
  (let* ((k (case width (8 2) (16 1) (t 0)))                                 ; 2^K words a dword
         (state (grv-node (grv-kind "state0") +grv-state+ binding 0 0 0 0))
         (at (grv "shl" (grv "shr" place (pixel-const k)) (pixel-const 2)))
         (dword (grv-node (grv-kind "load") +grv-u32+ binding state at 0 2)))
    (declare (type u32 k state at dword))
    (if (= k 0)
        dword
        (grv "and" (grv "shr" dword (grv "shl" (grv "and" place (pixel-const (- (ash 1 k) 1))) (pixel-const (- 5 k))))
             (pixel-const (- (ash 1 width) 1))))))

(defconstant +pixel-vals-cap+ 4096 "maximum intermediate grv node slots used while executing one pixel instruction")
(defconstant +pxop-given+ 1)
(defconstant +pxop-field+ 2)
(defconstant +pxop-const-small+ 3)
(defconstant +pxop-const-u32+ 4)
(defconstant +pxop-const-bool+ 5)
(defconstant +pxop-const-u64+ 6)
(defconstant +pxop-grv1+ 7)
(defconstant +pxop-grv2+ 8)
(defconstant +pxop-grv3+ 9)
(defconstant +pxop-region-open+ 10)
(defconstant +pxop-stage-close+ 11)
(defconstant +pxop-gamma+ 12)
(defconstant +pxop-read+ 13)
(defconstant +pxop-own+ 14)
(defconstant +pxop-write-store+ 15)

(declaim (type (simple-array u32 (4096)) *pixel-vals*)
         (type u8 *pixel-read-need*)
         (type u32 *pixel-read-mem* *pixel-read-storage* *pixel-read-dst* *pixel-read-place*))
(defvar *pixel-vals* (make-array 4096 :element-type 'u32 :initial-element 0)
  "scratch grv node IDs while interpreting one pixel instruction's packed bytecode")
(defparameter *pixel-read-need* 0 "1 when PIXEL-EXEC-STEP paused at a +PXOP-READ+ awaiting caller's :READ")
(defparameter *pixel-read-mem* 0 "memory index (0..M-1) of the paused +PXOP-READ+")
(defparameter *pixel-read-storage* 0 "storage index of the paused +PXOP-READ+")
(defparameter *pixel-read-dst* 0 "destination slot in *PIXEL-VALS* of the paused +PXOP-READ+")
(defparameter *pixel-read-place* 0 "grv node ID of the place for the paused +PXOP-READ+")

(defun pixel-word-field (lo hi at w)
  "Extract W bits (1..32) from bit AT (0..127) of the 128-bit instruction word (LO, HI)."
  (declare (type u64 lo hi) (type u32 at w))
  (let ((raw (cond ((>= at 64)
                    (ash hi (- (the (signed-byte 32) (- at 64)))))
                   ((<= (+ at w) 64)
                    (ash lo (- (the (signed-byte 32) at))))
                   (t
                    (let ((s (- 64 at)))
                      (declare (type u32 s))
                      (logior (ash lo (- (the (signed-byte 32) at)))
                              (ash hi s)))))))
    (declare (type u64 raw))
    (if (= w 32)
        (wrap 32 raw)
        (logand (wrap 32 raw) (- (ash 1 w) 1)))))

(defun pixel-exec-finish-read (raw)
  "Complete a paused +PXOP-READ+ with the caller's :READ result node RAW."
  (declare (type u32 raw))
  (let ((dst *pixel-read-dst*))
    (declare (type u32 dst))
    (when (< dst +pixel-vals-cap+)
      (setf (aref *pixel-vals* dst) (pixel-seen *pixel-read-storage* *pixel-read-place* raw))))
  (setq *pixel-read-need* 0)
  nil)

(defun pixel-exec-step (ops pc end lo hi nodes)
  "Execute packed pixel-node bytecode OPS[PC..END) for instruction word (LO, HI) into NODES.
   Returns END when done, or the next PC with *PIXEL-READ-NEED* = 1 when paused at a +PXOP-READ+."
  (declare (type u32 pc end)
           (type u64 lo hi))
  (setq *pixel-read-need* 0)
  (loop while (< pc end) do
    (let* ((h (aref ops pc))
           (op (logand h 15))
           (dst (ash h -16)))
      (declare (type u32 h op dst))
      (case op
        (1 ;; +pxop-given+: reg(12b), dst(16b)
         (let ((reg (logand (ash h -4) #xFFF)))
           (declare (type u32 reg))
           (setf (aref *pixel-vals* dst) (pixel-given (aref nodes reg) reg)))
         (setq pc (+ pc 1)))
        (2 ;; +pxop-field+: at(7b), w-1(5b), dst(16b)
         (let ((at (logand (ash h -4) #x7F))
               (w (+ (logand (ash h -11) #x1F) 1)))
           (declare (type u32 at w))
           (setf (aref *pixel-vals* dst) (pixel-field (pixel-word-field lo hi at w) at w)))
         (setq pc (+ pc 1)))
        (3 ;; +pxop-const-small+: imm12(12b), dst(16b)
         (setf (aref *pixel-vals* dst) (pixel-const (logand (ash h -4) #xFFF)))
         (setq pc (+ pc 1)))
        (4 ;; +pxop-const-u32+: dst(16b), w1=imm32
         (setf (aref *pixel-vals* dst) (pixel-const (aref ops (+ pc 1))))
         (setq pc (+ pc 2)))
        (5 ;; +pxop-const-bool+: bit(12b), dst(16b)
         (setf (aref *pixel-vals* dst) (grv-make (grv-kind "const") +grv-bool+ (logand (ash h -4) #xFFF) 0 0 0 0))
         (setq pc (+ pc 1)))
        (6 ;; +pxop-const-u64+: dst(16b), w1=lo, w2=hi
         (let ((w1 (aref ops (+ pc 1)))
               (w2 (aref ops (+ pc 2))))
           (declare (type u32 w1 w2))
           (setf (aref *pixel-vals* dst) (grv-const64 (logior (the u64 w1) (ash (the u64 w2) 32)))))
         (setq pc (+ pc 3)))
        (7 ;; +pxop-grv1+: kind(8b), type(4b), dst(16b), w1=a(16b)
         (let ((kind (logand (ash h -4) #xFF))
               (ty (logand (ash h -12) #xF))
               (a (logand (aref ops (+ pc 1)) #xFFFF)))
           (declare (type u32 kind ty a))
           (setf (aref *pixel-vals* dst) (grv-node kind ty 0 (aref *pixel-vals* a) 0 0 1)))
         (setq pc (+ pc 2)))
        (8 ;; +pxop-grv2+: kind(8b), type(4b), dst(16b), w1=a|(b<<16)
         (let* ((kind (logand (ash h -4) #xFF))
                (ty (logand (ash h -12) #xF))
                (w1 (aref ops (+ pc 1)))
                (a (logand w1 #xFFFF))
                (b (ash w1 -16)))
           (declare (type u32 kind ty w1 a b))
           (setf (aref *pixel-vals* dst) (grv-node kind ty 0 (aref *pixel-vals* a) (aref *pixel-vals* b) 0 2)))
         (setq pc (+ pc 2)))
        (9 ;; +pxop-grv3+: kind(8b), type(4b), dst(16b), w1=a|(b<<16), w2=c
         (let* ((kind (logand (ash h -4) #xFF))
                (ty (logand (ash h -12) #xF))
                (w1 (aref ops (+ pc 1)))
                (a (logand w1 #xFFFF))
                (b (ash w1 -16))
                (c (logand (aref ops (+ pc 2)) #xFFFF)))
           (declare (type u32 kind ty w1 a b c))
           (setf (aref *pixel-vals* dst) (grv-node kind ty 0 (aref *pixel-vals* a) (aref *pixel-vals* b) (aref *pixel-vals* c) 3)))
         (setq pc (+ pc 3)))
        (10 ;; +pxop-region-open+: dst(16b)
         (setf (aref *pixel-vals* dst) (grv-region-open))
         (setq pc (+ pc 1)))
        (11 ;; +pxop-stage-close+: reg-slot(16b), w1=val-slot
         (let ((vslot (logand (aref ops (+ pc 1)) #xFFFF)))
           (declare (type u32 vslot))
           (grv-stage 0 (aref *pixel-vals* vslot))
           (grv-region-close (aref *pixel-vals* dst) 1))
         (setq pc (+ pc 2)))
        (12 ;; +pxop-gamma+: type(12b), dst(16b), w1=pred|(rt<<16), w2=re
         (let* ((ty (logand (ash h -4) #xFFF))
                (w1 (aref ops (+ pc 1)))
                (pslot (logand w1 #xFFFF))
                (rtslot (ash w1 -16))
                (reslot (logand (aref ops (+ pc 2)) #xFFFF)))
           (declare (type u32 ty w1 pslot rtslot reslot))
           (setf (aref *pixel-vals* dst)
                 (grv-out (grv-gamma (aref *pixel-vals* pslot) (aref *pixel-vals* rtslot) (aref *pixel-vals* reslot)) 0 ty)))
         (setq pc (+ pc 3)))
        (13 ;; +pxop-read+: mem-id(6b), storage(5b), merge(1b), dst(16b), w1=place-slot
         (let* ((mem-id (logand (ash h -4) #x3F))
                (storage (logand (ash h -10) #x1F))
                (merge (logand (ash h -15) 1))
                (plslot (logand (aref ops (+ pc 1)) #xFFFF)))
           (declare (type u32 mem-id storage merge plslot))
           (if (and (= merge 1) (= *pixel-merge* 1))
               (progn
                 (setf (aref *pixel-vals* dst) (pixel-const 0))
                 (setq pc (+ pc 2)))
               (progn
                 (setq *pixel-read-need* 1
                       *pixel-read-mem* mem-id
                       *pixel-read-storage* storage
                       *pixel-read-dst* dst
                       *pixel-read-place* (aref *pixel-vals* plslot))
                 (return-from pixel-exec-step (+ pc 2))))))
        (14 ;; +pxop-own+: own-name(11b), use(1b), place-slot(16b)
         (let ((own-name (logand (ash h -4) #x7FF))
               (use (logand (ash h -15) 1)))
           (declare (type u32 own-name use))
           (pixel-own own-name (aref *pixel-vals* dst) use))
         (setq pc (+ pc 1)))
        (15 ;; +pxop-write-store+: sub=0 WRITE (1 word), sub=1 STORE (3 words)
         (let ((arg (logand (ash h -4) #x7FF))
               (sub (logand (ash h -15) 1)))
           (declare (type u32 arg sub))
           (if (= sub 0)
               (progn
                 (setf (aref nodes arg) (aref *pixel-vals* dst))
                 (setq pc (+ pc 1)))
               (let* ((w1 (aref ops (+ pc 1)))
                      (vslot (logand w1 #xFFFF))
                      (wslot (ash w1 -16))
                      (kslot (logand (aref ops (+ pc 2)) #xFFFF)))
                 (declare (type u32 w1 vslot wslot kslot))
                 (pixel-store arg (aref *pixel-vals* dst) (aref *pixel-vals* vslot)
                              (aref *pixel-vals* wslot) (aref *pixel-vals* kslot))
                 (setq pc (+ pc 3))))))
        (t
         (setq *pixel-why* 1)
         (return-from pixel-exec-step end)))))
  pc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-nodes pixel-register pixel-registers pixel-storage *pixel-store-storage* pixel-begin pixel-const pixel-word pixel-field pixel-seen *pixel-word-nodes* *pixel-word-n* pixel-given +pixel-unset+ *pixel-unset* pixel-buffer-word *pixel-store-n*
            *pixel-store-place* *pixel-store-value* *pixel-store-when* *pixel-store-keep* *pixel-merge* *pixel-why*
            pixel-exec-step pixel-exec-finish-read *pixel-read-need* *pixel-read-mem* *pixel-read-place*))

  (defvar *pixel-programs* nil "((name isa ((file . number) ...) (storage ...) ((instruction kind word reads writes fields) ...)) ...): DEFINE-PIXEL-NODES's.
   KIND is NAME-KIND's number, WORD the instruction with its fields 0, READS and WRITES are places in the registers' list, and FIELDS
   ((field at width) ...), a part of the word that has no name among them, or nil: the rule reads nothing of its word")

  (defun pixel-stored-names (cuts)
    "the memory names that the instructions of CUTS store by"
    (let ((names (remove-duplicates (loop for c in cuts append (loop for s in (second c) when (eq (car s) :store) collect (second s))))))
      (when (> (length names) 16) (error "~D memories are stored to, 16 are taken: ~S" (length names) names))
      names))

  (defvar *pixel-stored* nil "PIXEL-STORED-NAMES of the program being made")

  (defun pixel-kept (old v steps)
    "KEEP where the value V of STEPS is (logior (logand OLD KEEP) NEW) and nothing else has OLD, or nil"
    (labels ((times (x) (cond ((consp x) (reduce #'+ (mapcar #'times x))) ((eq x old) 1) (t 0))))
      (let ((x (third (find-if (lambda (s) (and (eq (first s) :value) (eq (second s) v))) steps))))
        (and (consp x) (eq (first x) 'logior) (= (length x) 3)
             (let ((kept (second x)))
               (and (consp kept) (eq (first kept) 'logand) (= (length kept) 3) (eq (second kept) old)
                    ;; once where it is read, and once here
                    (= (times steps) 2) (third kept)))))))

  (defun pixel-insn-ops-1 (cut isa registers storages read-mems)
    "Compile instruction CUT into a packed u32 bytecode word list, throwing BODY-CUT on refusal.
     READ-MEMS is a cons pair (list-of-read-memory-symbols) updated with any memory read."
    (destructuring-bind (insn steps operands) cut
      (let* ((isa-obj (find-isa isa))
             (key (isa-state isa-obj))
             (word-bits (isa-word-bits isa-obj))
             (named (multiple-value-list (pixel-word-fields steps))) (steps (second named)) (fields (append (insn-fields insn) (first named)))
             (ranges (append (loop for ((file) . v) in operands collect (list v 0 (1- (regs-limit key file))))
                             (loop for (f nil w) in fields collect (list f 0 (1- (ash 1 w))))))
             (env nil)
             (const-slots nil)
             (next-slot 0)
             (ops nil)
             (writes nil)
             ;; ((v old keep) ...): the store of V is what it keeps of OLD, the word read at its place, and what is new
             (merges (loop for (kind memory place v) in steps when (eq kind :store)
                           append (loop for (k old m p) in steps when (and (eq k :read) (same-name-p m memory) (eql p place))
                                        append (let ((keep (pixel-kept old v steps))) (when keep (list (list v old keep))))))))
        (labels ((alloc-slot ()
                   (let ((s next-slot))
                     (when (>= s +pixel-vals-cap+)
                       (error "pixel-nodes ~S ~S: needs more than ~D temp slots" isa (insn-name insn) +pixel-vals-cap+))
                     (incf next-slot)
                     s))
                 (emit-word (w) (push (ldb (byte 32 0) w) ops))
                 (emit-hdr (op mid dst)
                   (when (>= dst 65536) (error "pixel-nodes: slot ~D exceeds 16 bits" dst))
                   (emit-word (logior op (ash mid 4) (ash dst 16))))
                 (emit-const (x kind)
                   (let* ((ck (cons kind (if (eq kind :u64) (ldb (byte 64 0) x) (ldb (byte 32 0) x))))
                          (hit (assoc ck const-slots :test #'equal)))
                     (if hit
                         (cdr hit)
                         (let ((dst (alloc-slot)))
                           (case kind
                             (:bool
                              (emit-hdr +pxop-const-bool+ (if (/= x 0) 1 0) dst))
                             (:u64
                              (emit-hdr +pxop-const-u64+ 0 dst)
                              (emit-word (ldb (byte 32 0) x))
                              (emit-word (ldb (byte 32 32) x)))
                             (t
                              (let ((v (ldb (byte 32 0) x)))
                                (if (<= v #xFFF)
                                    (emit-hdr +pxop-const-small+ v dst)
                                    (progn
                                      (emit-hdr +pxop-const-u32+ 0 dst)
                                      (emit-word v))))))
                           (push (cons ck dst) const-slots)
                           dst))))
                 (in-p (v x) (if (consp x) (some (lambda (y) (in-p v y)) x) (eq v x)))
                 (slot-of (v)
                   (if (integerp v)
                       (emit-const v :u32)
                       (or (cdr (assoc v env)) (error "grvpixel: unknown operand ~S in ~S" v (insn-name insn)))))
                 (range (v) (if (integerp v) (list v v) (cdr (assoc v ranges))))
                 (bind-var (v slot lo hi)
                   (push (cons v slot) env)
                   (push (list v lo hi) ranges))
                 (compile-plan (plan kind)
                   (let ((done nil))
                     (labels ((emit (p k)
                                (cond
                                  ((eq (car p) :leaf)
                                   (let ((x (second p)))
                                     (if (integerp x)
                                         (emit-const x k)
                                         (or (cdr (assoc x env))
                                             (error "grvpixel: a leaf ~S of no operand" x)))))
                                  ((cdr (assoc p done :test #'equal)))
                                  ((eq (car p) :gamma)
                                   (destructuring-bind (c x y) (rest p)
                                     (let ((pslot (compile-plan c :bool))
                                           (rt (alloc-slot)))
                                       (emit-hdr +pxop-region-open+ 0 rt)
                                       (let ((vx (let ((const-slots const-slots)) (compile-plan x k))))
                                         (emit-hdr +pxop-stage-close+ 0 rt)
                                         (emit-word vx))
                                       (let ((re (alloc-slot)))
                                         (emit-hdr +pxop-region-open+ 0 re)
                                         (let ((vy (let ((const-slots const-slots)) (compile-plan y k))))
                                           (emit-hdr +pxop-stage-close+ 0 re)
                                           (emit-word vy))
                                         (let ((dst (alloc-slot))
                                               (ty (if (eq k :bool) +grv-bool+ +grv-u32+)))
                                           (emit-hdr +pxop-gamma+ ty dst)
                                           (emit-word (logior pslot (ash rt 16)))
                                           (emit-word re)
                                           (push (cons p dst) done)
                                           dst)))))
                                  (t
                                   (let* ((kname (second p))
                                          (okinds (fourth p))
                                          (args (cddddr p))
                                          (params (grv-kind-prop kname :params))
                                          (n (length params)))
                                     (unless (and (= (length args) n) (= (length okinds) n))
                                       (body-cut-refuse "grv op arity mismatch: kind, expected, args, kinds"
                                                        kname n (length args) (length okinds)))
                                     (when (or (< n 1) (> n 3))
                                       (body-cut-refuse "unsupported grv op arity for pixel bytecode: kind, nargs" kname n))
                                     (let* ((aslots (mapcar #'emit args okinds))
                                            (knum (grv-kind-number kname))
                                            (tnum (grv-type-number kname))
                                            (dst (alloc-slot)))
                                       (when (or (>= knum 256) (>= tnum 16))
                                         (body-cut-refuse "unsupported grv op for pixel bytecode: kind, kind-num, type-num"
                                                          kname knum tnum))
                                       (let ((mid (logior knum (ash tnum 8))))
                                         (ecase n
                                           (1 (emit-hdr +pxop-grv1+ mid dst)
                                              (emit-word (first aslots)))
                                           (2 (emit-hdr +pxop-grv2+ mid dst)
                                              (emit-word (logior (first aslots) (ash (second aslots) 16))))
                                           (3 (emit-hdr +pxop-grv3+ mid dst)
                                              (emit-word (logior (first aslots) (ash (second aslots) 16)))
                                              (emit-word (third aslots)))))
                                       (push (cons p dst) done)
                                       dst))))))
                       (emit plan kind))))
                 (intern-read-mem (memory)
                   (let ((pos (position memory (car read-mems) :test #'same-name-p)))
                     (or pos
                         (let ((idx (length (car read-mems))))
                           (when (>= idx 64) (error "grvpixel: too many read memories (~D >= 64)" idx))
                           (setf (car read-mems) (append (car read-mems) (list memory)))
                           idx)))))
          ;; 1. Operand register reads
          (dolist (op operands)
            (let* ((r (car op)) (v (cdr op))
                   (n (position r registers :test #'equal))
                   (dst (alloc-slot)))
              (when (>= n 4096) (error "grvpixel: register index ~D >= 4096" n))
              (emit-hdr +pxop-given+ n dst)
              (push (cons v dst) env)))
          ;; 2. Instruction word fields
          (let ((max-bit (min word-bits 128)))
            (dolist (fld fields)
              (destructuring-bind (f at w) fld
                (let ((dst (alloc-slot)))
                  (when (or (< at 0) (< w 1) (> w 32) (> (+ at w) max-bit))
                    (body-cut-refuse "pixel field out of word range: field, start, width, max-bit" f at w max-bit))
                  (emit-hdr +pxop-field+ (logior at (ash (- w 1) 7)) dst)
                  (push (cons f dst) env)))))
          ;; 3. Steps (same order as original binds + deferred writes)
          (labels ((inside (memory place)
                     (destructuring-bind (lo hi) (range place)
                       (let ((n (rf-count (regs-file key memory))))
                         (unless (and (<= 0 lo) (< hi n))
                           (body-cut-refuse "a place that can leave its memory: from, to, the memory's words" lo hi memory n)))))
                   (fits (file v)
                     (destructuring-bind (lo hi) (range v)
                       (unless (and (<= 0 lo) (< hi (regs-limit key file)))
                         (body-cut-refuse "a write wider than its register: from, to, the register, its values are below" lo hi file (regs-limit key file)))))
                   (storage (memory) (position (body-storage key memory) storages :test #'same-name-p))
                   (whole (x)
                     "the form X with the forms of the steps that it names"
                     (cond ((consp x) (cons (car x) (mapcar #'whole (cdr x))))
                           (t (let ((s (find-if (lambda (s) (and (eq (car s) :value) (eq (second s) x))) steps))) (if (and x s) (whole (third s)) x)))))
                   (value (v x)
                     "V is the form X, by its plan"
                     (let* ((used (remove-if-not (lambda (r) (in-p (first r) x)) ranges))
                            (plan (body-plan x used)))
                       (unless plan (body-cut-refuse "no plan for a value, and the form that has none" x *body-why*))
                       (multiple-value-bind (lo hi) (pixel-bounds x used)
                         (let ((slot (compile-plan plan :u32)))
                           (bind-var v slot lo hi))))))
            (dolist (s steps)
              (ecase (car s)
                (:value (value (second s) (third s)))
                (:read (destructuring-bind (v memory place when) (cdr s)
                         (let ((own-idx (position memory *pixel-stored* :test #'same-name-p)))
                           (when own-idx (push (list :own own-idx place 0) writes)))
                         (when (and when (destructuring-bind (lo hi) (range place) (not (and (<= 0 lo) (< hi (rf-count (regs-file key memory)))))))
                           (let ((at (intern (format nil "~A-HELD" v) :core)))
                             (value at `(if ,(whole when) ,(whole place) 0))
                             (setq place at)))
                         (inside memory place)
                         (let* ((st (storage memory))
                                (mid (intern-read-mem memory))
                                (mflag (if (find v merges :key #'second) 1 0))
                                (plslot (slot-of place))
                                (dst (alloc-slot)))
                           (when (>= st 32) (error "grvpixel: storage index ~D >= 32" st))
                           (emit-hdr +pxop-read+ (logior mid (ash st 6) (ash mflag 11)) dst)
                           (emit-word plslot)
                           (bind-var v dst 0 (1- (ash 1 (pixel-width key memory)))))))
                (:write (fits (car (second s)) (third s)) (push s writes))
                (:store (destructuring-bind (memory place v when) (cdr s)
                          (inside memory place) (fits memory v)
                          (push (list :own (position memory *pixel-stored* :test #'same-name-p) place 1) writes)
                          (let ((merge (find v merges :key #'first))
                                (kept (intern (format nil "~A-KEPT" v) :core)))
                            (when merge (value kept (third merge)))
                            (push (list :store (storage memory) place v (or when 1) (if merge kept 0)) writes))))))
            ;; 4. Deferred writes/owns/stores in original reverse order
            (dolist (w (reverse writes))
              (ecase (car w)
                (:write
                 (let ((reg (position (second w) registers :test #'equal))
                       (src (slot-of (third w))))
                   (when (>= reg 2048) (error "grvpixel: write register index ~D >= 2048" reg))
                   (emit-hdr +pxop-write-store+ reg src)))
                (:own
                 (destructuring-bind (own-idx place use) (cdr w)
                   (let ((plslot (slot-of place)))
                     (emit-hdr +pxop-own+ (logior own-idx (ash use 11)) plslot))))
                (:store
                 (destructuring-bind (st place val when keep) (cdr w)
                   (let ((plslot (slot-of place))
                         (vslot (slot-of val))
                         (wslot (slot-of when))
                         (kslot (slot-of keep)))
                     (when (>= st 2048) (error "grvpixel: store storage index ~D >= 2048" st))
                     (emit-hdr +pxop-write-store+ (logior st (ash 1 11)) plslot)
                     (emit-word (logior vslot (ash wslot 16)))
                     (emit-word kslot))))))
            (or (nreverse ops) (list 0)))))))

  (defun pixel-insn-form (cut isa registers storages read)
    "Compile CUT into packed bytecode words (non-nil on success), or nil when refused (*BODY-CUT-WHY*)."
    (declare (ignore read))
    (setq *body-cut-why* nil)
    (catch 'body-cut (pixel-insn-ops-1 cut isa registers storages (list nil)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pixel-reach-wrong (isa key cut)
    "nil when the reads of the instruction of CUT stay in the rectangles that DEFINE-PIXEL-REACH says, or what is wrong"
    (destructuring-bind (insn steps operands) cut
      (let* ((named (multiple-value-list (pixel-word-fields steps))) (steps (second named)) (fields (append (insn-fields insn) (first named)))
             (widths (append (loop for ((file) . v) in operands collect (cons v (pixel-width key file))) (loop for (f nil w) in fields collect (cons f w)))))
        (labels ((whole (x)
                   (cond ((consp x) (cons (car x) (mapcar #'whole (cdr x))))
                         (t (let ((s (find-if (lambda (s) (and (eq (car s) :value) (eq (second s) x))) steps))) (if (and x s) (whole (third s)) x))))))
          (dolist (s steps)
            (when (eq (car s) :read)
              (destructuring-bind (v memory place when) (cdr s)
                (declare (ignore v when))
                (let ((r (pixel-reach-of isa memory)))
                  (when r
                    (destructuring-bind (columns rows &rest insns) (cddr r)
                      (let ((own (or (assoc (insn-name insn) insns :test #'same-name-p)
                                     (return-from pixel-reach-wrong (format nil "~A reads ~A, and its reach is not declared" (insn-name insn) memory)))))
                        (destructuring-bind (x y w h) (rest own)
                          (let* ((at (whole place)) (k (1- (integer-length columns)))
                                 (inside `(b2i (and (< (logand (- (logand ,at ,(1- columns)) ,x) ,(1- columns)) ,w)
                                                    (< (logand (- (ash ,at ,(- k)) ,y) ,(1- rows)) ,h)))))
                            (unless (eq (car (funcall *body-prover* inside 1 widths nil 32)) :proved)
                              (return-from pixel-reach-wrong
                                (format nil "~A can read ~A outside of the reach declared for it: ~A" (insn-name insn) memory (rest own)))))))))))))
        nil)))))

(defmacro define-pixel-nodes (name isa &key read)
  (let* ((cuts (pixel-cuts isa)) (key (isa-state (find-isa isa))) (*pixel-stored* (pixel-stored-names cuts))
         (word-bits (isa-word-bits (find-isa isa)))
         (pkg (symbol-package name))
         (kind-name (intern (format nil "~A-KIND" name) pkg))
         (off-var (intern (format nil "*~A-OFF*" name) pkg))
         (ops-var (intern (format nil "*~A-OPS*" name) pkg))
         (registers (remove-duplicates (loop for (nil steps operands) in cuts
                                             append (mapcar #'car operands)
                                             append (loop for s in steps when (eq (car s) :write) collect (second s)))
                                       :test #'equal :from-end t))
         (storages (remove-duplicates (loop for (nil steps) in cuts
                                            append (loop for s in steps
                                                         when (eq (car s) :read) collect (body-storage key (third s))
                                                         when (eq (car s) :store) collect (body-storage key (second s))))))
         (instructions (loop for (i steps operands) in cuts
                             collect (labels ((number (r) (position r registers :test #'equal))
                                              (has (f x) (if (consp x) (some (lambda (y) (has f y)) x) (and x (symbolp x) (same-name-p f x)))))
                                       (destructuring-bind (parts seen) (multiple-value-list (pixel-word-fields steps))
                                         (let ((fields (append (insn-fields i) parts)))
                                           (list (insn-name i) (insn-index i) (insn-match i) (mapcar (lambda (o) (number (car o))) operands)
                                                 (loop for s in steps when (eq (car s) :write) collect (number (second s)))
                                                 (when (some (lambda (f) (has (first f) (remove :write seen :key #'car))) fields) fields)))))))
         (both (find-if (lambda (r) (member (car r) storages)) registers)))
    (dolist (c cuts) (let ((wrong (pixel-reach-wrong isa key c))) (when wrong (error "~S: ~A" isa wrong))))
    ;; a memory read or written at a constant number is a register to BODY-CUT: a computed place would not see it
    (when both (error "~S: the file ~S is used both as registers (~S) and at computed places" isa (car both) both))
    (let* ((insns (isa-insn-list isa))
           (n-insns (1+ (reduce #'max insns :key #'insn-index :initial-value -1)))
           (by-idx (make-array (max 1 n-insns) :initial-element nil))
           (read-mems (list nil))
           (all-ops nil)
           (offsets nil)
           (cur 0))
      (dolist (i insns)
        (let* ((cut (find i cuts :key #'first))
               (code (or (catch 'body-cut
                           (setq *body-cut-why* nil)
                           (pixel-insn-ops-1 cut isa registers storages read-mems))
                         (error "~S's ~S has no nodes: ~S" isa (insn-name i) *body-cut-why*))))
          (setf (aref by-idx (insn-index i)) code)))
      (dotimes (idx n-insns)
        (push cur offsets)
        (let ((code (aref by-idx idx)))
          (when (and code (not (equal code '(0))))
            (dolist (w code) (push w all-ops))
            (incf cur (length code)))))
      (unless (<= 0 cur #xFFFFFFFF)
        (error "~S: pixel-nodes bytecode table (~D words) exceeds u32 offset limit" isa cur))
      (push cur offsets)
      (let* ((off-list (nreverse offsets))
             (ops-list (or (nreverse all-ops) (list 0)))
             (n-off (length off-list))
             (n-ops (length ops-list))
             (rmems (car read-mems))
             (lo-form (if (> word-bits 64) '(ldb (byte 64 0) insn) 'insn))
             (hi-form (if (> word-bits 64) `(ldb (byte ,(- word-bits 64) 64) insn) 0)))
        `(progn
           (eval-when (:compile-toplevel :load-toplevel :execute)
             (setq *pixel-programs* (cons '(,name ,isa ,registers ,storages ,instructions) (remove ',name *pixel-programs* :key #'first))))
           (declaim (type (simple-array u32 (,n-off)) ,off-var)
                    (type (simple-array u32 (,n-ops)) ,ops-var))
           (defparameter ,off-var (make-array ,n-off :element-type 'u32 :initial-contents ',off-list))
           (defparameter ,ops-var (make-array ,n-ops :element-type 'u32 :initial-contents ',ops-list))
           (defun ,kind-name (insn)
             ,(format nil "which instruction of ~(~A~) INSN is, a number, or -1" isa)
             (declare (type (unsigned-byte ,word-bits) insn))
             ,(decode-tree insns 0 #'insn-index -1))
           (defun ,name (insn nodes)
             ,(format nil "what the instruction INSN of ~(~A~) writes, as nodes in NODES (PIXEL-REGISTER)" isa)
             (declare (type (unsigned-byte ,word-bits) insn) (type (simple-array u32 (,(length registers))) nodes))
             (let ((k (,kind-name insn)))
               (declare (type (signed-byte 32) k))
               (if (< k 0)
                   (setq *pixel-why* 1)
                   (let ((pc (aref ,off-var k))
                         (end (aref ,off-var (+ k 1)))
                         (lo ,lo-form)
                         (hi ,hi-form))
                     (declare (type u32 pc end) (type u64 lo hi))
                     ,(if rmems
                          `(loop
                             (setq pc (pixel-exec-step ,ops-var pc end lo hi nodes))
                             (when (= *pixel-read-need* 0) (return))
                             (let ((place *pixel-read-place*) (raw 0))
                               (declare (type u32 place raw))
                               (setq raw (case *pixel-read-mem*
                                           ,@(loop for m in rmems for mid from 0
                                                   collect `(,mid (,read ,m place)))
                                           (t 0)))
                               (pixel-exec-finish-read raw)))
                          `(pixel-exec-step ,ops-var pc end lo hi nodes)))))
             nil))))))

(defmacro pixel-registers (name) "how many registers NAME's NODES holds" (length (third (assoc name *pixel-programs*))))
(defmacro pixel-register (name file &optional number)
  (or (position (cons file number) (third (assoc name *pixel-programs*))
                :test (lambda (a b) (and (same-name-p (car a) (car b)) (eql (cdr a) (cdr b)))))
      (error "~S has no register ~S ~@[~S ~]that an instruction reads or writes" name file number)))
(defmacro pixel-storage (name file)
  (destructuring-bind (isa registers storages instructions) (cdr (assoc name *pixel-programs*))
    (declare (ignore registers instructions))
    (or (position (body-storage (isa-state (find-isa isa)) file) storages)
        (error "~S has no memory ~S that an instruction reads or writes" name file))))
