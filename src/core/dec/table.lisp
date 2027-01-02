;;;; table.lisp - the decompiler's operations and tables, which every pass of src/core/dec reads and writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One function at a time is lifted into values (DV-, in SSA form), blocks (DB-) and, once structured, statements
;;;; (DS-); DEC-BEGIN-FUNC empties those. What is the program's stays: functions (DF-), the calls between them (DC-),
;;;; the data they refer to (DR-), types and their fields (DT-, DM-), translation units (DU-) and text (DEC-TEXT).
;;;; Every index is a u32, 0 is none, and every table has a bound: a table that is full latches its -OVERFLOW-P, and
;;;; DEC-FULL-P says so for a function, which is then refused (DF-WHY), never written in part.
;;;;
;;;; Nothing here or in the files after it names an ISA, an ABI or a machine. What an instruction does is its
;;;; description's (lift.lisp, from DEFINSN), what a call passes its convention's (DEFABI).

(in-package :core.dec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The operations of a value, in the core vocabulary (docs/norm.md). Each: NAME (:args N) the operands (:n: a list in
  ;; the operand pool, DEC-ARG), :c the C operator or nil, :prec its precedence in C (15 binds tightest), :comm T when its
  ;; operands commute, :effect T when it is not pure (it stays in its block, in order), :bool T when its value is 0 or 1,
  ;; :float T when its operands are float patterns of the width.
  (defparameter *dec-ops*
    '((none) (const) (undef)
      (entry)                 ; what the register DV-IMM (DEC-REG-KEY) held at the function's start
      (arg)                   ; argument DV-IMM, by the convention
      (phi :args :n)
      (copy :args 1)
      (stack)                 ; the address of byte DV-IMM (signed) of the frame, 0 the stack pointer at the start
      (addr)                  ; the address DV-IMM of the image: a function's or a datum's
      (add :args 2 :c "+" :prec 12 :comm t) (sub :args 2 :c "-" :prec 12) (mul :args 2 :c "*" :prec 13 :comm t)
      (mulhs :args 2 :comm t) (mulhu :args 2 :comm t) ; the high half of the product of 2 x width bits
      (sdiv :args 2 :c "/" :prec 13) (udiv :args 2 :c "/" :prec 13)
      (srem :args 2 :c "%" :prec 13) (urem :args 2 :c "%" :prec 13)
      (neg :args 1 :c "-" :prec 14) (not :args 1 :c "~" :prec 14)
      (and :args 2 :c "&" :prec 8 :comm t) (or :args 2 :c "|" :prec 6 :comm t) (xor :args 2 :c "^" :prec 7 :comm t)
      (shl :args 2 :c "<<" :prec 11) (shr :args 2 :c ">>" :prec 11) (sar :args 2 :c ">>" :prec 11) (rol :args 2)
      (clz :args 1) (ctz :args 1) (popcnt :args 1) (bswap :args 1)
      (trunc :args 1) (zext :args 1) (sext :args 1) ; to the value's width, from the operand's
      (bits :args 2)                                ; the operand's bits from the constant B up, the value's width of them
      (concat :args 2)                              ; A above B
      (eq :args 2 :c "==" :prec 9 :comm t :bool t) (ne :args 2 :c "!=" :prec 9 :comm t :bool t)
      (slt :args 2 :c "<" :prec 10 :bool t) (sle :args 2 :c "<=" :prec 10 :bool t)
      (ult :args 2 :c "<" :prec 10 :bool t) (ule :args 2 :c "<=" :prec 10 :bool t)
      (lnot :args 1 :c "!" :prec 14 :bool t)
      (land :args 2 :c "&&" :prec 5 :bool t) (lor :args 2 :c "||" :prec 4 :bool t)
      (select :args 3)                              ; A != 0 ? B : C
      (fadd :args 2 :c "+" :prec 12 :comm t :float t) (fsub :args 2 :c "-" :prec 12 :float t)
      (fmul :args 2 :c "*" :prec 13 :comm t :float t) (fdiv :args 2 :c "/" :prec 13 :float t)
      (fneg :args 1 :c "-" :prec 14 :float t) (fabs :args 1 :float t) (fsqrt :args 1 :float t)
      (fma :args 3 :float t)
      (feq :args 2 :c "==" :prec 9 :comm t :bool t :float t) (flt :args 2 :c "<" :prec 10 :bool t :float t)
      (fle :args 2 :c "<=" :prec 10 :bool t :float t)
      (funord :args 2 :comm t :bool t :float t)
      (itof :args 1) (utof :args 1)                 ; an integer of the operand's width to a float of the value's
      (ftoi :args 1) (ftou :args 1)                 ; toward zero; DV-IMM 1: rounded to nearest, 2: down, 3: up
      (ftof :args 1)
      (load :args 1 :effect t)                      ; the value's width of memory at A, in the image's byte order
      (store :args 2 :effect t)                     ; B, its own width, at A
      (call :args :n :effect t)                     ; A the target (an ADDR: direct), the arguments in the pool
      (result :args 1)                              ; what the convention gives back after the call A beside its value, by DV-IMM
      (clobber :args 1)                             ; what register DV-IMM holds after the call A: no value of the program's
      (opaque :args :n :effect t))                  ; an instruction whose meaning no operation has: DV-IMM its name's text
    "the operations of a value")

  (defun dec-op-number (name)
    (or (position name *dec-ops* :key #'first :test #'string=) (error "dec: no operation ~A" name)))
  (defun dec-op-fact (row key) (getf (rest row) key)))

(defmacro dop (name)
  "the number of the operation NAME, a constant"
  (dec-op-number name))

(defmacro define-dec-op-facts ()
  "a table for each fact of *DEC-OPS* that a pass asks at run time"
  (let ((n (length *dec-ops*)))
    (flet ((table (name doc type values)
             `((declaim (type (simple-array ,type (,n)) ,name))
               (defparameter ,name (make-array ,n :element-type ',type :initial-contents ',values) ,doc)))
           (flag (key bit) (lambda (r) (if (dec-op-fact r key) bit 0))))
      `(progn
         ,@(table '*dec-op-args* "an operation's operands, 255: a list in the pool" '(unsigned-byte 8)
                  (mapcar (lambda (r) (let ((a (dec-op-fact r :args))) (if (eq a :n) 255 (or a 0)))) *dec-ops*))
         ,@(table '*dec-op-prec* "its precedence in C, 0: it is no operator there" '(unsigned-byte 8)
                  (mapcar (lambda (r) (or (dec-op-fact r :prec) 0)) *dec-ops*))
         ,@(table '*dec-op-flags* "1 commutes, 2 has an effect, 4 is 0 or 1, 8 reads floats" '(unsigned-byte 8)
                  (mapcar (lambda (r) (logior (funcall (flag :comm 1) r) (funcall (flag :effect 2) r)
                                              (funcall (flag :bool 4) r) (funcall (flag :float 8) r)))
                          *dec-ops*))))))
(define-dec-op-facts)

(defmacro dec-op-comm-p (op) `(logtest (aref *dec-op-flags* ,op) 1))
(defmacro dec-op-effect-p (op) `(logtest (aref *dec-op-flags* ,op) 2))
(defmacro dec-op-bool-p (op) `(logtest (aref *dec-op-flags* ,op) 4))
(defmacro dec-op-float-p (op) `(logtest (aref *dec-op-flags* ,op) 8))

;;; ---- one function's --------------------------------------------------------------------------------------------

;; a value. WIDTH in bits (1, 8, 16, 32, 64, 128; a store's and a void call's 0); BLOCK where it is computed; PREV and NEXT
;; the block's order (phis first); USES how many operands name it, kept by the makers below and DEC-REPLACE; PC the
;; instruction's offset in its function, which a diagnostic names
(define-soa (dec-value :conc-name dv-) 65535
  (op (unsigned-byte 8)) (width (unsigned-byte 8)) (flags (unsigned-byte 8)) (reg (unsigned-byte 16))
  (a (unsigned-byte 32)) (b (unsigned-byte 32)) (c (unsigned-byte 32)) ; operands; of a list its first pool cell and count
  (imm (unsigned-byte 64))
  (block (unsigned-byte 32)) (prev (unsigned-byte 32)) (next (unsigned-byte 32))
  (uses (unsigned-byte 32)) (pc (unsigned-byte 32))
  (type (unsigned-byte 32))    ; types.lisp: its type (DT-)
  (var (unsigned-byte 32))     ; types.lisp: the C variable that holds it (DX-), 0: written where it is used
  (to (unsigned-byte 32)))     ; what it was replaced with (DEC-VALUE-OF)

;; the operands of a phi (one for each predecessor of its block, in DB-PREDS' order), a call and an opaque instruction
(define-soa (dec-pool :conc-name dp-) 262143 (value (unsigned-byte 32)))

;; a block: its values (FIRST..LAST), how it ends, its edges, and what the flow analysis finds
(defconstant +dec-end-goto+ 1)    ; to S0
(defconstant +dec-end-if+ 2)      ; COND not 0: S0, else S1
(defconstant +dec-end-switch+ 3)  ; COND a value: SWITCHES' cells (DW-) from S0, S1 of them; the default is S2
(defconstant +dec-end-return+ 4)  ; COND the value given back, 0: none
(defconstant +dec-end-never+ 5)   ; a call that does not come back, a trap
(defconstant +dec-block-pad+ 64)       ; DB-FLAGS: an exception's landing pad, which no edge reaches (cxx.lisp)
(defconstant +dec-blk-irreducible+ 128) ; DB-FLAGS: an edge goes back to this block from one that it does not dominate
(define-soa (dec-block :conc-name db-) 8191
  (pc (unsigned-byte 32)) (end (unsigned-byte 8)) (flags (unsigned-byte 8))
  (cond (unsigned-byte 32)) (s0 (unsigned-byte 32)) (s1 (unsigned-byte 32)) (s2 (unsigned-byte 32))
  (first (unsigned-byte 32)) (last (unsigned-byte 32))
  (preds (unsigned-byte 32)) (npreds (unsigned-byte 32)) ; cells of DE-, one for each edge in
  (order (unsigned-byte 32))   ; its place in reverse postorder, from 1; 0: not reached
  (idom (unsigned-byte 32)) (ipdom (unsigned-byte 32))
  (head (unsigned-byte 32))    ; the header of the innermost loop it is in, itself when it is one
  (depth (unsigned-byte 16)))
(define-soa (dec-edge :conc-name de-) 32767 (from (unsigned-byte 32)))
(define-soa (dec-case :conc-name dw-) 16383 (value (unsigned-byte 64)) (block (unsigned-byte 32)))

;; a C variable: a parameter, a local, or a stack object. NAME is text (DEC-TEXT)
(defconstant +dec-var-param+ 1) (defconstant +dec-var-local+ 2) (defconstant +dec-var-stack+ 3)
(define-soa (dec-var :conc-name dx-) 8191
  (kind (unsigned-byte 8)) (index (unsigned-byte 32)) ; a parameter's number; a stack object's byte (signed 32)
  (size (unsigned-byte 32)) (type (unsigned-byte 32)) (name (unsigned-byte 32)) (role (unsigned-byte 8))
  (score (unsigned-byte 16)))                         ; how sure the name is, of 1000

;; a statement of the structured function (struct.lisp), a tree: BODY and ELSE the first statements of its parts, NEXT the one after
(defconstant +dec-st-block+ 1)     ; the values of the block BLOCK, but its end
(defconstant +dec-st-if+ 2)        ; COND (INVERT 1: not it), BODY, ELSE
(defconstant +dec-st-while+ 3) (defconstant +dec-st-do+ 4) (defconstant +dec-st-loop+ 5) ; while, do while, for (;;)
(defconstant +dec-st-for+ 6)       ; INIT, COND, STEP, BODY: INIT and STEP are statements
(defconstant +dec-st-switch+ 7)    ; COND; BODY the cases
(defconstant +dec-st-case+ 8)      ; VALUE, its statements BODY; it goes on into the next case without a break
(defconstant +dec-st-default+ 9)
(defconstant +dec-st-break+ 10) (defconstant +dec-st-continue+ 11) (defconstant +dec-st-return+ 12)
(defconstant +dec-st-goto+ 13) (defconstant +dec-st-label+ 14) ; BLOCK: the block that the label names
(defconstant +dec-st-edge+ 15)   ; VALUE the edge (DEC-SR-EDGE); INIT /= 0: that phi alone; STEP /= 0: all but that phi
(defconstant +dec-st-value+ 16)  ; COND the value
(define-soa (dec-stmt :conc-name ds-) 32767
  (kind (unsigned-byte 8)) (invert (unsigned-byte 8)) (block (unsigned-byte 32)) (cond (unsigned-byte 32))
  (value (unsigned-byte 64)) (init (unsigned-byte 32)) (step (unsigned-byte 32))
  (body (unsigned-byte 32)) (else (unsigned-byte 32)) (next (unsigned-byte 32)))

;;; ---- the program's ---------------------------------------------------------------------------------------------

;; a function: sorted by ADDR once all are found (DEC-SORT-FUNCS)
(defconstant +dec-func-static+ 1) (defconstant +dec-func-virtual+ 2) (defconstant +dec-func-thunk+ 4)
(defconstant +dec-func-named+ 8)   ; its name is a fact (a symbol, RTTI, a matched library function), no guess
(defconstant +dec-func-leaf+ 16) (defconstant +dec-func-variadic+ 32) (defconstant +dec-func-library+ 64)
(define-soa (dec-func :conc-name df-) 65535
  (addr (unsigned-byte 64)) (size (unsigned-byte 32)) (flags (unsigned-byte 32))
  (name (unsigned-byte 32)) (score (unsigned-byte 16)) (why (unsigned-byte 8)) ; why it was refused, 0: it was not
  (type (unsigned-byte 32))    ; a function type (DT-): its result and its parameters
  (unit (unsigned-byte 32)) (class (unsigned-byte 32)) (slot (unsigned-byte 32)))
(define-soa (dec-call :conc-name dc-) 524287   ; a direct call, in the callers' order
  (from (unsigned-byte 32)) (to (unsigned-byte 32)) (pc (unsigned-byte 32)))
(define-soa (dec-ref :conc-name dr-) 524287    ; a function's use of an address of data: SIZE 0 taken, else read or written
  (from (unsigned-byte 32)) (addr (unsigned-byte 64)) (size (unsigned-byte 8)) (write (unsigned-byte 8)))

;; a type. ELEM: of a pointer and an array; LEN: an array's; FIELDS: the first of a struct's, a class's or a function's
;; members, in order of their offset (a function's: its parameters' places). A class's BASE is its first base class
(defconstant +dec-ty-void+ 1) (defconstant +dec-ty-int+ 2) (defconstant +dec-ty-uint+ 3) (defconstant +dec-ty-float+ 4)
(defconstant +dec-ty-bool+ 5) (defconstant +dec-ty-ptr+ 6) (defconstant +dec-ty-array+ 7) (defconstant +dec-ty-struct+ 8)
(defconstant +dec-ty-class+ 9) (defconstant +dec-ty-func+ 10) (defconstant +dec-ty-char+ 11)
(defconstant +dec-ty-word+ 12)     ; bits whose signedness nothing tells
(define-soa (dec-type :conc-name dt-) 65535
  (kind (unsigned-byte 8)) (size (unsigned-byte 32)) (elem (unsigned-byte 32)) (len (unsigned-byte 32))
  (fields (unsigned-byte 32)) (base (unsigned-byte 32)) (name (unsigned-byte 32)) (flags (unsigned-byte 8)))
(define-soa (dec-member :conc-name dm-) 262143
  (offset (unsigned-byte 32)) (type (unsigned-byte 32)) (name (unsigned-byte 32)) (next (unsigned-byte 32))
  (score (unsigned-byte 16)))

;; a translation unit: the functions FIRST..LAST in order of address, its data, how sure the boundary before it is, of 1000
(define-soa (dec-unit :conc-name du-) 16383
  (first (unsigned-byte 32)) (last (unsigned-byte 32)) (name (unsigned-byte 32)) (score (unsigned-byte 16))
  (data-lo (unsigned-byte 64)) (data-hi (unsigned-byte 64)) (flags (unsigned-byte 8)))

;;; ---- text --------------------------------------------------------------------------------------------------------

;; names and the names of opaque instructions: NUL-terminated bytes, each text once (an index is its identity)
(defconstant +dec-text-cap+ 4194304)
(defconstant +dec-text-hash+ 131072)
(declaim (type (simple-array (unsigned-byte 8) (4194304)) *dec-text*)
         (type (simple-array (unsigned-byte 32) (131072)) *dec-text-at*)
         (type (unsigned-byte 32) *dec-text-end* *dec-text-top*) (type (unsigned-byte 8) *dec-text-full*))
(defparameter *dec-text* (make-array 4194304 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *dec-text-at* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0)
  "open addressing: a text's index, 0 free")
(defparameter *dec-text-end* 1 "where the next text goes; byte 0 is the text of none")
(defparameter *dec-text-top* 1 "where the bytes put by DEC-TEXT-PUT end")
(defparameter *dec-text-full* 0)

(defun dec-text-put (byte)
  "BYTE more of the text that DEC-TEXT-DONE ends"
  (declare (type (unsigned-byte 8) byte))
  (if (< *dec-text-top* (- +dec-text-cap+ 2))
      (setf (aref *dec-text* *dec-text-top*) byte *dec-text-top* (1+ *dec-text-top*))
      (setq *dec-text-full* 1))
  nil)

(defun dec-text-same-p (a b)
  (declare (type (unsigned-byte 32) a b))
  (let ((same t) (go t) (i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (unless go (return same))
      (let ((x (aref *dec-text* (+ a i))) (y (aref *dec-text* (+ b i))))
        (declare (type (unsigned-byte 8) x y))
        (cond ((/= x y) (setq same nil go nil))
              ((= x 0) (setq go nil))
              (t (setq i (1+ i))))))))

(defun dec-text-done ()
  "the text put since the last one -> its index, the same for the same bytes; 0: the table is full, or no byte was put"
  (let ((at *dec-text-end*) (h 2166136261) (found 0))
    (declare (type (unsigned-byte 32) at h found))
    (if (or (= *dec-text-full* 1) (= *dec-text-top* at))
        (progn (setq *dec-text-top* at) 0)
        (progn
          (setf (aref *dec-text* *dec-text-top*) 0)
          (loop for i of-type (unsigned-byte 32) from at below *dec-text-top*
                do (setq h (wrap 32 (* (logxor h (aref *dec-text* i)) 16777619)))) ; FNV-1a
          (let ((slot (logand h (1- +dec-text-hash+))))
            (declare (type (unsigned-byte 32) slot))
            (dotimes (k +dec-text-hash+)
              (let ((x (aref *dec-text-at* slot)))
                (declare (type (unsigned-byte 32) x))
                (cond ((= x 0)
                       (setf (aref *dec-text-at* slot) at)
                       (setq found at *dec-text-end* (1+ *dec-text-top*))
                       (return))
                      ((dec-text-same-p x at) (setq found x) (return))
                      (t (setq slot (logand (1+ slot) (1- +dec-text-hash+))))))))
          (setq *dec-text-top* *dec-text-end*)
          (when (= found 0) (setq *dec-text-full* 1))
          found))))

(defmacro dec-text (string)
  "the text STRING, a literal"
  (check-type string string)
  `(progn ,@(loop for c across string collect `(dec-text-put ,(char-code c))) (dec-text-done)))

(defun dec-text-put-text (x)
  "the bytes of text X more"
  (declare (type (unsigned-byte 32) x))
  (let ((i x))
    (declare (type (unsigned-byte 32) i))
    (loop (when (= (aref *dec-text* i) 0) (return))
          (dec-text-put (aref *dec-text* i))
          (setq i (1+ i))))
  nil)

(defun dec-text-put-number (n base)
  "N more, in BASE (10, 16 upper case)"
  (declare (type (unsigned-byte 64) n) (type (unsigned-byte 8) base))
  (let ((unit 1))
    (declare (type (unsigned-byte 64) unit))
    (loop (when (< (floor n unit) base) (return)) (setq unit (wrap 64 (* unit base))))
    (loop (let ((d (mod (floor n unit) base)))
            (declare (type (unsigned-byte 8) d))
            (dec-text-put (if (< d 10) (+ 48 d) (+ 55 d))))
          (when (= unit 1) (return))
          (setq unit (floor unit base))))
  nil)

;;; ---- making and changing values ----------------------------------------------------------------------------------

(defun dec-begin-func ()
  "no values, blocks, variables or statements: the tables of one function"
  (dv-reset) (dp-reset) (db-reset) (de-reset) (dw-reset) (dx-reset) (ds-reset)
  nil)

(defun dec-begin-program ()
  "an empty program"
  (dec-begin-func)
  (df-reset) (dc-reset) (dr-reset) (dt-reset) (dm-reset) (du-reset)
  (dotimes (i +dec-text-hash+) (setf (aref *dec-text-at* i) 0))
  (setq *dec-text-end* 1 *dec-text-top* 1 *dec-text-full* 0)
  nil)

(defun dec-full-p ()
  "did a table of one function run out?"
  (or (dv-overflow-p) (dp-overflow-p) (db-overflow-p) (de-overflow-p) (dw-overflow-p) (dx-overflow-p) (ds-overflow-p)))

(defun dec-new-value (op width a b c imm)
  "a value in no block. Its operands' uses are counted (a list's: DEC-LIST's)"
  (declare (type (unsigned-byte 8) op width) (type (unsigned-byte 32) a b c) (type (unsigned-byte 64) imm))
  (let ((v (dv-alloc)) (n (aref *dec-op-args* op)))
    (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) n))
    (when (/= v 0)
      (setf (dv-op v) op (dv-width v) width (dv-flags v) 0 (dv-reg v) 0 (dv-a v) a (dv-b v) b (dv-c v) c
            (dv-imm v) imm (dv-block v) 0 (dv-prev v) 0 (dv-next v) 0 (dv-uses v) 0 (dv-pc v) 0 (dv-type v) 0
            (dv-var v) 0 (dv-to v) 0)
      (when (/= n 255)
        (when (> n 0) (incf (dv-uses a)))
        (when (> n 1) (incf (dv-uses b)))
        (when (> n 2) (incf (dv-uses c)))))
    v))

(defun dec-append (block v)
  "V, in no block, last in BLOCK"
  (declare (type (unsigned-byte 32) block v))
  (let ((l (db-last block)))
    (declare (type (unsigned-byte 32) l))
    (setf (dv-block v) block (dv-prev v) l (dv-next v) 0)
    (if (= l 0) (setf (db-first block) v) (setf (dv-next l) v))
    (setf (db-last block) v))
  v)

(defun dec-insert-before (at v)
  "V, in no block, before AT in its block"
  (declare (type (unsigned-byte 32) at v))
  (let ((p (dv-prev at)) (block (dv-block at)))
    (declare (type (unsigned-byte 32) p block))
    (setf (dv-block v) block (dv-prev v) p (dv-next v) at (dv-prev at) v)
    (if (= p 0) (setf (db-first block) v) (setf (dv-next p) v)))
  v)

(defun dec-prepend (block v)
  "V, in no block, first in BLOCK: a phi's place"
  (declare (type (unsigned-byte 32) block v))
  (if (= (db-first block) 0) (dec-append block v) (dec-insert-before (db-first block) v)))

(defun dec-unlink (v)
  "V out of its block; its operands keep their counts (DEC-DROP)"
  (declare (type (unsigned-byte 32) v))
  (let ((p (dv-prev v)) (n (dv-next v)) (block (dv-block v)))
    (declare (type (unsigned-byte 32) p n block))
    (when (/= block 0)
      (if (= p 0) (setf (db-first block) n) (setf (dv-next p) n))
      (if (= n 0) (setf (db-last block) p) (setf (dv-prev n) p))
      (setf (dv-block v) 0 (dv-prev v) 0 (dv-next v) 0)))
  v)

(defun dec-arg (v k)
  "operand K, from 0, of V"
  (declare (type (unsigned-byte 32) v k))
  (if (= (aref *dec-op-args* (dv-op v)) 255)
      (dp-value (+ (dv-b v) k))
      (case k (0 (dv-a v)) (1 (dv-b v)) (otherwise (dv-c v)))))

(defun dec-nargs (v)
  "how many operands DEC-ARG gives of V (a call's target, DV-A, is none of them)"
  (declare (type (unsigned-byte 32) v))
  (let ((n (aref *dec-op-args* (dv-op v))))
    (declare (type (unsigned-byte 8) n))
    (if (= n 255) (dv-c v) n)))

(defun dec-set-arg (v k x)
  "operand K of V is X"
  (declare (type (unsigned-byte 32) v k x))
  (let ((old (dec-arg v k)))
    (declare (type (unsigned-byte 32) old))
    (when (> (dv-uses old) 0) (decf (dv-uses old)))
    (incf (dv-uses x))
    (if (= (aref *dec-op-args* (dv-op v)) 255)
        (setf (dp-value (+ (dv-b v) k)) x)
        (case k (0 (setf (dv-a v) x)) (1 (setf (dv-b v) x)) (otherwise (setf (dv-c v) x)))))
  nil)

(defun dec-new-list (op width target n imm)
  "a phi, a call of TARGET or an opaque instruction with N operands, each 0 until DEC-SET-ARG"
  (declare (type (unsigned-byte 8) op width) (type (unsigned-byte 32) target n) (type (unsigned-byte 64) imm))
  (let ((at 0))
    (declare (type (unsigned-byte 32) at))
    (dotimes (k n)
      (let ((p (dp-alloc)))
        (declare (type (unsigned-byte 32) p))
        (setf (dp-value p) 0)
        (when (= k 0) (setq at p))))
    (when (/= target 0) (incf (dv-uses target)))
    (if (dp-overflow-p) 0 (dec-new-value op width target at n imm))))

(defun dec-const (width n)
  "the constant N, in no block: one is written where it is used"
  (declare (type (unsigned-byte 8) width) (type (unsigned-byte 64) n))
  (dec-new-value (dop const) width 0 0 0 (if (>= width 64) n (logand n (1- (ash 1 width))))))

(defmacro dec-const-p (v) `(= (dv-op ,v) (dop const)))

(defun dec-signed (v)
  "the constant V as a signed number of its width"
  (declare (type (unsigned-byte 32) v))
  (let ((w (dv-width v)) (x (dv-imm v)))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) x))
    (cond ((>= w 64) (sext 64 x))
          ((logbitp (1- w) x) (- (sext 64 x) (ash 1 w)))
          (t (sext 64 x)))))

(defun dec-value-of (v)
  "V, or what it was replaced with"
  (declare (type (unsigned-byte 32) v))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (loop (when (= (dv-to x) 0) (return x)) (setq x (dv-to x)))))

(defun dec-func-at (addr)
  "the function that starts at ADDR, 0: none. They are in order of address"
  (declare (type (unsigned-byte 64) addr))
  (let ((lo 1) (hi (df-count)) (r 0))
    (declare (type (unsigned-byte 32) lo hi r))
    (loop
      (when (> lo hi) (return))
      (let ((m (ash (+ lo hi) -1)))
        (declare (type (unsigned-byte 32) m))
        (cond ((= (df-addr m) addr) (setq r m) (return))
              ((< (df-addr m) addr) (setq lo (1+ m)))
              (t (setq hi (1- m))))))
    r))

(defun dec-replace (v x)
  "every later reader of V reads X: DEC-SETTLE rewrites the operands"
  (declare (type (unsigned-byte 32) v x))
  (let ((y (dec-value-of x)))
    (declare (type (unsigned-byte 32) y))
    (when (/= y v) (setf (dv-to v) y)))
  nil)

(declaim (type (simple-array (unsigned-byte 32) (65536)) *dec-settle-list*))
(defparameter *dec-settle-list* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "the values to read")

(defun dec-settle-read (x n)
  "one more reader of X; the first puts a value with no effect of its own on the list of N whose operands are to be read"
  (declare (type (unsigned-byte 32) x n))
  (incf (dv-uses x))
  (when (and (= (dv-uses x) 1) (not (dec-op-effect-p (dv-op x))))
    (setf (aref *dec-settle-list* n) x)
    (incf n))
  n)

(defun dec-settle-reads (v n)
  "the operands of V read: DEC-SETTLE-READ of each"
  (declare (type (unsigned-byte 32) v n))
  (when (and (= (dv-op v) (dop call)) (/= (dv-a v) 0)) (setq n (dec-settle-read (dv-a v) n)))
  (dotimes (k (dec-nargs v)) (setq n (dec-settle-read (dec-arg v k) n)))
  n)

(defun dec-settle ()
  "the operands, ends and uses of every value in a block: the replaced ones gone (DEC-REPLACE), the uses counted again, and
   the values that no effect and no end needs out of their blocks, also those that only need each other round a loop
   (marked from the effects, [CYTRON91] section 7.1). -> the values left"
  (let ((left 0) (n 0))
    (declare (type (unsigned-byte 32) left n))
    (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (dv-uses v) 0))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (/= (db-cond b) 0) (setf (db-cond b) (dec-value-of (db-cond b))))
             (let ((v (db-first b)))
               (declare (type (unsigned-byte 32) v))
               (loop
                 (when (= v 0) (return))
                 (if (/= (dv-to v) 0)
                     (let ((next (dv-next v))) (declare (type (unsigned-byte 32) next)) (dec-unlink v) (setq v next))
                     (progn
                       (when (and (= (dv-op v) (dop call)) (/= (dv-a v) 0)) (setf (dv-a v) (dec-value-of (dv-a v))))
                       (dotimes (k (dec-nargs v))
                         (let ((x (dec-value-of (dec-arg v k))))
                           (declare (type (unsigned-byte 32) x))
                           (if (= (aref *dec-op-args* (dv-op v)) 255)
                               (setf (dp-value (+ (dv-b v) k)) x)
                               (case k (0 (setf (dv-a v) x)) (1 (setf (dv-b v) x)) (otherwise (setf (dv-c v) x))))))
                       (setq v (dv-next v)))))))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (/= (db-cond b) 0) (setq n (dec-settle-read (db-cond b) n)))
             (let ((v (db-first b)))
               (declare (type (unsigned-byte 32) v))
               (loop
                 (when (= v 0) (return))
                 (when (dec-op-effect-p (dv-op v)) (setq n (dec-settle-reads v n)))
                 (setq v (dv-next v)))))
    (loop
      (when (= n 0) (return))
      (decf n)
      (setq n (dec-settle-reads (aref *dec-settle-list* n) n)))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (let ((v (db-first b)))
               (declare (type (unsigned-byte 32) v))
               (loop
                 (when (= v 0) (return))
                 (let ((next (dv-next v)))
                   (declare (type (unsigned-byte 32) next))
                   (if (and (= (dv-uses v) 0) (not (dec-op-effect-p (dv-op v)))) (dec-unlink v) (incf left))
                   (setq v next)))))
    left))

(defun dec-new-block (pc)
  (declare (type (unsigned-byte 32) pc))
  (let ((b (db-alloc)))
    (declare (type (unsigned-byte 32) b))
    (when (/= b 0)
      (setf (db-pc b) pc (db-end b) 0 (db-flags b) 0 (db-cond b) 0 (db-s0 b) 0 (db-s1 b) 0 (db-s2 b) 0
            (db-first b) 0 (db-last b) 0 (db-preds b) 0 (db-npreds b) 0 (db-order b) 0 (db-idom b) 0 (db-ipdom b) 0
            (db-head b) 0 (db-depth b) 0))
    b))

(defun dec-nsuccs (b)
  "the edges out of block B"
  (declare (type (unsigned-byte 32) b))
  (case (db-end b) (1 1) (2 2) (3 (1+ (db-s1 b))) (otherwise 0)))

(defun dec-succ (b k)
  "edge K, from 0, out of block B: a switch's cases, then its default"
  (declare (type (unsigned-byte 32) b k))
  (cond ((/= (db-end b) +dec-end-switch+) (if (= k 0) (db-s0 b) (db-s1 b)))
        ((< k (db-s1 b)) (dw-block (+ (db-s0 b) k)))
        (t (db-s2 b))))

(defun dec-link-preds ()
  "each block's edges in, from the ends: by the block they come from, then its edge's number, which is a phi's order"
  (de-reset)
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count) do (setf (db-npreds b) 0 (db-preds b) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (dotimes (k (dec-nsuccs b)) (incf (db-npreds (dec-succ b k)))))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (dotimes (k (db-npreds b))
             (let ((e (de-alloc)))
               (declare (type (unsigned-byte 32) e))
               (when (= k 0) (setf (db-preds b) e))))
           (setf (db-npreds b) 0))
  (unless (de-overflow-p)
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (dotimes (k (dec-nsuccs b))
               (let ((s (dec-succ b k)))
                 (declare (type (unsigned-byte 32) s))
                 (setf (de-from (+ (db-preds s) (db-npreds s))) b)
                 (incf (db-npreds s))))))
  nil)

;;; ---- the program's functions in order of address -------------------------------------------------------------------

(defmacro dec-func-swap-rows (a b)
  "rows A and B of the functions' table, every column, each the other's"
  `(progn ,@(loop for col in '(addr size flags name score why type unit class slot)
                  collect (let ((acc (intern (format nil "DF-~A" col) :core.dec))) `(rotatef (,acc ,a) (,acc ,b))))))

(defun dec-sort-funcs ()
  "the functions by DF-ADDR, before anything names one by its index: a heap sort in place"
  (let* ((n (df-count)) (start (floor n 2)) (end n))
    (declare (type (unsigned-byte 32) n start end))
    (loop
      (cond ((> start 0) (setq start (1- start)))
            ((> end 1) (setq end (1- end)) (dec-func-swap-rows 1 (1+ end)))
            (t (return)))
      (let ((root start))
        (declare (type (unsigned-byte 32) root))
        (loop
          (let ((child (1+ (* 2 root))))
            (declare (type (unsigned-byte 32) child))
            (when (>= child end) (return))
            (when (and (< (1+ child) end) (< (df-addr (1+ child)) (df-addr (+ child 2)))) (setq child (1+ child)))
            (when (>= (df-addr (1+ root)) (df-addr (1+ child))) (return))
            (dec-func-swap-rows (1+ root) (1+ child))
            (setq root child))))))
  nil)
