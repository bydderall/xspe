;;;; types.lisp - the decompiler's types and variables: what each value is in C, and which of them a C variable holds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEC-TYPES F) types the current function, which is function F (DF-), and gives its values their variables. Run it
;;;; for every function (the first walk), then (DEC-TYPES-PROGRAM), then again for each function before it is written
;;;; (the second walk). DF- is sorted before the first. The first walk leaves what it learns in nodes that stay; its
;;;; types (DT-, DM-, DF-TYPE) are good until the next function only. DEC-TYPES-PROGRAM, the first of the program's
;;;; passes, empties DT- and DM- and fills them from the nodes; after it a structure's layout is final.
;;;;
;;;; Types are found as in TIE [LEE11], from what the operations ask of their operands, but by unification: a node
;;;; stands for all the places that must have one type. A phi, a copy, a load and the field it reads, an argument and
;;;; the parameter share a node. What is asked is counted where it may be contradicted (signed, unsigned). A pointer's
;;;; node has an object: the cells at offsets from it, each with the size that was read or written there. base + index *
;;;; size makes a cell an array. Objects that meet are merged cell by cell.
;;;;
;;;; No two functions share a node in the first walk. What a function gives to another or has from it, and the addresses
;;;; of data and functions, are ties (TE-). DEC-TYPES-PROGRAM joins objects by them where these agree: see
;;;; DEC-TY-JOIN-PROGRAM. A structure that others begin with is their member at offset 0. In the second walk the
;;;; program's nodes are frozen.
;;;;
;;;; A function type (DT-KIND +DEC-TY-FUNC+): DT-ELEM is its result's type, a void for none; DT-FIELDS its parameters,
;;;; DM-OFFSET the place of each from 0. (DEC-TYPE-AT addr) is the type of the datum at an address, 0: nothing tells.
;;;;
;;;; What EMIT has to do
;;;; -------------------
;;;; DV-VAR is the variable of a value, and the values of one variable are never needed at the same time.
;;;;
;;;; 1. A block: its values in order. One with a DV-VAR, that is no phi, ARG, ENTRY, CLOBBER, STACK or UNDEF, is the
;;;;    statement `var = expression;`. A store is a statement. A call or an opaque instruction with DV-VAR 0 and DV-USES
;;;;    0 is a statement too (a load with neither may be left out). Any other value with DV-VAR 0 is not written here:
;;;;    its expression is written at each place that reads it, whatever block that is in, its own operands in the same
;;;;    way.
;;;; 2. Then the phis of the blocks that come after: for each different successor in the order of the edges (DEC-SUCC),
;;;;    for each of its phis in order that has a DV-VAR, `var = operand;`, one after the other in this order. Leave out
;;;;    the copy when the operand's DV-VAR is the phi's own, and when the operand is an UNDEF. The operand is the one of
;;;;    this edge. They are safe in this order: no copy reads what one before it wrote, and none writes what another
;;;;    successor reads. They may stand before the block's test or in the arm of the edge: both are right.
;;;; 3. Then DB-COND is evaluated, and the block left.
;;;; 4. ARG: its DV-VAR is the parameter DV-IMM, which nobody assigns at the start. ENTRY and CLOBBER: a local that
;;;;    holds nothing the program put there. STACK: DV-VAR is the stack object in which the address is, DX-INDEX that
;;;;    object's first byte: the address is that of its byte DV-IMM - DX-INDEX. It is no value's variable.
;;;; 5. The result's type may be narrower than DB-COND: then the value returned was made wider for the register, and the
;;;;    extension's operand is what the C returns. In the same way an argument may be wider than its parameter.
;;;; 6. A load or store whose place and size no member of its object has needs a cast: the widest of the ways in which a
;;;;    place is used is its member.
;;;;
;;;; The variables are those of an SSA form taken apart as in B. Boissinot, A. Darte, F. Rastello, B. Dupont de
;;;; Dinechin, C. Guillon, "Revisiting Out-of-SSA Translation for Correctness, Code Quality and Efficiency", CGO 2009,
;;;; https://doi.org/10.1109/CGO.2009.19: the copies of a phi are parallel and stand at the predecessor's end, before
;;;; its test; values are joined with their phi only when they do not interfere, and two that hold one value do not;
;;;; where a phi is still read after a copy to it (the lost copy) it is first copied after the phis; where a copy would
;;;; read what one before it wrote (the swap) its operand is first copied in the predecessor.
;;;;
;;;; The function's first block is block 1. FLOW has run (DB-ORDER); without it the result is right, with more
;;;; variables.

(in-package :core.dec)

;;; ---- nodes -----------------------------------------------------------------------------------------------------

(defconstant +dec-tn-ptr+ 1) (defconstant +dec-tn-int+ 2) (defconstant +dec-tn-float+ 4) (defconstant +dec-tn-bool+ 8)
(defconstant +dec-tn-word+ 16)     ; it holds something else than 0 and 1
(defconstant +dec-tn-func+ 32)     ; an object: a function, its cells the parameters' and the result's
(defconstant +dec-tn-busy+ 64)     ; its type is being made
(defconstant +dec-tn-full+ 128)    ; its structure's members are made
(defconstant +dec-ty-result+ 65535)

;; a node: of a value (BITS its width, OBJ the object it points to) or an object (BITS 0; FIRST its cells, STEP the size
;; of the elements when it is one of an array of them, TYPE its structure)
(define-soa (dec-tynode :conc-name tn-) 1048575
  (up (unsigned-byte 32)) (flags (unsigned-byte 8)) (bits (unsigned-byte 8)) (signed (unsigned-byte 8))
  (unsigned (unsigned-byte 8)) (obj (unsigned-byte 32)) (first (unsigned-byte 32)) (step (unsigned-byte 32))
  (limit (unsigned-byte 32))    ; of an object: where it ends, as its users differ from there on; 0: not known
  (ext (unsigned-byte 32))      ; the bytes known to be its, kept in the program's step only
  (type (unsigned-byte 32)))    ; good only while *DEC-TY-OWNER* of it is the node (DEC-TY-STRUCT-OF)
;; a cell of an object: SIZE bytes at OFFSET, a value's NODE; SIZE 0: the object NODE, or with STRIDE an array of them
(define-soa (dec-tycell :conc-name tc-) 1048575
  (offset (unsigned-byte 32)) (stride (unsigned-byte 32)) (size (unsigned-byte 8)) (read (unsigned-byte 8))
  (times (unsigned-byte 32))    ; how many functions' cells it was
  (node (unsigned-byte 32)) (next (unsigned-byte 32)))
;; what ties a NODE of the function FUNC to something outside of it. In the first walk no two functions share a node
(defconstant +dec-te-arg+ 1)       ; the argument PLACE of the call at KEY to the function TARGET
(defconstant +dec-te-result+ 2)    ; the value of the call at KEY to TARGET
(defconstant +dec-te-func+ 3)      ; the object of the function TARGET, whose address is used
(defconstant +dec-te-datum+ 4)     ; the object at the address KEY
(defconstant +dec-te-slot+ 5)      ; the object at the byte KEY of the frame: for the second walk only
(define-soa (dec-tyedge :conc-name te-) 1048575
  (kind (unsigned-byte 8)) (place (unsigned-byte 8)) (func (unsigned-byte 16)) (target (unsigned-byte 32))
  (key (unsigned-byte 64)) (node (unsigned-byte 32)) (next (unsigned-byte 32)))
;; a stack object: byte IMM of the frame (signed), SIZE the bytes read or written there, OPEN 1: its address goes
;; elsewhere
(define-soa (dec-tyslot :conc-name tl-) 2047
  (imm (signed-byte 64)) (size (unsigned-byte 32)) (open (unsigned-byte 8)) (node (unsigned-byte 32))
  (top (unsigned-byte 32)) (var (unsigned-byte 32))) ; the slot of the object that it is in; that one's variable

(declaim (type (simple-array (unsigned-byte 32) (65536)) *dec-ty-of* *dec-ty-sig* *dec-ty-pend-a* *dec-ty-pend-b*)
         (type (simple-array (unsigned-byte 8) (65536)) *dec-ty-esc*)
         (type (simple-array (unsigned-byte 64) (131072)) *dec-ty-key*)
         (type (simple-array (unsigned-byte 32) (131072)) *dec-ty-at*)
         (type (simple-array (unsigned-byte 32) (16384)) *dec-ty-seen*)
         (type (simple-array (unsigned-byte 32) (4096)) *dec-ty-fill*)
         (type (simple-array (unsigned-byte 32) (4096)) *dec-ty-row*)
         (type (simple-array (unsigned-byte 32) (4)) *dec-ty-scale*)
         (type (unsigned-byte 32) *dec-ty-pending* *dec-ty-news* *dec-ty-mark* *dec-ty-cell-mark* *dec-ty-nfill*
               *dec-ty-nscale*)
         (type (simple-array (unsigned-byte 32) (65536)) *dec-ty-owner* *dec-ty-from* *dec-ty-upto*)
         (type (simple-array (unsigned-byte 32) (1048576)) *dec-ty-to* *dec-ty-cell-to*)
         (type (unsigned-byte 16) *dec-ty-func*)
         (type (unsigned-byte 8) *dec-ty-final* *dec-ty-whole*) (type (signed-byte 64) *dec-ty-offset*))
(defparameter *dec-ty-of* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "a value's node")
(defparameter *dec-ty-sig* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "a function's object")
(defparameter *dec-ty-pend-a* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "pairs to merge")
(defparameter *dec-ty-pend-b* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-esc* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: something reads the value that is no address of a load or a store and no sum")
(defparameter *dec-ty-key* (make-array 131072 :element-type '(unsigned-byte 64) :initial-element 0)
  "the addresses of data")
(defparameter *dec-ty-at* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0)
  "their objects, 0 free")
(defparameter *dec-ty-seen* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
  "types by their hash")
(defparameter *dec-ty-fill* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) "structures to fill")
(defparameter *dec-ty-row* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0)
  "an object's cells in order")
(defparameter *dec-ty-scale* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
  "the sizes of an address's indices")
(defparameter *dec-ty-owner* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the node that a structure was made for")
(defparameter *dec-ty-from* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the first of a function's ties")
(defparameter *dec-ty-upto* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the one after its last")
(defparameter *dec-ty-func* 0 "the current function")
(defparameter *dec-ty-whole* 0 "1: DEC-TYPES-PROGRAM runs, and objects are merged only when they agree")
(defparameter *dec-ty-to* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0) "where a node goes")
(defparameter *dec-ty-cell-to* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-nscale* 0)
(defparameter *dec-ty-offset* 0 "the constant of an address")
(defparameter *dec-ty-pending* 0)
(defparameter *dec-ty-news* 0 "how often a node learnt something")
(defparameter *dec-ty-mark* 0 "the nodes that were there before this function")
(defparameter *dec-ty-cell-mark* 0)
(defparameter *dec-ty-nfill* 0)
(defparameter *dec-ty-final* 0 "1: DEC-TYPES-PROGRAM has run")

(defun dec-ty-find (n)
  (declare (type (unsigned-byte 32) n))
  (let ((x n))
    (declare (type (unsigned-byte 32) x))
    (loop (when (= (tn-up x) x) (return x))
          (setf (tn-up x) (tn-up (tn-up x)))
          (setq x (tn-up x)))))

(defun dec-ty-new (bits)
  "a node of a value of BITS, of an object when 0; 0: no room, which every function here takes for nothing known"
  (declare (type (unsigned-byte 8) bits))
  (let ((n (tn-alloc)))
    (declare (type (unsigned-byte 32) n))
    (when (/= n 0)
      (setf (tn-up n) n (tn-flags n) 0 (tn-bits n) bits (tn-signed n) 0 (tn-unsigned n) 0 (tn-obj n) 0 (tn-first n) 0
            (tn-step n) 0 (tn-type n) 0 (tn-limit n) 0 (tn-ext n) 0))
    n))

(defun dec-ty-struct-of (o)
  "the structure or function type made for the object O, 0: none"
  (declare (type (unsigned-byte 32) o))
  (let ((x (tn-type o)))
    (declare (type (unsigned-byte 32) x))
    (if (and (<= 1 x (dt-count)) (= (aref *dec-ty-owner* x) o)) x 0)))

(defmacro dec-ty-frozen-p (n)
  "in the second walk the program's nodes stay as they are"
  `(and (= *dec-ty-final* 1) (<= ,n *dec-ty-mark*)))

(defun dec-ty-news () (setq *dec-ty-news* (wrap 32 (1+ *dec-ty-news*))) nil)

(defun dec-ty-push (a b)
  (declare (type (unsigned-byte 32) a b))
  (when (and (/= a 0) (/= b 0) (/= a b) (< *dec-ty-pending* 65536))
    (setf (aref *dec-ty-pend-a* *dec-ty-pending*) a (aref *dec-ty-pend-b* *dec-ty-pending*) b)
    (setq *dec-ty-pending* (1+ *dec-ty-pending*)))
  nil)

(defun dec-ty-cell-of (o offset stride size)
  "the cell of the object O with these, 0: none"
  (declare (type (unsigned-byte 32) o offset stride) (type (unsigned-byte 8) size))
  (let ((c (tn-first o)))
    (declare (type (unsigned-byte 32) c))
    (loop (when (or (= c 0) (and (= (tc-offset c) offset) (= (tc-stride c) stride) (= (tc-size c) size))) (return c))
          (setq c (tc-next c)))))

(defun dec-ty-gcd (a b)
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b))
    (declare (type (unsigned-byte 32) x y))
    (loop (when (= y 0) (return x)) (let ((r (mod x y))) (declare (type (unsigned-byte 32) r)) (setq x y y r)))))

(defun dec-ty-odd-p (x y)
  "is one of the value's nodes X and Y a pointer, and the other a float?"
  (declare (type (unsigned-byte 32) x y))
  (let ((f (tn-flags x)) (g (tn-flags y)))
    (declare (type (unsigned-byte 8) f g))
    (or (and (logtest f +dec-tn-ptr+) (logtest g +dec-tn-float+) (not (logtest g +dec-tn-ptr+)))
        (and (logtest g +dec-tn-ptr+) (logtest f +dec-tn-float+) (not (logtest f +dec-tn-ptr+))))))

(defun dec-ty-extent-of (o)
  "the bytes known to be the object O's, in the program's step and after it"
  (declare (type (unsigned-byte 32) o))
  (max (tn-ext o) (tn-step o)))

(defun dec-ty-seek (obj offset stride size)
  "the node of the cell of the finished object OBJ with these, in an object that it has in it too; 0: none"
  (declare (type (unsigned-byte 32) obj offset stride) (type (unsigned-byte 8) size))
  (let ((o (dec-ty-find obj)) (at offset))
    (declare (type (unsigned-byte 32) o at))
    (dotimes (turn 8 0)
      (when (and (/= (tn-step o) 0) (>= at (tn-step o))) (setq at (mod at (tn-step o))))
      (let ((c (dec-ty-cell-of o at stride size)) (best 0))
        (declare (type (unsigned-byte 32) c best))
        (when (/= c 0) (return (dec-ty-find (tc-node c))))
        (when (and (= size 0) (= stride 0) (= at 0)) (return o))
        (setq c (tn-first o))
        (loop
          (when (= c 0) (return))
          (when (and (= (tc-size c) 0) (<= (tc-offset c) at) (or (= best 0) (> (tc-offset c) (tc-offset best)))
                     (or (/= (tc-stride c) 0) (< (- at (tc-offset c)) (dec-ty-extent-of (dec-ty-find (tc-node c))))))
            (setq best c))
          (setq c (tc-next c)))
        (when (= best 0) (return 0))
        (setq at (- at (tc-offset best)) o (dec-ty-find (tc-node best)))
        (when (/= (tc-stride best) 0) (setq at (mod at (tc-stride best))))))))

(defun dec-ty-adopt (x y)
  "Y, a node of the current function, is from now on the program's node X, which learns nothing from it"
  (declare (type (unsigned-byte 32) x y))
  (let ((c (tn-first y)) (fx (tn-flags x)) (fy (tn-flags y)))
    (declare (type (unsigned-byte 32) c) (type (unsigned-byte 8) fx fy))
    (when (or (and (= (tn-bits x) 0) (= (logand fx +dec-tn-func+) (logand fy +dec-tn-func+)))
              (and (= (tn-bits x) 0) (= c 0))
              (and (/= (tn-bits x) 0) (not (dec-ty-odd-p x y))
                   (or (logtest fx +dec-tn-ptr+) (not (logtest fy +dec-tn-ptr+)))))
      (dec-ty-news)
      (setf (tn-up y) x)
      (dec-ty-push (tn-obj x) (tn-obj y))
      (loop
        (when (= c 0) (return))
        (dec-ty-push (dec-ty-seek x (tc-offset c) (tc-stride c) (tc-size c)) (tc-node c))
        (setq c (tc-next c)))))
  nil)

(defun dec-ty-unify (a b)
  "A and B have one type, and so do their objects and the cells of these. Nodes of two widths stay as they are, and so
   do a function and a datum, a pointer and a float"
  (declare (type (unsigned-byte 32) a b))
  (dec-ty-push a b)
  (loop
    (when (= *dec-ty-pending* 0) (return))
    (setq *dec-ty-pending* (1- *dec-ty-pending*))
    (let* ((p (dec-ty-find (aref *dec-ty-pend-a* *dec-ty-pending*)))
           (q (dec-ty-find (aref *dec-ty-pend-b* *dec-ty-pending*)))
           (x (min p q)) (y (max p q)))       ; the older one stays: what the program keeps never names what it does not
      (declare (type (unsigned-byte 32) p q x y))
      (cond
        ((or (= x y) (/= (tn-bits x) (tn-bits y)) (dec-ty-frozen-p y)))
        ((dec-ty-frozen-p x) (dec-ty-adopt x y))
        ((and (= (tn-bits x) 0) (/= (logand (tn-flags x) +dec-tn-func+) (logand (tn-flags y) +dec-tn-func+))
              (/= (tn-first x) 0) (/= (tn-first y) 0)))
        ((and (/= (tn-bits x) 0) (dec-ty-odd-p x y)))
        (t
         (dec-ty-news)
         (setf (tn-up y) x
               (tn-flags x) (logior (tn-flags x) (tn-flags y))
               (tn-signed x) (min 255 (+ (tn-signed x) (tn-signed y)))
               (tn-unsigned x) (min 255 (+ (tn-unsigned x) (tn-unsigned y)))
               (tn-step x) (dec-ty-gcd (tn-step x) (tn-step y)))
         (if (= (tn-obj x) 0) (setf (tn-obj x) (tn-obj y)) (dec-ty-push (tn-obj x) (tn-obj y)))
         (let ((c (tn-first y)))
           (declare (type (unsigned-byte 32) c))
           (setf (tn-first y) 0)
           (loop
             (when (= c 0) (return))
             (let ((next (tc-next c)) (d (dec-ty-cell-of x (tc-offset c) (tc-stride c) (tc-size c))))
               (declare (type (unsigned-byte 32) next d))
               (if (= d 0)
                   (setf (tc-next c) (tn-first x) (tn-first x) c)
                   (progn (setf (tc-read d) (logior (tc-read d) (tc-read c))) (dec-ty-push (tc-node c) (tc-node d))))
               (setq c next))))))))
  nil)

(defun dec-ty-cell (o offset stride size)
  "the node of the cell of the object O with these, made when there is none"
  (declare (type (unsigned-byte 32) o offset stride) (type (unsigned-byte 8) size))
  (if (= o 0)
      0
      (let* ((x (dec-ty-find o)) (c (dec-ty-cell-of x offset stride size)))
        (declare (type (unsigned-byte 32) x c))
        (if (/= c 0)
            (dec-ty-find (tc-node c))
            (let ((n 0) (d 0))
              (declare (type (unsigned-byte 32) n d))
              (when (dec-ty-frozen-p x) (return-from dec-ty-cell (dec-ty-seek x offset stride size)))
              (setq n (dec-ty-new (* 8 (min size 31))) d (tc-alloc))
              (when (and (/= d 0) (/= n 0))
                (setf (tc-offset d) offset (tc-stride d) stride (tc-size d) size (tc-read d) 0 (tc-times d) 1
                      (tc-node d) n
                      (tc-next d) (tn-first x) (tn-first x) d)
                (dec-ty-news))
              (if (= d 0) 0 n))))))

(defun dec-ty-node (v)
  "the node of the value V"
  (declare (type (unsigned-byte 32) v))
  (when (= (aref *dec-ty-of* v) 0) (setf (aref *dec-ty-of* v) (dec-ty-new (dv-width v))))
  (dec-ty-find (aref *dec-ty-of* v)))

(defun dec-ty-flag (v flag)
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) flag))
  (let ((n (dec-ty-node v)))
    (declare (type (unsigned-byte 32) n))
    (when (and (/= (logandc2 flag (tn-flags n)) 0) (not (dec-ty-frozen-p n)))
      (setf (tn-flags n) (logior (tn-flags n) flag))
      (dec-ty-news)))
  nil)

(defun dec-ty-flag-p (v flag)
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) flag))
  (logtest (tn-flags (dec-ty-node v)) flag))

(defun dec-ty-sign (v signed)
  "one more operation takes V as a signed (1) or an unsigned (0) integer"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) signed))
  (let ((n (dec-ty-node v)))
    (declare (type (unsigned-byte 32) n))
    (cond ((dec-ty-frozen-p n))
          ((= signed 1) (setf (tn-signed n) (min 255 (1+ (tn-signed n)))))
          (t (setf (tn-unsigned n) (min 255 (1+ (tn-unsigned n)))))))
  nil)

(defun dec-ty-object (n)
  "the object that the value's node N points to, made when there is none"
  (declare (type (unsigned-byte 32) n))
  (if (= n 0)
      0
      (let ((x (dec-ty-find n)))
        (declare (type (unsigned-byte 32) x))
        (when (and (= (tn-obj x) 0) (not (dec-ty-frozen-p x))) (setf (tn-obj x) (dec-ty-new 0)))
        (if (= (tn-obj x) 0) 0 (dec-ty-find (tn-obj x))))))

;;; ---- functions and data by their addresses ---------------------------------------------------------------------

(defun dec-ty-func-at (addr)
  "the function at ADDR, 0: none. By halves when they are sorted, else one by one"
  (declare (type (unsigned-byte 64) addr))
  (let ((lo 1) (hi (df-count)))
    (declare (type (unsigned-byte 32) lo hi))
    (loop (when (>= lo hi) (return))
          (let ((mid (ash (+ lo hi) -1)))
            (declare (type (unsigned-byte 32) mid))
            (if (< (df-addr mid) addr) (setq lo (1+ mid)) (setq hi mid))))
    (if (and (<= 1 lo (df-count)) (= (df-addr lo) addr))
        lo
        (let ((f 0))
          (declare (type (unsigned-byte 32) f))
          (loop for i of-type (unsigned-byte 32) from 1 to (df-count)
                do (when (= (df-addr i) addr) (setq f i) (return)))
          f))))

(defun dec-ty-signature (f)
  "the object of the function F, whose cells are its parameters and its result"
  (declare (type (unsigned-byte 32) f))
  (when (= (aref *dec-ty-sig* f) 0)
    (let ((n (dec-ty-new 0)))
      (declare (type (unsigned-byte 32) n))
      (when (/= n 0) (setf (tn-flags n) +dec-tn-func+))
      (setf (aref *dec-ty-sig* f) n)))
  (aref *dec-ty-sig* f))

(defun dec-ty-datum-slot (addr)
  "the place in *DEC-TY-AT* of the datum at ADDR, or the free one where it would be; 131072: no room"
  (declare (type (unsigned-byte 64) addr))
  (let ((slot (logand 131071 (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) -47))))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i 131072 131072)
      (when (or (= (aref *dec-ty-at* slot) 0) (= (aref *dec-ty-key* slot) addr)) (return slot))
      (setq slot (logand (1+ slot) 131071)))))

(defun dec-ty-tie-of (kind key place target)
  "the tie of the current function that has these, 0: none"
  (declare (type (unsigned-byte 8) kind place) (type (unsigned-byte 64) key) (type (unsigned-byte 32) target))
  (loop for e of-type (unsigned-byte 32) from (aref *dec-ty-from* *dec-ty-func*)
          below (if (= *dec-ty-final* 1) (aref *dec-ty-upto* *dec-ty-func*) (1+ (te-count)))
        do (when (and (= (te-key e) key) (= (te-kind e) kind) (= (te-place e) place) (= (te-target e) target))
             (return-from dec-ty-tie-of e)))
  0)

(defun dec-ty-tie (kind key place target node)
  (declare (type (unsigned-byte 8) kind place) (type (unsigned-byte 64) key) (type (unsigned-byte 32) target node))
  (when (and (= *dec-ty-final* 0) (/= node 0))
    (let ((e (te-alloc)))
      (declare (type (unsigned-byte 32) e))
      (when (/= e 0)
        (setf (te-kind e) kind (te-key e) key (te-place e) place (te-target e) target (te-node e) node
              (te-func e) *dec-ty-func* (te-next e) 0))))
  nil)

(defun dec-ty-outside (kind key target)
  "the object that the current function has for a function, a datum or a slot of its frame; 0: none"
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 64) key) (type (unsigned-byte 32) target))
  (let ((e (dec-ty-tie-of kind key 0 target)))
    (declare (type (unsigned-byte 32) e))
    (cond ((/= e 0) (dec-ty-find (te-node e)))
          ((and (= *dec-ty-final* 1) (/= kind +dec-te-slot+)) 0)
          (t (let ((n (dec-ty-new 0)))
               (declare (type (unsigned-byte 32) n))
               (when (and (/= n 0) (= kind +dec-te-func+)) (setf (tn-flags n) +dec-tn-func+))
               (dec-ty-tie kind key 0 target n)
               n)))))

(defun dec-ty-slot-of (imm)
  "the stack slot at byte IMM of the frame"
  (declare (type (unsigned-byte 64) imm))
  (let ((at (sext 64 imm)))
    (declare (type (signed-byte 64) at))
    (loop for s of-type (unsigned-byte 32) from 1 to (tl-count)
          do (when (= (tl-imm s) at) (return-from dec-ty-slot-of s)))
    (let ((s (tl-alloc)))
      (declare (type (unsigned-byte 32) s))
      (when (/= s 0)
        (setf (tl-imm s) at (tl-size s) 0 (tl-open s) 0 (tl-node s) (dec-ty-outside +dec-te-slot+ imm 0)
              (tl-top s) 0 (tl-var s) 0))
      s)))

;;; ---- addresses -------------------------------------------------------------------------------------------------

(defmacro dec-ty-is (v &rest ops) `(let ((o (dv-op ,v))) (or ,@(loop for o in ops collect `(= o (dop ,o))))))

(defmacro dec-ty-case (op &rest clauses)
  `(case ,op
     ,@(loop for (names . body) in clauses
             collect (cons (if (eq names 'otherwise) 'otherwise
                               (mapcar #'dec-op-number (if (consp names) names (list names))))
                           body))))

(defun dec-ty-scaled-p (v)
  "is V an index times a size?"
  (declare (type (unsigned-byte 32) v))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (loop (if (dec-ty-is x sext zext) (setq x (dv-a x)) (return)))
    (and (dec-ty-is x shl mul) (dec-const-p (dv-b x)))))

(defun dec-ty-base-of (a b force)
  "which of the two that are added is the pointer: A 1, B 2, 0 not known (with FORCE 1: A)"
  (declare (type (unsigned-byte 32) a b) (type (unsigned-byte 8) force))
  (let ((pa (or (dec-ty-is a stack addr) (dec-ty-flag-p a +dec-tn-ptr+)))
        (pb (or (dec-ty-is b stack addr) (dec-ty-flag-p b +dec-tn-ptr+))))
    (cond ((and pa (not pb)) 1)
          ((and pb (not pa)) 2)
          ((and (dec-ty-scaled-p b) (not (dec-ty-scaled-p a))) 1)
          ((and (dec-ty-scaled-p a) (not (dec-ty-scaled-p b))) 2)
          ((or pa (= force 1)) (if (and (not pa) (dec-ty-is a sext zext) (not (dec-ty-is b sext zext))) 2 1))
          (t 0))))

(defun dec-ty-index (v)
  "V, which is added to a pointer, as indices times sizes: into *DEC-TY-SCALE*, its constants into *DEC-TY-OFFSET*"
  (declare (type (unsigned-byte 32) v))
  (let ((todo0 v) (todo1 0) (steps 0))
    (declare (type (unsigned-byte 32) todo0 todo1 steps))
    (loop
      (when (or (= todo0 0) (> steps 16)) (return))
      (setq steps (1+ steps))
      (let ((x todo0) (size 1))
        (declare (type (unsigned-byte 32) x) (type (unsigned-byte 64) size))
        (setq todo0 todo1 todo1 0)
        (loop (if (dec-ty-is x sext zext) (setq x (dv-a x)) (return)))
        (cond
          ((and (dec-ty-is x add) (not (dec-const-p (dv-b x))) (= todo0 0)
                (or (dec-ty-scaled-p (dv-a x)) (dec-ty-scaled-p (dv-b x))))
           (setq todo0 (dv-a x) todo1 (dv-b x)))
          (t
           (when (and (dec-ty-is x shl mul) (dec-const-p (dv-b x)))
             (let ((k (dv-imm (dv-b x))))
               (declare (type (unsigned-byte 64) k))
               (setq size (if (dec-ty-is x mul) k (if (< k 24) (ash 1 (logand k 31)) 0)) x (dv-a x))))
           (when (and (dec-ty-is x add) (dec-const-p (dv-b x)) (< (abs (dec-signed (dv-b x))) 65536) (< size 65536))
             (setq *dec-ty-offset* (sext 64 (+ *dec-ty-offset* (* (dec-signed (dv-b x)) size)))))
           (when (and (< 0 size #x1000000) (< *dec-ty-nscale* 4))
             ;; the greatest first: an array of arrays
             (let ((i *dec-ty-nscale*))
               (declare (type (unsigned-byte 32) i))
               (loop (when (or (= i 0) (>= (aref *dec-ty-scale* (1- i)) size)) (return))
                     (setf (aref *dec-ty-scale* i) (aref *dec-ty-scale* (1- i)))
                     (setq i (1- i)))
               (setf (aref *dec-ty-scale* i) (wrap 32 size))
               (setq *dec-ty-nscale* (1+ *dec-ty-nscale*)))))))))
  nil)

(defun dec-ty-address (v force)
  "V as base + *DEC-TY-OFFSET* + the sum of index * *DEC-TY-SCALE* -> the base, 0: which is the base is not known"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) force))
  (setq *dec-ty-offset* 0 *dec-ty-nscale* 0)
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (dotimes (steps 32 0)
      (cond
        ((not (dec-ty-is x add)) (return x))
        ((dec-const-p (dv-b x))
         (setq *dec-ty-offset* (sext 64 (+ *dec-ty-offset* (dec-signed (dv-b x)))) x (dv-a x)))
        (t (case (dec-ty-base-of (dv-a x) (dv-b x) force)
             (1 (dec-ty-index (dv-b x)) (setq x (dv-a x)))
             (2 (dec-ty-index (dv-a x)) (setq x (dv-b x)))
             (otherwise (return 0))))))))

(defun dec-ty-base-object (base)
  "the object that the address BASE points to; BASE is a pointer from now on"
  (declare (type (unsigned-byte 32) base))
  (dec-ty-flag base +dec-tn-ptr+)
  (dec-ty-object (dec-ty-node base)))

(defun dec-ty-place (base size)
  "the node of what is SIZE bytes at the address that DEC-TY-ADDRESS took apart, or with SIZE 0 of the object there;
   0: unknown"
  (declare (type (unsigned-byte 32) base) (type (unsigned-byte 8) size))
  (let ((o (dec-ty-base-object base)) (at *dec-ty-offset*))
    (declare (type (unsigned-byte 32) o) (type (signed-byte 64) at))
    (if (or (= o 0) (< at 0) (>= at #x1000000))
        0
        (progn
          (dotimes (i *dec-ty-nscale*)
            ;; the element of an object that is one of an array is the object
            (unless (and (/= o 0) (dec-ty-frozen-p o) (= (tn-step o) (aref *dec-ty-scale* i)))
              (setq o (dec-ty-cell o (wrap 32 at) (aref *dec-ty-scale* i) 0) at 0)))
          (if (and (= size 0) (= at 0))
              o
              (dec-ty-cell o (wrap 32 at) 0 size))))))

;;; ---- what the operations say -----------------------------------------------------------------------------------

(defun dec-ty-leaf-object (v)
  "V, an address by itself, points to its datum, its function or its stack slot"
  (declare (type (unsigned-byte 32) v))
  (let ((n (dec-ty-node v)) (o 0))
    (declare (type (unsigned-byte 32) n o))
    (dec-ty-flag v +dec-tn-ptr+)
    (if (dec-ty-is v stack)
        (let ((s (dec-ty-slot-of (dv-imm v)))) (declare (type (unsigned-byte 32) s))
          (when (/= s 0) (setq o (tl-node s))))
        (let ((g (dec-ty-func-at (dv-imm v))))
          (declare (type (unsigned-byte 32) g))
          (setq o (if (/= g 0) (dec-ty-outside +dec-te-func+ 0 g) (dec-ty-outside +dec-te-datum+ (dv-imm v) 0)))))
    (when (and (/= n 0) (/= o 0) (not (dec-ty-frozen-p n)))
      (if (= (tn-obj n) 0) (setf (tn-obj n) o) (dec-ty-unify (tn-obj n) o))))
  nil)

(defun dec-ty-param (g k size)
  "the node of the parameter K of the function G, or of its result, as far as G's body has told; 0: it has not"
  (declare (type (unsigned-byte 32) g k) (type (unsigned-byte 8) size))
  (let ((o (aref *dec-ty-sig* g)))
    (declare (type (unsigned-byte 32) o))
    (when (= o 0) (return-from dec-ty-param 0))
    (let ((c (dec-ty-cell-of (dec-ty-find o) k 0 size)))
      (declare (type (unsigned-byte 32) c))
      (if (= c 0) 0 (dec-ty-find (tc-node c))))))

(defun dec-ty-pass (v x g k kind)
  "the value X is the argument K of the call V to the function G, or its result: a tie, and nothing that is shared"
  (declare (type (unsigned-byte 32) v x g k) (type (unsigned-byte 8) kind))
  (let ((n (dec-ty-param g k (ash (dv-width x) -3))) (place (if (= kind +dec-te-arg+) (wrap 8 k) 0)))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) place))
    (when (and (/= n 0) (logtest (tn-flags n) +dec-tn-ptr+)) (dec-ty-flag x +dec-tn-ptr+))
    (if (= *dec-ty-final* 0)
        (dec-ty-tie kind (dv-pc v) place g (dec-ty-node x))
        (let ((e (dec-ty-tie-of kind (dv-pc v) place g)))
          (declare (type (unsigned-byte 32) e))
          (cond ((/= e 0) (dec-ty-unify (dec-ty-node x) (te-node e)))
                ((and (= kind +dec-te-result+) (/= n 0)) (dec-ty-unify (dec-ty-node x) n))))))
  nil)

(defun dec-ty-call (v)
  "the call V: of a function that is known a tie for each argument and for its value, else one object for what the
   pointer that is called points to"
  (declare (type (unsigned-byte 32) v))
  (let* ((target (dv-a v)) (g (if (and (/= target 0) (dec-ty-is target addr)) (dec-ty-func-at (dv-imm target)) 0))
         (n (min (dec-nargs v) 255)) (o 0))
    (declare (type (unsigned-byte 32) target g n o))
    (when (/= g 0)
      (dotimes (k n)
        (let ((x (dec-arg v k)))
          (declare (type (unsigned-byte 32) x))
          (unless (dec-ty-is x undef clobber const) (dec-ty-pass v x g k +dec-te-arg+))))
      (when (and (> (dv-width v) 0) (> (dv-uses v) 0)) (dec-ty-pass v v g +dec-ty-result+ +dec-te-result+))
      (return-from dec-ty-call nil))
    (when (= target 0) (return-from dec-ty-call nil))
    (when (dec-ty-is target addr stack) (dec-ty-leaf-object target))
    (setq o (dec-ty-base-object target))
    (when (/= o 0)
      (setq o (dec-ty-find o))
      ;; what is loaded from and stored to is no function, whatever this call says
      (when (and (= (tn-first o) 0) (not (dec-ty-frozen-p o))) (setf (tn-flags o) (logior (tn-flags o) +dec-tn-func+)))
      (when (logtest (tn-flags o) +dec-tn-func+)
        (dotimes (k n)
          (let ((x (dec-arg v k)))
            (declare (type (unsigned-byte 32) x))
            (unless (dec-ty-is x undef clobber)
              (dec-ty-unify (dec-ty-node x) (dec-ty-cell o k 0 (ash (dv-width x) -3))))))
        (when (and (> (dv-width v) 0) (> (dv-uses v) 0))
          (dec-ty-unify (dec-ty-node v) (dec-ty-cell o +dec-ty-result+ 0 (ash (dv-width v) -3)))))))
  nil)

(defun dec-ty-say (v f)
  "what V's operation says of it and of its operands, whatever else is known"
  (declare (type (unsigned-byte 32) v f))
  (let ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) a b))
    (flet ((both (flag) (declare (type (unsigned-byte 8) flag)) (dec-ty-flag a flag) (dec-ty-flag b flag))
           (signs (s) (declare (type (unsigned-byte 8) s)) (dec-ty-sign a s) (dec-ty-sign b s))
           (word () (dec-ty-flag v +dec-tn-word+))
           (int () (dec-ty-flag v (logior +dec-tn-int+ +dec-tn-word+))))
      (dec-ty-case op
        (copy (dec-ty-unify (dec-ty-node v) (dec-ty-node a)))
        (phi (dotimes (i (dv-c v))
               (let ((x (dec-arg v i)))
                 (declare (type (unsigned-byte 32) x))
                 (unless (dec-ty-is x undef clobber) (dec-ty-unify (dec-ty-node v) (dec-ty-node x))))))
        (select (dec-ty-unify (dec-ty-node v) (dec-ty-node b)) (dec-ty-unify (dec-ty-node v) (dec-ty-node (dv-c v))))
        ((add sub) (word))
        ((mul or xor) (both +dec-tn-int+) (int))
        (and (dec-ty-flag b +dec-tn-int+) (word))
        ((not neg clz ctz popcnt bswap rol) (dec-ty-flag a +dec-tn-int+) (int))
        (shl (dec-ty-flag a +dec-tn-int+) (int))
        ((mulhs sdiv srem) (both +dec-tn-int+) (signs 1) (int) (dec-ty-sign v 1))
        ((mulhu udiv urem) (both +dec-tn-int+) (signs 0) (int) (dec-ty-sign v 0))
        (sar (dec-ty-flag a +dec-tn-int+) (dec-ty-sign a 1) (int) (dec-ty-sign v 1))
        (shr (dec-ty-flag a +dec-tn-int+) (dec-ty-sign a 0) (int) (dec-ty-sign v 0))
        (sext (dec-ty-sign a 1) (dec-ty-sign v 1) (word))
        (zext (dec-ty-sign a 0) (word))
        ((trunc bits concat) (word))
        ((slt sle)
         (signs 1) (dec-ty-unify (dec-ty-node a) (dec-ty-node b)) (dec-ty-flag v +dec-tn-bool+))
        ((ult ule)
         (signs 0) (dec-ty-unify (dec-ty-node a) (dec-ty-node b)) (dec-ty-flag v +dec-tn-bool+))
        ((eq ne) (dec-ty-unify (dec-ty-node a) (dec-ty-node b)) (dec-ty-flag v +dec-tn-bool+))
        ((lnot land lor) (dec-ty-flag v +dec-tn-bool+))
        ((feq flt fle funord) (both +dec-tn-float+) (dec-ty-flag v +dec-tn-bool+))
        ((fadd fsub fmul fdiv) (both +dec-tn-float+) (dec-ty-flag v +dec-tn-float+))
        ((fneg fabs fsqrt ftof) (dec-ty-flag a +dec-tn-float+) (dec-ty-flag v +dec-tn-float+))
        (fma (both +dec-tn-float+) (dec-ty-flag (dv-c v) +dec-tn-float+) (dec-ty-flag v +dec-tn-float+))
        (itof (dec-ty-sign a 1) (dec-ty-flag a +dec-tn-int+) (dec-ty-flag v +dec-tn-float+))
        (utof (dec-ty-sign a 0) (dec-ty-flag a +dec-tn-int+) (dec-ty-flag v +dec-tn-float+))
        (ftoi (dec-ty-flag a +dec-tn-float+) (int) (dec-ty-sign v 1))
        (ftou (dec-ty-flag a +dec-tn-float+) (int) (dec-ty-sign v 0))
        (call (dec-ty-call v))
        (arg
         (when (/= f 0)
           (let* ((o (dec-ty-signature f)) (k (wrap 32 (dv-imm v))) (size (ash (dv-width v) -3))
                  (n (dec-ty-cell o k 0 size)))
             (declare (type (unsigned-byte 32) o k n) (type (unsigned-byte 8) size))
             (when (/= n 0)
               (when (= *dec-ty-final* 0) (setf (tc-read (dec-ty-cell-of (dec-ty-find o) k 0 size)) 1))
               (dec-ty-unify (dec-ty-node v) n)))))
        (otherwise nil))
      ;; a constant other than 0 and 1 is no truth value
      (dotimes (k (dec-nargs v))
        (let ((x (dec-arg v k)))
          (declare (type (unsigned-byte 32) x))
          (when (and (dec-const-p x) (> (dv-imm x) 1)) (dec-ty-flag x +dec-tn-word+))))))
  nil)

(defun dec-ty-memory (v force)
  "the load or store V: its address points to an object that has its value"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) force))
  (let* ((x (if (dec-ty-is v load) v (dv-b v))) (base (dec-ty-address (dv-a v) force)) (size (ash (dv-width x) -3)))
    (declare (type (unsigned-byte 32) x base) (type (unsigned-byte 8) size))
    (when (and (/= base 0) (/= size 0))
      (dec-ty-unify (dec-ty-node x) (dec-ty-place base size))
      (when (dec-ty-is base stack)
        (let ((s (dec-ty-slot-of (dv-imm base))))
          (declare (type (unsigned-byte 32) s))
          (if (and (= *dec-ty-nscale* 0) (= *dec-ty-offset* 0))
              (setf (tl-size s) (max (tl-size s) size))
              (setf (tl-open s) 1))))))
  nil)

(defun dec-ty-sum (v force)
  "the sum or difference V, where one of the two is a pointer"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) force))
  (let* ((a (dv-a v)) (b (dv-b v)) (pa (dec-ty-flag-p a +dec-tn-ptr+)) (pb (dec-ty-flag-p b +dec-tn-ptr+)))
    (declare (type (unsigned-byte 32) a b))
    (cond
      ((dec-ty-is v sub)
       (cond ((and pa pb) (dec-ty-flag v +dec-tn-int+) (dec-ty-sign v 1))
             (pa (dec-ty-flag v +dec-tn-ptr+)
              (dec-ty-unify (dec-ty-object (dec-ty-node v)) (dec-ty-object (dec-ty-node a))))))
      ((or pa pb (dec-ty-flag-p v +dec-tn-ptr+))
       (let ((base (dec-ty-address v force)))
         (declare (type (unsigned-byte 32) base))
         (when (and (/= base 0) (/= base v))
           (dec-ty-flag v +dec-tn-ptr+)
           (when (= (aref *dec-ty-esc* v) 1)
             (when (and (dec-ty-is base stack)) (setf (tl-open (dec-ty-slot-of (dv-imm base))) 1))
             (if (= (dec-ty-node v) (dec-ty-node base))
                 ;; a pointer that goes on by a size: what it points to is an element of that size
                 (let* ((o (dec-ty-base-object base))
                        (step (if (> *dec-ty-nscale* 0) (aref *dec-ty-scale* (1- *dec-ty-nscale*))
                                  (wrap 32 (abs *dec-ty-offset*)))))
                   (declare (type (unsigned-byte 32) o step))
                   (when (and (/= o 0) (not (dec-ty-frozen-p o))) (setf (tn-step o) (dec-ty-gcd (tn-step o) step))))
                 (let ((n (dec-ty-place base 0)))
                   (declare (type (unsigned-byte 32) n))
                   (when (/= n 0) (dec-ty-unify (dec-ty-object (dec-ty-node v)) n))))))))))
  nil)

(defun dec-ty-escapes ()
  "*DEC-TY-ESC* of every value"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (aref *dec-ty-esc* v) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (setf (aref *dec-ty-esc* (db-cond b)) 1)
           (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (dotimes (k (dec-nargs v))
                 (unless (or (dec-ty-is v add sub) (and (= k 0) (dec-ty-is v load store)))
                   (setf (aref *dec-ty-esc* (dec-arg v k)) 1)))
               (setq v (dv-next v)))))
  (setf (aref *dec-ty-esc* 0) 0)
  nil)

(defmacro dec-ty-values ((v) &body body)
  "BODY for each value V of each block, in order; it may put values before V or at the end"
  `(loop for b of-type (unsigned-byte 32) from 1 to (db-count)
         do (let ((,v (db-first b)))
              (declare (type (unsigned-byte 32) ,v))
              (loop (when (= ,v 0) (return)) (progn ,@body) (setq ,v (dv-next ,v))))))

(defun dec-ty-returned (b bits)
  "what the C returns at the end of B with a result of BITS: the value, or what it was before it was made wider"
  (declare (type (unsigned-byte 32) b) (type (unsigned-byte 8) bits))
  (let ((c (db-cond b)))
    (declare (type (unsigned-byte 32) c))
    (if (and (/= c 0) (> (dv-width c) bits) (dec-ty-is c sext zext) (= (dv-width (dv-a c)) bits)) (dv-a c) c)))

(defun dec-ty-result-bits ()
  "the width of the result: less than the register's when every return makes a narrower value wider; 0: nothing is
   returned"
  (let ((wide 0) (narrow 0) (all t) (any nil))
    (declare (type (unsigned-byte 8) wide narrow))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (let ((c (db-cond b)))
               (declare (type (unsigned-byte 32) c))
               (when (and (= (db-end b) +dec-end-return+) (/= c 0) (not (dec-ty-is c undef clobber entry)))
                 (setq wide (max wide (dv-width c)))
                 (cond ((dec-ty-is c sext zext)
                        (when (and any (/= narrow (dv-width (dv-a c)))) (setq all nil))
                        (setq any t narrow (dv-width (dv-a c))))
                       ((not (dec-const-p c)) (setq all nil))))))
    (if (and any all) narrow wide)))

(defun dec-ty-solve (f)
  "the nodes of the current function, which is F"
  (declare (type (unsigned-byte 32) f))
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (aref *dec-ty-of* v) 0))
  (setf (aref *dec-ty-of* 0) 0)
  (tl-reset)
  (dec-ty-escapes)
  (dec-ty-values (v)
    (dotimes (k (dec-nargs v)) (when (dec-ty-is (dec-arg v k) addr stack) (dec-ty-leaf-object (dec-arg v k))))
    (when (dec-ty-is v addr stack)
      (dec-ty-leaf-object v)
      (when (and (dec-ty-is v stack) (= (aref *dec-ty-esc* v) 1))
        (setf (tl-open (dec-ty-slot-of (dv-imm v))) 1)))
    (dec-ty-say v f))
  (let ((bits (dec-ty-result-bits)))
    (declare (type (unsigned-byte 8) bits))
    (when (and (/= f 0) (/= bits 0))
      (let ((n (dec-ty-cell (dec-ty-signature f) +dec-ty-result+ 0 (ash bits -3))))
        (declare (type (unsigned-byte 32) n))
        (when (and (/= n 0) (= *dec-ty-final* 0))
          (setf (tc-read (dec-ty-cell-of (dec-ty-find (dec-ty-signature f)) +dec-ty-result+ 0
                                                      (ash bits -3))) 1))
        (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
              do (when (and (= (db-end b) +dec-end-return+) (/= (db-cond b) 0))
                   (let ((c (dec-ty-returned b bits)))
                     (declare (type (unsigned-byte 32) c))
                     (when (dec-ty-is c addr stack) (dec-ty-leaf-object c))
                     (unless (dec-ty-is c undef clobber entry) (dec-ty-unify (dec-ty-node c) n))))))))
  ;; which operand of a sum is the pointer may be known only from elsewhere: again until nothing is learnt, then by
  ;; force
  (let ((news 0) (force 0))
    (declare (type (unsigned-byte 32) news) (type (unsigned-byte 8) force))
    (dotimes (sweep 24)
      (setq news *dec-ty-news*)
      (dec-ty-values (v)
        (cond ((dec-ty-is v load store) (dec-ty-memory v force))
              ((dec-ty-is v add sub) (dec-ty-sum v force))))
      (when (= news *dec-ty-news*)
        (if (= force 1) (return) (setq force 1)))))
  ;; the sign goes through a sum, where nothing else tells
  (dotimes (sweep 3)
    (dec-ty-values (v)
      (when (dec-ty-is v add sub mul)
        (let ((n (dec-ty-node v)))
          (declare (type (unsigned-byte 32) n))
          (dotimes (k 2)
            (let ((m (dec-ty-node (dec-arg v k))))
              (declare (type (unsigned-byte 32) m))
              (when (and (= (tn-bits m) (tn-bits n)) (/= m n)
                         (not (logtest (logior (tn-flags m) (tn-flags n)) +dec-tn-ptr+)))
                (cond ((or (dec-ty-frozen-p m) (dec-ty-frozen-p n)))
                      ((and (= (tn-signed m) 0) (= (tn-unsigned m) 0))
                       (setf (tn-signed m) (min 1 (tn-signed n)) (tn-unsigned m) (min 1 (tn-unsigned n))))
                      ((and (= (tn-signed n) 0) (= (tn-unsigned n) 0))
                       (setf (tn-signed n) (min 1 (tn-signed m)) (tn-unsigned n) (min 1 (tn-unsigned m))))))))))))
  nil)

;;; ---- objects made plainer --------------------------------------------------------------------------------------

(declaim (type (unsigned-byte 32) *dec-ty-looks*))
(defparameter *dec-ty-looks* 0 "how many objects one DEC-TY-EXTENT has looked at")

;; It calls itself at most 4 deep and looks at 64 objects at most: an object that is found to hold itself ends too.
(defun dec-ty-extent-in (o depth)
  (declare (type (unsigned-byte 32) o) (type (unsigned-byte 8) depth))
  (let* ((x (dec-ty-find o)) (c (tn-first x)) (end (tn-step x)))
    (declare (type (unsigned-byte 32) x c end))
    (setq *dec-ty-looks* (1+ *dec-ty-looks*))
    (when (dec-ty-frozen-p x) (return-from dec-ty-extent-in (dec-ty-extent-of x)))
    (loop
      (when (= c 0) (return end))
      (setq end (max end (min #x1000000
                              (+ (tc-offset c)
                                 (cond ((/= (tc-size c) 0) (tc-size c))
                                       ((/= (tc-stride c) 0) (tc-stride c))
                                       ((and (< depth 4) (< *dec-ty-looks* 64))
                                        (dec-ty-extent-in (tc-node c) (1+ depth)))
                                       (t 0))))))
      (setq c (tc-next c)))))

(defun dec-ty-extent (o)
  "the bytes from the start of the object O that are known to be its"
  (declare (type (unsigned-byte 32) o))
  (setq *dec-ty-looks* 0)
  (dec-ty-extent-in o 0))

(defun dec-ty-drop-cell (o cell)
  (declare (type (unsigned-byte 32) o cell))
  (if (= (tn-first o) cell)
      (setf (tn-first o) (tc-next cell))
      (let ((c (tn-first o)))
        (declare (type (unsigned-byte 32) c))
        (loop (when (or (= c 0) (= (tc-next c) cell)) (return)) (setq c (tc-next c)))
        (when (/= c 0) (setf (tc-next c) (tc-next cell)))))
  nil)

(defun dec-ty-plainer (o whole)
  "one change that makes the object O plainer -> was there one? WHOLE 1: all the program's uses of it are known"
  (declare (type (unsigned-byte 32) o) (type (unsigned-byte 8) whole))
  (let ((c (tn-first o)) (step (tn-step o)))
    (declare (type (unsigned-byte 32) c step))
    (block done
      (when (logtest (tn-flags o) +dec-tn-func+) (return-from done nil))
      (loop
        (when (= c 0) (return-from done nil))
        (let ((at (tc-offset c)) (stride (tc-stride c)) (size (tc-size c)) (n (dec-ty-find (tc-node c)))
              (d (tn-first o)) (alone t)
              (room 0))
          (declare (type (unsigned-byte 32) at stride n d room) (type (unsigned-byte 8) size))
          ;; the object itself at its own start
          (when (and (= size 0) (= stride 0) (= at 0))
            (dec-ty-drop-cell o c)
            (dec-ty-unify o n)
            (return-from done t))
          ;; what is past an element is the same place of a later one
          (when (and (= whole 1) (/= step 0) (>= at step))
            (let ((low (mod at step)) (long (if (/= size 0) size (if (/= stride 0) stride (dec-ty-extent n)))))
              (declare (type (unsigned-byte 32) low long))
              (if (<= (+ low long) step)
                  (progn (dec-ty-drop-cell o c) (dec-ty-unify (dec-ty-cell o low stride size) n))
                  (setf (tn-step o) 0))
              (return-from done t)))
          (when (and (= size 0) (= stride 0) (/= n o)) (setq room (dec-ty-extent n)))
          (loop
            (when (= d 0) (return))
            (when (/= d c)
              (let ((dat (tc-offset d)) (dn (dec-ty-find (tc-node d))) (dsize (tc-size d)) (dstride (tc-stride d)))
                (declare (type (unsigned-byte 32) dat dn dstride) (type (unsigned-byte 8) dsize))
                ;; two arrays with one size of elements, one inside the other's element: one array of a structure
                (when (and (/= stride 0) (= stride dstride) (< at dat) (< (- dat at) stride))
                  (dec-ty-drop-cell o d)
                  (dec-ty-unify (dec-ty-cell n (- dat at) 0 0) dn)
                  (return-from done t))
                ;; a cell in the middle of an object that is known by itself is that one's
                (when (and (/= room 0) (>= dat at) (/= dn n) (< (- dat at) room) (or (/= dsize 0) (> dat at)))
                  (dec-ty-drop-cell o d)
                  (dec-ty-unify (dec-ty-cell n (- dat at) dstride dsize) dn)
                  (return-from done t))
                (when (and (= whole 1) (/= stride 0)
                           (> (+ dat (if (/= dsize 0) dsize
                                         (if (/= dstride 0) (1+ dstride) (dec-ty-extent dn)))) stride))
                  (setq alone nil))))
            (setq d (tc-next d)))
          ;; an array with nothing of the object past its first element: the object is the element
          (when (and (= whole 1) (/= stride 0) (< at stride) alone)
            (dec-ty-drop-cell o c)
            (setf (tn-step o) (dec-ty-gcd (tn-step o) stride))
            (when (/= n o) (dec-ty-unify (dec-ty-cell o at 0 0) n))
            (return-from done t)))
        (setq c (tc-next c))))))

(defun dec-ty-plain-objects (from whole)
  "the objects from node FROM on made plainer"
  (declare (type (unsigned-byte 32) from) (type (unsigned-byte 8) whole))
  (dotimes (sweep 4)
    (let ((changed nil))
      (loop for n of-type (unsigned-byte 32) from from to (tn-count)
            do (when (and (= (tn-up n) n) (= (tn-bits n) 0))
                 (dotimes (k 256) (if (and (= (tn-up n) n) (dec-ty-plainer n whole)) (setq changed t) (return)))))
      (unless changed (return))))
  nil)

(defmacro dec-ty-swap (a b) `(let ((x ,a)) (setf ,a ,b ,b x)))

(defun dec-ty-stack-objects ()
  "the slots in order, and those inside an object that is known to be longer joined to it"
  (loop for i of-type (unsigned-byte 32) from 2 to (tl-count)
        do (let ((k i))
             (declare (type (unsigned-byte 32) k))
             (loop
               (when (or (= k 1) (<= (tl-imm (1- k)) (tl-imm k))) (return))
               (dec-ty-swap (tl-imm k) (tl-imm (1- k))) (dec-ty-swap (tl-size k) (tl-size (1- k)))
               (dec-ty-swap (tl-open k) (tl-open (1- k))) (dec-ty-swap (tl-node k) (tl-node (1- k)))
               (setq k (1- k)))))
  (let ((top 0))
    (declare (type (unsigned-byte 32) top))
    (loop for i of-type (unsigned-byte 32) from 1 to (tl-count)
          do (when (/= (tl-node i) 0)
               (setf (tl-size i) (max (tl-size i) (dec-ty-extent (tl-node i))))
               (when (< (tl-imm i) 0) (setf (tl-size i) (wrap 32 (min (tl-size i) (- (tl-imm i)))))))
             (if (and (/= top 0) (< (tl-imm i) (+ (tl-imm top) (tl-size top))) (/= (tl-node i) 0) (/= (tl-node top) 0))
                 (let ((at (wrap 32 (- (tl-imm i) (tl-imm top)))))
                   (declare (type (unsigned-byte 32) at))
                   (dec-ty-unify (dec-ty-cell (tl-node top) at 0 0) (tl-node i))
                   (setf (tl-top i) top (tl-size top) (max (tl-size top) (wrap 32 (+ at (tl-size i))))))
                 (progn
                   ;; one whose address went out may go on up to the next, clamped at sp+0 for negative local slots
                   (when (and (/= top 0) (= (tl-open top) 1) (/= (tl-node top) 0)
                              (let ((c (tn-first (dec-ty-find (tl-node top))))) (declare (type (unsigned-byte 32) c))
                                (or (= c 0) (/= (tn-step (dec-ty-find (tl-node top))) 0) (/= (tc-stride c) 0))))
                     (let ((cap (if (and (< (tl-imm top) 0) (> (tl-imm i) 0)) 0 (tl-imm i))))
                       (declare (type (signed-byte 64) cap))
                       (when (< (- cap (tl-imm top)) 65536)
                         (setf (tl-size top) (max (tl-size top) (wrap 32 (- cap (tl-imm top))))))))
                   (setf (tl-top i) i)
                   (setq top i)))))
  nil)

(defun dec-ty-holds-p (x y depth)
  "is the object Y the object X, or in it?"
  (declare (type (unsigned-byte 32) x y) (type (unsigned-byte 8) depth))
  (when (= x y) (return-from dec-ty-holds-p t))
  (when (>= depth 5) (return-from dec-ty-holds-p nil))
  (let ((c (tn-first x)))
    (declare (type (unsigned-byte 32) c))
    (loop
      (when (= c 0) (return nil))
      (when (and (= (tc-size c) 0) (dec-ty-holds-p (dec-ty-find (tc-node c)) y (1+ depth))) (return t))
      (setq c (tc-next c)))))

;;; ---- one structure from what many functions know of it ---------------------------------------------------------

;; What is given to a function has at least the members that the function uses: a subtype, as in TIE [LEE11] and retypd
;; (M. Noonan, A. Loginov, D. Cok, "Polymorphic Type Inference for Machine Code", PLDI 2016,
;; https://doi.org/10.1145/2908080.2908119). Here a tie makes two objects one where they agree, and only where it is
;; likely that they are one. The givers of one parameter vote. Where they differ among themselves from some offset on,
;; the parameter is a structure that ends there (TN-LIMIT), and the longer ones begin with it: a cell of no size at
;; offset 0, the base.

(declaim (type (unsigned-byte 32) *dec-ty-agree* *dec-ty-clashes* *dec-ty-nlist* *dec-ty-nforms* *dec-ty-stamps*)
         (type (simple-array (unsigned-byte 32) (1048576)) *dec-ty-head* *dec-ty-forms*)
         (type (simple-array (unsigned-byte 32) (8192)) *dec-ty-list*)
         (type (simple-array (unsigned-byte 32) (1048576)) *dec-ty-votes*)
         (type (simple-array (unsigned-byte 32) (131072)) *dec-ty-cover*))
(defconstant +dec-ty-tally+ 131072)               ; the votes are counted for the offsets below this
(defparameter *dec-ty-agree* 0)
(defparameter *dec-ty-clashes* 0)
(defparameter *dec-ty-nlist* 0)
(defparameter *dec-ty-nforms* 0)
(defparameter *dec-ty-stamps* 0)
(defparameter *dec-ty-head* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0)
  "of a parameter's cell, the first of its ties")
(defparameter *dec-ty-forms* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0)
  "the parameters, those with the most givers first")
(defparameter *dec-ty-list* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
  "the different objects that one parameter is given")
(defparameter *dec-ty-votes* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0)
  "for an offset, how many have there 1, 2, 4 bytes, a float, a pointer, 8 bytes")
(defparameter *dec-ty-cover* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0)
  "for an offset, how many have a cell over it")

(defun dec-ty-base (o)
  "the object that O begins with, 0: none"
  (declare (type (unsigned-byte 32) o))
  (let ((c (dec-ty-cell-of o 0 0 0))) (declare (type (unsigned-byte 32) c)) (if (= c 0) 0 (dec-ty-find (tc-node c)))))

(defun dec-ty-room (o)
  "the bytes from the start of O in which everything is its"
  (declare (type (unsigned-byte 32) o))
  (max (tn-limit o) (dec-ty-extent-of o)))

(defun dec-ty-over-p (y x)
  "does Y begin with X, or with one that does?"
  (declare (type (unsigned-byte 32) y x))
  (let ((b y))
    (declare (type (unsigned-byte 32) b))
    (dotimes (i 8 nil) (setq b (dec-ty-base b)) (when (= b 0) (return nil)) (when (= b x) (return t)))))

(defun dec-ty-look (obj offset size flags)
  "what the object OBJ has at OFFSET for SIZE bytes of a value with FLAGS -> 0 nothing, 1 the same, 2 something else"
  (declare (type (unsigned-byte 32) obj offset) (type (unsigned-byte 8) size flags))
  (let ((o obj) (at offset))
    (declare (type (unsigned-byte 32) o at))
    (dotimes (turn 6 0)
      (let ((c (tn-first o)) (best 0) (clash nil))
        (declare (type (unsigned-byte 32) c best))
        (loop
          (when (= c 0) (return))
          (let ((co (tc-offset c)) (cs (tc-size c)))
            (declare (type (unsigned-byte 32) co) (type (unsigned-byte 8) cs))
            (cond
              ((/= cs 0)
               (if (and (= co at) (= cs size))
                   (let ((g (tn-flags (dec-ty-find (tc-node c)))))
                     (declare (type (unsigned-byte 8) g))
                     (return-from dec-ty-look
                       (if (or (and (logtest flags +dec-tn-float+) (logtest g (logior +dec-tn-ptr+ +dec-tn-int+)))
                               (and (logtest g +dec-tn-float+) (logtest flags (logior +dec-tn-ptr+ +dec-tn-int+))))
                           2 1)))
                   (when (and (< co (+ at size)) (< at (+ co cs))) (setq clash t))))
              ((and (<= co at) (or (= best 0) (> co (tc-offset best)))
                    (< (- at co) (if (/= (tc-stride c) 0) (tc-stride c) (dec-ty-room (dec-ty-find (tc-node c))))))
               (setq best c))))
          (setq c (tc-next c)))
        (when clash (return 2))
        (when (= best 0) (return 0))
        (setq at (- at (tc-offset best)) o (dec-ty-find (tc-node best)))))))

(defun dec-ty-match (x y at end depth)
  "*DEC-TY-AGREE* and *DEC-TY-CLASHES* grow by the cells of Y, which is AT bytes into X, that X has too, below END"
  (declare (type (unsigned-byte 32) x y at end) (type (unsigned-byte 8) depth))
  (let ((c (tn-first y)))
    (declare (type (unsigned-byte 32) c))
    (loop
      (when (= c 0) (return))
      (let ((to (+ at (tc-offset c))) (n (dec-ty-find (tc-node c))))
        (declare (type (unsigned-byte 32) to n))
        (when (< to end)
          (if (/= (tc-size c) 0)
              (case (dec-ty-look x to (tc-size c) (tn-flags n))
                (1 (setq *dec-ty-agree* (1+ *dec-ty-agree*)))
                (2 (setq *dec-ty-clashes* (1+ *dec-ty-clashes*))))
              (when (and (< depth 4) (/= n x)) (dec-ty-match x n to end (1+ depth))))))
      (setq c (tc-next c))))
  nil)

(defun dec-ty-fewer-p (x y)
  "has X fewer cells than Y?"
  (declare (type (unsigned-byte 32) x y))
  (let ((c (tn-first x)) (d (tn-first y)))
    (declare (type (unsigned-byte 32) c d))
    (loop (when (= d 0) (return nil)) (when (= c 0) (return t)) (setq c (tc-next c) d (tc-next d)))))

(defun dec-ty-agree-p (x y end)
  "do the objects X and Y have the same below END, but for a union here and there?"
  (declare (type (unsigned-byte 32) x y end))
  (setq *dec-ty-agree* 0 *dec-ty-clashes* 0)
  (if (dec-ty-fewer-p x y) (dec-ty-match y x 0 end 0) (dec-ty-match x y 0 end 0))
  (<= (* 8 *dec-ty-clashes*) *dec-ty-agree*))

(defun dec-ty-relation (x y)
  "the objects X and Y are 1: one; 2: Y begins with X; 3: X begins with Y; 0: strangers"
  (declare (type (unsigned-byte 32) x y))
  (let ((lx (tn-limit x)) (ly (tn-limit y)) (ex (dec-ty-extent-of x)) (ey (dec-ty-extent-of y))
        (fx (logand (tn-flags x) +dec-tn-func+)) (fy (logand (tn-flags y) +dec-tn-func+)))
    (declare (type (unsigned-byte 32) lx ly ex ey) (type (unsigned-byte 8) fx fy))
    (cond
      ((= x y) 1)
      ((/= fx fy) (if (or (= (tn-first x) 0) (= (tn-first y) 0)) 1 0))
      ((/= fx 0) 1)
      ((dec-ty-over-p y x) 2)
      ((dec-ty-over-p x y) 3)
      ((or (dec-ty-holds-p x y 0) (dec-ty-holds-p y x 0)) 0)
      ((or (and (/= (tn-step x) 0) (> ey (tn-step x))) (and (/= (tn-step y) 0) (> ex (tn-step y)))) 0)
      ((and (/= lx 0) (> ey lx)) (if (and (or (= ly 0) (<= ex ly)) (dec-ty-agree-p x y lx)) 2 0))
      ((and (/= ly 0) (> ex ly)) (if (dec-ty-agree-p x y ly) 3 0))
      ((dec-ty-agree-p x y #xFFFFFFFF) 1)
      (t 0))))

(defun dec-ty-put (obj cell)
  "the cell CELL, which is in no object, is one of the object OBJ, or of one in it: it, or its node with the one there"
  (declare (type (unsigned-byte 32) obj cell))
  (let ((o obj) (at (tc-offset cell)) (size (tc-size cell)) (stride (tc-stride cell)))
    (declare (type (unsigned-byte 32) o at stride) (type (unsigned-byte 8) size))
    (dotimes (turn 8)
      (let ((d (dec-ty-cell-of o at stride size)) (best 0) (c (tn-first o)))
        (declare (type (unsigned-byte 32) d best c))
        (when (/= d 0)
          (setf (tc-read d) (logior (tc-read d) (tc-read cell)) (tc-times d) (wrap 32 (+ (tc-times d) (tc-times cell))))
          (dec-ty-push (tc-node d) (tc-node cell))
          (return-from dec-ty-put nil))
        (loop
          (when (= c 0) (return))
          (when (and (= (tc-size c) 0) (= (tc-stride c) 0) (<= (tc-offset c) at)
                     (or (= best 0) (> (tc-offset c) (tc-offset best)))
                     (< (- at (tc-offset c)) (dec-ty-room (dec-ty-find (tc-node c))))
                     (or (/= size 0) (> at (tc-offset c))))
            (setq best c))
          (setq c (tc-next c)))
        (when (= best 0) (return))
        (setq at (- at (tc-offset best)) o (dec-ty-find (tc-node best)))))
    (setf (tc-offset cell) at (tc-next cell) (tn-first o) (tn-first o) cell
          (tn-ext o) (max (tn-ext o)
                          (wrap 32 (+ at (cond ((/= size 0) size) ((/= stride 0) stride)
                                               (t (dec-ty-extent-of (dec-ty-find (tc-node cell))))))))))
  nil)

(defun dec-ty-begins (y x)
  "the object Y, which goes on where X ends, begins with X: the cells of Y there are X's"
  (declare (type (unsigned-byte 32) y x))
  (let ((c (tn-first x)) (n 0))
    (declare (type (unsigned-byte 32) c n))
    (loop (when (= c 0) (return)) (setq n (1+ n) c (tc-next c)))
    ;; one or two scalars at the start are no structure by themselves
    (when (or (< n 3) (dec-ty-over-p y x) (dec-ty-holds-p x y 0)) (return-from dec-ty-begins nil)))
  (let ((o y))
    (declare (type (unsigned-byte 32) o))
    (dotimes (turn 8)
      (let ((b (dec-ty-base o)))
        (declare (type (unsigned-byte 32) b))
        (when (= b 0) (return))
        (case (dec-ty-relation x b)
          (1 (dec-ty-push x b) (return-from dec-ty-begins nil))
          (2 (setq o b))                          ; the one that it begins with begins with X
          (3 (setf (tc-node (dec-ty-cell-of o 0 0 0)) x) ; and X with that
           (setq o x x b)
           (return))
          (otherwise (return-from dec-ty-begins nil)))))
    (when (or (dec-ty-over-p o x) (dec-ty-holds-p x o 0) (/= (dec-ty-base o) 0)) (return-from dec-ty-begins nil))
    (let ((room (dec-ty-room x)) (c (tn-first o)) (moved 0) (cell (tc-alloc)))
      (declare (type (unsigned-byte 32) room c moved cell))
      (when (= cell 0) (return-from dec-ty-begins nil))
      (setf (tn-first o) 0)
      (loop
        (when (= c 0) (return))
        (let ((next (tc-next c)))
          (declare (type (unsigned-byte 32) next))
          (if (< (tc-offset c) room)
              (setf (tc-next c) moved moved c)
              (setf (tc-next c) (tn-first o) (tn-first o) c))
          (setq c next)))
      (setf (tc-offset cell) 0 (tc-stride cell) 0 (tc-size cell) 0 (tc-read cell) 0 (tc-times cell) 1 (tc-node cell) x
            (tc-next cell) (tn-first o) (tn-first o) cell)
      (loop
        (when (= moved 0) (return))
        (let ((next (tc-next moved)))
          (declare (type (unsigned-byte 32) next))
          ;; what X has otherwise is a cast of this one's functions
          (if (or (= (tc-size moved) 0)
                  (/= (dec-ty-look x (tc-offset moved) (tc-size moved) (tn-flags (dec-ty-find (tc-node moved)))) 2))
              (dec-ty-put x moved))
          (setq moved next)))))
  nil)

(defun dec-ty-take (x y)
  "the object Y is the object X from now on, its cells X's"
  (declare (type (unsigned-byte 32) x y))
  (let ((c (tn-first y)))
    (declare (type (unsigned-byte 32) c))
    (setf (tn-up y) x (tn-first y) 0 (tn-flags x) (logior (tn-flags x) (tn-flags y))
          (tn-step x) (dec-ty-gcd (tn-step x) (tn-step y)) (tn-ext x) (max (tn-ext x) (tn-ext y))
          (tn-limit x) (cond ((= (tn-limit x) 0) (tn-limit y)) ((= (tn-limit y) 0) (tn-limit x))
                             (t (max (min (tn-limit x) (tn-limit y)) (tn-ext x)))))
    (loop
      (when (= c 0) (return))
      (let ((next (tc-next c)))
        (declare (type (unsigned-byte 32) next))
        (dec-ty-put x c)
        (setq c next))))
  nil)

(defun dec-ty-join-objects (x y)
  "the objects X and Y are made one, or one begins with the other, or they stay as they are"
  (declare (type (unsigned-byte 32) x y))
  (case (dec-ty-relation x y)
    (1 (when (/= x y) (if (dec-ty-fewer-p x y) (dec-ty-take y x) (dec-ty-take x y))))
    (2 (dec-ty-begins y x))
    (3 (dec-ty-begins x y)))
  nil)

(defun dec-ty-settle ()
  "the pairs that wait joined, and those that come of it"
  (loop
    (when (= *dec-ty-pending* 0) (return))
    (setq *dec-ty-pending* (1- *dec-ty-pending*))
    (let ((x (dec-ty-find (aref *dec-ty-pend-a* *dec-ty-pending*)))
          (y (dec-ty-find (aref *dec-ty-pend-b* *dec-ty-pending*))))
      (declare (type (unsigned-byte 32) x y))
      (cond
        ((or (= x y) (/= (tn-bits x) (tn-bits y))))
        ((= (tn-bits x) 0) (dec-ty-join-objects x y))
        ((dec-ty-odd-p x y))
        (t
         (let* ((a (tn-obj x)) (b (tn-obj y)) (p (dec-ty-find a)) (q (dec-ty-find b)))
           (declare (type (unsigned-byte 32) a b p q))
           ;; two pointers are one only when what they point to is: a field that holds many kinds leaves each its own
           (if (and (/= a 0) (/= b 0) (/= (dec-ty-relation p q) 1))
               (dec-ty-join-objects p q)
               (progn
                 (setf (tn-up y) x (tn-flags x) (logior (tn-flags x) (tn-flags y))
                       (tn-signed x) (min 255 (+ (tn-signed x) (tn-signed y)))
                       (tn-unsigned x) (min 255 (+ (tn-unsigned x) (tn-unsigned y))))
                 (cond ((= a 0) (setf (tn-obj x) b))
                       ((/= b 0) (dec-ty-join-objects p q))))))))))
  nil)

(defun dec-ty-link (m n)
  "the value's nodes M and N point to objects that are to be joined; one that has none has the other's"
  (declare (type (unsigned-byte 32) m n))
  (let ((x (dec-ty-find m)) (y (dec-ty-find n)) (no (logior +dec-tn-float+ +dec-tn-int+ +dec-tn-bool+)))
    (declare (type (unsigned-byte 32) x y) (type (unsigned-byte 8) no))
    (when (and (/= x y) (/= x 0) (/= y 0) (= (tn-bits x) (tn-bits y)))
      (let ((a (tn-obj x)) (b (tn-obj y)))
        (declare (type (unsigned-byte 32) a b))
        (cond ((and (= a 0) (= b 0)))
              ((= a 0)
               (unless (logtest (tn-flags x) no) (setf (tn-obj x) b (tn-flags x) (logior (tn-flags x) +dec-tn-ptr+))))
              ((= b 0)
               (unless (logtest (tn-flags y) no) (setf (tn-obj y) a (tn-flags y) (logior (tn-flags y) +dec-tn-ptr+))))
              (t (dec-ty-push a b) (dec-ty-settle))))))
  nil)

(defun dec-ty-vote (o at depth sign)
  "the cells of O, which is AT bytes into what votes, counted (SIGN 1) or taken back (0)"
  (declare (type (unsigned-byte 32) o at) (type (unsigned-byte 8) depth sign))
  (let ((c (tn-first o)) (one (if (= sign 1) 1 #xFFFFFFFF)))
    (declare (type (unsigned-byte 32) c one))
    (loop
      (when (= c 0) (return))
      (let ((to (+ at (tc-offset c))) (n (dec-ty-find (tc-node c))) (size (tc-size c)))
        (declare (type (unsigned-byte 32) to n) (type (unsigned-byte 8) size))
        (when (< to (- +dec-ty-tally+ 16))
          (if (= size 0)
              (when (< depth 4) (dec-ty-vote n to (1+ depth) sign))
              (let ((slot (+ (* 8 to) (case size (1 0) (2 1)
                                        (4 (cond ((logtest (tn-flags n) +dec-tn-float+) 3)
                                                 ((logtest (tn-flags n) (logior +dec-tn-ptr+ +dec-tn-int+)) 4) (t 2)))
                                        (otherwise 5)))))
                (declare (type (unsigned-byte 32) slot))
                (setf (aref *dec-ty-votes* slot) (wrap 32 (+ (aref *dec-ty-votes* slot) one)))
                (dotimes (i size)
                  (setf (aref *dec-ty-cover* (+ to i)) (wrap 32 (+ (aref *dec-ty-cover* (+ to i)) one))))))))
      (setq c (tc-next c))))
  nil)

(defun dec-ty-differ (from end)
  "the offset from FROM on, below END, where those who voted begin to differ, and go on to; 0: they do not"
  (declare (type (unsigned-byte 32) from end))
  (let ((all 0) (against 0) (at 0) (b (min end (- +dec-ty-tally+ 16))) (few (floor *dec-ty-nlist* 16)))
    (declare (type (unsigned-byte 32) all against at b few))
    (loop
      (when (<= b from) (return))
      (setq b (1- b))
      (let* ((v (* 8 b)) (w (aref *dec-ty-votes* (+ v 2))) (f (aref *dec-ty-votes* (+ v 3)))
             (p (aref *dec-ty-votes* (+ v 4)))
             (most (max (aref *dec-ty-votes* v) (aref *dec-ty-votes* (+ v 1)) (+ w (max f p))
                        (aref *dec-ty-votes* (+ v 5))))
             (here (aref *dec-ty-cover* b)))
        (declare (type (unsigned-byte 32) v w f p most here))
        (when (/= most 0)
          (setq all (wrap 32 (+ all here)) against (wrap 32 (+ against (- here (min here most)))))
          (when (and (> (- here (min here most)) few) (>= (* 6 against) all)) (setq at b)))))
    at))

(defun dec-ty-form (c)
  "the ties of the parameter whose cell is C: what it is given is one, or begins with one"
  (declare (type (unsigned-byte 32) c))
  (let* ((n (dec-ty-find (tc-node c))) (p (if (= (tn-obj n) 0) 0 (dec-ty-find (tn-obj n)))) (end 0) (from 0) (limit 0))
    (declare (type (unsigned-byte 32) n p end from limit))
    (when (logtest (tn-flags n) (logior +dec-tn-float+ +dec-tn-int+ +dec-tn-bool+)) (return-from dec-ty-form nil))
    (setq *dec-ty-nlist* 0 *dec-ty-stamps* (1+ *dec-ty-stamps*))
    (when (/= p 0) (setf (aref *dec-ty-to* p) *dec-ty-stamps*) (setq from (dec-ty-extent-of p)))
    (let ((e (aref *dec-ty-head* c)))
      (declare (type (unsigned-byte 32) e))
      (loop
        (when (= e 0) (return))
        (let* ((m (dec-ty-find (te-node e))) (o (if (= (tn-obj m) 0) 0 (dec-ty-find (tn-obj m)))))
          (declare (type (unsigned-byte 32) m o))
          (when (and (/= o 0) (/= (aref *dec-ty-to* o) *dec-ty-stamps*) (< *dec-ty-nlist* 8192))
            (setf (aref *dec-ty-to* o) *dec-ty-stamps* (aref *dec-ty-list* *dec-ty-nlist*) o)
            (setq *dec-ty-nlist* (1+ *dec-ty-nlist*) end (max end (dec-ty-extent-of o)))))
        (setq e (te-next e))))
    (when (and (> *dec-ty-nlist* 1) (> end from))
      (when (/= p 0) (dec-ty-vote p 0 0 1))
      (dotimes (i *dec-ty-nlist*) (dec-ty-vote (aref *dec-ty-list* i) 0 0 1))
      (setq limit (dec-ty-differ from end))
      (when (/= p 0) (dec-ty-vote p 0 0 0))
      (dotimes (i *dec-ty-nlist*) (dec-ty-vote (aref *dec-ty-list* i) 0 0 0)))
    (when (/= limit 0)
      ;; of two or three that differ nothing is learnt but that they do
      (when (or (< *dec-ty-nlist* 4) (and (= from 0) (< limit 4))) (return-from dec-ty-form nil))
      (when (= p 0)
        (setq p (dec-ty-new 0))
        (when (= p 0) (return-from dec-ty-form nil))
        (setf (tn-obj n) p (tn-flags n) (logior (tn-flags n) +dec-tn-ptr+)))
      (setf (tn-limit p) (if (= (tn-limit p) 0) limit (max from (min limit (tn-limit p))))))
    (let ((e (aref *dec-ty-head* c)))
      (declare (type (unsigned-byte 32) e))
      (loop (when (= e 0) (return)) (dec-ty-link n (te-node e)) (setq e (te-next e)))))
  nil)

(defun dec-ty-formals ()
  "the parameters and results that have ties, each with its ties in a list, the ones with the most first"
  (loop for c of-type (unsigned-byte 32) from 0 to (tc-count)
        do (setf (aref *dec-ty-head* c) 0 (aref *dec-ty-cell-to* c) 0))
  (setq *dec-ty-nforms* 0)
  (loop for e of-type (unsigned-byte 32) from 1 to (te-count)
        do (when (<= (te-kind e) +dec-te-result+)
             (let* ((g (te-target e)) (o (dec-ty-find (dec-ty-signature g))) (m (dec-ty-find (te-node e)))
                    (size (ash (tn-bits m) -3)) (k (if (= (te-kind e) +dec-te-arg+) (te-place e) +dec-ty-result+))
                    (c (dec-ty-cell-of o k 0 size)))
               (declare (type (unsigned-byte 32) g o m k c) (type (unsigned-byte 8) size))
               ;; of a function without a body the calls tell what it is given
               (when (and (= c 0) (/= (df-why g) 0))
                 (dec-ty-cell o k 0 size)
                 (setq c (dec-ty-cell-of o k 0 size)))
               (when (/= c 0)
                 (when (= (aref *dec-ty-head* c) 0)
                   (setf (aref *dec-ty-forms* *dec-ty-nforms*) c)
                   (setq *dec-ty-nforms* (1+ *dec-ty-nforms*)))
                 (setf (te-next e) (aref *dec-ty-head* c) (aref *dec-ty-head* c) e)
                 (setf (aref *dec-ty-cell-to* c) (1+ (aref *dec-ty-cell-to* c)))))))
  ;; a heap, by the counts
  (let ((n *dec-ty-nforms*))
    (declare (type (unsigned-byte 32) n))
    (flet ((down (start end)
             (declare (type (unsigned-byte 32) start end))
             (let ((i start))
               (declare (type (unsigned-byte 32) i))
               (loop
                 (let ((k (1+ (* 2 i))))
                   (declare (type (unsigned-byte 32) k))
                   (when (>= k end) (return))
                   (when (and (< (1+ k) end) (< (aref *dec-ty-cell-to* (aref *dec-ty-forms* (1+ k)))
                                                (aref *dec-ty-cell-to* (aref *dec-ty-forms* k))))
                     (setq k (1+ k)))
                   (when (<= (aref *dec-ty-cell-to* (aref *dec-ty-forms* i))
                             (aref *dec-ty-cell-to* (aref *dec-ty-forms* k)))
                     (return))
                   (dec-ty-swap (aref *dec-ty-forms* i) (aref *dec-ty-forms* k))
                   (setq i k))))))
      (loop for i of-type (unsigned-byte 32) from (ash n -1) downto 1 do (down (1- i) n))
      (loop
        (when (<= n 1) (return))
        (setq n (1- n))
        (dec-ty-swap (aref *dec-ty-forms* 0) (aref *dec-ty-forms* n))
        (down 0 n))))
  nil)

(defun dec-ty-inside-p (c)
  "are all who give the parameter of the cell C something in the unit of its function?"
  (declare (type (unsigned-byte 32) c))
  (let ((e (aref *dec-ty-head* c)))
    (declare (type (unsigned-byte 32) e))
    (loop (when (= e 0) (return t))
          (when (/= (df-unit (te-func e)) (df-unit (te-target e))) (return nil))
          (setq e (te-next e)))))

(defun dec-ty-measure ()
  "TN-EXT of every object"
  (dotimes (turn 4)
    (loop for o of-type (unsigned-byte 32) from 1 to (tn-count)
          do (when (and (= (tn-up o) o) (= (tn-bits o) 0))
               (let ((c (tn-first o)) (end (tn-ext o)))
                 (declare (type (unsigned-byte 32) c end))
                 (loop
                   (when (= c 0) (return))
                   (setq end (max end (min #x1000000
                                           (+ (tc-offset c)
                                              (cond ((/= (tc-size c) 0) (tc-size c))
                                                    ((/= (tc-stride c) 0) (tc-stride c))
                                                    (t (dec-ty-extent-of (dec-ty-find (tc-node c)))))))))
                   (setq c (tc-next c)))
                 (setf (tn-ext o) (wrap 32 end))))))
  nil)

(defun dec-ty-element (o)
  "an object with an array at its start and nothing past the first element is that element, and there are more after it"
  (declare (type (unsigned-byte 32) o))
  (let ((a (tn-first o)) (c (tn-first o)))
    (declare (type (unsigned-byte 32) a c))
    (loop (when (or (= a 0) (and (/= (tc-stride a) 0) (= (tc-offset a) 0))) (return)) (setq a (tc-next a)))
    (when (or (= a 0) (/= (tn-limit o) 0)) (return-from dec-ty-element nil))
    (loop
      (when (= c 0) (return))
      (when (and (/= c a) (> (+ (tc-offset c) (cond ((/= (tc-size c) 0) (tc-size c))
                                                    ((/= (tc-stride c) 0) (1+ (tc-stride c)))
                                                    (t (dec-ty-extent-of (dec-ty-find (tc-node c))))))
                             (tc-stride a)))
        (return-from dec-ty-element nil))
      (setq c (tc-next c)))
    (let ((n (dec-ty-find (tc-node a))) (before 0))
      (declare (type (unsigned-byte 32) n before))
      (setq c (tn-first o))
      (loop (when (= c a) (return)) (setq before c c (tc-next c)))
      (if (= before 0) (setf (tn-first o) (tc-next a)) (setf (tc-next before) (tc-next a)))
      (if (and (/= n o) (= (dec-ty-relation o n) 1))
          (progn (setf (tn-step o) (dec-ty-gcd (tn-step o) (tc-stride a)))
                 (dec-ty-take o n)
                 (dec-ty-settle))
          (setf (tc-next a) (tn-first o) (tn-first o) a))))
  nil)

(defun dec-ty-tidy ()
  "the cells of every object that are in another that it has in it go there"
  (loop for o of-type (unsigned-byte 32) from 1 to (tn-count)
        do (when (and (= (tn-up o) o) (= (tn-bits o) 0) (not (logtest (tn-flags o) +dec-tn-func+)))
             (dec-ty-element o)
             (let ((c (tn-first o)) (any nil) (rest 0))
               (declare (type (unsigned-byte 32) c rest))
               (loop (when (= c 0) (return))
                     (when (and (= (tc-size c) 0) (= (tc-stride c) 0)) (setq any t))
                     (setq c (tc-next c)))
               (when any
                 (setq c (tn-first o))
                 (setf (tn-first o) 0)
                 ;; the objects first
                 (loop
                   (when (= c 0) (return))
                   (let ((next (tc-next c)))
                     (declare (type (unsigned-byte 32) next))
                     (if (and (= (tc-size c) 0) (= (tc-stride c) 0))
                         (setf (tc-next c) (tn-first o) (tn-first o) c)
                         (setf (tc-next c) rest rest c))
                     (setq c next)))
                 (loop
                   (when (= rest 0) (return))
                   (let ((next (tc-next rest)))
                     (declare (type (unsigned-byte 32) next))
                     (dec-ty-put o rest)
                     (setq rest next)))
                 (dec-ty-settle)))))
  nil)

(defun dec-ty-join-program ()
  "the objects of all functions joined by their ties"
  (setq *dec-ty-whole* 1 *dec-ty-pending* 0 *dec-ty-stamps* 0)
  (dec-ty-measure)
  ;; a datum is one thing, whoever uses it
  (loop for e of-type (unsigned-byte 32) from 1 to (te-count)
        do (when (= (te-kind e) +dec-te-datum+)
             (let ((slot (dec-ty-datum-slot (te-key e))))
               (declare (type (unsigned-byte 32) slot))
               (when (< slot 131072)
                 (if (= (aref *dec-ty-at* slot) 0)
                     (setf (aref *dec-ty-key* slot) (te-key e) (aref *dec-ty-at* slot) (te-node e))
                     (progn (dec-ty-push (aref *dec-ty-at* slot) (te-node e)) (dec-ty-settle)))))))
  (dec-ty-formals)
  (loop for n of-type (unsigned-byte 32) from 1 to (tn-count) do (setf (aref *dec-ty-to* n) 0))
  (dotimes (round 3)
    (dotimes (i *dec-ty-nforms*)
      (when (or (> round 0) (dec-ty-inside-p (aref *dec-ty-forms* i))) (dec-ty-form (aref *dec-ty-forms* i))))
    ;; a function whose address goes somewhere is called with what its parameters are
    (loop for e of-type (unsigned-byte 32) from 1 to (te-count)
          do (when (= (te-kind e) +dec-te-func+)
               (let ((c (tn-first (dec-ty-find (te-node e)))) (o (dec-ty-find (dec-ty-signature (te-target e)))))
                 (declare (type (unsigned-byte 32) c o))
                 (loop
                   (when (= c 0) (return))
                   (let ((d (dec-ty-cell-of o (tc-offset c) 0 (tc-size c))))
                     (declare (type (unsigned-byte 32) d))
                     (when (/= d 0) (dec-ty-link (tc-node c) (tc-node d))))
                   (setq c (tc-next c))))))
    (dec-ty-measure)
    (dec-ty-tidy))
  (dec-ty-measure)
  (setq *dec-ty-whole* 0)
  nil)

;;; ---- types from nodes ------------------------------------------------------------------------------------------

(defun dec-ty-make (kind size elem len)
  "the type of these, one for each"
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) size elem len))
  (let ((slot (logand 16383 (ash (wrap 32 (* (wrap 32 (+ kind (* 131 size) (* 31337 elem)
                                                         (* 1000003 len))) 2654435761)) -18))))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i 16384 0)
      (let ((x (aref *dec-ty-seen* slot)))
        (declare (type (unsigned-byte 32) x))
        ;; an entry of a program before this one is no entry
        (when (or (= x 0) (> x (dt-count)))
          (let ((n (dt-alloc)))
            (declare (type (unsigned-byte 32) n))
            (when (/= n 0)
              (setf (dt-kind n) kind (dt-size n) size (dt-elem n) elem (dt-len n) len
                    (dt-fields n) 0 (dt-base n) 0 (dt-name n) 0
                    (dt-flags n) 0 (aref *dec-ty-seen* slot) n (aref *dec-ty-owner* n) 0))
            (return n)))
        (when (and (= (dt-kind x) kind) (= (dt-size x) size) (= (dt-elem x) elem) (= (dt-len x) len)
                   (= (dt-fields x) 0))
          (return x))
        (setq slot (logand (1+ slot) 16383))))))

(defun dec-ty-pointer-bytes () (ash *dec-address-bits* -3))

(defun dec-ty-integer (n)
  "the integer type of the value's node N"
  (declare (type (unsigned-byte 32) n))
  (let ((flags (tn-flags n)) (size (max 1 (ash (tn-bits n) -3))))
    (declare (type (unsigned-byte 8) flags) (type (unsigned-byte 32) size))
    (dec-ty-make (cond ((and (logtest flags +dec-tn-bool+) (not (logtest flags (logior +dec-tn-word+ +dec-tn-int+))))
                        +dec-ty-bool+)
                       ((> (tn-signed n) (tn-unsigned n)) +dec-ty-int+)
                       ((> (tn-unsigned n) 0) +dec-ty-uint+)
                       ((> (tn-signed n) 0) +dec-ty-int+)
                       (t +dec-ty-word+))
                 size 0 0)))

(defun dec-ty-want-fill (o)
  "the members of the structure of O are wanted"
  (declare (type (unsigned-byte 32) o))
  (when (and (not (logtest (tn-flags o) +dec-tn-full+)) (< *dec-ty-nfill* 4096))
    (setf (tn-flags o) (logior (tn-flags o) +dec-tn-full+) (aref *dec-ty-fill* *dec-ty-nfill*) o)
    (setq *dec-ty-nfill* (1+ *dec-ty-nfill*)))
  nil)

;; The two below call each other, at most 8 deep: then what is pointed to is a void. A structure's members are not made
;; here but later (DEC-TY-FILL), so a structure that points to itself ends at its first meeting.
(defun dec-ty-type (node depth)
  "the type of the value's node NODE"
  (declare (type (unsigned-byte 32) node) (type (unsigned-byte 8) depth))
  (if (= node 0)
      0
      (let* ((n (dec-ty-find node)) (flags (tn-flags n)) (bits (tn-bits n)))
        (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) flags bits))
        (cond
          ((= bits 0) (dec-ty-make +dec-ty-void+ 0 0 0))
          ((logtest flags +dec-tn-ptr+)
           (dec-ty-make +dec-ty-ptr+ (ash bits -3)
                        (if (or (= (tn-obj n) 0) (>= depth 8)) (dec-ty-make +dec-ty-void+ 0 0 0)
                            (dec-ty-object-type (tn-obj n) (1+ depth)))
                        0))
          ((and (logtest flags +dec-tn-float+) (>= bits 16)) (dec-ty-make +dec-ty-float+ (ash bits -3) 0 0))
          (t (dec-ty-integer n))))))

(defun dec-ty-object-type (obj depth)
  "the type of the object OBJ: of its only cell, or a structure"
  (declare (type (unsigned-byte 32) obj) (type (unsigned-byte 8) depth))
  (let* ((o (dec-ty-find obj)) (c (tn-first o)) (r 0))
    (declare (type (unsigned-byte 32) o c r))
    (cond
      ((/= (dec-ty-struct-of o) 0) (dec-ty-want-fill o) (tn-type o))
      ;; the header is written before the second walk: a structure that it meets first has no name there
      ((and (= *dec-ty-final* 1) (> o *dec-ty-mark*) (not (logtest (tn-flags o) +dec-tn-func+))
            (or (= c 0) (/= (tc-next c) 0) (/= (tc-offset c) 0) (= (tc-size c) 0)))
       (dec-ty-make +dec-ty-void+ 0 0 0))
      ((and (= c 0) (not (logtest (tn-flags o) +dec-tn-func+))) (dec-ty-make +dec-ty-void+ 0 0 0))
      ((and (not (logtest (tn-flags o) (logior +dec-tn-func+ +dec-tn-busy+))) (= (tc-next c) 0)
            (= (tc-offset c) 0) (< depth 8)
            (or (= (tc-size c) 0) (= (tn-step o) 0) (= (tn-step o) (tc-size c))))
       (setf (tn-flags o) (logior (tn-flags o) +dec-tn-busy+))
       (setq r (if (= (tc-size c) 0) (dec-ty-object-type (tc-node c) (1+ depth)) (dec-ty-type (tc-node c) (1+ depth))))
       (setf (tn-flags o) (logandc2 (tn-flags o) +dec-tn-busy+))
       ;; met again below, it had to become a structure
       (if (/= (dec-ty-struct-of o) 0) (tn-type o) r))
      (t
       (setq r (dt-alloc))
       (when (/= r 0)
         (setf (dt-kind r) (if (logtest (tn-flags o) +dec-tn-func+) +dec-ty-func+ +dec-ty-struct+)
               (dt-size r) 0 (dt-elem r) 0
               (dt-len r) 0 (dt-fields r) 0 (dt-base r) 0 (dt-name r) 0 (dt-flags r) 0
               (tn-type o) r (aref *dec-ty-owner* r) o (tn-flags o) (logandc2 (tn-flags o) +dec-tn-full+))
         (dec-ty-want-fill o))
       r))))

(defun dec-ty-member (at type last)
  "one more member, after LAST (0: the first) -> it"
  (declare (type (unsigned-byte 32) at type last))
  (let ((m (dm-alloc)))
    (declare (type (unsigned-byte 32) m))
    (when (/= m 0)
      (setf (dm-offset m) at (dm-type m) type (dm-name m) 0 (dm-next m) 0 (dm-score m) 0)
      (when (/= last 0) (setf (dm-next last) m)))
    m))

(defun dec-ty-sort-cells (o)
  "the cells of O into *DEC-TY-ROW*: by offset, the read ones, then objects, then what most functions have, then the
   longest first -> how many"
  (declare (type (unsigned-byte 32) o))
  (let ((n 0) (c (tn-first o)))
    (declare (type (unsigned-byte 32) n c))
    (flet ((key (x)
             (declare (type (unsigned-byte 32) x))
             (+ (* (tc-offset x) 131072) (if (= (tc-read x) 1) 0 65536)
                (if (and (= (tc-size x) 0) (/= (tn-first (dec-ty-find (tc-node x))) 0))
                    0
                    (* 32 (- 1024 (min 1023 (tc-times x)))))
                (- 31 (min 31 (tc-size x))))))
      (loop
        (when (or (= c 0) (>= n 4096)) (return n))
        (let ((i n))
          (declare (type (unsigned-byte 32) i))
          (loop (when (or (= i 0) (<= (key (aref *dec-ty-row* (1- i))) (key c))) (return))
                (setf (aref *dec-ty-row* i) (aref *dec-ty-row* (1- i)))
                (setq i (1- i)))
          (setf (aref *dec-ty-row* i) c))
        (setq n (1+ n) c (tc-next c))))))

(defun dec-ty-part-type (node known)
  "the type of a parameter or result; in the type of a pointer to a function, which is not KNOWN, one more function is
   any pointer: such types may hold each other without an end"
  (declare (type (unsigned-byte 32) node))
  (let ((n (dec-ty-find node)))
    (declare (type (unsigned-byte 32) n))
    (if (and (not known) (/= (tn-obj n) 0) (logtest (tn-flags (dec-ty-find (tn-obj n))) +dec-tn-func+))
        (dec-ty-make +dec-ty-ptr+ (ash (tn-bits n) -3) (dec-ty-make +dec-ty-void+ 0 0 0) 0)
        (dec-ty-type n 1))))

(defun dec-ty-fill-func (o)
  "the function type of O: parameters up to the last that its body reads, or that a call gives when there is no body"
  (declare (type (unsigned-byte 32) o))
  (let ((n (dec-ty-sort-cells o)) (type (tn-type o)) (known nil) (place 0) (last 0) (end 0))
    (declare (type (unsigned-byte 32) n type place last end))
    (setf (dt-fields type) 0 (dt-elem type) (dec-ty-make +dec-ty-void+ 0 0 0) (dt-size type) 0)
    (dotimes (i n) (when (= (tc-read (aref *dec-ty-row* i)) 1) (setq known t)))
    (dotimes (i n)
      (let ((c (aref *dec-ty-row* i)))
        (declare (type (unsigned-byte 32) c))
        (when (and (< (tc-offset c) 256) (or (not known) (= (tc-read c) 1))) (setq end (max end (1+ (tc-offset c)))))))
    (dotimes (i n)
      (let* ((c (aref *dec-ty-row* i)) (at (tc-offset c)))
        (declare (type (unsigned-byte 32) c at))
        (cond
          ((= at +dec-ty-result+)
           (when (and (or (not known) (= (tc-read c) 1)) (= (dt-kind (dt-elem type)) +dec-ty-void+))
             (setf (dt-elem type) (dec-ty-part-type (tc-node c) known))))
          ((and (>= at place) (< at end))
           (loop (when (>= place at) (return))     ; one that nothing reads or gives
                 (setq last (dec-ty-member place (dec-ty-make +dec-ty-word+ (dec-ty-pointer-bytes) 0 0) last))
                 (when (= (dt-fields type) 0) (setf (dt-fields type) last))
                 (setq place (1+ place)))
           (setq last (dec-ty-member at (dec-ty-part-type (tc-node c) known) last) place (1+ at))
           (when (= (dt-fields type) 0) (setf (dt-fields type) last))))))
    nil))

(defun dec-ty-align (size)
  (declare (type (unsigned-byte 32) size))
  (cond ((logtest size 1) 1) ((logtest size 2) 2) ((logtest size 4) 4) (t 8)))

(defun dec-ty-align-in (o depth)
  (declare (type (unsigned-byte 32) o) (type (unsigned-byte 8) depth))
  (let ((c (tn-first o)) (a 1))
    (declare (type (unsigned-byte 32) c a))
    (loop
      (when (= c 0) (return a))
      (setq a (max a (cond ((/= (tc-size c) 0) (dec-ty-align (tc-size c)))
                           ((< depth 5) (dec-ty-align-in (dec-ty-find (tc-node c)) (1+ depth)))
                           (t 4)))
            c (tc-next c)))))

(defun dec-ty-align-of (o)
  "the alignment of a structure of the object O"
  (declare (type (unsigned-byte 32) o))
  (dec-ty-align-in o 0))

(defun dec-ty-size-of (ty)
  "the bytes of the type TY, which may be a structure whose members are not made yet"
  (declare (type (unsigned-byte 32) ty))
  (if (and (= (dt-kind ty) +dec-ty-struct+) (/= (aref *dec-ty-owner* ty) 0))
      (let* ((o (dec-ty-find (aref *dec-ty-owner* ty))) (a (dec-ty-align-of o)) (ext (dec-ty-extent o)))
        (declare (type (unsigned-byte 32) o a ext))
        (if (and (/= (tn-step o) 0) (>= (tn-step o) ext) (= 0 (mod (tn-step o) a)))
            (tn-step o)
            (wrap 32 (* a (ceiling ext a)))))
      (dt-size ty)))

(defun dec-ty-fill-struct (o)
  "the members of the structure of O, in order and none over another"
  (declare (type (unsigned-byte 32) o))
  (let ((n (dec-ty-sort-cells o)) (type (tn-type o)) (last 0) (end 0) (align 1))
    (declare (type (unsigned-byte 32) n type last align) (type (unsigned-byte 64) end))
    (setf (dt-fields type) 0)
    (dotimes (i n)
      (let* ((c (aref *dec-ty-row* i)) (at (tc-offset c)) (ty 0) (size (tc-size c)) (next 0)
             (in (dec-ty-find (tc-node c))))
        (declare (type (unsigned-byte 32) c at ty size next in))
        ;; an object that has this one in it can only be a mistake, and C has no member where its alignment is not
        (when (and (>= at end) (or (/= size 0) (not (dec-ty-holds-p in o 0)))
                   (= 0 (mod at (if (/= size 0) (dec-ty-align size) (dec-ty-align-of in)))))
          (loop for k of-type (unsigned-byte 32) from (1+ i) below n
                do (when (>= (tc-offset (aref *dec-ty-row* k)) (+ at (max 1 (tc-stride c))))
                     (setq next (tc-offset (aref *dec-ty-row* k)))
                     (return)))
          (when (= next 0) (setq next (tn-step o)))
          (setq ty (if (/= size 0) (dec-ty-type in 1) (dec-ty-object-type in 1)))
          (cond
            ((/= (tc-stride c) 0)
             ;; as many elements as there is room before what comes next; 0: nothing tells (valid only as trailing FAM)
             (let ((len (if (> next at) (floor (- next at) (tc-stride c)) 0)) (one (dec-ty-size-of ty)))
               (declare (type (unsigned-byte 32) len one))
               (when (/= one (tc-stride c))     ; the element's size must match tc-stride
                 (setq ty (dec-ty-make +dec-ty-array+ (tc-stride c) (dec-ty-make +dec-ty-uint+ 1 0 0)
                                       (tc-stride c))))
               (when (and (= len 0)
                          (or (= at 0) (< (1+ i) n)
                              (and (/= (tn-step o) 0) (> (tn-step o) (+ at (tc-stride c))))))
                 (setq len 1))
               (setq size (wrap 32 (* (max len 1) (tc-stride c))) align (max align (dec-ty-align (tc-stride c)))
                     ty (dec-ty-make +dec-ty-array+ (wrap 32 (* len (tc-stride c))) ty len))))
            ((= size 0)
             (setq size (dec-ty-size-of ty) align (max align (dec-ty-align-of in)))
             ;; only its address is known: the bytes up to the next one
             (when (= size 0)
               (setq size (if (> next at) (min 65536 (- next at)) 1)
                     ty (dec-ty-make +dec-ty-array+ size (dec-ty-make +dec-ty-uint+ 1 0 0) size))))
            (t (setq align (max align (dec-ty-align size)))))
          (setq last (dec-ty-member at ty last) end (+ at size))
          (when (= (dt-fields type) 0) (setf (dt-fields type) last)))))
    (setf (dt-size type)
          (if (and (/= (tn-step o) 0) (>= (tn-step o) end) (= 0 (mod (tn-step o) align)))
              (tn-step o)
              (wrap 32 (* align (ceiling end align))))))
  nil)

(defun dec-ty-fill ()
  "the members of every structure and function type that is wanted, and of those that they want"
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop
      (when (>= i *dec-ty-nfill*) (return))
      (let ((o (dec-ty-find (aref *dec-ty-fill* i))))
        (declare (type (unsigned-byte 32) o))
        (when (/= (dec-ty-struct-of o) 0)
          (if (logtest (tn-flags o) +dec-tn-func+) (dec-ty-fill-func o) (dec-ty-fill-struct o))))
      (setq i (1+ i)))
    (when (= *dec-ty-final* 0)                    ; more may be learnt of them
      (dotimes (k *dec-ty-nfill*)
        (let ((o (dec-ty-find (aref *dec-ty-fill* k))))
          (declare (type (unsigned-byte 32) o))
          (setf (tn-flags o) (logandc2 (tn-flags o) +dec-tn-full+)))))
    (setq *dec-ty-nfill* 0))
  nil)

(defun dec-type-at (addr)
  "the type of the datum at ADDR, 0: nothing tells; an array whose length nothing tells has the length 0"
  (declare (type (unsigned-byte 64) addr))
  (let* ((slot (dec-ty-datum-slot addr)) (o (if (< slot 131072) (dec-ty-find (aref *dec-ty-at* slot)) 0)))
    (declare (type (unsigned-byte 32) slot o))
    (if (= o 0)
        0
        (let ((ty (dec-ty-object-type o 0)))
          (declare (type (unsigned-byte 32) ty))
          (dec-ty-fill)
          (if (= (tn-step o) 0) ty (dec-ty-make +dec-ty-array+ 0 ty 0))))))

;;; ---- which values a variable holds -----------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (65536)) *dec-ty-mode* *dec-ty-hide* *dec-ty-deep*)
         (type (simple-array (unsigned-byte 32) (65536)) *dec-ty-reads* *dec-ty-user* *dec-ty-ublock* *dec-ty-pblock*
               *dec-ty-e1*
                                                         *dec-ty-e2* *dec-ty-p1* *dec-ty-p2* *dec-ty-id* *dec-ty-walk*)
         (type (simple-array (unsigned-byte 32) (8192)) *dec-ty-vals* *dec-ty-web* *dec-ty-webvar* *dec-ty-b1*
               *dec-ty-b2*
                                                        *dec-ty-order* *dec-ty-stamp*)
         (type (simple-array (unsigned-byte 64) (1048576)) *dec-ty-in* *dec-ty-clash* *dec-ty-group*)
         (type (simple-array (unsigned-byte 64) (128)) *dec-ty-live* *dec-ty-now*)
         (type (simple-array (unsigned-byte 8) (8192)) *dec-ty-lost*)
         (type (unsigned-byte 32) *dec-ty-nvals* *dec-ty-words*))
(defconstant +dec-ty-held+ 1)      ; *DEC-TY-MODE*: a variable holds it
(defconstant +dec-ty-once+ 2)      ; written at its one reader
(defconstant +dec-ty-often+ 3)     ; written at each of its readers
(defconstant +dec-ty-alone+ 4)     ; a statement: an effect, and no value that is read; 0: not decided yet
(defparameter *dec-ty-mode* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *dec-ty-hide* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "1: something but a load's or a store's address reads it; 2: an operand that may not be evaluated does; 4: a phi
   does")
(defparameter *dec-ty-deep* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "how deep in its expression")
(defparameter *dec-ty-reads* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "how many read it")
(defparameter *dec-ty-user* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the last, 0: a block's end")
(defparameter *dec-ty-ublock* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "the block where")
(defparameter *dec-ty-pblock* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the block where it is written")
(defparameter *dec-ty-e1* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the stores, calls and opaque instructions before it in its block")
(defparameter *dec-ty-e2* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "and the loads")
(defparameter *dec-ty-p1* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "E1 where it is written")
(defparameter *dec-ty-p2* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-id* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "its number among those held")
(defparameter *dec-ty-walk* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "a stack of values")
(defparameter *dec-ty-vals* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0) "the values held")
(defparameter *dec-ty-web* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
  "the web, by one of its values")
(defparameter *dec-ty-webvar* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0) "a web's variable")
(defparameter *dec-ty-b1* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0) "E1 at a block's end")
(defparameter *dec-ty-b2* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-order* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0)
  "the blocks, the last first")
(defparameter *dec-ty-stamp* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-in* (make-array 1048576 :element-type '(unsigned-byte 64) :initial-element 0)
  "live into a block: rows of bits")
(defparameter *dec-ty-clash* (make-array 1048576 :element-type '(unsigned-byte 64) :initial-element 0)
  "the values that must not share a variable with one; of a web, with any of it")
(defparameter *dec-ty-group* (make-array 1048576 :element-type '(unsigned-byte 64) :initial-element 0)
  "the values of a web")
(defparameter *dec-ty-live* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *dec-ty-now* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0)
  "the phis that one end copies to")
(defparameter *dec-ty-lost* (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0)
  "phis read after a copy to them")
(defparameter *dec-ty-nvals* 0)
(defparameter *dec-ty-words* 1 "the words of a row")

(defun dec-ty-count-readers ()
  "who reads each value, and the effects before it"
  (loop for v of-type (unsigned-byte 32) from 0 to (dv-count)
        do (setf (aref *dec-ty-reads* v) 0 (aref *dec-ty-user* v) 0 (aref *dec-ty-ublock* v) 0 (aref *dec-ty-mode* v) 0
                 (aref *dec-ty-hide* v) 0 (aref *dec-ty-deep* v) 0 (aref *dec-ty-id* v) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)) (e1 0) (e2 0))
             (declare (type (unsigned-byte 32) v e1 e2))
             (flet ((reads (x u where address)
                      (declare (type (unsigned-byte 32) x u where))
                      (when (/= x 0)
                        (setf (aref *dec-ty-reads* x) (1+ (aref *dec-ty-reads* x)) (aref *dec-ty-user* x) u
                              (aref *dec-ty-ublock* x) where)
                        (unless address (setf (aref *dec-ty-hide* x) 1)))))
               (loop
                 (when (= v 0) (return))
                 (setf (aref *dec-ty-e1* v) e1 (aref *dec-ty-e2* v) e2)
                 (when (dec-ty-is v store call opaque) (setq e1 (1+ e1) e2 (1+ e2)))
                 (when (dec-ty-is v load) (setq e2 (1+ e2)))
                 (when (dec-ty-is v call) (reads (dv-a v) v b nil))
                 (cond ((dec-ty-is v phi)
                        (dotimes (i (dv-c v))
                          (let ((x (dec-arg v i)))
                            (declare (type (unsigned-byte 32) x))
                            (reads x 0 (de-from (+ (db-preds b) i)) nil)
                            (setf (aref *dec-ty-hide* x) 5))))
                       ((dec-ty-is v result clobber)) ; they are of the call, not of its value
                       (t (dotimes (k (dec-nargs v)) (reads (dec-arg v k) v b (and (= k 0) (dec-ty-is v load store))))))
                 (setq v (dv-next v)))
               (reads (db-cond b) 0 b nil))
             (setf (aref *dec-ty-b1* b) e1 (aref *dec-ty-b2* b) e2)))
  nil)

(defun dec-ty-here (v)
  "V is written in its own place, as a statement or to its variable"
  (declare (type (unsigned-byte 32) v))
  (setf (aref *dec-ty-pblock* v) (dv-block v) (aref *dec-ty-p1* v) (aref *dec-ty-e1* v)
        (aref *dec-ty-p2* v) (aref *dec-ty-e2* v)
        (aref *dec-ty-deep* v) 0 (aref *dec-ty-hide* v) (logand (aref *dec-ty-hide* v) 5))
  nil)

(defun dec-ty-at-reader (v)
  "the place of V's one reader is V's, if it may be written there. -> may it?"
  (declare (type (unsigned-byte 32) v))
  (let* ((u (aref *dec-ty-user* v)) (b (aref *dec-ty-ublock* v)) (mode (aref *dec-ty-mode* u))
         (p1 0) (p2 0) (where b) (deep 1) (maybe 0))
    (declare (type (unsigned-byte 32) u b p1 p2 where) (type (unsigned-byte 8) mode deep maybe))
    (cond ((= u 0) (setq p1 (aref *dec-ty-b1* b) p2 (aref *dec-ty-b2* b)))
          (t (setq where (aref *dec-ty-pblock* u) p1 (aref *dec-ty-p1* u) p2 (aref *dec-ty-p2* u)
                   deep (min 255 (1+ (aref *dec-ty-deep* u)))
                   ;; an arm that is not taken, and a load that nothing reads, which need not be written
                   maybe (if (or (logtest (aref *dec-ty-hide* u) 2) (dec-ty-is u select land lor)
                                 (and (dec-ty-is u load) (= mode +dec-ty-alone+)))
                             2 0))
             ;; what a call reads is read before it, and what a load that moves over no store reads is as good there:
             ;; each has been found fit for the place where it is written
             (when (or (dec-ty-is u call opaque) (and (dec-ty-is u load) (dec-ty-is v load)))
               (setq p1 (aref *dec-ty-e1* u) p2 (aref *dec-ty-e2* u)
                     where (if (= (dv-block u) where) where 0)))))
    (cond
      ((and (/= u 0) (or (= mode 0) (= mode +dec-ty-often+))) nil)
      ((> deep 20) nil)
      ((and (dec-ty-is v load) (or (/= where (dv-block v)) (/= p1 (aref *dec-ty-e1* v)))) nil)
      ((and (dec-ty-is v call opaque)
            (or (/= where (dv-block v)) (/= p2 (1+ (aref *dec-ty-e2* v))) (= maybe 2)))
       nil)
      ;; into another loop: it would be computed again and again
      ((and (/= where (dv-block v)) (or (= where 0) (/= (db-head where) (db-head (dv-block v))))) nil)
      (t
       (setf (aref *dec-ty-pblock* v) where (aref *dec-ty-deep* v) deep
             (aref *dec-ty-hide* v) (logior (logand (aref *dec-ty-hide* v) 5) maybe))
       ;; what V reads has to hold up to where V is written in the end
       (setf (aref *dec-ty-p1* v) (if (= u 0) p1 (aref *dec-ty-p1* u))
             (aref *dec-ty-p2* v) (if (= u 0) p2 (aref *dec-ty-p2* u)))
       t))))

(defun dec-ty-decide (v call-read)
  "how V is written: *DEC-TY-MODE*. Its readers are decided. CALL-READ: a RESULT or a CLOBBER reads the call V"
  (declare (type (unsigned-byte 32) v))
  (let ((n (aref *dec-ty-reads* v)) (mode 0) (u (aref *dec-ty-user* v)))
    (declare (type (unsigned-byte 32) n u) (type (unsigned-byte 8) mode))
    (setq mode
          (cond
            ((dec-ty-is v const undef stack addr) +dec-ty-often+)
            ((dec-ty-is v arg) +dec-ty-held+)
            ((= n 0) +dec-ty-alone+)
            ((dec-ty-is v phi entry result clobber copy) +dec-ty-held+)
            ((and call-read (dec-ty-is v call)) +dec-ty-held+)
            ((= n 1)
             (cond ;; what a phi takes is best computed in its place into the phi's variable, unless that was tried
                   ((and (= u 0) (logtest (aref *dec-ty-hide* v) 4) (not (logtest (aref *dec-ty-esc* v) 2)))
                    +dec-ty-held+)
                   ((dec-ty-at-reader v) +dec-ty-once+)
                   ;; a part of an address that is written more than once
                   ((and (/= u 0) (= (aref *dec-ty-mode* u) +dec-ty-often+)
                         (or (dec-ty-is v trunc zext sext) (and (dec-ty-is v shl mul add) (dec-const-p (dv-b v)))))
                    +dec-ty-often+)
                   (t +dec-ty-held+)))
            ((dec-ty-is v trunc zext sext) +dec-ty-often+)
            ((and (dec-ty-is v add sub) (not (logtest (aref *dec-ty-hide* v) 1))) +dec-ty-often+)
            (t +dec-ty-held+)))
    (setf (aref *dec-ty-mode* v) mode)
    (when (/= mode +dec-ty-once+) (dec-ty-here v)))
  nil)

(defun dec-ty-choose ()
  "how each value is written, the readers first, and a number for each that a variable holds -> is there room for them?"
  (dec-ty-count-readers)
  (setq *dec-ty-nvals* 0)
  ;; the blocks from the last in reverse postorder: a value's readers are in blocks that it dominates
  (let ((n (db-count)))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i (1+ n)) (setf (aref *dec-ty-order* i) 0))
    (loop for b of-type (unsigned-byte 32) from 1 to n
          do (when (<= 1 (db-order b) n) (setf (aref *dec-ty-order* (db-order b)) b)))
    (loop for i of-type (unsigned-byte 32) from n downto 1
          do (let ((b (aref *dec-ty-order* i)) (call-read nil))
               (declare (type (unsigned-byte 32) b))
               (when (/= b 0)
                 (let ((v (db-last b)))
                   (declare (type (unsigned-byte 32) v))
                   (loop (when (= v 0) (return))
                         (when (dec-ty-is v result) (setq call-read t))
                         (dec-ty-decide v call-read)
                         (when (dec-ty-is v call) (setq call-read nil))
                         (setq v (dv-prev v)))))))
    ;; blocks that FLOW did not reach, or all of them without it
    (loop for b of-type (unsigned-byte 32) from n downto 1
          do (when (or (= (db-order b) 0) (/= (aref *dec-ty-order* (min n (db-order b))) b))
               (let ((v (db-last b)) (call-read nil))
                 (declare (type (unsigned-byte 32) v))
                 (loop (when (= v 0) (return))
                       (when (dec-ty-is v result) (setq call-read t))
                       (dec-ty-decide v call-read)
                       (when (dec-ty-is v call) (setq call-read nil))
                       (setq v (dv-prev v)))))))
  (let ((room t))
    (dec-ty-values (v)
      (when (= (aref *dec-ty-mode* v) +dec-ty-held+)
        (if (< *dec-ty-nvals* 8191)
            (progn (setq *dec-ty-nvals* (1+ *dec-ty-nvals*))
                   (setf (aref *dec-ty-id* v) *dec-ty-nvals* (aref *dec-ty-vals* *dec-ty-nvals*) v))
            (setq room nil))))
    (setq *dec-ty-words* (1+ (ash *dec-ty-nvals* -6)))
    room))

;;; ---- what is live, and what clashes ----------------------------------------------------------------------------

(defmacro dec-ty-set (array row id)
  `(let ((w (+ (* ,row *dec-ty-words*) (ash ,id -6))))
     (declare (type (unsigned-byte 32) w))
     (setf (aref ,array w) (logior (aref ,array w) (ash 1 (logand ,id 63))))))
(defmacro dec-ty-has (array row id)
  `(logbitp (logand ,id 63) (aref ,array (+ (* ,row *dec-ty-words*) (ash ,id -6)))))

(defun dec-ty-read-held (x)
  "the values held that the text of X reads, X itself when it is one, are live"
  (declare (type (unsigned-byte 32) x))
  (let ((top 1) (steps 0))
    (declare (type (unsigned-byte 32) top steps))
    (setf (aref *dec-ty-walk* 0) x)
    (loop
      (when (or (= top 0) (> steps 65535)) (return))
      (setq top (1- top) steps (1+ steps))
      (let* ((v (aref *dec-ty-walk* top)) (id (aref *dec-ty-id* v)))
        (declare (type (unsigned-byte 32) v id))
        (cond ((/= id 0) (dec-ty-set *dec-ty-live* 0 id))
              ((= v 0))
              (t
               (when (and (dec-ty-is v call) (/= (dv-a v) 0) (< top 65000)) (setf (aref *dec-ty-walk* top) (dv-a v))
                 (setq top (1+ top)))
               (dotimes (k (dec-nargs v))
                 (when (< top 65535) (setf (aref *dec-ty-walk* top) (dec-arg v k)) (setq top (1+ top)))))))))
  nil)

(defun dec-ty-clash-live (id but)
  "ID clashes with all that is live, except itself and BUT (0: none), which holds the same value"
  (declare (type (unsigned-byte 32) id but))
  (dotimes (i *dec-ty-words*)
    (let ((x (aref *dec-ty-live* i)) (at (+ (* id *dec-ty-words*) i)))
      (declare (type (unsigned-byte 64) x) (type (unsigned-byte 32) at))
      (when (= (ash id -6) i) (setq x (logandc2 x (ash 1 (logand id 63)))))
      (when (and (/= but 0) (= (ash but -6) i)) (setq x (logandc2 x (ash 1 (logand but 63)))))
      (setf (aref *dec-ty-clash* at) (logior (aref *dec-ty-clash* at) x))))
  nil)

(defun dec-ty-edge-operand (b s p)
  "the operand of the phi P of S that comes by the first edge from B"
  (declare (type (unsigned-byte 32) b s p))
  (dotimes (i (db-npreds s) 0)
    (when (= (de-from (+ (db-preds s) i)) b) (return (dec-arg p i)))))

(defmacro dec-ty-copies ((b s p x) &body body)
  "BODY for each phi P that a variable holds of each different block S after B, in the order that they are written,
   with its operand X"
  `(dotimes (k (dec-nsuccs ,b))
     (let ((,s (dec-succ ,b k)))
       (declare (type (unsigned-byte 32) ,s))
       (when (/= (aref *dec-ty-stamp* ,s) ,b)
         (setf (aref *dec-ty-stamp* ,s) ,b)
         (let ((,p (db-first ,s)))
           (declare (type (unsigned-byte 32) ,p))
           (loop
             (when (or (= ,p 0) (not (dec-ty-is ,p phi))) (return))
             (when (/= (aref *dec-ty-id* ,p) 0)
               (let ((,x (dec-ty-edge-operand ,b ,s ,p)))
                 (declare (type (unsigned-byte 32) ,x))
                 (unless (dec-ty-is ,x undef) ,@body)))
             (setq ,p (dv-next ,p))))))))

(defun dec-ty-clear-stamps () (dotimes (i 8192) (setf (aref *dec-ty-stamp* i) 0)) nil)

(defun dec-ty-scan (b build)
  "B from its end to its start: *DEC-TY-LIVE* is what is live into it. BUILD: note what clashes"
  (declare (type (unsigned-byte 32) b))
  (dotimes (i *dec-ty-words*) (setf (aref *dec-ty-live* i) 0))
  (dotimes (k (dec-nsuccs b))
    (let ((row (* (dec-succ b k) *dec-ty-words*)))
      (declare (type (unsigned-byte 32) row))
      (dotimes (i *dec-ty-words*)
        (setf (aref *dec-ty-live* i) (logior (aref *dec-ty-live* i) (aref *dec-ty-in* (+ row i)))))))
  (dec-ty-read-held (db-cond b))
  ;; the copies to the phis, all at once
  (when build
    (dotimes (i *dec-ty-words*) (setf (aref *dec-ty-now* i) 0))
    (dec-ty-copies (b s p x)
      (let ((id (aref *dec-ty-id* p)))
        (declare (type (unsigned-byte 32) id))
        ;; a phi that goes round as it is needs no copy, but must outlive those of the others
        (unless (= x p)
          (when (dec-ty-has *dec-ty-live* 0 id) (setf (aref *dec-ty-lost* id) 1))
          (dec-ty-clash-live id (aref *dec-ty-id* x)))
        (dec-ty-set *dec-ty-now* 0 id)))
    (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
          do (when (dec-ty-has *dec-ty-now* 0 i)
               (dotimes (j *dec-ty-words*)
                 (setf (aref *dec-ty-clash* (+ (* i *dec-ty-words*) j))
                       (logior (aref *dec-ty-clash* (+ (* i *dec-ty-words*) j))
                               (if (= j (ash i -6)) (logandc2 (aref *dec-ty-now* j) (ash 1 (logand i 63)))
                                   (aref *dec-ty-now* j)))))))
    (dotimes (k (dec-nsuccs b)) (setf (aref *dec-ty-stamp* (dec-succ b k)) 0)))
  (dec-ty-copies (b s p x) (dec-ty-read-held x))
  (dotimes (k (dec-nsuccs b)) (setf (aref *dec-ty-stamp* (dec-succ b k)) 0))
  (let ((v (db-last b)))
    (declare (type (unsigned-byte 32) v))
    (loop
      (when (or (= v 0) (dec-ty-is v phi)) (return))
      (let ((id (aref *dec-ty-id* v)))
        (declare (type (unsigned-byte 32) id))
        (when (and (/= id 0) (not (dec-ty-is v arg entry)))
          (when build (dec-ty-clash-live id (if (dec-ty-is v copy) (aref *dec-ty-id* (dv-a v)) 0)))
          (setf (aref *dec-ty-live* (ash id -6)) (logandc2 (aref *dec-ty-live* (ash id -6)) (ash 1 (logand id 63)))))
        ;; what it reads, where it is written; a value that is written at its readers was read there
        (when (or (/= id 0) (= (aref *dec-ty-mode* v) +dec-ty-alone+))
          (unless (dec-ty-is v result clobber)
            (when (and (dec-ty-is v call) (/= (dv-a v) 0)) (dec-ty-read-held (dv-a v)))
            (dotimes (k (dec-nargs v)) (dec-ty-read-held (dec-arg v k))))))
      (setq v (dv-prev v)))
    ;; the phis, all at once
    (when build
      (let ((p v))
        (declare (type (unsigned-byte 32) p))
        (loop (when (= p 0) (return))
              (when (/= (aref *dec-ty-id* p) 0) (dec-ty-clash-live (aref *dec-ty-id* p) 0))
              (setq p (dv-prev p)))))
    (loop (when (= v 0) (return))
          (let ((id (aref *dec-ty-id* v)))
            (declare (type (unsigned-byte 32) id))
            (when (/= id 0)
              (setf (aref *dec-ty-live* (ash id -6)) (logandc2 (aref *dec-ty-live* (ash id -6))
                                                               (ash 1 (logand id 63))))))
          (setq v (dv-prev v))))
  nil)

(defun dec-ty-liveness ()
  "*DEC-TY-IN*, *DEC-TY-CLASH* and *DEC-TY-LOST* of the values held"
  (let ((rows (* (1+ (max (db-count) *dec-ty-nvals*)) *dec-ty-words*)) (changed t))
    (declare (type (unsigned-byte 32) rows))
    (dotimes (i rows) (setf (aref *dec-ty-in* i) 0 (aref *dec-ty-clash* i) 0 (aref *dec-ty-group* i) 0))
    (dotimes (i (1+ *dec-ty-nvals*)) (setf (aref *dec-ty-lost* i) 0))
    (dec-ty-clear-stamps)
    (loop
      (unless changed (return))
      (setq changed nil)
      (loop for b of-type (unsigned-byte 32) from (db-count) downto 1
            do (dec-ty-scan b nil)
               (dotimes (i *dec-ty-words*)
                 (let ((at (+ (* b *dec-ty-words*) i)))
                   (declare (type (unsigned-byte 32) at))
                   (when (/= (aref *dec-ty-in* at) (aref *dec-ty-live* i))
                     (setf (aref *dec-ty-in* at) (aref *dec-ty-live* i))
                     (setq changed t))))))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count) do (dec-ty-scan b t))
    ;; the parameters hold their values from before the first block, all at once
    (dotimes (i *dec-ty-words*) (setf (aref *dec-ty-live* i) (aref *dec-ty-in* (+ *dec-ty-words* i))))
    (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
          do (when (dec-ty-is (aref *dec-ty-vals* i) arg entry) (dec-ty-set *dec-ty-live* 0 i)))
    (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
          do (when (dec-ty-is (aref *dec-ty-vals* i) arg entry) (dec-ty-clash-live i 0))))
  nil)

(defun dec-ty-web-of (id)
  (declare (type (unsigned-byte 32) id))
  (let ((x id))
    (declare (type (unsigned-byte 32) x))
    (loop (when (= (aref *dec-ty-web* x) x) (return x)) (setq x (aref *dec-ty-web* x)))))

(defun dec-ty-apart-p (p q)
  "does nothing of the web P clash with the web Q?"
  (declare (type (unsigned-byte 32) p q))
  (dotimes (i *dec-ty-words*)
    (let ((at (+ (* p *dec-ty-words*) i)) (bt (+ (* q *dec-ty-words*) i)))
      (declare (type (unsigned-byte 32) at bt))
      (when (or (logtest (aref *dec-ty-clash* at) (aref *dec-ty-group* bt))
                (logtest (aref *dec-ty-clash* bt) (aref *dec-ty-group* at)))
        (return-from dec-ty-apart-p nil))))
  t)

(defun dec-ty-join (v w)
  "the webs of the values V and W are one, if both are held and nothing of one clashes with the other"
  (declare (type (unsigned-byte 32) v w))
  (let ((p (aref *dec-ty-id* v)) (q (aref *dec-ty-id* w))
        (fv (and (/= (dv-type v) 0) (= (dt-kind (dv-type v)) +dec-ty-float+)))
        (fw (and (/= (dv-type w) 0) (= (dt-kind (dv-type w)) +dec-ty-float+))))
    (declare (type (unsigned-byte 32) p q))
    (when (and (/= p 0) (/= q 0) (= (dv-width v) (dv-width w)) (eq fv fw))
      (setq p (dec-ty-web-of p) q (dec-ty-web-of q))
      (when (and (/= p q) (dec-ty-apart-p p q))
        (setf (aref *dec-ty-web* q) p)
        (dotimes (i *dec-ty-words*)
          (let ((at (+ (* p *dec-ty-words*) i)) (bt (+ (* q *dec-ty-words*) i)))
            (declare (type (unsigned-byte 32) at bt))
            (setf (aref *dec-ty-clash* at) (logior (aref *dec-ty-clash* at) (aref *dec-ty-clash* bt))
                  (aref *dec-ty-group* at) (logior (aref *dec-ty-group* at) (aref *dec-ty-group* bt))))))))
  nil)

(defun dec-ty-webs-failed ()
  "the values that only a phi reads and that could not have its variable are to be written in its copy -> was there
   one?"
  (let ((any nil))
    (dec-ty-values (p)
      (when (and (dec-ty-is p phi) (/= (aref *dec-ty-id* p) 0))
        (dotimes (i (dv-c p))
          (let* ((x (dec-arg p i)) (id (aref *dec-ty-id* x)))
            (declare (type (unsigned-byte 32) x id))
            (when (and (/= id 0) (= (aref *dec-ty-reads* x) 1) (not (logtest (aref *dec-ty-esc* x) 2))
                       (not (dec-ty-is x phi arg entry copy result clobber))
                       (/= (dec-ty-web-of id) (dec-ty-web-of (aref *dec-ty-id* p))))
              (setf (aref *dec-ty-esc* x) (logior (aref *dec-ty-esc* x) 2))
              (setq any t))))))
    any))

(defun dec-ty-webs ()
  "the phis with their operands where they can be one, those of the inner loops first; then the copies"
  (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
        do (setf (aref *dec-ty-web* i) i (aref *dec-ty-webvar* i) 0)
           (dec-ty-set *dec-ty-group* i i))
  (loop for depth of-type (unsigned-byte 32) from 4 downto 0
        do (dec-ty-values (p)
             (when (and (dec-ty-is p phi) (= (min 4 (db-depth (dv-block p))) depth))
               ;; what the loop itself gives back first
               (loop for i of-type (unsigned-byte 32) from (dv-c p) downto 1 do (dec-ty-join p (dec-arg p (1- i)))))))
  (dec-ty-values (v) (when (dec-ty-is v copy) (dec-ty-join v (dv-a v))))
  nil)

;;; ---- copies that the order needs -------------------------------------------------------------------------------

(defun dec-ty-copy-of (x)
  "a new value, in no block, that is X"
  (declare (type (unsigned-byte 32) x))
  (let ((c (dec-new-value (dop copy) (dv-width x) x 0 0 0)))
    (declare (type (unsigned-byte 32) c))
    (when (/= c 0)
      (setf (dv-pc c) (dv-pc x) (dv-reg c) (dv-reg x) (dv-type c) (dv-type x)
            (aref *dec-ty-of* c) (aref *dec-ty-of* x) (aref *dec-ty-esc* c) 0))
    c))

(defun dec-ty-save-lost ()
  "each phi that is read after a copy to it is copied after the phis, and the copy read instead -> was there one?"
  (let ((any nil))
    (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
          do (when (= (aref *dec-ty-lost* i) 1)
               (let* ((p (aref *dec-ty-vals* i)) (c (dec-ty-copy-of p)) (at p) (b (dv-block p)))
                 (declare (type (unsigned-byte 32) p c at b))
                 (when (/= c 0)
                   (loop (when (or (= at 0) (not (dec-ty-is at phi))) (return)) (setq at (dv-next at)))
                   (if (= at 0) (dec-append b c) (dec-insert-before at c))
                   (setf (dv-to p) c)
                   (setq any t)))))
    (when any
      (flet ((now (x)
               (declare (type (unsigned-byte 32) x))
               (if (/= (dv-to x) 0) (dv-to x) x)))
        (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
              do (let ((c (db-cond b)))
                   (declare (type (unsigned-byte 32) c))
                   (when (/= (now c) c) (decf (dv-uses c)) (incf (dv-uses (now c))) (setf (db-cond b) (now c)))))
        (dec-ty-values (v)
          (when (and (dec-ty-is v call) (/= (now (dv-a v)) (dv-a v)))
            (decf (dv-uses (dv-a v))) (setf (dv-a v) (now (dv-a v))) (incf (dv-uses (dv-a v))))
          (dotimes (k (dec-nargs v))
            (let ((x (dec-arg v k)))
              (declare (type (unsigned-byte 32) x))
              (when (and (/= (now x) x) (/= (now x) v)) (dec-set-arg v k (now x)))))))
      (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
            do (when (= (aref *dec-ty-lost* i) 1) (setf (dv-to (aref *dec-ty-vals* i)) 0))))
    any))

(defun dec-ty-new-var (kind index size type)
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) index size type))
  (let ((x (dx-alloc)))
    (declare (type (unsigned-byte 32) x))
    (when (/= x 0)
      (setf (dx-kind x) kind (dx-index x) index (dx-size x) size (dx-type x) type (dx-name x) 0
            (dx-role x) 0 (dx-score x) 0))
    x))

(defun dec-ty-save-swapped ()
  "a copy to a phi that would read a variable that one before it wrote takes its operand from a copy made before all
   of them"
  (dec-ty-clear-stamps)
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (dotimes (i *dec-ty-words*) (setf (aref *dec-ty-now* i) 0))
           (dec-ty-copies (b s p x)
             (let ((web (dec-ty-web-of (aref *dec-ty-id* p))) (id (aref *dec-ty-id* x)) (late nil))
               (declare (type (unsigned-byte 32) web id))
               (unless (and (/= id 0) (= (dec-ty-web-of id) web))
                 (dotimes (i *dec-ty-words*) (setf (aref *dec-ty-live* i) 0))
                 (dec-ty-read-held x)
                 (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
                       do (when (and (dec-ty-has *dec-ty-live* 0 i) (dec-ty-has *dec-ty-now* 0 (dec-ty-web-of i)))
                            (setq late t)))
                 (when late
                   (let ((c (dec-ty-copy-of x)))
                     (declare (type (unsigned-byte 32) c))
                     (when (/= c 0)
                       (dec-append b c)
                       (setf (aref *dec-ty-id* c) 0 (aref *dec-ty-mode* c) +dec-ty-held+
                             (dv-var c) (dec-ty-new-var +dec-var-local+ 0 (max 1 (ash (dv-width c) -3)) (dv-type c)))
                       (dotimes (i (db-npreds s))
                         (when (= (de-from (+ (db-preds s) i)) b) (dec-set-arg p i c))))))
                 (dec-ty-set *dec-ty-now* 0 web)))))
  nil)

;;; ---- before the types: arguments once, and one value by an edge -----------------------------------------------

(defun dec-ty-one-arg ()
  "each parameter is one value, as wide as it is ever read, first in the first block; a narrower one is a cut of it"
  (let ((changed nil))
    (dec-ty-values (v)
      (when (and (dec-ty-is v arg) (= (dv-to v) 0))
        (let ((w v) (best v))
          (declare (type (unsigned-byte 32) w best))
          (loop for c of-type (unsigned-byte 32) from 1 to (db-count)
                do (setq w (db-first c))
                   (loop (when (= w 0) (return))
                         (when (and (dec-ty-is w arg) (= (dv-imm w) (dv-imm v)) (> (dv-width w) (dv-width best)))
                           (setq best w))
                         (setq w (dv-next w))))
          (when (/= best v)
            (setq changed t)
            (if (= (dv-width best) (dv-width v))
                (dec-replace v best)
                (let ((c (dec-new-value (dop trunc) (dv-width v) best 0 0 0)))
                  (declare (type (unsigned-byte 32) c))
                  (when (/= c 0) (dec-insert-before v c) (dec-replace v c))))))))
    ;; of several with one width, the first
    (dec-ty-values (v)
      (when (and (dec-ty-is v arg) (= (dv-to v) 0))
        (let ((w (dv-next v)) (c (dv-block v)))
          (declare (type (unsigned-byte 32) w c))
          (loop
            (when (and (= w 0) (>= c (db-count))) (return))
            (if (= w 0)
                (setq c (1+ c) w (db-first c))
                (progn
                  (when (and (dec-ty-is w arg) (= (dv-to w) 0) (= (dv-imm w) (dv-imm v)) (= (dv-width w) (dv-width v)))
                    (dec-replace w v) (setq changed t))
                  (setq w (dv-next w))))))))
    (when changed (dec-settle))
    (let ((v (dv-count)))
      (declare (type (unsigned-byte 32) v))
      (loop (when (= v 0) (return))
            (when (and (dec-ty-is v arg) (/= (dv-block v) 0) (= (dv-to v) 0))
              (dec-unlink v)
              (let ((at (db-first 1)))            ; after the phis, should the first block have any
                (declare (type (unsigned-byte 32) at))
                (loop (when (or (= at 0) (not (dec-ty-is at phi))) (return)) (setq at (dv-next at)))
                (if (= at 0) (dec-append 1 v) (dec-insert-before at v))))
            (setq v (1- v)))))
  nil)

(defun dec-ty-one-edge ()
  "two edges from one block to another that give a phi two values: the block chooses between them, as its end does"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (or (= (db-end b) +dec-end-if+) (= (db-end b) +dec-end-switch+)) (/= (db-cond b) 0))
             (let ((n (dec-nsuccs b)) (c (db-cond b)))
               (declare (type (unsigned-byte 32) n c))
               (loop for first of-type (unsigned-byte 32) from 0 below n
                     do (let* ((s (dec-succ b first)) (p (db-first s)) (seen nil))
                          (declare (type (unsigned-byte 32) s p))
                          (dotimes (j first) (when (= (dec-succ b j) s) (setq seen t)))
                          (loop
                            (when (or seen (= p 0) (not (dec-ty-is p phi))) (return))
                            ;; the operands of these edges stand together in the order of the edges
                            (let ((at 0) (count 0) (differ nil) (x 0))
                              (declare (type (unsigned-byte 32) at count x))
                              (dotimes (i (db-npreds s))
                                (when (= (de-from (+ (db-preds s) i)) b) (when (= count 0) (setq at i))
                                  (setq count (1+ count))))
                              (loop for i of-type (unsigned-byte 32) from 1 below count
                                    do (let ((y (dec-arg p at)) (z (dec-arg p (+ at i))))
                                         (declare (type (unsigned-byte 32) y z))
                                         (unless (or (= y z) (and (dec-const-p y) (dec-const-p z)
                                                                  (= (dv-imm y) (dv-imm z))))
                                           (setq differ t))))
                              (when differ
                                (setq x (dec-arg p (+ at (1- count))))
                                (let ((k n) (i (1- count)))
                                  (declare (type (unsigned-byte 32) k i))
                                  (loop
                                    (when (= k 0) (return))
                                    (setq k (1- k))
                                    (when (= (dec-succ b k) s)
                                      (let ((y (dec-arg p (+ at i))) (test c))
                                        (declare (type (unsigned-byte 32) y test))
                                        (when (/= y x)
                                          (when (= (db-end b) +dec-end-switch+)
                                            (let ((n (dec-const (dv-width c) (dw-value (+ (db-s0 b) k)))))
                                              (declare (type (unsigned-byte 32) n))
                                              (setq test (dec-append b (dec-new-value (dop eq) 1 c n 0 0)))))
                                          (setq x (dec-append b (dec-new-value (dop select) (dv-width p) test y x 0))))
                                        (when (> i 0) (setq i (1- i)))))))
                                (dotimes (i count) (dec-set-arg p (+ at i) x))))
                            (setq p (dv-next p))))))))
  nil)

;;; ---- all of it -------------------------------------------------------------------------------------------------

(defun dec-ty-variables (f)
  "DX- and DV-VAR of the current function, which is F"
  (declare (type (unsigned-byte 32) f))
  (dx-reset)
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (dv-var v) 0))
  ;; the parameters first, in their order, those too that the body does not read
  (let ((m (if (or (= f 0) (= (df-type f) 0)) 0 (dt-fields (df-type f)))))
    (declare (type (unsigned-byte 32) m))
    (loop (when (= m 0) (return))
          (dec-ty-new-var +dec-var-param+ (dm-offset m) (if (= (dm-type m) 0) 0 (dt-size (dm-type m))) (dm-type m))
          (setq m (dm-next m))))
  ;; the stack objects
  (loop for s of-type (unsigned-byte 32) from 1 to (tl-count)
        do (when (and (= (tl-top s) s) (/= (tl-node s) 0))
             (let* ((ty (dec-ty-object-type (tl-node s) 0)) (one (if (= ty 0) 0 (dt-size ty)))
                    (size (max 1 (tl-size s))))
               (declare (type (unsigned-byte 32) ty one size))
               (cond ((and (/= ty 0) (= (dt-kind ty) +dec-ty-void+))
                      (setq ty (dec-ty-make +dec-ty-array+ size (dec-ty-make +dec-ty-uint+ 1 0 0) size)))
                     ((and (> one 0) (> size one) (>= (floor size one) 2) (/= (dt-kind ty) +dec-ty-struct+))
                      (setq ty (dec-ty-make +dec-ty-array+ (* one (floor size one)) ty (floor size one))))
                     ((and (/= (tn-step (dec-ty-find (tl-node s))) 0) (> one 0) (>= (floor size one) 2))
                      (setq ty (dec-ty-make +dec-ty-array+ (* one (floor size one)) ty (floor size one)))))
               (setf (tl-var s) (dec-ty-new-var +dec-var-stack+ (wrap 32 (tl-imm s)) size ty)))))
  (dec-ty-fill)
  (let ((room t) (again t))
    (dotimes (turn 3)
      (when (and again room (not (dec-full-p)))
        (setq room (dec-ty-choose))
        ;; a phi that is saved is read by its copy only, so each can be lost once: this ends
        (loop
          (unless (and room (not (dec-full-p))) (return))
          (dec-ty-liveness)
          (unless (dec-ty-save-lost) (return))
          (setq room (dec-ty-choose)))
        (when (and room (not (dec-full-p)))
          (dec-ty-webs)
          (setq again (and (< turn 2) (dec-ty-webs-failed))))))
    (if (or (not room) (dec-full-p))
        (loop (when (dx-overflow-p) (return)) (dx-alloc)) ; too many variables: refused, by DEC-FULL-P
        (progn
          ;; a web with a parameter in it is that one
          (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
                do (let ((v (aref *dec-ty-vals* i)))
                     (declare (type (unsigned-byte 32) v))
                     (when (dec-ty-is v arg)
                       (let ((place (wrap 32 (dv-imm v))) (var 0))
                         (declare (type (unsigned-byte 32) place var))
                         (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
                               do (when (and (= (dx-kind x) +dec-var-param+) (= (dx-index x) place))
                                    (setq var x) (return)))
                         (when (= var 0)
                           (setq var (dec-ty-new-var +dec-var-param+ place (max 1 (ash (dv-width v) -3)) (dv-type v))))
                         (setf (aref *dec-ty-webvar* (dec-ty-web-of i)) var)))))
          (loop for i of-type (unsigned-byte 32) from 1 to *dec-ty-nvals*
                do (let ((v (aref *dec-ty-vals* i)) (web (dec-ty-web-of i)))
                     (declare (type (unsigned-byte 32) v web))
                     (when (= (aref *dec-ty-webvar* web) 0)
                       (setf (aref *dec-ty-webvar* web)
                             (dec-ty-new-var +dec-var-local+ 0 (max 1 (ash (dv-width v) -3)) (dv-type v))))
                     (setf (dv-var v) (aref *dec-ty-webvar* web))))
          (dec-ty-save-swapped)
          ;; an address in the frame names its object. Its operand may be in no block
          (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
                do (when (dec-ty-is v stack)
                     (loop for s of-type (unsigned-byte 32) from 1 to (tl-count)
                           do (when (= (tl-imm s) (sext 64 (dv-imm v)))
                                (when (/= (tl-top s) 0) (setf (dv-var v) (tl-var (tl-top s))))
                                (return))))))))
  nil)

(defun dec-ty-give-types ()
  "DV-TYPE of every value, those too that are in no block"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
        do (setf (dv-type v)
                 (if (or (= (dv-width v) 0) (= (aref *dec-ty-of* v) 0))
                     0
                     (dec-ty-type (aref *dec-ty-of* v) 0))))
  nil)

(defun dec-ty-func-type (f)
  "DF-TYPE of F from its object"
  (declare (type (unsigned-byte 32) f))
  (let ((o (dec-ty-find (dec-ty-signature f))))
    (declare (type (unsigned-byte 32) o))
    (when (/= o 0) (setf (df-type f) (dec-ty-object-type o 0))))
  nil)

(defun dec-ty-begin ()
  "a new program, whose DT- is empty: nothing is known"
  (when (= (dt-count) 0)
    (tn-reset) (tc-reset) (te-reset)
    (dotimes (i 65536) (setf (aref *dec-ty-sig* i) 0 (aref *dec-ty-from* i) 1 (aref *dec-ty-upto* i) 1))
    (dotimes (i 131072) (setf (aref *dec-ty-at* i) 0))
    (dotimes (i 16384) (setf (aref *dec-ty-seen* i) 0))
    (setq *dec-ty-final* 0 *dec-ty-whole* 0 *dec-ty-mark* 0 *dec-ty-cell-mark* 0 *dec-ty-nfill* 0 *dec-ty-pending* 0)
    (setf (aref *dec-ty-sig* 0) 0)
    (setf (tn-up 0) 0 (tn-flags 0) 0 (tn-bits 0) 0 (tn-obj 0) 0 (tn-first 0) 0 (tn-step 0) 0 (tn-type 0) 0
          (tn-limit 0) 0 (tn-ext 0) 0)
    (dec-ty-make +dec-ty-void+ 0 0 0))
  nil)

(defun dec-ty-keep (n)
  "the node N, which is of this function, stays, and has to be looked at"
  (declare (type (unsigned-byte 32) n))
  (let ((x (dec-ty-find n)))
    (declare (type (unsigned-byte 32) x))
    (when (and (> x *dec-ty-mark*) (= (aref *dec-ty-to* x) 0))
      (setf (aref *dec-ty-to* x) 1 (tn-up x) x)
      (when (< *dec-ty-pending* 65536)
        (setf (aref *dec-ty-pend-a* *dec-ty-pending*) x)
        (setq *dec-ty-pending* (1+ *dec-ty-pending*)))))
  nil)

(defun dec-ty-keep-parts (n)
  "what the node N names stays"
  (declare (type (unsigned-byte 32) n))
  (when (/= (tn-obj n) 0) (dec-ty-keep (tn-obj n)))
  (let ((c (tn-first n)))
    (declare (type (unsigned-byte 32) c))
    (loop (when (= c 0) (return))
          (setf (aref *dec-ty-cell-to* c) 1)
          (dec-ty-keep (tc-node c))
          (setq c (tc-next c))))
  nil)

(defun dec-ty-node-to (n)
  (declare (type (unsigned-byte 32) n))
  (if (= n 0) 0 (aref *dec-ty-to* (dec-ty-find n))))

(defun dec-ty-cell-goes (c) (declare (type (unsigned-byte 32) c)) (if (= c 0) 0 (aref *dec-ty-cell-to* c)))

(defun dec-ty-forget ()
  "of the nodes of this function only those stay that its parameters, its result and its ties come to, moved down next
   to the ones from before; in the second walk none"
  (when (= *dec-ty-final* 1)
    (setq *tn-count* *dec-ty-mark* *tc-count* *dec-ty-cell-mark*)
    (return-from dec-ty-forget nil))
  (let* ((to *dec-ty-mark*) (cell-to *dec-ty-cell-mark*) (sig (aref *dec-ty-sig* *dec-ty-func*))
         (from (aref *dec-ty-from* *dec-ty-func*)) (ties from))
    (declare (type (unsigned-byte 32) to cell-to sig from ties))
    (loop for i of-type (unsigned-byte 32) from (1+ to) to (tn-count) do (setf (aref *dec-ty-to* i) 0))
    (loop for i of-type (unsigned-byte 32) from (1+ cell-to) to (tc-count) do (setf (aref *dec-ty-cell-to* i) 0))
    ;; an argument that is a number tells nothing of the parameter that its own body does not
    (loop for e of-type (unsigned-byte 32) from from to (te-count)
          do (let* ((n (dec-ty-find (te-node e))) (flags (tn-flags n)))
               (declare (type (unsigned-byte 32) n) (type (unsigned-byte 8) flags))
               (when (or (= (tn-bits n) 0) (/= (tn-obj n) 0) (logtest flags +dec-tn-ptr+)
                         (not (logtest flags (logior +dec-tn-int+ +dec-tn-float+ +dec-tn-bool+ +dec-tn-word+))))
                 (setf (te-kind ties) (te-kind e) (te-place ties) (te-place e) (te-func ties) (te-func e)
                       (te-target ties) (te-target e) (te-key ties) (te-key e) (te-node ties) n (te-next ties) 0)
                 (setq ties (1+ ties)))))
    (setq *te-count* (1- ties) *dec-ty-pending* 0)
    (setf (aref *dec-ty-upto* *dec-ty-func*) ties)
    (when (/= sig 0) (dec-ty-keep sig))
    (loop for e of-type (unsigned-byte 32) from from below ties
          do (dec-ty-keep (te-node e))
             (loop (when (= *dec-ty-pending* 0) (return))
                   (setq *dec-ty-pending* (1- *dec-ty-pending*))
                   (dec-ty-keep-parts (aref *dec-ty-pend-a* *dec-ty-pending*))))
    (loop (when (= *dec-ty-pending* 0) (return))
          (setq *dec-ty-pending* (1- *dec-ty-pending*))
          (dec-ty-keep-parts (aref *dec-ty-pend-a* *dec-ty-pending*)))
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
          do (when (/= (aref *dec-ty-to* i) 0) (setq to (1+ to)) (setf (aref *dec-ty-to* i) to)))
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
          do (when (/= (aref *dec-ty-cell-to* i) 0) (setq cell-to (1+ cell-to))
               (setf (aref *dec-ty-cell-to* i) cell-to)))
    (when (/= sig 0) (setf (aref *dec-ty-sig* *dec-ty-func*) (dec-ty-node-to sig)))
    (loop for e of-type (unsigned-byte 32) from from below ties do (setf (te-node e) (dec-ty-node-to (te-node e))))
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
          do (let ((j (aref *dec-ty-cell-to* i)))
               (declare (type (unsigned-byte 32) j))
               (when (/= j 0)
                 (setf (tc-node i) (dec-ty-node-to (tc-node i)) (tc-next i) (dec-ty-cell-goes (tc-next i))))))
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
          do (when (/= (aref *dec-ty-to* i) 0)
               (setf (tn-obj i) (dec-ty-node-to (tn-obj i)) (tn-first i) (dec-ty-cell-goes (tn-first i)))))
    ;; nothing finds its way by TN-UP from here on: each moves down
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
          do (let ((j (aref *dec-ty-to* i)))
               (declare (type (unsigned-byte 32) j))
               (when (/= j 0)
                 (setf (tn-up j) j (tn-flags j) (tn-flags i) (tn-bits j) (tn-bits i) (tn-signed j) (tn-signed i)
                       (tn-unsigned j) (tn-unsigned i) (tn-obj j) (tn-obj i) (tn-first j) (tn-first i)
                       (tn-step j) (tn-step i) (tn-type j) 0 (tn-limit j) 0 (tn-ext j) 0))))
    (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
          do (let ((j (aref *dec-ty-cell-to* i)))
               (declare (type (unsigned-byte 32) j))
               (when (/= j 0)
                 (setf (tc-offset j) (tc-offset i) (tc-stride j) (tc-stride i) (tc-size j) (tc-size i)
                       (tc-read j) (tc-read i) (tc-times j) 1 (tc-node j) (tc-node i) (tc-next j) (tc-next i)))))
    (setq *tn-count* to *tc-count* cell-to *dec-ty-mark* to *dec-ty-cell-mark* cell-to))
  nil)

(defun dec-types (f)
  "the types and the variables of the current function, which is function F (0: of none)"
  (declare (type (unsigned-byte 32) f))
  (dec-ty-begin)
  (setq *dec-ty-func* (wrap 16 f))
  (when (= *dec-ty-final* 0)                      ; the types of the function before this one were for a look only
    (dt-reset) (dm-reset)
    (setf (aref *dec-ty-from* f) (1+ (te-count)))
    (dec-ty-make +dec-ty-void+ 0 0 0))
  (dec-ty-one-arg)
  (dec-ty-one-edge)
  (dec-ty-solve f)
  (dec-ty-plain-objects (1+ *dec-ty-mark*) 0)
  (dec-ty-stack-objects)
  (dec-ty-plain-objects (1+ *dec-ty-mark*) 0)
  (when (and (/= f 0) (or (= *dec-ty-final* 0) (= (df-type f) 0))) (dec-ty-func-type f))
  (dec-ty-give-types)
  (dec-ty-fill)
  (dec-ty-variables f)
  (dec-ty-fill)
  (dec-ty-forget)
  nil)

(defun dec-types-program ()
  "what all the functions said, together: DT- and DM- anew, and DF-TYPE of every function"
  (dec-ty-begin)
  (dec-ty-join-program)
  (dt-reset) (dm-reset)
  (dotimes (i 16384) (setf (aref *dec-ty-seen* i) 0))
  (loop for n of-type (unsigned-byte 32) from 1 to (tn-count)
        do (setf (tn-flags n) (logandc2 (tn-flags n) (logior +dec-tn-full+ +dec-tn-busy+)) (tn-type n) 0))
  (setq *dec-ty-nfill* 0 *dec-ty-final* 1 *dec-ty-mark* (tn-count) *dec-ty-cell-mark* (tc-count))
  (dec-ty-make +dec-ty-void+ 0 0 0)
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (setf (df-type f) 0)
           (when (/= (aref *dec-ty-sig* f) 0) (dec-ty-func-type f) (dec-ty-fill)))
  ;; what only the inside of a function knows has its type here too, before the header is written
  (loop for e of-type (unsigned-byte 32) from 1 to (te-count)
        do (let ((n (dec-ty-find (te-node e))))
             (declare (type (unsigned-byte 32) n))
             (if (= (tn-bits n) 0) (dec-ty-object-type n 0) (dec-ty-type n 0))
             (dec-ty-fill)))
  nil)
