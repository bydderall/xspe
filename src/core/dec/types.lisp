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
  (type (unsigned-byte 32)))    ; good only while *DEC-TY-OWNER* of it is the node (DEC-TY-STRUCT-OF)
;; a cell of an object: SIZE bytes at OFFSET, a value's NODE; SIZE 0: the object NODE, or with STRIDE an array of them
(define-soa (dec-tycell :conc-name tc-) 1048575
  (offset (unsigned-byte 32)) (stride (unsigned-byte 32)) (size (unsigned-byte 8)) (read (unsigned-byte 8))
  (node (unsigned-byte 32)) (next (unsigned-byte 32)))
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
         (type (simple-array (unsigned-byte 32) (1024)) *dec-ty-row*)
         (type (simple-array (unsigned-byte 32) (4)) *dec-ty-scale*)
         (type (unsigned-byte 32) *dec-ty-pending* *dec-ty-news* *dec-ty-mark* *dec-ty-cell-mark* *dec-ty-nfill*
               *dec-ty-nscale*)
         (type (simple-array (unsigned-byte 32) (65536)) *dec-ty-owner* *dec-ty-touched* *dec-ty-roots*)
         (type (simple-array (unsigned-byte 32) (1048576)) *dec-ty-to* *dec-ty-cell-to*)
         (type (unsigned-byte 32) *dec-ty-ntouched* *dec-ty-nroots*)
         (type (unsigned-byte 8) *dec-ty-final*) (type (signed-byte 64) *dec-ty-offset*))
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
(defparameter *dec-ty-row* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
  "an object's cells in order")
(defparameter *dec-ty-scale* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
  "the sizes of an address's indices")
(defparameter *dec-ty-owner* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the node that a structure was made for")
(defparameter *dec-ty-touched* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "nodes from before this function that it changed")
(defparameter *dec-ty-roots* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "the functions and data that it met first")
(defparameter *dec-ty-to* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0) "where a node goes")
(defparameter *dec-ty-cell-to* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-ty-ntouched* 0)
(defparameter *dec-ty-nroots* 0)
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
            (tn-step n) 0 (tn-type n) 0))
    n))

(defun dec-ty-struct-of (o)
  "the structure or function type made for the object O, 0: none"
  (declare (type (unsigned-byte 32) o))
  (let ((x (tn-type o)))
    (declare (type (unsigned-byte 32) x))
    (if (and (<= 1 x (dt-count)) (= (aref *dec-ty-owner* x) o)) x 0)))

(defun dec-ty-touch (n)
  "the node N, which stays from before this function, has changed"
  (declare (type (unsigned-byte 32) n))
  (when (<= 1 n *dec-ty-mark*)
    (when (< *dec-ty-ntouched* 65536) (setf (aref *dec-ty-touched* *dec-ty-ntouched*) n))
    (setq *dec-ty-ntouched* (1+ *dec-ty-ntouched*)))
  nil)

(defun dec-ty-root (place)
  "a node is kept from now on: of the function PLACE, or from 65536 up of the datum in a slot of *DEC-TY-AT*"
  (declare (type (unsigned-byte 32) place))
  (when (< *dec-ty-nroots* 65536) (setf (aref *dec-ty-roots* *dec-ty-nroots*) place))
  (setq *dec-ty-nroots* (1+ *dec-ty-nroots*))
  nil)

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

(defun dec-ty-unify (a b)
  "A and B have one type, and so do their objects and the cells of these. Nodes of two widths stay as they are"
  (declare (type (unsigned-byte 32) a b))
  (dec-ty-push a b)
  (loop
    (when (= *dec-ty-pending* 0) (return))
    (setq *dec-ty-pending* (1- *dec-ty-pending*))
    (let* ((p (dec-ty-find (aref *dec-ty-pend-a* *dec-ty-pending*)))
           (q (dec-ty-find (aref *dec-ty-pend-b* *dec-ty-pending*)))
           (x (min p q)) (y (max p q)))       ; the older one stays: what the program keeps never names what it does not
      (declare (type (unsigned-byte 32) p q x y))
      (when (and (/= x y) (= (tn-bits x) (tn-bits y)))
        (dec-ty-news)
        (dec-ty-touch x)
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
              (setq c next)))))))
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
            (let ((n (dec-ty-new (* 8 (min size 31)))) (d (tc-alloc)))
              (declare (type (unsigned-byte 32) n d))
              (when (and (/= d 0) (/= n 0))
                (setf (tc-offset d) offset (tc-stride d) stride (tc-size d) size (tc-read d) 0 (tc-node d) n
                      (tc-next d) (tn-first x) (tn-first x) d)
                (dec-ty-touch x)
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
    (when (/= (logandc2 flag (tn-flags n)) 0)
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
    (if (= signed 1)
        (setf (tn-signed n) (min 255 (1+ (tn-signed n))))
        (setf (tn-unsigned n) (min 255 (1+ (tn-unsigned n))))))
  nil)

(defun dec-ty-object (n)
  "the object that the value's node N points to, made when there is none"
  (declare (type (unsigned-byte 32) n))
  (if (= n 0)
      0
      (let ((x (dec-ty-find n)))
        (declare (type (unsigned-byte 32) x))
        (when (= (tn-obj x) 0) (setf (tn-obj x) (dec-ty-new 0)) (dec-ty-touch x))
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
      (setf (aref *dec-ty-sig* f) n)
      (dec-ty-root f)))
  (aref *dec-ty-sig* f))

(defun dec-ty-datum (addr make)
  "the object at ADDR, made when MAKE is 1; 0: none"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 8) make))
  (let ((slot (logand 131071 (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) -47))))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i 131072 0)
      (let ((n (aref *dec-ty-at* slot)))
        (declare (type (unsigned-byte 32) n))
        (cond ((and (/= n 0) (= (aref *dec-ty-key* slot) addr)) (return (dec-ty-find n)))
              ((= n 0)
               (when (= make 1)
                 (setq n (dec-ty-new 0))
                 (setf (aref *dec-ty-key* slot) addr (aref *dec-ty-at* slot) n)
                 (dec-ty-root (+ 65536 slot)))
               (return n))
              (t (setq slot (logand (1+ slot) 131071))))))))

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
        (setf (tl-imm s) at (tl-size s) 0 (tl-open s) 0 (tl-node s) (dec-ty-new 0) (tl-top s) 0 (tl-var s) 0))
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
            (setq o (dec-ty-cell o (wrap 32 at) (aref *dec-ty-scale* i) 0) at 0))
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
          (setq o (if (/= g 0) (dec-ty-signature g) (dec-ty-datum (dv-imm v) 1)))))
    (when (and (/= n 0) (/= o 0))
      (if (= (tn-obj n) 0) (progn (setf (tn-obj n) o) (dec-ty-touch n)) (dec-ty-unify (tn-obj n) o))))
  nil)

(defun dec-ty-call (v)
  "the call V: its arguments are the parameters of its target, its value the target's result"
  (declare (type (unsigned-byte 32) v))
  (let* ((target (dv-a v)) (g (if (and (/= target 0) (dec-ty-is target addr)) (dec-ty-func-at (dv-imm target)) 0))
         (o 0))
    (declare (type (unsigned-byte 32) target g o))
    (when (and (/= target 0) (dec-ty-is target addr stack)) (dec-ty-leaf-object target))
    (setq o (cond ((/= g 0) (dec-ty-signature g))
                  ((= target 0) 0)
                  (t (dec-ty-base-object target))))
    (when (/= o 0)
      (setq o (dec-ty-find o))
      (setf (tn-flags o) (logior (tn-flags o) +dec-tn-func+))
      (dotimes (k (min (dec-nargs v) 256))
        (let ((x (dec-arg v k)))
          (declare (type (unsigned-byte 32) x))
          (unless (dec-ty-is x undef clobber)
            (dec-ty-unify (dec-ty-node x) (dec-ty-cell o k 0 (ash (dv-width x) -3))))))
      (when (and (> (dv-width v) 0) (> (dv-uses v) 0))
        (dec-ty-unify (dec-ty-node v) (dec-ty-cell o +dec-ty-result+ 0 (ash (dv-width v) -3))))))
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
               (setf (tc-read (dec-ty-cell-of (dec-ty-find o) k 0 size)) 1)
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
                   (when (/= o 0) (setf (tn-step o) (dec-ty-gcd (tn-step o) step))))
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
        (when (/= n 0) (setf (tc-read (dec-ty-cell-of (dec-ty-find (dec-ty-signature f)) +dec-ty-result+ 0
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
                (cond ((and (= (tn-signed m) 0) (= (tn-unsigned m) 0))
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

(defun dec-ty-plain-function ()
  "the objects that this function made or changed made plainer"
  (dec-ty-plain-objects (1+ *dec-ty-mark*) *dec-ty-final*)
  (loop for i of-type (unsigned-byte 32) from 0
        do (when (>= i (min 65536 *dec-ty-ntouched*)) (return)) ; it may grow on the way
           (let ((n (dec-ty-find (aref *dec-ty-touched* i))))
             (declare (type (unsigned-byte 32) n))
             (when (= (tn-bits n) 0)
               (dotimes (k 256) (unless (and (= (tn-up n) n) (dec-ty-plainer n *dec-ty-final*)) (return))))))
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
               (setf (tl-size i) (max (tl-size i) (dec-ty-extent (tl-node i)))))
             (if (and (/= top 0) (< (tl-imm i) (+ (tl-imm top) (tl-size top))) (/= (tl-node i) 0) (/= (tl-node top) 0))
                 (let ((at (wrap 32 (- (tl-imm i) (tl-imm top)))))
                   (declare (type (unsigned-byte 32) at))
                   (dec-ty-unify (dec-ty-cell (tl-node top) at 0 0) (tl-node i))
                   (setf (tl-top i) top (tl-size top) (max (tl-size top) (wrap 32 (+ at (tl-size i))))))
                 (progn
                   ;; one whose address went out may go on up to the next
                   (when (and (/= top 0) (= (tl-open top) 1) (/= (tl-node top) 0)
                              (let ((c (tn-first (dec-ty-find (tl-node top))))) (declare (type (unsigned-byte 32) c))
                                (or (= c 0) (/= (tn-step (dec-ty-find (tl-node top))) 0) (/= (tc-stride c) 0)))
                              (< (- (tl-imm i) (tl-imm top)) 65536))
                     (setf (tl-size top) (wrap 32 (- (tl-imm i) (tl-imm top)))))
                   (setf (tl-top i) i)
                   (setq top i)))))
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
  "the cells of O into *DEC-TY-ROW*: by offset, the read ones, then the objects, then the longest first -> how many"
  (declare (type (unsigned-byte 32) o))
  (let ((n 0) (c (tn-first o)))
    (declare (type (unsigned-byte 32) n c))
    (flet ((key (x)
             (declare (type (unsigned-byte 32) x))
             (+ (* (tc-offset x) 1024) (if (= (tc-read x) 1) 0 512) (if (= (tc-size x) 0) 0 (- 256 (tc-size x))))))
      (loop
        (when (or (= c 0) (>= n 1024)) (return n))
        (let ((i n))
          (declare (type (unsigned-byte 32) i))
          (loop (when (or (= i 0) (<= (key (aref *dec-ty-row* (1- i))) (key c))) (return))
                (setf (aref *dec-ty-row* i) (aref *dec-ty-row* (1- i)))
                (setq i (1- i)))
          (setf (aref *dec-ty-row* i) c))
        (setq n (1+ n) c (tc-next c))))))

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
             (setf (dt-elem type) (dec-ty-type (tc-node c) 1))))
          ((and (>= at place) (< at end))
           (loop (when (>= place at) (return))     ; one that nothing reads or gives
                 (setq last (dec-ty-member place (dec-ty-make +dec-ty-word+ (dec-ty-pointer-bytes) 0 0) last))
                 (when (= (dt-fields type) 0) (setf (dt-fields type) last))
                 (setq place (1+ place)))
           (setq last (dec-ty-member at (dec-ty-type (tc-node c) 1) last) place (1+ at))
           (when (= (dt-fields type) 0) (setf (dt-fields type) last))))))
    nil))

(defun dec-ty-align (size)
  (declare (type (unsigned-byte 32) size))
  (cond ((logtest size 1) 1) ((logtest size 2) 2) ((logtest size 4) 4) (t 8)))

(defun dec-ty-fill-struct (o)
  "the members of the structure of O, in order and none over another"
  (declare (type (unsigned-byte 32) o))
  (let ((n (dec-ty-sort-cells o)) (type (tn-type o)) (last 0) (end 0) (align 1))
    (declare (type (unsigned-byte 32) n type last align) (type (unsigned-byte 64) end))
    (setf (dt-fields type) 0)
    (dotimes (i n)
      (let* ((c (aref *dec-ty-row* i)) (at (tc-offset c)) (ty 0) (size (tc-size c)))
        (declare (type (unsigned-byte 32) c at ty size))
        (when (>= at end)
          (setq ty (if (/= size 0) (dec-ty-type (tc-node c) 1) (dec-ty-object-type (tc-node c) 1)))
          (cond
            ((/= (tc-stride c) 0)
             ;; as many elements as there is room before what comes next; 0: nothing tells
             (let ((next (tn-step o)))
               (declare (type (unsigned-byte 32) next))
               (loop for k of-type (unsigned-byte 32) from (1+ i) below n
                     do (when (>= (tc-offset (aref *dec-ty-row* k)) (+ at (tc-stride c)))
                          (setq next (tc-offset (aref *dec-ty-row* k)))
                          (return)))
               (let ((len (if (> next at) (floor (- next at) (tc-stride c)) 0)))
                 (declare (type (unsigned-byte 32) len))
                 (setq size (wrap 32 (* (max len 1) (tc-stride c))) align (max align (dec-ty-align (tc-stride c)))
                       ty (dec-ty-make +dec-ty-array+ (wrap 32 (* len (tc-stride c))) ty len)))))
            ((= size 0) (setq size (max 1 (dec-ty-extent (tc-node c)))))
            (t (setq align (max align (dec-ty-align size)))))
          (setq last (dec-ty-member at ty last) end (+ at size))
          (when (= (dt-fields type) 0) (setf (dt-fields type) last)))))
    (setf (dt-size type) (if (/= (tn-step o) 0) (tn-step o) (wrap 32 (* align (ceiling end align))))))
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
  (let ((o (dec-ty-datum addr 0)))
    (declare (type (unsigned-byte 32) o))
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
                         (when (dec-ty-is v result clobber) (setq call-read t))
                         (dec-ty-decide v call-read)
                         (when (dec-ty-is v call) (setq call-read nil))
                         (setq v (dv-prev v)))))))
    ;; blocks that FLOW did not reach, or all of them without it
    (loop for b of-type (unsigned-byte 32) from n downto 1
          do (when (or (= (db-order b) 0) (/= (aref *dec-ty-order* (min n (db-order b))) b))
               (let ((v (db-last b)) (call-read nil))
                 (declare (type (unsigned-byte 32) v))
                 (loop (when (= v 0) (return))
                       (when (dec-ty-is v result clobber) (setq call-read t))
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
  (let ((p (aref *dec-ty-id* v)) (q (aref *dec-ty-id* w)))
    (declare (type (unsigned-byte 32) p q))
    (when (and (/= p 0) (/= q 0) (= (dv-width v) (dv-width w)))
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
    (tn-reset) (tc-reset)
    (dotimes (i 65536) (setf (aref *dec-ty-sig* i) 0))
    (dotimes (i 131072) (setf (aref *dec-ty-at* i) 0))
    (dotimes (i 16384) (setf (aref *dec-ty-seen* i) 0))
    (setq *dec-ty-final* 0 *dec-ty-mark* 0 *dec-ty-cell-mark* 0 *dec-ty-nfill* 0 *dec-ty-pending* 0)
    (setf (aref *dec-ty-sig* 0) 0)
    (setf (tn-up 0) 0 (tn-flags 0) 0 (tn-bits 0) 0 (tn-obj 0) 0 (tn-first 0) 0 (tn-step 0) 0 (tn-type 0) 0)
    (dec-ty-make +dec-ty-void+ 0 0 0))
  nil)

(defun dec-ty-keep (n)
  "the node N, if it is of this function, stays, and has to be looked at"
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
          (when (> c *dec-ty-cell-mark*) (setf (aref *dec-ty-cell-to* c) 1))
          (dec-ty-keep (tc-node c))
          (setq c (tc-next c))))
  nil)

(defun dec-ty-node-to (n)
  (declare (type (unsigned-byte 32) n))
  (let ((x (dec-ty-find n))) (declare (type (unsigned-byte 32) x)) (if (> x *dec-ty-mark*) (aref *dec-ty-to* x) x)))
(defun dec-ty-cell-goes (c)
  (declare (type (unsigned-byte 32) c))
  (if (> c *dec-ty-cell-mark*) (aref *dec-ty-cell-to* c) c))

(defun dec-ty-rename-parts (n)
  "what the node N names, by where it goes"
  (declare (type (unsigned-byte 32) n))
  (let ((c (tn-first n)))
    (declare (type (unsigned-byte 32) c))
    (when (/= (tn-obj n) 0) (setf (tn-obj n) (dec-ty-node-to (tn-obj n))))
    (setf (tn-first n) (dec-ty-cell-goes c))
    (loop (when (= c 0) (return))
          (let ((next (tc-next c)))
            (declare (type (unsigned-byte 32) next))
            (setf (tc-node c) (dec-ty-node-to (tc-node c)) (tc-next c) (dec-ty-cell-goes next))
            (setq c next))))
  nil)

(defun dec-ty-forget ()
  "of the nodes of this function only those stay that a function's or a datum's object comes to, moved down next to the
   ones from before. A node from before may name a new one only if it was touched"
  (if (or (> *dec-ty-ntouched* 65536) (> *dec-ty-nroots* 65536) (tn-overflow-p) (tc-overflow-p))
      (setq *dec-ty-mark* (tn-count) *dec-ty-cell-mark* (tc-count))
      (let ((to *dec-ty-mark*) (cell-to *dec-ty-cell-mark*) (touched 0))
        (declare (type (unsigned-byte 32) to cell-to touched))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count) do (setf (aref *dec-ty-to* i) 0))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
              do (setf (aref *dec-ty-cell-to* i) 0))
        ;; each touched one once, by what it is now
        (dotimes (i *dec-ty-ntouched*) (setf (aref *dec-ty-to* (dec-ty-find (aref *dec-ty-touched* i))) 0))
        (dotimes (i *dec-ty-ntouched*)
          (let ((x (dec-ty-find (aref *dec-ty-touched* i))))
            (declare (type (unsigned-byte 32) x))
            (when (= (aref *dec-ty-to* x) 0)
              (setf (aref *dec-ty-to* x) 1 (aref *dec-ty-touched* touched) x)
              (setq touched (1+ touched)))))
        (setq *dec-ty-pending* 0)
        (dotimes (i touched) (dec-ty-keep-parts (aref *dec-ty-touched* i)))
        (dotimes (i *dec-ty-nroots*)
          (let ((r (aref *dec-ty-roots* i)))
            (declare (type (unsigned-byte 32) r))
            (dec-ty-keep (if (< r 65536) (aref *dec-ty-sig* r) (aref *dec-ty-at* (- r 65536))))))
        (loop (when (= *dec-ty-pending* 0) (return))
              (setq *dec-ty-pending* (1- *dec-ty-pending*))
              (dec-ty-keep-parts (aref *dec-ty-pend-a* *dec-ty-pending*)))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
              do (when (/= (aref *dec-ty-to* i) 0) (setq to (1+ to)) (setf (aref *dec-ty-to* i) to)))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
              do (when (/= (aref *dec-ty-cell-to* i) 0) (setq cell-to (1+ cell-to))
                   (setf (aref *dec-ty-cell-to* i) cell-to)))
        (dotimes (i touched) (dec-ty-rename-parts (aref *dec-ty-touched* i)))
        (dotimes (i *dec-ty-nroots*)
          (let ((r (aref *dec-ty-roots* i)))
            (declare (type (unsigned-byte 32) r))
            (if (< r 65536)
                (setf (aref *dec-ty-sig* r) (dec-ty-node-to (aref *dec-ty-sig* r)))
                (setf (aref *dec-ty-at* (- r 65536)) (dec-ty-node-to (aref *dec-ty-at* (- r 65536)))))))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
              do (when (/= (aref *dec-ty-to* i) 0) (dec-ty-rename-parts i)))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-mark*) to (tn-count)
              do (let ((j (aref *dec-ty-to* i)))
                   (declare (type (unsigned-byte 32) j))
                   (when (/= j 0)
                     (when (/= (dec-ty-struct-of i) 0) (setf (aref *dec-ty-owner* (tn-type i)) j))
                     (setf (tn-up j) j (tn-flags j) (tn-flags i) (tn-bits j) (tn-bits i) (tn-signed j) (tn-signed i)
                           (tn-unsigned j) (tn-unsigned i) (tn-obj j) (tn-obj i) (tn-first j) (tn-first i)
                           (tn-step j) (tn-step i)
                           (tn-type j) (tn-type i)))))
        (loop for i of-type (unsigned-byte 32) from (1+ *dec-ty-cell-mark*) to (tc-count)
              do (let ((j (aref *dec-ty-cell-to* i)))
                   (declare (type (unsigned-byte 32) j))
                   (when (/= j 0)
                     (setf (tc-offset j) (tc-offset i) (tc-stride j) (tc-stride i) (tc-size j) (tc-size i)
                           (tc-read j) (tc-read i)
                           (tc-node j) (tc-node i) (tc-next j) (tc-next i)))))
        (setq *tn-count* to *tc-count* cell-to *dec-ty-mark* to *dec-ty-cell-mark* cell-to)))
  nil)

(defun dec-types (f)
  "the types and the variables of the current function, which is function F (0: of none)"
  (declare (type (unsigned-byte 32) f))
  (dec-ty-begin)
  (setq *dec-ty-ntouched* 0 *dec-ty-nroots* 0)
  (when (= *dec-ty-final* 0)                      ; the types of the function before this one were for a look only
    (dt-reset) (dm-reset)
    (dec-ty-make +dec-ty-void+ 0 0 0))
  (dec-ty-one-arg)
  (dec-ty-one-edge)
  (dec-ty-solve f)
  (dec-ty-plain-function)
  (dec-ty-stack-objects)
  (dec-ty-plain-function)
  (when (/= f 0) (dec-ty-func-type f))
  (dec-ty-give-types)
  (dec-ty-fill)
  (dec-ty-variables f)
  (dec-ty-fill)
  (dec-ty-forget)
  nil)

(defun dec-types-program ()
  "what all the functions said, together: DT- and DM- anew, and DF-TYPE of every function"
  (dec-ty-begin)
  (setq *dec-ty-ntouched* 0 *dec-ty-nroots* 0)
  (dec-ty-plain-objects 1 1)
  (dt-reset) (dm-reset)
  (dotimes (i 16384) (setf (aref *dec-ty-seen* i) 0))
  (loop for n of-type (unsigned-byte 32) from 1 to (tn-count)
        do (setf (tn-flags n) (logandc2 (tn-flags n) (logior +dec-tn-full+ +dec-tn-busy+))))
  (setq *dec-ty-nfill* 0 *dec-ty-final* 1)
  (dec-ty-make +dec-ty-void+ 0 0 0)
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (setf (df-type f) 0)
           (when (/= (aref *dec-ty-sig* f) 0) (dec-ty-func-type f) (dec-ty-fill)))
  (setq *dec-ty-mark* (tn-count) *dec-ty-cell-mark* (tc-count))
  nil)
