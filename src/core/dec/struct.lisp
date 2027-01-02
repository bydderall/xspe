;;;; struct.lisp - a function's blocks as C's statements: if, loops, switch, break, continue, return, or else goto.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEC-STRUCTURE), after DEC-FLOW and the types, -> the function's first statement (DS-).
;;;;
;;;; 1. DEC-SR-HOLD decides where each value is written: one without a variable is written inside its reader, if nothing
;;;;    between the two changes what it reads; any other is given a variable of its own.
;;;; 2. The graph is made smaller: a block that says nothing is passed over, and a block that only computes a condition
;;;;    is joined with the one before it by && or ||.
;;;; 3. The tree of dominators is written down. A block that one edge reaches is written at that edge. One that several
;;;;    reach (a merge) is written after the statement of its dominator, outside the loops that it is not in, and the
;;;;    edges to it fall out of that statement, break, continue, or are a goto. What a programmer writes twice, a short
;;;;    block that returns, is written at each edge.
;;;; 4. Every loop is endless at first; its first or last test makes it a while, a do or a for. ([YAKDAN15] refines its
;;;;    loops the same way, from an endless one.)
;;;;
;;;; Two statements more than table.lisp's: +DEC-ST-EDGE+, the variables of the phis at the end of an edge, and
;;;; +DEC-ST-VALUE+, one value by itself (the INIT and STEP of a for are statements: one of these two).

(in-package :core.dec)


(defconstant +dec-sr-end+ #xFFFFFFFF)  ; a place after every value of a block; as an edge: none
(defconstant +dec-sr-deep+ 200)        ; statements inside one another; a block deeper is reached by a goto
(defconstant +dec-sr-level+ 16)        ; operators inside one another in an expression
(defconstant +dec-sr-size+ 24)         ; values in one expression
(defconstant +dec-sr-short+ 3)         ; the statements of a block that may be written twice

;; what DEC-SR-HOLD finds of a value
(defconstant +dec-mk-stmt+ 1)    ; it is a statement of its block
(defconstant +dec-mk-taken+ 2)   ; the STEP or INIT of a for writes it, not its block
(defconstant +dec-mk-far+ 4)     ; written in another block
(defconstant +dec-mk-maybe+ 8)   ; written where it may not be evaluated
(defconstant +dec-mk-whole+ 16)  ; read by more than the addresses of loads and stores
(defconstant +dec-mk-own+ 32)    ; must have a variable
(define-dec-fl-array *dec-sr-mark* 65536 (unsigned-byte 8) "of a value: +DEC-MK-...+")
(define-dec-fl-array *dec-sr-uses* 65536 (unsigned-byte 32) "the operands and ends that name a value")
(define-dec-fl-array *dec-sr-pos* 65536 (unsigned-byte 32) "a value's place in its block")
(define-dec-fl-array *dec-sr-wp* 65536 (unsigned-byte 32) "the last place of its block where it is written")
(define-dec-fl-array *dec-sr-level* 65536 (unsigned-byte 8) "how deep in its expression")
(define-dec-fl-array *dec-sr-root* 65536 (unsigned-byte 32) "the value whose statement has it, 0: its block's end")
(define-dec-fl-array *dec-sr-size* 65536 (unsigned-byte 32) "the values written in that one's statement")
(define-dec-fl-array *dec-sr-defs* 8192 (unsigned-byte 32) "of a variable: the values that are it")

;; of a block
(define-dec-fl-array *dec-sr-stmts* 8192 (unsigned-byte 32) "the statements of its values")
(define-dec-fl-array *dec-sr-cond* 8192 (unsigned-byte 32) "the condition at its end")
(define-dec-fl-array *dec-sr-e0* 8192 (unsigned-byte 32) "its edge where the condition holds, or its only one")
(define-dec-fl-array *dec-sr-e1* 8192 (unsigned-byte 32) "its edge where it does not")
(define-dec-fl-array *dec-sr-conds* 8192 (unsigned-byte 8) "how many conditions are joined in it")
(define-dec-fl-array *dec-sr-live* 8192 (unsigned-byte 8) "1: it is still a block")
(define-dec-fl-array *dec-sr-in* 8192 (unsigned-byte 32) "the edges into it that do not go back to a loop's header")
(define-dec-fl-array *dec-sr-seen* 8192 (unsigned-byte 32) "the last edge of a switch to it")
(define-dec-fl-array *dec-sr-ret* 8192 (unsigned-byte 8) "1: it only returns something short")
(define-dec-fl-array *dec-sr-place* 8192 (unsigned-byte 32) "a merge: the block after whose statement it is written")
(define-dec-fl-array *dec-sr-kid* 8192 (unsigned-byte 32) "the first merge placed after the block's statement")
(define-dec-fl-array *dec-sr-sib* 8192 (unsigned-byte 32) "the next one placed there")
(define-dec-fl-array *dec-sr-main* 8192 (unsigned-byte 32) "of a header: the edge out of the loop that is its end")
(define-dec-fl-array *dec-sr-alone* 8192 (unsigned-byte 8) "1: no other edge goes where that one goes")
(define-dec-fl-array *dec-sr-after* 8192 (unsigned-byte 32) "of a header: the block where a break goes, 0: none")
(define-dec-fl-array *dec-sr-meet* 8192 (unsigned-byte 32) "of a switch: the block where a case's break goes, 0: none")
(define-dec-fl-array *dec-sr-latch* 8192 (unsigned-byte 32) "of a header: where a continue may go too, 0: none")
(define-dec-fl-array *dec-sr-emits* 8192 (unsigned-byte 32) "how often it is written")
(define-dec-fl-array *dec-sr-done* 8192 (unsigned-byte 8) "1: it is written in its own place, not only twice")
(define-dec-fl-array *dec-sr-reach* 8192 (unsigned-byte 32) "the statements that go to it")
(define-dec-fl-array *dec-sr-gotos* 8192 (unsigned-byte 32) "those of them that need its label")

;; where a statement is: what its break and its continue mean
(declaim (type (unsigned-byte 32) *dec-sr-brk* *dec-sr-cont* *dec-sr-contt* *dec-sr-solo* *dec-sr-top*))
(defparameter *dec-sr-brk* 0 "the block where a break goes")
(defparameter *dec-sr-cont* 0 "the header where a continue goes")
(defparameter *dec-sr-contt* 0 "the latch where it goes if the loop is a for or a do")
(defparameter *dec-sr-solo* #xFFFFFFFF "the edge that is a break and whose own code is after the loop")
(defparameter *dec-sr-top* 0 "the cells of *DEC-SR-CHUNK* in use")
(define-dec-fl-array *dec-sr-chunk* 16384 (unsigned-byte 32) "the blocks written in the switches open")

;;; ---- where each value is written --------------------------------------------------------------------------------

(defun dec-sr-var (v)
  "a new variable for V"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dx-alloc)))
    (declare (type (unsigned-byte 32) x))
    (when (/= x 0)
      (setf (dx-kind x) +dec-var-local+ (dx-index x) 0 (dx-size x) (ash (+ (dv-width v) 7) -3) (dx-type x) (dv-type v)
            (dx-name x) 0 (dx-role x) 0 (dx-score x) 0 (aref *dec-sr-defs* x) 1))
    (setf (dv-var v) x))
  nil)

(defun dec-sr-param (v)
  "the parameter of the argument V, made if no variable is it"
  (declare (type (unsigned-byte 32) v))
  (let ((n (logand (dv-imm v) #xFFFFFFFF)) (found 0))
    (declare (type (unsigned-byte 32) n found))
    (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
          do (when (and (= (dx-kind x) +dec-var-param+) (= (dx-index x) n)) (setq found x) (return)))
    (cond ((/= found 0) (when (= (dv-var v) 0) (setf (dv-var v) found)))
          (t (when (= (dv-var v) 0) (dec-sr-var v))
             (setf (dx-kind (dv-var v)) +dec-var-param+ (dx-index (dv-var v)) n))))
  nil)

(defun dec-sr-use (x b)
  "an operand X of a value, or of the end, of block B"
  (declare (type (unsigned-byte 32) x b))
  (when (/= x 0)
    (incf (aref *dec-sr-uses* x))
    (when (and (/= (dv-block x) 0) (/= (dv-block x) b))
      (setf (aref *dec-sr-mark* x) (logior (aref *dec-sr-mark* x) +dec-mk-far+))))
  nil)

(defun dec-sr-note (x bit)
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) bit))
  (setf (aref *dec-sr-mark* x) (logior (aref *dec-sr-mark* x) bit))
  nil)

(defmacro dec-sr-marked (v bit) `(logtest (aref *dec-sr-mark* ,v) ,bit))

(defmacro dec-sr-op-in (op &rest names)
  "is OP one of the operations NAMES?"
  `(or ,@(loop for n in names collect `(= ,op (dop ,n)))))

(defun dec-sr-free-p (v)
  "is V the same wherever it is written, and short?"
  (declare (type (unsigned-byte 32) v))
  (dec-sr-op-in (dv-op v) const undef addr stack clobber))

(defun dec-sr-count-uses ()
  "the uses, places and marks of every value of the blocks that are reached; the variables' values"
  (loop for v of-type (unsigned-byte 32) from 0 to (dv-count)
        do (setf (aref *dec-sr-mark* v) 0 (aref *dec-sr-uses* v) 0 (aref *dec-sr-wp* v) 0 (aref *dec-sr-level* v) 0
                 (aref *dec-sr-root* v) 0 (aref *dec-sr-size* v) 0 (aref *dec-sr-pos* v) 0))
  (loop for x of-type (unsigned-byte 32) from 0 to (dx-count) do (setf (aref *dec-sr-defs* x) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (/= (db-order b) 0)
             (let ((v (db-first b)) (i 1))
               (declare (type (unsigned-byte 32) v i))
               (loop
                 (when (= v 0) (return))
                 (setf (aref *dec-sr-pos* v) i)
                 (when (/= (dv-var v) 0) (incf (aref *dec-sr-defs* (dv-var v))))
                 (let ((op (dv-op v)))
                   (declare (type (unsigned-byte 8) op))
                   (when (and (= op (dop call)) (/= (dv-a v) 0))
                     (dec-sr-use (dv-a v) b)
                     (dec-sr-note (dv-a v) +dec-mk-whole+))
                   (dotimes (k (dec-nargs v))
                     (let ((x (dec-arg v k)))
                       (declare (type (unsigned-byte 32) x))
                       (if (= op (dop phi))
                           (let ((p (de-from (+ (db-preds b) k))))
                             (declare (type (unsigned-byte 32) p))
                             (when (/= (db-order p) 0)
                               (dec-sr-use x p)
                               (setf (aref *dec-sr-wp* x) +dec-sr-end+)))
                           (dec-sr-use x b))
                       (unless (and (= k 0) (dec-sr-op-in op load store)) (dec-sr-note x +dec-mk-whole+)))))
                 (setq i (1+ i) v (dv-next v))))
             (when (/= (db-cond b) 0)
               (dec-sr-use (db-cond b) b)
               (dec-sr-note (db-cond b) +dec-mk-whole+)
               (setf (aref *dec-sr-wp* (db-cond b)) +dec-sr-end+))))
  nil)

(defun dec-sr-operand (v k)
  "what V reads: operand K, and after the operands a call's target. 0: no more"
  (declare (type (unsigned-byte 32) v k))
  (let ((n (dec-nargs v)))
    (declare (type (unsigned-byte 32) n))
    (cond ((< k n) (dec-arg v k))
          ((and (= k n) (= (dv-op v) (dop call))) (dv-a v))
          (t 0))))

(defun dec-sr-nreads (v)
  "how many things V reads (DEC-SR-OPERAND)"
  (declare (type (unsigned-byte 32) v))
  (+ (dec-nargs v) (if (= (dv-op v) (dop call)) 1 0)))

(defun dec-sr-still-p (v)
  "does V, written at its place *DEC-SR-WP*, or in another block, have the value it has where it is computed?"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (far (dec-sr-marked v +dec-mk-far+)) (effect (dec-op-effect-p op)) (still t)
         (n (dec-sr-nreads v)) (wp (aref *dec-sr-wp* v)))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) n wp))
    (if far
        ;; in another block: nothing of memory, and only variables that are one value
        (progn
          (when effect (setq still nil))
          (dotimes (k n)
            (let ((x (dv-var (dec-sr-operand v k))))
              (declare (type (unsigned-byte 32) x))
              (when (and (/= x 0) (> (aref *dec-sr-defs* x) 1)) (setq still nil)))))
        (let ((d (dv-next v)))
          (declare (type (unsigned-byte 32) d))
          (loop
            (when (or (= d 0) (>= (aref *dec-sr-pos* d) wp) (not still)) (return))
            (let ((other (dv-op d)))
              (declare (type (unsigned-byte 8) other))
              (when (and effect (dec-op-effect-p other) (not (and (= op (dop load)) (= other (dop load)))))
                (setq still nil))
              (when (/= (dv-var d) 0)
                (dotimes (k n)
                  (when (= (dv-var (dec-sr-operand v k)) (dv-var d)) (setq still nil)))))
            (setq d (dv-next d)))))
    still))

(defun dec-sr-inside-p (v)
  "is V, which has no variable, written inside its reader?"
  (declare (type (unsigned-byte 32) v))
  (let ((op (dv-op v)) (uses (aref *dec-sr-uses* v)))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) uses))
    (cond ((dec-sr-free-p v) t)
          ((or (dec-sr-op-in op phi entry arg) (dec-sr-marked v +dec-mk-own+)) nil)
          ((or (>= (aref *dec-sr-level* v) +dec-sr-level+)
               (>= (aref *dec-sr-size* (aref *dec-sr-root* v)) +dec-sr-size+))
           nil)
          ;; a call's second result: the call's own statement, if that is all of it
          ((and (= op (dop result)) (or (> (aref *dec-sr-uses* (dv-a v)) 1) (/= (dv-var (dv-a v)) 0))) nil)
          ((and (dec-sr-op-in op call opaque) (dec-sr-marked v +dec-mk-maybe+)) nil)
          ((= uses 1) (dec-sr-still-p v))
          ;; the address of a field is written at each access, and so is a copy
          ((and (not (dec-sr-marked v +dec-mk-whole+)) (= op (dop add)) (dec-const-p (dv-b v))) (dec-sr-still-p v))
          (t nil))))

(defun dec-sr-hold-value (v b)
  "where V, a value of block B whose readers are done, is written; what that says of its operands"
  (declare (type (unsigned-byte 32) v b))
  (let ((op (dv-op v)) (uses (aref *dec-sr-uses* v)) (inside nil))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) uses))
    (when (= op (dop arg)) (dec-sr-param v))
    ;; nothing reads it: it reads nothing either
    (when (and (= uses 0) (not (dec-op-effect-p op)))
      (dotimes (k (dec-nargs v))
        (let ((x (dec-arg v k)))
          (declare (type (unsigned-byte 32) x))
          (when (and (/= x 0) (> (aref *dec-sr-uses* x) 0)
                     (or (/= op (dop phi)) (/= (db-order (de-from (+ (db-preds b) k))) 0)))
            (decf (aref *dec-sr-uses* x)))))
      (return-from dec-sr-hold-value nil))
    (when (and (= (dv-var v) 0) (> uses 0))
      (setq inside (dec-sr-inside-p v))
      (unless inside (dec-sr-var v)))
    (when (and (not inside)
               (not (dec-sr-op-in op phi arg entry undef clobber))
               (not (and (= op (dop stack)) (= (dx-kind (dv-var v)) +dec-var-stack+))))
      (dec-sr-note v +dec-mk-stmt+)
      (incf (aref *dec-sr-stmts* b)))
    (when (/= op (dop phi))
      (let* ((far (and inside (dec-sr-marked v +dec-mk-far+)))
             (maybe (and inside (or (dec-sr-marked v +dec-mk-maybe+) (dec-sr-op-in op select land lor))))
             (root (if inside (aref *dec-sr-root* v) v))
             (level (if inside (1+ (aref *dec-sr-level* v)) 0))
             (at (if inside (aref *dec-sr-wp* v) (aref *dec-sr-pos* v))))
        (declare (type (unsigned-byte 32) root at) (type (unsigned-byte 8) level))
        (when (and (not inside) (dec-sr-op-in op select land lor)) (setq maybe t))
        (dotimes (k (dec-sr-nreads v))
          (let ((x (dec-sr-operand v k)))
            (declare (type (unsigned-byte 32) x))
            (when (/= x 0)
              (setf (aref *dec-sr-wp* x) (max at (aref *dec-sr-wp* x))
                    (aref *dec-sr-level* x) (max level (aref *dec-sr-level* x))
                    (aref *dec-sr-root* x) root)
              (incf (aref *dec-sr-size* root))
              (when far (dec-sr-note x +dec-mk-far+))
              (when maybe (dec-sr-note x +dec-mk-maybe+))
              ;; written more than once: what it reads is not computed again
              (when (and inside (> uses 1) (= (dv-var x) 0) (not (dec-sr-free-p x))) (dec-sr-note x +dec-mk-own+))))))))
  nil)

(defun dec-sr-hold ()
  "each value's variable, or 0 where it is written inside its reader, and the statements of each block"
  (dec-sr-count-uses)
  (loop for o of-type (unsigned-byte 32) from (db-count) downto 1
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (when (and (/= b 0) (<= b (db-count)) (= (db-order b) o))
               (setf (aref *dec-sr-stmts* b) 0 (aref *dec-sr-size* 0) 0)
               (let ((v (db-last b)))
                 (declare (type (unsigned-byte 32) v))
                 (loop (when (= v 0) (return))
                       (dec-sr-hold-value v b)
                       (setq v (dv-prev v)))))))
  nil)

(defun dec-stmt-value-p (v)
  "is V written by its block's statement?"
  (declare (type (unsigned-byte 32) v))
  (and (dec-sr-marked v +dec-mk-stmt+) (not (dec-sr-marked v +dec-mk-taken+))))

(defun dec-sr-effect-p (v depth)
  "does the expression of V have a call or a load in it?"
  (declare (type (unsigned-byte 32) v depth))
  (let ((found nil))
    (cond ((or (= v 0) (/= (dv-var v) 0) (> depth 32)) nil)
          ((dec-op-effect-p (dv-op v)) t)
          (t (dotimes (k (dec-nargs v))
               (when (dec-sr-effect-p (dec-arg v k) (1+ depth)) (setq found t)))
             found))))

(defun dec-sr-has-var-p (v x depth)
  "does the expression of V read the variable X?"
  (declare (type (unsigned-byte 32) v x depth))
  (let ((found nil))
    (cond ((or (= v 0) (> depth 32)) nil)
          ((/= (dv-var v) 0) (= (dv-var v) x))
          ((= (dv-op v) (dop phi)) nil)
          (t (dotimes (k (dec-sr-nreads v))
               (when (dec-sr-has-var-p (dec-sr-operand v k) x (1+ depth)) (setq found t)))
             found))))

;;; ---- edges --------------------------------------------------------------------------------------------------------

;; an edge: the block it comes from and its number there (DEC-SUCC)
(defmacro dec-sr-edge (b k) `(logior (ash ,b 14) ,k))
(defmacro dec-sr-from (e) `(ash ,e -14))

(defun dec-sr-to (e)
  (declare (type (unsigned-byte 32) e))
  (dec-succ (dec-sr-from e) (logand e 16383)))

(defun dec-sr-cell (e)
  "which operand of its target's phis is the edge E's"
  (declare (type (unsigned-byte 32) e))
  (let* ((b (dec-sr-from e)) (k (logand e 16383)) (to (dec-succ b k)) (skip 0))
    (declare (type (unsigned-byte 32) b k to skip))
    (when (= (db-end b) +dec-end-if+) (when (and (= k 1) (= (db-s0 b) to)) (setq skip 1)))
    (when (= (db-end b) +dec-end-switch+)
      (dotimes (j k) (when (= (dec-succ b j) to) (setq skip (1+ skip)))))
    (dotimes (j (db-npreds to) 0)
      (when (= (de-from (+ (db-preds to) j)) b) ; this block's edges are beside one another
        (return (+ j skip))))))

(defun dec-sr-copy-p (phi x)
  "must the variable of PHI be set to X?"
  (declare (type (unsigned-byte 32) phi x))
  (and (/= (dv-var phi) 0) (> (aref *dec-sr-uses* phi) 0) (/= (dv-var phi) (dv-var x))
       (not (dec-sr-op-in (dv-op x) undef clobber none))))

(defun dec-sr-copies (e)
  "how many variables are set on the edge E"
  (declare (type (unsigned-byte 32) e))
  (let ((v (db-first (dec-sr-to e))) (cell 0) (n 0))
    (declare (type (unsigned-byte 32) v cell n))
    (when (and (/= v 0) (= (dv-op v) (dop phi)))
      (setq cell (dec-sr-cell e))
      (loop
        (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
        (when (dec-sr-copy-p v (dec-arg v cell)) (setq n (1+ n)))
        (setq v (dv-next v))))
    n))

(defun dec-sr-same-copies-p (e f)
  "do the edges E and F, of one target, set the same variables to the same?"
  (declare (type (unsigned-byte 32) e f))
  (let ((v (db-first (dec-sr-to e))) (i 0) (j 0) (same t))
    (declare (type (unsigned-byte 32) v i j))
    (when (and (/= v 0) (= (dv-op v) (dop phi)))
      (setq i (dec-sr-cell e) j (dec-sr-cell f))
      (loop
        (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
        (let ((x (dec-arg v i)) (y (dec-arg v j)))
          (declare (type (unsigned-byte 32) x y))
          (unless (or (= x y)
                      (and (not (dec-sr-copy-p v x)) (not (dec-sr-copy-p v y)))
                      (and (dec-const-p x) (dec-const-p y) (= (dv-imm x) (dv-imm y)))
                      (and (/= (dv-var x) 0) (= (dv-var x) (dv-var y))))
            (setq same nil)))
        (setq v (dv-next v))))
    same))

(defun dec-sr-thread (e)
  "the edge that E is once the blocks that say nothing are passed over"
  (declare (type (unsigned-byte 32) e))
  (let ((x e))
    (declare (type (unsigned-byte 32) x))
    (dotimes (i 64 x)
      (let* ((to (dec-sr-to x)) (y (dec-sr-edge to 0)))
        (declare (type (unsigned-byte 32) to y))
        (if (and (= (db-end to) +dec-end-goto+) (= (aref *dec-sr-stmts* to) 0) (/= (db-head to) to)
                 (/= to 1) (= (dec-sr-copies x) 0)
                 (or (= (db-npreds to) 1) (= (dec-sr-copies y) 0)))
            (setq x y)
            (return x))))))

(defun dec-sr-outs (b)
  (declare (type (unsigned-byte 32) b))
  (dec-nsuccs b))

(defun dec-sr-out (b k)
  "edge K of block B, now"
  (declare (type (unsigned-byte 32) b k))
  (cond ((= (db-end b) +dec-end-switch+) (dec-sr-thread (dec-sr-edge b k)))
        ((= k 0) (aref *dec-sr-e0* b))
        (t (aref *dec-sr-e1* b))))

(defmacro dec-sr-back-p (b to)
  "does an edge from B to TO go back to the header of a loop that B is in?"
  `(and (<= (db-order ,to) (db-order ,b)) (dec-in-loop-p ,b ,to)))

(defun dec-sr-count-edges (n)
  "*DEC-SR-LIVE* and *DEC-SR-IN* of the N blocks"
  (declare (type (unsigned-byte 32) n))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (setf (aref *dec-sr-live* b) 0 (aref *dec-sr-in* b) 0 (aref *dec-sr-seen* b) 0))
  (setf (aref *dec-sr-live* 1) 1)
  (loop for o of-type (unsigned-byte 32) from 1 to n
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (when (= (aref *dec-sr-live* b) 1)
               (dotimes (k (dec-sr-outs b))
                 (let* ((e (dec-sr-out b k)) (to (dec-sr-to e)) (seen (aref *dec-sr-seen* to)))
                   (declare (type (unsigned-byte 32) e to seen))
                   (setf (aref *dec-sr-live* to) 1)
                   (unless (dec-sr-back-p b to)
                     ;; the cases of a switch that go to one block are one edge
                     (unless (and (= (db-end b) +dec-end-switch+) (/= seen 0) (= (ash seen -14) b)
                                  (dec-sr-same-copies-p (dec-sr-out b (logand seen 16383)) e))
                       (incf (aref *dec-sr-in* to)))
                     (setf (aref *dec-sr-seen* to) (dec-sr-edge b k))))))))
  nil)

;;; ---- conditions of several blocks ----------------------------------------------------------------------------------

(defun dec-sr-join-p (b y)
  "may the condition of block Y be part of that of B, whose edge goes to it?"
  (declare (type (unsigned-byte 32) b y))
  (and (/= b y) (= (db-end y) +dec-end-if+) (= (aref *dec-sr-in* y) 1) (= (aref *dec-sr-stmts* y) 0) (/= (db-head y) y)
       (> (db-order y) (db-order b)) (not (logtest (db-flags y) +dec-blk-irreducible+))
       (<= (+ (aref *dec-sr-conds* b) (aref *dec-sr-conds* y)) 12)))

(defun dec-sr-shared-p (e f)
  "do the edges E and F do the same?"
  (declare (type (unsigned-byte 32) e f))
  (and (= (dec-sr-to e) (dec-sr-to f)) (dec-sr-same-copies-p e f)))

(defun dec-sr-join (b)
  "the condition of B with that of a block after it -> was there one?"
  (declare (type (unsigned-byte 32) b))
  (let* ((e0 (aref *dec-sr-e0* b)) (e1 (aref *dec-sr-e1* b)) (p (dec-sr-to e0)) (q (dec-sr-to e1))
         (c (aref *dec-sr-cond* b)) (y 0) (op (dop lor)) (shared e0) (n0 e0) (n1 e1) (d 0) (done nil))
    (declare (type (unsigned-byte 32) e0 e1 p q c y shared n0 n1 d) (type (unsigned-byte 8) op))
    (cond ((= p q) nil)
          ((and (dec-sr-join-p b q) (= (dec-sr-copies e1) 0)) (setq y q))
          ((and (dec-sr-join-p b p) (= (dec-sr-copies e0) 0)) (setq y p op (dop land) shared e1)))
    (dotimes (try 2)
      (when (and (/= y 0) (not done))
        (let ((y0 (aref *dec-sr-e0* y)) (y1 (aref *dec-sr-e1* y)))
          (declare (type (unsigned-byte 32) y0 y1))
          (setq d (aref *dec-sr-cond* y))
          ;; B's edge that does not go to Y, and one of Y's, are one: Y's other edge is the other
          (cond ((dec-sr-shared-p shared (if (= op (dop lor)) y0 y1))
                 (setq done t)
                 (if (= op (dop lor)) (setq n1 y1) (setq n0 y0)))
                ((dec-sr-shared-p shared (if (= op (dop lor)) y1 y0))
                 (setq done t d (dec-new-value (dop lnot) 1 d 0 0 0))
                 (if (= op (dop lor)) (setq n1 y0) (setq n0 y1)))
                ((and (= try 0) (= op (dop lor)) (dec-sr-join-p b p) (= (dec-sr-copies e0) 0))
                 (setq y p op (dop land) shared e1))
                (t (setq y 0))))))
    (when done
      (let ((to (dec-sr-to shared)))
        (declare (type (unsigned-byte 32) to))
        (unless (dec-sr-back-p b to) (decf (aref *dec-sr-in* to))))
      (setf (aref *dec-sr-cond* b) (dec-new-value op 1 c d 0 0)
            (aref *dec-sr-e0* b) n0 (aref *dec-sr-e1* b) n1
            (aref *dec-sr-conds* b) (+ (aref *dec-sr-conds* b) (aref *dec-sr-conds* y))
            (aref *dec-sr-live* y) 0))
    done))

;;; ---- where each merge is written, and what each loop ends with -----------------------------------------------------

(defun dec-sr-dom (b)
  "the nearest block that dominates B and is still one"
  (declare (type (unsigned-byte 32) b))
  (let ((d (db-idom b)))
    (declare (type (unsigned-byte 32) d))
    (loop (when (or (= d 0) (= (aref *dec-sr-live* d) 1)) (return d)) (setq d (db-idom d)))))

(defun dec-sr-postdom (b)
  (declare (type (unsigned-byte 32) b))
  (let ((d (db-ipdom b)))
    (declare (type (unsigned-byte 32) d))
    (loop (when (or (= d 0) (= (aref *dec-sr-live* d) 1)) (return d)) (setq d (db-ipdom d)))))

(defun dec-sr-short-return (b)
  "1: B only returns: nothing, a phi of its own, or something that is one word"
  (declare (type (unsigned-byte 32) b))
  (let ((c (db-cond b)))
    (declare (type (unsigned-byte 32) c))
    (if (and (= (db-end b) +dec-end-return+) (= (aref *dec-sr-stmts* b) 0)
             (or (= c 0) (/= (dv-var c) 0) (dec-sr-op-in (dv-op c) const addr)))
        1 0)))

(defun dec-sr-return-p (e)
  "is E a return of a value that only E gives?"
  (declare (type (unsigned-byte 32) e))
  (and (= (aref *dec-sr-ret* (dec-sr-to e)) 1) (> (dec-sr-copies e) 0)))

(defun dec-sr-goes-p (to f)
  "does TO always lead to F, soon?"
  (declare (type (unsigned-byte 32) to f))
  (let ((x to))
    (declare (type (unsigned-byte 32) x))
    (dotimes (i 4 nil)
      (when (= x f) (return t))
      (when (= x 0) (return nil))
      (setq x (dec-sr-postdom x)))))

(defun dec-sr-exits-to (h f n)
  "the edges out of the loop of H that lead to F"
  (declare (type (unsigned-byte 32) h f n))
  (let ((count 0))
    (declare (type (unsigned-byte 32) count))
    (loop for o of-type (unsigned-byte 32) from (db-order h) to n
          do (let ((b (aref *dec-fl-rpo* o)))
               (declare (type (unsigned-byte 32) b))
               (when (and (= (aref *dec-sr-live* b) 1) (dec-in-loop-p b h))
                 (dotimes (k (dec-sr-outs b))
                   (let* ((e (dec-sr-out b k)) (to (dec-sr-to e)))
                     (declare (type (unsigned-byte 32) e to))
                     (when (and (not (dec-in-loop-p to h)) (not (dec-sr-return-p e)) (dec-sr-goes-p to f))
                       (setq count (1+ count))))))))
    count))

(defun dec-sr-loop-end (h n)
  "the loop of H: the edge that ends it, where that goes, its latch"
  (declare (type (unsigned-byte 32) h n))
  (let ((main +dec-sr-end+) (rank 0) (latch 0) (latches 0))
    (declare (type (unsigned-byte 32) main latch latches) (type (unsigned-byte 8) rank))
    (loop for o of-type (unsigned-byte 32) from (db-order h) to n
          do (let ((b (aref *dec-fl-rpo* o)))
               (declare (type (unsigned-byte 32) b))
               (when (and (= (aref *dec-sr-live* b) 1) (dec-in-loop-p b h))
                 (let ((back nil) (out +dec-sr-end+))
                   (declare (type (unsigned-byte 32) out))
                   (dotimes (k (dec-sr-outs b))
                     (let* ((e (dec-sr-out b k)) (to (dec-sr-to e)))
                       (declare (type (unsigned-byte 32) e to))
                       (cond ((= to h) (setq back t))
                             ((not (dec-in-loop-p to h)) (setq out e)))))
                   (when back (setq latch b latches (1+ latches)))
                   (when (/= out +dec-sr-end+)
                     (let ((r (cond ((/= (db-end b) +dec-end-if+) 1)
                                    ((and (= b h) (= (aref *dec-sr-stmts* b) 0)) 5) ; a while
                                    (back 4)                                       ; a do
                                    ((dec-sr-return-p out) 2)
                                    (t 3))))
                       (declare (type (unsigned-byte 8) r))
                       (when (> r rank) (setq rank r main out))))))))
    (setf (aref *dec-sr-main* h) main (aref *dec-sr-alone* h) 0 (aref *dec-sr-after* h) 0
          (aref *dec-sr-latch* h) 0)
    ;; a continue may go to the one block that goes back, where that is the last step or the test
    (when (and (= latches 1) (/= latch h) (>= (aref *dec-sr-in* latch) 2)
               (or (= (db-end latch) +dec-end-goto+)
                   (and (= (db-end latch) +dec-end-if+) (= (aref *dec-sr-stmts* latch) 0))))
      (setf (aref *dec-sr-latch* h) latch))
    (when (/= main +dec-sr-end+)
      (let* ((to (dec-sr-to main)) (f to))
        (declare (type (unsigned-byte 32) to f))
        ;; what follows is small and only this edge's, and the other edges go past it: it is written at the edge
        (when (and (not (dec-sr-return-p main)) (= (aref *dec-sr-in* to) 1) (/= (db-head to) to)
                   (= (db-end to) +dec-end-goto+) (<= (aref *dec-sr-stmts* to) (+ 1 +dec-sr-short+)))
          (let ((d (dec-sr-to (aref *dec-sr-e0* to))))
            (declare (type (unsigned-byte 32) d))
            (when (and (not (dec-in-loop-p d h)) (> (dec-sr-exits-to h d n) 1)) (setq f d))))
        (if (and (= f to) (or (dec-sr-return-p main) (= (aref *dec-sr-in* to) 1)))
            (setf (aref *dec-sr-alone* h) 1)
            (setf (aref *dec-sr-after* h) f)))))
  nil)

(defun dec-sr-merge-p (b)
  "is B reached by more than one edge, or written after its loop whatever reaches it?"
  (declare (type (unsigned-byte 32) b))
  (or (> (aref *dec-sr-in* b) 1) (logtest (db-flags b) +dec-blk-irreducible+)))

(defun dec-sr-put-merge (b)
  "*DEC-SR-PLACE* of the merge B, before the merges already placed there, which are later in the order"
  (declare (type (unsigned-byte 32) b))
  (let* ((d (dec-sr-dom b)) (place d) (h (db-head d)))
    (declare (type (unsigned-byte 32) d place h))
    (loop (when (= h 0) (return))
          (unless (dec-in-loop-p b h) (setq place h))
          (setq h (aref *dec-loop-outer* h)))
    (setf (aref *dec-sr-place* b) place (aref *dec-sr-sib* b) (aref *dec-sr-kid* place) (aref *dec-sr-kid* place) b))
  nil)

(defun dec-sr-first (h b)
  "B the first of the merges placed after H"
  (declare (type (unsigned-byte 32) h b))
  (let ((x (aref *dec-sr-kid* h)))
    (declare (type (unsigned-byte 32) x))
    (when (and (/= x b) (/= x 0))
      (loop (when (= (aref *dec-sr-sib* x) b) (return)) (setq x (aref *dec-sr-sib* x)))
      (setf (aref *dec-sr-sib* x) (aref *dec-sr-sib* b)
            (aref *dec-sr-sib* b) (aref *dec-sr-kid* h)
            (aref *dec-sr-kid* h) b)))
  nil)

(defun dec-sr-ways-to (f b kid)
  "the blocks after B, but KID, that have an edge to F"
  (declare (type (unsigned-byte 32) f b kid))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (k (db-npreds f) n)
      (let ((p (de-from (+ (db-preds f) k))))
        (declare (type (unsigned-byte 32) p))
        (when (and (> (db-order p) (db-order b)) (/= p kid)) (setq n (1+ n)))))))

(defun dec-sr-switch-end (b)
  "where the cases of B's switch meet: its post-dominator; where that is none, or the header of the loop around it, or
   out of that loop, the merge that most edges reach and no case is, if more than go past it"
  (declare (type (unsigned-byte 32) b))
  (let ((f (dec-sr-postdom b)) (x (aref *dec-sr-kid* b)) (kid 0))
    (declare (type (unsigned-byte 32) f x kid))
    (when (or (= f 0) (<= (db-order f) (db-order b)) (and (/= (db-head b) 0) (not (dec-in-loop-p f (db-head b)))))
      (loop
        (when (= x 0) (return))
        (when (and (/= (ash (aref *dec-sr-seen* x) -14) b) (not (and (= (db-head b) b) (not (dec-in-loop-p x b))))
                   (or (= kid 0) (> (aref *dec-sr-in* x) (aref *dec-sr-in* kid))))
          (setq kid x))
        (setq x (aref *dec-sr-sib* x)))
      (when (and (/= kid 0) (or (= f 0) (> (aref *dec-sr-in* kid) (dec-sr-ways-to f b kid)))) (setq f kid)))
    (setf (aref *dec-sr-meet* b) f))
  nil)

(defun dec-sr-prepare (n)
  "the N blocks' edges, conditions, merges and loops"
  (declare (type (unsigned-byte 32) n))
  (loop for b of-type (unsigned-byte 32) from 0 to (db-count)
        do (setf (aref *dec-sr-kid* b) 0 (aref *dec-sr-sib* b) 0 (aref *dec-sr-place* b) 0 (aref *dec-sr-emits* b) 0
                 (aref *dec-sr-reach* b) 0 (aref *dec-sr-gotos* b) 0 (aref *dec-sr-after* b) 0
                 (aref *dec-sr-meet* b) 0 (aref *dec-sr-done* b) 0 (aref *dec-sr-conds* b) 1
                 (aref *dec-sr-latch* b) 0 (aref *dec-sr-alone* b) 0
                 (aref *dec-sr-main* b) +dec-sr-end+))
  (loop for o of-type (unsigned-byte 32) from 1 to n
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (setf (aref *dec-sr-cond* b) (db-cond b) (aref *dec-sr-e0* b) 0 (aref *dec-sr-e1* b) 0
                   (aref *dec-sr-ret* b) (dec-sr-short-return b))
             (when (or (= (db-end b) +dec-end-goto+) (= (db-end b) +dec-end-if+))
               (setf (aref *dec-sr-e0* b) (dec-sr-thread (dec-sr-edge b 0))))
             (when (= (db-end b) +dec-end-if+)
               (setf (aref *dec-sr-e1* b) (dec-sr-thread (dec-sr-edge b 1))))))
  (dec-sr-count-edges n)
  (loop for o of-type (unsigned-byte 32) from n downto 1
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (when (and (= (aref *dec-sr-live* b) 1) (= (db-end b) +dec-end-if+))
               (loop (unless (dec-sr-join b) (return))))))
  (loop for o of-type (unsigned-byte 32) from 1 to n
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (when (and (= (db-head b) b) (= (aref *dec-sr-live* b) 1)) (dec-sr-loop-end b n))))
  (loop for o of-type (unsigned-byte 32) from n downto 2
        do (let ((b (aref *dec-fl-rpo* o)))
             (declare (type (unsigned-byte 32) b))
             (when (and (= (aref *dec-sr-live* b) 1) (dec-sr-merge-p b)) (dec-sr-put-merge b))))
  (loop for o of-type (unsigned-byte 32) from 1 to n
        do (let* ((b (aref *dec-fl-rpo* o)) (f (aref *dec-sr-after* b)))
             (declare (type (unsigned-byte 32) b f))
             (when (= (aref *dec-sr-live* b) 1)
               (when (and (/= f 0) (= (aref *dec-sr-place* f) b)) (dec-sr-first b f))
               (when (= (db-end b) +dec-end-switch+) (dec-sr-switch-end b)))))
  nil)

;;; ---- statements ----------------------------------------------------------------------------------------------------

(defun dec-sr-new (kind)
  (declare (type (unsigned-byte 8) kind))
  (let ((s (ds-alloc)))
    (declare (type (unsigned-byte 32) s))
    (when (/= s 0)
      (setf (ds-kind s) kind (ds-invert s) 0 (ds-block s) 0 (ds-cond s) 0 (ds-value s) 0 (ds-init s) 0 (ds-step s) 0
            (ds-body s) 0 (ds-else s) 0 (ds-next s) 0))
    s))

(defun dec-sr-new-at (kind b)
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) b))
  (let ((s (dec-sr-new kind)))
    (declare (type (unsigned-byte 32) s))
    (when (/= s 0) (setf (ds-block s) b))
    s))

(defun dec-sr-last (s)
  "the last statement of the list S"
  (declare (type (unsigned-byte 32) s))
  (let ((x s))
    (declare (type (unsigned-byte 32) x))
    (loop (when (or (= x 0) (= (ds-next x) 0)) (return x)) (setq x (ds-next x)))))

(defun dec-sr-cat (a b)
  "the list A, then B"
  (declare (type (unsigned-byte 32) a b))
  (cond ((= a 0) b)
        (t (setf (ds-next (dec-sr-last a)) b) a)))

(defun dec-sr-set (e)
  "the statement that sets the variables of the edge E, 0: there are none"
  (declare (type (unsigned-byte 32) e))
  (if (= (dec-sr-copies e) 0)
      0
      (let ((s (dec-sr-new +dec-st-edge+)))
        (declare (type (unsigned-byte 32) s))
        (when (/= s 0) (setf (ds-value s) e))
        s)))

(defun dec-sr-return (e)
  "what the short return at the end of E gives back, as a return at the edge"
  (declare (type (unsigned-byte 32) e))
  (let* ((to (dec-sr-to e)) (c (db-cond to)) (s (dec-sr-new +dec-st-return+)))
    (declare (type (unsigned-byte 32) to c s))
    (when (/= s 0)
      (setf (ds-block s) to
            (ds-cond s) (if (and (/= c 0) (= (dv-op c) (dop phi)) (= (dv-block c) to)) (dec-arg c (dec-sr-cell e)) c)))
    s))

(defun dec-sr-goto (to)
  (declare (type (unsigned-byte 32) to))
  (incf (aref *dec-sr-reach* to))
  (incf (aref *dec-sr-gotos* to))
  (dec-sr-new-at +dec-st-goto+ to))

(defun dec-sr-twice-p (b)
  "is B so short that it is written twice sooner than gone to?"
  (declare (type (unsigned-byte 32) b))
  (and (<= (aref *dec-sr-stmts* b) +dec-sr-short+) (/= (db-head b) b)
       (or (= (db-end b) +dec-end-return+) (= (db-end b) +dec-end-never+)
           (and (= (db-end b) +dec-end-goto+) (/= (dec-sr-dom (dec-sr-to (aref *dec-sr-e0* b))) b)
                ;; a goto further on gains nothing
                (= (aref *dec-sr-ret* (dec-sr-to (aref *dec-sr-e0* b))) 1)))))

(defun dec-sr-inline-p (e)
  "is the target of E written at E?"
  (declare (type (unsigned-byte 32) e))
  (let ((to (dec-sr-to e)))
    (declare (type (unsigned-byte 32) to))
    (and (not (dec-sr-merge-p to)) (= (aref *dec-sr-done* to) 0) (> (db-order to) (db-order (dec-sr-from e))))))

(defmacro dec-sr-falls-p (e to next)
  "does E go on with NEXT, without a word?"
  `(and (= ,to ,next) (not (dec-sr-return-p ,e))))

(defun dec-sr-branch (e next depth)
  "the statements of the edge E, where the control then falls into NEXT (0: nowhere)"
  (declare (type (unsigned-byte 32) e next depth))
  (let ((to (dec-sr-to e)))
    (declare (type (unsigned-byte 32) to))
    (cond ((= e *dec-sr-solo*) (dec-sr-new +dec-st-break+))
          ((dec-sr-falls-p e to next)
           (incf (aref *dec-sr-reach* to))
           (dec-sr-set e))
          ((dec-sr-return-p e) (dec-sr-return e))
          ((= to *dec-sr-brk*)
           (incf (aref *dec-sr-reach* to))
           (dec-sr-cat (dec-sr-set e) (dec-sr-new +dec-st-break+)))
          ((= (aref *dec-sr-ret* to) 1) (dec-sr-return e))
          ((= to *dec-sr-cont*) (dec-sr-cat (dec-sr-set e) (dec-sr-new-at +dec-st-continue+ to)))
          ((= to *dec-sr-contt*)
           (incf (aref *dec-sr-reach* to))
           (incf (aref *dec-sr-gotos* to)) ; until the loop is a for or a do
           (dec-sr-cat (dec-sr-set e) (dec-sr-new-at +dec-st-continue+ to)))
          ((and (dec-sr-inline-p e) (< depth +dec-sr-deep+))
           (let ((set (dec-sr-set e)))
             (declare (type (unsigned-byte 32) set))
             (dec-sr-cat set (dec-sr-seq to next nil (1+ depth)))))
          ((and (dec-sr-twice-p to) (dec-sr-merge-p to))
           (let ((set (dec-sr-set e)) (end 0))
             (declare (type (unsigned-byte 32) set end))
             (incf (aref *dec-sr-emits* to))
             (when (> (aref *dec-sr-stmts* to) 0) (setq set (dec-sr-cat set (dec-sr-new-at +dec-st-block+ to))))
             (cond ((= (db-end to) +dec-end-goto+) (setq end (dec-sr-branch (aref *dec-sr-e0* to) next (1+ depth))))
                   ((= (db-end to) +dec-end-return+)
                      (setq end (dec-sr-new-at +dec-st-return+ to))
                      (when (/= end 0) (setf (ds-cond end) (db-cond to)))))
             (dec-sr-cat set end)))
          (t (let ((set (dec-sr-set e)))
               (declare (type (unsigned-byte 32) set))
               (dec-sr-cat set (dec-sr-goto to)))))))

(defun dec-sr-quick-p (e next)
  "does E leave, in a few words?"
  (declare (type (unsigned-byte 32) e next))
  (let ((x e) (words 0))
    (declare (type (unsigned-byte 32) x words))
    (dotimes (i 3 nil)
      (let ((to (dec-sr-to x)))
        (declare (type (unsigned-byte 32) to))
        (cond ((= x *dec-sr-solo*) (return t))
              ((dec-sr-falls-p x to next) (return nil))
              ((not (dec-sr-inline-p x)) (return t))
              ((= (db-head to) to) (return nil))
              (t (setq words (+ words (aref *dec-sr-stmts* to)))
                 (cond ((> words +dec-sr-short+) (return nil))
                       ((or (= (db-end to) +dec-end-return+) (= (db-end to) +dec-end-never+)) (return t))
                       ((/= (db-end to) +dec-end-goto+) (return nil))
                       (t (setq x (aref *dec-sr-e0* to))))))))))

(defun dec-sr-leaves-p (s depth)
  "does the control never fall out of the end of the list S?"
  (declare (type (unsigned-byte 32) s depth))
  (let* ((l (dec-sr-last s)) (kind (ds-kind l)))
    (declare (type (unsigned-byte 32) l) (type (unsigned-byte 8) kind))
    (cond ((or (= l 0) (> depth 8)) nil)
          ((or (= kind +dec-st-break+) (= kind +dec-st-continue+) (= kind +dec-st-return+) (= kind +dec-st-goto+)) t)
          ((= kind +dec-st-block+) (= (db-end (ds-block l)) +dec-end-never+))
          ((= kind +dec-st-if+)
           (and (/= (ds-body l) 0) (/= (ds-else l) 0)
                (dec-sr-leaves-p (ds-body l) (1+ depth)) (dec-sr-leaves-p (ds-else l) (1+ depth))))
          (t nil))))

(defun dec-sr-small-p (s)
  "is the list S a few plain statements?"
  (declare (type (unsigned-byte 32) s))
  (let ((x s) (n 0))
    (declare (type (unsigned-byte 32) x n))
    (loop
      (when (= x 0) (return (<= n (+ 2 +dec-sr-short+))))
      (when (or (/= (ds-body x) 0) (> n 8)) (return nil))
      (setq n (+ n (if (= (ds-kind x) +dec-st-block+) (aref *dec-sr-stmts* (ds-block x)) 1))
            x (ds-next x)))))

(defun dec-sr-if (b invert body else)
  (declare (type (unsigned-byte 32) b body else) (type (unsigned-byte 8) invert))
  (let ((s (dec-sr-new-at +dec-st-if+ b)))
    (declare (type (unsigned-byte 32) s))
    (when (/= s 0)
      (setf (ds-cond s) (aref *dec-sr-cond* b) (ds-invert s) invert (ds-body s) body (ds-else s) else))
    s))

(defun dec-sr-if-else (b next depth)
  "the two ways out of B, neither of which leaves at once"
  (declare (type (unsigned-byte 32) b next depth))
  (let* ((e0 (aref *dec-sr-e0* b)) (e1 (aref *dec-sr-e1* b)) (t0 (dec-sr-to e0)) (t1 (dec-sr-to e1))
         ;; the first in the program is the then
         (invert (cond ((= t0 next) 1) ((= t1 next) 0) ((< (db-pc t1) (db-pc t0)) 1) (t 0)))
         (one (dec-sr-branch (if (= invert 1) e1 e0) next depth))
         (two (dec-sr-branch (if (= invert 1) e0 e1) next depth)))
    (declare (type (unsigned-byte 32) e0 e1 t0 t1 one two) (type (unsigned-byte 8) invert))
    (cond ((and (= one 0) (= two 0))
           (if (dec-sr-effect-p (aref *dec-sr-cond* b) 0) (dec-sr-if b 0 0 0) 0))
          ((= one 0) (dec-sr-if b (- 1 invert) two 0))
          ((= two 0) (dec-sr-if b invert one 0))
          ((dec-sr-leaves-p one 0) (dec-sr-cat (dec-sr-if b invert one 0) two))
          ((and (dec-sr-leaves-p two 0) (dec-sr-small-p two)) (dec-sr-cat (dec-sr-if b (- 1 invert) two 0) one))
          (t (dec-sr-if b invert one two)))))

;;; ---- switch --------------------------------------------------------------------------------------------------------

(defun dec-sr-chunk-p (b e)
  "is the target of the edge E of the switch of B written in it, under its cases?"
  (declare (type (unsigned-byte 32) b e))
  (let ((to (dec-sr-to e)))
    (declare (type (unsigned-byte 32) to))
    (and (/= to *dec-sr-brk*) (/= to *dec-sr-cont*) (/= to *dec-sr-contt*)
         (> (db-order to) (db-order b))
         (if (dec-sr-merge-p to)
             (and (= (aref *dec-sr-place* to) b) (= (aref *dec-sr-ret* to) 0) (= (dec-sr-copies e) 0)
                  (not (and (= (db-head b) b) (not (dec-in-loop-p to b)))))
             t))))

(defun dec-sr-add-chunk (base to)
  "TO among the chunks from BASE on, in the program's order, once"
  (declare (type (unsigned-byte 32) base to))
  (let ((i *dec-sr-top*) (have nil))
    (declare (type (unsigned-byte 32) i))
    (loop for j of-type (unsigned-byte 32) from base below *dec-sr-top*
          do (when (= (aref *dec-sr-chunk* j) to) (setq have t)))
    (unless (or have (>= *dec-sr-top* 16383))
      (loop
        (when (or (= i base) (<= (db-pc (aref *dec-sr-chunk* (1- i))) (db-pc to))) (return))
        (setf (aref *dec-sr-chunk* i) (aref *dec-sr-chunk* (1- i)))
        (setq i (1- i)))
      (setf (aref *dec-sr-chunk* i) to)
      (setq *dec-sr-top* (1+ *dec-sr-top*))))
  nil)

(defun dec-sr-case (b k)
  "the label of case K of B's switch, the last of them its default"
  (declare (type (unsigned-byte 32) b k))
  (if (= k (db-s1 b))
      (dec-sr-new-at +dec-st-default+ b)
      (let ((s (dec-sr-new-at +dec-st-case+ b)))
        (declare (type (unsigned-byte 32) s))
        (when (/= s 0) (setf (ds-value s) (dw-value (+ (db-s0 b) k))))
        s)))

(defun dec-sr-cases (b next depth)
  "the switch at the end of B. What only its cases reach is in it: each block is a chunk under its labels, in the
   program's order, so that one falls into the next"
  (declare (type (unsigned-byte 32) b next depth))
  (let* ((s (dec-sr-new-at +dec-st-switch+ b)) (n (db-s1 b)) (base *dec-sr-top*) (top 0)
         (brk *dec-sr-brk*) (solo *dec-sr-solo*) (default (dec-sr-out b n)) (f (aref *dec-sr-meet* b))
         (head 0) (tail 0))
    (declare (type (unsigned-byte 32) s n base top brk solo default f head tail))
    (setq *dec-sr-brk* next *dec-sr-solo* +dec-sr-end+)
    (when (and (/= f 0) (= (aref *dec-sr-place* f) b) (or (/= (db-head b) b) (dec-in-loop-p f b)))
      (setq *dec-sr-brk* f))
    (loop for k of-type (unsigned-byte 32) from 0 to n
          do (let ((e (dec-sr-out b k)))
               (declare (type (unsigned-byte 32) e))
               (when (dec-sr-chunk-p b e) (dec-sr-add-chunk base (dec-sr-to e)))))
    (setq top *dec-sr-top*)
    ;; the edges that only leave, or set something and leave: first, the same ones together
    (loop for k of-type (unsigned-byte 32) from 0 to n
          do (let ((e (dec-sr-out b k)) (new t))
               (declare (type (unsigned-byte 32) e))
               (when (or (dec-sr-chunk-p b e) (and (< k n) (dec-sr-shared-p e default))) (setq new nil))
               (when (and new (< k n))
                 (dotimes (j k)
                   (let ((g (dec-sr-out b j)))
                     (declare (type (unsigned-byte 32) g))
                     (when (dec-sr-shared-p g e) (setq new nil) (return)))))
               ;; a default that only leaves is not written
               (when (and new (= k n) (= (dec-sr-to e) *dec-sr-brk*) (= (dec-sr-copies e) 0))
                 (incf (aref *dec-sr-reach* (dec-sr-to e)))
                 (setq new nil))
               (when new
                 (loop for j of-type (unsigned-byte 32) from k to n
                       do (when (or (= j k) (and (< j n) (dec-sr-shared-p (dec-sr-out b j) e)))
                            (let ((c (dec-sr-case b j)))
                              (declare (type (unsigned-byte 32) c))
                              (if (= tail 0) (setq head c) (setf (ds-next tail) c))
                              (setq tail c))))
                 (setf (ds-body tail) (dec-sr-branch e 0 (1+ depth))))))
    ;; merges that no case is, but that only the cases reach: among the chunks, without a label of a case
    (let ((x (aref *dec-sr-kid* b)))
      (declare (type (unsigned-byte 32) x))
      (loop
        (when (= x 0) (return))
        (when (and (/= x *dec-sr-brk*) (= (aref *dec-sr-ret* x) 0)
                   (not (and (= (db-head b) b) (not (dec-in-loop-p x b)))))
          (dec-sr-add-chunk base x))
        (setq x (aref *dec-sr-sib* x))))
    (setq top *dec-sr-top*)
    (loop for i of-type (unsigned-byte 32) from base below top
          do (let* ((to (aref *dec-sr-chunk* i)) (body 0) (first +dec-sr-end+)
                    (after (if (< (1+ i) top) (aref *dec-sr-chunk* (1+ i)) 0)))
               (declare (type (unsigned-byte 32) to body first after))
               (loop for k of-type (unsigned-byte 32) from 0 to n
                     do (let ((e (dec-sr-out b k)))
                          (declare (type (unsigned-byte 32) e))
                          (when (and (= (dec-sr-to e) to) (dec-sr-chunk-p b e)
                                     (or (= k n) (not (dec-sr-shared-p e default))))
                            (let ((c (dec-sr-case b k)))
                              (declare (type (unsigned-byte 32) c))
                              (when (= first +dec-sr-end+) (setq first e))
                              (if (= tail 0) (setq head c) (setf (ds-next tail) c))
                              (setq tail c)))))
               (when (and (/= tail 0) (or (/= first +dec-sr-end+) (> (aref *dec-sr-reach* to) 0)))
                 (when (/= first +dec-sr-end+)
                   (setq body (dec-sr-set first))
                   (incf (aref *dec-sr-reach* to)))
                 (setq body (dec-sr-cat body (dec-sr-seq to after nil (1+ depth))))
                 (setf (ds-body tail) (dec-sr-cat (ds-body tail) body)))))
    (when (/= s 0) (setf (ds-cond s) (aref *dec-sr-cond* b) (ds-body s) head))
    (setq *dec-sr-top* base *dec-sr-brk* brk *dec-sr-solo* solo)
    s))

;;; ---- sequences and loops -------------------------------------------------------------------------------------------

(defun dec-sr-kid-after (b y out)
  "the merge written after the statement of B that comes after Y (0: the first). OUT of a loop's header: 1 those after
   the loop, 0 those in its body"
  (declare (type (unsigned-byte 32) b y) (type (unsigned-byte 8) out))
  (let ((x (if (= y 0) (aref *dec-sr-kid* b) (aref *dec-sr-sib* y))))
    (declare (type (unsigned-byte 32) x))
    (loop
      (when (= x 0) (return 0))
      (when (and (or (/= (db-head b) b) (if (dec-in-loop-p x b) (= out 0) (= out 1)))
                 (or (= out 1) (/= (db-end b) +dec-end-switch+) (= x (aref *dec-sr-meet* b))))
        (return x))
      (setq x (aref *dec-sr-sib* x)))))

(defun dec-sr-loop (h after depth)
  "the loop of H, endless, and the goto after it if its breaks go elsewhere than AFTER"
  (declare (type (unsigned-byte 32) h after depth))
  (let ((s (dec-sr-new-at +dec-st-loop+ h)) (brk *dec-sr-brk*) (cont *dec-sr-cont*) (contt *dec-sr-contt*)
        (solo *dec-sr-solo*) (f (aref *dec-sr-after* h)) (body 0) (reach 0))
    (declare (type (unsigned-byte 32) s brk cont contt solo f body reach))
    (setq *dec-sr-brk* f *dec-sr-cont* h *dec-sr-contt* (aref *dec-sr-latch* h)
          *dec-sr-solo* (if (= (aref *dec-sr-alone* h) 1) (aref *dec-sr-main* h) +dec-sr-end+))
    (when (/= f 0) (setq reach (aref *dec-sr-reach* f)))
    (setq body (dec-sr-seq h h t (1+ depth)))
    (setq *dec-sr-brk* brk *dec-sr-cont* cont *dec-sr-contt* contt *dec-sr-solo* solo)
    (when (/= s 0) (setf (ds-body s) body))
    (when (and (/= f 0) (/= f after) (> (aref *dec-sr-reach* f) reach))
      (let ((e (aref *dec-sr-main* h)))
        (declare (type (unsigned-byte 32) e))
        (dec-sr-cat s (cond ((= f *dec-sr-brk*) (dec-sr-new +dec-st-break+))
                            ((= f *dec-sr-cont*) (dec-sr-new-at +dec-st-continue+ f))
                            ((and (= (aref *dec-sr-ret* f) 1) (= (dec-sr-to e) f) (= (dec-sr-copies e) 0))
                             (dec-sr-return e))
                            (t (dec-sr-goto f))))))
    s))

(defun dec-sr-seq (b0 next body depth)
  "the statements from block B0 on, until the control falls into NEXT. BODY: B0 is a header whose loop is open"
  (declare (type (unsigned-byte 32) b0 next depth))
  (let ((b b0) (in-body body) (head 0) (tail 0))
    (declare (type (unsigned-byte 32) b head tail))
    (macrolet ((add (x) `(let ((new ,x))
                           (declare (type (unsigned-byte 32) new))
                           (when (/= new 0)
                             (if (= tail 0) (setq head new) (setf (ds-next tail) new))
                             (setq tail (dec-sr-last new))))))
      (loop
        (let* ((out (if (and (= (db-head b) b) (not in-body)) 1 0)) (kid (dec-sr-kid-after b 0 out))
               (after (if (/= kid 0) kid next)) (te +dec-sr-end+) (again 0))
          (declare (type (unsigned-byte 8) out) (type (unsigned-byte 32) kid after te again))
          (cond
            ((= out 1)
             (add (dec-sr-loop b after depth))
             ;; what only the loop's end leads to, if that is a break (inside a switch it is none)
             (when (and (= (aref *dec-sr-alone* b) 1) (= (ds-kind tail) +dec-st-loop+)
                        (> (dec-sr-count (ds-body tail) +dec-st-break+ 0 0) 0))
               (let* ((e (aref *dec-sr-main* b)) (to (dec-sr-to e)))
                 (declare (type (unsigned-byte 32) e to))
                 (if (or (dec-sr-return-p e) (= to after) (= to *dec-sr-brk*) (= to *dec-sr-cont*) (/= kid 0)
                         (not (dec-sr-inline-p e)))
                     (add (dec-sr-branch e after depth))
                     (setq te e)))))
            (t
             (incf (aref *dec-sr-emits* b))
             (setf (aref *dec-sr-done* b) 1)
             (add (dec-sr-new-at +dec-st-label+ b))
             (when (> (aref *dec-sr-stmts* b) 0) (add (dec-sr-new-at +dec-st-block+ b)))
             (let ((end (db-end b)) (e0 (aref *dec-sr-e0* b)) (e1 (aref *dec-sr-e1* b)))
               (declare (type (unsigned-byte 8) end) (type (unsigned-byte 32) e0 e1))
               (cond
                 ((= end +dec-end-goto+) (setq te e0))
                 ((= end +dec-end-if+)
                  (let ((q0 (dec-sr-quick-p e0 after)) (q1 (dec-sr-quick-p e1 after)))
                    (when (and q0 q1)
                      (if (or (= e1 *dec-sr-solo*)
                              (and (/= e0 *dec-sr-solo*) (< (db-pc (dec-sr-to e1)) (db-pc (dec-sr-to e0)))))
                          (setq q0 nil)
                          (setq q1 nil)))
                    (cond (q0 (add (dec-sr-if b 0 (dec-sr-branch e0 0 (1+ depth)) 0)) (setq te e1))
                          (q1 (add (dec-sr-if b 1 (dec-sr-branch e1 0 (1+ depth)) 0)) (setq te e0))
                          (t (add (dec-sr-if-else b after (1+ depth)))))))
                 ((= end +dec-end-switch+) (add (dec-sr-cases b after (1+ depth))))
                 ((= end +dec-end-return+)
                  (let ((s (dec-sr-new-at +dec-st-return+ b)))
                    (declare (type (unsigned-byte 32) s))
                    (when (/= s 0) (setf (ds-cond s) (db-cond b)))
                    (add s)))))))
          ;; the edge that goes on, and then the merges; the last of them in this loop, without another call
          (when (/= te +dec-sr-end+)
            (if (and (= kid 0) (dec-sr-inline-p te) (/= te *dec-sr-solo*) (not (dec-sr-return-p te))
                     (/= (dec-sr-to te) after) (/= (dec-sr-to te) *dec-sr-brk*))
                (progn (add (dec-sr-set te)) (setq again (dec-sr-to te)))
                (add (dec-sr-branch te after (1+ depth)))))
          (loop
            (when (= kid 0) (return))
            (let ((more (dec-sr-kid-after b kid out)))
              (declare (type (unsigned-byte 32) more))
              (when (and (> (aref *dec-sr-reach* kid) 0) (= (aref *dec-sr-done* kid) 0))
                (if (= more 0)
                    (setq again kid)
                    (add (dec-sr-seq kid more nil (1+ depth)))))
              (setq kid more)))
          (when (= again 0) (return head))
          (setq b again in-body nil))))))

;;; ---- loops as a programmer writes them -----------------------------------------------------------------------------

(defun dec-sr-count (s kind block depth)
  "the statements of KIND in the list S: a break's own loop's, a continue's to BLOCK"
  (declare (type (unsigned-byte 32) s block depth) (type (unsigned-byte 8) kind))
  (let ((x s) (n 0))
    (declare (type (unsigned-byte 32) x n))
    (loop
      (when (or (= x 0) (> depth 1000)) (return n))
      (let ((k (ds-kind x)))
        (declare (type (unsigned-byte 8) k))
        (when (and (= k kind) (or (= kind +dec-st-break+) (= (ds-block x) block))) (setq n (1+ n)))
        (unless (and (= kind +dec-st-break+) (>= k +dec-st-while+) (<= k +dec-st-switch+))
          (when (/= (ds-body x) 0) (setq n (+ n (dec-sr-count (ds-body x) kind block (1+ depth)))))
          (when (/= (ds-else x) 0) (setq n (+ n (dec-sr-count (ds-else x) kind block (1+ depth)))))))
      (setq x (ds-next x)))))

(defun dec-sr-to-gotos (s block depth)
  "the continues to BLOCK in S as gotos"
  (declare (type (unsigned-byte 32) s block depth))
  (let ((x s))
    (declare (type (unsigned-byte 32) x))
    (loop
      (when (or (= x 0) (> depth 1000)) (return))
      (when (and (= (ds-kind x) +dec-st-continue+) (= (ds-block x) block)) (setf (ds-kind x) +dec-st-goto+))
      (when (/= (ds-body x) 0) (dec-sr-to-gotos (ds-body x) block (1+ depth)))
      (when (/= (ds-else x) 0) (dec-sr-to-gotos (ds-else x) block (1+ depth)))
      (setq x (ds-next x))))
  nil)

(defun dec-sr-real (s)
  "S, or the first statement after it that is not a label without a goto"
  (declare (type (unsigned-byte 32) s))
  (let ((x s))
    (declare (type (unsigned-byte 32) x))
    (loop
      (when (or (= x 0) (/= (ds-kind x) +dec-st-label+) (> (aref *dec-sr-gotos* (ds-block x)) 0)) (return x))
      (setq x (ds-next x)))))

(defun dec-sr-test-p (x breaks)
  "is X the test that ends a loop with BREAKS breaks: if (...) break; with what is set before it, if it is the only one"
  (declare (type (unsigned-byte 32) x breaks))
  (and (/= x 0) (= (ds-kind x) +dec-st-if+) (= (ds-else x) 0) (/= (ds-body x) 0)
       (= (ds-kind (dec-sr-last (ds-body x))) +dec-st-break+)
       (or (= (ds-kind (ds-body x)) +dec-st-break+)
           (and (= breaks 1) (= (ds-kind (ds-body x)) +dec-st-edge+)
                (= (ds-next (ds-next (ds-body x))) 0)))))

(defun dec-sr-before (list s)
  "the statement of LIST before S, 0: S is the first"
  (declare (type (unsigned-byte 32) list s))
  (if (or (= list s) (= list 0))
      0
      (let ((x list))
        (declare (type (unsigned-byte 32) x))
        (loop (when (or (= (ds-next x) s) (= (ds-next x) 0)) (return x)) (setq x (ds-next x))))))

(defun dec-sr-take-test (s x)
  "the condition of the loop S from its test X; what was before the break is after the loop"
  (declare (type (unsigned-byte 32) s x))
  (let ((first (ds-body x)))
    (declare (type (unsigned-byte 32) first))
    (setf (ds-cond s) (ds-cond x) (ds-invert s) (- 1 (ds-invert x)))
    (when (/= (ds-kind first) +dec-st-break+)
      (setf (ds-next first) (ds-next s) (ds-next s) first)))
  nil)

(defun dec-sr-last-value (b)
  "the last value of block B that is a statement, 0: none"
  (declare (type (unsigned-byte 32) b))
  (let ((v (db-last b)))
    (declare (type (unsigned-byte 32) v))
    (loop (when (or (= v 0) (dec-stmt-value-p v)) (return v)) (setq v (dv-prev v)))))

(defun dec-sr-edge-phi (e x)
  "the phi that the edge E sets and whose variable is X, if it can be the last: it reads no other that E sets. 0: none"
  (declare (type (unsigned-byte 32) e x))
  (let ((v (db-first (dec-sr-to e))) (cell (dec-sr-cell e)) (found 0) (w 0))
    (declare (type (unsigned-byte 32) v cell found w))
    (setq w v)
    (loop
      (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
      (when (and (dec-sr-copy-p v (dec-arg v cell)) (= (dv-var v) x)) (setq found v) (return))
      (setq v (dv-next v)))
    (when (/= found 0)
      (loop
        (when (or (= w 0) (/= (dv-op w) (dop phi))) (return))
        (when (and (/= w found) (dec-sr-copy-p w (dec-arg w cell))
                   (dec-sr-has-var-p (dec-arg found cell) (dv-var w) 0))
          (setq found 0)
          (return))
        (setq w (dv-next w))))
    found))

(defun dec-sr-value-stmt (v)
  "the value V, out of its block's statement, as a statement"
  (declare (type (unsigned-byte 32) v))
  (let ((s (dec-sr-new +dec-st-value+)))
    (declare (type (unsigned-byte 32) s))
    (when (/= s 0)
      (setf (ds-cond s) v)
      (dec-sr-note v +dec-mk-taken+))
    s))

(defun dec-sr-init (p x)
  "the statement that gives the variable X its first value, out of the statement P before the loop; 0: P does not"
  (declare (type (unsigned-byte 32) p x))
  (cond ((= p 0) 0)
        ((= (ds-kind p) +dec-st-edge+)
         (let ((phi (if (= (ds-step p) 0) (dec-sr-edge-phi (logand (ds-value p) #xFFFFFFFF) x) 0)) (s 0))
           (declare (type (unsigned-byte 32) phi s))
           (when (/= phi 0)
             (setq s (dec-sr-new +dec-st-edge+))
             (when (/= s 0) (setf (ds-value s) (ds-value p) (ds-init s) phi (ds-step p) phi)))
           s))
        ((and (= (ds-kind p) +dec-st-block+) (= (aref *dec-sr-emits* (ds-block p)) 1))
         (let ((v (dec-sr-last-value (ds-block p))))
           (declare (type (unsigned-byte 32) v))
           (if (and (/= v 0) (= (dv-var v) x)) (dec-sr-value-stmt v) 0)))
        (t 0)))

(defun dec-sr-step-phi (e c)
  "the phi that the edge E sets to a step of itself, that the condition C reads and that can be the last; 0: none"
  (declare (type (unsigned-byte 32) e c))
  (let ((v (db-first (dec-sr-to e))) (cell (dec-sr-cell e)))
    (declare (type (unsigned-byte 32) v cell))
    (loop
      (when (or (= v 0) (/= (dv-op v) (dop phi))) (return 0))
      (let ((x (dv-var v)))
        (declare (type (unsigned-byte 32) x))
        (when (and (dec-sr-copy-p v (dec-arg v cell)) (dec-sr-has-var-p (dec-arg v cell) x 0) (dec-sr-has-var-p c x 0)
                   (= (dec-sr-edge-phi e x) v))
          (return v)))
      (setq v (dv-next v)))))

(defun dec-sr-for (s p)
  "the while S as a for, if its last statement steps a variable that its condition reads, and P, before it, sets that"
  (declare (type (unsigned-byte 32) s p))
  (let* ((h (ds-block s)) (latch (aref *dec-sr-latch* h)) (last (dec-sr-last (ds-body s))) (kind (ds-kind last))
         (e (logand (ds-value last) #xFFFFFFFF)) (var 0) (v 0) (phi 0) (only nil) (from 0)
         (skips (if (= latch 0) 0 (dec-sr-count (ds-body s) +dec-st-continue+ latch 0))))
    (declare (type (unsigned-byte 32) h latch last e var v phi from skips) (type (unsigned-byte 8) kind))
    (cond ((= last 0) nil)
          ((and (= kind +dec-st-block+) (= (aref *dec-sr-emits* (ds-block last)) 1))
           (setq from (ds-block last) v (dec-sr-last-value from) only (= (aref *dec-sr-stmts* from) 1))
           (when (/= v 0)
             (let ((reads nil))
               (dotimes (k (dec-sr-nreads v))
                 (when (and (/= (dv-var v) 0) (dec-sr-has-var-p (dec-sr-operand v k) (dv-var v) 0)) (setq reads t)))
               (when reads (setq var (dv-var v))))))
          ((and (= kind +dec-st-edge+) (= (ds-init last) 0) (= (ds-step last) 0))
           (setq from (dec-sr-from e) phi (dec-sr-step-phi e (ds-cond s)) var (if (= phi 0) 0 (dv-var phi))
                 only (and (= (aref *dec-sr-stmts* from) 0) (= (dec-sr-copies e) 1)))))
    (when (and (/= var 0) (dec-sr-has-var-p (ds-cond s) var 0)
               (= (dec-sr-count (ds-body s) +dec-st-continue+ h 0) 0)
               (or (= skips 0) (and only (= from latch))))
      (let ((init (dec-sr-init p var)) (step 0))
        (declare (type (unsigned-byte 32) init step))
        (when (or (/= init 0) (> skips 0))
          (setf (ds-kind s) +dec-st-for+ (ds-init s) init)
          (when (> skips 0) (decf (aref *dec-sr-gotos* latch) skips))
          ;; the step out of the last statement, which then says nothing if that was all of it
          (cond ((/= v 0) (setq step (dec-sr-value-stmt v)))
                (t (setq step (dec-sr-new +dec-st-edge+))
                   (when (/= step 0) (setf (ds-value step) e (ds-init step) phi (ds-step last) phi))))
          (setf (ds-step s) step)))))
  nil)

(defun dec-sr-shape (s p)
  "the endless loop S, P before it, as a while, a do or a for where its tests let it"
  (declare (type (unsigned-byte 32) s p))
  (let* ((body (ds-body s)) (h (ds-block s)) (latch (aref *dec-sr-latch* h)) (first (dec-sr-real body))
         (last (dec-sr-last body)) (breaks (dec-sr-count body +dec-st-break+ 0 0)))
    (declare (type (unsigned-byte 32) body h latch first last breaks))
    (cond ((dec-sr-test-p first breaks)
           (setf (ds-kind s) +dec-st-while+ (ds-body s) (ds-next first))
           (dec-sr-take-test s first)
           (dec-sr-for s p))
          ((and (dec-sr-test-p last breaks) (= (dec-sr-count body +dec-st-continue+ h 0) 0)
                (or (= latch 0) (= (dec-sr-count body +dec-st-continue+ latch 0) 0)
                    (and (= (ds-block last) latch) (= (aref *dec-sr-stmts* latch) 0))))
           (setf (ds-kind s) +dec-st-do+ (ds-next (dec-sr-before body last)) 0)
           (when (/= latch 0) (decf (aref *dec-sr-gotos* latch) (dec-sr-count body +dec-st-continue+ latch 0)))
           (dec-sr-take-test s last)))
    (when (and (/= latch 0) (/= (ds-kind s) +dec-st-for+) (/= (ds-kind s) +dec-st-do+))
      (dec-sr-to-gotos (ds-body s) latch 0)))
  nil)

(defun dec-sr-loops (list depth)
  "the loops of LIST, the inner ones first"
  (declare (type (unsigned-byte 32) list depth))
  (let ((x list) (p 0))
    (declare (type (unsigned-byte 32) x p))
    (loop
      (when (or (= x 0) (> depth 1000)) (return))
      (when (/= (ds-body x) 0) (dec-sr-loops (ds-body x) (1+ depth)))
      (when (/= (ds-else x) 0) (dec-sr-loops (ds-else x) (1+ depth)))
      (when (= (ds-kind x) +dec-st-loop+) (dec-sr-shape x p))
      (unless (and (= (ds-kind x) +dec-st-label+) (= (aref *dec-sr-gotos* (ds-block x)) 0)) (setq p x))
      (setq x (ds-next x))))
  nil)

(defun dec-sr-says-p (x)
  "does the statement X say anything? Not a label that nothing goes to, a block or an edge whose values a for took"
  (declare (type (unsigned-byte 32) x))
  (let ((kind (ds-kind x)))
    (declare (type (unsigned-byte 8) kind))
    (cond ((= kind +dec-st-label+) (> (aref *dec-sr-gotos* (ds-block x)) 0))
          ((= kind +dec-st-block+) (/= (dec-sr-last-value (ds-block x)) 0))
          ((= kind +dec-st-edge+)
           (or (= (ds-step x) 0) (> (dec-sr-copies (logand (ds-value x) #xFFFFFFFF)) 1)))
          (t t))))

(defun dec-sr-tidy (list depth)
  "LIST without what says nothing -> its first"
  (declare (type (unsigned-byte 32) list depth))
  (let ((x list) (head 0) (tail 0))
    (declare (type (unsigned-byte 32) x head tail))
    (loop
      (when (or (= x 0) (> depth 1000)) (return head))
      (when (/= (ds-body x) 0) (setf (ds-body x) (dec-sr-tidy (ds-body x) (1+ depth))))
      (when (/= (ds-else x) 0) (setf (ds-else x) (dec-sr-tidy (ds-else x) (1+ depth))))
      (let ((next (ds-next x)))
        (declare (type (unsigned-byte 32) next))
        (when (dec-sr-says-p x)
          (if (= tail 0) (setq head x) (setf (ds-next tail) x))
          (setq tail x))
        (setf (ds-next x) 0)
        (setq x next)))))

(defun dec-structure ()
  "the function's blocks as statements -> the first (DS-), 0: there is none"
  (let ((n 0) (head 0) (again t))
    (declare (type (unsigned-byte 32) n head))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count) do (setq n (max n (db-order b))))
    (when (= n 0) (return-from dec-structure 0))
    (ds-reset)
    (dec-sr-hold)
    (dec-sr-prepare n)
    (setq *dec-sr-brk* 0 *dec-sr-cont* 0 *dec-sr-contt* 0 *dec-sr-solo* +dec-sr-end+ *dec-sr-top* 0)
    (setq head (dec-sr-seq 1 0 nil 0))
    ;; what is gone to and was written nowhere, at the end
    (loop
      (unless again (return))
      (setq again nil)
      (loop for o of-type (unsigned-byte 32) from 1 to n
            do (let ((b (aref *dec-fl-rpo* o)))
                 (declare (type (unsigned-byte 32) b))
                 (when (and (> (aref *dec-sr-gotos* b) 0) (= (aref *dec-sr-done* b) 0))
                   (dec-sr-cat head (dec-sr-seq b 0 nil 0))
                   (setq again t)))))
    (dec-sr-loops head 0)
    (setq head (dec-sr-tidy head 0))
    ;; a return of nothing at the end is the function's end
    (let* ((l (dec-sr-last head)) (p (dec-sr-before head l)))
      (declare (type (unsigned-byte 32) l p))
      (when (and (/= p 0) (= (ds-kind l) +dec-st-return+) (= (ds-cond l) 0) (/= (ds-kind p) +dec-st-label+))
        (setf (ds-next p) 0)))
    head))
