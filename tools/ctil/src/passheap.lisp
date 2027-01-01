;;;; passheap.lisp - what a pass of ctil's lowering reads and makes: forms, by handle
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A pass is Lisp in the static subset that the lowering calls with a form (tools/btil/src/pass.h). The forms are
;;;; btil's objects, which this file reaches through functions of the host (tools/ctil/c/passhost.c). They have the
;;;; names and the handles of heap.lisp, ctil's own heap: when the lowering is Lisp too, heap.lisp takes this file's
;;;; place and the passes stay as they are.
;;;;
;;;; The collector finds a handle on the stack, in a cell and in the memo, not in a store: a pass keeps what it
;;;; holds in variables, lists and its cells (PASS-CELL), never in a DEFSTORE.

(in-package :ctil)

(defconstant +k-sym+ 0)
(defconstant +k-cons+ 1)
(defconstant +k-int+ 2)
(defconstant +k-flt+ 3)
(defconstant +k-str+ 4)
(defconstant +k-chr+ 5)
(defconstant +k-prim+ 6)
(defconstant +k-fn+ 7)
(defconstant +k-vec+ 8)
(defconstant +k-struct+ 9)
(defconstant +k-pvec+ 13)
(defconstant +nil+ 0)
(defconstant +absent+ 1)

(defconstant +sf-special+ 1)
(defconstant +sf-const+ 2)
(defconstant +sf-bound+ 4)
(defconstant +sf-fbound+ 8)
(defconstant +sf-macro+ 16)
(defconstant +sf-specop+ 32)

;;; ---- cells and symbols --------------------------------------------------------------------------

(defhost h-kind ((h u32)) u32)
(defhost hp-car ((h u32)) u32)
(defhost hp-cdr ((h u32)) u32)
(defhost hp-cons ((a u32) (d u32)) u32)
(defhost hp-set-car ((h u32) (a u32)) u32)
(defhost hp-set-cdr ((h u32) (d u32)) u32)
(defhost hp-copy-loc ((h u32) (from u32)) u32)
(defhost hp-gensym ((name u32)) u32)
(defhost hp-int ((v s64)) u32)
(defhost hp-u64-mk ((v u64)) u32)
(defhost hp-int-is ((h u32) (v s64)) u32)
(defhost hp-u64-p ((h u32)) u32)
(defhost hp-u64 ((h u32)) u64)
(defhost hp-s64-p ((h u32)) u32)
(defhost hp-i64-p ((h u32)) u32)
(defhost hp-s64 ((h u32)) s64)
(defhost hp-equal ((a u32) (b u32)) u32)
(defhost hp-eql ((a u32) (b u32)) u32)
(defhost str-len ((s u32)) u32)
(defhost str-at ((s u32) (i u32)) u32)
(defhost chr-code ((c u32)) u32)
(defhost str-build-reset () nil)
(defhost str-build-byte ((b u32)) nil)
(defhost str-build-len () u32)
(defhost str-build-done () u32)
(defhost sym-name ((h u32)) u32)
(defhost sym-flags ((h u32)) u32)
(defhost sym-cl-p ((h u32)) u32)
(defhost sym-type-prop ((sym u32)) u32)
(defhost sym-fn ((h u32)) u32)
(defhost sym-value ((h u32)) u32)
(defhost sym-keyword-p ((h u32)) u32)
(defhost sym-core-p ((h u32)) u32)
(defhost struct-type ((h u32)) u32)
(defhost form-line ((h u32)) s64)
(defhost fn-params ((h u32)) u32)
(defhost fn-body ((h u32)) u32)
(defhost fn-env ((h u32)) u32)
(defhost fn-fenv ((h u32)) u32)
(defhost fn-pkg ((h u32)) u32)
(defhost cur-pkg () u32)
(defhost set-cur-pkg ((p u32)) nil)
(defhost prim-name ((h u32)) u32)
(defhost nm-byte ((b u32)) nil)
(defhost nm-made () u32)
(defhost nm-len ((n u32)) u32)
(defhost nm-at ((n u32) (i u32)) u32)
(defhost nm-cl-symbol ((n u32)) u32)
(defhost nm-keyword ((n u32)) u32)
(defhost nm-intern ((n u32)) u32)

;;; ---- the lowering -------------------------------------------------------------------------------

(defhost memo-get ((form u32) (tag u32)) u32)
(defhost memo-put ((form u32) (tag u32) (value u32)) nil)
(defhost cur-fenv () u32)
(defhost cur-var ((sym u32)) u32)
(defhost cur-variant () u32)
(defhost decl-types ((decls u32)) u32)
(defhost decl-type ((types u32) (sym u32)) u32)
(defhost array-facts ((sym u32)) u32)
(defhost array-var-p ((sym u32)) u32)
;; cells of the pass that runs, which the collector sees
(defhost pass-cell ((i u32)) u32)
(defhost pass-cell-put ((i u32) (h u32)) nil)
(defhost mexpand ((form u32) (fenv u32)) u32)
(defhost mexpand1 ((form u32) (fenv u32)) u32)
(defhost fenv-macrolet ((defs u32) (fenv u32)) u32)
(defhost body-forms ((body u32)) u32)
(defhost body-decls ((body u32)) u32)
(defhost const-int ((form u32)) u32)
(defhost const-kw-p ((form u32)) u32)
(defhost pure-memo ((op u32)) u32)
(defhost pure-memo-put ((op u32) (state u32)) nil)
(defhost paged-fn-p ((sym u32)) u32)
(defhost paged-memo ((op u32)) u32)
(defhost paged-memo-put ((op u32) (val u32)) nil)
(defhost ieee-dir-sym () u32)
(defhost hp-eval ((form u32)) u32)
(defhost indep-leaf-p ((form u32) (fenv u32) (depth u32)) u32)
(defhost body-assigns-p ((forms u32) (sym u32) (fenv u32)) u32)
(defhost hp-apply ((fn u32) (args u32)) u32)
(defhost hp-fenv-local-fn ((fenv u32) (op u32)) u32)
;; GC-rooted hash tables (slots 0..15)
(defhost htab-reset ((id u32)) nil)
(defhost htab-get ((id u32) (key u32)) u32)
(defhost htab-put ((id u32) (key u32) (val u32)) nil)
;; error message builder ending in ctil_error(form, ...)
(defhost err-u64 ((w u64) (n u32)) nil)
(defhost err-byte ((b u32)) nil)
(defhost err-int ((v s64)) nil)
(defhost err-sym ((sym u32)) nil)
(defhost err-form ((f u32)) nil)
(defhost err-die ((form u32)) nil)
(defhost effect-prim-p ((fn u32)) u32)
(defhost byte-array-size ((form u32) (static u32)) u64)
(defhost struct-parent ((name u32)) u32)
(defhost struct-slots ((name u32)) u32)
(defhost defhost-entry ((sym u32)) u32)
(defhost defhost-named ((like u32) (name u32)) u32)
(defhost core-value ((name u32)) u32)
(defhost core-symbol ((name u32)) u32)
(defhost setf-name ((name u32)) u32)
(defhost type-int-bits ((spec u32)) u32)
(defhost arr-elem-int-bits ((ty u32) (val u32) (form u32)) u32)
(defhost val-int-bits ((ty u32) (val u32) (form u32)) u32)
(defhost cur-int-vars () u32)
(defhost cur-var-int-bits ((sym u32)) u32)
(defhost cur-var-const-p ((sym u32)) u32)
(defhost cur-var-const ((sym u32)) s64)
(defhost hvec-len () u32)
(defhost hvec-push ((h u32)) u32)
(defhost hvec-get ((idx u32)) u32)
(defhost hvec-set ((idx u32) (h u32)) nil)
(defhost hvec-trunc ((n u32)) nil)
(defhost indep-debug-p () u32)
(defhost dbg-byte ((b u32)) nil)
(defhost dbg-s64 ((v s64)) nil)
(defhost dbg-sym ((h u32)) nil)
(defhost dbg-form ((h u32)) nil)
(defhost dbg-fn () nil)

;;; ---- names --------------------------------------------------------------------------------------

;; a pass names a symbol by its string: (nm "LET") is the number of the name, (cl-sym "LET") the symbol of COMMON-LISP.
;; Both are made at the first call of a pass
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *pass-names*
    '("<" ">" "<=" ">=" "=" "/=" "+" "-" "*" "AND" "ASH" "AREF" "BLOCK" "BYTE" "CASE" "COND" "DOTIMES" "ECASE" "EQ" "EQL" "EVENP" "EVAL"
      "APPLY" "SET" "EVAL-WHEN" "FLET" "FUNCALL" "GO" "HOST-MEM-READ8" "HOST-MEM-READ64" "HOST-MEM-WRITE8" "IF"
      "INTEGER-LENGTH" "LABELS" "LDB" "LET" "LET*" "LOCALLY" "LOGAND" "LOGBITP" "LOGCOUNT" "LOGIOR" "LOGNOT"
      "LOGTEST" "LAMBDA" "LOGXOR" "MACROLET" "MINUSP" "MULTIPLE-VALUE-BIND" "MULTIPLE-VALUE-PROG1"
      "MULTIPLE-VALUE-CALL" "NOT" "NULL" "ODDP" "OR" "OTHERWISE" "PLUSP" "PROGN" "QUOTE" "FUNCTION" "DECLARE" "RETURN" "RETURN-FROM"
      "SETF" "SETQ" "T" "TAGBODY" "THE" "TYPE" "UNLESS" "UNSIGNED-BYTE" "VALUES" "VMAP" "WHEN" "WRAP" "ZEROP"
      "%STRUCT-REF" "%STRUCT-SET" "(SETF AREF)" "(SETF SVREF)" "(SETF ELT)" "*CTIL-STORELESS-HOSTS*" "HOST-MEM-READ"
      "HOST-MEM-WRITE" "HOST-WMEM-READ" "HOST-WMEM-WRITE" "%BE-GATHER" "%BE-SCATTER" "%BE-WORD64" "%MEM-GET"
      "%MEM-PUT" "&" "SVREF" "ELT" "ROW-MAJOR-AREF" "%SET-SVREF" "STRONGLY" "WEAK-SECTION" "/" "1+" "1-" "MOD"
      "TRUNCATE" "FLOOR" "CEILING" "ABS" "MIN" "MAX" "FLOAT" "DPB" "EXPT" "SQRT" "LENGTH" "ARRAY-TOTAL-SIZE"
      "%SLOT-OFFSET" "%ENTRY-ADDRESS" "LOAD-TIME-VALUE" "(SETF " "%PAGED-SCOPE"
      "FADD" "FSUB" "FMUL" "FFMA" "FDIV" "FSQRT" "FCVT"
      ":F32" ":F64" ":RNE" ":RNA" ":RTZ" ":RUP" ":RDN" ":TINY" ":BEFORE" ":AFTER" ":CLOCK"
      "WAIT-FOR" "WAIT-UNTIL" "WAIT-WEAK-P" "FIND-WAIT" "*CTIL-LOCK-FREE-HOSTS*"
      "REVERSE" "SUBSEQ" "MAP" "MAP-INTO" "REDUCE" "REMOVE-IF-NOT" "REMOVE-IF" "COUNT-IF" "COUNT-IF-NOT"
      "SOME" "EVERY" "FIND-IF" "FIND-IF-NOT" "POSITION-IF" "POSITION-IF-NOT" "NREVERSE" "IDENTITY" "SPECIAL"
      "DO" "DO*" "DOLIST" "CCASE" "LOOP" "SCAN-INTO" "INDEPENDENT"
      "FOR" "FROM" "TO" "UPTO" "BELOW" "DOWNTO" "ABOVE"
      "&OPTIONAL" "&KEY" "&REST" "&AUX" "&ALLOW-OTHER-KEYS" "&BODY" "&WHOLE"
      "%SEQ-BOUNDS" "%SEQ-NO-ALIAS" "%SEQ-TRAP"
      ":KEY" ":START" ":END" ":FROM-END" ":INITIAL-VALUE" ":INCLUSIVE" ":LANES"
      "PAR-WORKER" "%AREF" "CHAR" "SCHAR" "%SET-AREF"
      "SIMPLE-ARRAY" "ARRAY" "VECTOR" "MAKE-ARRAY" "%MAKE-ARRAY" "%MAKE-STRUCT"
      "WRITE-STRING" "WRITE-LINE" "WRITE-CHAR" "TERPRI" "FRESH-LINE" "PRINC" "PRIN1" "PRINT" "PPRINT" "WRITE"
      "FORMAT" "WRITE-BYTE" "WRITE-SEQUENCE" "FINISH-OUTPUT" "FORCE-OUTPUT" "*STANDARD-OUTPUT*"
      "*CTIL-TEXT-HOSTS*" "CODE-CHAR" "%TEXT-DIRECTIVE" "%TEXT-WRITE" "%TEXT-LIT" "%TEXT-CONST" "%TEXT-BYTE"
      "%TEXT-A" "%TEXT-FRESH" "%TEXT-WIDTH" "%TEXT-BUFFER" ":D" ":X" ":O" ":B" ":R"
      "*CTIL-LOCKS*" "*CTIL-WEAK-GLOBALS*" "*CTIL-HOST-DOES*" "*CTIL-LOCK-ALLOWS*" "LOCK-WEAKENED-P"
      "WITHOUT-LOCK" ":TAKE" ":RELEASE" ":UPGRADE" ":NEVER" ":FROZEN"
      ;; the names of gensyms
      "A" "B" "C" "DONE" "E" "J" "K" "N" "O" "P" "R" "REM" "RM" "SHARED" "START" "TEXT-ARG" "TEXT-AT" "TEXT-BUF"
      "W" "LSP-BLK" "LSP-K" "LSP-N" "LSP-S"
      "SA" "SB" "SC" "SD" "SDL" "SE" "SL" "SM" "SN" "SO" "SS" "SI" "NS" "NE" "NL" "FE" "F0"
      "RA" "RI" "RH" "CC" "CI" "QN" "QI" "QB" "FI" "FB" "FP" "FF" "FA" "NR" "NN" "NH" "NI" "NJ" "NT")
    "every string that NM and CLS take")
  (defun pass-name-index (s)
    (or (position s *pass-names* :test #'string=) (error "~S is not in *PASS-NAMES*" s))))

(defconstant +pn-max+ 384)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +pn-text+ (reduce #'+ *pass-names* :key (lambda (s) (+ (length s) 1))) "bytes of the names, a 0 after each"))
(defmacro pass-name-text ()
  `(make-array +pn-text+ :element-type '(unsigned-byte 8)
                         :initial-contents ',(loop for s in *pass-names* append (map 'list #'char-code s) append '(0))))
(defmacro declare-pass-name-text ()
  `(declaim (type (simple-array (unsigned-byte 8) (,+pn-text+)) *pass-name-text*)))
(declare-pass-name-text)
(defvar *pass-name-text* (pass-name-text))

(defstore pns *pns* (ready) (name +pn-max+) (sym +pn-max+))

(defmacro nm (s) `(aref (pns-name *pns*) ,(pass-name-index s)))
(defmacro cl-sym (s) `(aref (pns-sym *pns*) ,(pass-name-index s)))

(defun pass-names-ready ()
  (when (= (pns-ready *pns*) 0)
    (let ((k 0))
      (declare (type u32 k))
      (dotimes (i +pn-text+)
        (let ((b (aref *pass-name-text* i)))
          (declare (type u32 b))
          (cond ((/= b 0) (nm-byte b))
                (t (setf (aref (pns-name *pns*) k) (nm-made)
                         (aref (pns-sym *pns*) k) (nm-cl-symbol (aref (pns-name *pns*) k)))
                   (setq k (+ k 1)))))))
    (setf (pns-ready *pns*) 1))
  0)

(defun name-starts-p (n p)
  "the name N starts with the name P"
  (declare (type u32 n p))
  (let ((ok (>= (nm-len n) (nm-len p))))
    (declare (type boolean ok))
    (dotimes (i (nm-len p)) (when (and ok (/= (nm-at n i) (nm-at p i))) (setq ok nil)))
    ok))

;;; ---- forms --------------------------------------------------------------------------------------

(defun h-consp (h) (declare (type u32 h)) (= (h-kind h) +k-cons+))
(defun h-symbolp (h) (declare (type u32 h)) (= (h-kind h) +k-sym+))
(defun h-intp (h) (declare (type u32 h)) (= (h-kind h) +k-int+))
(defun h-strp (h) (declare (type u32 h)) (= (h-kind h) +k-str+))
(defun h-chrp (h) (declare (type u32 h)) (= (h-kind h) +k-chr+))
(defun kw-is (x name) (declare (type u32 x name)) (and (h-symbolp x) (= (sym-name x) name)))

;; GC-rooted hash table slot numbers
(defconstant +ht-text-quiet+ 0)
(defconstant +ht-weak-seen+ 1)
(defconstant +ht-never-eff+ 2)
(defconstant +ht-never-eff-weak+ 3)
(defconstant +ht-never-seen0+ 4)
(defconstant +ht-never-seen-w0+ 5)
(defconstant +ht-never-seen1+ 6)
(defconstant +ht-never-reach-id+ 7)
(defconstant +ht-never-scc0+ 8)
(defconstant +ht-never-scc1+ 9)
(defmacro err-str (s)
  "append constant ASCII text S to the error buffer in 8-byte chunks"
  `(progn
     ,@(loop for i from 0 below (length s) by 8
             for chunk = (subseq s i (min (+ i 8) (length s)))
             for w = (loop for j from 0 below (length chunk)
                           sum (ash (char-code (char chunk j)) (* j 8)))
             collect `(err-u64 ,w ,(length chunk)))))

(defun hp-empty ()
  "NIL as a value: a constant argument makes the lowering write a function once more for it"
  (hp-cdr +nil+))

(defun hp-length (l)
  (declare (type u32 l))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (h-consp l) do (setq n (+ n 1) l (hp-cdr l)))
    n))

(defmacro hp-list (&rest items)
  (if items `(hp-cons ,(car items) (hp-list ,@(cdr items))) '+nil+))
(defmacro mk (op &rest args) "a form of COMMON-LISP's operator OP, a string" `(hp-list (cl-sym ,op) ,@args))

(defun hp-reverse (l)
  (declare (type u32 l))
  (let ((r +nil+))
    (declare (type u32 r))
    (loop while (h-consp l) do (setq r (hp-cons (hp-car l) r) l (hp-cdr l)))
    r))

(defun hp-append (a b)
  (declare (type u32 a b))
  (let ((l (hp-reverse a)))
    (declare (type u32 l))
    (loop while (h-consp l) do (setq b (hp-cons (hp-car l) b) l (hp-cdr l)))
    b))

(defun hp-memq (x l)
  (declare (type u32 x l))
  (let ((r nil))
    (declare (type boolean r))
    (loop while (h-consp l) do (if (= (hp-car l) x) (setq r t l +nil+) (setq l (hp-cdr l))))
    r))

(defun hp-conses (x)
  "the cells of the tree X"
  (declare (type u32 x))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (h-consp x) do (setq n (+ n 1 (the u32 (hp-conses (hp-car x)))) x (hp-cdr x)))
    n))

(defun tree-has (x s)
  "S is in the tree X"
  (declare (type u32 x s))
  (let ((r nil))
    (declare (type boolean r))
    (loop while (and (not r) (h-consp x)) do (if (tree-has (hp-car x) s) (setq r t) (setq x (hp-cdr x))))
    (or r (= x s))))

(defun copy-tree-loc (x)
  "a copy of the tree X, each cell at its place in the source"
  (declare (type u32 x))
  (if (h-consp x)
      (hp-copy-loc (hp-cons (copy-tree-loc (hp-car x)) (copy-tree-loc (hp-cdr x))) x)
      x))

(defun arg1 (f) (declare (type u32 f)) (hp-car (hp-cdr f)))
(defun arg2 (f) (declare (type u32 f)) (hp-car (hp-cdr (hp-cdr f))))
(defun arg3 (f) (declare (type u32 f)) (hp-car (hp-cdr (hp-cdr (hp-cdr f)))))

(defun op-is (f name)
  "F is a form of the operator named NAME"
  (declare (type u32 f name))
  (and (h-consp f) (h-symbolp (hp-car f)) (= (sym-name (hp-car f)) name)))

(defun op2-is (f name)
  "F is a form of NAME with two arguments"
  (declare (type u32 f name))
  (and (op-is f name) (= (hp-length f) 3)))

(defun expand-to (f a b)
  "F with its macros expanded until it is a form of the operator named A or B, 8 times at most"
  (declare (type u32 f a b))
  (dotimes (k 8)
    (when (and (h-consp f) (not (op-is f a)) (not (op-is f b)))
      (setq f (mexpand f (cur-fenv)))))
  f)

(defun binding-name (x) (declare (type u32 x)) (if (h-consp x) (hp-car x) x))

(defun bind-lambda-list (ll bound)
  "BOUND with the variables of the lambda list LL"
  (declare (type u32 ll bound))
  (loop while (h-consp ll)
        do (let ((x (binding-name (hp-car ll))))
             (declare (type u32 x))
             (when (h-symbolp x) (setq bound (hp-cons x bound)))
             (setq ll (hp-cdr ll))))
  (if (and (h-symbolp ll) (/= ll +nil+)) (hp-cons ll bound) bound))

(defun small-index (x)
  "the integer X; #xFFFFFFFF when it is none"
  (declare (type u32 x))
  (if (and (h-intp x) (/= (hp-u64-p x) 0) (< (hp-u64 x) #x7FFFFFFF)) (the u32 (hp-u64 x)) #xFFFFFFFF))
