;;;; emit.lisp - the decompiled program's text: types, declarations, statements and expressions of C99.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (DEC-EMIT-TYPES) the header: what the text needs of C, and the program's types. (DEC-EMIT-UNIT u) the head of a
;;;; translation unit: its includes, data and prototypes. (DEC-EMIT-FUNC f s) the function F, whose first statement is S
;;;; (DEC-STRUCTURE). (DEC-EMIT-RAW) the function in the tables as blocks of values, to debug.
;;;;
;;;; The text goes a byte at a time through DEC-OUT to *DEC-OUT-TEXT*, *DEC-OUT-END* bytes. DEC-OUT-RESET empties it.
;;;;
;;;; A value is bits of a width; an expression of C is a number of a type. DEC-EM-SHAPE says what the expression written
;;;; for a value is: whether the number is the value read as signed, as unsigned, or has only its low bits right, and
;;;; the type that C gives it. Each operation says what it needs of its operands, and DEC-EM-AS writes a cast only where
;;;; the shape is not that. Signed addition, subtraction, multiplication and shifts wrap in the program that is read;
;;;; the text leaves them signed where the types are, so it is compiled with -fwrapv (the header says so).
;;;;
;;;; A float constant is written with the fewest digits that read back as it: R. Burger, R. Dybvig, "Printing
;;;; Floating-Point Numbers Quickly and Accurately", PLDI 1996, https://doi.org/10.1145/231379.231397.

(in-package :core.dec)

;;; ---- the text ------------------------------------------------------------------------------------------------------

(defconstant +dec-out-cap+ 33554432)
(define-dec-fl-array *dec-out-text* 33554432 (unsigned-byte 8) "the text")
(declaim (type (unsigned-byte 32) *dec-out-end*) (type (unsigned-byte 8) *dec-out-full* *dec-em-dry*))
(defparameter *dec-out-end* 0 "its bytes")
(defparameter *dec-out-full* 0 "1: some did not fit")
(defparameter *dec-em-dry* 0 "1: nothing is written, only the variables that would be are marked")

(defun dec-out (byte)
  "BYTE more of the text"
  (declare (type (unsigned-byte 8) byte))
  (when (= *dec-em-dry* 0)
    (if (< *dec-out-end* +dec-out-cap+)
        (setf (aref *dec-out-text* *dec-out-end*) byte *dec-out-end* (1+ *dec-out-end*))
        (setq *dec-out-full* 1)))
  nil)

(defun dec-out-reset ()
  "no text"
  (setq *dec-out-end* 0 *dec-out-full* 0)
  nil)

(defmacro dec-say (&rest parts)
  "the bytes of each literal string, and the values of the other forms, which write text"
  `(progn ,@(loop for p in parts
                  append (if (stringp p) (loop for c across p collect `(dec-out ,(char-code c))) (list p)))
          nil))

(defmacro dec-say-line (&rest parts) `(dec-say ,@parts (dec-out 10)))

(defun dec-em-text (x)
  "the text X (DEC-TEXT)"
  (declare (type (unsigned-byte 32) x))
  (let ((i x))
    (declare (type (unsigned-byte 32) i))
    (loop (when (= (aref *dec-text* i) 0) (return))
          (dec-out (aref *dec-text* i))
          (setq i (1+ i))))
  nil)

(defun dec-em-digits (n base least)
  "N in BASE, with LEAST digits at least"
  (declare (type (unsigned-byte 64) n) (type (unsigned-byte 8) base least))
  (let ((unit 1) (count 1))
    (declare (type (unsigned-byte 64) unit) (type (unsigned-byte 8) count))
    (loop (when (and (< (floor n unit) base) (>= count least)) (return))
          (setq unit (wrap 64 (* unit base)) count (1+ count)))
    (loop (let ((d (mod (floor n unit) base)))
            (declare (type (unsigned-byte 8) d))
            (dec-out (if (< d 10) (+ 48 d) (+ 55 d))))
          (when (= unit 1) (return))
          (setq unit (floor unit base))))
  nil)
(defmacro dec-em-decimal (n) `(dec-em-digits ,n 10 1))
(defmacro dec-em-hex (n) `(dec-em-digits ,n 16 1))
(defmacro dec-em-address (n) `(dec-em-digits ,n 16 8))

(defun dec-em-indent (depth)
  (declare (type (unsigned-byte 32) depth))
  (dotimes (i depth) (dec-say "    "))
  nil)

;;; ---- types ---------------------------------------------------------------------------------------------------------

;; a type here is one of the table's (DT-) or a plain one, 65536 + 256 x its kind + its bytes
(defmacro dec-em-plain (kind bytes) `(logior 65536 (ash ,kind 8) ,bytes))
(defconstant +dec-em-bytes+ 13)        ; a kind of ours: an array of bytes, about which nothing else is known
(declaim (type (unsigned-byte 32) *dec-pointer-bytes*))
(defparameter *dec-pointer-bytes* 4 "the bytes of a pointer whose type does not say")

(defun dec-em-kind (ty)
  (declare (type (unsigned-byte 32) ty))
  (if (>= ty 65536) (logand (ash ty -8) 255) (if (= ty 0) 0 (dt-kind ty))))

(defun dec-em-bytes-of (ty)
  "the bytes of an object of the type TY, 0: not known"
  (declare (type (unsigned-byte 32) ty))
  (let ((x ty) (n 1))
    (declare (type (unsigned-byte 32) x) (type (unsigned-byte 64) n))
    (dotimes (i 8 0)
      (cond ((= x 0) (return 0))
            ((>= x 65536) (return (if (= (dec-em-kind x) +dec-em-bytes+) 0 (wrap 32 (* n (logand x 255))))))
            ((= (dt-kind x) +dec-ty-array+) (setq n (wrap 32 (* n (dt-len x))) x (dt-elem x)))
            ((and (= (dt-kind x) +dec-ty-ptr+) (= (dt-size x) 0)) (return (wrap 32 (* n *dec-pointer-bytes*))))
            (t (return (wrap 32 (* n (dt-size x)))))))))

(defun dec-em-elem (ty)
  "what a pointer or an array of the type TY has, 0: not known"
  (declare (type (unsigned-byte 32) ty))
  (if (>= ty 65536) 0 (dt-elem ty)))

(defun dec-em-word (width)
  "the plain type of a word of WIDTH bits of which nothing is known. WIDTH 0: of what a call left beside no value"
  (declare (type (unsigned-byte 8) width))
  (cond ((= width 1) (dec-em-plain +dec-ty-bool+ 1))
        ((= width 0) (dec-em-plain +dec-ty-uint+ 4))
        (t (dec-em-plain +dec-ty-uint+ (ash (+ width 7) -3)))))

(defun dec-em-scalar-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (let ((k (dec-em-kind ty)))
    (declare (type (unsigned-byte 8) k))
    (or (and (>= k +dec-ty-int+) (<= k +dec-ty-ptr+)) (= k +dec-ty-char+) (= k +dec-ty-word+))))

(defun dec-em-same-type-p (a b)
  "does C take A and B for one type?"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b))
    (declare (type (unsigned-byte 32) x y))
    (dotimes (i 8 nil)
      (when (= x y) (return t))
      (when (or (= x 0) (= y 0)) (return nil))
      (let ((j (dec-em-kind x)) (k (dec-em-kind y)))
        (declare (type (unsigned-byte 8) j k))
        (when (= j +dec-ty-word+) (setq j +dec-ty-uint+))
        (when (= k +dec-ty-word+) (setq k +dec-ty-uint+))
        (cond ((/= j k) (return nil))
              ((= j +dec-ty-ptr+) (setq x (dec-em-elem x) y (dec-em-elem y)))
              ((= j +dec-ty-void+) (return t))
              ((dec-em-scalar-p x) (return (= (dec-em-bytes-of x) (dec-em-bytes-of y))))
              (t (return nil)))))))

(defun dec-em-type-name (ty)
  "the name of a type that is no pointer, array or function"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (dec-em-kind ty)) (bits (* 8 (dec-em-bytes-of ty))))
    (declare (type (unsigned-byte 8) k) (type (unsigned-byte 64) bits))
    (cond ((or (= k 0) (= k +dec-ty-void+)) (dec-say "void"))
          ((= k +dec-ty-bool+) (dec-say "bool"))
          ((= k +dec-ty-char+) (dec-say "char"))
          ((= k +dec-em-bytes+) (dec-say "uint8_t"))
          ((= k +dec-ty-float+)
           (cond ((= bits 32) (dec-say "float")) ((= bits 64) (dec-say "double")) (t (dec-say "long double"))))
          ((= k +dec-ty-int+) (dec-say "int" (dec-em-decimal bits) "_t"))
          ((or (= k +dec-ty-uint+) (= k +dec-ty-word+)) (dec-say "uint" (dec-em-decimal bits) "_t"))
          ((/= (dt-name ty) 0) (dec-em-text (dt-name ty)))
          (t (dec-say "struct_" (dec-em-decimal ty)))))
  nil)

(defconstant +dec-em-chain+ 12) ; declarators inside one another
(define-dec-fl-array *dec-em-chain* 96 (unsigned-byte 32) "the pointers, arrays and functions of the declarators open")

(defun dec-em-declare (ty name length depth)
  "DEC-EM-DECLARE-STARS, of an object of the type TY itself"
  (declare (type (unsigned-byte 32) ty name length depth))
  (dec-em-declare-stars ty name length depth 0))

(defun dec-em-declare-stars (ty name length depth stars)
  "the declaration of NAME with the type TY, as a declarator of C. NAME: a text, 0 none, #xFFFFFFFF: what
   DEC-EM-DECLARED-NAME writes. LENGTH /= 0: of an array of so many bytes. DEPTH: how many declarations are open. STARS:
   of a pointer to TY, this deep: the table need not have that type"
  (declare (type (unsigned-byte 32) ty name length depth stars))
  (let ((n 0) (x ty) (base (* (min depth 7) +dec-em-chain+)))
    (declare (type (unsigned-byte 32) n x base))
    (loop
      (let ((k (dec-em-kind x)))
        (declare (type (unsigned-byte 8) k))
        (when (or (>= x 65536) (>= n +dec-em-chain+)
                  (not (or (= k +dec-ty-ptr+) (= k +dec-ty-array+) (= k +dec-ty-func+))))
          (return))
        (setf (aref *dec-em-chain* (+ base n)) x)
        (setq n (1+ n) x (dt-elem x))))
    (dec-em-type-name x)
    (when (or (> n 0) (/= name 0) (> stars 0)) (dec-out 32))
    (macrolet ((kind-at (i) `(dt-kind (aref *dec-em-chain* (+ base ,i)))))
      ;; the pointers, the innermost first; one to an array or a function needs brackets
      (loop for i of-type (unsigned-byte 32) from n downto 1
            do (when (= (kind-at (1- i)) +dec-ty-ptr+)
                 (when (and (< i n) (/= (kind-at i) +dec-ty-ptr+)) (dec-say "("))
                 (dec-say "*")))
      (when (> stars 0)
        (when (and (> n 0) (/= (kind-at 0) +dec-ty-ptr+)) (dec-say "("))
        (dotimes (i stars) (dec-say "*")))
      (cond ((= name #xFFFFFFFF) (dec-em-declared-name))
            ((/= name 0) (dec-em-text name)))
      (when (and (> stars 0) (> n 0) (/= (kind-at 0) +dec-ty-ptr+)) (dec-say ")"))
      (when (and (= (dec-em-kind ty) +dec-em-bytes+) (= stars 0))
        (dec-say "[" (if (/= length 0) (dec-em-decimal length) nil) "]"))
      (dotimes (i n)
        (let ((k (kind-at i)) (c (aref *dec-em-chain* (+ base i))))
          (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) c))
          (cond ((= k +dec-ty-ptr+)
                 (when (and (< (1+ i) n) (/= (kind-at (1+ i)) +dec-ty-ptr+)) (dec-say ")")))
                ((= k +dec-ty-array+) (dec-say "[" (if (/= (dt-len c) 0) (dec-em-decimal (dt-len c)) nil) "]"))
                (t (dec-em-parameters c (1+ depth))))))))
  nil)

(defun dec-em-parameters (ty depth)
  "the types of the parameters of the function type TY, in brackets"
  (declare (type (unsigned-byte 32) ty depth))
  (let ((m (dt-fields ty)) (first t))
    (declare (type (unsigned-byte 32) m))
    (dec-say "(")
    (when (= m 0) (dec-say "void"))
    (loop
      (when (or (= m 0) (> depth 6)) (return))
      (unless first (dec-say ", "))
      (dec-em-declare (if (or (= (dm-type m) 0) (= (dec-em-kind (dm-type m)) +dec-ty-void+)) (dec-em-word 32) (dm-type m)) (dm-name m) 0 depth)
      (setq first nil m (dm-next m)))
    (dec-say ")"))
  nil)

(defun dec-em-pointer-to (ty)
  "(TY *), a cast"
  (declare (type (unsigned-byte 32) ty))
  (if (= (dec-em-kind ty) 0)
      (dec-say "(void *)")
      (progn (dec-say "(") (dec-em-declare-stars ty 0 0 1 1) (dec-say ")")))
  nil)

(defun dec-em-type-name-deep (ty)
  "a type without a name after it"
  (declare (type (unsigned-byte 32) ty))
  (dec-em-declare ty 0 0 1)
  nil)

;;; ---- data and functions by address ---------------------------------------------------------------------------------

;; a datum: TYPE, NAME (0: made here) and SIZE of the uses (0: only its address is used). Another pass may put it first
(define-soa (dec-datum :conc-name dy-) 131071
  (addr (unsigned-byte 64)) (type (unsigned-byte 32)) (name (unsigned-byte 32)) (size (unsigned-byte 32))
  (unit (unsigned-byte 32)) (flags (unsigned-byte 8)))
(define-dec-fl-array *dec-em-data-at* 262144 (unsigned-byte 32) "open addressing: a datum by its address, 0 free")
(define-dec-fl-array *dec-em-func-unit* 65536 (unsigned-byte 32) "of a function: the last unit that declared it")
(declaim (type (unsigned-byte 32) *dec-em-refs*))
(defparameter *dec-em-refs* 0 "how many uses of data (DR-) are in the table")

(defmacro dec-em-hash (addr bits) `(ash (wrap 64 (* ,addr #x9E3779B97F4A7C15)) ,(- bits 64)))

(defun dec-datum-at (addr make)
  "the datum at ADDR, 0: none, or the table is full. MAKE 1: a new one, if there is none"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 8) make))
  (let ((slot (dec-em-hash addr 18)))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (k 262144 0)
      (let ((d (aref *dec-em-data-at* slot)))
        (declare (type (unsigned-byte 32) d))
        (cond ((= d 0)
               (when (= make 1)
                 (setq d (dy-alloc))
                 (when (/= d 0)
                   (setf (dy-addr d) addr (dy-type d) 0 (dy-name d) 0 (dy-size d) 0 (dy-unit d) 0 (dy-flags d) 0
                         (aref *dec-em-data-at* slot) d)))
               (return d))
              ((= (dy-addr d) addr) (return d))
              (t (setq slot (logand (1+ slot) 262143))))))))

(defun dec-datum-put (addr type name)
  "what another pass knows of the datum at ADDR -> the datum"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) type name))
  (let ((d (dec-datum-at addr 1)))
    (declare (type (unsigned-byte 32) d))
    (when (/= d 0)
      (when (/= type 0) (setf (dy-type d) type))
      (when (/= name 0) (setf (dy-name d) name)))
    d))

(defun dec-data-reset ()
  "no data: for a new program"
  (dy-reset)
  (dotimes (i 262144) (setf (aref *dec-em-data-at* i) 0))
  (setq *dec-em-refs* 0)
  nil)

(defun dec-em-index-data ()
  "the uses of data not read yet"
  (loop for r of-type (unsigned-byte 32) from (1+ *dec-em-refs*) to (dr-count)
        do (let ((d (dec-datum-at (dr-addr r) 1)))
             (declare (type (unsigned-byte 32) d))
             (when (and (/= d 0) (> (dr-size r) (dy-size d))) (setf (dy-size d) (dr-size r)))))
  (setq *dec-em-refs* (dr-count))
  nil)

(defun dec-em-func-name (f)
  (declare (type (unsigned-byte 32) f))
  (if (/= (df-name f) 0) (dec-em-text (df-name f)) (dec-say "func_" (dec-em-address (df-addr f))))
  nil)

(defun dec-em-datum-type (addr)
  "the type of the datum at ADDR"
  (declare (type (unsigned-byte 64) addr))
  (let ((d (dec-datum-at addr 1)))
    (declare (type (unsigned-byte 32) d))
    (when (and (/= d 0) (= (dy-type d) 0)) (setf (dy-type d) (dec-type-at addr)))
    (cond ((= d 0) (dec-em-plain +dec-em-bytes+ 0))
          ((/= (dy-type d) 0) (dy-type d))
          ((and (/= (dy-size d) 0) (<= (dy-size d) 8) (= (logcount (dy-size d)) 1))
           (dec-em-plain +dec-ty-uint+ (logand (dy-size d) 255)))
          (t (dec-em-plain +dec-em-bytes+ 0)))))

(defun dec-em-datum-name (addr)
  (declare (type (unsigned-byte 64) addr))
  (let ((d (dec-datum-at addr 0)) (f (dec-func-at addr)))
    (declare (type (unsigned-byte 32) d f))
    (cond ((/= f 0) (dec-em-func-name f))
          ((and (/= d 0) (/= (dy-name d) 0)) (dec-em-text (dy-name d)))
          (t (dec-say "D_" (dec-em-address addr)))))
  nil)

;;; ---- variables -----------------------------------------------------------------------------------------------------

(define-dec-fl-array *dec-em-type* 8192 (unsigned-byte 32) "of a variable: its type")
(define-dec-fl-array *dec-em-used* 8192 (unsigned-byte 8)
  "1: the text names it; 2: it is what a register held at the start")
(define-dec-fl-array *dec-em-saved* 8192 (unsigned-byte 8) "1: its old value is read, which another variable has")
(declaim (type (unsigned-byte 32) *dec-em-func* *dec-em-returns* *dec-em-declared*)
         (type (unsigned-byte 8) *dec-em-frame*)
         (type (signed-byte 64) *dec-em-frame-lo* *dec-em-frame-hi*))
(defparameter *dec-em-func* 0 "the function that is written")
(defparameter *dec-em-returns* 0 "the type it gives back")
(defparameter *dec-em-declared* 0 "what DEC-EM-DECLARED-NAME names")
(defparameter *dec-em-frame* 0 "1: the text names the frame")
(defparameter *dec-em-frame-lo* 0 "the frame's first byte that no variable has")
(defparameter *dec-em-frame-hi* 0 "the byte after its last")

(defun dec-em-variable (x)
  "the name of the variable X"
  (declare (type (unsigned-byte 32) x))
  (setf (aref *dec-em-used* x) (logior (aref *dec-em-used* x) 1))
  (when (= (aref *dec-em-saved* x) 1) (dec-say "old_"))
  (let ((at (dx-index x)))
    (declare (type (unsigned-byte 32) at))
    (cond ((/= (dx-name x) 0) (dec-em-text (dx-name x)))
          ((= (dx-kind x) +dec-var-param+) (dec-say "arg" (dec-em-decimal at)))
          ((= (dx-kind x) +dec-var-stack+)
           (if (logbitp 31 at)
               (dec-say "local_" (dec-em-hex (- 4294967296 at)))
               (dec-say "stack_" (dec-em-hex at))))
          (t (dec-say "var_" (dec-em-decimal x)))))
  nil)

(declaim (type (unsigned-byte 8) *dec-em-declares*))
(defparameter *dec-em-declares* 0 "what *DEC-EM-DECLARED* is: 0 a variable, 1 a datum, 2 a function, 3 a member, 4 a function with its parameters, 5 the
   number of a parameter that has no variable")
(declaim (type (unsigned-byte 32) *dec-em-head-args*))
(defparameter *dec-em-head-args* 0 "of a function with its parameters: how many, where its type does not say")
(defun dec-em-declared-name ()
  "the name in the declaration that DEC-EM-DECLARE writes"
  (case *dec-em-declares*
    (0 (dec-em-variable *dec-em-declared*))
    (1 (dec-em-datum-name (dy-addr *dec-em-declared*)))
    (3 (dec-em-member-name *dec-em-declared*))
    (4 (dec-em-head-name *dec-em-declared* *dec-em-head-args*))
    (5 (dec-say "arg" (dec-em-decimal *dec-em-declared*)))
    (otherwise (dec-em-func-name *dec-em-declared*)))
  nil)

(defun dec-em-stack-variable (at)
  "the variable that has the byte AT of the frame, 0: none"
  (declare (type (signed-byte 64) at))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
          do (when (= (dx-kind x) +dec-var-stack+)
               (let ((lo (sext 32 (dx-index x))))
                 (declare (type (signed-byte 64) lo))
                 (when (and (>= at lo) (< at (+ lo (max 1 (dx-size x))))) (setq r x) (return)))))
    r))

;;; ---- what the expression of a value is -----------------------------------------------------------------------------

;; a shape: 64 bits. Its kind; of an integer: is the number the value read as signed, as unsigned, is C's type unsigned,
;; and that type's bits after the promotions; of a pointer: what it points to
(defconstant +dec-sh-int+ 1) (defconstant +dec-sh-float+ 2) (defconstant +dec-sh-ptr+ 3) (defconstant +dec-sh-other+ 4)
(defmacro dec-shape (kind signed unsigned type-unsigned bits ty)
  `(logior ,kind (ash ,signed 3) (ash ,unsigned 4) (ash ,type-unsigned 5) (ash ,bits 8) (ash ,ty 16)))
(defmacro dec-sh-kind (s) `(logand ,s 7))
(defmacro dec-sh-signed (s) `(logand (ash ,s -3) 1))
(defmacro dec-sh-unsigned (s) `(logand (ash ,s -4) 1))
(defmacro dec-sh-tu (s) `(logand (ash ,s -5) 1))
(defmacro dec-sh-bits (s) `(logand (ash ,s -8) 255))
(defmacro dec-sh-to (s) `(logand (ash ,s -16) #xFFFFFFFF))
(define-dec-fl-array *dec-em-shape* 65536 (unsigned-byte 64) "the shapes found, 0: not yet")

(defun dec-em-shape-of-type (ty width)
  "the shape of an object of the type TY that holds a value of WIDTH bits"
  (declare (type (unsigned-byte 32) ty) (type (unsigned-byte 8) width))
  (let* ((k (dec-em-kind ty)) (bits (min 128 (* 8 (dec-em-bytes-of ty)))) (c (max 32 bits)))
    (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) bits c))
    (cond ((or (= k +dec-ty-bool+) (= width 1)) (dec-shape +dec-sh-int+ 1 1 0 (if (= k +dec-ty-bool+) 32 c) 0))
          ((= k +dec-ty-int+) (dec-shape +dec-sh-int+ 1 0 0 c 0))
          ((or (= k +dec-ty-uint+) (= k +dec-ty-word+))
           (dec-shape +dec-sh-int+ (if (> width bits) 1 0) 1 (if (>= bits 32) 1 0) c 0))
          ;; whether a char is signed is the compiler's choice: only its bits are known
          ((= k +dec-ty-char+) (dec-shape +dec-sh-int+ 0 0 0 32 0))
          ((= k +dec-ty-float+) (dec-shape +dec-sh-float+ 0 0 0 bits 0))
          ((or (= k +dec-ty-ptr+) (= k +dec-ty-array+)) (dec-shape +dec-sh-ptr+ 0 1 0 width (dec-em-elem ty)))
          ((= k +dec-em-bytes+) (dec-shape +dec-sh-ptr+ 0 1 0 width (dec-em-plain +dec-ty-uint+ 1)))
          ((= k +dec-ty-func+) (dec-shape +dec-sh-ptr+ 0 1 0 width ty))
          (t (dec-shape +dec-sh-other+ 0 0 0 0 0)))))

(defun dec-em-literal-plain-p (x)
  "is X written in decimal? A small number, or a round one"
  (declare (type (unsigned-byte 64) x))
  (or (< x 10000) (and (< x 10000000) (= (mod x 100) 0))))

(defun dec-em-near-zero-p (v)
  "is the constant V a small negative number?"
  (declare (type (unsigned-byte 32) v))
  (let ((n (dec-signed v)))
    (declare (type (signed-byte 64) n))
    (and (< n 0) (>= n -65536) (> (dv-width v) 1))))

(defun dec-em-literal-shape (v mask)
  "the shape of the constant V where only its bits count; MASK 1: of an operand of & | ^"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) mask))
  (let* ((w (dv-width v)) (x (dv-imm v)) (top (and (> w 1) (logbitp (1- (min w 64)) x))))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) x))
    (cond ((and (dec-em-near-zero-p v) (or (= mask 0) (>= w 32))) ; -4, or ~3
           (dec-shape +dec-sh-int+ 1 0 0 32 0))
          (t (dec-shape +dec-sh-int+ (if top 0 1) 1
                        (if (or (and (> x #x7FFFFFFF) (<= x #xFFFFFFFF)) (logbitp 63 x)) 1 0)
                        (if (> x #xFFFFFFFF) 64 32) 0)))))

(defun dec-em-pointer-value-p (v)
  "is V a constant address?"
  (declare (type (unsigned-byte 32) v))
  (and (= (dv-var v) 0)
       (or (= (dv-op v) (dop addr))
           (and (dec-const-p v) (/= (dv-imm v) 0) (= (dec-em-kind (dv-type v)) +dec-ty-ptr+)
                (/= (dec-segment-of (dv-imm v)) 0)))))

(defun dec-em-string-p (v)
  "is V the address of a text? Printable bytes that a 0 ends, which nothing writes"
  (declare (type (unsigned-byte 32) v))
  (let* ((at (dv-imm v)) (to (if (= (dv-type v) 0) 0 (dec-em-elem (dv-type v)))) (k (dec-em-kind to))
         (least (if (dec-code-p at) 4 1)) (n 0))
    (declare (type (unsigned-byte 64) at) (type (unsigned-byte 32) to n least) (type (unsigned-byte 8) k))
    (and (dec-em-pointer-value-p v) (dec-constant-p at) (= (dec-func-at at) 0)
         (or (= to 0) (= k +dec-ty-char+) (= k +dec-ty-void+) (and (dec-em-scalar-p to) (= (dec-em-bytes-of to) 1)))
         (loop
           (let ((b (if (dec-image-has-p (+ at n) 1) (dec-image-byte (+ at n)) 1)))
             (declare (type (unsigned-byte 8) b))
             (cond ((= b 0) (return (>= n least)))
                   ((not (or (and (>= b 32) (< b 127)) (and (>= b 9) (<= b 13)) (= b 27))) (return nil))
                   ((> n 4000) (return nil)))
             (setq n (1+ n)))))))

(defmacro dec-em-float-op-p (op)
  "does OP give a float?"
  `(dec-sr-op-in ,op fadd fsub fmul fdiv fneg fabs fsqrt fma itof utof ftof))

(defun dec-em-operand-shape (x mask width)
  "the shape of the operand X of an operation on words of WIDTH bits, cast to an integer if it is none"
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) mask width))
  (let ((s (if (and (dec-const-p x) (= (dv-var x) 0) (not (dec-em-pointer-value-p x)))
               (dec-em-literal-shape x mask)
               (dec-em-shape x))))
    (declare (type (unsigned-byte 64) s))
    (if (= (dec-sh-kind s) +dec-sh-int+)
        s
        (dec-shape +dec-sh-int+ 0 1 (if (>= width 32) 1 0) (max 32 width) 0))))

(defun dec-em-joined (a b width)
  "the type C gives an operation on A and B, of which one is made WIDTH bits if neither is: 256 unsigned + its bits"
  (declare (type (unsigned-byte 64) a b) (type (unsigned-byte 8) width))
  (let* ((i (dec-sh-bits a)) (j (dec-sh-bits b)) (bits (max i j)) (u 0))
    (declare (type (unsigned-byte 32) i j bits u))
    (if (< bits width)
        (setq bits width u (dec-sh-unsigned a))
        (setq u (logior (if (= i bits) (dec-sh-tu a) 0) (if (= j bits) (dec-sh-tu b) 0))))
    (logior (ash u 8) bits)))

(defmacro dec-em-exact (type width)
  "the shape of an integer of the type TYPE (DEC-EM-JOINED) whose WIDTH low bits are right"
  `(let* ((j ,type) (w ,width) (u (ash j -8)) (bits (logand j 255)))
     (declare (type (unsigned-byte 32) j u bits) (type (unsigned-byte 8) w))
     (if (= bits w)
         (dec-shape +dec-sh-int+ (- 1 u) u u bits 0)
         (dec-shape +dec-sh-int+ 0 0 u bits 0))))

;; what is called and is no function of the program: where, or its name, and what it gives back as the first call took it
(defconstant +dec-em-asked-cap+ 4096)
(defconstant +dec-em-asked-text+ (ash 1 63)) ; a name of the program's text, not an address
(declaim (type (simple-array (unsigned-byte 64) (4096)) *dec-em-asked*) (type (simple-array (unsigned-byte 32) (4096)) *dec-em-asked-type*)
         (type (unsigned-byte 32) *dec-em-asked-n*))
(defparameter *dec-em-asked* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *dec-em-asked-type* (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-em-asked-n* 0)

(defun dec-em-ask (what v)
  "WHAT is called by V, or is V's name -> the type that the header declares for what it gives back: a float or a word"
  (declare (type (unsigned-byte 64) what) (type (unsigned-byte 32) v))
  (let ((ty 0))
    (declare (type (unsigned-byte 32) ty))
    (dotimes (k *dec-em-asked-n*)
      (when (= (aref *dec-em-asked* k) what) (setq ty (aref *dec-em-asked-type* k)) (return)))
    (when (= ty 0)
      (setq ty (if (= (dec-em-kind (dv-type v)) +dec-ty-float+)
                   (dec-em-plain +dec-ty-float+ (ash (dv-width v) -3))
                   (dec-em-word *dec-address-bits*)))
      (when (< *dec-em-asked-n* +dec-em-asked-cap+)
        (setf (aref *dec-em-asked* *dec-em-asked-n*) what (aref *dec-em-asked-type* *dec-em-asked-n*) ty)
        (setq *dec-em-asked-n* (1+ *dec-em-asked-n*))))
    ty))

(defun dec-em-call-type (v)
  "the type that the call V gives back"
  (declare (type (unsigned-byte 32) v))
  (let* ((to (dv-a v)) (f (if (and (/= to 0) (dec-em-pointer-value-p to)) (dec-func-at (dv-imm to)) 0))
         (ty (if (/= f 0) (df-type f) 0)))
    (declare (type (unsigned-byte 32) to f ty))
    (when (and (= f 0) (/= to 0) (not (dec-em-pointer-value-p to)) (= (dv-var to) 0) (= (dec-em-kind (dv-type to)) +dec-ty-ptr+))
      (setq ty (dec-em-elem (dv-type to))))
    (cond ((and (= (dec-em-kind ty) +dec-ty-func+) (/= (dec-em-kind (dt-elem ty)) 0)
                (/= (dec-em-kind (dt-elem ty)) +dec-ty-void+))
           (dt-elem ty))
          ;; one that is not in the program, or whose type is not known: what it is declared with
          ((and (= f 0) (or (= to 0) (dec-em-pointer-value-p to)))
           (dec-em-ask (if (= to 0) +dec-em-asked-text+ (logandc2 (dv-imm to) +dec-em-asked-text+)) v))
          ((/= f 0) (dec-em-word 32))
          ((/= (dv-type v) 0) (dv-type v))
          (t (dec-em-word (dv-width v))))))

(defun dec-em-swap-p (v)
  "are the operands of V written the other way round? A constant goes to the right"
  (declare (type (unsigned-byte 32) v))
  (let ((a (dv-a v)) (b (dv-b v)))
    (declare (type (unsigned-byte 32) a b))
    (and (dec-op-comm-p (dv-op v)) (dec-const-p a) (= (dv-var a) 0) (not (and (dec-const-p b) (= (dv-var b) 0))))))

(defun dec-em-find-shape (v)
  "DEC-EM-SHAPE, worked out"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (w (dv-width v)) (a (dv-a v)) (b (dv-b v)) (x (dv-var v)))
    (declare (type (unsigned-byte 8) op w) (type (unsigned-byte 32) a b x))
    (when (and (= (aref *dec-op-args* op) 2) (dec-em-swap-p v)) (setq b a a (dv-b v)))
    (cond
      ((and (/= x 0) (not (and (= op (dop stack)) (= (dx-kind x) +dec-var-stack+))))
       (dec-em-shape-of-type (aref *dec-em-type* x) w))
      ((dec-em-pointer-value-p v)
       (if (dec-em-string-p v)
           (dec-shape +dec-sh-ptr+ 0 1 0 w (dec-em-plain +dec-ty-char+ 1))
           (let ((f (dec-func-at (dv-imm v))) (ty 0))
             (declare (type (unsigned-byte 32) f ty))
             (setq ty (if (/= f 0) (df-type f) (dec-em-datum-type (dv-imm v))))
             (when (or (= (dec-em-kind ty) +dec-ty-array+)) (setq ty (dec-em-elem ty)))
             (when (= (dec-em-kind ty) +dec-em-bytes+) (setq ty (dec-em-plain +dec-ty-uint+ 1)))
             (dec-shape +dec-sh-ptr+ 0 1 0 w ty))))
      ((= op (dop const)) (dec-em-literal-shape v 0))
      ((= op (dop stack)) (dec-shape +dec-sh-ptr+ 0 1 0 w (dec-em-pointed v)))
      ((dec-em-pointer-sum-p v) (dec-shape +dec-sh-ptr+ 0 1 0 w (dec-em-pointed v)))
      ((dec-sr-op-in op add sub mul)
       (dec-em-exact (dec-em-joined (dec-em-operand-shape a 0 w) (dec-em-operand-shape b 0 w) w) w))
      ((dec-sr-op-in op and or xor)
       (let* ((s (dec-em-operand-shape a 1 w)) (r (dec-em-operand-shape b 1 w)) (type (dec-em-joined s r w))
              (signed (logand (dec-sh-signed s) (dec-sh-signed r)))
              (unsigned (logand (dec-sh-unsigned s) (dec-sh-unsigned r)))
              (small (logior (logand (dec-sh-signed s) (dec-sh-unsigned s))
                               (logand (dec-sh-signed r) (dec-sh-unsigned r)))))
         (declare (type (unsigned-byte 64) s r) (type (unsigned-byte 32) type signed unsigned small))
         (cond ((and (= op (dop and)) (= small 1))      ; of something with a clear top bit
                (dec-shape +dec-sh-int+ 1 1 (ash type -8) (logand type 255) 0))
               ((= (logand type 255) w)
                (let ((u (ash type -8)))
                  (declare (type (unsigned-byte 32) u))
                  (dec-shape +dec-sh-int+ (logior (- 1 u) (logand signed unsigned)) (logior u (logand signed unsigned))
                             u w 0)))
               (t (when (= op (dop and)) (setq unsigned (logior (dec-sh-unsigned s) (dec-sh-unsigned r))))
                  (when (and (> type 255) (= unsigned 0)) (setq signed 0)) ; an unsigned type has no negative number
                  (dec-shape +dec-sh-int+ signed unsigned (ash type -8) (logand type 255) 0)))))
      ((dec-sr-op-in op neg shl)
       (let ((s (dec-em-operand-shape a 0 w))) (declare (type (unsigned-byte 64) s))
         (dec-em-exact (dec-em-joined s s w) w)))
      ((and (= op (dop not)) (= w 1)) (dec-shape +dec-sh-int+ 1 1 0 32 0))
      ((= op (dop not))
       (let* ((s (dec-em-operand-shape a 1 w)) (type (dec-em-joined s s w)))
         (declare (type (unsigned-byte 64) s) (type (unsigned-byte 32) type))
         (if (= (logand type 255) w)
             (dec-em-exact type w)
             (dec-shape +dec-sh-int+ (dec-sh-signed s) 0 (ash type -8) (logand type 255) 0))))
      ((dec-sr-op-in op shr sar bits)
       (let* ((from (dv-width a)) (s (dec-em-operand-shape a 0 from)) (un (= op (dop shr)))
              (n (if (dec-const-p b) (dv-imm b) 255)) (cast nil))
         (declare (type (unsigned-byte 8) from) (type (unsigned-byte 64) s n))
         (setq cast (or (and (>= n (dec-sh-bits s)) (< (dec-sh-bits s) from))
                        (and un (= (dec-sh-unsigned s) 0)) (and (= op (dop sar)) (= (dec-sh-signed s) 0))))
         (when cast
           (setq s (if (or un (and (= op (dop bits)) (or (= (dec-sh-unsigned s) 1) (= (dec-sh-signed s) 0))))
                       (dec-shape +dec-sh-int+ 0 1 (if (>= from 32) 1 0) (max 32 from) 0)
                       (dec-shape +dec-sh-int+ 1 0 0 (max 32 from) 0))))
         (cond (un (dec-shape +dec-sh-int+ (if (and (/= n 0) (/= n 255)) 1 (dec-sh-signed s)) 1 (dec-sh-tu s)
                              (dec-sh-bits s) 0))
               ((= op (dop sar)) (dec-shape +dec-sh-int+ 1 (dec-sh-unsigned s) (dec-sh-tu s) (dec-sh-bits s) 0))
               ((= w 1) (dec-shape +dec-sh-int+ 1 1 (dec-sh-tu s) (dec-sh-bits s) 0))
               ;; the top bits of a number that is right are right; of others only as many as asked for
               ((= (+ n w) from)
                (dec-shape +dec-sh-int+ (dec-sh-signed s) (dec-sh-unsigned s) (dec-sh-tu s) (dec-sh-bits s) 0))
               (t (dec-em-exact (logior (ash (dec-sh-tu s) 8) (dec-sh-bits s)) w)))))
      ((= op (dop trunc))
       (let ((s (dec-em-operand-shape a 0 (dv-width a)))) (declare (type (unsigned-byte 64) s))
         (if (= w 1)
             (dec-shape +dec-sh-int+ 1 1 (dec-sh-tu s) (dec-sh-bits s) 0) ; x & 1
             (dec-em-exact (logior (ash (dec-sh-tu s) 8) (dec-sh-bits s)) w))))
      ((= op (dop zext))
       (let ((s (dec-em-operand-shape a 0 (dv-width a))))
         (declare (type (unsigned-byte 64) s))
         (if (= (dec-sh-unsigned s) 1)
             (dec-shape +dec-sh-int+ 1 1 (dec-sh-tu s) (dec-sh-bits s) 0)
             (dec-shape +dec-sh-int+ 1 1 (if (>= (dv-width a) 32) 1 0) (max 32 (dv-width a)) 0))))
      ((= op (dop sext))
       (let ((s (dec-em-operand-shape a 0 (dv-width a))))
         (declare (type (unsigned-byte 64) s))
         (cond ((= (dv-width a) 1) (dec-shape +dec-sh-int+ 1 0 0 32 0))
               ((= (dec-sh-signed s) 1) (dec-shape +dec-sh-int+ 1 (dec-sh-unsigned s) (dec-sh-tu s) (dec-sh-bits s) 0))
               (t (dec-shape +dec-sh-int+ 1 0 0 (max 32 (dv-width a)) 0)))))
      ((= op (dop concat)) (dec-shape +dec-sh-int+ 0 1 (if (>= w 32) 1 0) (max 32 w) 0))
      ((dec-sr-op-in op sdiv srem udiv urem)
       ;; each operand as it is where it is right, else cast to the width
       (let* ((signed (dec-sr-op-in op sdiv srem)) (bits 32) (u 0))
         (declare (type (unsigned-byte 32) bits u))
         (dotimes (k 2)
           (let* ((s (dec-em-operand-shape (if (= k 0) a b) 0 w))
                  (plain (if signed
                             (and (= (dec-sh-signed s) 1) (= (dec-sh-tu s) 0))
                             (= (dec-sh-unsigned s) 1))))
             (declare (type (unsigned-byte 64) s))
             (setq bits (max bits (if plain (dec-sh-bits s) w))
                   u (logior u (if plain (dec-sh-tu s) (if (and (not signed) (>= w 32)) 1 0))))))
         ;; -128 / -1 is no signed byte
         (if signed
             (dec-shape +dec-sh-int+ (if (or (>= w 32) (= op (dop srem))) 1 0) 0 0 bits 0)
             (dec-shape +dec-sh-int+ 0 1 u bits 0))))
      ((dec-sr-op-in op mulhu rol bswap) (dec-shape +dec-sh-int+ 0 1 (if (>= w 32) 1 0) (max 32 w) 0))
      ((= op (dop mulhs)) (dec-shape +dec-sh-int+ 1 0 0 (max 32 w) 0))
      ((dec-sr-op-in op clz ctz popcnt undef clobber) (dec-shape +dec-sh-int+ 1 1 0 32 0))
      ((dec-op-bool-p op) (dec-shape +dec-sh-int+ 1 1 0 32 0))
      ((= op (dop select)) (dec-em-select-shape v))
      ((dec-em-float-op-p op) (dec-shape +dec-sh-float+ 0 0 0 w 0))
      ((= op (dop ftoi)) (dec-shape +dec-sh-int+ 1 0 0 (max 32 w) 0))
      ((= op (dop ftou)) (dec-shape +dec-sh-int+ 0 1 (if (>= w 32) 1 0) (max 32 w) 0))
      ((= op (dop copy)) (dec-em-shape a))
      ((= op (dop load)) (dec-em-shape-of-type (dec-em-access-type a (dv-type v) w) w))
      ((= op (dop call)) (dec-em-shape-of-type (dec-em-call-type v) w))
      ((and (= op (dop result)) (= (dv-var a) 0) (/= (dv-type v) 0)) (dec-em-shape-of-type (dv-type v) w))
      (t (dec-em-shape-of-type (if (/= (dv-type v) 0) (dv-type v) (dec-em-word w)) w)))))

(defun dec-em-select-shape (v)
  (declare (type (unsigned-byte 32) v))
  (let* ((w (dv-width v)) (s (dec-em-shape (dv-b v))) (r (dec-em-shape (dv-c v))) (k (dec-em-kind (dv-type v))))
    (declare (type (unsigned-byte 8) w k) (type (unsigned-byte 64) s r))
    (cond ((= k +dec-ty-ptr+) (dec-em-shape-of-type (dv-type v) w))
          ((or (= k +dec-ty-float+) (and (= (dec-sh-kind s) +dec-sh-float+) (= (dec-sh-kind r) +dec-sh-float+)))
           (dec-shape +dec-sh-float+ 0 0 0 w 0))
          (t (setq s (dec-em-operand-shape (dv-b v) 0 w) r (dec-em-operand-shape (dv-c v) 0 w))
             (let* ((type (dec-em-joined s r 0)) (signed (logand (dec-sh-signed s) (dec-sh-signed r)))
                    (unsigned (logand (dec-sh-unsigned s) (dec-sh-unsigned r))) (u (ash type -8)))
               (declare (type (unsigned-byte 32) type signed unsigned u))
               ;; a negative number in an unsigned type is no longer that number
               (when (and (= u 1) (= unsigned 0)) (setq signed 0))
               (when (= (logand type 255) w)
                 (setq signed (logior signed (- 1 u)) unsigned (logior unsigned u)))
               (if (and (= (logior signed unsigned) 0) (< (logand type 255) w))
                   ;; one is negative in a type that the other makes unsigned: each in a type of the width
                   (dec-em-exact (logior (if (and (= (dec-sh-unsigned s) 0) (= (dec-sh-unsigned r) 0)) 0 256) w) w)
                   (dec-shape +dec-sh-int+ signed unsigned u (logand type 255) 0)))))))

(defun dec-em-select-wide-p (v)
  "does each of the two values of V need a cast to its width (DEC-EM-SELECT-SHAPE)?"
  (declare (type (unsigned-byte 32) v))
  (let ((w (dv-width v)))
    (declare (type (unsigned-byte 8) w))
    (and (> w 32) (= (dec-sh-bits (dec-em-shape v)) w)
         (< (dec-sh-bits (dec-em-operand-shape (dv-b v) 0 w)) w)
         (< (dec-sh-bits (dec-em-operand-shape (dv-c v) 0 w)) w))))

(defun dec-em-shape (v)
  "what the expression written for V is, before a cast"
  (declare (type (unsigned-byte 32) v))
  (when (= (aref *dec-em-shape* v) 0) (setf (aref *dec-em-shape* v) (dec-em-find-shape v)))
  (aref *dec-em-shape* v))

;;; ---- addresses: a field, an element, or a cast ---------------------------------------------------------------------

;; an address taken apart: BASE + INDEX x SCALE + OFF
(declaim (type (unsigned-byte 32) *dec-em-base* *dec-em-idx* *dec-em-scale* *dec-em-object* *dec-em-end* *dec-em-steps*)
         (type (unsigned-byte 8) *dec-em-mode*) (type (signed-byte 64) *dec-em-off*))
(defparameter *dec-em-base* 0) (defparameter *dec-em-idx* 0) (defparameter *dec-em-scale* 0)
(defparameter *dec-em-off* 0)
(defparameter *dec-em-mode* 0 "the base: 0 a value, 1 a datum, 2 a variable of the stack, 3 the frame, 4 a pointer")
(defparameter *dec-em-object* 0 "that variable")
(defparameter *dec-em-end* 0 "the type of what a way leads to")
;; the ways from the bases to what is wanted, of the accesses open: a field's member, or an index and a number to add
(defconstant +dec-step-first+ 1) (defconstant +dec-step-field+ 2) (defconstant +dec-step-index+ 3)
(defconstant +dec-step-base+ 4)
(defparameter *dec-em-steps* 0 "the steps in use")
(define-dec-fl-array *dec-em-step-kind* 1024 (unsigned-byte 8) "what a step is")
(define-dec-fl-array *dec-em-step-at* 1024 (unsigned-byte 32) "its member, or the value of its index, 0 none")
(define-dec-fl-array *dec-em-step-n* 1024 (signed-byte 64) "the number added to that")

(defun dec-em-scaled-p (v)
  "is V, written where it is read, a product by a constant?"
  (declare (type (unsigned-byte 32) v))
  (and (= (dv-var v) 0) (dec-sr-op-in (dv-op v) shl mul) (dec-const-p (dv-b v)) (< (dv-imm (dv-b v)) 65536)
       (or (= (dv-op v) (dop mul)) (< (dv-imm (dv-b v)) 16))))

(defun dec-em-pointer-p (v)
  "is the expression of V a pointer?"
  (declare (type (unsigned-byte 32) v))
  (= (dec-sh-kind (dec-em-shape v)) +dec-sh-ptr+))

(defun dec-em-offset-p (v)
  "is V a constant that is an offset from an address, not an address itself?"
  (declare (type (unsigned-byte 32) v))
  (and (dec-const-p v) (= (dv-var v) 0) (< (abs (dec-signed v)) 1073741824)))

(defun dec-em-split (addr)
  "ADDR as *DEC-EM-BASE* + *DEC-EM-IDX* x *DEC-EM-SCALE* + *DEC-EM-OFF*, and what the base is"
  (declare (type (unsigned-byte 32) addr))
  (let ((x addr) (off 0) (idx 0) (scale 0) (mode 0) (object 0))
    (declare (type (unsigned-byte 32) x idx scale object) (type (signed-byte 64) off) (type (unsigned-byte 8) mode))
    (dotimes (i 16)
      (let ((op (dv-op x)) (a (dv-a x)) (b (dv-b x)))
        (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) a b))
        (cond ((/= (dv-var x) 0) (return))
              ((= op (dop copy)) (setq x a))
              ((and (dec-sr-op-in op add sub) (dec-em-offset-p b))
               (setq off (if (= op (dop add)) (+ off (dec-signed b)) (- off (dec-signed b))) x a))
              ((and (= op (dop add)) (= idx 0))
               (let ((by 0))
                 (declare (type (unsigned-byte 32) by))
                 (cond ((dec-em-scaled-p b) (setq by b x a))
                       ((dec-em-scaled-p a) (setq by a x b))
                       ((and (dec-em-pointer-p a) (not (dec-em-pointer-p b))) (setq by b x a))
                       ((and (dec-em-pointer-p b) (not (dec-em-pointer-p a))) (setq by a x b))
                       (t (return)))
                 (if (dec-em-scaled-p by)
                     (setq idx (dv-a by)
                           scale (if (= (dv-op by) (dop mul)) (logand (dv-imm (dv-b by)) 65535)
                                     (ash 1 (logand (dv-imm (dv-b by)) 15))))
                     (setq idx by scale 1))))
              (t (return)))))
    (cond ((dec-em-pointer-value-p x) (setq mode 1))
          ((and (= (dv-op x) (dop stack)) (or (= (dv-var x) 0) (= (dx-kind (dv-var x)) +dec-var-stack+)))
           (setq object (if (/= (dv-var x) 0) (dv-var x) (dec-em-stack-variable (+ off (sext 64 (dv-imm x)))))
                 off (+ off (sext 64 (dv-imm x))))
           (if (/= object 0)
               (setq mode 2 off (- off (sext 32 (dx-index object))))
               (setq mode 3)))
          ((dec-em-pointer-p x) (setq mode 4)))
    (setq *dec-em-base* x *dec-em-off* off *dec-em-idx* idx *dec-em-scale* scale *dec-em-mode* mode
          *dec-em-object* object))
  nil)

(defun dec-em-step (kind at n)
  (declare (type (unsigned-byte 8) kind) (type (unsigned-byte 32) at) (type (signed-byte 64) n))
  (when (< *dec-em-steps* 1024)
    (setf (aref *dec-em-step-kind* *dec-em-steps*) kind (aref *dec-em-step-at* *dec-em-steps*) at
          (aref *dec-em-step-n* *dec-em-steps*) n)
    (setq *dec-em-steps* (1+ *dec-em-steps*)))
  nil)

(defun dec-em-member-at (ty off)
  "the member of the struct TY that has the byte OFF, 0: none. One that begins inside another is not declared"
  (declare (type (unsigned-byte 32) ty) (type (signed-byte 64) off))
  (let ((m (dt-fields ty)) (end (if (/= (dt-base ty) 0) (dec-em-bytes-of (dt-base ty)) 0)))
    (declare (type (unsigned-byte 32) m end))
    (loop
      (when (= m 0) (return 0))
      (when (>= (dm-offset m) end)
        (let ((size (max 1 (dec-em-bytes-of (dm-type m)))))
          (declare (type (unsigned-byte 32) size))
          (when (and (>= off (dm-offset m)) (< off (+ (dm-offset m) size))) (return m))
          (setq end (wrap 32 (+ (dm-offset m) size)))))
      (setq m (dm-next m)))))

(defun dec-em-way (addr want width access)
  "how C names what is at ADDR: a base and steps from it, after the *DEC-EM-STEPS* in use. ACCESS 1: an object of WIDTH
   bits is read or written there, whose type may be WANT; 0: its address is meant, of the type WANT, 0: of any
   -> is there a way? *DEC-EM-END* is the type it leads to"
  (declare (type (unsigned-byte 32) addr want) (type (unsigned-byte 8) width access))
  (dec-em-split addr)
  (let ((ty 0) (off *dec-em-off*) (idx *dec-em-idx*) (scale *dec-em-scale*) (found nil))
    (declare (type (unsigned-byte 32) ty idx scale) (type (signed-byte 64) off))
    (case *dec-em-mode*
      (1 (setq ty (if (/= (dec-func-at (dv-imm *dec-em-base*)) 0) 0 (dec-em-datum-type (dv-imm *dec-em-base*)))))
      (2 (setq ty (aref *dec-em-type* *dec-em-object*)))
      (4 (setq ty (dec-sh-to (dec-em-shape *dec-em-base*)))
         (let ((size (dec-em-bytes-of ty)) (n 0))
           (declare (type (unsigned-byte 32) size) (type (signed-byte 64) n))
           (when (> size 0) (setq n (floor off size)))
           (cond ((and (/= idx 0) (= scale size))
                  (dec-em-step +dec-step-first+ idx n)
                  (setq off (- off (* n size)) idx 0))
                 (t (dec-em-step +dec-step-first+ 0 n)
                    (setq off (- off (* n size)))))))
      (otherwise nil))
    (dotimes (i 12)
      (let ((k (dec-em-kind ty)))
        (declare (type (unsigned-byte 8) k))
        (when (or (= k 0) (< off 0)) (return))
        (when (and (= off 0) (= idx 0)
                   (if (= access 1)
                       (and (dec-em-scalar-p ty) (= (* 8 (dec-em-bytes-of ty)) (max 8 width)))
                       (or (and (= want 0) (/= k +dec-ty-array+)) (dec-em-same-type-p ty want))))
          (setq found t)
          (return))
        (cond ((or (= k +dec-ty-struct+) (= k +dec-ty-class+))
               (if (and (/= (dt-base ty) 0) (< off (dec-em-bytes-of (dt-base ty))))
                   (progn (dec-em-step +dec-step-base+ 0 0) (setq ty (dt-base ty)))
                   (let ((m (dec-em-member-at ty off)))
                     (declare (type (unsigned-byte 32) m))
                     (when (= m 0) (return))
                     (dec-em-step +dec-step-field+ m 0)
                     (setq off (- off (dm-offset m)) ty (dm-type m)))))
              ((= k +dec-ty-array+)
               (let* ((size (dec-em-bytes-of (dt-elem ty))) (n (if (> size 0) (floor off size) 0)))
                 (declare (type (unsigned-byte 32) size) (type (signed-byte 64) n))
                 (when (= size 0) (return))
                 (cond ((and (/= idx 0) (= scale size)) (dec-em-step +dec-step-index+ idx n) (setq idx 0))
                       (t (dec-em-step +dec-step-index+ 0 n)))
                 (setq off (- off (* n size)) ty (dt-elem ty))))
              (t (return)))))
    (setq *dec-em-end* (if found ty 0))
    (and found (< *dec-em-steps* 1024))))

(defun dec-em-access-type (addr want width)
  "the type of the object at ADDR, WIDTH bits, as the text names it"
  (declare (type (unsigned-byte 32) addr want) (type (unsigned-byte 8) width))
  (let* ((steps *dec-em-steps*) (found (dec-em-way addr want width 1)))
    (declare (type (unsigned-byte 32) steps))
    (setq *dec-em-steps* steps)
    (cond (found *dec-em-end*)
          ((and (/= want 0) (= (* 8 (dec-em-bytes-of want)) width)) want)
          (t (dec-em-word width)))))

(defun dec-em-pointer-sum-p (v)
  "is V, an addition, written as a pointer's?"
  (declare (type (unsigned-byte 32) v))
  (and (= (dv-var v) 0) (dec-sr-op-in (dv-op v) add sub)
       (or (= (dv-op v) (dop add)) (dec-const-p (dv-b v)))
       (let ((k (dec-em-kind (dv-type v))) (a (dv-a v)) (b (dv-b v)))
         (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) a b))
         (cond ((= k 0) (and (or (dec-em-pointer-p a) (and (= (dv-op v) (dop add)) (dec-em-pointer-p b)))
                             (not (and (dec-em-pointer-p a) (dec-em-pointer-p b)))))
               ;; of two pointers, or of none, nothing says which is the base: a sum of numbers, for its reader to convert
               ((= k +dec-ty-ptr+) (or (dec-em-offset-p b) (dec-em-scaled-p a) (dec-em-scaled-p b)
                                       (if (dec-em-pointer-p a) (not (dec-em-pointer-p b)) (dec-em-pointer-p b))))
               (t nil)))))

(defun dec-em-pointed (v)
  "what the address V, an addition or the frame's, points to, as the text has it"
  (declare (type (unsigned-byte 32) v))
  (let* ((steps *dec-em-steps*) (want (if (= (dec-em-kind (dv-type v)) +dec-ty-ptr+) (dec-em-elem (dv-type v)) 0))
         (found (dec-em-way v want 0 0)))
    (declare (type (unsigned-byte 32) steps want))
    (setq *dec-em-steps* steps)
    (cond (found (if (= (dec-em-kind *dec-em-end*) +dec-em-bytes+) (dec-em-plain +dec-ty-uint+ 1) *dec-em-end*))
          ((/= want 0) want)
          (t (dec-em-plain +dec-ty-uint+ 1)))))

;;; ---- what an operation needs ---------------------------------------------------------------------------------------

;; a need: 64 bits. Its kind, a width, a type
(defconstant +dec-need-any+ 0)       ; the expression as it is
(defconstant +dec-need-low+ 1)       ; an integer with so many low bits right
(defconstant +dec-need-signed+ 2)    ; the value read as signed, in a signed type
(defconstant +dec-need-number+ 3)    ; the value read as signed, in any type
(defconstant +dec-need-unsigned+ 4)  ; the value read as unsigned
(defconstant +dec-need-float+ 5)
(defconstant +dec-need-pointer+ 6)   ; to the type
(defconstant +dec-need-bool+ 7)
(defconstant +dec-need-mask+ 8)      ; as low, of an operand of & | ^
(defconstant +dec-need-whole+ 9)     ; as low, in a type of just the width: an argument without a prototype
(defmacro dec-need (kind width &optional (ty 0)) `(logior ,kind (ash ,width 8) (ash ,ty 16)))

(defun dec-em-need-of (ty width)
  "what an object of the type TY needs of the value of WIDTH bits that it is given"
  (declare (type (unsigned-byte 32) ty) (type (unsigned-byte 8) width))
  (let ((k (dec-em-kind ty)) (bits (min 128 (* 8 (dec-em-bytes-of ty)))))
    (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) bits))
    (cond ((= k +dec-ty-bool+) (dec-need +dec-need-bool+ width))
          ((= k +dec-ty-float+) (dec-need +dec-need-float+ bits))
          ((= k +dec-ty-ptr+) (dec-need +dec-need-pointer+ width (dec-em-elem ty)))
          ((not (dec-em-scalar-p ty)) (dec-need +dec-need-any+ width))
          ((<= bits width) (dec-need +dec-need-low+ bits))
          ((= k +dec-ty-int+) (dec-need +dec-need-number+ width))
          (t (dec-need +dec-need-unsigned+ width)))))

(defmacro dec-in-brackets ((own prec) &body body)
  "BODY, an expression of the precedence OWN where one of PREC is wanted"
  `(let ((open (< ,own ,prec)))
     (when open (dec-say "("))
     ,@body
     (when open (dec-say ")"))
     nil))

(defun dec-em-cast (signed width)
  "(int32_t) and the like"
  (declare (type (unsigned-byte 8) signed width))
  (if (= signed 1) (dec-say "(int") (dec-say "(uint"))
  (dec-say (dec-em-decimal (if (= width 1) 8 width)) "_t)")
  nil)

(defun dec-em-literal (x)
  "the number X"
  (declare (type (unsigned-byte 64) x))
  (if (dec-em-literal-plain-p x) (dec-em-decimal x) (dec-say "0x" (dec-em-hex x)))
  nil)

(defun dec-em-minus ()
  "a minus sign, apart from one before it: -- is another operator"
  (when (and (> *dec-out-end* 0) (= (aref *dec-out-text* (1- *dec-out-end*)) 45)) (dec-out 32))
  (dec-out 45)
  nil)

(defun dec-em-signed-literal (n width prec)
  (declare (type (signed-byte 64) n) (type (unsigned-byte 8) width prec))
  (cond ((>= n 0) (dec-em-literal n))
        ;; the least number has no literal: its positive is too large
        ((and (>= width 32) (= n (- (ash 1 (1- (min 64 width))))))
         (if (= width 32) (dec-say "INT32_MIN") (dec-say "INT64_MIN")))
        (t (dec-in-brackets (14 prec) (dec-em-minus) (dec-em-literal (- n)))))
  nil)

(defun dec-em-constant (v need prec)
  "the constant V"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) need) (type (unsigned-byte 8) prec))
  (let* ((x (dv-imm v)) (w (dv-width v)) (kind (logand need 255)) (to (logand (ash need -16) #xFFFFFFFF))
         (ones (if (>= w 64) (logxor x #xFFFFFFFFFFFFFFFF) (logxor x (1- (ash 1 w))))))
    (declare (type (unsigned-byte 64) x ones) (type (unsigned-byte 8) w kind) (type (unsigned-byte 32) to))
    (cond ((= kind +dec-need-float+) (dec-em-float x w prec))
          ((= kind +dec-need-pointer+)
           (if (= x 0)
               (dec-say "NULL")
               (dec-in-brackets (14 prec) (dec-em-pointer-to to) (dec-say "0x" (dec-em-hex x)))))
          ((and (= kind +dec-need-bool+) (< x 2)) (if (= x 1) (dec-say "true") (dec-say "false")))
          ((or (= kind +dec-need-signed+) (= kind +dec-need-number+)) (dec-em-signed-literal (dec-signed v) w prec))
          ((= kind +dec-need-unsigned+) (dec-em-literal x))
          ((= kind +dec-need-mask+)
           (if (and (dec-em-near-zero-p v) (>= w 32))
               (dec-in-brackets (14 prec) (dec-say "~"
                                             (if (< ones 10) (dec-em-decimal ones) (dec-say "0x" (dec-em-hex ones)))))
               (if (< x 10) (dec-em-decimal x) (dec-say "0x" (dec-em-hex x)))))
          ((and (= kind +dec-need-whole+) (> w 32))
           (dec-in-brackets (14 prec)
             (dec-em-cast (if (dec-em-near-zero-p v) 1 0) w)
             (if (dec-em-near-zero-p v) (dec-em-signed-literal (dec-signed v) w 14) (dec-em-literal x))))
          ((dec-em-near-zero-p v) (dec-em-signed-literal (dec-signed v) w prec))
          (t (dec-em-literal x))))
  nil)

(defun dec-em-as (v need prec)
  "the expression of V, as NEED says, where an operator of the precedence PREC reads it"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 64) need) (type (unsigned-byte 8) prec))
  (let* ((kind (logand need 255)) (w (logand (ash need -8) 255)) (to (logand (ash need -16) #xFFFFFFFF))
         (s (dec-em-shape v)) (sk (dec-sh-kind s)) (bits (dec-sh-bits s)) (own (dv-width v)))
    (declare (type (unsigned-byte 8) kind w sk bits own) (type (unsigned-byte 32) to) (type (unsigned-byte 64) s))
    (cond
      ((and (dec-const-p v) (= (dv-var v) 0) (not (dec-em-pointer-value-p v))) (dec-em-constant v need prec))
      ((or (= kind +dec-need-any+) (= sk +dec-sh-other+)) (dec-em-natural v prec))
      ((= kind +dec-need-float+)
       (cond ((= sk +dec-sh-float+) (dec-em-natural v prec))
             ((= w 64) (dec-say "f64_of_bits(" (dec-em-as v (dec-need +dec-need-low+ 64) 0) ")"))
             (t (dec-say "f32_of_bits(" (dec-em-as v (dec-need +dec-need-low+ 32) 0) ")"))))
      ((= kind +dec-need-pointer+)
       (if (and (= sk +dec-sh-ptr+) (or (= to 0) (= (dec-em-kind to) +dec-ty-void+)
                                       (dec-em-same-type-p to (dec-sh-to s))))
           (dec-em-natural v prec)
           (dec-in-brackets (14 prec)
             (dec-em-pointer-to to)
             (if (= sk +dec-sh-ptr+) (dec-em-natural v 14) (dec-em-as v (dec-need +dec-need-low+ own) 14)))))
      ;; an integer is needed
      ((= sk +dec-sh-float+)
       (if (= bits 64) (dec-say "bits_of_f64(") (dec-say "bits_of_f32("))
       (dec-say (dec-em-natural v 0) ")"))
      ((= sk +dec-sh-ptr+)
       (dec-in-brackets (14 prec)
         (dec-em-cast (if (or (= kind +dec-need-signed+) (= kind +dec-need-number+)) 1 0) own)
         (dec-em-natural v 14)))
      (t (let ((cast (cond ((= kind +dec-need-signed+) (if (and (= (dec-sh-signed s) 1) (= (dec-sh-tu s) 0)) 0 2))
                           ((= kind +dec-need-number+) (if (= (dec-sh-signed s) 1) 0 2))
                           ((= kind +dec-need-unsigned+) (if (= (dec-sh-unsigned s) 1) 0 1))
                           ((= kind +dec-need-whole+)
                            (if (or (= bits (max 32 own)) (<= own 32)) 0 (if (= (dec-sh-unsigned s) 1) 1 2)))
                           (t 0))))
           (declare (type (unsigned-byte 8) cast))
           (if (= cast 0)
               (dec-em-natural v prec)
               (dec-in-brackets (14 prec)
                 (dec-em-cast (1- cast) own)
                 (dec-em-natural v 14)))))))
  nil)

;;; ---- the base and the steps of an address --------------------------------------------------------------------------

(defun dec-em-sum (idx n prec)
  "IDX + N, or the number N alone"
  (declare (type (unsigned-byte 32) idx) (type (signed-byte 64) n) (type (unsigned-byte 8) prec))
  (cond ((= idx 0) (dec-em-signed-literal n 64 prec))
        ((= n 0) (dec-em-as idx (dec-need +dec-need-low+ (dv-width idx)) prec))
        (t (dec-in-brackets (12 prec)
             (dec-em-as idx (dec-need +dec-need-low+ (dv-width idx)) 12)
             (if (> n 0) (dec-say " + ") (dec-say " - "))
             (dec-em-literal (abs n)))))
  nil)

(defun dec-em-object-name (mode base object)
  "the datum, the variable or the frame that a base is"
  (declare (type (unsigned-byte 8) mode) (type (unsigned-byte 32) base object))
  (case mode
    (1 (dec-em-datum-name (dv-imm base)))
    (2 (dec-em-variable object))
    (otherwise (setq *dec-em-frame* 1) (dec-say "frame")))
  nil)

(defun dec-em-walk (from to mode base object prec)
  "the steps FROM..TO from the base, an object"
  (declare (type (unsigned-byte 32) from to base object) (type (unsigned-byte 8) mode prec))
  (let ((arrow nil) (i from))
    (declare (type (unsigned-byte 32) i))
    (if (/= mode 4)
        (dec-em-object-name mode base object)
        (let ((idx (aref *dec-em-step-at* from)) (n (aref *dec-em-step-n* from)))
          (declare (type (unsigned-byte 32) idx) (type (signed-byte 64) n))
          (setq i (1+ from))
          (cond ((or (/= idx 0) (/= n 0))
                 (dec-em-natural base 15)
                 (dec-say "[" (dec-em-sum idx n 0) "]"))
                ((= i to)
                 (dec-in-brackets (14 prec) (dec-say "*") (dec-em-natural base 14)))
                ((= (aref *dec-em-step-kind* i) +dec-step-index+)
                 (dec-say "(*") (dec-em-natural base 14) (dec-say ")"))
                (t (dec-em-natural base 15)
                   (setq arrow t)))))
    (loop
      (when (>= i to) (return))
      (let ((k (aref *dec-em-step-kind* i)) (at (aref *dec-em-step-at* i)) (n (aref *dec-em-step-n* i)))
        (declare (type (unsigned-byte 8) k) (type (unsigned-byte 32) at) (type (signed-byte 64) n))
        (if (= k +dec-step-index+)
            (dec-say "[" (dec-em-sum at n 0) "]")
            (progn
              (if arrow (dec-say "->") (dec-say "."))
              (setq arrow nil)
              (if (= k +dec-step-base+) (dec-say "base") (dec-em-member-name at)))))
      (setq i (1+ i))))
  nil)

(defun dec-em-member-name (m)
  (declare (type (unsigned-byte 32) m))
  (if (/= (dm-name m) 0) (dec-em-text (dm-name m)) (dec-say "unk_" (dec-em-hex (dm-offset m))))
  nil)

(defun dec-em-base-as (ty mode base object prec)
  "the base as a pointer to TY"
  (declare (type (unsigned-byte 32) ty base object) (type (unsigned-byte 8) mode prec))
  (if (or (= mode 0) (= mode 4))
      (dec-em-as base (dec-need +dec-need-pointer+ (dv-width base) ty) prec)
      (let ((k (case mode
                 (1 (if (/= (dec-func-at (dv-imm base)) 0)
                        +dec-ty-func+
                        (dec-em-kind (dec-em-datum-type (dv-imm base)))))
                 (2 (dec-em-kind (aref *dec-em-type* object)))
                 (otherwise +dec-em-bytes+))))
        (declare (type (unsigned-byte 8) k))
        (if (and (= k +dec-em-bytes+) (dec-em-same-type-p ty (dec-em-plain +dec-ty-uint+ 1)))
            (dec-em-object-name mode base object)
            (dec-in-brackets (14 prec)
              (dec-em-pointer-to ty)
              ;; an array is a pointer already
              (unless (or (= k +dec-em-bytes+) (= k +dec-ty-array+) (= k +dec-ty-func+)) (dec-say "&"))
              (dec-em-object-name mode base object)))))
  nil)

(defun dec-em-byte-sum (mode base object idx scale off prec)
  "the address as a sum of bytes, a pointer to bytes"
  (declare (type (unsigned-byte 8) mode prec) (type (unsigned-byte 32) base object idx scale)
           (type (signed-byte 64) off))
  (dec-in-brackets ((if (and (= idx 0) (= off 0)) 14 12) prec)
    (dec-em-base-as (dec-em-plain +dec-ty-uint+ 1) mode base object 12)
    (when (/= idx 0)
      (dec-say " + ")
      (cond ((= scale 1) (dec-em-as idx (dec-need +dec-need-low+ (dv-width idx)) 13))
            (t (dec-em-as idx (dec-need +dec-need-low+ (dv-width idx)) 13)
               (dec-say " * " (dec-em-decimal scale)))))
    (when (/= off 0)
      (if (> off 0) (dec-say " + ") (dec-say " - "))
      (dec-em-literal (abs off))))
  nil)

(defmacro dec-with-way ((found addr want width access) &body body)
  "BODY with the address ADDR taken apart in MODE BASE OBJECT IDX SCALE OFF, and its steps FROM..TO"
  `(let* ((from *dec-em-steps*) (,found (dec-em-way ,addr ,want ,width ,access)) (to *dec-em-steps*)
          (mode *dec-em-mode*) (base *dec-em-base*) (object *dec-em-object*) (idx *dec-em-idx*)
          (scale *dec-em-scale*) (off *dec-em-off*))
     (declare (type (unsigned-byte 32) from to base object idx scale) (type (unsigned-byte 8) mode)
              (type (signed-byte 64) off) (ignorable from to))
     (when (= mode 3) (setq off (- off *dec-em-frame-lo*)))
     ,@body
     (setq *dec-em-steps* from)
     nil))

(defun dec-em-access (addr want width prec)
  "the object of WIDTH bits at ADDR, whose type may be WANT"
  (declare (type (unsigned-byte 32) addr want) (type (unsigned-byte 8) width prec))
  (dec-with-way (found addr want width 1)
    (if found
        (dec-em-walk from to mode base object prec)
        (let* ((ty (if (and (/= want 0) (= (* 8 (dec-em-bytes-of want)) width)) want (dec-em-word width)))
               (size (max 1 (ash width -3))) (n (floor off size)))
          (declare (type (unsigned-byte 32) ty size) (type (signed-byte 64) n))
          (cond ((and (= (mod off size) 0) (or (= idx 0) (= scale size)))
                 (if (and (= idx 0) (= n 0))
                     (dec-in-brackets (14 prec) (dec-say "*") (dec-em-base-as ty mode base object 14))
                     (dec-say (dec-em-base-as ty mode base object 15) "[" (dec-em-sum idx n 0) "]")))
                (t (dec-in-brackets (14 prec)
                     (dec-say "*" (dec-em-pointer-to ty))
                     (if (= mode 0)
                         (dec-em-as addr (dec-need +dec-need-low+ (dv-width addr)) 14)
                         (dec-em-byte-sum mode base object idx scale off 14))))))))
  nil)

(defun dec-em-pointer (v prec)
  "the address V, a sum or the frame's, as a pointer"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) prec))
  (let ((want (if (= (dec-em-kind (dv-type v)) +dec-ty-ptr+) (dec-em-elem (dv-type v)) 0)))
    (declare (type (unsigned-byte 32) want))
    (dec-with-way (found v want 0 0)
      (cond
        ((and found (= mode 4) (= to (1+ from)))
         ;; p, p + i, p - 3
         (let ((i (aref *dec-em-step-at* from)) (n (aref *dec-em-step-n* from)))
           (declare (type (unsigned-byte 32) i) (type (signed-byte 64) n))
           (if (and (= i 0) (= n 0))
               (dec-em-natural base prec)
               (dec-in-brackets (12 prec)
                 (dec-em-natural base 12)
                 (cond ((/= i 0) (dec-say " + ") (dec-em-sum i n 12))
                       ((> n 0) (dec-say " + ") (dec-em-literal n))
                       (t (dec-say " - ") (dec-em-literal (- n))))))))
        (found
         ;; an array is the address of its first element
         (if (or (and (> to from) (= (aref *dec-em-step-kind* (1- to)) +dec-step-index+)
                      (= (aref *dec-em-step-at* (1- to)) 0) (= (aref *dec-em-step-n* (1- to)) 0) (> (- to from) 1))
                 (and (= mode 2) (= to (1+ from)) (= (aref *dec-em-step-at* from) 0) (= (aref *dec-em-step-n* from) 0)
                      (= (aref *dec-em-step-kind* from) +dec-step-index+)))
             (dec-em-walk from (1- to) mode base object prec)
             (if (and (= to from) (= (dec-em-kind *dec-em-end*) +dec-em-bytes+))
                 (dec-em-walk from to mode base object prec)
                 (dec-in-brackets (14 prec) (dec-say "&") (dec-em-walk from to mode base object 14)))))
        (t (let* ((size (dec-em-bytes-of want)) (n (if (> size 0) (floor off size) 0)))
             (declare (type (unsigned-byte 32) size) (type (signed-byte 64) n))
             (cond ((= want 0) (dec-em-byte-sum mode base object idx scale off prec))
                   ((and (> size 0) (= (mod off size) 0) (or (= idx 0) (= scale size)))
                    (if (and (= idx 0) (= n 0))
                        (dec-em-base-as want mode base object prec)
                        (dec-in-brackets (12 prec)
                          (dec-em-base-as want mode base object 12)
                          (cond ((or (/= idx 0) (> n 0)) (dec-say " + ") (dec-em-sum idx n 12))
                                (t (dec-say " - ") (dec-em-literal (- n)))))))
                   (t (dec-in-brackets (14 prec)
                        (dec-em-pointer-to want)
                        (dec-em-byte-sum mode base object idx scale off 14)))))))))
  nil)

;;; ---- floats, texts -------------------------------------------------------------------------------------------------

;; four whole numbers of 40 words of 32 bits, the low one first: the value R / S and half its distance to the next float
;; above (P) and below (M), R / S between them. 2^1077 is the largest that a double needs
(define-dec-fl-array *dec-em-big* 160 (unsigned-byte 32) "R, S, P, M")
(define-dec-fl-array *dec-em-digit* 32 (unsigned-byte 8) "the digits")
(declaim (type (signed-byte 32) *dec-em-point*))
(defparameter *dec-em-point* 0 "the digits before the point")

(defun dec-big-set (x low shift)
  "the number X is LOW x 2^SHIFT"
  (declare (type (unsigned-byte 32) x shift) (type (unsigned-byte 64) low))
  (let ((word (+ x (ash shift -5))) (bit (logand shift 31)))
    (declare (type (unsigned-byte 32) word bit))
    (dotimes (i 40) (setf (aref *dec-em-big* (+ x i)) 0))
    (setf (aref *dec-em-big* word) (wrap 32 (ash (wrap 32 low) bit))
          (aref *dec-em-big* (+ word 1)) (wrap 32 (ash low (- bit 32)))
          (aref *dec-em-big* (+ word 2)) (if (= bit 0) 0 (wrap 32 (ash low (- bit 64))))))
  nil)

(defun dec-big-times-10 (x)
  (declare (type (unsigned-byte 32) x))
  (let ((carry 0))
    (declare (type (unsigned-byte 64) carry))
    (dotimes (i 40)
      (setq carry (+ carry (* 10 (aref *dec-em-big* (+ x i)))))
      (setf (aref *dec-em-big* (+ x i)) (wrap 32 carry))
      (setq carry (ash carry -32))))
  nil)

(defun dec-big-compare (x y z)
  "-1, 0, 1: the number X plus Y (#xFFFF: nothing) is less than Z, equal, greater"
  (declare (type (unsigned-byte 32) x y z))
  (let ((carry 0) (order 0))
    (declare (type (signed-byte 64) carry) (type (signed-byte 32) order))
    ;; X + Y - Z from the low word on: the last word that is not 0, and the sign
    (dotimes (i 40)
      (setq carry (+ carry (aref *dec-em-big* (+ x i)) (if (= y #xFFFF) 0 (aref *dec-em-big* (+ y i)))
                     (- (aref *dec-em-big* (+ z i)))))
      (when (/= (logand carry #xFFFFFFFF) 0) (setq order 1))
      (setq carry (ash carry -32)))
    (if (< carry 0) -1 order)))

(defun dec-big-subtract (x y)
  (declare (type (unsigned-byte 32) x y))
  (let ((carry 0))
    (declare (type (signed-byte 64) carry))
    (dotimes (i 40)
      (setq carry (+ carry (aref *dec-em-big* (+ x i)) (- (aref *dec-em-big* (+ y i)))))
      (setf (aref *dec-em-big* (+ x i)) (logand carry #xFFFFFFFF))
      (setq carry (ash carry -32))))
  nil)

(defun dec-em-shortest (fraction exponent least)
  "the fewest digits between the halves of the ways to the next floats of FRACTION x 2^EXPONENT -> how many. LEAST: a
   power of two whose lower neighbour is nearer"
  (declare (type (unsigned-byte 64) fraction) (type (signed-byte 32) exponent) (type (unsigned-byte 8) least))
  (let ((up (max exponent 0)) (down (max (- exponent) 0)) (even (evenp fraction)) (n 0) (point 0) (last nil))
    (declare (type (unsigned-byte 32) up down n) (type (signed-byte 32) point))
    (dec-big-set 0 fraction (+ up 1 least))
    (dec-big-set 40 1 (+ down 1 least))
    (dec-big-set 80 1 (+ up least))
    (dec-big-set 120 1 up)
    (loop (let ((c (dec-big-compare 0 80 40)))
            (declare (type (signed-byte 32) c))
            (unless (or (> c 0) (and even (= c 0))) (return))
            (dec-big-times-10 40)
            (setq point (1+ point))))
    (loop (dec-big-times-10 0) (dec-big-times-10 80) (dec-big-times-10 120)
          (let ((c (dec-big-compare 0 80 40)))
            (declare (type (signed-byte 32) c))
            (when (or (> c 0) (and even (= c 0))) (return))
            (setq point (1- point))))
    (loop
      (let ((d 0) (low 0) (high 0))
        (declare (type (unsigned-byte 8) d) (type (signed-byte 32) low high))
        (loop (when (< (dec-big-compare 0 #xFFFF 40) 0) (return))
              (dec-big-subtract 0 40)
              (setq d (1+ d)))
        (setq low (dec-big-compare 0 #xFFFF 120) high (dec-big-compare 0 80 40))
        (let ((lower (or (< low 0) (and even (= low 0)))) (upper (or (> high 0) (and even (= high 0)))))
          (when (or lower upper)
            (setq last t)
            ;; of the two last digits the nearer
            (when (and upper (or (not lower) (>= (dec-big-compare 0 0 40) 0))) (setq d (1+ d)))))
        (setf (aref *dec-em-digit* n) d)
        (setq n (1+ n))
        (when (or last (>= n 20)) (return))
        (dec-big-times-10 0) (dec-big-times-10 80) (dec-big-times-10 120)))
    (setq *dec-em-point* point)
    n))

(defun dec-em-float (x width prec)
  "the float with the bits X"
  (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) width prec))
  (let* ((wide (= width 64)) (fbits (if wide 52 23)) (e (if wide (bit-field x 52 11) (bit-field x 23 8)))
         (f (if wide (bit-field x 0 52) (bit-field x 0 23))) (minus (if wide (bit-at x 63) (bit-at x 31)))
         (top (if wide 2047 255)) (n 0) (point 0))
    (declare (type (unsigned-byte 64) f) (type (unsigned-byte 32) fbits e minus top n) (type (signed-byte 32) point))
    (cond
      ((and (= e top) (/= f 0) (not (and (= minus 0) (= f (ash 1 (1- fbits))))))
       ;; a NaN with something in it
       (if wide (dec-say "f64_of_bits(0x") (dec-say "f32_of_bits(0x"))
       (dec-say (dec-em-hex x) ")"))
      ((= minus 1)
       (dec-in-brackets (14 prec)
         (dec-em-minus)
         (dec-em-float (logand x (if wide #x7FFFFFFFFFFFFFFF #x7FFFFFFF)) width 14)))
      ((= e top) (if (= f 0) (dec-say "INFINITY") (dec-say "NAN")))
      (t (cond ((and (= e 0) (= f 0)) (setq n 1 point 1) (setf (aref *dec-em-digit* 0) 0))
               (t (setq n (dec-em-shortest (if (= e 0) f (logior f (ash 1 fbits)))
                                           (- (max e 1) (+ fbits (if wide 1023 127)))
                                           (if (and (= f 0) (> e 1)) 1 0))
                        point *dec-em-point*)))
         (macrolet ((digit (i) `(dec-out (+ 48 (aref *dec-em-digit* ,i)))))
           (cond ((and (> point 0) (<= point (if wide 15 8)))
                  (dotimes (i point) (if (< i n) (digit i) (dec-out 48)))
                  (dec-say ".")
                  (when (<= n point) (dec-say "0"))
                  (loop for i of-type (unsigned-byte 32) from point below n do (digit i)))
                 ((and (<= point 0) (> point -4))
                  (dec-say "0.")
                  (dotimes (i (- point)) (dec-say "0"))
                  (dotimes (i n) (digit i)))
                 (t (digit 0)
                    (when (> n 1) (dec-say ".") (loop for i of-type (unsigned-byte 32) from 1 below n do (digit i)))
                    (dec-say "e")
                    (when (< point 1) (dec-say "-"))
                    (dec-em-decimal (abs (1- point))))))
         (unless wide (dec-say "f")))))
  nil)

(defun dec-em-character (b quote)
  "the byte B inside a literal that QUOTE ends"
  (declare (type (unsigned-byte 8) b quote))
  (cond ((= b 10) (dec-say "\\n")) ((= b 9) (dec-say "\\t")) ((= b 13) (dec-say "\\r")) ((= b 0) (dec-say "\\0"))
        ((or (= b 92) (= b quote)) (dec-out 92) (dec-out b))
        ((and (>= b 32) (< b 127)) (dec-out b))
        ;; three octal digits: a digit after them is not part of it
        (t (dec-out 92) (dec-out (+ 48 (ash b -6))) (dec-out (+ 48 (logand (ash b -3) 7)))
           (dec-out (+ 48 (logand b 7)))))
  nil)

(defun dec-em-string (at)
  (declare (type (unsigned-byte 64) at))
  (dec-out 34)
  (let ((i at))
    (declare (type (unsigned-byte 64) i))
    (loop (let ((b (dec-image-byte i)))
            (declare (type (unsigned-byte 8) b))
            (when (= b 0) (return))
            ;; ??( and its like are other characters in C99
            (if (and (= b 63) (> i at) (= (dec-image-byte (1- i)) 63)) (dec-say "\\?") (dec-em-character b 34)))
          (setq i (1+ i))))
  (dec-out 34)
  nil)

;;; ---- expressions ---------------------------------------------------------------------------------------------------

(defmacro dec-same-truth-p (a b) `(if ,a ,b (not ,b)))

(defmacro dec-em-operators (op &rest names)
  "the operator of C of the operation OP, one of NAMES, with spaces: from *DEC-OPS*"
  `(cond ,@(loop for n in names
                 collect `((= ,op (dop ,n))
                           (dec-say ,(format nil " ~A "
                                              (dec-op-fact (find n *dec-ops* :key #'first :test #'string=) :c)))))))

(defun dec-em-operator (op)
  (declare (type (unsigned-byte 8) op))
  (dec-em-operators op add sub mul sdiv udiv srem urem and or xor shl shr sar fadd fsub fmul fdiv)
  nil)

(defun dec-em-wide-operand (x mask width bits prec)
  "the first operand X of an operation, cast to WIDTH bits if the type C would compute in has only BITS"
  (declare (type (unsigned-byte 32) x bits) (type (unsigned-byte 8) mask width prec))
  (let ((need (if (= mask 1) (dec-need +dec-need-mask+ width) (dec-need +dec-need-low+ width))))
    (declare (type (unsigned-byte 64) need))
    (if (< bits width)
        (dec-in-brackets (14 prec)
          (dec-em-cast (- 1 (dec-sh-unsigned (dec-em-operand-shape x mask width))) width)
          (dec-em-as x need 14))
        (dec-em-as x need prec)))
  nil)

(defun dec-em-binary (v prec)
  "V, one of + - * & | ^ on words"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) prec))
  (let* ((op (dv-op v)) (w (dv-width v)) (a (dv-a v)) (b (dv-b v)) (own (aref *dec-op-prec* op))
         (mask (if (dec-sr-op-in op and or xor) 1 0)) (bits 0))
    (declare (type (unsigned-byte 8) op w own mask) (type (unsigned-byte 32) a b bits))
    (when (dec-em-swap-p v) (setq b a a (dv-b v)))
    (setq bits (max (dec-sh-bits (dec-em-operand-shape a mask w)) (dec-sh-bits (dec-em-operand-shape b mask w))))
    (dec-in-brackets (own prec)
      (dec-em-wide-operand a mask w bits own)
      (cond ((and (dec-sr-op-in op add sub) (dec-const-p b) (= (dv-var b) 0) (not (dec-em-pointer-value-p b))
                  (dec-em-near-zero-p b))
             (if (= op (dop add)) (dec-say " - ") (dec-say " + "))
             (dec-em-literal (- (dec-signed b))))
            (t (dec-em-operator op)
               (dec-em-as b (if (= mask 1) (dec-need +dec-need-mask+ w) (dec-need +dec-need-low+ w))
                          ;; a + (b + c) is a + b + c if a is as wide as the sum; a * (b % c * d) keeps its brackets
                          (if (and (dec-op-comm-p op) (/= op (dop mul)) (= (dv-var b) 0) (= (dv-op b) op)
                                   (or (<= w 32) (< bits w) (= (dec-sh-bits (dec-em-operand-shape a mask w)) w)))
                              own
                              (1+ own)))))))
  nil)

(defun dec-em-shift (v prec)
  "V, a shift or some of the bits of a word"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) prec))
  (let* ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)) (from (dv-width a)) (s (dec-em-operand-shape a 0 from))
         (n (if (dec-const-p b) (dv-imm b) 255)) (bits (dec-sh-bits s)) (short (and (>= n bits) (< bits from))))
    (declare (type (unsigned-byte 8) op from bits) (type (unsigned-byte 32) a b) (type (unsigned-byte 64) s n))
    (cond
      ((and (= op (dop bits)) (= n 0)) (dec-em-as a (dec-need +dec-need-low+ from) prec))
      (t (dec-in-brackets (11 prec)
           (cond ((or short (and (= op (dop shl)) (< bits from)))
                  (dec-em-cast (if (or (= op (dop shr)) (and (/= op (dop sar)) (= (dec-sh-unsigned s) 1))
                                       (and (= op (dop bits)) (= (dec-sh-signed s) 0)))
                                   0 1)
                               from)
                  (dec-em-as a (dec-need +dec-need-low+ from) 14))
                 ((= op (dop shr)) (dec-em-as a (dec-need +dec-need-unsigned+ from) 11))
                 ((= op (dop sar)) (dec-em-as a (dec-need +dec-need-number+ from) 11))
                 (t (dec-em-as a (dec-need +dec-need-low+ from) 11)))
           (if (= op (dop shl)) (dec-say " << ") (dec-say " >> "))
           (dec-em-as b (dec-need +dec-need-unsigned+ (dv-width b)) 12)))))
  nil)

(defun dec-em-function (v)
  "V as a call of a function of the header or of <math.h>"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (w (dv-width v)) (n (dec-nargs v)))
    (declare (type (unsigned-byte 8) op w) (type (unsigned-byte 32) n))
    (cond ((= op (dop mulhs)) (dec-say "mulhs")) ((= op (dop mulhu)) (dec-say "mulhu"))
          ((= op (dop rol)) (dec-say "rol"))
          ((= op (dop clz)) (dec-say "clz")) ((= op (dop ctz)) (dec-say "ctz")) ((= op (dop popcnt)) (dec-say "popcnt"))
          ((= op (dop bswap)) (dec-say "bswap")) ((= op (dop fabs)) (dec-say "fabs"))
          ((= op (dop fsqrt)) (dec-say "sqrt"))
          ((= op (dop fma)) (dec-say "fma")) ((= op (dop funord)) (dec-say "isunordered")))
    (cond ((= op (dop funord)) nil)
          ((dec-op-float-p op) (when (= w 32) (dec-say "f")))
          (t (dec-em-decimal (dv-width (dv-a v)))))
    (dec-say "(")
    (dotimes (k n)
      (let ((x (dec-arg v k)))
        (declare (type (unsigned-byte 32) x))
        (when (> k 0) (dec-say ", "))
        (dec-em-as x (if (dec-op-float-p op) (dec-need +dec-need-float+ (dv-width x))
                     (dec-need +dec-need-low+ (dv-width x)))
                   0)))
    (dec-say ")"))
  nil)

(defun dec-em-to-integer (v prec)
  "V, a float as an integer"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) prec))
  (let* ((how (dv-imm v)) (a (dv-a v)) (need (dec-need +dec-need-float+ (dv-width a))))
    (declare (type (unsigned-byte 64) how need) (type (unsigned-byte 32) a))
    (dec-in-brackets (14 prec)
      (dec-em-cast (if (= (dv-op v) (dop ftoi)) 1 0) (dv-width v))
      (if (= how 0)
          (dec-em-as a need 14)
          (progn (case how (1 (dec-say "rint")) (2 (dec-say "floor")) (otherwise (dec-say "ceil")))
                 (when (= (dv-width a) 32) (dec-say "f"))
                 (dec-say "(" (dec-em-as a need 0) ")")))))
  nil)

(defun dec-em-call (v)
  "the call V"
  (declare (type (unsigned-byte 32) v))
  (let* ((to (dv-a v)) (f (if (and (/= to 0) (dec-em-pointer-value-p to)) (dec-func-at (dv-imm to)) 0))
         (ty (if (/= f 0) (df-type f) 0)) (m 0))
    (declare (type (unsigned-byte 32) to f ty m))
    (cond
      ((/= f 0) (dec-em-func-name f))
      ((= to 0) (dec-em-ask +dec-em-asked-text+ v) (dec-say "UNKNOWN"))
      ((dec-em-pointer-value-p to)      ; code that is no function yet
       (dec-em-ask (logandc2 (dv-imm to) +dec-em-asked-text+) v)
       (dec-say "func_" (dec-em-address (dv-imm to))))
      (t (let ((s (dec-em-shape to)))
           (declare (type (unsigned-byte 64) s))
           (if (and (= (dec-sh-kind s) +dec-sh-ptr+) (= (dec-em-kind (dec-sh-to s)) +dec-ty-func+))
               (progn (setq ty (dec-sh-to s)) (dec-em-natural to 15))
               (progn
                 ;; a pointer that no type says calls a function: one that takes these arguments
                 (dec-say "((")
                 (if (or (= (dv-width v) 0) (= (aref *dec-sr-uses* v) 0))
                     (dec-say "void")
                     ;; a function that returns one: to void *, which converts to it
                     (let ((of (dec-em-call-type v)))
                       (declare (type (unsigned-byte 32) of))
                       (if (and (= (dec-em-kind of) +dec-ty-ptr+) (= (dec-em-kind (dec-em-elem of)) +dec-ty-func+))
                           (dec-say "void *")
                           (dec-em-type-name-deep of))))
                 (dec-say " (*)(")
                 (when (= (dec-nargs v) 0) (dec-say "void"))
                 (dotimes (k (dec-nargs v))
                   (let ((x (dec-arg v k)))
                     (declare (type (unsigned-byte 32) x))
                     (when (> k 0) (dec-say ", "))
                     (dec-em-type-name-deep (dec-em-type-of x))))
                 (dec-say "))" (dec-em-as to (dec-need +dec-need-low+ (dv-width to)) 14) ")"))))))
    (when (= (dec-em-kind ty) +dec-ty-func+) (setq m (dt-fields ty)))
    (dec-say "(")
    (dotimes (k (dec-nargs v))
      (let* ((x (dec-arg v k)) (w (dv-width x)))
        (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) w))
        (when (> k 0) (dec-say ", "))
        (dec-em-as x (cond ((and (/= m 0) (/= (dm-type m) 0)) (dec-em-need-of (dm-type m) w))
                           ((and (= f 0) (/= to 0) (not (dec-em-pointer-value-p to)))
                            (dec-em-need-of (dec-em-type-of x) w))
                           ;; without a prototype: what the variable is, in a type of its width
                           ((= (dec-sh-kind (dec-em-shape x)) +dec-sh-int+) (dec-need +dec-need-whole+ w))
                           (t (dec-need +dec-need-any+ w)))
                   0)
        (when (/= m 0) (setq m (dm-next m)))))
    (dec-say ")"))
  nil)

(defun dec-em-type-of (v)
  "the type of an object that is to hold V"
  (declare (type (unsigned-byte 32) v))
  (cond ((and (/= (dv-var v) 0) (/= (aref *dec-em-type* (dv-var v)) 0)) (aref *dec-em-type* (dv-var v)))
        ((/= (dv-type v) 0) (dv-type v))
        ((dec-em-float-op-p (dv-op v)) (dec-em-plain +dec-ty-float+ (ash (dv-width v) -3)))
        (t (dec-em-word (dv-width v)))))

(defun dec-em-spelt (i)
  "the text I as a name of C"
  (declare (type (unsigned-byte 32) i))
  (when (or (= i 0) (>= i +dec-text-cap+)) (dec-say "UNKNOWN") (setq i 0))
  (loop
    (let ((b (aref *dec-text* i)))
      (declare (type (unsigned-byte 8) b))
      (when (= b 0) (return))
      (dec-out (if (or (and (>= b 48) (< b 58)) (and (>= b 65) (< b 91)) (and (>= b 97) (< b 123))) b 95)))
    (setq i (1+ i)))
  nil)

(defun dec-em-opaque (v)
  "the instruction V, which no operation says: a call of its name"
  (declare (type (unsigned-byte 32) v))
  (let ((i (logand (dv-imm v) #xFFFFFFFF)))
    (declare (type (unsigned-byte 32) i))
    (dec-em-spelt i)
    (dec-em-ask (logior +dec-em-asked-text+ i) v)
    (dec-say "(")
    (dotimes (k (dec-nargs v))
      (when (> k 0) (dec-say ", "))
      (dec-em-as (dec-arg v k) (dec-need +dec-need-any+ 0) 0))
    (dec-say ")"))
  nil)

(defun dec-em-natural (v prec)
  "the expression of V, of the shape DEC-EM-SHAPE"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) prec))
  (let* ((op (dv-op v)) (w (dv-width v)) (a (dv-a v)) (b (dv-b v)) (x (dv-var v)))
    (declare (type (unsigned-byte 8) op w) (type (unsigned-byte 32) a b x))
    (cond
      ((and (/= x 0) (not (and (= op (dop stack)) (= (dx-kind x) +dec-var-stack+)))) (dec-em-variable x))
      ((dec-em-pointer-value-p v)
       (cond ((dec-em-string-p v) (dec-em-string (dv-imm v)))
             ((/= (dec-func-at (dv-imm v)) 0) (dec-em-datum-name (dv-imm v)))
             ((let ((k (dec-em-kind (dec-em-datum-type (dv-imm v)))))
                (declare (type (unsigned-byte 8) k))
                (or (= k +dec-em-bytes+) (= k +dec-ty-array+)))
              (dec-em-datum-name (dv-imm v)))
             (t (dec-in-brackets (14 prec) (dec-say "&") (dec-em-datum-name (dv-imm v))))))
      ((= op (dop const)) (dec-em-constant v (dec-need +dec-need-any+ w) prec))
      ((or (= op (dop stack)) (dec-em-pointer-sum-p v)) (dec-em-pointer v prec))
      ((dec-sr-op-in op add sub mul and or xor) (dec-em-binary v prec))
      ((and (= op (dop bits)) (= w 1)) (dec-in-brackets (8 prec) (dec-em-shift v 8) (dec-say " & 1")))
      ((dec-sr-op-in op shl shr sar bits) (dec-em-shift v prec))
      ((and (= op (dop not)) (= w 1)) (dec-em-condition a 1 prec))
      ((dec-sr-op-in op neg not)
       (dec-in-brackets (14 prec)
         (if (= op (dop neg)) (dec-em-minus) (dec-say "~"))
         (let* ((mask (if (= op (dop not)) 1 0)) (bits (dec-sh-bits (dec-em-operand-shape a mask w))))
           (declare (type (unsigned-byte 32) bits) (type (unsigned-byte 8) mask))
           (dec-em-wide-operand a mask w bits 14))))
      ((dec-sr-op-in op sdiv srem udiv urem)
       (let ((need (if (dec-sr-op-in op sdiv srem) (dec-need +dec-need-signed+ w) (dec-need +dec-need-unsigned+ w))))
         (declare (type (unsigned-byte 64) need))
         (dec-in-brackets (13 prec) (dec-em-as a need 13) (dec-em-operator op) (dec-em-as b need 14))))
      ((= op (dop trunc))
       (if (= w 1)
           (dec-in-brackets (8 prec) (dec-em-as a (dec-need +dec-need-low+ (dv-width a)) 8) (dec-say " & 1"))
           (dec-em-as a (dec-need +dec-need-low+ (dv-width a)) prec)))
      ((= op (dop zext)) (dec-em-as a (dec-need +dec-need-unsigned+ (dv-width a)) prec))
      ((= op (dop sext))
       (if (= (dv-width a) 1)
           (dec-in-brackets (14 prec)
             (dec-em-minus)
             ;; 0 or 1, as an int: of an unsigned type the minus would not be less than 0
             (let ((s (dec-em-shape a)))
               (declare (type (unsigned-byte 64) s))
               (when (or (= (dec-sh-tu s) 1) (> (dec-sh-bits s) 32)) (dec-em-cast 1 32)))
             (dec-em-as a (dec-need +dec-need-unsigned+ 1) 14))
           (dec-em-as a (dec-need +dec-need-number+ (dv-width a)) prec)))
      ((= op (dop concat))
       (dec-in-brackets (6 prec)
         (if (>= w 32)
             (dec-say (dec-em-cast 0 w) (dec-em-as a (dec-need +dec-need-unsigned+ (dv-width a)) 14))
             (dec-em-as a (dec-need +dec-need-unsigned+ (dv-width a)) 11))
         (dec-say " << " (dec-em-decimal (dv-width b)) " | ")
         (dec-em-as b (dec-need +dec-need-unsigned+ (dv-width b)) 7)))
      ((dec-sr-op-in op mulhs mulhu rol clz ctz popcnt bswap fabs fsqrt fma) (dec-em-function v))
      ((dec-op-bool-p op) (dec-em-condition v 0 prec))
      ((= op (dop select))
       (let* ((s (dec-em-shape v)) (k (dec-sh-kind s))
              (need (cond ((= k +dec-sh-float+) (dec-need +dec-need-float+ w))
                          ((= k +dec-sh-ptr+) (dec-need +dec-need-pointer+ w (dec-sh-to s)))
                          ((dec-em-select-wide-p v) (dec-need +dec-need-whole+ w))
                          (t (dec-need +dec-need-low+ w)))))
         (declare (type (unsigned-byte 64) s need) (type (unsigned-byte 8) k))
         (dec-in-brackets (3 prec)
           (dec-em-condition a 0 4) (dec-say " ? ") (dec-em-as b need 3) (dec-say " : ") (dec-em-as (dv-c v) need 3))))
      ((dec-sr-op-in op fadd fsub fmul fdiv)
       (let ((own (aref *dec-op-prec* op)) (need (dec-need +dec-need-float+ w)))
         (declare (type (unsigned-byte 8) own) (type (unsigned-byte 64) need))
         (dec-in-brackets (own prec) (dec-em-as a need own) (dec-em-operator op) (dec-em-as b need (1+ own)))))
      ((= op (dop fneg))
       (dec-in-brackets (14 prec)
         (dec-em-minus)
         (dec-em-as a (dec-need +dec-need-float+ w) 14)))
      ((dec-sr-op-in op itof utof ftof)
       (dec-in-brackets (14 prec)
         (if (= w 64) (dec-say "(double)") (dec-say "(float)"))
         (dec-em-as a (cond ((= op (dop itof)) (dec-need +dec-need-number+ (dv-width a)))
                            ((= op (dop utof)) (dec-need +dec-need-unsigned+ (dv-width a)))
                            (t (dec-need +dec-need-float+ (dv-width a))))
                    14)))
      ((dec-sr-op-in op ftoi ftou) (dec-em-to-integer v prec))
      ((= op (dop copy)) (dec-em-natural a prec))
      ((= op (dop load)) (dec-em-access a (dv-type v) w prec))
      ((= op (dop call)) (dec-em-call v))
      ((= op (dop opaque)) (dec-em-opaque v))
      ((= op (dop result))
       (if (= (dv-var a) 0)
           (dec-em-call a)
           (dec-say "call_result(" (dec-em-natural a 0) ", " (dec-em-decimal (dv-imm v)) ")")))
      (t (dec-say "UNDEFINED"))))
  nil)

(defun dec-em-truth-p (v)
  "is V 0 or 1, as a comparison is, or a bool?"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dv-var v)))
    (declare (type (unsigned-byte 32) x))
    (cond ((/= x 0) (= (dec-em-kind (aref *dec-em-type* x)) +dec-ty-bool+))
          ((dec-op-bool-p (dv-op v)) t)
          ((dec-sr-op-in (dv-op v) copy) (dec-em-truth-p (dv-a v)))
          ((and (= (dv-op v) (dop zext)) (= (dv-width (dv-a v)) 1)) t)
          ((= (dv-op v) (dop call)) (= (dec-em-kind (dec-em-call-type v)) +dec-ty-bool+))
          ((= (dv-op v) (dop load)) (= (dec-em-kind (dec-em-access-type (dv-a v) (dv-type v) (dv-width v)))
                                  +dec-ty-bool+))
          (t nil))))

(defun dec-em-not-zero (v invert prec)
  "is V not 0 (INVERT 1: is it)"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) invert prec))
  (let* ((s (dec-em-shape v)) (k (dec-sh-kind s)) (w (dv-width v)))
    (declare (type (unsigned-byte 64) s) (type (unsigned-byte 8) k w))
    (cond
      ((or (dec-em-truth-p v) (and (= (dv-var v) 0) (= (dv-op v) (dop and)) (= k +dec-sh-int+)
                                   (or (= (dec-sh-bits s) w) (= (dec-sh-unsigned s) 1) (= (dec-sh-signed s) 1))))
       (if (= invert 1)
           (dec-in-brackets (14 prec) (dec-say "!") (dec-em-natural v 14))
           (dec-em-natural v prec)))
      (t (dec-in-brackets (9 prec)
           (cond ((= k +dec-sh-ptr+) (dec-em-natural v 9))
                 ((and (= k +dec-sh-int+) (or (= (dec-sh-bits s) w) (= (dec-sh-signed s) 1) (= (dec-sh-unsigned s) 1)
                                              ;; a char is 0 whatever its sign
                                              (and (/= (dv-var v) 0) (= w 8))))
                  (dec-em-natural v 9))
                 (t (dec-em-as v (dec-need +dec-need-unsigned+ w) 9)))
           (if (= invert 1) (dec-say " == ") (dec-say " != "))
           (if (= k +dec-sh-ptr+) (dec-say "NULL") (dec-say "0"))))))
  nil)

(defun dec-em-char-p (v)
  "is V, read from a variable or memory, a char?"
  (declare (type (unsigned-byte 32) v))
  (cond ((/= (dv-var v) 0) (= (dec-em-kind (aref *dec-em-type* (dv-var v))) +dec-ty-char+))
        ((= (dv-op v) (dop load)) (= (dec-em-kind (dec-em-access-type (dv-a v) (dv-type v) (dv-width v)))
                                +dec-ty-char+))
        (t nil)))

(defun dec-em-compare (v invert prec)
  "the comparison V, or its contrary. A constant is on the right"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) invert prec))
  (let* ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)) (w (dv-width a)) (float (dec-op-float-p op)) (need 0)
         (swap (and (dec-const-p a) (= (dv-var a) 0) (not (and (dec-const-p b) (= (dv-var b) 0)))))
         (equal (dec-sr-op-in op eq ne feq)) (orequal (dec-sr-op-in op sle ule fle)) (sign 0) (needs 0))
    (declare (type (unsigned-byte 8) op w sign) (type (unsigned-byte 32) a b) (type (unsigned-byte 64) need needs))
    (when swap (let ((x a)) (declare (type (unsigned-byte 32) x)) (setq a b b x)))
    (let* ((s (dec-em-shape a)) (r (dec-em-shape b)) (const (and (dec-const-p b) (= (dv-var b) 0))))
      (declare (type (unsigned-byte 64) s r))
      (cond
        ;; x == 0
        ((and equal (not float) const (= (dv-imm b) 0) (/= (dec-sh-kind s) +dec-sh-float+))
         (dec-em-zero-test a (if (= op (dop eq)) (- 1 invert) invert) prec))
        ;; an order of floats that is not so: one may be no number
        ((and float (= invert 1) (not equal))
         (dec-in-brackets (14 prec) (dec-say "!") (dec-em-compare v 0 14)))
        (t
         (cond
           (float (setq need (dec-need +dec-need-float+ w) needs need))
           ((and (= (dec-sh-kind s) +dec-sh-ptr+) (= (dec-sh-kind r) +dec-sh-ptr+) (not (dec-sr-op-in op slt sle))
                 (dec-em-same-type-p (dec-sh-to s) (dec-sh-to r)))
            (setq need (dec-need +dec-need-any+ w) needs need))
           ((dec-sr-op-in op slt sle) (setq need (dec-need +dec-need-signed+ w) needs need))
           ((dec-sr-op-in op ult ule) (setq need (dec-need +dec-need-unsigned+ w) needs need))
           ((and const (= w 8) (dec-em-char-p a) (< (dv-imm b) 127)) (setq need (dec-need +dec-need-any+ w) needs need))
           (t
            ;; equal: both read the same way, or both types have just the width
            (setq s (dec-em-operand-shape a 0 w) r (dec-em-operand-shape b 0 w)
                  need (dec-need +dec-need-unsigned+ w) needs need)
            (cond ((and (= (dec-sh-signed s) 1) (or const (= (dec-sh-signed r) 1)))
                   ;; an int and a uint32_t meet in uint32_t, where a negative number is another one
                   (cond ((and (= (dec-sh-tu s) 0) (or const (= (dec-sh-tu r) 0)))
                          (setq need (dec-need +dec-need-number+ w) needs need))
                         ((not (and (= (dec-sh-unsigned s) 1) (or const (= (dec-sh-unsigned r) 1))))
                          (setq need (dec-need +dec-need-signed+ w) needs need))))
                  ((and (not const) (= (dec-sh-bits s) w) (= (dec-sh-bits r) w))
                   (setq need (dec-need +dec-need-low+ w) needs need)))))
         ;; which way round: < 1, <= 2, > 3, >= 4
         (setq sign (cond (equal 0) (orequal 2) (t 1)))
         (when (and (> sign 0) swap) (setq sign (+ sign 2)))
         (when (and (> sign 0) (= invert 1)) (setq sign (- 5 sign)))
         (dec-in-brackets ((if equal 9 10) prec)
           ;; a comparison in another has its brackets: a < b < c reads as what it is not
           (dec-em-as a need 11)
           (case sign
             (0 (if (dec-same-truth-p (= op (dop ne)) (= invert 1)) (dec-say " == ") (dec-say " != ")))
             (1 (dec-say " < ")) (2 (dec-say " <= ")) (3 (dec-say " > ")) (otherwise (dec-say " >= ")))
           (if (and const (= w 8) (dec-em-char-p a) (>= (dv-imm b) 9) (< (dv-imm b) 127))
               (progn (dec-out 39) (dec-em-character (logand (dv-imm b) 127) 39) (dec-out 39))
               (dec-em-as b needs 11)))))))
  nil)

(defun dec-em-zero-test (v invert prec)
  "DEC-EM-NOT-ZERO, or the condition that V is"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) invert prec))
  (if (and (= (dv-var v) 0) (or (dec-op-bool-p (dv-op v)) (dec-sr-op-in (dv-op v) copy const)
                                (and (= (dv-op v) (dop zext)) (= (dv-width (dv-a v)) 1))))
      (dec-em-condition v invert prec)
      (dec-em-not-zero v invert prec))
  nil)

(defun dec-em-condition (v invert prec)
  "the condition V, or (INVERT 1) its contrary: 0 or 1"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) invert prec))
  (let ((op (dv-op v)) (a (dv-a v)) (b (dv-b v)))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) a b))
    (cond
      ((= v 0) (dec-say "1"))
      ((/= (dv-var v) 0) (dec-em-not-zero v invert prec))
      ((= op (dop lnot)) (dec-em-condition a (- 1 invert) prec))
      ((dec-sr-op-in op land lor)
       (let* ((both (dec-same-truth-p (= op (dop land)) (= invert 0))) (own (if both 5 4)))
         (declare (type (unsigned-byte 8) own))
         (dec-in-brackets (own prec)
           (dec-em-condition a invert own)
           (if both (dec-say " && ") (dec-say " || "))
           ;; && and || read from the left whatever the brackets
           (dec-em-condition b invert own))))
      ((= op (dop const)) (if (dec-same-truth-p (= (dv-imm v) 0) (= invert 1)) (dec-say "1") (dec-say "0")))
      ((= op (dop funord))
       (when (= invert 1) (dec-say "!"))
       (dec-em-function v))
      ((dec-op-bool-p op) (dec-em-compare v invert prec))
      ((or (= op (dop copy)) (and (= op (dop zext)) (= (dv-width a) 1))) (dec-em-condition a invert prec))
      (t (dec-em-not-zero v invert prec))))
  nil)

;;; ---- statements ----------------------------------------------------------------------------------------------------

(defun dec-em-same-p (a b depth)
  "are A and B one value, as the text has it?"
  (declare (type (unsigned-byte 32) a b depth))
  (cond ((= a b) t)
        ((or (= a 0) (= b 0) (> depth 8)) nil)
        ((or (/= (dv-var a) 0) (/= (dv-var b) 0)) (= (dv-var a) (dv-var b)))
        ((/= (dv-op a) (dv-op b)) nil)
        ((dec-sr-op-in (dv-op a) const addr stack) (and (= (dv-imm a) (dv-imm b)) (= (dv-width a) (dv-width b))))
        ((dec-sr-op-in (dv-op a) add sub mul shl zext sext)
         (and (= (dv-width a) (dv-width b)) (= (dv-width (dv-a a)) (dv-width (dv-a b)))
              (dec-em-same-p (dv-a a) (dv-a b) (1+ depth))
              (or (= (aref *dec-op-args* (dv-op a)) 1) (dec-em-same-p (dv-b a) (dv-b b) (1+ depth)))))
        (t nil)))

(defun dec-em-target-p (v x addr width)
  "is V what is assigned to: the variable X, or the object of WIDTH bits at ADDR?"
  (declare (type (unsigned-byte 32) v x addr) (type (unsigned-byte 8) width))
  (if (/= x 0)
      (= (dv-var v) x)
      (and (= (dv-var v) 0) (= (dv-op v) (dop load)) (= (dv-width v) width) (dec-em-same-p (dv-a v) addr 0))))

(defun dec-em-peel (v least)
  "V without the changes of width that leave its LEAST low bits"
  (declare (type (unsigned-byte 32) v) (type (unsigned-byte 8) least))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (dotimes (i 8 x)
      (if (and (= (dv-var x) 0) (or (= (dv-op x) (dop copy))
                                    (and (dec-sr-op-in (dv-op x) trunc zext sext) (>= (dv-width (dv-a x)) least))))
          (setq x (dv-a x))
          (return x)))))

(defun dec-em-left (x addr want width)
  "what is assigned to"
  (declare (type (unsigned-byte 32) x addr want) (type (unsigned-byte 8) width))
  (if (/= x 0) (dec-em-variable x) (dec-em-access addr want width 0))
  nil)

(defun dec-em-compound (x addr want ty v)
  "the variable X or the object at ADDR, of the type TY, changed by itself: x += v, x++ -> was V such a change?"
  (declare (type (unsigned-byte 32) x addr want ty v))
  (let* ((w (dv-width v)) (k (dec-em-kind ty)) (bits (min 128 (* 8 (dec-em-bytes-of ty))))
         (e (dec-em-peel v (min w bits)))
         (op (dv-op e)) (a (dv-a e)) (b (dv-b e)) (low (dec-sr-op-in op add sub mul and or xor shl))
         (size 1) (by 0) (need 0) (done nil))
    (declare (type (unsigned-byte 8) w k op) (type (unsigned-byte 32) bits e a b size by)
             (type (unsigned-byte 64) need))
    (when (and (= (dv-var e) 0) (= (aref *dec-op-args* op) 2)
               (or low (and (= e v) (dec-sr-op-in op shr sar sdiv srem udiv urem fadd fsub fmul fdiv))))
      (macrolet ((target-p (o) `(dec-em-target-p (if low (dec-em-peel ,o (min w bits)) ,o) x addr w)))
        (when (and (dec-op-comm-p op) (not (target-p a)) (target-p b))
          (let ((o a)) (declare (type (unsigned-byte 32) o)) (setq a b b o)))
        (when (target-p a)
          (cond
            ((= k +dec-ty-ptr+)
             ;; a pointer moves by what it points to
             (setq size (dec-em-bytes-of (dec-em-elem ty)) by b need (dec-need +dec-need-low+ (dv-width b)))
             (when (and (dec-sr-op-in op add sub) (> size 0))
               (cond ((dec-const-p b) (setq done (= (mod (dec-signed b) size) 0)))
                     ((= size 1) (setq done (not (dec-em-pointer-p b))))
                     ((and (dec-em-scaled-p b)
                           (= size (if (= (dv-op b) (dop mul)) (dv-imm (dv-b b))
                                   (ash 1 (logand (dv-imm (dv-b b)) 15)))))
                      (setq done t by (dv-a b))))))
            ((dec-sr-op-in op fadd fsub fmul fdiv)
             (setq done (= k +dec-ty-float+) by b need (dec-need +dec-need-float+ w)))
            ((not (or (= k +dec-ty-int+) (= k +dec-ty-uint+) (= k +dec-ty-word+) (= k +dec-ty-char+))) nil)
            (low (setq done (>= (dec-sh-bits (dec-em-shape-of-type ty w)) (min w bits)) by b
                       need (cond ((dec-sr-op-in op and or xor) (dec-need +dec-need-mask+ (dv-width b)))
                                  ((= op (dop shl)) (dec-need +dec-need-unsigned+ (dv-width b)))
                                  (t (dec-need +dec-need-low+ (dv-width b))))))
            ((/= bits w) nil)
            ((dec-sr-op-in op sar sdiv srem)
             (setq done (= k +dec-ty-int+) by b
                   need (if (= op (dop sar)) (dec-need +dec-need-unsigned+ (dv-width b))
                              (dec-need +dec-need-signed+ w))))
            (t (setq done (or (= k +dec-ty-uint+) (= k +dec-ty-word+)) by b
                     need (dec-need +dec-need-unsigned+ (dv-width b))))))))
    (when done
      (let* ((const (and (dec-const-p by) (= (dv-var by) 0) (dec-sr-op-in op add sub)))
             (n (if const (floor (dec-signed by) size) 0)))
        (declare (type (signed-byte 64) n))
        (when (= op (dop sub)) (setq n (- n)))
        (cond
          ((and const (/= n 0) (<= (abs n) 1073741824))
           (dec-em-left x addr want w)
           (cond ((= n 1) (dec-say "++"))
                 ((= n -1) (dec-say "--"))
                 ((> n 0) (dec-say " += ") (dec-em-literal n))
                 (t (dec-say " -= ") (dec-em-literal (- n)))))
          (t (dec-em-left x addr want w)
             (dec-say " ")
             (cond ((dec-sr-op-in op add fadd) (dec-say "+")) ((dec-sr-op-in op sub fsub) (dec-say "-"))
                   ((dec-sr-op-in op mul fmul) (dec-say "*")) ((dec-sr-op-in op sdiv udiv fdiv) (dec-say "/"))
                   ((dec-sr-op-in op srem urem) (dec-say "%")) ((= op (dop and)) (dec-say "&"))
                   ((= op (dop or)) (dec-say "|")) ((= op (dop xor)) (dec-say "^")) ((= op (dop shl)) (dec-say "<<"))
                   (t (dec-say ">>")))
             (dec-say "= ")
             (dec-em-as by need 1)))))
    done))

(defun dec-em-set (x v computed)
  "the variable X is given V; COMPUTED 1: V is computed here, and X is its own variable"
  (declare (type (unsigned-byte 32) x v) (type (unsigned-byte 8) computed))
  (let ((ty (aref *dec-em-type* x)) (own (dv-var v)))
    (declare (type (unsigned-byte 32) ty own))
    ;; V as an expression, not as the variable that it is
    (when (= computed 1) (setf (dv-var v) 0 (aref *dec-em-shape* v) 0))
    (unless (dec-em-compound x 0 0 ty v)
      (dec-say (dec-em-variable x) " = " (dec-em-as v (dec-em-need-of ty (dv-width v)) 1)))
    (when (= computed 1) (setf (dv-var v) own (aref *dec-em-shape* v) 0)))
  nil)

(defun dec-em-action (v)
  "the statement of the value V, without its semicolon"
  (declare (type (unsigned-byte 32) v))
  (cond
    ((= (dv-op v) (dop store))
     (let* ((b (dv-b v)) (w (dv-width b)) (want (if (/= (dv-type v) 0) (dv-type v) (dec-em-type-of b)))
            (ty (dec-em-access-type (dv-a v) want w)))
       (declare (type (unsigned-byte 32) b want ty) (type (unsigned-byte 8) w))
       (unless (dec-em-compound 0 (dv-a v) want ty b)
         (dec-say (dec-em-access (dv-a v) want w 0) " = " (dec-em-as b (dec-em-need-of ty w) 1)))))
    ((/= (dv-var v) 0) (dec-em-set (dv-var v) v 1))
    ((= (dv-op v) (dop load)) (dec-say "(void)" (dec-em-natural v 14)))
    (t (dec-em-natural v 0)))
  nil)

(define-dec-fl-array *dec-em-phi* 512 (unsigned-byte 32) "the phis of an edge whose variables are not set yet")

(defun dec-em-blocked-p (phi cell n)
  "does another of the N phis waiting read the variable of PHI?"
  (declare (type (unsigned-byte 32) phi cell n))
  (let ((x (dv-var phi)))
    (declare (type (unsigned-byte 32) x))
    (and (= (aref *dec-em-saved* x) 0)
         (dotimes (i n nil)
           (let ((p (aref *dec-em-phi* i)))
             (declare (type (unsigned-byte 32) p))
             (when (and (/= p phi) (dec-sr-has-var-p (dec-arg p cell) x 0)) (return t)))))))

(defun dec-em-line-end (inline)
  (declare (type (unsigned-byte 8) inline))
  (when (= inline 0) (dec-say-line ";"))
  nil)

(defun dec-em-edge (s depth inline)
  "the variables that the statement S sets, all at once: one is set when no other still reads it, and where each waits
   for another the old value of one is kept. INLINE 1: in the brackets of a for, where there is one"
  (declare (type (unsigned-byte 32) s depth) (type (unsigned-byte 8) inline))
  (let* ((e (logand (ds-value s) #xFFFFFFFF)) (v (db-first (dec-sr-to e))) (cell (dec-sr-cell e)) (n 0) (open nil)
         (level depth))
    (declare (type (unsigned-byte 32) e v cell n level))
    (loop
      (when (or (= v 0) (/= (dv-op v) (dop phi))) (return))
      (when (and (dec-sr-copy-p v (dec-arg v cell)) (or (= (ds-init s) 0) (= (ds-init s) v)) (/= (ds-step s) v)
                 (< n 512))
        (setf (aref *dec-em-phi* n) v)
        (setq n (1+ n)))
      (setq v (dv-next v)))
    (loop
      (when (= n 0) (return))
      (let ((at n))
        (declare (type (unsigned-byte 32) at))
        (dotimes (i n) (unless (dec-em-blocked-p (aref *dec-em-phi* i) cell n) (setq at i) (return)))
        (cond
          ((< at n)
           (let ((p (aref *dec-em-phi* at)) (saved 0))
             (declare (type (unsigned-byte 32) p) (type (unsigned-byte 8) saved))
             (when (= inline 0) (dec-em-indent level))
             ;; its own old value, if it is kept, is still its own
             (setq saved (aref *dec-em-saved* (dv-var p)))
             (setf (aref *dec-em-saved* (dv-var p)) 0)
             (if (= saved 1)
                 (progn (dec-say (dec-em-variable (dv-var p)) " = ")
                        (dec-em-as (dec-arg p cell) (dec-em-need-of (aref *dec-em-type* (dv-var p)) (dv-width p)) 1))
                 (dec-em-set (dv-var p) (dec-arg p cell) 0))
             (setf (aref *dec-em-saved* (dv-var p)) saved)
             (dec-em-line-end inline)
             (loop for i of-type (unsigned-byte 32) from at below (1- n)
                   do (setf (aref *dec-em-phi* i) (aref *dec-em-phi* (1+ i))))
             (setq n (1- n))))
          (t
           (unless open
             (dec-em-indent level)
             (dec-say-line "{")
             (setq open t level (1+ level)))
           (let ((x (dv-var (aref *dec-em-phi* 0))))
             (declare (type (unsigned-byte 32) x))
             (dec-em-indent level)
             (setf (aref *dec-em-saved* x) 1)
             (setq *dec-em-declared* x *dec-em-declares* 0)
             (dec-em-declare (aref *dec-em-type* x) #xFFFFFFFF 0 0)
             (setf (aref *dec-em-saved* x) 0)
             (dec-say-line " = " (dec-em-variable x) ";")
             (setf (aref *dec-em-saved* x) 1))))))
    (when open
      (dec-em-indent depth)
      (dec-say-line "}")
      (loop for x of-type (unsigned-byte 32) from 1 to (dx-count) do (setf (aref *dec-em-saved* x) 0))))
  nil)

(defun dec-em-label (b)
  "the name of the label of block B"
  (declare (type (unsigned-byte 32) b))
  (dec-say "loc_" (dec-em-address (+ (if (/= *dec-em-func* 0) (df-addr *dec-em-func*) 0) (db-pc b))))
  nil)

(defun dec-em-simple (s)
  "the first or the last part of a for: a statement without its semicolon"
  (declare (type (unsigned-byte 32) s))
  (cond ((= s 0) nil)
        ((= (ds-kind s) +dec-st-edge+) (dec-em-edge s 0 1))
        ((= (ds-kind s) +dec-st-value+) (dec-em-action (ds-cond s))))
  nil)

(defun dec-em-case-value (s)
  "the number of the case S, as the switch reads its value"
  (declare (type (unsigned-byte 32) s))
  (let* ((c (db-cond (ds-block s))) (w (dv-width c)) (sh (dec-em-shape c)) (x (ds-value s)))
    (declare (type (unsigned-byte 32) c) (type (unsigned-byte 8) w) (type (unsigned-byte 64) sh x))
    (cond ((and (dec-em-char-p c) (or (and (>= x 32) (< x 127)) (= x 9) (= x 10) (= x 13)))
           (dec-out 39) (dec-em-character (logand x 127) 39) (dec-out 39))
          ((and (= (dec-sh-signed sh) 1) (= (dec-sh-unsigned sh) 0))
           (let ((n (if (>= w 64) (sext 64 x) (if (logbitp (1- w) x) (- (sext 64 (logand x (1- (ash 1 w)))) (ash 1 w))
                                                  (sext 64 x)))))
             (declare (type (signed-byte 64) n))
             (dec-em-signed-literal n w 0)))
          (t (dec-em-literal x))))
  nil)

(defun dec-em-list (list depth)
  "the statements of LIST"
  (declare (type (unsigned-byte 32) list depth))
  (let ((s list))
    (declare (type (unsigned-byte 32) s))
    (loop
      (when (or (= s 0) (> depth 1000)) (return))
      (let ((k (ds-kind s)) (c (ds-cond s)) (no (ds-invert s)))
        (declare (type (unsigned-byte 8) k no) (type (unsigned-byte 32) c))
        (cond
          ((= k +dec-st-block+)
           (let ((v (db-first (ds-block s))))
             (declare (type (unsigned-byte 32) v))
             (loop (when (= v 0) (return))
                   (when (dec-stmt-value-p v)
                     (dec-em-indent depth)
                     (dec-say-line (dec-em-action v) ";"))
                   (setq v (dv-next v)))))
          ((= k +dec-st-edge+) (dec-em-edge s depth 0))
          ((= k +dec-st-value+) (dec-em-indent depth) (dec-say-line (dec-em-simple s) ";"))
          ((= k +dec-st-label+)
           ;; a label needs a statement after it
           (dec-em-indent (max 1 (1- depth)))
           (dec-say (dec-em-label (ds-block s)) ":")
           (if (= (ds-next s) 0) (dec-say-line ";") (dec-say-line "")))
          ((= k +dec-st-if+)
           (dec-em-indent depth)
           (if (and (= (ds-body s) 0) (= (ds-else s) 0))
               (dec-say-line "(void)(" (dec-em-condition c no 0) ");")
               (let ((x s))
                 (declare (type (unsigned-byte 32) x))
                 (loop
                   (dec-say-line "if (" (dec-em-condition (ds-cond x) (ds-invert x) 0) ") {")
                   (dec-em-list (ds-body x) (1+ depth))
                   (dec-em-indent depth)
                   (let ((e (ds-else x)))
                     (declare (type (unsigned-byte 32) e))
                     (cond ((= e 0) (dec-say-line "}") (return))
                           ((and (= (ds-kind e) +dec-st-if+) (= (ds-next e) 0) (/= (ds-body e) 0))
                            (dec-say "} else ")
                            (setq x e))
                           (t (dec-say-line "} else {")
                              (dec-em-list e (1+ depth))
                              (dec-em-indent depth)
                              (dec-say-line "}")
                              (return))))))))
          ((or (= k +dec-st-while+) (= k +dec-st-for+) (= k +dec-st-loop+) (= k +dec-st-do+) (= k +dec-st-switch+))
           (dec-em-indent depth)
           (cond ((= k +dec-st-while+) (dec-say-line "while (" (dec-em-condition c no 0) ") {"))
                 ((= k +dec-st-for+)
                  (dec-say "for (" (dec-em-simple (ds-init s)) "; " (dec-em-condition c no 0) "; ")
                  (dec-say-line (dec-em-simple (ds-step s)) ") {"))
                 ((= k +dec-st-loop+) (dec-say-line "for (;;) {"))
                 ((= k +dec-st-do+) (dec-say-line "do {"))
                 (t (dec-say-line "switch (" (dec-em-switched c) ") {")))
           (dec-em-list (ds-body s) (if (= k +dec-st-switch+) depth (1+ depth)))
           (dec-em-indent depth)
           (if (= k +dec-st-do+) (dec-say-line "} while (" (dec-em-condition c no 0) ");") (dec-say-line "}")))
          ((or (= k +dec-st-case+) (= k +dec-st-default+))
           (dec-em-indent depth)
           (if (= k +dec-st-case+) (dec-say-line "case " (dec-em-case-value s) ":") (dec-say-line "default:"))
           (if (/= (ds-body s) 0)
               (dec-em-list (ds-body s) (1+ depth))
               (when (= (ds-next s) 0) (dec-em-indent (1+ depth)) (dec-say-line "break;"))))
          ((= k +dec-st-break+) (dec-em-indent depth) (dec-say-line "break;"))
          ((= k +dec-st-continue+) (dec-em-indent depth) (dec-say-line "continue;"))
          ((= k +dec-st-goto+) (dec-em-indent depth) (dec-say-line "goto " (dec-em-label (ds-block s)) ";"))
          ((= k +dec-st-return+)
           (dec-em-indent depth)
           (if (or (= c 0) (= (dec-em-kind *dec-em-returns*) +dec-ty-void+))
               (dec-say-line "return;")
               (dec-say-line "return " (dec-em-as c (dec-em-need-of *dec-em-returns* (dv-width c)) 0) ";")))))
      (setq s (ds-next s))))
  nil)

(defun dec-em-switched (c)
  "the value that a switch reads: a whole number, its cases' (DEC-EM-CASE-VALUE)"
  (declare (type (unsigned-byte 32) c))
  (let ((s (dec-em-shape c)) (w (dv-width c)))
    (declare (type (unsigned-byte 64) s) (type (unsigned-byte 8) w))
    (if (or (and (= (dec-sh-kind s) +dec-sh-int+) (= (dec-sh-signed s) 1) (= (dec-sh-unsigned s) 0)) (dec-em-char-p c))
        (dec-em-natural c 0)
        (dec-em-as c (dec-need +dec-need-unsigned+ w) 0)))
  nil)

;;; ---- a function ----------------------------------------------------------------------------------------------------

(defun dec-em-find-types ()
  "the type of each variable, of the function's result, and the bytes of the frame that no variable has"
  (let ((ty (if (/= *dec-em-func* 0) (df-type *dec-em-func*) 0)))
    (declare (type (unsigned-byte 32) ty))
    (setq *dec-em-frame-lo* 0 *dec-em-frame-hi* 0 *dec-em-returns* 0 *dec-em-steps* 0)
    (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
          do (setf (aref *dec-em-type* x) (dx-type x) (aref *dec-em-used* x) 0 (aref *dec-em-saved* x) 0)
             (when (and (= (dx-type x) 0) (= (dx-kind x) +dec-var-stack+))
               (setf (aref *dec-em-type* x)
                     (case (dx-size x)
                       ((1 2 4 8) (dec-em-plain +dec-ty-uint+ (dx-size x)))
                       (otherwise (dec-em-plain +dec-em-bytes+ 0)))))
             ;; a parameter has the type that the function's says
             (when (and (= (dx-kind x) +dec-var-param+) (= (dec-em-kind ty) +dec-ty-func+))
               (let ((m (dt-fields ty)) (n (dx-index x)))
                 (declare (type (unsigned-byte 32) m n))
                 (loop (when (or (= m 0) (= n 0)) (return)) (setq m (dm-next m) n (1- n)))
                 (when (and (/= m 0) (/= (dm-type m) 0)) (setf (aref *dec-em-type* x) (dm-type m))))))
    (loop for v of-type (unsigned-byte 32) from 0 to (dv-count) do (setf (aref *dec-em-shape* v) 0))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (/= (db-order b) 0)
               (let ((v (db-first b)))
                 (declare (type (unsigned-byte 32) v))
                 (loop
                   (when (= v 0) (return))
                   (let ((x (dv-var v)) (op (dv-op v)))
                     (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) op))
                     (dec-em-frame-byte v)
                     (dotimes (k (dec-nargs v)) (dec-em-frame-byte (dec-arg v k)))
                     ;; a variable of which nothing is known: a float if floats are computed in it
                     (when (and (/= x 0) (= (dx-type x) 0) (/= (dx-kind x) +dec-var-stack+)
                                (or (= (aref *dec-em-type* x) 0) (dec-em-float-op-p op)))
                       (when (or (/= (dx-kind x) +dec-var-param+) (= (aref *dec-em-type* x) 0))
                         (unless (= op (dop phi))
                           (setf (aref *dec-em-type* x) (dec-em-type-of v)))))
                     (when (= op (dop entry)) (setf (aref *dec-em-used* x) 2)))
                   (setq v (dv-next v))))))
    (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
          do (when (= (aref *dec-em-type* x) 0)
               (setf (aref *dec-em-type* x)
                     (dec-em-plain +dec-ty-uint+ (if (= (dx-size x) 0) *dec-pointer-bytes* (logand (dx-size x) 255))))))
    (cond ((= (dec-em-kind ty) +dec-ty-func+)
           (setq *dec-em-returns* (if (= (dt-elem ty) 0) (dec-em-plain +dec-ty-void+ 0) (dt-elem ty))))
          (t (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
                   do (when (and (/= (db-order b) 0) (= (db-end b) +dec-end-return+) (/= (db-cond b) 0)
                                 (= *dec-em-returns* 0))
                        (setq *dec-em-returns* (dec-em-type-of (db-cond b)))))
             (when (= *dec-em-returns* 0) (setq *dec-em-returns* (dec-em-plain +dec-ty-void+ 0))))))
  nil)

(defun dec-em-frame-byte (v)
  "the frame has the byte of V, an address in it, if no variable has"
  (declare (type (unsigned-byte 32) v))
  (let* ((sum (and (dec-sr-op-in (dv-op v) add) (= (dv-op (dv-a v)) (dop stack)) (dec-const-p (dv-b v))))
         (at (sext 64 (dv-imm (if sum (dv-a v) v)))))
    (declare (type (signed-byte 64) at))
    (when sum (setq at (+ at (dec-signed (dv-b v)))))
    (when (and (or sum (= (dv-op v) (dop stack))) (= (dec-em-stack-variable at) 0))
      (setq *dec-em-frame-lo* (min *dec-em-frame-lo* at) *dec-em-frame-hi* (max *dec-em-frame-hi* (+ at 16)))))
  nil)

(defun dec-em-param (n)
  "the variable that is parameter N, 0: none"
  (declare (type (unsigned-byte 32) n))
  (let ((r 0))
    (declare (type (unsigned-byte 32) r))
    (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
          do (when (and (= (dx-kind x) +dec-var-param+) (= (dx-index x) n)) (setq r x) (return)))
    r))

(defun dec-em-head (f)
  "the declaration of the function F that is in the tables, with the names of its parameters"
  (declare (type (unsigned-byte 32) f))
  (let* ((ty (if (/= f 0) (df-type f) 0)) (known (= (dec-em-kind ty) +dec-ty-func+))
         (n 0))
    (declare (type (unsigned-byte 32) ty n))
    (unless known
      (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
            do (when (= (dx-kind x) +dec-var-param+) (setq n (max n (1+ (min (dx-index x) 255)))))))
    (when (and (/= f 0) (logtest (df-flags f) +dec-func-static+)) (dec-say "static "))
    ;; what it returns may be a pointer to a function, whose declaration is round this one
    (setq *dec-em-declares* 4 *dec-em-declared* f *dec-em-head-args* n)
    (dec-em-declare *dec-em-returns* #xFFFFFFFF 0 0))
  nil)

(defun dec-em-head-name (f n)
  "the name of the function F and its parameters, N where its type does not say"
  (declare (type (unsigned-byte 32) f n))
  (let* ((ty (if (/= f 0) (df-type f) 0)) (known (= (dec-em-kind ty) +dec-ty-func+)) (m (if known (dt-fields ty) 0)))
    (declare (type (unsigned-byte 32) ty m))
    (if (/= f 0) (dec-em-func-name f) (dec-say "func"))
    (dec-say "(")
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop
        (when (or (> i 255) (if known (= m 0) (>= i n))) (return))
        (when (> i 0) (dec-say ", "))
        (let ((x (dec-em-param i)))
          (declare (type (unsigned-byte 32) x))
          (cond ((/= x 0)
                 (setq *dec-em-declared* x *dec-em-declares* 0)
                 (dec-em-declare (aref *dec-em-type* x) #xFFFFFFFF 0 1))
                (t
                 ;; one that the function does not read
                 (let ((pty (if (and known (/= (dm-type m) 0)) (dm-type m) (dec-em-word 32))))
                   (declare (type (unsigned-byte 32) pty))
                   (setq *dec-em-declared* i *dec-em-declares* 5)
                   (dec-em-declare pty (if (and known (/= (dm-name m) 0)) (dm-name m) #xFFFFFFFF) 0 1)))))
        (setq i (1+ i))
        (when known (setq m (dm-next m))))
      (when (= i 0) (dec-say "void"))
      (when (and (/= f 0) (logtest (df-flags f) +dec-func-variadic+) (> i 0)) (dec-say ", ...")))
    (dec-say ")"))
  nil)

(defun dec-em-comment (f)
  "what is known of F that C does not say"
  (declare (type (unsigned-byte 32) f))
  (dec-say "/* " (dec-em-address (df-addr f)))
  (when (/= (df-size f) 0) (dec-say ", " (dec-em-decimal (df-size f)) " bytes"))
  (when (and (/= (df-name f) 0) (not (logtest (df-flags f) +dec-func-named+)))
    (dec-say "; the name is a guess, " (dec-em-decimal (df-score f)) " of 1000"))
  (when (/= (df-why f) 0) (dec-say "; not read back, reason " (dec-em-decimal (df-why f))))
  (dec-say-line " */")
  nil)

(defun dec-emit-func (f s)
  "the definition of the function F, which is in the tables and whose first statement is S. F 0: of no function"
  (declare (type (unsigned-byte 32) f s))
  (setq *dec-em-func* f)
  (dec-em-index-data)
  (when (/= f 0) (dec-em-comment f))
  (when (or (= f 0) (= (df-why f) 0))
    (dec-em-find-types)
    ;; which variables the text names
    (setq *dec-em-frame* 0 *dec-em-dry* 1)
    (dec-em-list s 1)
    (setq *dec-em-dry* 0)
    (dec-em-head f)
    (dec-say-line "")
    (dec-say-line "{")
    (let ((any nil))
      (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
            do (when (and (logtest (aref *dec-em-used* x) 1) (/= (dx-kind x) +dec-var-param+))
                 (let ((start (logtest (aref *dec-em-used* x) 2)))
                   (dec-em-indent 1)
                   (setq any t *dec-em-declared* x *dec-em-declares* 0)
                   (dec-em-declare (aref *dec-em-type* x) #xFFFFFFFF (dx-size x) 0)
                   (if start
                       (dec-say-line "; /* what a register held at the start */")
                       (dec-say-line ";")))))
      (when (= *dec-em-frame* 1)
        (setq any t)
        (dec-em-indent 1)
        (dec-say-line "uint8_t frame[" (dec-em-decimal (- *dec-em-frame-hi* *dec-em-frame-lo*)) "];"))
      (when any (dec-say-line "")))
    (dec-em-list s 1)
    (dec-say-line "}"))
  (dec-say-line "")
  nil)

;;; ---- the header ----------------------------------------------------------------------------------------------------

(defmacro dec-say-helpers ()
  "the functions of C for the operations that C has no operator for, for each width"
  (flet ((lines (&rest text) (loop for x in text collect `(dec-say-line ,x))))
    `(progn
       ,@(lines "#include <math.h>" "#include <stdbool.h>" "#include <stddef.h>" "#include <stdint.h>"
                  "#include <string.h>" ""
                "/* Signed arithmetic wraps and >> of a negative number keeps its sign: compile with -fwrapv."
                "   UNDEFINED is a value that the program computes from nothing; call_result(x, n) is what the call"
                "   gave x left in the convention's register n. */"
                "#define UNDEFINED 0" ""
                "static inline float f32_of_bits(uint32_t x) { float f; memcpy(&f, &x, 4); return f; }"
                "static inline uint32_t bits_of_f32(float f) { uint32_t x; memcpy(&x, &f, 4); return x; }"
                "static inline double f64_of_bits(uint64_t x) { double f; memcpy(&f, &x, 8); return f; }"
                "static inline uint64_t bits_of_f64(double f) { uint64_t x; memcpy(&x, &f, 8); return x; }")
       ,@(loop for (w wide) in '((8 16) (16 32) (32 64))
               append (lines
                       (format nil
                   "static inline int~D_t mulhs~D(int~D_t a, int~D_t b) { return (int~D_t)((int~D_t)a * b >> ~D); }"
                               w w w w w wide w)
                       (format nil
                  "static inline uint~D_t mulhu~D(uint~D_t a, uint~D_t b) { return (uint~D_t)((uint~D_t)a * b >> ~D); }"
                               w w w w w wide w)))
       ,@(lines
          "static inline uint64_t mulhu64(uint64_t a, uint64_t b)"
          "{"
          "    uint64_t al = (uint32_t)a, ah = a >> 32, bl = (uint32_t)b, bh = b >> 32;"
          "    uint64_t m = ah * bl + (al * bl >> 32), n = al * bh + (uint32_t)m;"
          "    return ah * bh + (m >> 32) + (n >> 32);"
          "}"
          "static inline int64_t mulhs64(int64_t a, int64_t b)"
          "{"
          "    uint64_t h = mulhu64((uint64_t)a, (uint64_t)b);"
          "    return (int64_t)(h - (a < 0 ? (uint64_t)b : 0) - (b < 0 ? (uint64_t)a : 0));"
          "}")
       ,@(loop for w in '(8 16 32 64)
               for u = (format nil "uint~D_t" w)
               append (lines
                       (format nil
                   "static inline ~A rol~D(~A x, unsigned n) { n &= ~D; return (~A)(x << n | x >> (-n & ~D)); }"
                               u w u (1- w) u (1- w))
                       (format nil
                   "static inline int clz~D(~A x) { int n = 0; while (n < ~D && !(x >> (~D - n) & 1)) n++; return n; }"
                               w u w (1- w))
                       (format nil
                   "static inline int ctz~D(~A x) { int n = 0; while (n < ~D && !(x >> n & 1)) n++; return n; }"
                               w u w)
                       (format nil
                   "static inline int popcnt~D(~A x) { int n = 0; while (x) { x &= (~A)(x - 1); n++; } return n; }"
                               w u u)
                       (format nil "static inline ~A bswap~D(~A x)~A" u w u
                               (if (= w 8)
                                   " { return x; }"
                          (format nil
                        " { ~A r = 0; for (int i = ~D; i--; x >>= 8) r = (~A)(r << 8 | (x & 255)); return r; }"
                                           u (/ w 8) u)))))
       ,@(lines "typedef struct uint128_t { uint64_t w[2]; } uint128_t;" ""))))

(define-dec-fl-array *dec-em-done* 65536 (unsigned-byte 8) "of a type: 1 being written, 2 written")
(define-dec-fl-array *dec-em-open* 256 (unsigned-byte 32) "the structs that wait for one of their members'")

(defun dec-em-struct-p (ty)
  (declare (type (unsigned-byte 32) ty))
  (and (/= ty 0) (< ty 65536) (or (= (dt-kind ty) +dec-ty-struct+) (= (dt-kind ty) +dec-ty-class+))))

(defun dec-em-inside (ty)
  "the struct that an object of the type TY is, or is an array of; 0: none"
  (declare (type (unsigned-byte 32) ty))
  (let ((x ty))
    (declare (type (unsigned-byte 32) x))
    (dotimes (i 8 0)
      (cond ((or (= x 0) (>= x 65536)) (return 0))
            ((= (dt-kind x) +dec-ty-array+) (setq x (dt-elem x)))
            ((dec-em-struct-p x) (return x))
            (t (return 0))))))

(defun dec-em-waits-for (ty)
  "a struct that TY has inside and that is not written, 0: none"
  (declare (type (unsigned-byte 32) ty))
  (if (and (/= (dt-base ty) 0) (= (aref *dec-em-done* (dt-base ty)) 0))
      (dt-base ty)
      (let ((m (dt-fields ty)))
        (declare (type (unsigned-byte 32) m))
        (loop
          (when (= m 0) (return 0))
          (let ((x (dec-em-inside (dm-type m))))
            (declare (type (unsigned-byte 32) x))
            (when (and (/= x 0) (= (aref *dec-em-done* x) 0)) (return x)))
          (setq m (dm-next m))))))

(defun dec-em-gap (from to)
  "bytes of a struct of which nothing is known"
  (declare (type (unsigned-byte 32) from to))
  (when (< from to)
    (dec-say "    /* 0x" (dec-em-hex from) " */ uint8_t pad_" (dec-em-hex from))
    (dec-say-line "[" (dec-em-decimal (- to from)) "];"))
  nil)

(defun dec-em-fields (ty)
  "the definition of the struct TY"
  (declare (type (unsigned-byte 32) ty))
  (let ((m (dt-fields ty)) (at 0))
    (declare (type (unsigned-byte 32) m at))
    (dec-say "struct " (dec-em-type-name ty))
    (dec-say-line " {")
    (when (/= (dt-base ty) 0)
      (dec-say-line "    " (dec-em-type-name (dt-base ty)) " base;")
      (setq at (dec-em-bytes-of (dt-base ty))))
    (loop
      (when (= m 0) (return))
      ;; a member inside the one before it is not declared: an access to it is a cast
      (when (>= (dm-offset m) at)
        (dec-em-gap at (dm-offset m))
        (dec-say "    /* 0x" (dec-em-hex (dm-offset m)) " */ ")
        (let ((mty (if (= (dm-type m) 0) (dec-em-plain +dec-ty-uint+ 1) (dm-type m))))
          (declare (type (unsigned-byte 32) mty))
          (if (/= (dm-name m) 0)
              (dec-em-declare mty (dm-name m) 0 0)
              (progn (setq *dec-em-declares* 3 *dec-em-declared* m)
                     (dec-em-declare mty #xFFFFFFFF 0 0))))
        (dec-say-line ";")
        (setq at (wrap 32 (+ (dm-offset m) (max 1 (dec-em-bytes-of (dm-type m)))))))
      (setq m (dm-next m)))
    (dec-em-gap at (dt-size ty))
    (when (and (= at 0) (= (dt-size ty) 0)) (dec-say-line "    uint8_t pad_0;"))
    (dec-say "}; /* " (dec-em-decimal (dt-size ty)))
    (dec-say-line " bytes */")
    (dec-say-line ""))
  nil)

(defun dec-emit-types ()
  "the header: what the text needs of C, then every struct, after those that it has inside, then what is called and is not
   in the program. Made last: the functions' own walk finds some of it"
  (dec-say-helpers)
  (loop for ty of-type (unsigned-byte 32) from 1 to (dt-count)
        do (setf (aref *dec-em-done* ty) 0)
           (when (dec-em-struct-p ty)
             (dec-say "typedef struct " (dec-em-type-name ty) " ")
             (dec-say-line (dec-em-type-name ty) ";")))
  (dec-say-line "")
  (loop for ty of-type (unsigned-byte 32) from 1 to (dt-count)
        do (when (and (dec-em-struct-p ty) (= (aref *dec-em-done* ty) 0))
             (let ((sp 1))
               (declare (type (unsigned-byte 32) sp))
               (setf (aref *dec-em-open* 0) ty (aref *dec-em-done* ty) 1)
               (loop
                 (when (= sp 0) (return))
                 (let* ((x (aref *dec-em-open* (1- sp))) (y (if (< sp 256) (dec-em-waits-for x) 0)))
                   (declare (type (unsigned-byte 32) x y))
                   (cond ((/= y 0) (setf (aref *dec-em-open* sp) y (aref *dec-em-done* y) 1 sp (1+ sp)))
                         (t (dec-em-fields x)
                            (setf (aref *dec-em-done* x) 2)
                            (setq sp (1- sp)))))))))
  (dec-em-asked)
  nil)

(defun dec-em-asked ()
  "a declaration, of the old kind, of each function that is called and that the program has not"
  (dec-say-line "")
  (dec-say-line "uint32_t call_result();")
  (dotimes (k *dec-em-asked-n*)
    (let ((x (aref *dec-em-asked* k)))
      (declare (type (unsigned-byte 64) x))
      (dec-say (dec-em-type-name (aref *dec-em-asked-type* k)) " ")
      (if (logtest x +dec-em-asked-text+)
          (dec-em-spelt (logand x #xFFFFFFFF))
          (dec-say "func_" (dec-em-address x)))
      (dec-say-line "();")))
  nil)

;;; ---- a unit --------------------------------------------------------------------------------------------------------

(defun dec-em-prototype (f u)
  "the declaration of the function F, once in the unit U"
  (declare (type (unsigned-byte 32) f u))
  (when (/= (aref *dec-em-func-unit* f) u)
    (setf (aref *dec-em-func-unit* f) u)
    (when (logtest (df-flags f) +dec-func-static+) (dec-say "static "))
    (if (= (dec-em-kind (df-type f)) +dec-ty-func+)
        (progn (setq *dec-em-declares* 2 *dec-em-declared* f)
               (dec-em-declare (df-type f) #xFFFFFFFF 0 0)
               (dec-say-line ";"))
        ;; its parameters are not known: a declaration of the old kind
        (dec-say-line "uint32_t " (dec-em-func-name f) "();")))
  nil)

(defun dec-em-extern (d u)
  "the declaration of the datum D, once in the unit U"
  (declare (type (unsigned-byte 32) d u))
  (when (/= (dy-unit d) u)
    (setf (dy-unit d) u)
    (setq *dec-em-declares* 1 *dec-em-declared* d)
    (dec-say "extern ")
    (dec-em-declare (dec-em-datum-type (dy-addr d)) #xFFFFFFFF 0 0)
    (dec-say-line ";"))
  nil)

(defun dec-emit-unit (u)
  "the head of the unit U: what its functions use. Its functions (DEC-EMIT-FUNC) come after"
  (declare (type (unsigned-byte 32) u))
  (let ((lo (du-first u)) (hi (du-last u)))
    (declare (type (unsigned-byte 32) lo hi))
    (dec-em-index-data)
    (dec-say "/* ")
    (if (/= (du-name u) 0) (dec-em-text (du-name u)) (dec-say "unit " (dec-em-decimal u)))
    (dec-say ", from " (dec-em-address (df-addr lo)))
    (when (> u 1) (dec-say "; that it begins here is a guess, " (dec-em-decimal (du-score u)) " of 1000"))
    (dec-say-line " */")
    (dec-say-line "#include \"types.h\"")
    (dec-say-line "")
    (loop for r of-type (unsigned-byte 32) from 1 to (dr-count)
          do (when (and (>= (dr-from r) lo) (<= (dr-from r) hi) (= (dec-func-at (dr-addr r)) 0))
               (let ((d (dec-datum-at (dr-addr r) 0)))
                 (declare (type (unsigned-byte 32) d))
                 (when (/= d 0) (dec-em-extern d u)))))
    (dec-say-line "")
    (loop for f of-type (unsigned-byte 32) from lo to hi do (dec-em-prototype f u))
    (loop for r of-type (unsigned-byte 32) from 1 to (dr-count)
          do (when (and (>= (dr-from r) lo) (<= (dr-from r) hi))
               (let ((f (dec-func-at (dr-addr r))))
                 (declare (type (unsigned-byte 32) f))
                 (when (/= f 0) (dec-em-prototype f u)))))
    (loop for c of-type (unsigned-byte 32) from 1 to (dc-count)
          do (when (and (>= (dc-from c) lo) (<= (dc-from c) hi) (/= (dc-to c) 0)) (dec-em-prototype (dc-to c) u)))
    (dec-say-line ""))
  nil)

;;; ---- the tables as they are ----------------------------------------------------------------------------------------

(defmacro dec-em-op-name (op)
  "the name of the operation OP"
  `(case ,op ,@(loop for r in *dec-ops* for i from 0 collect `(,i (dec-say ,(string-downcase (first r)))))))

(defun dec-em-raw-value (v)
  "a value as an operand: a constant's number, else its index"
  (declare (type (unsigned-byte 32) v))
  (cond ((= v 0) (dec-say "-"))
        ((dec-const-p v) (dec-say "0x" (dec-em-hex (dv-imm v))))
        ((and (= (dv-block v) 0) (dec-sr-op-in (dv-op v) addr stack undef))
         (dec-say (dec-em-op-name (dv-op v)) ":0x" (dec-em-hex (dv-imm v))))
        (t (dec-say "v" (dec-em-decimal v))))
  nil)

(defun dec-emit-raw ()
  "the blocks and values of the function in the tables"
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (dec-say "b" (dec-em-decimal b) " +0x" (dec-em-hex (db-pc b)) ": order " (dec-em-decimal (db-order b))
                 " idom "
                    (dec-em-decimal (db-idom b)) " head " (dec-em-decimal (db-head b)) " from")
           (dotimes (k (db-npreds b)) (dec-say " b" (dec-em-decimal (de-from (+ (db-preds b) k)))))
           (dec-say-line "")
           (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (dec-say "  v" (dec-em-decimal v) ":" (dec-em-decimal (dv-width v)) " = " (dec-em-op-name (dv-op v)))
               (when (= (dv-op v) (dop call)) (dec-say " " (dec-em-raw-value (dv-a v)) ":"))
               (dotimes (k (dec-nargs v)) (dec-say " " (dec-em-raw-value (dec-arg v k))))
               (when (/= (dv-imm v) 0) (dec-say " #0x" (dec-em-hex (dv-imm v))))
               (when (/= (dv-var v) 0) (dec-say " var " (dec-em-decimal (dv-var v))))
               (when (/= (dv-type v) 0) (dec-say " type " (dec-em-decimal (dv-type v))))
               (dec-say-line " uses " (dec-em-decimal (dv-uses v)))
               (setq v (dv-next v))))
           (dec-say "  ")
           (case (db-end b)
             (0 (dec-say "no end")) (1 (dec-say "goto")) (2 (dec-say "if")) (3 (dec-say "switch"))
             (4 (dec-say "return"))
             (otherwise (dec-say "never")))
           (when (/= (db-cond b) 0) (dec-say " " (dec-em-raw-value (db-cond b))))
           (dotimes (k (dec-nsuccs b)) (dec-say " b" (dec-em-decimal (dec-succ b k))))
           (dec-say-line ""))
  nil)
