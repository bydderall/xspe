;;;; cxx.lisp - the C++ of a program: classes, methods, virtual calls, library functions and inlined containers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The order of use. Functions are in DF- and sorted before the first call; an index of one is kept here.
;;;;
;;;;   (dec-cxx-begin)          empties these tables, after DEC-BEGIN-PROGRAM
;;;;   (NAME-classes)           the object model's facts and the classes its type information gives
;;;;                            (DEFINE-DEC-OBJECT-MODEL); (NAME-match) names library functions (DEFINE-DEC-LIBRARY)
;;;;   (dec-cxx f)              on each function, in the first walk: what it does with its first argument
;;;;   (dec-cxx-program)        classes, hierarchy, methods, layouts from all of that
;;;;   (dec-cxx f)              again, in the second walk: its virtual calls and the library shapes inlined in it
;;;;
;;;; What a later pass reads: DT- class types (base, members), DF-CLASS (a class type), DF-SLOT and +DEC-FUNC-VIRTUAL+,
;;;; (DEC-CXX-VCALL v) -> a row of CXC-, (DEC-CXX-FOLD v) -> a row of CXZ-, DEC-CXX-IMPLICIT-P, CXF- for the rest.
;;;;
;;;; A fact of the type information is a fact. All else has a score of 1000: a vtable found because functions store its
;;;; address in their first argument, a constructor told from a destructor by the order of the stores, a method told by
;;;; the `this` it is passed. Below +DEC-CX-SURE+ nothing is written into DF- and DT-.

(in-package :core.dec)

(defconstant +dec-cx-sure+ 500)
(defconstant +dec-cx-none+ #xFFFFFFFF) ; an index that RTTI.LISP's tables do not have

;;; ---- tables of the program -------------------------------------------------------------------------------------

;; a class. TYPE its DT-; AP its primary vtable's address point, VT that vtable; BASES its first CXB- row
(defconstant +dec-cx-rtti+ 1)     ; from type information: its name and its bases are facts
(define-soa (dec-cx-class :conc-name cxk-) 8191
  (type (unsigned-byte 32)) (vt (unsigned-byte 32)) (bases (unsigned-byte 32)) (flags (unsigned-byte 8))
  (short (unsigned-byte 32))      ; the last part of its name, with no template arguments: a constructor's
  (ext (unsigned-byte 32))        ; the bytes its own methods reach from `this`
  (size (unsigned-byte 32))       ; what an allocation gave it, 0: none seen
  (vptr (unsigned-byte 32)) (depth (unsigned-byte 8)) (derived (unsigned-byte 32)) (score (unsigned-byte 16)))
;; a base class: BASE is at OFF of CLASS; VIRTUAL 1: OFF is not known
(define-soa (dec-cx-base :conc-name cxb-) 16383
  (base (unsigned-byte 32)) (off (unsigned-byte 32)) (virtual (unsigned-byte 8)) (next (unsigned-byte 32)))
;; a vtable: AP its address point, OFF where its vptr is in an object of CLASS; its slots from FIRST
(define-soa (dec-cx-vtable :conc-name cxv-) 16383
  (ap (unsigned-byte 64)) (off (unsigned-byte 32)) (class (unsigned-byte 32)) (first (unsigned-byte 32))
  (nslots (unsigned-byte 32)))
(defconstant +dec-cx-slot-pure+ 1) (defconstant +dec-cx-slot-dtor+ 2) (defconstant +dec-cx-slot-deleting+ 4)
;; a slot: the code at ADDR, FUNC its function, 0: no DF- begins there (the finder of functions may take ADDR)
(define-soa (dec-cx-slot :conc-name cxs-) 131071
  (addr (unsigned-byte 64)) (func (unsigned-byte 32)) (flags (unsigned-byte 8)))

;; what a function does with its first argument, in order
(defconstant +dec-cx-store+ 1)    ; the address VAL of a vtable stored at OFF
(defconstant +dec-cx-pass+ 2)     ; OFF from it passed on as first argument to function VAL
(defconstant +dec-cx-access+ 3)   ; SIZE bytes of kind TY (+DEC-TY-...+) read or written at OFF
(defconstant +dec-cx-newv+ 4)     ; a vtable VAL stored in the AUX bytes a call gave (OFF the call's value)
(defconstant +dec-cx-newg+ 5)     ; such bytes passed as first argument to function VAL
(define-soa (dec-cx-about :conc-name cxa-) 524287
  (kind (unsigned-byte 8)) (size (unsigned-byte 8)) (ty (unsigned-byte 8)) (score (unsigned-byte 16))
  (off (unsigned-byte 32)) (val (unsigned-byte 64)) (aux (unsigned-byte 32)))

;; a function, by its DF- index (no CXF-ALLOC). FIRST, NFACTS: its rows of CXA-
(defconstant +dec-cx-walked+ 1) (defconstant +dec-cx-noret+ 2)   ; it never returns
(defconstant +dec-cx-uses-this+ 4) (defconstant +dec-cx-in-slot+ 8) (defconstant +dec-cx-pure+ 16)
(defconstant +dec-cx-delete+ 32)  ; operator delete
(defconstant +dec-cx-conflict+ 64) ; classes with no common base pass their `this` to it: no method
(defconstant +dec-cx-pad-only+ 128) ; reached only from the unwind tables
(defconstant +dec-cx-ctor+ 1) (defconstant +dec-cx-dtor+ 2) (defconstant +dec-cx-deleting+ 3)
(define-soa (dec-cx-func :conc-name cxf-) 65535
  (flags (unsigned-byte 8)) (kind (unsigned-byte 8)) (class (unsigned-byte 32)) (score (unsigned-byte 16))
  (first (unsigned-byte 32)) (nfacts (unsigned-byte 32))
  (target (unsigned-byte 64))     ; a thunk's: the code it goes to, or the cell of data that holds it (INDIRECT 1)
  (delta (unsigned-byte 32)) (indirect (unsigned-byte 8)) (matched (unsigned-byte 32))
  (cand (unsigned-byte 32)) (votes (unsigned-byte 32)))

;; where the unwind tables go on: a landing pad's address
(define-soa (dec-cx-pad :conc-name cxp-) 65535 (addr (unsigned-byte 64)))
(defconstant +dec-block-pad+ 128) ; DB-FLAGS: an exception's landing pad, which no edge reaches

;;; ---- tables of one function ------------------------------------------------------------------------------------

;; a virtual call: VALUE calls slot SLOT of the object ROOT + OFF; CLASS the object's class (CXK-), 0 not known
(define-soa (dec-cx-vcall :conc-name cxc-) 8191
  (value (unsigned-byte 32)) (root (unsigned-byte 32)) (off (unsigned-byte 32)) (class (unsigned-byte 32))
  (slot (unsigned-byte 32)) (score (unsigned-byte 16)))
;; a library shape: VALUE is METHOD (text) of the library class of row SHAPE at ROOT + OFF; NEG 1: its negation; ELEM a
;; vector's element size; BLOCK the block whose end tests the count, of a count's drop
(define-soa (dec-cx-fold :conc-name cxz-) 8191
  (value (unsigned-byte 32)) (shape (unsigned-byte 8)) (method (unsigned-byte 32)) (root (unsigned-byte 32))
  (off (unsigned-byte 32)) (neg (unsigned-byte 8)) (weak (unsigned-byte 8)) (elem (unsigned-byte 32))
  (block (unsigned-byte 32)) (score (unsigned-byte 16)))

(declaim (type (simple-array (unsigned-byte 32) (65536)) *dec-cx-vcall-at* *dec-cx-fold-at* *dec-cx-class-of*)
         (type (simple-array (unsigned-byte 8) (65536)) *dec-cx-mark*)
         (type (simple-array (unsigned-byte 32) (8192)) *dec-cx-order*)
         (type (simple-array (unsigned-byte 32) (256)) *dec-cx-prims*)
         (type (simple-array (unsigned-byte 32) (64)) *dec-cx-stack*)
         (type (unsigned-byte 8) *dec-cx-solved* *dec-cx-word* *dec-cx-relative* *dec-cx-desc* *dec-cx-has-top*)
         (type (unsigned-byte 32) *dec-cx-indexed*)
         (type (unsigned-byte 64) *dec-cx-entry* *dec-cx-mask*)
         (type (signed-byte 64) *dec-cx-off* *dec-cx-vptr* *dec-cx-slot0* *dec-cx-stride* *dec-cx-top*))
(defparameter *dec-cx-vcall-at* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "value -> CXC-")
(defparameter *dec-cx-fold-at* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "value -> CXZ-")
(defparameter *dec-cx-class-of* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0) "DT- -> CXK-")
(defparameter *dec-cx-mark* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0)
  "how a value is read: 1 as a float, 2 as an address, 4 signed, 8 unsigned")
(defparameter *dec-cx-order* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0) "the blocks' walk")
(defparameter *dec-cx-prims* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
  "16 kind + size -> DT-")
(defparameter *dec-cx-stack* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-cx-solved* 0 "1: DEC-CXX-PROGRAM has run")
(defparameter *dec-cx-indexed* 0 "the functions in the index by address")
(defparameter *dec-cx-off* 0 "DEC-CX-BASE's second answer")
;; the object model, as NAME-CLASSES sets it
(defparameter *dec-cx-word* 0 "a pointer's bytes, 0: no model yet")
(defparameter *dec-cx-vptr* 0)
(defparameter *dec-cx-slot0* 0)
(defparameter *dec-cx-stride* 4)
(defparameter *dec-cx-relative* 0 "1: a slot is a signed 32-bit offset from the address point")
(defparameter *dec-cx-desc* 0 "the bytes of a function descriptor's word, 0: a slot is code's address")
(defparameter *dec-cx-entry* 0 "where a descriptor has the code")
(defparameter *dec-cx-mask* #xFFFFFFFFFFFFFFFF "the bits of a function pointer that are its address")
(defparameter *dec-cx-top* 0 "where a vtable has its offset to top, from the address point")
(defparameter *dec-cx-has-top* 0)

(defmacro define-dec-cx-indexes ()
  "the lookups by address: RTTI.LISP's open addressing over the tables' key columns"
  `(progn
     ,@(core::rtti-index-forms '*dec-cx-func-index* 'dec-cx-func-find 'dec-cx-func-put 'dec-cx-func-clear
                               '*df-addr* 65536)
     ,@(core::rtti-index-forms '*dec-cx-vt-index* 'dec-cx-vt-find 'dec-cx-vt-put 'dec-cx-vt-clear '*cxv-ap* 16384)
     ,@(core::rtti-index-forms '*dec-cx-pad-index* 'dec-cx-pad-find 'dec-cx-pad-put 'dec-cx-pad-clear
                               '*cxp-addr* 65536)))
(define-dec-cx-indexes)

(defun dec-cxx-begin ()
  "no classes, no facts"
  (cxk-reset) (cxb-reset) (cxv-reset) (cxs-reset) (cxa-reset) (cxp-reset) (cxc-reset) (cxz-reset)
  (dec-cx-func-clear) (dec-cx-vt-clear) (dec-cx-pad-clear)
  (dotimes (i 65536)
    (setf (cxf-flags i) 0 (cxf-kind i) 0 (cxf-class i) 0 (cxf-score i) 0 (cxf-first i) 0 (cxf-nfacts i) 0
          (cxf-target i) 0 (cxf-delta i) 0 (cxf-indirect i) 0 (cxf-matched i) 0 (cxf-cand i) 0 (cxf-votes i) 0
          (aref *dec-cx-class-of* i) 0))
  (dotimes (i 256) (setf (aref *dec-cx-prims* i) 0))
  (setq *dec-cx-solved* 0 *dec-cx-indexed* 0 *dec-cx-word* 0)
  nil)

(defun dec-cxx-full-p ()
  "did a table here run out? Then classes, members or calls may be missing; none is wrong for it"
  (or (cxk-overflow-p) (cxb-overflow-p) (cxv-overflow-p) (cxs-overflow-p) (cxa-overflow-p) (cxp-overflow-p)
      (cxc-overflow-p) (cxz-overflow-p)))

(defun dec-cx-func-at (addr)
  "the function that begins at ADDR, 0: none"
  (declare (type (unsigned-byte 64) addr))
  (loop while (< *dec-cx-indexed* (df-count))
        do (setq *dec-cx-indexed* (1+ *dec-cx-indexed*))
           (dec-cx-func-put (df-addr *dec-cx-indexed*) *dec-cx-indexed*))
  (let ((i (dec-cx-func-find addr)))
    (declare (type (unsigned-byte 32) i))
    (if (= i +dec-cx-none+) 0 i)))

(defun dec-cxx-pad (addr)
  "the unwind tables name the landing pad ADDR"
  (declare (type (unsigned-byte 64) addr))
  (let ((p (cxp-alloc)))
    (declare (type (unsigned-byte 32) p))
    (when (/= p 0) (setf (cxp-addr p) addr) (dec-cx-pad-put addr p))
    p))

;;; ---- types and members -----------------------------------------------------------------------------------------

(defmacro dec-cx-s32 (x) "a signed offset kept in 32 bits" `(sext 32 ,x))

(defun dec-cx-prim (kind size)
  "the type KIND of SIZE bytes (at most 15); a pointer's element is void"
  (declare (type (unsigned-byte 8) kind size))
  (let* ((k (+ (* 16 kind) size)) (ty (aref *dec-cx-prims* k)))
    (declare (type (unsigned-byte 32) k ty))
    (when (= ty 0)
      (setq ty (dt-alloc))
      (when (/= ty 0)
        (setf (dt-kind ty) kind (dt-size ty) size (dt-elem ty) 0 (dt-len ty) 0 (dt-fields ty) 0 (dt-base ty) 0
              (dt-name ty) 0 (dt-flags ty) 0 (aref *dec-cx-prims* k) ty)
        (when (and (= kind +dec-ty-ptr+) (= (aref *dec-cx-prims* (* 16 +dec-ty-void+)) 0))
          (let ((v (dt-alloc)))
            (declare (type (unsigned-byte 32) v))
            (setf (dt-kind v) +dec-ty-void+ (dt-size v) 0 (dt-elem v) 0 (dt-len v) 0 (dt-fields v) 0 (dt-base v) 0
                  (dt-name v) 0 (dt-flags v) 0 (aref *dec-cx-prims* (* 16 +dec-ty-void+)) v)))
        (when (= kind +dec-ty-ptr+) (setf (dt-elem ty) (aref *dec-cx-prims* (* 16 +dec-ty-void+))))))
    ty))

(defun dec-cxx-member-add (type off mtype score)
  "a member of type MTYPE at OFF of the struct or class TYPE, seen with SCORE -> its DM-, 0: none.
   The members stay in order and apart: of two that overlap the one with the higher score stays, the older at the same"
  (declare (type (unsigned-byte 32) type off mtype) (type (unsigned-byte 16) score))
  (let ((prev 0) (m (dt-fields type)) (end (+ off (dt-size mtype))) (won 1) (same 0))
    (declare (type (unsigned-byte 32) prev m same) (type (unsigned-byte 64) end) (type (unsigned-byte 8) won))
    ;; PREV: the last member that ends at or before OFF
    (loop (when (or (= m 0) (> (+ (dm-offset m) (dt-size (dm-type m))) off)) (return))
          (setq prev m m (dm-next m)))
    ;; what it meets: each must lose
    (let ((x m))
      (declare (type (unsigned-byte 32) x))
      (loop (when (or (= x 0) (>= (dm-offset x) end)) (return))
            (when (and (= (dm-offset x) off) (= (dm-type x) mtype)) (setq same x))
            (when (>= (dm-score x) score) (setq won 0))
            (setq x (dm-next x)))
      (cond ((/= same 0) (setf (dm-score same) (max score (dm-score same))) same)
            ((or (= won 0) (= (dt-size mtype) 0)) 0)
            (t (let ((n (dm-alloc)))
                 (declare (type (unsigned-byte 32) n))
                 (when (/= n 0)
                   (setf (dm-offset n) off (dm-type n) mtype (dm-name n) 0 (dm-score n) score (dm-next n) x)
                   (if (= prev 0) (setf (dt-fields type) n) (setf (dm-next prev) n)))
                 n))))))

;;; ---- names out of the type information ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; [ITANIUMCXX] 5.1.5.2, builtin types; 5.1.10, the abbreviations of std
  (defparameter *dec-cx-builtins*
    '((#\v "void") (#\w "wchar_t") (#\b "bool") (#\c "char") (#\a "signed char") (#\h "unsigned char") (#\s "short")
      (#\t "unsigned short") (#\i "int") (#\j "unsigned int") (#\l "long") (#\m "unsigned long") (#\x "long long")
      (#\y "unsigned long long") (#\n "__int128") (#\o "unsigned __int128") (#\f "float") (#\d "double")
      (#\e "long double") (#\z "...")))
  (defparameter *dec-cx-std*
    '((#\a "std::allocator" "allocator") (#\b "std::basic_string" "basic_string") (#\s "std::string" "basic_string")
      (#\i "std::istream" "basic_istream") (#\o "std::ostream" "basic_ostream")
      (#\d "std::iostream" "basic_iostream"))))

(defmacro dec-cx-puts (string)
  "STRING's bytes more, a literal"
  `(progn ,@(loop for c across string collect `(dec-text-put ,(char-code c))) nil))

(defmacro dec-cx-char-case (byte rows column)
  "the text in COLUMN of the row of ROWS whose character is BYTE, 0: none"
  `(case ,byte
     ,@(mapcar (lambda (r) `(,(char-code (first r)) (dec-text ,(nth column r)))) (symbol-value rows))
     (otherwise 0)))

(declaim (type (unsigned-byte 64) *dec-cx-pos*) (type (unsigned-byte 32) *dec-cx-short* *dec-cx-nsub*)
         (type (simple-array (unsigned-byte 32) (64)) *dec-cx-fr-text* *dec-cx-fr-short* *dec-cx-sub*
                                                        *dec-cx-sub-short*)
         (type (simple-array (unsigned-byte 8) (64)) *dec-cx-fr-kind* *dec-cx-fr-op*))
(defparameter *dec-cx-pos* 0)
(defparameter *dec-cx-short* 0 "the last part of the name read")
(defparameter *dec-cx-nsub* 0)
(defparameter *dec-cx-fr-text* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-cx-fr-short* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-cx-fr-kind* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *dec-cx-fr-op* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *dec-cx-sub* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0) "the substitutions")
(defparameter *dec-cx-sub-short* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defun dec-cx-peek () (dec-image-byte *dec-cx-pos*))
(defun dec-cx-step () (setq *dec-cx-pos* (wrap 64 (1+ *dec-cx-pos*))) nil)

(defun dec-cx-number ()
  "the decimal number here"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop (let ((c (dec-cx-peek)))
            (declare (type (unsigned-byte 8) c))
            (when (or (< c 48) (> c 57) (> n 100000)) (return))
            (setq n (+ (* 10 n) (- c 48)))
            (dec-cx-step)))
    n))

(defun dec-cx-sub-add (x short)
  (declare (type (unsigned-byte 32) x short))
  (when (< *dec-cx-nsub* 64)
    (setf (aref *dec-cx-sub* *dec-cx-nsub*) x (aref *dec-cx-sub-short* *dec-cx-nsub*) short)
    (setq *dec-cx-nsub* (1+ *dec-cx-nsub*)))
  nil)

(defun dec-cx-sub-read ()
  "the substitution after its S -> its text (its last part in *DEC-CX-SHORT*), 0: none"
  (let* ((c (dec-cx-peek)) (std (dec-cx-char-case c *dec-cx-std* 1)) (i 0) (any 0))
    (declare (type (unsigned-byte 8) c any) (type (unsigned-byte 32) std i))
    (if (/= std 0)
        (progn (dec-cx-step) (setq *dec-cx-short* (dec-cx-char-case c *dec-cx-std* 2)) std)
        (progn
          ;; S_ is the first, S0_ the second, in base 36
          (loop (setq c (dec-cx-peek))
                (cond ((and (>= c 48) (<= c 57) (< i 1000)) (setq i (+ (* 36 i) (- c 48)) any 1))
                      ((and (>= c 65) (<= c 90) (< i 1000)) (setq i (+ (* 36 i) (- c 55)) any 1))
                      (t (return)))
                (dec-cx-step))
          (when (= any 1) (setq i (1+ i)))
          (if (and (= c 95) (< i *dec-cx-nsub*))
              (progn (dec-cx-step) (setq *dec-cx-short* (aref *dec-cx-sub-short* i)) (aref *dec-cx-sub* i))
              0)))))

(defun dec-cx-component (scope)
  "the <source-name> here within the text SCOPE -> the longer name, 0: none; its own text in *DEC-CX-SHORT*"
  (declare (type (unsigned-byte 32) scope))
  (let* ((n (dec-cx-number)) (at *dec-cx-pos*))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) at))
    (if (or (= n 0) (> n 1024))
        0
        (progn
          ;; _GLOBAL__N: how compilers spell the namespace with no name
          (if (and (>= n 10) (= (dec-image-byte at) 95) (= (dec-image-byte (wrap 64 (+ at 1))) 71)
                   (= (dec-image-byte (wrap 64 (+ at 7))) 95) (= (dec-image-byte (wrap 64 (+ at 8))) 95)
                   (= (dec-image-byte (wrap 64 (+ at 9))) 78))
              (dec-cx-puts "(anonymous namespace)")
              (dotimes (k n) (dec-text-put (dec-image-byte (wrap 64 (+ at k))))))
          (setq *dec-cx-short* (dec-text-done) *dec-cx-pos* (wrap 64 (+ at n)))
          (if (= scope 0)
              *dec-cx-short*
              (progn (dec-text-put-text scope) (dec-cx-puts "::")
                     (dec-text-put-text *dec-cx-short*) (dec-text-done)))))))

(defun dec-cx-itanium-name (addr)
  "the type whose mangled name is at ADDR, as C++ writes it -> text, 0: not read (a local name, a function type, an
   expression). [ITANIUMCXX] 5.1; types, names, template arguments and substitutions, with a stack of 64"
  (declare (type (unsigned-byte 64) addr))
  (let ((sp 0) (mode 0) (got 0) (gshort 0) (steps 0))
    (declare (type (unsigned-byte 32) sp got gshort steps) (type (unsigned-byte 8) mode))
    (setq *dec-cx-pos* addr *dec-cx-nsub* 0)
    ;; MODE 0 a type is next, 1 GOT is read and goes to the frame on top, 2 the name on top goes on, 3 the template
    ;; arguments on top go on, 4 done, 5 not read. A frame: 1 OP before a type, 2 N..E, 3 a name outside one (OP 1:
    ;; whole),
    ;; 4 I..E over its name (OP: packs open)
    (macrolet ((push-frame (kind op text short)
                 `(if (>= sp 60)
                      (setq mode 5)
                      (setf (aref *dec-cx-fr-kind* sp) ,kind (aref *dec-cx-fr-op* sp) ,op
                            (aref *dec-cx-fr-text* sp) ,text (aref *dec-cx-fr-short* sp) ,short
                            sp (1+ sp)))))
      (loop
        (setq steps (1+ steps))
        (when (or (>= mode 4) (> steps 4096)) (return))
        (let ((c (dec-cx-peek)) (top (if (= sp 0) 0 (1- sp))))
          (declare (type (unsigned-byte 8) c) (type (unsigned-byte 32) top))
          (case mode
            (0 (cond ((or (= c 80) (= c 82) (= c 79) (= c 75) (= c 86)) ; P R O K V
                      (dec-cx-step) (push-frame 1 c 0 0))
                     ((= c 78)            ; N, then the qualifiers of a member function
                      (dec-cx-step)
                      (loop (let ((q (dec-cx-peek)))
                              (declare (type (unsigned-byte 8) q))
                              (unless (or (= q 75) (= q 86) (= q 114)) (return))
                              (dec-cx-step)))
                      (setq mode 2)
                      (push-frame 2 0 0 0))
                     ((= c 83)            ; S
                      (dec-cx-step)
                      (setq mode 2)
                      (if (= (dec-cx-peek) 116)
                          (progn (dec-cx-step) (push-frame 3 0 (dec-text "std") 0))
                          (let ((x (dec-cx-sub-read)))
                            (declare (type (unsigned-byte 32) x))
                            (if (= x 0) (setq mode 5) (push-frame 3 1 x *dec-cx-short*)))))
                     ((and (>= c 48) (<= c 57)) (setq mode 2) (push-frame 3 0 0 0))
                     ((= c 76)            ; L type number E
                      (dec-cx-step)
                      (let ((k (dec-cx-peek)))
                        (declare (type (unsigned-byte 8) k))
                        (dec-cx-step)
                        (if (= (dec-cx-char-case k *dec-cx-builtins* 1) 0)
                            (setq mode 5)
                            (progn
                              (when (= (dec-cx-peek) 110) (dec-text-put 45) (dec-cx-step))
                              (let ((d (dec-cx-peek)))
                                (declare (type (unsigned-byte 8) d))
                                (if (and (= k 98) (or (= d 48) (= d 49)))
                                    (progn (dec-cx-step)
                                           (if (= d 49) (dec-cx-puts "true") (dec-cx-puts "false")))
                                    (loop (let ((x (dec-cx-peek)))
                                            (declare (type (unsigned-byte 8) x))
                                            (when (or (< x 48) (> x 57)) (return))
                                            (dec-text-put x)
                                            (dec-cx-step)))))
                              (setq got (dec-text-done) gshort got mode (if (= (dec-cx-peek) 69) 1 5))
                              (dec-cx-step)))))
                     ((= c 68)            ; D
                      (dec-cx-step)
                      (setq got (case (dec-cx-peek) (110 (dec-text "std::nullptr_t")) (105 (dec-text "char32_t"))
                                  (115 (dec-text "char16_t")) (117 (dec-text "char8_t")) (otherwise 0))
                            gshort got mode (if (= got 0) 5 1))
                      (dec-cx-step))
                     (t (setq got (dec-cx-char-case c *dec-cx-builtins* 1) gshort got mode (if (= got 0) 5 1))
                        (dec-cx-step))))
            (1 (cond ((= sp 0) (setq mode (if (= c 0) 4 5)))
                     ((= (aref *dec-cx-fr-kind* top) 1)
                      (dec-text-put-text got)
                      (case (aref *dec-cx-fr-op* top)
                        (80 (dec-text-put 42)) (82 (dec-text-put 38)) (79 (dec-cx-puts "&&"))
                        (75 (dec-cx-puts " const")) (otherwise (dec-cx-puts " volatile")))
                      (setq got (dec-text-done) sp top)
                      (dec-cx-sub-add got gshort))
                     (t (when (/= (aref *dec-cx-fr-text* top) 0)
                          (dec-text-put-text (aref *dec-cx-fr-text* top)) (dec-cx-puts ", "))
                        (dec-text-put-text got)
                        (setf (aref *dec-cx-fr-text* top) (dec-text-done))
                        (setq mode 3))))
            (2 (let ((cur (aref *dec-cx-fr-text* top)) (nested (= (aref *dec-cx-fr-kind* top) 2))
                     (whole (= (aref *dec-cx-fr-op* top) 1)))
                 (declare (type (unsigned-byte 32) cur))
                 (cond ((and (= c 73) (/= cur 0) (or nested whole)) ; I
                        (dec-cx-step) (setq mode 3) (push-frame 4 0 0 0))
                       ((or (and nested (= c 69) (/= cur 0)) (and (not nested) whole))
                        (when nested (dec-cx-step))
                        (setq got cur gshort (aref *dec-cx-fr-short* top) sp top mode 1))
                       ((and (>= c 48) (<= c 57))
                        (let ((x (dec-cx-component cur)))
                          (declare (type (unsigned-byte 32) x))
                          (if (= x 0)
                              (setq mode 5)
                              (progn (setf (aref *dec-cx-fr-text* top) x (aref *dec-cx-fr-short* top) *dec-cx-short*)
                                     (unless nested (setf (aref *dec-cx-fr-op* top) 1))
                                     (dec-cx-sub-add x *dec-cx-short*)))))
                       ((and nested (= c 83) (= cur 0))
                        (dec-cx-step)
                        (let ((x 0))
                          (declare (type (unsigned-byte 32) x))
                          (if (= (dec-cx-peek) 116)
                              (progn (dec-cx-step) (setq x (dec-text "std") *dec-cx-short* x))
                              (setq x (dec-cx-sub-read)))
                          (if (= x 0)
                              (setq mode 5)
                              (setf (aref *dec-cx-fr-text* top) x (aref *dec-cx-fr-short* top) *dec-cx-short*))))
                       (t (setq mode 5)))))
            (otherwise
             (cond ((= c 74)              ; J..E, a pack
                    (dec-cx-step) (setf (aref *dec-cx-fr-op* top) (1+ (aref *dec-cx-fr-op* top))))
                   ((/= c 69) (setq mode 0))
                   ((/= (aref *dec-cx-fr-op* top) 0)
                    (dec-cx-step) (setf (aref *dec-cx-fr-op* top) (1- (aref *dec-cx-fr-op* top))))
                   (t (dec-cx-step)
                      (let ((name (1- top)))
                        (declare (type (unsigned-byte 32) name))
                        (dec-text-put-text (aref *dec-cx-fr-text* name))
                        (dec-text-put 60)
                        (dec-text-put-text (aref *dec-cx-fr-text* top))
                        (dec-text-put 62)
                        (setf (aref *dec-cx-fr-text* name) (dec-text-done))
                        (dec-cx-sub-add (aref *dec-cx-fr-text* name) (aref *dec-cx-fr-short* name))
                        (setq sp top mode 2)))))))))
    (setq *dec-cx-short* gshort)
    (if (= mode 4) got 0)))

(defun dec-cx-msvc-name (addr)
  "the class whose decorated name (.?AVname@scope@@) is at ADDR -> text, 0: not read (a template)"
  (declare (type (unsigned-byte 64) addr))
  (let ((at (wrap 64 (+ addr 4))) (n 0) (ok 1) (start 0) (x 0))
    (declare (type (unsigned-byte 64) at start) (type (unsigned-byte 32) n x) (type (unsigned-byte 8) ok))
    ;; the parts, the innermost first, each ended by @; an empty one ends the name
    (loop
      (setq start at)
      (when (= (dec-image-byte at) 64) (return))
      (when (or (>= n 32) (= (dec-image-byte at) 0)) (setq ok 0) (return))
      (if (= (dec-image-byte at) 63)
          (if (= (dec-image-byte (wrap 64 (1+ at))) 65) (dec-cx-puts "(anonymous namespace)") (setq ok 0))
          nil)
      (loop (let ((c (dec-image-byte at)))
              (declare (type (unsigned-byte 8) c))
              (when (or (= c 64) (= c 0) (> (- at start) 1024)) (return))
              (unless (= (dec-image-byte start) 63) (dec-text-put c))
              (setq at (wrap 64 (1+ at)))))
      (setf (aref *dec-cx-stack* n) (dec-text-done))
      (when (= ok 0) (return))
      (setq n (1+ n) at (wrap 64 (1+ at))))
    (if (or (= ok 0) (= n 0))
        0
        (progn
          (loop for k of-type (unsigned-byte 32) from 1 to n
                do (when (> k 1) (dec-cx-puts "::"))
                   (dec-text-put-text (aref *dec-cx-stack* (- n k))))
          (setq x (dec-text-done) *dec-cx-short* (aref *dec-cx-stack* 0))
          x))))

(defun dec-cx-raw-name (addr)
  "the bytes of the name at ADDR as they are"
  (declare (type (unsigned-byte 64) addr))
  (dotimes (k 1024)
    (let ((c (dec-image-byte (wrap 64 (+ addr k)))))
      (declare (type (unsigned-byte 8) c))
      (when (= c 0) (return))
      (dec-text-put c)))
  (setq *dec-cx-short* (dec-text-done))
  *dec-cx-short*)

;;; ---- classes and vtables ---------------------------------------------------------------------------------------

(defun dec-cx-class-new (name short score flags)
  "a class named NAME -> its CXK-, with a class type; 0: no room"
  (declare (type (unsigned-byte 32) name short) (type (unsigned-byte 16) score) (type (unsigned-byte 8) flags))
  (let ((c (cxk-alloc)) (ty 0))
    (declare (type (unsigned-byte 32) c ty))
    (when (/= c 0)
      (setq ty (dt-alloc))
      (setf (cxk-type c) ty (cxk-vt c) 0 (cxk-bases c) 0 (cxk-flags c) flags (cxk-short c) short (cxk-ext c) 0
            (cxk-size c) 0 (cxk-vptr c) 0 (cxk-depth c) 0 (cxk-derived c) 0 (cxk-score c) score)
      (when (/= ty 0)
        (setf (dt-kind ty) +dec-ty-class+ (dt-size ty) 0 (dt-elem ty) 0 (dt-len ty) 0 (dt-fields ty) 0 (dt-base ty) 0
              (dt-name ty) name (dt-flags ty) 0 (aref *dec-cx-class-of* ty) c)))
    c))

(defun dec-cxx-class-of-type (ty)
  "the class (CXK-) whose type is TY, or what TY points to; 0: none"
  (declare (type (unsigned-byte 32) ty))
  (if (= ty 0)
      0
      (aref *dec-cx-class-of* (if (= (dt-kind ty) +dec-ty-ptr+) (dt-elem ty) ty))))

(defun dec-cx-slot-code (ap i)
  "the code that slot I of the vtable at AP gives, by the object model"
  (declare (type (unsigned-byte 64) ap) (type (unsigned-byte 32) i))
  (let* ((w (* 8 *dec-cx-word*)) (at (wrap 64 (+ ap *dec-cx-slot0* (* i *dec-cx-stride*))))
         (p (if (= *dec-cx-relative* 1) (wrap 64 (+ ap (sext 32 (dec-image-read 32 at)))) (dec-image-read w at))))
    (declare (type (unsigned-byte 8) w) (type (unsigned-byte 64) at p))
    (if (/= *dec-cx-desc* 0)
        (dec-image-read (* 8 *dec-cx-desc*) (wrap 64 (+ p *dec-cx-entry*)))
        (logand p *dec-cx-mask*))))

(defun dec-cx-nslots (ap known)
  "how many slots from AP give code; KNOWN 1: the beginnings of known functions"
  (declare (type (unsigned-byte 64) ap) (type (unsigned-byte 8) known))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop
      (when (>= n 4096) (return n))
      (let ((f (dec-cx-slot-code ap n)))
        (declare (type (unsigned-byte 64) f))
        (unless (and (/= f 0) (if (= known 1) (/= (dec-cx-func-at f) 0) (dec-code-p f))) (return n)))
      (setq n (1+ n)))))

(defun dec-cx-vtable-at (ap)
  "the vtable whose address point is AP, 0: none"
  (declare (type (unsigned-byte 64) ap))
  (let ((v (dec-cx-vt-find ap))) (declare (type (unsigned-byte 32) v)) (if (= v +dec-cx-none+) 0 v)))

(defun dec-cx-vtable-new (ap off class known)
  "the vtable at AP, for the vptr at OFF of CLASS -> its CXV-"
  (declare (type (unsigned-byte 64) ap) (type (unsigned-byte 32) off class) (type (unsigned-byte 8) known))
  (let ((v (dec-cx-vtable-at ap)))
    (declare (type (unsigned-byte 32) v))
    (when (= v 0)
      (setq v (cxv-alloc))
      (when (/= v 0)
        (setf (cxv-ap v) ap (cxv-off v) off (cxv-class v) class (cxv-first v) 0 (cxv-nslots v) (dec-cx-nslots ap known))
        (dec-cx-vt-put ap v)
        (when (and (= off 0) (/= class 0) (= (cxk-vt class) 0)) (setf (cxk-vt class) v))))
    v))

(defun dec-cx-base-add (c b off virtual)
  "B is a base of C at OFF: the last of its bases"
  (declare (type (unsigned-byte 32) c b off) (type (unsigned-byte 8) virtual))
  (let ((r (cxb-alloc)) (x (cxk-bases c)))
    (declare (type (unsigned-byte 32) r x))
    (when (/= r 0)
      (setf (cxb-base r) b (cxb-off r) off (cxb-virtual r) virtual (cxb-next r) 0 (cxk-derived b) (1+ (cxk-derived b)))
      (if (= x 0)
          (setf (cxk-bases c) r)
          (progn (loop (when (= (cxb-next x) 0) (return)) (setq x (cxb-next x))) (setf (cxb-next x) r))))
    nil))

(defun dec-cx-base-at (c off)
  "the base of C at OFF, 0: none"
  (declare (type (unsigned-byte 32) c off))
  (let ((r (cxk-bases c)))
    (declare (type (unsigned-byte 32) r))
    (loop (when (= r 0) (return 0))
          (when (and (= (cxb-off r) off) (= (cxb-virtual r) 0)) (return (cxb-base r)))
          (setq r (cxb-next r)))))

(defun dec-cxx-derives-p (d c)
  "is the class D C, or derived from it?"
  (declare (type (unsigned-byte 32) d c))
  (let ((sp 1) (steps 0) (hit nil))
    (declare (type (unsigned-byte 32) sp steps))
    (setf (aref *dec-cx-stack* 0) d)
    (loop
      (when (or hit (= sp 0) (> steps 4096)) (return hit))
      (setq sp (1- sp) steps (1+ steps))
      (let ((x (aref *dec-cx-stack* sp)))
        (declare (type (unsigned-byte 32) x))
        (if (= x c)
            (setq hit t)
            (let ((r (cxk-bases x)))
              (declare (type (unsigned-byte 32) r))
              (loop (when (or (= r 0) (>= sp 64)) (return))
                    (setf (aref *dec-cx-stack* sp) (cxb-base r))
                    (setq sp (1+ sp) r (cxb-next r)))))))))

(defun dec-cx-link (d b)
  "a constructor or destructor says that B is the first base of D"
  (declare (type (unsigned-byte 32) d b))
  (unless (or (= d 0) (= b 0) (= d b) (logtest (cxk-flags d) +dec-cx-rtti+) (dec-cxx-derives-p b d))
    (let ((x (dec-cx-base-at d 0)))
      (declare (type (unsigned-byte 32) x))
      (cond ((= x 0) (dec-cx-base-add d b 0 0))
            ;; B between D and what was taken for its base
            ((and (/= x b) (dec-cxx-derives-p b x))
             (decf (cxk-derived x)) (incf (cxk-derived b))
             (let ((r (cxk-bases d)))
               (declare (type (unsigned-byte 32) r))
               (loop (when (= r 0) (return))
                     (when (= (cxb-off r) 0) (setf (cxb-base r) b) (return))
                     (setq r (cxb-next r))))))))
  nil)

(defun dec-cx-model-set (word vptr slot0 stride relative desc entry mask top has-top)
  (declare (type (unsigned-byte 8) word relative desc has-top) (type (signed-byte 64) vptr slot0 stride top)
           (type (unsigned-byte 64) entry mask))
  (setq *dec-cx-word* word *dec-cx-vptr* vptr *dec-cx-slot0* slot0 *dec-cx-stride* stride *dec-cx-relative* relative
        *dec-cx-desc* desc *dec-cx-entry* entry *dec-cx-mask* mask *dec-cx-top* top *dec-cx-has-top* has-top)
  nil)

(defmacro dec-cx-rd (bytes addr) "DEFINE-RTTI's reader: the image" `(dec-image-read (* 8 ,bytes) ,addr))

(defmacro define-dec-object-model (name &key abi variant layout (classes 8191) (vtables 16383) (bases 16383))
  "(NAME-CLASSES) -> the classes known: the object model of ABI (its VARIANT's) is the program's, and the classes that
   its type information names are read, by DEFINE-RTTI. LAYOUT instead of ABI, for a compiler whose programs have no
   type information: a plist of an :OBJECT-MODEL's :pointer-bytes, :vptr, :vtable, :entries and :function-pointer. An
   image of MSVC's needs its headers as a segment: references are from the lowest address"
  (let* ((om (cond (layout layout)
                   ((abi-object-model abi variant))
                   (t (error "define-dec-object-model ~A: the ABI ~(~A~) has no object model; give a :layout"
                             name abi))))
         (sym (lambda (s) (intern (format nil "~A-~A" name s) (symbol-package name))))
         (rt (funcall sym "RT")) (fn (funcall sym "CLASSES"))
         (g (lambda (s) (intern (format nil "~A-~A" rt s) (symbol-package name))))
         (vt (getf om :vtable)) (fp (getf om :function-pointer)) (w (getf om :pointer-bytes))
         (ti (getf om :typeinfo)) (itanium (eq (getf om :kind) :itanium)) (bd (getf om :base-descriptor))
         (hd (getf om :hierarchy)) (top (getf vt :offset-to-top)))
    `(progn
       ,@(unless layout
           `((define-rtti ,rt :abi ,abi ,@(when variant `(:variant ,variant)) :read dec-cx-rd
               :classes ,classes :vtables ,vtables :bases ,bases :sites 1)))
       (defun ,fn ()
         "the object model set, its type information read -> the classes"
         (dec-cx-model-set ,w ,(or (getf om :vptr) 0) ,(getf vt :slot0) ,(getf vt :slot-bytes)
                           ,(if (consp (getf om :entries)) 1 0)
                           ,(if (eq (getf fp :kind) :descriptor) (getf fp :word-bytes) 0)
                           ,(if (eq (getf fp :kind) :descriptor) (getf fp :entry) 0)
                           ,(ldb (byte 64 0) (if (getf fp :mode-bit) (lognot (ash 1 (getf fp :mode-bit))) -1))
                           ,(or top 0) ,(if top 1 0))
         ,@(unless layout
             `((let ((lo #xFFFFFFFFFFFFFFFF) (hi 0) (clo #xFFFFFFFFFFFFFFFF) (chi 0))
                 (declare (type (unsigned-byte 64) lo hi clo chi))
                 (loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
                       do (let ((a (dg-addr g)) (e (wrap 64 (+ (dg-addr g) (dg-size g)))))
                            (declare (type (unsigned-byte 64) a e))
                            (setq lo (min lo a) hi (max hi e))
                            (when (logtest (dg-flags g) +dec-seg-exec+) (setq clo (min clo a) chi (max chi e)))))
                 (,(funcall g "RESET"))
                 ;; the data; where that has no vtable, the code's segments too, in which some linkers put it
                 (dotimes (round 2)
                   (when (= ,(funcall g "NVT") 0)
                     (dotimes (walk 2) ; all learnt before any is looked for
                       (loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
                             do (when (and (not (logtest (dg-flags g) +dec-seg-zero+))
                                           (or (= round 1) (not (logtest (dg-flags g) +dec-seg-exec+))))
                                  (,(funcall g "RANGES") lo hi (dg-addr g) (wrap 64 (+ (dg-addr g) (dg-size g)))
                                         clo chi)
                                  (if (= walk 0) (,(funcall g "LEARN")) (,(funcall g "SCAN"))))))))
                 (,(funcall g "RANGES") lo hi lo hi clo chi)
                 (,(funcall g "FINISH"))
                 ;; the reader's class C is class C + 1 here
                 (dotimes (c ,(funcall g "NCLS"))
                   (let* ((a ,(if itanium
                                  `(dec-cx-rd ,w (wrap 64 (+ (aref ,(funcall g "CLS-TI") c) ,(getf ti :name))))
                                  `(wrap 64 (+ (aref ,(funcall g "CLS-TI") c)
                                               ,(getf (getf om :type-descriptor) :name)))))
                          (x (,(if itanium 'dec-cx-itanium-name 'dec-cx-msvc-name) a)))
                     (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) x))
                     (when (= x 0) (setq x (dec-cx-raw-name a)))
                     (dec-cx-class-new x *dec-cx-short* 1000 +dec-cx-rtti+)))
                 (dotimes (v ,(funcall g "NVT"))
                   (let ((c (aref ,(funcall g "VT-CLASS") v)) (top (aref ,(funcall g "VT-TOP") v)))
                     (declare (type (unsigned-byte 32) c) (type (unsigned-byte 64) top))
                     ;; one of no class is taken only where a function stores it (DEC-CX-STORED-VTABLES)
                     (when (/= c #xFFFFFFFF)
                       (dec-cx-vtable-new (aref ,(funcall g "VT-AP") v)
                                          (wrap 32 ,(if itanium '(- (sext 64 top)) 'top)) (1+ c) 0))))
                 (dotimes (c ,(funcall g "NCLS"))
                   ,(if itanium
                        `(let ((a (aref ,(funcall g "CLS-TI") c)))
                           (declare (type (unsigned-byte 64) a))
                           (dotimes (j (aref ,(funcall g "CLS-NBASE") c))
                             (let ((b (aref ,(funcall g "BASE-CLS") (+ (aref ,(funcall g "CLS-BASE0") c) j))) (f 0))
                               (declare (type (unsigned-byte 32) b) (type (unsigned-byte 64) f))
                               (when (= (aref ,(funcall g "CLS-KIND") c) 3)
                                 (setq f (dec-cx-rd ,w (wrap 64 (+ a ,(+ (getf ti :vmi-bases) w)
                                                                   (* j ,(getf ti :base-bytes)))))))
                               (when (/= b #xFFFFFFFF)
                                 (dec-cx-base-add (1+ c) (1+ b) (wrap 32 (ash f ,(- (getf ti :offset-shift))))
                                                  (if (logtest f ,(getf ti :virtual-mask)) 1 0))))))
                        ;; the array has every base, each followed by its own, :contained of them
                        `(let ((h (aref ,(funcall g "CLS-AUX") c)))
                           (declare (type (unsigned-byte 64) h))
                           (when (and (/= h 0) (dec-image-has-p h ,(+ 4 (getf hd :array))))
                             (let ((n (min 64 (dec-cx-rd 4 (wrap 64 (+ h ,(getf hd :count)))))) (j 1)
                                   (arr (,(funcall g "RVA") (wrap 64 (+ h ,(getf hd :array))))))
                               (declare (type (unsigned-byte 64) n j arr))
                               (loop
                                 (when (>= j n) (return))
                                 (let* ((d (,(funcall g "RVA") (wrap 64 (+ arr (* 4 j)))))
                                        (b (,(funcall g "CLASS")
                                            (,(funcall g "RVA") (wrap 64 (+ d ,(getf bd :type)))) 4)))
                                   (declare (type (unsigned-byte 64) d) (type (unsigned-byte 32) b))
                                   (when (< b (cxk-count))
                                     (dec-cx-base-add (1+ c) (1+ b) (dec-cx-rd 4 (wrap 64 (+ d ,(getf bd :mdisp))))
                                                      (if (= (dec-cx-rd 4 (wrap 64 (+ d ,(getf bd :pdisp)))) #xFFFFFFFF)
                                                          0 1)))
                                   (setq j (+ j 1 (dec-cx-rd 4 (wrap 64 (+ d ,(getf bd :contained))))))))))))))))
         (cxk-count)))))

;;; ---- a function's values: bases, objects ------------------------------------------------------------------------

(defun dec-cx-strip (v)
  "V behind its copies"
  (declare (type (unsigned-byte 32) v))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (loop (when (/= (dv-op x) (dop copy)) (return x)) (setq x (dv-a x)))))

(defun dec-cx-base (v)
  "the value that V is at a constant distance from; the distance in *DEC-CX-OFF*"
  (declare (type (unsigned-byte 32) v))
  (let ((x v) (off 0) (steps 0))
    (declare (type (unsigned-byte 32) x steps) (type (signed-byte 64) off))
    (loop
      (setq steps (1+ steps))
      (let ((op (dv-op x)))
        (declare (type (unsigned-byte 8) op))
        (cond ((> steps 64) (return))
              ((= op (dop copy)) (setq x (dv-a x)))
              ((and (= op (dop add)) (dec-const-p (dv-b x)))
               (setq off (sext 64 (wrap 64 (+ off (dec-signed (dv-b x))))) x (dv-a x)))
              ((and (= op (dop add)) (dec-const-p (dv-a x)))
               (setq off (sext 64 (wrap 64 (+ off (dec-signed (dv-a x))))) x (dv-b x)))
              ((and (= op (dop sub)) (dec-const-p (dv-b x)))
               (setq off (sext 64 (wrap 64 (- off (dec-signed (dv-b x))))) x (dv-a x)))
              (t (return)))))
    (setq *dec-cx-off* off)
    x))

(defun dec-cx-address (v)
  "the address that V is when it is a constant, 0: it is none"
  (declare (type (unsigned-byte 32) v))
  (let ((r (dec-cx-base v)))
    (declare (type (unsigned-byte 32) r))
    (if (or (= (dv-op r) (dop addr)) (= (dv-op r) (dop const)))
        (let ((a (wrap 64 (+ (dv-imm r) *dec-cx-off*))))
          (declare (type (unsigned-byte 64) a))
          (if (<= (dv-width v) 32) (logand a #xFFFFFFFF) a))
        0)))

(defmacro dec-cx-this-p (r) "is R the function's first argument?" `(and (= (dv-op ,r) (dop arg)) (= (dv-imm ,r) 0)))

(defun dec-cx-same-p (x y)
  "are X and Y one value: the same, the same argument, or loads of one width from one place? A store between two loads
   is not looked for: what this tells is a name, never the order of effects"
  (declare (type (unsigned-byte 32) x y))
  (cond ((= x y) t)
        ((/= (dv-op x) (dv-op y)) nil)
        ((or (= (dv-op x) (dop arg)) (= (dv-op x) (dop entry)) (= (dv-op x) (dop addr)) (= (dv-op x) (dop stack)))
         (= (dv-imm x) (dv-imm y)))
        ((and (= (dv-op x) (dop load)) (= (dv-width x) (dv-width y)))
         (let* ((a (dec-cx-base (dv-a x))) (o *dec-cx-off*) (b (dec-cx-base (dv-a y))))
           (declare (type (unsigned-byte 32) a b) (type (signed-byte 64) o))
           (and (= o *dec-cx-off*)
                (or (= a b) (and (= (dv-op a) (dv-op b)) (= (dv-imm a) (dv-imm b))
                                 (or (= (dv-op a) (dop arg)) (= (dv-op a) (dop addr)) (= (dv-op a) (dop stack))))))))
        (t nil)))

;;; ---- a function's facts -----------------------------------------------------------------------------------------

(defun dec-cx-tell (kind off val aux)
  "a fact of the current function -> its CXA-"
  (declare (type (unsigned-byte 8) kind) (type (signed-byte 64) off) (type (unsigned-byte 64) val)
           (type (unsigned-byte 32) aux))
  (let ((x (cxa-alloc)))
    (declare (type (unsigned-byte 32) x))
    (when (/= x 0)
      (setf (cxa-kind x) kind (cxa-off x) (wrap 32 off) (cxa-val x) val (cxa-aux x) aux (cxa-size x) 0 (cxa-ty x) 0
            (cxa-score x) 0))
    x))

(defun dec-cx-marks ()
  "how each value is read (*DEC-CX-MARK*)"
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count) do (setf (aref *dec-cx-mark* v) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (let ((v (db-first b)))
             (declare (type (unsigned-byte 32) v))
             (loop
               (when (= v 0) (return))
               (let* ((op (dv-op v))
                      (m (cond ((dec-op-float-p op) 1)
                               ((= op (dop ftof)) 1) ((= op (dop ftoi)) 1) ((= op (dop ftou)) 1)
                               ((or (= op (dop sext)) (= op (dop sar)) (= op (dop slt)) (= op (dop sle))
                                    (= op (dop sdiv))
                                    (= op (dop srem)) (= op (dop itof)))
                                4)
                               ((or (= op (dop zext)) (= op (dop shr)) (= op (dop ult)) (= op (dop ule))
                                    (= op (dop udiv))
                                    (= op (dop urem)) (= op (dop utof)))
                                8)
                               (t 0))))
                 (declare (type (unsigned-byte 8) op m))
                 (when (/= m 0)
                   (dotimes (k (dec-nargs v))
                     (let ((a (dec-arg v k)))
                       (declare (type (unsigned-byte 32) a))
                       (setf (aref *dec-cx-mark* a) (logior m (aref *dec-cx-mark* a))))))
                 (when (or (= op (dop load)) (= op (dop store)))
                   (let ((a (dec-cx-base (dv-a v))))
                     (declare (type (unsigned-byte 32) a))
                     (setf (aref *dec-cx-mark* a) (logior 2 (aref *dec-cx-mark* a))))))
               (setq v (dv-next v)))))
  nil)

(defun dec-cx-float-made-p (v)
  "does V's operation give a float?"
  (declare (type (unsigned-byte 32) v))
  (let ((op (dv-op v)))
    (declare (type (unsigned-byte 8) op))
    (or (and (dec-op-float-p op) (not (dec-op-bool-p op)))
        (= op (dop itof)) (= op (dop utof)) (= op (dop ftof)) (logtest (aref *dec-cx-mark* v) 1))))

(defun dec-cx-access (off v first)
  "the current function reads the load V, or writes the value V, at OFF of its first argument"
  (declare (type (signed-byte 64) off) (type (unsigned-byte 32) v first))
  (let* ((size (ash (dv-width v) -3)) (m (aref *dec-cx-mark* v)) (word (= size *dec-cx-word*))
         (ty (cond ((dec-cx-float-made-p v) +dec-ty-float+)
                   ((and word (or (logtest m 2) (= (dv-op v) (dop addr)))) +dec-ty-ptr+)
                   ((= (logand m 12) 4) +dec-ty-int+)
                   ((= (logand m 12) 8) +dec-ty-uint+)
                   (t +dec-ty-word+)))
         (score (cond ((= ty +dec-ty-word+) 500) ((= (dv-op v) (dop load)) 700) (t 650))) (old 0))
    (declare (type (unsigned-byte 32) size old) (type (unsigned-byte 8) m ty) (type (unsigned-byte 16) score))
    (when (and (> size 0) (<= size 8) (>= off 0) (< off 1048576))
      ;; told already? only the nearest are looked at: a repeat is no error
      (let ((x (cxa-count)))
        (declare (type (unsigned-byte 32) x))
        (dotimes (k 64)
          (when (< x first) (return))
          (when (and (= (cxa-kind x) +dec-cx-access+) (= (cxa-off x) off) (= (cxa-size x) size) (= (cxa-ty x) ty))
            (setq old x) (return))
          (setq x (1- x))))
      (if (/= old 0)
          (setf (cxa-score old) (max score (cxa-score old)))
          (let ((x (dec-cx-tell +dec-cx-access+ off 0 0)))
            (declare (type (unsigned-byte 32) x))
            (when (/= x 0) (setf (cxa-size x) size (cxa-ty x) ty (cxa-score x) score))))))
  nil)

(defun dec-cx-new-size (r)
  "the bytes that the call R was asked for, were it an allocation: its first argument, 0: no constant"
  (declare (type (unsigned-byte 32) r))
  (if (and (= (dv-op r) (dop call)) (> (dec-nargs r) 0))
      (let ((n (dec-cx-strip (dec-arg r 0))))
        (declare (type (unsigned-byte 32) n))
        (if (and (dec-const-p n) (>= (dv-imm n) 1) (< (dv-imm n) 16777216)) (wrap 32 (dv-imm n)) 0))
      0))

(defun dec-cx-told-new (r val kind size first)
  "the object that the call R gave becomes one of VAL. What was told of R before is a base's part of it"
  (declare (type (unsigned-byte 32) r size first) (type (unsigned-byte 64) val) (type (unsigned-byte 8) kind))
  (loop for x of-type (unsigned-byte 32) from first to (cxa-count)
        do (when (and (>= (cxa-kind x) +dec-cx-newv+) (= (cxa-off x) r)) (setf (cxa-aux x) 0)))
  (dec-cx-tell kind r val size)
  nil)

(defun dec-cx-walk-order ()
  "the blocks in *DEC-CX-ORDER*, from 0: in reverse postorder when flow.lisp has run, else as they were made -> how
   many"
  (let ((n 0) (ordered nil))
    (declare (type (unsigned-byte 32) n))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count) do (when (/= (db-order b) 0) (setq ordered t)))
    (if ordered
        (progn
          (dotimes (i (db-count)) (setf (aref *dec-cx-order* i) 0))
          (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
                do (when (and (/= (db-order b) 0) (<= (db-order b) (db-count)))
                     (setf (aref *dec-cx-order* (1- (db-order b))) b)
                     (setq n (max n (db-order b))))))
        (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
              do (setf (aref *dec-cx-order* n) b) (setq n (1+ n))))
    n))

(defun dec-cx-thunk (f)
  "is the function F one call with its own arguments passed on, but the first adjusted? Then its target is known"
  (declare (type (unsigned-byte 32) f))
  (let ((call 0) (ok (= (db-count) 1)) (v (if (= (db-count) 1) (db-first 1) 0)))
    (declare (type (unsigned-byte 32) call v))
    (loop
      (when (or (= v 0) (not ok)) (return))
      (when (dec-op-effect-p (dv-op v))
        (cond ((and (= (dv-op v) (dop call)) (= call 0)) (setq call v))
              ;; the load of a cell of data that holds the target
              ((and (= (dv-op v) (dop load)) (/= (dec-cx-address (dv-a v)) 0)))
              (t (setq ok nil))))
      (setq v (dv-next v)))
    (when (and ok (/= call 0) (= (db-end 1) +dec-end-return+)
               (or (= (db-cond 1) 0) (= (dec-cx-strip (db-cond 1)) call)))
      (let ((delta 0) (to (if (= (dv-a call) 0) call (dec-cx-strip (dv-a call)))) (target 0) (indirect 0))
        (declare (type (signed-byte 64) delta) (type (unsigned-byte 32) to) (type (unsigned-byte 64) target)
                 (type (unsigned-byte 8) indirect))
        (dotimes (k (dec-nargs call))
          (let ((r (dec-cx-base (dec-arg call k))))
            (declare (type (unsigned-byte 32) r))
            (cond ((or (/= (dv-op r) (dop arg)) (/= (dv-imm r) k)) (setq ok nil))
                  ((= k 0) (setq delta *dec-cx-off*))
                  ((/= *dec-cx-off* 0) (setq ok nil)))))
        (setq target (dec-cx-address to))
        (when (and (= target 0) (= (dv-op to) (dop load))) (setq target (dec-cx-address (dv-a to)) indirect 1))
        (when (and ok (/= target 0) (/= target (df-addr f)))
          (setf (cxf-target f) target (cxf-delta f) (wrap 32 delta) (cxf-indirect f) indirect
                (df-flags f) (logior (df-flags f) +dec-func-thunk+)))))
    nil))

(defun dec-cx-collect (f)
  "the facts of the function F, the current one"
  (declare (type (unsigned-byte 32) f))
  (let ((first (1+ (cxa-count))) (flags +dec-cx-walked+) (returns nil) (n (dec-cx-walk-order)))
    (declare (type (unsigned-byte 32) first n) (type (unsigned-byte 8) flags))
    (dec-cx-marks)
    (dotimes (i n)
      (let* ((b (aref *dec-cx-order* i)) (v (if (= b 0) 0 (db-first b))))
        (declare (type (unsigned-byte 32) b v))
        (when (and (/= b 0) (= (db-end b) +dec-end-return+)) (setq returns t))
        (loop
          (when (= v 0) (return))
          (let ((op (dv-op v)))
            (declare (type (unsigned-byte 8) op))
            (when (and (= op (dop arg)) (= (dv-imm v) 0) (> (dv-uses v) 0))
              (setq flags (logior flags +dec-cx-uses-this+)))
            (cond
              ((or (= op (dop store)) (= op (dop load)))
               (let* ((r (dec-cx-base (dv-a v))) (off *dec-cx-off*) (ap 0))
                 (declare (type (unsigned-byte 32) r) (type (signed-byte 64) off) (type (unsigned-byte 64) ap))
                 (when (and (= op (dop store)) (/= *dec-cx-word* 0) (= (dv-width (dv-b v)) (* 8 *dec-cx-word*)))
                   (setq ap (dec-cx-address (dv-b v)))
                   (when (and (/= ap 0) (= (dec-cx-vtable-at ap) 0) (= (dec-cx-nslots ap 1) 0)) (setq ap 0)))
                 (cond ((and (dec-cx-this-p r) (/= ap 0)) (dec-cx-tell +dec-cx-store+ off ap 0))
                       ((dec-cx-this-p r) (dec-cx-access off (if (= op (dop store)) (dv-b v) v) first))
                       ((and (/= ap 0) (= off *dec-cx-vptr*) (/= (dec-cx-new-size r) 0))
                        (dec-cx-told-new r ap +dec-cx-newv+ (dec-cx-new-size r) first)))))
              ((and (= op (dop call)) (/= (dv-a v) 0) (> (dec-nargs v) 0))
               (let ((g (dec-cx-func-at (dec-cx-address (dv-a v)))))
                 (declare (type (unsigned-byte 32) g))
                 (when (/= g 0)
                   (let* ((r (dec-cx-base (dec-arg v 0))) (off *dec-cx-off*))
                     (declare (type (unsigned-byte 32) r) (type (signed-byte 64) off))
                     (cond ((dec-cx-this-p r) (dec-cx-tell +dec-cx-pass+ off g 0))
                           ((and (= off 0) (/= (dec-cx-new-size r) 0))
                            (dec-cx-told-new r g +dec-cx-newg+ (dec-cx-new-size r) first)))))))))
          (setq v (dv-next v)))))
    (unless returns (setq flags (logior flags +dec-cx-noret+)))
    (setf (cxf-first f) first (cxf-nfacts f) (- (1+ (cxa-count)) first) (cxf-flags f) (logior flags (cxf-flags f)))
    (dec-cx-thunk f)
    nil))

(defmacro do-dec-cx-facts ((x f) &body body)
  "BODY for each fact X of the function F, in order"
  `(loop for ,x of-type (unsigned-byte 32) from (cxf-first ,f) below (+ (cxf-first ,f) (cxf-nfacts ,f)) do ,@body))

;;; ---- the program ------------------------------------------------------------------------------------------------

(defun dec-cx-stored-vtables ()
  "the vtables that functions store in their first argument or in new objects and that no type information gave: each
   whose offset to top is 0, or not told, is a class's"
  (loop for x of-type (unsigned-byte 32) from 1 to (cxa-count)
        do (when (or (= (cxa-kind x) +dec-cx-store+) (= (cxa-kind x) +dec-cx-newv+))
             (let ((ap (cxa-val x)) (top 0))
               (declare (type (unsigned-byte 64) ap) (type (signed-byte 64) top))
               (when (= (dec-cx-vtable-at ap) 0)
                 (when (= *dec-cx-has-top* 1)
                   (setq top (let ((a (wrap 64 (+ ap *dec-cx-top*))))
                               (declare (type (unsigned-byte 64) a))
                               (if (and (= *dec-cx-word* 8) (= *dec-cx-relative* 0))
                                   (sext 64 (dec-image-read 64 a))
                                   (sext 32 (dec-image-read 32 a))))))
                 (if (and (< top 0) (> top -1048576))
                     (dec-cx-vtable-new ap (wrap 32 (- top)) 0 1)
                     (let ((name 0) (c 0))
                       (declare (type (unsigned-byte 32) name c))
                       (dec-cx-puts "Class_") (dec-text-put-number ap 16)
                       (setq name (dec-text-done)
                             c (dec-cx-class-new name name (if (dec-constant-p ap) 800 600) 0))
                       (when (/= c 0) (dec-cx-vtable-new ap 0 c 1))))))))
  nil)

(defun dec-cx-fill-slots ()
  "each vtable's slots; it ends where another begins"
  (loop for v of-type (unsigned-byte 32) from 1 to (cxv-count)
        do (loop for k of-type (unsigned-byte 32) from 1 below (cxv-nslots v)
                 do (when (/= (dec-cx-vtable-at (wrap 64 (+ (cxv-ap v) (* k *dec-cx-stride*)))) 0)
                      (setf (cxv-nslots v) k)
                      (return)))
           (dotimes (k (cxv-nslots v))
             (let* ((a (dec-cx-slot-code (cxv-ap v) k)) (s (cxs-alloc)) (f (dec-cx-func-at a)))
               (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) s f))
               (when (= s 0) (setf (cxv-nslots v) k) (return))
               (when (= k 0) (setf (cxv-first v) s))
               (setf (cxs-addr s) a (cxs-func s) f (cxs-flags s) 0)
               (when (/= f 0) (setf (cxf-flags f) (logior (cxf-flags f) +dec-cx-in-slot+))))))
  nil)

(defun dec-cx-stored-class (x)
  "the class whose vtable the store X stores, 0: a part's of a class not known yet"
  (declare (type (unsigned-byte 32) x))
  (let ((v (dec-cx-vtable-at (cxa-val x)))) (declare (type (unsigned-byte 32) v)) (if (= v 0) 0 (cxv-class v))))

(defun dec-cx-lead (f)
  "the first store of a vtable in F at the lowest offset -> its CXA-, 0: it stores none"
  (declare (type (unsigned-byte 32) f))
  (let ((l 0))
    (declare (type (unsigned-byte 32) l))
    (do-dec-cx-facts (x f)
      (when (and (= (cxa-kind x) +dec-cx-store+) (or (= l 0) (< (dec-cx-s32 (cxa-off x)) (dec-cx-s32 (cxa-off l)))))
        (setq l x)))
    l))

(defun dec-cx-last-store (f l)
  "the last store of a vtable in F where the store L is"
  (declare (type (unsigned-byte 32) f l))
  (let ((e l))
    (declare (type (unsigned-byte 32) e))
    (do-dec-cx-facts (x f) (when (and (= (cxa-kind x) +dec-cx-store+) (= (cxa-off x) (cxa-off l))) (setq e x)))
    e))

(defun dec-cx-set-kind (f kind score)
  "F is a constructor or a destructor -> 1 when that is news"
  (declare (type (unsigned-byte 32) f) (type (unsigned-byte 8) kind) (type (unsigned-byte 16) score))
  (if (or (/= (cxf-kind f) 0) (= (dec-cx-lead f) 0))
      0
      (let* ((l (dec-cx-lead f)) (c (dec-cx-stored-class (if (= kind +dec-cx-ctor+) (dec-cx-last-store f l) l))))
        (declare (type (unsigned-byte 32) l c))
        (setf (cxf-kind f) kind (cxf-score f) score (cxf-class f) c)
        1)))

(defun dec-cx-kinds ()
  "which functions that store vtables in their first argument are constructors, which are destructors.
   A constructor makes the base first, then stores its own vtable; a destructor stores its own, then ends the base.
   A function in a vtable never constructs; what a new object is passed to first never destroys"
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (logtest (cxf-flags f) +dec-cx-in-slot+)
             (dec-cx-set-kind f +dec-cx-dtor+ 950)
             (do-dec-cx-facts (x f)
               (when (and (= (cxa-kind x) +dec-cx-pass+) (= (cxa-off x) 0)
                          (not (logtest (cxf-flags (wrap 32 (cxa-val x))) +dec-cx-in-slot+)))
                 (dec-cx-set-kind (wrap 32 (cxa-val x)) +dec-cx-dtor+ 900)))))
  (loop for x of-type (unsigned-byte 32) from 1 to (cxa-count)
        do (when (= (cxa-kind x) +dec-cx-newg+) (dec-cx-set-kind (wrap 32 (cxa-val x)) +dec-cx-ctor+ 900)))
  ;; two vtables in one place: which is the base's
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (let ((l (dec-cx-lead f)))
             (declare (type (unsigned-byte 32) l))
             (when (and (/= l 0) (= (cxf-kind f) 0))
               (let* ((a (dec-cx-stored-class l)) (b (dec-cx-stored-class (dec-cx-last-store f l))))
                 (declare (type (unsigned-byte 32) a b))
                 (when (and (/= a b) (/= a 0) (/= b 0))
                   (let ((na (cxv-nslots (dec-cx-vtable-at (cxa-val l))))
                         (nb (cxv-nslots (dec-cx-vtable-at (cxa-val (dec-cx-last-store f l))))))
                     (declare (type (unsigned-byte 32) na nb))
                     (cond ((dec-cxx-derives-p b a) (dec-cx-set-kind f +dec-cx-ctor+ 950))
                           ((dec-cxx-derives-p a b) (dec-cx-set-kind f +dec-cx-dtor+ 950))
                           ;; a derived class has every slot of its base
                           ((> nb na) (dec-cx-set-kind f +dec-cx-ctor+ 800))
                           ((< nb na) (dec-cx-set-kind f +dec-cx-dtor+ 800)))))))))
  ;; from one to another by the calls: what runs before a constructor's store constructs, after a destructor's destroys
  (dotimes (round 16)
    (let ((news 0))
      (declare (type (unsigned-byte 32) news))
      (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
            do (let ((l (dec-cx-lead f)))
                 (declare (type (unsigned-byte 32) l))
                 (when (/= l 0)
                   (let ((e (dec-cx-last-store f l)))
                     (declare (type (unsigned-byte 32) e))
                     (do-dec-cx-facts (x f)
                       (when (and (= (cxa-kind x) +dec-cx-pass+) (= (cxa-off x) (cxa-off l))
                                  (/= (dec-cx-lead (wrap 32 (cxa-val x))) 0))
                         (let ((g (wrap 32 (cxa-val x))))
                           (declare (type (unsigned-byte 32) g))
                           (when (and (< x l) (/= (cxf-kind f) +dec-cx-dtor+))
                             (setq news (+ news (dec-cx-set-kind f +dec-cx-ctor+ 850)
                                           (dec-cx-set-kind g +dec-cx-ctor+ 800))))
                           (when (and (> x e) (/= (cxf-kind f) +dec-cx-ctor+))
                             (setq news (+ news (dec-cx-set-kind f +dec-cx-dtor+ 850)
                                           (dec-cx-set-kind g +dec-cx-dtor+ 800)))))))))))
      (when (= news 0) (return))))
  ;; nothing tells: more programs have constructors that store than destructors that no vtable names
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count) do (dec-cx-set-kind f +dec-cx-ctor+ 550))
  nil)

(defun dec-cx-hierarchy ()
  "the bases that the constructors and destructors give, the vtables of parts, the members that are objects"
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (and (/= (cxf-class f) 0) (or (= (cxf-kind f) +dec-cx-ctor+) (= (cxf-kind f) +dec-cx-dtor+)))
             (let* ((c (cxf-class f)) (l (dec-cx-lead f)) (at (cxa-off l)) (up (= (cxf-kind f) +dec-cx-ctor+)) (prev 0))
               (declare (type (unsigned-byte 32) c l at prev))
               (setf (cxk-vptr c) at)
               (do-dec-cx-facts (x f)
                 (let ((k 0) (g 0))
                   (declare (type (unsigned-byte 32) k g))
                   (cond ((= (cxa-kind x) +dec-cx-store+) (setq k (dec-cx-stored-class x)))
                         ((= (cxa-kind x) +dec-cx-pass+)
                          (setq g (wrap 32 (cxa-val x)))
                          (when (= (cxf-kind g) (cxf-kind f)) (setq k (cxf-class g)))))
                   (cond
                     ;; where the object itself is: a chain of classes, each the next one's base
                     ((and (/= k 0) (= (cxa-off x) at))
                      (when (and (/= prev 0) (/= prev k)) (if up (dec-cx-link k prev) (dec-cx-link prev k)))
                      (setq prev k))
                     ((and (= k 0) (= (cxa-kind x) +dec-cx-store+))
                      ;; the vtable of a part of C
                      (setf (cxv-class (dec-cx-vtable-at (cxa-val x))) c))
                     ((and (/= k 0) (/= (cxa-off x) at) (/= k c) (> (dec-cx-s32 (cxa-off x)) 0)
                           (not (logtest (cxk-flags c) +dec-cx-rtti+)))
                      ;; an object of K at an offset: a base when a vtable of C's part is stored there, else a member
                      (let ((base nil))
                        (do-dec-cx-facts (y f)
                          (when (and (= (cxa-kind y) +dec-cx-store+) (= (cxa-off y) (cxa-off x)))
                            (let ((v (dec-cx-vtable-at (cxa-val y))))
                              (declare (type (unsigned-byte 32) v))
                              (when (and (/= v 0) (/= (cxv-off v) 0)) (setq base t)))))
                        (if (and base (= *dec-cx-has-top* 1))
                            (when (and (= (dec-cx-base-at c (cxa-off x)) 0) (not (dec-cxx-derives-p k c)))
                              (dec-cx-base-add c k (cxa-off x) 0))
                            (setf (cxa-aux x) k))))))))))
  nil)

(defun dec-cx-depths ()
  "a class is deeper than its bases"
  (dotimes (round 64)
    (let ((again nil))
      (loop for c of-type (unsigned-byte 32) from 1 to (cxk-count)
            do (let ((r (cxk-bases c)))
                 (declare (type (unsigned-byte 32) r))
                 (loop (when (= r 0) (return))
                       (when (and (<= (cxk-depth c) (cxk-depth (cxb-base r))) (< (cxk-depth (cxb-base r)) 63))
                         (setf (cxk-depth c) (1+ (cxk-depth (cxb-base r))))
                         (setq again t))
                       (setq r (cxb-next r)))))
      (unless again (return))))
  (loop for c of-type (unsigned-byte 32) from 1 to (cxk-count)
        do (let ((b (dec-cx-base-at c 0)))
             (declare (type (unsigned-byte 32) b))
             (when (/= b 0) (setf (dt-base (cxk-type c)) (cxk-type b)))))
  nil)

(defmacro do-dec-cx-classes ((c) &body body)
  "BODY for each class C, the bases before what derives from them"
  (let ((d (gensym "D")))
    `(dotimes (,d 64)
       (loop for ,c of-type (unsigned-byte 32) from 1 to (cxk-count) do (when (= (cxk-depth ,c) ,d) ,@body)))))

(defun dec-cx-slot-of (c i)
  "slot I of the class C's primary vtable -> its CXS-, 0: it has none"
  (declare (type (unsigned-byte 32) c i))
  (let ((v (cxk-vt c)))
    (declare (type (unsigned-byte 32) v))
    (if (or (= v 0) (>= i (cxv-nslots v))) 0 (+ (cxv-first v) i))))

(defun dec-cx-own (f c score)
  "F is a method of the class C"
  (declare (type (unsigned-byte 32) f c) (type (unsigned-byte 16) score))
  (setf (cxf-class f) c (cxf-score f) score (df-class f) (if (= c 0) 0 (cxk-type c)))
  nil)

(defun dec-cx-methods ()
  "the functions in vtables: each the method of the first class, from the root, whose vtable has it. What never returns
   and does not look at its object is a pure slot's"
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (and (logtest (cxf-flags f) +dec-cx-in-slot+) (logtest (cxf-flags f) +dec-cx-noret+)
                      (not (logtest (cxf-flags f) +dec-cx-uses-this+)))
             (setf (cxf-flags f) (logior (cxf-flags f) +dec-cx-pure+))))
  (do-dec-cx-classes (c)
    (dotimes (i (if (= (cxk-vt c) 0) 0 (cxv-nslots (cxk-vt c))))
      (let* ((s (dec-cx-slot-of c i)) (f (cxs-func s)) (b (dec-cx-base-at c 0))
             (up (if (= b 0) 0 (dec-cx-slot-of b i))))
        (declare (type (unsigned-byte 32) s f b up))
        (cond ((= f 0))
              ((logtest (cxf-flags f) +dec-cx-pure+) (setf (cxs-flags s) +dec-cx-slot-pure+))
              ((and (/= up 0) (= (cxs-addr up) (cxs-addr s))))
              ((not (logtest (df-flags f) +dec-func-virtual+))
               (setf (df-flags f) (logior (df-flags f) +dec-func-virtual+) (df-slot f) i)
               (dec-cx-own f c (cxk-score c)))))))
  ;; what only a part's vtable has: a thunk, or the part's own override
  (loop for v of-type (unsigned-byte 32) from 1 to (cxv-count)
        do (when (and (/= (cxv-off v) 0) (/= (cxv-class v) 0))
             (dotimes (i (cxv-nslots v))
               (let ((f (cxs-func (+ (cxv-first v) i))))
                 (declare (type (unsigned-byte 32) f))
                 (when (and (/= f 0) (not (logtest (cxf-flags f) +dec-cx-pure+))
                            (not (logtest (df-flags f) +dec-func-virtual+)))
                   (setf (df-flags f) (logior (df-flags f) +dec-func-virtual+) (df-slot f) i)
                   (dec-cx-own f (cxv-class v) 700))))))
  nil)

(defun dec-cx-pass-at (f g)
  "where F passes its first argument on, as it is, to G -> the last such CXA-, 0: nowhere"
  (declare (type (unsigned-byte 32) f g))
  (let ((at 0))
    (declare (type (unsigned-byte 32) at))
    (do-dec-cx-facts (x f)
      (when (and (= (cxa-kind x) +dec-cx-pass+) (= (cxa-off x) 0) (= (cxa-val x) g)) (setq at x)))
    at))

(defun dec-cx-frees (f after)
  "the last function that F passes its first argument to, past its fact AFTER, when nothing is stored after; 0: none"
  (declare (type (unsigned-byte 32) f after))
  (let ((g 0))
    (declare (type (unsigned-byte 32) g))
    (do-dec-cx-facts (x f)
      (cond ((<= x after))
            ((= (cxa-kind x) +dec-cx-store+) (setq g 0))
            ((and (= (cxa-kind x) +dec-cx-pass+) (= (cxa-off x) 0)) (setq g (wrap 32 (cxa-val x))))))
    (if (or (= g 0) (logtest (cxf-flags g) +dec-cx-in-slot+) (/= (dec-cx-lead g) 0)) 0 g)))

(defun dec-cx-destructors ()
  "the slots of destructors: two of Itanium's in a row, the one that only destroys and the one that frees too, or one
   that does both. A slot's part is the same in every class of the hierarchy"
  (dotimes (round 2)
    (loop for c of-type (unsigned-byte 32) from 1 to (cxk-count)
          do (dotimes (i (if (= (cxk-vt c) 0) 0 (cxv-nslots (cxk-vt c))))
               (let* ((s (dec-cx-slot-of c i)) (f (cxs-func s)) (n (dec-cx-slot-of c (1+ i)))
                      (g (if (= n 0) 0 (cxs-func n))))
                 (declare (type (unsigned-byte 32) s f n g))
                 (when (and (/= f 0) (= (cxs-flags s) 0))
                   (let ((e 0))
                     (declare (type (unsigned-byte 32) e))
                     (when (and (/= g 0) (/= g f))
                       (let ((p (dec-cx-pass-at g f)))
                         (declare (type (unsigned-byte 32) p))
                         (cond ((/= p 0) (setq e (dec-cx-frees g p)))
                               ((and (= (cxf-kind f) +dec-cx-dtor+) (= (cxf-kind g) +dec-cx-dtor+))
                                (setq e (dec-cx-frees g 0)))
                               ;; a destructor with nothing to do: the second only frees, by what others free with
                               ((and (= (cxf-nfacts f) 0) (= (cxf-nfacts g) 1) (logtest (cxf-flags f) +dec-cx-walked+)
                                     (not (logtest (cxf-flags f) +dec-cx-noret+)))
                                (setq e (dec-cx-frees g 0))
                                (unless (logtest (cxf-flags e) +dec-cx-delete+) (setq e 0))))))
                     (if (/= e 0)
                         (setf (cxf-flags e) (logior (cxf-flags e) +dec-cx-delete+)
                               (cxs-flags s) +dec-cx-slot-dtor+
                               (cxs-flags n) (logior +dec-cx-slot-dtor+ +dec-cx-slot-deleting+))
                         ;; alone: it stores a vtable, or what it calls does
                         (when (= round 1)
                           (let ((d (if (= (cxf-kind f) +dec-cx-dtor+) 1 0)))
                             (declare (type (unsigned-byte 8) d))
                             (do-dec-cx-facts (x f)
                               (when (and (= (cxa-kind x) +dec-cx-pass+) (= (cxa-off x) 0)
                                          (= (cxf-kind (wrap 32 (cxa-val x))) +dec-cx-dtor+))
                                 (setq d 1)))
                             (when (= d 1) (setf (cxs-flags s) +dec-cx-slot-dtor+)))))))))))
  ;; to the bases, then to what derives from them
  (dotimes (way 2)
    (dotimes (d 64)
      (loop for c of-type (unsigned-byte 32) from 1 to (cxk-count)
            do (when (and (= (cxk-depth c) (if (= way 0) (- 63 d) d)) (/= (cxk-vt c) 0) (/= (dec-cx-base-at c 0) 0))
                 (dotimes (i (cxv-nslots (cxk-vt c)))
                   (let ((s (dec-cx-slot-of c i)) (b (dec-cx-slot-of (dec-cx-base-at c 0) i)))
                     (declare (type (unsigned-byte 32) s b))
                     (when (/= b 0)
                       (let ((from (if (= way 0) s b)) (to (if (= way 0) b s)))
                         (declare (type (unsigned-byte 32) from to))
                         (setf (cxs-flags to)
                               (logior (cxs-flags to)
                                       (logand (cxs-flags from)
                                               (logior +dec-cx-slot-dtor+ +dec-cx-slot-deleting+))))))))))))
  (loop for s of-type (unsigned-byte 32) from 1 to (cxs-count)
        do (let ((f (cxs-func s)))
             (declare (type (unsigned-byte 32) f))
             (when (and (/= f 0) (logtest (cxs-flags s) +dec-cx-slot-dtor+) (not (logtest (cxf-flags f) +dec-cx-pure+)))
               (setf (cxf-kind f)
                     (if (logtest (cxs-flags s) +dec-cx-slot-deleting+) +dec-cx-deleting+ +dec-cx-dtor+)))))
  nil)

(defun dec-cx-common (a b)
  "the class that A and B both are, 0: none"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (steps 0))
    (declare (type (unsigned-byte 32) x steps))
    (loop (when (or (= x 0) (> steps 64)) (return 0))
          (when (dec-cxx-derives-p b x) (return x))
          (setq x (dec-cx-base-at x 0) steps (1+ steps)))))

(defun dec-cx-flow ()
  "the methods in no vtable: what methods of a class pass their object to. Classes with no common base that pass theirs
   to one function make it none's"
  (dotimes (round 16)
    (let ((news nil))
      (loop for f of-type (unsigned-byte 32) from 1 to (df-count) do (setf (cxf-cand f) 0 (cxf-votes f) 0))
      (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
            do (when (and (/= (cxf-class f) 0) (not (logtest (df-flags f) +dec-func-thunk+)))
                 (do-dec-cx-facts (x f)
                   (when (= (cxa-kind x) +dec-cx-pass+)
                     (let ((g (wrap 32 (cxa-val x)))
                           (c (if (= (cxa-off x) 0) (cxf-class f) (dec-cx-base-at (cxf-class f) (cxa-off x)))))
                       (declare (type (unsigned-byte 32) g c))
                       (unless (or (= c 0) (= g f)) ; recursion tells nothing new
                         (cond ((= (cxf-cand g) 0) (setf (cxf-cand g) c))
                               (t (let ((m (dec-cx-common (cxf-cand g) c)))
                                    (declare (type (unsigned-byte 32) m))
                                    (if (= m 0)
                                        (setf (cxf-flags g) (logior (cxf-flags g) +dec-cx-conflict+))
                                        (setf (cxf-cand g) m)))))
                         (setf (cxf-votes g) (1+ (cxf-votes g)))))))))
      (loop for g of-type (unsigned-byte 32) from 1 to (df-count)
            do (when (and (/= (cxf-cand g) 0) (= (cxf-kind g) 0) (logtest (cxf-flags g) +dec-cx-uses-this+)
                          (not (logtest (cxf-flags g) (logior +dec-cx-in-slot+ +dec-cx-delete+ +dec-cx-pure+)))
                          (not (logtest (df-flags g) +dec-func-library+)))
                 (let ((c (if (logtest (cxf-flags g) +dec-cx-conflict+) 0 (cxf-cand g)))
                       (score (+ 400 (* 100 (min 4 (cxf-votes g))))))
                   (declare (type (unsigned-byte 32) c) (type (unsigned-byte 16) score))
                   (do-dec-cx-facts (x g) (when (= (cxa-kind x) +dec-cx-access+) (setq score (+ score 100)) (return)))
                   (when (/= c (cxf-class g)) (setq news t))
                   (dec-cx-own g c (if (= c 0) 0 score)))))
      (unless news (return))))
  nil)

(defun dec-cx-place (c off bytes)
  "the class that has the BYTES at OFF of C: C or the base they are in -> it; the offset there in *DEC-CX-OFF*"
  (declare (type (unsigned-byte 32) c off bytes))
  (let ((x c) (o off) (steps 0))
    (declare (type (unsigned-byte 32) x o steps))
    (loop
      (let ((r (cxk-bases x)) (to 0))
        (declare (type (unsigned-byte 32) r to))
        (loop (when (= r 0) (return))
              (when (and (= (cxb-virtual r) 0) (>= o (cxb-off r))
                         (<= (+ (- o (cxb-off r)) bytes) (cxk-ext (cxb-base r))))
                (setq to r) (return))
              (setq r (cxb-next r)))
        (when (or (= to 0) (> steps 64)) (return))
        (setq o (- o (cxb-off to)) x (cxb-base to) steps (1+ steps))))
    (setq *dec-cx-off* o)
    x))

(defun dec-cx-layouts ()
  "the members of the classes from what their methods read and write; a base's stay the base's"
  (loop for x of-type (unsigned-byte 32) from 1 to (cxa-count)
        do (when (and (>= (cxa-kind x) +dec-cx-newv+) (/= (cxa-aux x) 0))
             (let ((c (if (= (cxa-kind x) +dec-cx-newv+) (dec-cx-stored-class x) (cxf-class (wrap 32 (cxa-val x))))))
               (declare (type (unsigned-byte 32) c))
               ;; an array of them is larger
               (when (and (/= c 0) (or (= (cxk-size c) 0) (< (cxa-aux x) (cxk-size c))))
                 (setf (cxk-size c) (cxa-aux x))))))
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (and (/= (cxf-class f) 0) (>= (cxf-score f) +dec-cx-sure+))
             (let ((c (cxf-class f)))
               (declare (type (unsigned-byte 32) c))
               (do-dec-cx-facts (x f)
                 (when (= (cxa-kind x) +dec-cx-access+)
                   (setf (cxk-ext c) (max (cxk-ext c) (+ (cxa-off x) (cxa-size x)))))))))
  (do-dec-cx-classes (c)
    (when (/= (cxk-vt c) 0) (setf (cxk-ext c) (max (cxk-ext c) (+ (cxk-vptr c) *dec-cx-word*))))
    (let ((r (cxk-bases c)))
      (declare (type (unsigned-byte 32) r))
      (loop (when (= r 0) (return))
            (when (= (cxb-virtual r) 0)
              (setf (cxk-ext c) (max (cxk-ext c) (wrap 32 (+ (cxb-off r) (cxk-ext (cxb-base r)))))))
            (setq r (cxb-next r))))
    (when (> (cxk-ext c) (cxk-size c)) (setf (cxk-size c) 0))
    (setf (dt-size (cxk-type c)) (if (/= (cxk-size c) 0) (cxk-size c) (cxk-ext c))))
  ;; the vptr, the bases that are not first
  (do-dec-cx-classes (c)
    (when (and (/= (cxk-vt c) 0) (or (= (dec-cx-base-at c 0) 0) (= (cxk-vt (dec-cx-base-at c 0)) 0)))
      (let ((m (dec-cxx-member-add (cxk-type c) (cxk-vptr c) (dec-cx-prim +dec-ty-ptr+ *dec-cx-word*) 1000)))
        (declare (type (unsigned-byte 32) m))
        (when (/= m 0) (setf (dm-name m) (dec-text "__vptr")))))
    (let ((r (cxk-bases c)))
      (declare (type (unsigned-byte 32) r))
      (loop (when (= r 0) (return))
            (when (and (/= (cxb-off r) 0) (= (cxb-virtual r) 0))
              (let ((m (dec-cxx-member-add (cxk-type c) (cxb-off r) (cxk-type (cxb-base r)) 1000)))
                (declare (type (unsigned-byte 32) m))
                (when (/= m 0)
                  (dec-cx-puts "base_") (dec-text-put-text (cxk-short (cxb-base r)))
                  (setf (dm-name m) (dec-text-done)))))
            (setq r (cxb-next r)))))
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (when (and (/= (cxf-class f) 0) (>= (cxf-score f) +dec-cx-sure+))
             (do-dec-cx-facts (x f)
               (cond ((= (cxa-kind x) +dec-cx-access+)
                      (let ((a (dec-cx-place (cxf-class f) (cxa-off x) (cxa-size x))))
                        (declare (type (unsigned-byte 32) a))
                        (dec-cxx-member-add (cxk-type a) (wrap 32 *dec-cx-off*) (dec-cx-prim (cxa-ty x) (cxa-size x))
                                            (cxa-score x))))
                     ;; an object of class AUX (DEC-CX-HIERARCHY)
                     ((and (/= (cxa-aux x) 0) (<= (cxa-kind x) +dec-cx-pass+))
                      (let ((ty (cxk-type (cxf-class f))) (part (cxk-type (cxa-aux x))))
                        (declare (type (unsigned-byte 32) ty part))
                        (when (/= (dec-cxx-member-add ty (cxa-off x) part 800) 0)
                          (setf (dt-size ty) (max (dt-size ty) (+ (cxa-off x) (dt-size part)))))))))))
  nil)

;;; ---- names ------------------------------------------------------------------------------------------------------

(defun dec-cx-name (f name score)
  "NAME for F, when it has no better"
  (declare (type (unsigned-byte 32) f name) (type (unsigned-byte 16) score))
  (when (and (/= name 0) (not (logtest (df-flags f) +dec-func-named+)) (> score (df-score f)))
    (setf (df-name f) name (df-score f) score))
  nil)

(defun dec-cx-put-method (c kind slot)
  "the method's own name more: of a constructor, a destructor, or slot SLOT"
  (declare (type (unsigned-byte 32) c slot) (type (unsigned-byte 8) kind))
  (cond ((= kind +dec-cx-ctor+) (dec-text-put-text (cxk-short c)))
        ((/= kind 0) (dec-text-put 126) (dec-text-put-text (cxk-short c)))
        (t (dec-cx-puts "vf") (dec-text-put-number slot 10)))
  nil)

(defun dec-cxx-method-name (c slot)
  "how a call writes slot SLOT of class C (0: not known): vf3, ~C -> text"
  (declare (type (unsigned-byte 32) c slot))
  (let ((s (if (= c 0) 0 (dec-cx-slot-of c slot))))
    (declare (type (unsigned-byte 32) s))
    (dec-cx-put-method c (if (and (/= s 0) (logtest (cxs-flags s) +dec-cx-slot-dtor+)) +dec-cx-dtor+ 0) slot)
    (dec-text-done)))

(defun dec-cx-names ()
  "the names that the classes give their methods. A constructor's and a destructor's of a class that has its name from
   the type information are facts"
  (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
        do (let ((c (cxf-class f)))
             (declare (type (unsigned-byte 32) c))
             (when (and (/= c 0) (< (cxf-score f) +dec-cx-sure+)) (setf (df-class f) 0))
             (when (and (/= c 0) (>= (cxf-score f) +dec-cx-sure+) (not (logtest (df-flags f) +dec-func-thunk+)))
               (setf (df-class f) (cxk-type c))
               (dec-text-put-text (dt-name (cxk-type c)))
               (dec-cx-puts "::")
               (if (or (/= (cxf-kind f) 0) (logtest (df-flags f) +dec-func-virtual+))
                   (dec-cx-put-method c (cxf-kind f) (df-slot f))
                   (progn (dec-cx-puts "m_") (dec-text-put-number (df-addr f) 16)))
               (let ((fact (and (/= (cxf-kind f) 0) (>= (cxf-score f) 850) (logtest (cxk-flags c) +dec-cx-rtti+))))
                 (dec-cx-name f (dec-text-done) (cond (fact 950) ((/= (cxf-kind f) 0) (cxf-score f)) (t 300)))
                 (when fact (setf (df-flags f) (logior (df-flags f) +dec-func-named+)))))
             (when (logtest (cxf-flags f) +dec-cx-delete+) (dec-cx-name f (dec-text "operator delete") 850))
             (when (logtest (cxf-flags f) +dec-cx-pure+) (dec-cx-name f (dec-text "__pure_virtual") 700))
             ;; only the unwind tables go there
             (when (/= (dec-cx-pad-find (df-addr f)) +dec-cx-none+)
               (setf (cxf-flags f) (logior (cxf-flags f) +dec-cx-pad-only+)))))
  (loop for x of-type (unsigned-byte 32) from 1 to (dc-count)
        do (let ((f (dc-to x)))
             (declare (type (unsigned-byte 32) f))
             (setf (cxf-flags f) (logand (cxf-flags f) (- 255 +dec-cx-pad-only+)))))
  nil)

(defmacro dec-cxx-implicit-p (f)
  "is F a deleting destructor, which the compiler makes and no source has?"
  `(= (cxf-kind ,f) +dec-cx-deleting+))

(defun dec-cxx-program ()
  "the classes, their hierarchy, methods and members, after DEC-CXX of every function -> how many classes"
  (when (and (= *dec-cx-solved* 0) (/= *dec-cx-word* 0))
    (dec-cx-stored-vtables)
    (dec-cx-fill-slots)
    (dec-cx-kinds)
    (dec-cx-hierarchy)
    (dec-cx-depths)
    (dec-cx-methods)
    (dec-cx-destructors)
    (dec-cx-flow)
    (dec-cx-layouts)
    (dec-cx-names))
  (setq *dec-cx-solved* 1)
  (cxk-count))

;;; ---- virtual calls ------------------------------------------------------------------------------------------------

(defun dec-cx-slot-load (v)
  "the load of a vtable's slot that the call V's target is made from, 0: none"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dec-cx-strip (dv-a v))) (desc (/= *dec-cx-desc* 0)))
    (declare (type (unsigned-byte 32) x))
    (dotimes (k 8)
      (let ((op (dv-op x)))
        (declare (type (unsigned-byte 8) op))
        (cond ((or (= op (dop copy)) (= op (dop zext)) (= op (dop sext)) (= op (dop trunc))) (setq x (dv-a x)))
              ((and (= op (dop and)) (dec-const-p (dv-b x))) (setq x (dv-a x))) ; the mode's bit off
              ;; a relative slot: the vptr and what the slot holds
              ((and (= *dec-cx-relative* 1) (= op (dop add)))
               (let ((a (dec-cx-strip (dv-a x))))
                 (declare (type (unsigned-byte 32) a))
                 (setq x (if (or (= (dv-op a) (dop sext))
                                (and (= (dv-op a) (dop load)) (= (dv-width a) 32)))
                            a
                            (dv-b x)))))
              ;; the descriptor's word, then the slot
              ((and desc (= op (dop load))) (setq x (dec-cx-base (dv-a x)) desc nil))
              (t (return)))))
    (if (= (dv-op x) (dop load)) x 0)))

(defun dec-cx-class-at (f root off)
  "the class of the object at ROOT + OFF in the function F, 0: not known"
  (declare (type (unsigned-byte 32) f root) (type (signed-byte 64) off))
  (let ((c (cond ((and (dec-cx-this-p root) (/= (cxf-class f) 0)) (cxf-class f))
                 ((/= (dv-type root) 0)
                  (if (= (dt-kind (dv-type root)) +dec-ty-ptr+) (dec-cxx-class-of-type (dv-type root)) 0))
                 (t 0))))
    (declare (type (unsigned-byte 32) c))
    (cond ((or (= c 0) (= off 0)) c)
          ((< off 0) 0)
          (t (let ((b (dec-cx-base-at c (wrap 32 off))) (m (dt-fields (cxk-type c))))
               (declare (type (unsigned-byte 32) b m))
               (if (/= b 0)
                   b
                   (loop (when (= m 0) (return 0))
                         (when (and (= (dm-offset m) off) (= (dt-kind (dm-type m)) +dec-ty-class+))
                           (return (dec-cxx-class-of-type (dm-type m))))
                         (setq m (dm-next m)))))))))

(defun dec-cx-vcall-note (f v)
  "the call V of the function F as a virtual one -> its CXC-, 0: it is none"
  (declare (type (unsigned-byte 32) f v))
  (let* ((l (if (or (= (dv-a v) 0) (= (dec-nargs v) 0) (= *dec-cx-word* 0)) 0 (dec-cx-slot-load v)))
         (vp (if (= l 0) 0 (dec-cx-base (dv-a l)))) (at (- *dec-cx-off* *dec-cx-slot0*)) (row 0))
    (declare (type (unsigned-byte 32) l vp row) (type (signed-byte 64) at))
    (when (and (/= vp 0) (= (dv-op vp) (dop load)) (= (dv-width vp) (* 8 *dec-cx-word*)) (>= at 0)
               (< at (* 4096 *dec-cx-stride*)) (= (mod at *dec-cx-stride*) 0))
      (let* ((r (dec-cx-base (dv-a vp))) (o *dec-cx-off*) (a (dec-cx-base (dec-arg v 0))) (ao *dec-cx-off*))
        (declare (type (unsigned-byte 32) r a) (type (signed-byte 64) o ao))
        ;; the object is the first argument, its vptr where the model has it or further in
        (when (and (dec-cx-same-p r a) (>= (- o ao) 0) (< (- o ao) 65536))
          (setq row (cxc-alloc))
          (when (/= row 0)
            (setf (cxc-value row) v (cxc-root row) a (cxc-off row) (wrap 32 ao) (cxc-class row) (dec-cx-class-at f a ao)
                  (cxc-slot row) (floor at *dec-cx-stride*) (cxc-score row) (if (= (- o ao) *dec-cx-vptr*) 950 600)
                  (aref *dec-cx-vcall-at* v) row)))))
    row))

(defmacro dec-cxx-vcall (v) "the row (CXC-) of the virtual call V, 0: it is none" `(aref *dec-cx-vcall-at* ,v))

;;; ---- library shapes -----------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dec-cx-offset (spec)
    "(words bytes) of an offset: N bytes, (N W) N pointers, (N W M) N pointers and M bytes"
    (cond ((integerp spec) (list 0 spec))
          ((and (consp spec) (string= (symbol-name (second spec)) "W")) (list (first spec) (or (third spec) 0)))
          (t (error "define-dec-shapes: ~S is no offset" spec))))

  (defun dec-cx-atom (row x)
    "(kind words bytes): FIELD its value 1, (& FIELD) its address 2, REST the flag's byte but for the flag 3"
    (flet ((field (f) (dec-cx-offset (or (second (find (symbol-name f) (getf (cddr row) :fields)
                                                       :key (lambda (e) (symbol-name (first e))) :test #'string=))
                                         (error "define-dec-shapes ~A: no field ~A" (first row) f)))))
      (cond ((and (symbolp x) (string= (symbol-name x) "REST")) (list 3 0 0))
            ((symbolp x) (cons 1 (field x)))
            (t (cons 2 (field (second x)))))))

  (defun dec-cx-shape-rows (rows)
    "for each method: (shape name-text kind a b weak p q)"
    (loop for row in rows for s from 0
          append (mapcar
                  (lambda (m)
                    (let* ((how (second m)) (op (if (consp how) (symbol-name (first how)) (symbol-name how)))
                           (none '(0 0 0)))
                      (flet ((out (kind a b p q) (list s (first m) kind a b (if (member :weak m) 1 0) p q)))
                        (cond ((string= op "FLAG") (out 1 none none 0 0))
                              ((string= op "PICK")
                               (out 2 (dec-cx-atom row (second how)) (dec-cx-atom row (third how)) 0 0))
                              ((string= op "ELEMS")
                               (out 3 (dec-cx-atom row (second how)) (dec-cx-atom row (third how)) 0 0))
                              ((string= op "SAME")
                               (out 4 (dec-cx-atom row (second how)) (dec-cx-atom row (third how)) 0 0))
                              ((string= op "DROP") (out 5 (dec-cx-atom row (second how)) none (third how) (fourth how)))
                              (t (error "define-dec-shapes ~A: ~S is no shape" (first row) how))))))
                  (getf (cddr row) :methods)))))

(defmacro define-dec-shapes (&rest rows)
  "the inlined methods of library classes, by the classes' layouts. Each row: the class's name, its library, and
     :fields ((NAME OFFSET) ...)          an OFFSET N bytes, (N w) N pointers, (N w M) and M bytes more
     :flag (OFFSET :le B :be B)           the bit of the byte at OFFSET that chooses between two layouts, by byte order
     :methods ((NAME SHAPE [:weak]) ...)  a :WEAK one tells only beside another of the same object
   A SHAPE, over values: FLAG the test of the flag; (PICK A B) A where the flag is set, else B, by a select or by a
   branch; (ELEMS A B) the elements from B to A; (SAME A B) whether they are equal; (DROP COUNT LAST SLOT) the virtual
   call of SLOT where the count, one less, was LAST. A and B: a field's value, (& FIELD) its address, REST the flag's
   byte without the flag"
  (let* ((ms (dec-cx-shape-rows rows)) (n (length ms)) (flags (mapcar (lambda (r) (getf (cddr r) :flag)) rows)))
    (flet ((tab (name type values)
             `((declaim (type (simple-array ,type (,(length values))) ,name))
               (defparameter ,name (make-array ,(length values) :element-type ',type :initial-contents ',values))))
           (atoms (part) (mapcan (lambda (m) (list (funcall part (fourth m)) (funcall part (fifth m)))) ms))
           (flag-at (part) (mapcar (lambda (f) (if f (funcall part (dec-cx-offset (first f))) 0)) flags)))
      `(progn
         (defconstant +dec-cx-nmethods+ ,n)
         ,@(tab '*dec-cx-m-shape* '(unsigned-byte 8) (mapcar #'first ms))
         ,@(tab '*dec-cx-m-kind* '(unsigned-byte 8) (mapcar #'third ms))
         ,@(tab '*dec-cx-m-weak* '(unsigned-byte 8) (mapcar #'sixth ms))
         ,@(tab '*dec-cx-m-last* '(unsigned-byte 8) (mapcar #'seventh ms))
         ,@(tab '*dec-cx-m-slot* '(unsigned-byte 8) (mapcar #'eighth ms))
         ;; two atoms a method, A then B
         ,@(tab '*dec-cx-a-kind* '(unsigned-byte 8) (atoms #'first))
         ,@(tab '*dec-cx-a-words* '(signed-byte 32) (atoms #'second))
         ,@(tab '*dec-cx-a-bytes* '(signed-byte 32) (atoms #'third))
         ,@(tab '*dec-cx-s-words* '(signed-byte 32) (flag-at #'first))
         ,@(tab '*dec-cx-s-bytes* '(signed-byte 32) (flag-at #'second))
         ,@(tab '*dec-cx-s-le* '(unsigned-byte 8) (mapcar (lambda (f) (if f (getf (rest f) :le) 0)) flags))
         ,@(tab '*dec-cx-s-be* '(unsigned-byte 8) (mapcar (lambda (f) (if f (getf (rest f) :be) 0)) flags))
         (defun dec-cx-method-text (m)
           (declare (type (unsigned-byte 32) m))
           (case m ,@(loop for m in ms for k from 0
                          collect `(,k (dec-text ,(string-downcase (symbol-name (second m))))))
             (otherwise 0)))
         (defun dec-cxx-shape-class (s)
           "the class of the row S of DEFINE-DEC-SHAPES -> text"
           (declare (type (unsigned-byte 32) s))
           (case s ,@(loop for r in rows for k from 0 collect `(,k (dec-text ,(first r)))) (otherwise 0)))))))

;; libc++: <string>'s __long and __short, _LIBCPP_ABI_ALTERNATE_STRING_LAYOUT the second row; __shared_count's count is
;; one less than its owners. libstdc++: basic_string's _M_local_buf, _Sp_counted_base's _M_use_count and _M_weak_count
;; *(unverified: from memory)*. The slots: after the two of the destructor
(define-dec-shapes
  ("std::string" "libc++"
   :fields ((cap 0) (size (1 w)) (data (2 w)) (local 1)) :flag (0 :le 0 :be 7)
   :methods ((data (pick data (& local))) (size (pick size rest)) (is_long flag :weak)))
  ("std::string" "libc++ alternate"
   :fields ((data 0) (size (1 w)) (cap (2 w)) (local 0)) :flag ((3 w -1) :le 7 :be 0)
   :methods ((data (pick data (& local))) (size (pick size rest)) (is_long flag :weak)))
  ("std::string" "libstdc++"
   :fields ((data 0) (size (1 w)) (local (2 w)))
   :methods ((is_local (same data (& local)))))
  ("std::vector" "both"
   :fields ((begin 0) (end (1 w)) (cap (2 w)))
   :methods ((size (elems end begin)) (capacity (elems cap begin)) (is_full (same end cap) :weak)
             (empty (same begin end) :weak)))
  ("std::__shared_count" "libc++"
   :fields ((owners (1 w)) (weak (2 w)))
   :methods ((release (drop owners 0 2)) (release_weak (drop weak 0 4))))
  ("std::_Sp_counted_base" "libstdc++"
   :fields ((owners (1 w)) (weak (1 w 4)))
   :methods ((release (drop owners 1 2)) (release_weak (drop weak 1 3)))))

(declaim (type (unsigned-byte 32) *dec-cx-obj* *dec-cx-elem*) (type (signed-byte 64) *dec-cx-obj-off*)
         (type (unsigned-byte 8) *dec-cx-bit* *dec-cx-neg*))
(defparameter *dec-cx-obj* 0 "the object a shape is of, 0: no part has been met")
(defparameter *dec-cx-obj-off* 0)
(defparameter *dec-cx-elem* 0)
(defparameter *dec-cx-bit* 0)
(defparameter *dec-cx-neg* 0)

(defun dec-cx-bind (root off)
  "the object is at ROOT + OFF: is it the one met before?"
  (declare (type (unsigned-byte 32) root) (type (signed-byte 64) off))
  (cond ((= *dec-cx-obj* 0) (setq *dec-cx-obj* root *dec-cx-obj-off* off) t)
        (t (and (= *dec-cx-obj-off* off) (dec-cx-same-p *dec-cx-obj* root)))))

(defun dec-cx-const-is (v n)
  "is V the constant N of its width?"
  (declare (type (unsigned-byte 32) v) (type (signed-byte 64) n))
  (and (dec-const-p v) (= (dec-signed v) n)))

(defun dec-cx-bit-of (v bit neg)
  "bit BIT of V as one bit of a loaded byte: -> the load's base, 0: none; the byte's offset in *DEC-CX-OFF*, the bit in
   *DEC-CX-BIT*"
  (declare (type (unsigned-byte 32) v bit) (type (unsigned-byte 8) neg))
  (let ((x v) (k bit) (found 0))
    (declare (type (unsigned-byte 32) x k found))
    (dotimes (step 16)
      (let* ((op (dv-op x)) (a (dv-a x)) (c (if (and (/= (dv-b x) 0) (dec-const-p (dv-b x))) (dv-b x) 0)))
        (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) a c))
        (cond ((or (= op (dop copy)) (= op (dop trunc))) (setq x a))
              ((and (= op (dop zext)) (< k (dv-width a))) (setq x a))
              ((= op (dop sext)) (setq k (min k (1- (dv-width a))) x a))
              ((and (or (= op (dop shr)) (= op (dop bits))) (/= c 0) (< (+ k (dv-imm c)) (dv-width a)))
               (setq k (+ k (wrap 8 (dv-imm c))) x a))
              ((and (= op (dop sar)) (/= c 0) (< (dv-imm c) 64))
               (setq k (min (+ k (wrap 8 (dv-imm c))) (1- (dv-width a))) x a))
              ((and (= op (dop shl)) (/= c 0) (<= (dv-imm c) k)) (setq k (- k (wrap 8 (dv-imm c))) x a))
              ((and (= op (dop and)) (/= c 0) (< k 64) (logbitp k (dv-imm c))) (setq x a))
              ((and (= op (dop load)) (<= 8 (dv-width x) 64))
               (setq found (dec-cx-base a)
                     *dec-cx-off* (+ *dec-cx-off*
                                     (if (= *dec-big-endian* 1) (- (ash (dv-width x) -3) 1 (ash k -3))
                                         (ash k -3)))
                     *dec-cx-bit* (logand k 7) *dec-cx-neg* neg)
               (return))
              (t (return)))))
    found))

(defun dec-cx-bit-test (v)
  "V, not 0 when one bit of a loaded byte is set (*DEC-CX-NEG* 1: clear) -> as DEC-CX-BIT-OF"
  (declare (type (unsigned-byte 32) v))
  (let ((x v) (neg 0))
    (declare (type (unsigned-byte 32) x) (type (unsigned-byte 8) neg))
    (dotimes (step 8 0)
      (let* ((op (dv-op x)) (a (dv-a x)) (b (dv-b x)) (n (aref *dec-op-args* op))
             (cb (and (= n 2) (dec-const-p b))) (ca (and (= n 2) (dec-const-p a) (<= 8 (dv-width b) 64)))
             (top (if (or (= n 0) (= n 255) (= (dv-width a) 0) (> (dv-width a) 64)) 0 (1- (dv-width a)))))
        (declare (type (unsigned-byte 8) op n neg) (type (unsigned-byte 32) a b top))
        (cond ((or (= op (dop copy)) (= op (dop zext)) (= op (dop sext))) (setq x a))
              ((= op (dop lnot)) (setq neg (logxor neg 1) x a))
              ((and cb (= op (dop eq)) (= (dv-imm b) 0)) (setq neg (logxor neg 1) x a))
              ((and cb (= op (dop ne)) (= (dv-imm b) 0)) (setq x a))
              ;; (y & bit) == bit
              ((and cb (or (= op (dop eq)) (= op (dop ne))) (= (dv-op a) (dop and)) (dec-const-p (dv-b a))
                    (= (dv-imm (dv-b a)) (dv-imm b)) (= (logand (dv-imm b) (wrap 64 (- (dv-imm b) 1))) 0))
               (setq neg (logxor neg (if (= op (dop ne)) 1 0)) x a))
              ((and cb (= op (dop and)) (/= (dv-imm b) 0) (= (logand (dv-imm b) (wrap 64 (- (dv-imm b) 1))) 0))
               (return (dec-cx-bit-of a (ctz 64 (dv-imm b)) neg)))
              ((or (and (or (= op (dop trunc)) (= op (dop bits))) (= (dv-width x) 1))) (return (dec-cx-bit-of x 0 neg)))
              ((and cb (= op (dop shr)) (= (dv-imm b) top)) (return (dec-cx-bit-of a top neg)))
              ;; the sign: y < 0, -1 < y, 0 <= y, and the same of unsigned compares with half of the range
              ((and cb (= op (dop slt)) (= (dv-imm b) 0)) (return (dec-cx-bit-of a top neg)))
              ((and ca (= op (dop slt)) (= (dec-signed a) -1))
               (return (dec-cx-bit-of b (1- (dv-width b)) (logxor neg 1))))
              ((and ca (= op (dop sle)) (= (dv-imm a) 0)) (return (dec-cx-bit-of b (1- (dv-width b)) (logxor neg 1))))
              ((and ca (= op (dop ult)) (= (dv-imm a) (1- (ash 1 (1- (dv-width b))))))
               (return (dec-cx-bit-of b (1- (dv-width b)) neg)))
              ((and cb (= op (dop ult)) (= (dv-imm b) (ash 1 top))) (return (dec-cx-bit-of a top (logxor neg 1))))
              (t (return 0)))))))

(defun dec-cx-flag-p (s v)
  "does V test the flag of the row S, of the object? *DEC-CX-NEG* 1: V is not 0 where it is clear"
  (declare (type (unsigned-byte 32) s v))
  (let ((r (dec-cx-bit-test v)))
    (declare (type (unsigned-byte 32) r))
    (and (/= r 0) (= *dec-cx-bit* (if (= *dec-big-endian* 1) (aref *dec-cx-s-be* s) (aref *dec-cx-s-le* s)))
         (dec-cx-bind r (- *dec-cx-off* (* (aref *dec-cx-s-words* s) *dec-cx-word*) (aref *dec-cx-s-bytes* s))))))

(defun dec-cx-rest-p (s v)
  "is V the flag's byte of the row S without the flag (or the whole byte, where the flag is its top bit, known clear)?"
  (declare (type (unsigned-byte 32) s v))
  (let ((x v) (low (= (if (= *dec-big-endian* 1) (aref *dec-cx-s-be* s) (aref *dec-cx-s-le* s)) 0)) (cut nil))
    (declare (type (unsigned-byte 32) x))
    (dotimes (step 8)
      (let ((op (dv-op x)))
        (declare (type (unsigned-byte 8) op))
        (cond ((or (= op (dop copy)) (= op (dop zext)) (= op (dop trunc)) (= op (dop sext))) (setq x (dv-a x)))
              ((and (= op (dop and)) (or (dec-cx-const-is (dv-b x) 127) (dec-cx-const-is (dv-b x) 255)))
               (when (= (dv-imm (dv-b x)) 127) (setq cut t))
               (setq x (dv-a x)))
              ((and low (or (= op (dop shr)) (= op (dop bits))) (dec-cx-const-is (dv-b x) 1)) (setq cut t x (dv-a x)))
              (t (return)))))
    (and (or cut (not low)) (= (dv-op x) (dop load)) (= (dv-width x) 8)
         (let ((r (dec-cx-base (dv-a x))))
           (declare (type (unsigned-byte 32) r))
           (dec-cx-bind r (- *dec-cx-off* (* (aref *dec-cx-s-words* s) *dec-cx-word*) (aref *dec-cx-s-bytes* s)))))))

(defun dec-cx-atom-p (m side v)
  "is V the method M's A (SIDE 0) or B (1), of the object?"
  (declare (type (unsigned-byte 32) m side v))
  (let* ((i (+ m m side)) (kind (aref *dec-cx-a-kind* i)) (x (dec-cx-strip v))
         (at (+ (* (aref *dec-cx-a-words* i) *dec-cx-word*) (aref *dec-cx-a-bytes* i))))
    (declare (type (unsigned-byte 32) i x) (type (unsigned-byte 8) kind) (type (signed-byte 64) at))
    (case kind
      (1 (and (= (dv-op x) (dop load)) (= (dv-width x) (* 8 *dec-cx-word*))
              (let ((r (dec-cx-base (dv-a x))))
                (declare (type (unsigned-byte 32) r))
                (dec-cx-bind r (- *dec-cx-off* at)))))
      (2 (and (= (dv-width x) (* 8 *dec-cx-word*))
              (let ((r (dec-cx-base x))) (declare (type (unsigned-byte 32) r)) (dec-cx-bind r (- *dec-cx-off* at)))))
      (3 (dec-cx-rest-p (aref *dec-cx-m-shape* m) x))
      (otherwise nil))))

(declaim (type (unsigned-byte 32) *dec-cx-test* *dec-cx-then* *dec-cx-else*))
(defparameter *dec-cx-test* 0 "DEC-CX-CHOICE's answer: the condition, the value where it is not 0, the other")
(defparameter *dec-cx-then* 0)
(defparameter *dec-cx-else* 0)

(defun dec-cx-choice (v)
  "is V one of two values by a condition: a select, or a phi after an if with one side or two?"
  (declare (type (unsigned-byte 32) v))
  (cond
    ((= (dv-op v) (dop select)) (setq *dec-cx-test* (dv-a v) *dec-cx-then* (dv-b v) *dec-cx-else* (dv-c v)) t)
    ((and (= (dv-op v) (dop phi)) (= (dec-nargs v) 2) (/= (dv-block v) 0) (= (db-npreds (dv-block v)) 2))
     (let* ((j (dv-block v)) (p (de-from (db-preds j))) (q (de-from (1+ (db-preds j))))
            (pp (if (= (db-npreds p) 1) (de-from (db-preds p)) 0))
            (qq (if (= (db-npreds q) 1) (de-from (db-preds q)) 0))
            (h (cond ((and (/= pp 0) (or (= pp qq) (= pp q))) pp) ((and (/= qq 0) (= qq p)) p) (t 0))))
       (declare (type (unsigned-byte 32) j p q pp qq h))
       (if (or (= h 0) (/= (db-end h) +dec-end-if+) (= (db-s0 h) (db-s1 h)))
           nil
           ;; the side through P is the one taken where the condition is not 0?
           (let ((first (= (db-s0 h) (if (= p h) j p))))
             (setq *dec-cx-test* (db-cond h) *dec-cx-then* (dec-arg v (if first 0 1))
                   *dec-cx-else* (dec-arg v (if first 1 0)))
             t))))
    (t nil)))

(defun dec-cx-inverse (x)
  "the odd X's inverse modulo 2^64, by Newton's steps"
  (declare (type (unsigned-byte 64) x))
  (let ((y x))
    (declare (type (unsigned-byte 64) y))
    (dotimes (k 5) (setq y (wrap 64 (* y (wrap 64 (- 2 (wrap 64 (* x y))))))))
    y))

(defun dec-cx-elems (v)
  "the difference that V divides exactly by an element's size, in *DEC-CX-ELEM* -> the subtraction, 0: none"
  (declare (type (unsigned-byte 32) v))
  (let ((x (dec-cx-strip v)) (shift 0) (odd 1) (w (dv-width v)) (any nil))
    (declare (type (unsigned-byte 32) x shift) (type (unsigned-byte 64) odd) (type (unsigned-byte 8) w))
    ;; times the inverse of the size's odd part, before or after the shift
    (dotimes (k 3)
      (let ((op (dv-op x)))
        (declare (type (unsigned-byte 8) op))
        (cond ((and (= op (dop mul)) (dec-const-p (dv-b x)) (logtest (dv-imm (dv-b x)) 1) (= odd 1))
               (setq odd (wrap 64 (dec-cx-inverse (dv-imm (dv-b x)))) any t x (dec-cx-strip (dv-a x)))
               (when (<= w 32) (setq odd (logand odd #xFFFFFFFF))))
              ((and (or (= op (dop sar)) (= op (dop shr))) (dec-const-p (dv-b x)) (< (dv-imm (dv-b x)) 16) (= shift 0))
               (setq shift (wrap 8 (dv-imm (dv-b x))) any t x (dec-cx-strip (dv-a x))))
              ((and (or (= op (dop sdiv)) (= op (dop udiv))) (dec-const-p (dv-b x)) (not any) (/= (dv-imm (dv-b x)) 0))
               (setq odd (dv-imm (dv-b x)) any t x (dec-cx-strip (dv-a x))))
              (t (return)))))
    (if (and any (= (dv-op x) (dop sub)) (< odd 65536))
        (progn (setq *dec-cx-elem* (wrap 32 (ash odd shift))) x)
        0)))

(defun dec-cx-dropped-p (row m)
  "is the virtual call ROW (CXC-) made only where the count of the method M, one less, was its last? -> the block whose
   end tests it, 0: no"
  (declare (type (unsigned-byte 32) row m))
  (let* ((b (dv-block (cxc-value row))) (found 0) (last (aref *dec-cx-m-last* m))
         (at (+ (dec-cx-s32 (cxc-off row)) (* (aref *dec-cx-a-words* (* 2 m)) *dec-cx-word*)
                 (aref *dec-cx-a-bytes* (* 2 m)))))
    (declare (type (unsigned-byte 32) b found) (type (unsigned-byte 8) last) (type (signed-byte 64) at))
    (dotimes (up 4)
      (when (or (= b 0) (/= (db-npreds b) 1)) (return))
      (let* ((p (de-from (db-preds b))) (c (if (= (db-end p) +dec-end-if+) (dec-cx-strip (db-cond p)) 0)))
        (declare (type (unsigned-byte 32) p c))
        (when (/= c 0)
          (let ((x c) (k 0) (equal (= b (db-s1 p)))) ; of a bare value: 0 on the other side
            (declare (type (unsigned-byte 32) x) (type (signed-byte 64) k))
            (when (= (dv-op x) (dop lnot)) (setq x (dec-cx-strip (dv-a x)) equal (not equal)))
            (when (and (or (= (dv-op x) (dop eq)) (= (dv-op x) (dop ne))) (dec-const-p (dv-b x)))
              (when (= (dv-op x) (dop eq)) (setq equal (not equal)))
              (setq k (dec-signed (dv-b x)) x (dec-cx-strip (dv-a x))))
            (when equal
              ;; X is K here. It may be the count before, the count after, or what an instruction or a helper that
              ;; changes the count at once gives back, either of them
              (setq x (dec-cx-base x))
              (let ((off *dec-cx-off*) (hit nil))
                (declare (type (signed-byte 64) off))
                (if (= (dv-op x) (dop load))
                    (let ((r (dec-cx-base (dv-a x))))
                      (declare (type (unsigned-byte 32) r))
                      (setq hit (and (= *dec-cx-off* at) (dec-cx-same-p r (cxc-root row)) (= (- k off) last)
                                     (<= (dv-width x) (* 8 *dec-cx-word*)))))
                    (when (and (or (= (dv-op x) (dop call)) (= (dv-op x) (dop opaque))) (= off 0)
                               (or (= k last) (= k (- last 1))))
                      (dotimes (i (dec-nargs x))
                        (let ((r (dec-cx-base (dec-arg x i))))
                          (declare (type (unsigned-byte 32) r))
                          (when (and (= *dec-cx-off* at) (dec-cx-same-p r (cxc-root row))) (setq hit t))))))
                (when hit (setq found p) (return))))))
        (setq b p)))
    found))

(defun dec-cx-fold-note (v m neg block score)
  (declare (type (unsigned-byte 32) v m block) (type (unsigned-byte 8) neg) (type (unsigned-byte 16) score))
  (let ((z (cxz-alloc)))
    (declare (type (unsigned-byte 32) z))
    (when (/= z 0)
      (setf (cxz-value z) v (cxz-shape z) (aref *dec-cx-m-shape* m) (cxz-method z) (dec-cx-method-text m)
            (cxz-root z) *dec-cx-obj* (cxz-off z) (wrap 32 *dec-cx-obj-off*) (cxz-neg z) neg
            (cxz-weak z) (aref *dec-cx-m-weak* m) (cxz-elem z) *dec-cx-elem* (cxz-block z) block (cxz-score z) score
            (aref *dec-cx-fold-at* v) z)))
  nil)

(defun dec-cx-shape (v)
  "V as a method of a library class, the first row that it fits"
  (declare (type (unsigned-byte 32) v))
  (let* ((op (dv-op v)) (row (dec-cxx-vcall v)) (choice (dec-cx-choice v))
         (equal (or (= op (dop eq)) (= op (dop ne)))) (sub 0) (elem 0))
    (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) row sub elem))
    (when (or (= op (dop sar)) (= op (dop shr)) (= op (dop sdiv)) (= op (dop udiv)) (= op (dop mul)))
      (setq *dec-cx-elem* 0 sub (dec-cx-elems v) elem *dec-cx-elem*))
    (dotimes (m +dec-cx-nmethods+)
      (let ((kind (aref *dec-cx-m-kind* m)) (s (aref *dec-cx-m-shape* m)))
        (declare (type (unsigned-byte 8) kind s))
        (setq *dec-cx-obj* 0 *dec-cx-obj-off* 0 *dec-cx-elem* 0 *dec-cx-neg* 0)
        (case kind
          (1 (when (and (= (dv-width v) 1) (dec-cx-flag-p s v)) (dec-cx-fold-note v m *dec-cx-neg* 0 700) (return)))
          (2 (when (and choice (dec-cx-flag-p s *dec-cx-test*))
               (let ((a (if (= *dec-cx-neg* 0) *dec-cx-then* *dec-cx-else*))
                    (b (if (= *dec-cx-neg* 0) *dec-cx-else* *dec-cx-then*)))
                 (declare (type (unsigned-byte 32) a b))
                 (when (and (dec-cx-atom-p m 0 a) (dec-cx-atom-p m 1 b)) (dec-cx-fold-note v m 0 0 950) (return)))))
          (3 (when (and (/= sub 0) (dec-cx-atom-p m 0 (dv-a sub)) (dec-cx-atom-p m 1 (dv-b sub)))
               (setq *dec-cx-elem* elem)
               ;; the shift alone was taken for it
               (when (= op (dop mul)) (setf (aref *dec-cx-fold-at* (dec-cx-strip (dv-a v))) 0))
               (dec-cx-fold-note v m 0 0 700)
               (return)))
          (4 (when equal
               (let ((hit (and (dec-cx-atom-p m 0 (dv-a v)) (dec-cx-atom-p m 1 (dv-b v)))))
                 (unless hit
                   (setq *dec-cx-obj* 0 hit (and (dec-cx-atom-p m 0 (dv-b v)) (dec-cx-atom-p m 1 (dv-a v)))))
                 (when hit (dec-cx-fold-note v m (if (= op (dop ne)) 1 0) 0 750) (return)))))
          (otherwise
           (when (and (/= row 0) (= (cxc-slot row) (aref *dec-cx-m-slot* m)))
             (let ((p (dec-cx-dropped-p row m)))
               (declare (type (unsigned-byte 32) p))
               (when (/= p 0)
                 (setq *dec-cx-obj* (cxc-root row) *dec-cx-obj-off* (dec-cx-s32 (cxc-off row)))
                 (dec-cx-fold-note v m 0 p 900)
                 (return))))))))
    nil))

(defun dec-cx-support ()
  "a weak shape stays only beside a strong one of the same row and object"
  (loop for z of-type (unsigned-byte 32) from 1 to (cxz-count)
        do (when (= (cxz-weak z) 1)
             (let ((with nil))
               (loop for y of-type (unsigned-byte 32) from 1 to (cxz-count)
                     do (when (and (= (cxz-weak y) 0) (= (cxz-shape y) (cxz-shape z)) (= (cxz-off y) (cxz-off z))
                                   (dec-cx-same-p (cxz-root y) (cxz-root z)))
                          (setq with t)
                          (return)))
               (unless with (setf (aref *dec-cx-fold-at* (cxz-value z)) 0 (cxz-score z) 0)))))
  nil)

(defmacro dec-cxx-fold (v) "the row (CXZ-) of the value V that is an inlined method, 0: it is none"
  `(aref *dec-cx-fold-at* ,v))

(defun dec-cxx (f)
  "the current function, of index F: its virtual calls, the library shapes in it, its landing pads; before
   DEC-CXX-PROGRAM has run also what it tells of classes"
  (declare (type (unsigned-byte 32) f))
  (cxc-reset) (cxz-reset)
  (loop for v of-type (unsigned-byte 32) from 1 to (dv-count)
        do (setf (aref *dec-cx-vcall-at* v) 0 (aref *dec-cx-fold-at* v) 0))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (= (db-npreds b) 0) (/= (dec-cx-pad-find (wrap 64 (+ (df-addr f) (db-pc b)))) +dec-cx-none+))
             (setf (db-flags b) (logior (db-flags b) +dec-block-pad+))))
  (when (/= *dec-cx-word* 0)
    ;; the calls first: a shape may be of one
    (dotimes (walk 2)
      (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
            do (let ((v (db-first b)))
                 (declare (type (unsigned-byte 32) v))
                 (loop (when (= v 0) (return))
                       (if (= walk 0)
                           (when (= (dv-op v) (dop call)) (dec-cx-vcall-note f v))
                           (dec-cx-shape v))
                       (setq v (dv-next v))))))
    (dec-cx-support))
  (when (and (= *dec-cx-solved* 0) (not (logtest (cxf-flags f) +dec-cx-walked+))) (dec-cx-collect f))
  nil)

;;; ---- library functions ---------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dec-cx-hook-type (type)
    "the form of the DT- type of a hook's formal TYPE (hook.lisp); sizes of pointers are the model's"
    (ecase type
      (:void '(dec-cx-prim +dec-ty-void+ 0)) (:bool '(dec-cx-prim +dec-ty-bool+ 1))
      (:f32 '(dec-cx-prim +dec-ty-float+ 4)) (:f64 '(dec-cx-prim +dec-ty-float+ 8))
      (:addr '(dec-cx-prim +dec-ty-ptr+ *dec-cx-lib-word*))
      (:usize '(dec-cx-prim +dec-ty-uint+ *dec-cx-lib-word*)) (:isize '(dec-cx-prim +dec-ty-int+ *dec-cx-lib-word*))
      ((:u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64)
       `(dec-cx-prim ,(if (core::hook-signed-p type) '+dec-ty-int+ '+dec-ty-uint+)
                     ,(floor (core::hook-int-bits type) 8)))))

  (defun dec-cx-proto-form (args ret)
    "the form that makes the function type of a declaration's :args and :ret"
    `(let ((ty (dt-alloc)) (prev 0))
       (declare (type (unsigned-byte 32) ty prev))
       (when (/= ty 0)
         (setf (dt-kind ty) +dec-ty-func+ (dt-size ty) 0 (dt-elem ty) ,(dec-cx-hook-type ret) (dt-len ty) ,(length args)
               (dt-fields ty) 0 (dt-base ty) 0 (dt-name ty) 0 (dt-flags ty) 0)
         ,@(loop for (name type) in args for k from 0
                 collect `(setq prev (dec-cx-param ty prev ,k ,(dec-cx-hook-type type)
                                                   (dec-text ,(string-downcase (symbol-name name)))))))
       ty)))

(declaim (type (unsigned-byte 8) *dec-cx-lib-word*))
(defparameter *dec-cx-lib-word* 4 "a pointer's bytes in the prototypes of the library being matched")

(defun dec-cx-param (ty prev k type name)
  "parameter K, TYPE NAME, of the function type TY, after PREV -> it"
  (declare (type (unsigned-byte 32) ty prev k type name))
  (let ((m (dm-alloc)))
    (declare (type (unsigned-byte 32) m))
    (when (/= m 0)
      (setf (dm-offset m) k (dm-type m) type (dm-name m) name (dm-next m) 0 (dm-score m) 1000)
      (if (= prev 0) (setf (dt-fields ty) m) (setf (dm-next prev) m)))
    m))

(defun dec-cx-library (addr name words bits)
  "the code at ADDR matched WORDS words, of which BITS bits are given, of the library function NAME. The longest match
   of a function names it; two names of one length leave it a guess -> the function when it is newly named so, else 0"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) name words bits))
  (let ((f (dec-cx-func-at addr)))
    (declare (type (unsigned-byte 32) f))
    (cond ((or (= f 0) (< words (cxf-matched f))) 0)
          ;; a name that the program's symbols give is not touched
          ((and (logtest (df-flags f) +dec-func-named+) (= (cxf-matched f) 0)) 0)
          ((and (= words (cxf-matched f)) (/= name (df-name f)))
           (setf (df-flags f) (logand (df-flags f) (- #xFFFFFFFF +dec-func-named+)) (df-score f) 500)
           0)
          ((= words (cxf-matched f)) 0)
          (t (setf (cxf-matched f) words (df-name f) name (df-score f) (if (>= bits 64) 1000 600)
                   (df-flags f) (logior (logand (df-flags f) (- #xFFFFFFFF +dec-func-named+)) +dec-func-library+
                                        (if (>= bits 64) +dec-func-named+ 0)))
             f))))

(defmacro define-dec-library (name &key signatures abi (word-bytes 4) (max-hits 4096))
  "(NAME-MATCH) -> how many functions of the program were found to be a library's. SIGNATURES: the name of the list that
   the platform's hook form keeps its patterns in, ((\"NAME\" WORDS . _) ...), newest first, WORDS as sigmatch.lisp has
   them; or a literal list of such. The prototypes and the fixed addresses (:via :address) come from the hooks declared
   for ABI (hook.lisp, a keyword)"
  (let* ((sigs (reverse (if (symbolp signatures) (symbol-value signatures) signatures)))
         (decls (and abi (hook-decls-of abi)))
         (fixed (remove-if-not (lambda (d) (and (eq (getf (second d) :via) :address) (integerp (getf (second d) :at))))
                                decls))
         (names (remove-duplicates (append (mapcar #'first sigs) (mapcar #'first fixed)) :test #'string=))
         (sym (lambda (s) (intern (format nil "~A-~A" name s) (symbol-package name))))
         (rd (funcall sym "READ")) (sig (funcall sym "SIG")) (named (funcall sym "NAMED"))
         (star (lambda (s) (intern (format nil "*~A-~A*" sig s) (symbol-package name)))))
    (flet ((index (n) (position n names :test #'string=)))
      `(progn
         (defmacro ,rd (addr) (list 'dec-image-read ,(* 8 word-bytes) addr))
         ,@(when sigs
             `((defsigmatch ,sig ,rd ,word-bytes ,max-hits ,@(mapcar #'second sigs))))
         (defun ,named (addr k words bits)
           "the function at ADDR is name K of the library -> 1, 0: it has a better name"
           (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) k words bits))
           (let ((f (dec-cx-library addr (case k ,@(loop for n in names for k from 0
                                                  collect `(,k (dec-text ,n))) (otherwise 0))
                                    words bits)))
             (declare (type (unsigned-byte 32) f))
             (if (= f 0)
                 0
                 (progn
                   (case k
                     ,@(loop for n in names for k from 0
                             for d = (second (find n decls :key #'first :test #'string=))
                             when (and d (getf d :ret))
                               collect `(,k (setf (df-type f) ,(dec-cx-proto-form (getf d :args) (getf d :ret)))
                                            ,@(when (getf d :variadic)
                                                '((setf (df-flags f) (logior (df-flags f) +dec-func-variadic+))))))
                     (otherwise nil))
                   1))))
         (defun ,(funcall sym "MATCH") ()
           "the library's functions in the program's code -> how many were named"
           (let ((n 0))
             (declare (type (unsigned-byte 32) n))
             (setq *dec-cx-lib-word* ,(if abi
                                          (floor (or (abi abi :word-bits) 32) 8)
                                          '(if (= *dec-cx-word* 0) 4 *dec-cx-word*)))
             ,@(loop for d in fixed collect `(setq n (+ n (,named ,(getf (second d) :at) ,(index (first d)) 1 64))))
             ,@(when sigs
                 `((loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
                         do (when (and (logtest (dg-flags g) +dec-seg-exec+)
                                       (not (logtest (dg-flags g) +dec-seg-zero+)))
                              (,(funcall sym "SIG-SCAN") (dg-addr g) (dg-size g) 0)
                              (dotimes (h ,(funcall star "HITS"))
                                (let ((a (aref ,(funcall star "HIT-ADDR") h)))
                                  (declare (type (unsigned-byte 64) a))
                                  (setq n (+ n (case (aref ,(funcall star "HIT-PAT") h)
                                                 ,@(loop for s in sigs for p from 0
                                                         collect `(,p (,named a ,(index (first s)) ,(length (second s))
                                                                              ,(loop for w in (second s)
                                                                                     sum (logcount (second w))))))
                                                 (otherwise 0))))))))))
             n))))))
