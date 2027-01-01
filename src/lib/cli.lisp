;;;; cli.lisp - CLI images (ECMA-335 Partition II): the COR20 header, the metadata, signatures, method bodies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A managed PE image ([ECMA-335] II.25) as it lies in guest memory once its sections are mapped. Everything the
;;;; standard gives as a layout is data here: the tables' columns are *CLI-TABLES* (II.22), the coded indexes
;;;; *CLI-CODED* (II.24.2.6), the two headers guest structs. The readers, the rows' sizes, the check of every index and
;;;; the tests' writer (tests/os/win32/cliasm.lisp) are all made from them.
;;;;
;;;; (cli-parse base size dir ix) reads the image of SIZE bytes at BASE whose COR20 header is at the RVA DIR, checks it
;;;; and writes an index of it at IX (+CLI-IX-SIZE+ bytes, below 4 GiB) -> FMT-OK, or a negative fmt code after the
;;;; reason is said by name. The check is whole: each stream lies in the metadata, each table in its stream, each index
;;;; of each row names a row that exists and each heap offset a byte of its heap. What reads the rows later needs no
;;;; check of its own.
;;;;
;;;;   (cli-rows ix T)            the rows of the table T (a name of *CLI-TABLES*, unquoted)
;;;;   (cli-ref ix T C row)       the column C of a row (from 1); a row the table does not have is 0
;;;;   (cli-tag CODED v)          the table a coded index V names, its number; (cli-row CODED v) the row
;;;;   (cli-token CODED v)        the coded index V as a metadata token (II.22: the table in the top byte)
;;;;   (cli-string ix off)        the address of a #Strings string: UTF-8, NUL-ended
;;;;   (cli-blob ix off)          the address of a blob's bytes, their count in *CLI-LEN*
;;;;   (cli-find ix T C value)    the first row whose column C is VALUE, 0 none
;;;;   (cli-range-end ix T C M r) one past the last place of the run in the table M that row R of T owns (FieldList ...)
;;;;   (cli-member ix M k)        the row of M that the place K of a run names
;;;;   (cli-body ix rva)          a method body: *CLI-CODE* and the words after it
;;;;   (cli-eh-copy dst)          its exception clauses, all in the fat form (24 bytes each)
;;;;
;;;; A signature is read with a cursor: (cli-sig-open at len), then CLI-SIG-BYTE, CLI-SIG-U, CLI-SIG-S, CLI-SIG-U32; a
;;;; read past the end gives 0 and sets *CLI-BAD*. CLI-SIG-SKIP passes one type.
;;;;
;;;; Addresses are 32 bits: a machine maps its images below 4 GiB.
;;;;
;;;; Refused by name: a table above 2Ch (the debug tables of a Portable PDB), heap sizes with a bit II.24.2.6 does not
;;;; have (40h of a #- stream: more data follows the row counts), a method section of a kind other than EH.

(in-package :lib)

;;; ---- the headers ----------------------------------------------------------------------------------

;; II.25.3.3, the CLI header
(define-guest-struct cor20 (:order :le)
  (cb u32) (major u16) (minor u16) (metadata-rva u32) (metadata-size u32) (flags u32) (entry u32)
  (resources-rva u32) (resources-size u32) (strongname-rva u32) (strongname-size u32)
  (codeman-rva u32) (codeman-size u32) (vtfixups-rva u32) (vtfixups-size u32)
  (eatjumps-rva u32) (eatjumps-size u32) (native-rva u32) (native-size u32))

;; II.25.3.3.1, the runtime flags (NATIVE_ENTRYPOINT: the entry is an RVA, no token; 32BITPREFERRED: [WINESRC] include/winnt.h)
(defconstant +cor-ilonly+ 1)
(defconstant +cor-32bit-required+ 2)
(defconstant +cor-native-entry+ #x10)
(defconstant +cor-32bit-preferred+ #x20000)

;; II.25.3.3.3, a row of the VTable fixups, and its types ([WINESRC] include/winnt.h, COR_VTABLE_*)
(define-guest-struct vtfixup (:order :le) (rva u32) (count u16) (type u16))
(defconstant +vtf-32bit+ 1)
(defconstant +vtf-64bit+ 2)
(defconstant +vtf-from-unmanaged+ 4)
(defconstant +vtf-most-derived+ #x10)

(defconstant +cli-magic+ #x424A5342 "II.24.2.1: BSJB")

;;; ---- the tables (II.22) ----------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; a column: (NAME :u16 | :u32 | :str | :guid | :blob | (:idx TABLE) | (:list TABLE) | (:coded NAME)); a :list column
  ;; is the first row of a run that the next row's ends, so it may be one past the last row (II.22.37)
  (defparameter *cli-tables*
    '((#x00 module (generation :u16) (name :str) (mvid :guid) (encid :guid) (encbaseid :guid))
      (#x01 typeref (scope (:coded resolution-scope)) (name :str) (namespace :str))
      (#x02 typedef (flags :u32) (name :str) (namespace :str) (extends (:coded typedef-or-ref))
       (fields (:list field)) (methods (:list methoddef)))
      (#x03 fieldptr (field (:idx field)))
      (#x04 field (flags :u16) (name :str) (signature :blob))
      (#x05 methodptr (method (:idx methoddef)))
      (#x06 methoddef (rva :u32) (implflags :u16) (flags :u16) (name :str) (signature :blob) (params (:list param)))
      (#x07 paramptr (param (:idx param)))
      (#x08 param (flags :u16) (sequence :u16) (name :str))
      (#x09 interfaceimpl (class (:idx typedef)) (interface (:coded typedef-or-ref)))
      (#x0A memberref (class (:coded memberref-parent)) (name :str) (signature :blob))
      (#x0B constant (type :u16) (parent (:coded has-constant)) (value :blob))
      (#x0C customattribute (parent (:coded has-custom-attribute)) (type (:coded custom-attribute-type)) (value :blob))
      (#x0D fieldmarshal (parent (:coded has-field-marshal)) (native :blob))
      (#x0E declsecurity (action :u16) (parent (:coded has-decl-security)) (permissions :blob))
      (#x0F classlayout (packing :u16) (size :u32) (parent (:idx typedef)))
      (#x10 fieldlayout (offset :u32) (field (:idx field)))
      (#x11 standalonesig (signature :blob))
      (#x12 eventmap (parent (:idx typedef)) (events (:list event)))
      (#x13 eventptr (event (:idx event)))
      (#x14 event (flags :u16) (name :str) (type (:coded typedef-or-ref)))
      (#x15 propertymap (parent (:idx typedef)) (properties (:list property)))
      (#x16 propertyptr (property (:idx property)))
      (#x17 property (flags :u16) (name :str) (type :blob))
      (#x18 methodsemantics (semantics :u16) (method (:idx methoddef)) (association (:coded has-semantics)))
      (#x19 methodimpl (class (:idx typedef)) (body (:coded methoddef-or-ref)) (declaration (:coded methoddef-or-ref)))
      (#x1A moduleref (name :str))
      (#x1B typespec (signature :blob))
      (#x1C implmap (flags :u16) (member (:coded member-forwarded)) (name :str) (scope (:idx moduleref)))
      (#x1D fieldrva (rva :u32) (field (:idx field)))
      (#x1E enclog (token :u32) (function :u32))
      (#x1F encmap (token :u32))
      (#x20 assembly (hash :u32) (major :u16) (minor :u16) (build :u16) (revision :u16) (flags :u32) (key :blob)
       (name :str) (culture :str))
      (#x21 assemblyprocessor (processor :u32))
      (#x22 assemblyos (platform :u32) (major :u32) (minor :u32))
      (#x23 assemblyref (major :u16) (minor :u16) (build :u16) (revision :u16) (flags :u32) (key :blob) (name :str)
       (culture :str) (hash :blob))
      (#x24 assemblyrefprocessor (processor :u32) (assembly (:idx assemblyref)))
      (#x25 assemblyrefos (platform :u32) (major :u32) (minor :u32) (assembly (:idx assemblyref)))
      (#x26 file (flags :u32) (name :str) (hash :blob))
      (#x27 exportedtype (flags :u32) (typedef :u32) (name :str) (namespace :str) (implementation (:coded implementation)))
      (#x28 manifestresource (offset :u32) (flags :u32) (name :str) (implementation (:coded implementation)))
      (#x29 nestedclass (nested (:idx typedef)) (enclosing (:idx typedef)))
      (#x2A genericparam (number :u16) (flags :u16) (owner (:coded type-or-methoddef)) (name :str))
      (#x2B methodspec (method (:coded methoddef-or-ref)) (instantiation :blob))
      (#x2C genericparamconstraint (owner (:idx genericparam)) (constraint (:coded typedef-or-ref))))
    "(NUMBER NAME COLUMN...): the metadata tables, II.22; the pointer tables 03h 05h 07h 13h 16h are those of #-")

  ;; (NAME TAG-BITS TABLE...): II.24.2.6; nil, a tag not used
  (defparameter *cli-coded*
    '((typedef-or-ref 2 typedef typeref typespec)
      (has-constant 2 field param property)
      (has-custom-attribute 5 methoddef field typeref typedef param interfaceimpl memberref module declsecurity
       property event standalonesig moduleref typespec assembly assemblyref file exportedtype manifestresource
       genericparam genericparamconstraint methodspec)
      (has-field-marshal 1 field param)
      (has-decl-security 2 typedef methoddef assembly)
      (memberref-parent 3 typedef typeref moduleref methoddef typespec)
      (has-semantics 1 event property)
      (methoddef-or-ref 1 methoddef memberref)
      (member-forwarded 1 field methoddef)
      (implementation 2 file assemblyref exportedtype)
      (custom-attribute-type 3 nil nil methoddef memberref nil)
      (resolution-scope 2 module moduleref assemblyref typeref)
      (type-or-methoddef 1 typedef methoddef)))

  (defun cli-sym= (a b) (string= (symbol-name a) (symbol-name b)))

  (defun cli-table (name)
    "the row of *CLI-TABLES* of NAME (in any package)"
    (or (find name *cli-tables* :key #'second :test #'cli-sym=) (error "no metadata table ~S (src/lib/cli.lisp)" name)))

  (defun cli-table-number (name) (first (cli-table name)))

  (defun cli-coded (name)
    (or (find name *cli-coded* :key #'first :test #'cli-sym=) (error "no coded index ~S (src/lib/cli.lisp)" name)))

  (defun cli-first-column (number)
    "the place of the table NUMBER's first column in the columns of all the tables"
    (loop for tb in *cli-tables* when (< (first tb) number) sum (length (cddr tb))))

  (defun cli-column (table column)
    "the place of COLUMN of TABLE in the columns of all the tables"
    (let* ((tb (cli-table table)) (k (position column (cddr tb) :key #'first :test #'cli-sym=)))
      (unless k (error "the metadata table ~S has no column ~S" table column))
      (+ (cli-first-column (first tb)) k)))

  ;; a column's kind as the run-time check reads it: a class in the high byte, the table or the coded index in the low
  (defconstant +cli-k-u16+ #x000)
  (defconstant +cli-k-u32+ #x100)
  (defconstant +cli-k-str+ #x200)
  (defconstant +cli-k-guid+ #x300)
  (defconstant +cli-k-blob+ #x400)
  (defconstant +cli-k-idx+ #x500)
  (defconstant +cli-k-list+ #x600)
  (defconstant +cli-k-coded+ #x700)
  (defconstant +cli-tables+ #x2D "the tables II.22 describes: 00h to 2Ch")
  (defconstant +cli-no-table+ #xFF)

  (defun cli-kind (type)
    (if (consp type)
        (ecase (first type)
          (:idx (+ +cli-k-idx+ (cli-table-number (second type))))
          (:list (+ +cli-k-list+ (cli-table-number (second type))))
          (:coded (+ +cli-k-coded+ (position (second type) *cli-coded* :key #'first :test #'cli-sym=))))
        (ecase type (:u16 +cli-k-u16+) (:u32 +cli-k-u32+) (:str +cli-k-str+) (:guid +cli-k-guid+) (:blob +cli-k-blob+)))))

(defmacro define-cli-schema ()
  "the schema's run-time arrays: each column's kind, each table's first column, each coded index's tag bits and tables"
  (let* ((kinds (loop for tb in *cli-tables* append (mapcar (lambda (c) (cli-kind (second c))) (cddr tb))))
         (firsts (append (loop for tb in *cli-tables* collect (cli-first-column (first tb))) (list (length kinds))))
         (bits (mapcar #'second *cli-coded*))
         (tabs (loop for c in *cli-coded*
                     append (loop for i below 32
                                  for name = (nth i (cddr c))
                                  collect (if name (cli-table-number name) +cli-no-table+)))))
    (unless (equal (mapcar #'first *cli-tables*) (loop for i below +cli-tables+ collect i))
      (error "the metadata tables are not 0 to ~X in order" (1- +cli-tables+)))
    `(progn
       (defconstant +cli-columns+ ,(length kinds))
       (declaim (type (simple-array u16 (,(length kinds))) *cli-kinds*)
                (type (simple-array u16 (,(length firsts))) *cli-firsts*)
                (type (simple-array u8 (,(length bits))) *cli-coded-bits*)
                (type (simple-array u8 (,(length tabs))) *cli-coded-tables*))
       (defparameter *cli-kinds* (make-array ,(length kinds) :element-type 'u16 :initial-contents ',kinds))
       (defparameter *cli-firsts* (make-array ,(length firsts) :element-type 'u16 :initial-contents ',firsts))
       (defparameter *cli-coded-bits* (make-array ,(length bits) :element-type 'u8 :initial-contents ',bits))
       (defparameter *cli-coded-tables* (make-array ,(length tabs) :element-type 'u8 :initial-contents ',tabs)))))
(define-cli-schema)

;;; ---- the index ------------------------------------------------------------------------------------

(defconstant +cli-ix-base+ 0)               ; the image's address and size
(defconstant +cli-ix-isize+ 4)
(defconstant +cli-ix-cor+ 8)                ; the COR20 header's address
(defconstant +cli-ix-strings+ 12)           ; each heap's address, its size in the word after
(defconstant +cli-ix-us+ 20)
(defconstant +cli-ix-blob+ 28)
(defconstant +cli-ix-guid+ 36)
(defconstant +cli-ix-tab+ 44)               ; the table stream's address, its size in the word after
(defconstant +cli-ix-heaps+ 52)             ; HeapSizes
(defconstant +cli-ix-sorted+ 56)            ; the Sorted bits, two words
(defconstant +cli-ix-rows+ 64)              ; three words a table: the rows, the first row's address, a row's bytes
(defconstant +cli-ix-cols+ (+ +cli-ix-rows+ (* 12 +cli-tables+)))   ; a word a column: its offset, its bytes << 16
(defconstant +cli-ix-size+ (+ +cli-ix-cols+ (* 4 +cli-columns+)))

(defmacro cli-word (ix k) `(mem-read 32 (+ ,ix ,k) :le))
(defmacro cli-set-word (ix k v) `(mem-write 32 (+ ,ix ,k) ,v :le))

(defmacro cli-refuse (&rest what)
  "the image is refused for the reason WHAT (SAY's items) -> FMT-E-FORMAT"
  `(progn (say 0 "cli: image refused: " ,@what) fmt-e-format))

(defun cli-row-count (ix table)
  (declare (type u32 ix table))
  (if (< table +cli-tables+) (cli-word ix (+ +cli-ix-rows+ (* 12 table))) 0))

(defmacro cli-rows (ix table) `(cli-row-count ,ix ,(cli-table-number table)))

(defun cli-cell (ix table column row)
  "the column COLUMN (its place among all) of row ROW of the table TABLE, 0 for a row it does not have"
  (declare (type u32 ix table column row))
  (if (or (= row 0) (> row (cli-row-count ix table)))
      0
      (let* ((c (cli-word ix (+ +cli-ix-cols+ (* 4 column))))
             (a (+ (cli-word ix (+ +cli-ix-rows+ (* 12 table) 4))
                   (* (- row 1) (cli-word ix (+ +cli-ix-rows+ (* 12 table) 8)))
                   (logand c #xFFFF))))
        (if (= (ash c -16) 4) (mem-read 32 a :le) (mem-read 16 a :le)))))

(defmacro cli-ref (ix table column row)
  `(cli-cell ,ix ,(cli-table-number table) ,(cli-column table column) ,row))

(defun cli-coded-table (coded v)
  "the number of the table that the value V of the coded index CODED (its place in *CLI-CODED*) names, FFh none"
  (declare (type u32 coded v))
  (aref *cli-coded-tables* (+ (* 32 coded) (logand v (- (ash 1 (aref *cli-coded-bits* coded)) 1)))))

(defmacro cli-tag (coded v) `(cli-coded-table ,(position (cli-coded coded) *cli-coded*) ,v))
(defmacro cli-row (coded v) `(ash ,v ,(- (second (cli-coded coded)))))
(defmacro cli-token (coded v)
  (let ((g (gensym "V")))
    `(let ((,g ,v))
       (declare (type u32 ,g))
       (logior (ash (cli-tag ,coded ,g) 24) (cli-row ,coded ,g)))))
(defmacro cli-coded-of (coded table row)
  "the coded index CODED's value for row ROW of TABLE (a name)"
  (let* ((c (cli-coded coded)) (tag (position-if (lambda (b) (and b (cli-sym= table b))) (cddr c))))
    (unless tag (error "the coded index ~S has no table ~S" coded table))
    `(logior (ash ,row ,(second c)) ,tag)))

;;; ---- bytes, compressed integers (II.23.2) ---------------------------------------------------------

(declaim (type u32 *cli-at* *cli-end* *cli-len*) (type u8 *cli-bad*))
(defparameter *cli-at* 0)                   ; the cursor and its end
(defparameter *cli-end* 0)
(defparameter *cli-bad* 0)                  ; 1: a read went past the end, or an encoding II.23.2 does not have
(defparameter *cli-len* 0)                  ; the bytes of the blob CLI-BLOB found

(defun cli-sig-open (at len)
  (declare (type u32 at len))
  (setq *cli-at* at *cli-end* (wrap 32 (+ at len)) *cli-bad* 0)
  nil)

(defun cli-sig-byte ()
  (if (>= *cli-at* *cli-end*)
      (progn (setq *cli-bad* 1) 0)
      (let ((b (mem-read 8 *cli-at*)))
        (setq *cli-at* (+ *cli-at* 1))
        b)))

(defun cli-sig-peek () (if (>= *cli-at* *cli-end*) 0 (mem-read 8 *cli-at*)))

(defun cli-sig-u ()
  "a compressed unsigned integer (II.23.2): one byte, two or four, the first byte's top bits saying which"
  (let ((b (cli-sig-byte)))
    (declare (type u32 b))
    (cond ((< b #x80) b)
          ((< b #xC0) (logior (ash (logand b #x3F) 8) (cli-sig-byte)))
          ((< b #xE0)
           (let* ((b1 (cli-sig-byte)) (b2 (cli-sig-byte)) (b3 (cli-sig-byte)))
             (declare (type u32 b1 b2 b3))
             (logior (ash (logand b #x1F) 24) (ash b1 16) (ash b2 8) b3)))
          (t (setq *cli-bad* 1) 0))))

(defun cli-sig-s ()
  "a compressed signed integer (II.23.2: rotated left by one in 7, 14 or 29 bits) -> it, sign-extended to 32 bits"
  (let* ((p *cli-at*) (v (cli-sig-u)) (n (- *cli-at* p)) (bits (cond ((<= n 1) 7) ((= n 2) 14) (t 29))))
    (declare (type u32 p v n bits))
    (if (= (logand v 1) 0)
        (ash v -1)
        (wrap 32 (- (ash v -1) (ash 1 (- bits 1)))))))

(defun cli-sig-u32 ()
  "four bytes, little-endian: a type record's address after ELEMENT_TYPE_INTERNAL"
  (let* ((a (cli-sig-byte)) (b (cli-sig-byte)) (c (cli-sig-byte)) (d (cli-sig-byte)))
    (declare (type u32 a b c d))
    (logior a (ash b 8) (ash c 16) (ash d 24))))

;; II.23.1.16, the element types. ISA.CIL (state.lisp) exports the same names for the types a record has as its kind, and
;; a package may use both: only the five that no record has (+ET-CMOD-REQD+ ... +ET-PINNED+) are exported here
(defconstant +et-end+ 0)
(defconstant +et-void+ 1)
(defconstant +et-boolean+ 2)
(defconstant +et-char+ 3)
(defconstant +et-i1+ 4)
(defconstant +et-u1+ 5)
(defconstant +et-i2+ 6)
(defconstant +et-u2+ 7)
(defconstant +et-i4+ 8)
(defconstant +et-u4+ 9)
(defconstant +et-i8+ 10)
(defconstant +et-u8+ 11)
(defconstant +et-r4+ 12)
(defconstant +et-r8+ 13)
(defconstant +et-string+ 14)
(defconstant +et-ptr+ 15)
(defconstant +et-byref+ 16)
(defconstant +et-valuetype+ 17)
(defconstant +et-class+ 18)
(defconstant +et-var+ 19)
(defconstant +et-array+ 20)
(defconstant +et-genericinst+ 21)
(defconstant +et-typedbyref+ 22)
(defconstant +et-i+ 24)
(defconstant +et-u+ 25)
(defconstant +et-fnptr+ 27)
(defconstant +et-object+ 28)
(defconstant +et-szarray+ 29)
(defconstant +et-mvar+ 30)
(defconstant +et-cmod-reqd+ 31)
(defconstant +et-cmod-opt+ 32)
(defconstant +et-internal+ 33)
(defconstant +et-sentinel+ 65)
(defconstant +et-pinned+ 69)

;; II.23.2.1 to 23.2.3, 23.2.15: a signature's first byte
(defconstant +sig-conv+ 15)
(defconstant +sig-default+ 0)
(defconstant +sig-c+ 1)
(defconstant +sig-stdcall+ 2)
(defconstant +sig-thiscall+ 3)
(defconstant +sig-fastcall+ 4)
(defconstant +sig-vararg+ 5)
(defconstant +sig-field+ 6)
(defconstant +sig-local+ 7)
(defconstant +sig-property+ 8)
(defconstant +sig-unmanaged+ 9 "the convention is in the return type's modifiers (CoreCLR corhdr.h, IMAGE_CEE_CS_CALLCONV_UNMANAGED)")
(defconstant +sig-methodspec+ 10)
(defconstant +sig-generic+ #x10)
(defconstant +sig-hasthis+ #x20)
(defconstant +sig-explicitthis+ #x40)

(defun cli-sig-skip-method ()
  "pass a MethodDefSig, MethodRefSig or StandAloneMethodSig (II.23.2.1 to 23.2.3) at the cursor"
  (let ((conv (cli-sig-byte)))
    (when (/= (logand conv +sig-generic+) 0) (cli-sig-u))
    (let ((n (cli-sig-u)) (i 0))
      (declare (type u32 n i))
      (cli-sig-skip)
      (loop while (and (< i n) (= *cli-bad* 0))
            do (when (= (cli-sig-peek) +et-sentinel+) (cli-sig-byte))
               (cli-sig-skip)
               (setq i (+ i 1))))
    nil))

(defun cli-sig-skip ()
  "pass the Type, Param, RetType or Field (II.23.2.12, 23.2.10, 23.2.11) at the cursor, its custom modifiers too"
  (let ((e (cli-sig-byte)))
    (declare (type u32 e))
    (cond ((or (= e +et-ptr+) (= e +et-byref+) (= e +et-szarray+) (= e +et-pinned+)) (cli-sig-skip))
          ((or (= e +et-valuetype+) (= e +et-class+) (= e +et-var+) (= e +et-mvar+)) (cli-sig-u))
          ((or (= e +et-cmod-reqd+) (= e +et-cmod-opt+)) (cli-sig-u) (cli-sig-skip))
          ((= e +et-internal+) (cli-sig-u32))
          ((= e +et-genericinst+)
           (cli-sig-skip)
           (let ((n (cli-sig-u)) (i 0))
             (declare (type u32 n i))
             (loop while (and (< i n) (= *cli-bad* 0)) do (cli-sig-skip) (setq i (+ i 1)))))
          ((= e +et-array+)
           (cli-sig-skip)
           (cli-sig-u)                        ; II.23.2.13 ArrayShape: the rank, the sizes, the low bounds
           (let ((n (cli-sig-u)) (i 0))
             (declare (type u32 n i))
             (loop while (and (< i n) (= *cli-bad* 0)) do (cli-sig-u) (setq i (+ i 1))))
           (let ((n (cli-sig-u)) (i 0))
             (declare (type u32 n i))
             (loop while (and (< i n) (= *cli-bad* 0)) do (cli-sig-s) (setq i (+ i 1)))))
          ((= e +et-fnptr+) (cli-sig-skip-method))
          ((or (and (>= e +et-void+) (<= e +et-string+)) (= e +et-typedbyref+) (= e +et-i+) (= e +et-u+) (= e +et-object+))
           nil)
          (t (setq *cli-bad* 1)))
    nil))

;;; ---- the heaps ------------------------------------------------------------------------------------

(defun cli-string (ix off)
  "the address of the string at OFF of #Strings (II.24.2.3: offset 0 is the empty one)"
  (declare (type u32 ix off))
  (+ (cli-word ix +cli-ix-strings+) (if (< off (cli-word ix (+ +cli-ix-strings+ 4))) off 0)))

(defun cli-heap-blob (ix heap off)
  "the bytes of the blob at OFF of the heap whose words are at HEAP of the index (II.24.2.4), their count in *CLI-LEN*;
   0 and count 0 when it does not lie in the heap. The cursor is left as it was"
  (declare (type u32 ix heap off))
  (let ((start (cli-word ix heap)) (size (cli-word ix (+ heap 4))) (at *cli-at*) (end *cli-end*) (bad *cli-bad*) (r 0))
    (declare (type u32 start size at end r) (type u8 bad))
    (setq *cli-len* 0)
    (when (< off size)
      (cli-sig-open (+ start off) (- size off))
      (let ((n (cli-sig-u)))
        (declare (type u32 n))
        (when (and (= *cli-bad* 0) (<= n (- *cli-end* *cli-at*)))
          (setq r *cli-at* *cli-len* n))))
    (setq *cli-at* at *cli-end* end *cli-bad* bad)
    r))

(defun cli-blob (ix off) (declare (type u32 ix off)) (cli-heap-blob ix +cli-ix-blob+ off))

(defun cli-user-string (ix off)
  "the address of the #US entry at OFF: its compressed length, then UTF-16 and a last byte (II.24.2.4); 0 when it does
   not lie in the heap"
  (declare (type u32 ix off))
  (if (= (cli-heap-blob ix +cli-ix-us+ off) 0) 0 (+ (cli-word ix +cli-ix-us+) off)))

;;; ---- the rows -------------------------------------------------------------------------------------

(defun cli-find-row (ix table column value)
  "the first row of TABLE whose column (its place among all) is VALUE, 0 none: a binary search when the stream says that
   the table is sorted (II.22: each such table by its one owner column), else one by one"
  (declare (type u32 ix table column value))
  (let ((n (cli-row-count ix table)) (r 0))
    (declare (type u32 n r))
    (if (/= (logand (cli-word ix (+ +cli-ix-sorted+ (* 4 (ash table -5)))) (ash 1 (logand table 31))) 0)
        (let ((lo 1) (hi (+ n 1)))
          (declare (type u32 lo hi))
          (loop while (< lo hi)
                do (let ((mid (ash (+ lo hi) -1)))
                     (declare (type u32 mid))
                     (if (< (cli-cell ix table column mid) value) (setq lo (+ mid 1)) (setq hi mid))))
          (when (and (<= lo n) (= (cli-cell ix table column lo) value)) (setq r lo)))
        (let ((i 1))
          (declare (type u32 i))
          (loop while (and (<= i n) (= r 0))
                do (when (= (cli-cell ix table column i) value) (setq r i))
                   (setq i (+ i 1)))))
    r))

(defmacro cli-find (ix table column value)
  `(cli-find-row ,ix ,(cli-table-number table) ,(cli-column table column) ,value))

(defun cli-list-table (ix member)
  "the table a :list column counts in: MEMBER, or its pointer table (the one before it: 03h, 05h, 07h, 13h, 16h) where
   a #- stream has one"
  (declare (type u32 ix member))
  (if (and (or (= member 4) (= member 6) (= member 8) (= member #x14) (= member #x17))
           (/= (cli-row-count ix (- member 1)) 0))
      (- member 1)
      member))

(defun cli-list-row (ix member k)
  "the row of MEMBER that the place K of a run names: K, or what the pointer table has there"
  (declare (type u32 ix member k))
  (let ((tb (cli-list-table ix member)))
    (declare (type u32 tb))
    (if (= tb member) k (cli-cell ix tb (aref *cli-firsts* tb) k))))

(defmacro cli-member (ix member k) `(cli-list-row ,ix ,(cli-table-number member) ,k))

(defun cli-list-end (ix table column member row)
  "one past the last place of the run in the table MEMBER that ROW of TABLE begins in its :list COLUMN"
  (declare (type u32 ix table column member row))
  (if (< row (cli-row-count ix table))
      (cli-cell ix table column (+ row 1))
      (+ (cli-row-count ix (cli-list-table ix member)) 1)))

(defmacro cli-range-end (ix table column member row)
  `(cli-list-end ,ix ,(cli-table-number table) ,(cli-column table column) ,(cli-table-number member) ,row))

(defun cli-owner (ix column member row)
  "the TypeDef row whose run of COLUMN (a place among all) has the row ROW of the table MEMBER, 0 none"
  (declare (type u32 ix column member row))
  (let ((lo 1) (hi 0) (k row) (tb (cli-list-table ix member)))
    (declare (type u32 lo hi k tb))
    (when (/= tb member) (setq k (cli-find-row ix tb (aref *cli-firsts* tb) row)))
    (setq hi (+ (cli-rows ix typedef) 1))
    ;; the last row whose run begins at K or before: the runs are in order (II.22.37)
    (loop while (< lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (declare (type u32 mid))
               (if (<= (cli-cell ix 2 column mid) k) (setq lo (+ mid 1)) (setq hi mid))))
    (- lo 1)))

(defmacro cli-owner-of (ix column member row)
  "the TypeDef that owns ROW of MEMBER by its list COLUMN (FIELDS or METHODS)"
  `(cli-owner ,ix ,(cli-column 'typedef column) ,(cli-table-number member) ,row))

;;; ---- reading an image -----------------------------------------------------------------------------

(defun cli-rva (ix rva n)
  "the address of the N bytes at RVA of the image, 0 when they do not lie in it"
  (declare (type u32 ix rva n))
  (let ((size (cli-word ix +cli-ix-isize+)))
    (declare (type u32 size))
    (if (or (= rva 0) (> rva size) (> n (- size rva))) 0 (+ (cli-word ix +cli-ix-base+) rva))))

(defun cli-stream-known (name)
  "the index word of the stream whose name is at NAME, 1 for a name II.24.2.2 does not have"
  (declare (type u32 name))
  (let ((n (cstr-len name 32)))
    (cond ((and (= n 8) (bytes= name "#Strings")) +cli-ix-strings+)
          ((and (= n 3) (bytes= name "#US")) +cli-ix-us+)
          ((and (= n 5) (bytes= name "#Blob")) +cli-ix-blob+)
          ((and (= n 5) (bytes= name "#GUID")) +cli-ix-guid+)
          ((and (= n 2) (or (bytes= name "#~") (bytes= name "#-"))) +cli-ix-tab+)
          (t 1))))

(defun cli-root (ix md size)
  "the metadata root of SIZE bytes at MD and its stream headers (II.24.2.1, 24.2.2) -> a fmt code"
  (declare (type u32 ix md size))
  (let ((vlen 0) (p 0) (n 0) (r fmt-ok))
    (declare (type u32 vlen p n) (type (signed-byte 32) r))
    (cond ((or (< size 20) (/= (mem-read 32 md :le) +cli-magic+)) (cli-refuse "no BSJB metadata root"))
          (t
           (setq vlen (mem-read 32 (+ md 12) :le))
           (if (or (> vlen 255) (> (+ 20 vlen) size))
               (cli-refuse "the metadata's version string is " (udec vlen) " bytes")
               (progn
                 (setq n (mem-read 16 (+ md 18 vlen) :le) p (+ 20 vlen))
                 (dotimes (i n)
                   (when (= r fmt-ok)
                     (if (> (+ p 12) size)
                         (setq r (cli-refuse "its stream header " (udec i) " lies outside the metadata"))
                         (let* ((off (mem-read 32 (+ md p) :le)) (len (mem-read 32 (+ md p 4) :le)) (name (+ md p 8))
                                (room (min 32 (- size p 8))) (nl (cstr-len name room)) (w 0))
                           (declare (type u32 off len name room nl w))
                           (cond ((>= nl room) (setq r (cli-refuse "its stream " (udec i) " has no end of name")))
                                 ((or (> off size) (> len (- size off)))
                                  (setq r (cli-refuse "its stream " (text name nl) " lies outside the metadata")))
                                 (t (setq w (cli-stream-known name))
                                    (cond ((= w 1) (say 2 "cli: the stream " (text name nl) " is not read"))
                                          ((/= (cli-word ix w) 0)
                                           (setq r (cli-refuse "two streams are named " (text name nl))))
                                          (t (cli-set-word ix w (+ md off)) (cli-set-word ix (+ w 4) len)))))
                           ;; II.24.2.2: the name and its NUL, padded to 4 bytes
                           (setq p (+ p 8 (logand (+ nl 4) #xFFFFFFFC)))))))
                 (cond ((/= r fmt-ok) r)
                       ((= (cli-word ix +cli-ix-tab+) 0) (cli-refuse "no #~ stream"))
                       ((and (/= (cli-word ix (+ +cli-ix-strings+ 4)) 0)
                             (/= (mem-read 8 (- (+ (cli-word ix +cli-ix-strings+) (cli-word ix (+ +cli-ix-strings+ 4))) 1)) 0))
                        (cli-refuse "the #Strings heap does not end with a NUL"))
                       (t fmt-ok))))))))

(defun cli-kind-bytes (ix kind)
  "the bytes of a column of KIND in this image (II.24.2.6): an index has 4 when what it names does not fit in 2"
  (declare (type u32 ix kind))
  (let ((class (logand kind #xF00)) (k (logand kind #xFF)) (heaps (cli-word ix +cli-ix-heaps+)))
    (declare (type u32 class k heaps))
    (cond ((= class +cli-k-u16+) 2)
          ((= class +cli-k-u32+) 4)
          ((= class +cli-k-str+) (if (/= (logand heaps 1) 0) 4 2))
          ((= class +cli-k-guid+) (if (/= (logand heaps 2) 0) 4 2))
          ((= class +cli-k-blob+) (if (/= (logand heaps 4) 0) 4 2))
          ((= class +cli-k-coded+)
           (let ((most 0))
             (declare (type u32 most))
             (dotimes (i 32)
               (let ((tb (aref *cli-coded-tables* (+ (* 32 k) i))))
                 (when (/= tb +cli-no-table+) (setq most (max most (cli-row-count ix tb))))))
             (if (< most (ash 1 (- 16 (aref *cli-coded-bits* k)))) 2 4)))
          ;; a :list column counts in the pointer table where there is one
          (t (if (< (cli-row-count ix (if (= class +cli-k-list+) (cli-list-table ix k) k)) #x10000) 2 4)))))

(defun cli-layout (ix)
  "the table stream's header, the rows' counts, then each column's offset and size and each table's place (II.24.2.6)"
  (declare (type u32 ix))
  (let* ((s (cli-word ix +cli-ix-tab+)) (size (cli-word ix (+ +cli-ix-tab+ 4))) (p 24) (r fmt-ok))
    (declare (type u32 s size) (type u64 p) (type (signed-byte 32) r))
    (if (< size 24)
        (cli-refuse "its table stream is " (udec size) " bytes")
        (let ((valid-lo (mem-read 32 (+ s 8) :le)) (valid-hi (mem-read 32 (+ s 12) :le)))
          (declare (type u32 valid-lo valid-hi))
          (cli-set-word ix +cli-ix-heaps+ (mem-read 8 (+ s 6)))
          (cli-set-word ix +cli-ix-sorted+ (mem-read 32 (+ s 16) :le))
          (cli-set-word ix (+ +cli-ix-sorted+ 4) (mem-read 32 (+ s 20) :le))
          (cond
            ((>= valid-hi (ash 1 (- +cli-tables+ 32)))
             (cli-refuse "it has a metadata table above " (hex (- +cli-tables+ 1) 2) " (valid bits " (hex valid-hi 8) "h << 32)"))
            ((/= (logand (mem-read 8 (+ s 6)) #xF8) 0)
             (cli-refuse "its heap sizes are " (hex (mem-read 8 (+ s 6)) 2)))
            (t
             (dotimes (tb +cli-tables+)
               (when (/= (logand (if (< tb 32) valid-lo valid-hi) (ash 1 (logand tb 31))) 0)
                 (if (> (+ p 4) size)
                     (setq r fmt-e-format)
                     (let ((n (mem-read 32 (+ s p) :le)))
                       (declare (type u32 n))
                       ;; a token has 24 bits of row (II.22)
                       (when (> n #xFFFFFF) (setq r fmt-e-format))
                       (cli-set-word ix (+ +cli-ix-rows+ (* 12 tb)) n)
                       (setq p (+ p 4))))))
             (if (/= r fmt-ok)
                 (cli-refuse "its table row counts are out of range")
                 (progn
                   (dotimes (tb +cli-tables+)
                     (let ((off 0) (c (aref *cli-firsts* tb)) (n (cli-row-count ix tb)))
                       (declare (type u32 off c n))
                       (loop while (< c (aref *cli-firsts* (+ tb 1)))
                             do (let ((b (cli-kind-bytes ix (aref *cli-kinds* c))))
                                  (declare (type u32 b))
                                  (cli-set-word ix (+ +cli-ix-cols+ (* 4 c)) (logior off (ash b 16)))
                                  (setq off (+ off b) c (+ c 1))))
                       (when (and (= r fmt-ok) (/= n 0))
                         (if (> (+ p (* n off)) size)
                             (setq r (cli-refuse "its table " (hex tb 2) " of " (udec n) " rows lies outside the stream"))
                             (progn
                               (cli-set-word ix (+ +cli-ix-rows+ (* 12 tb) 4) (+ s (wrap 32 p)))
                               (cli-set-word ix (+ +cli-ix-rows+ (* 12 tb) 8) off)
                               (setq p (+ p (* n off))))))))
                   r))))))))

(defun cli-cell-ok (ix kind v)
  "1 when the value V of a column of KIND names something the image has"
  (declare (type u32 ix kind v))
  (let ((class (logand kind #xF00)) (k (logand kind #xFF)))
    (declare (type u32 class k))
    (cond ((= class +cli-k-str+) (if (or (= v 0) (< v (cli-word ix (+ +cli-ix-strings+ 4)))) 1 0))
          ((= class +cli-k-blob+) (if (or (= v 0) (/= (cli-blob ix v) 0)) 1 0))
          ;; II.24.2.5: a GUID's index counts 16-byte entries from 1
          ((= class +cli-k-guid+) (if (<= v (ash (cli-word ix (+ +cli-ix-guid+ 4)) -4)) 1 0))
          ((= class +cli-k-idx+) (if (<= v (cli-row-count ix k)) 1 0))
          ((= class +cli-k-list+) (if (<= v (+ (cli-row-count ix (cli-list-table ix k)) 1)) 1 0))
          ((= class +cli-k-coded+)
           (let ((tb (cli-coded-table k v)))
             (cond ((= tb +cli-no-table+) 0)
                   ((<= (ash v (- (aref *cli-coded-bits* k))) (cli-row-count ix tb)) 1)
                   (t 0))))
          (t 1))))

(defun cli-check-rows (ix)
  "every index of every row names a row or a heap byte that exists, and each list column is in order -> a fmt code"
  (declare (type u32 ix))
  (let ((r fmt-ok))
    (declare (type (signed-byte 32) r))
    (dotimes (tb +cli-tables+)
      (let ((n (cli-row-count ix tb)) (c (aref *cli-firsts* tb)))
        (declare (type u32 n c))
        (loop while (and (< c (aref *cli-firsts* (+ tb 1))) (= r fmt-ok))
              do (let ((kind (aref *cli-kinds* c)) (row 1) (prev 0))
                   (declare (type u32 kind row prev))
                   (loop while (and (<= row n) (= r fmt-ok))
                         do (let ((v (cli-cell ix tb c row)))
                              (declare (type u32 v))
                              (when (or (= (cli-cell-ok ix kind v) 0)
                                        (and (= (logand kind #xF00) +cli-k-list+) (or (= v 0) (< v prev))))
                                (setq r (cli-refuse "row " (udec row) " of its table " (hex tb 2) ", column "
                                                    (udec (- c (aref *cli-firsts* tb))) ", holds " (hex v 1))))
                              (setq prev v row (+ row 1))))
                   (setq c (+ c 1))))))
    r))

(defun cli-parse (base size dir ix)
  "the managed image (header) -> FMT-OK or a negative code, its reason said"
  (declare (type u32 base size dir ix))
  (guest-zero ix +cli-ix-size+)
  (cli-set-word ix +cli-ix-base+ base)
  (cli-set-word ix +cli-ix-isize+ size)
  (let ((cor (cli-rva ix dir (guest-sizeof cor20))))
    (declare (type u32 cor))
    (cond ((= cor 0) (cli-refuse "its CLI header at " (hex dir 1) " lies outside the image"))
          ((< (guest-ref cor20 cb cor) (guest-sizeof cor20))
           (cli-refuse "its CLI header is " (udec (guest-ref cor20 cb cor)) " bytes"))
          (t
           (cli-set-word ix +cli-ix-cor+ cor)
           (let* ((n (guest-ref cor20 metadata-size cor)) (md (cli-rva ix (guest-ref cor20 metadata-rva cor) n)) (r fmt-ok))
             (declare (type u32 n md) (type (signed-byte 32) r))
             (if (= md 0)
                 (cli-refuse "its metadata lies outside the image")
                 (progn
                   (setq r (cli-root ix md n))
                   (when (= r fmt-ok) (setq r (cli-layout ix)))
                   (when (= r fmt-ok) (setq r (cli-check-rows ix)))
                   r)))))))

;;; ---- a method body (II.25.4) ----------------------------------------------------------------------

(declaim (type u32 *cli-code* *cli-code-size* *cli-max-stack* *cli-locals* *cli-init-locals* *cli-eh-count* *cli-eh-first*
               *cli-body-end*))
(defparameter *cli-code* 0)                 ; the instructions' address and bytes
(defparameter *cli-code-size* 0)
(defparameter *cli-max-stack* 0)
(defparameter *cli-locals* 0)               ; the LocalVarSig's token, 0 none
(defparameter *cli-init-locals* 0)
(defparameter *cli-eh-count* 0)             ; the clauses of every EH section
(defparameter *cli-eh-first* 0)             ; the first section's address, 0 none
(defparameter *cli-body-end* 0)             ; the image's end, which bounds the sections

(defconstant +cli-clause+ 24 "II.25.4.6: the fat clause")

(defun cli-eh-walk (dst)
  "the EH sections from *CLI-EH-FIRST* (II.25.4.5), their clauses counted in *CLI-EH-COUNT* and, when DST is not 0,
   written there in the fat form -> a fmt code"
  (declare (type u32 dst))
  (let ((p *cli-eh-first*) (n 0) (r fmt-ok))
    (declare (type u32 p n) (type (signed-byte 32) r))
    (loop while (and (/= p 0) (= r fmt-ok))
          do (if (> (+ p 4) *cli-body-end*)
                 (setq r (cli-refuse "a method's section lies outside the image"))
                 (let* ((kind (mem-read 8 p)) (fat (logand kind #x40))
                        (bytes (if (= fat 0) (mem-read 8 (+ p 1)) (ash (mem-read 32 p :le) -8)))
                        (each (if (= fat 0) 12 +cli-clause+)) (count (if (< bytes 4) 0 (floor (- bytes 4) each))))
                   (declare (type u32 kind fat bytes each count))
                   (cond ((/= (logand kind #x3F) 1)
                          (setq r (cli-refuse "a method's section has the kind " (hex (logand kind #x3F) 2) ", not EHTable")))
                         ((or (< bytes 4) (> bytes (- *cli-body-end* p)))
                          (setq r (cli-refuse "a method's EH section is " (udec bytes) " bytes")))
                         (t
                          (when (/= dst 0)
                            (dotimes (i count)
                              (let ((c (+ p 4 (* each i))) (d (+ dst (* +cli-clause+ (+ n i)))))
                                (declare (type u32 c d))
                                (if (= fat 0)
                                    (progn           ; II.25.4.6: flags 2, try 2 + 1, handler 2 + 1, token 4
                                      (mem-write 32 d (mem-read 16 c :le) :le)
                                      (mem-write 32 (+ d 4) (mem-read 16 (+ c 2) :le) :le)
                                      (mem-write 32 (+ d 8) (mem-read 8 (+ c 4)) :le)
                                      (mem-write 32 (+ d 12) (mem-read 16 (+ c 5) :le) :le)
                                      (mem-write 32 (+ d 16) (mem-read 8 (+ c 7)) :le)
                                      (mem-write 32 (+ d 20) (mem-read 32 (+ c 8) :le) :le))
                                    (guest-move d c +cli-clause+)))))
                          (setq n (+ n count)
                                p (if (= (logand kind #x80) 0) 0 (logand (+ p bytes 3) #xFFFFFFFC))))))))
    (setq *cli-eh-count* n)
    r))

(defun cli-body (ix rva)
  "the method body at RVA (II.25.4.2, the tiny header; 25.4.3, the fat one) -> a fmt code, the words above set"
  (declare (type u32 ix rva))
  (let ((h (cli-rva ix rva 1)) (r fmt-ok) (more 0))
    (declare (type u32 h more) (type (signed-byte 32) r))
    (setq *cli-code* 0 *cli-code-size* 0 *cli-max-stack* 0 *cli-locals* 0 *cli-init-locals* 0 *cli-eh-count* 0 *cli-eh-first* 0
          *cli-body-end* (+ (cli-word ix +cli-ix-base+) (cli-word ix +cli-ix-isize+)))
    (if (= h 0)
        (cli-refuse "a method body at " (hex rva 1) " lies outside the image")
        (let ((b (mem-read 8 h)))
          (declare (type u32 b))
          (cond ((= (logand b 3) 2)
                 (setq *cli-code* (+ h 1) *cli-code-size* (ash b -2) *cli-max-stack* 8))
                ((and (= (logand b 3) 3) (/= (cli-rva ix rva 12) 0) (= (logand rva 3) 0))
                 (let ((flags (mem-read 16 h :le)))
                   (declare (type u32 flags))
                   (if (/= (ash flags -12) 3)
                       (setq r (cli-refuse "a method's fat header is " (udec (ash flags -12)) " words"))
                       (setq *cli-code* (+ h 12) *cli-code-size* (mem-read 32 (+ h 4) :le)
                             *cli-max-stack* (mem-read 16 (+ h 2) :le) *cli-locals* (mem-read 32 (+ h 8) :le)
                             *cli-init-locals* (logand (ash flags -4) 1) more (logand flags 8)))))
                (t (setq r (cli-refuse "a method body at " (hex rva 1) " has no header of II.25.4"))))
          (when (= r fmt-ok)
            (cond ((or (= *cli-code-size* 0) (> *cli-code-size* (- *cli-body-end* *cli-code*)))
                   (setq r (cli-refuse "a method's " (udec *cli-code-size*) " bytes of code do not lie in the image")))
                  ((/= more 0)
                   (setq *cli-eh-first* (logand (+ *cli-code* *cli-code-size* 3) #xFFFFFFFC))
                   (setq r (cli-eh-walk 0)))))
          r))))

(defun cli-eh-copy (dst)
  "the clauses of the body CLI-BODY read, written at DST (+CLI-CLAUSE+ bytes each, *CLI-EH-COUNT* of them)"
  (declare (type u32 dst))
  (cli-eh-walk dst)
  nil)

;;; ---- a PE32 image that is only CIL, in a 64-bit process ----------------------------------------------

(defun cli-widen-headers (f size machine)
  "the SIZE bytes of the PE32 file at F given PE32+ headers in place, when it is IL only and not pinned to 32 bits: what
   the Windows loader does with an AnyCPU image in a 64-bit process ([WINESRC] dlls/ntdll/loader.c, convert_to_pe64: the
   optional header's fields widened, AddressOfEntryPoint 0, the resource, security, relocation, debug and COM
   descriptor directories kept, the section table moved after it). Its machine word becomes MACHINE, which Windows
   leaves as it is: the loader that takes the file checks it
   -> 1 done, 0 an image of another kind (left as it is), a negative fmt code for a malformed one"
  (declare (type u32 f machine) (type u64 size))
  (if (or (< size #x40) (/= (mem-read 16 f :le) #x5A4D))
      0
      (let ((pe (mem-read 32 (+ f #x3C) :le)))
        (declare (type u32 pe))
        ;; [PECOFF]: the signature 4, the COFF header 20, the PE32 optional header 224 with its 16 directories
        (if (or (> (+ pe 24 224) size) (/= (mem-read 32 (+ f pe) :le) #x4550) (/= (mem-read 16 (+ f pe 24) :le) #x10B))
            0
            (let* ((c (+ f pe 4)) (o (+ c 20)) (nsec (mem-read 16 (+ c 2) :le)) (osize (mem-read 16 (+ c 16) :le))
                   (sec (+ o osize)) (hsize (mem-read 32 (+ o 60) :le)) (rva (mem-read 32 (+ o 96 (* 8 14)) :le)) (cor 0))
              (declare (type u32 c o nsec osize sec hsize rva cor))
              (cond
                ((or (/= osize 224) (< (mem-read 32 (+ o 92) :le) 15) (= rva 0)) 0)
                ((> (+ (- sec f) (* 40 nsec)) size) (cli-refuse "its section table lies outside the file"))
                (t
                 ;; the CLI header's place in the file: the section that has its RVA
                 (dotimes (i nsec)
                   (let* ((s (+ sec (* 40 i))) (va (mem-read 32 (+ s 12) :le)) (raw (mem-read 32 (+ s 16) :le))
                          (at (mem-read 32 (+ s 20) :le)))
                     (declare (type u32 s va raw at))
                     (when (and (>= rva va) (<= (+ (- rva va) (guest-sizeof cor20)) raw)
                                (<= (+ at (- rva va) (guest-sizeof cor20)) size))
                       (setq cor (+ f at (- rva va))))))
                 (cond
                   ((= cor 0) (cli-refuse "its CLI header lies in no section"))
                   ((or (= (logand (guest-ref cor20 flags cor) +cor-ilonly+) 0)
                        ;; 32BITREQUIRED with no 32BITPREFERRED pins it to a 32-bit process (II.25.3.3.1)
                        (= (logand (guest-ref cor20 flags cor) (logior +cor-32bit-required+ +cor-32bit-preferred+))
                           +cor-32bit-required+))
                    0)
                   ((> (+ (- sec f) 16 (* 40 nsec)) (min hsize size))
                    (cli-refuse "its headers have no room for the 64-bit form"))
                   (t
                    (guest-move (+ sec 16) sec (* 40 nsec))
                    (let ((base (mem-read 32 (+ o 28) :le)) (flags (mem-read 32 (+ o 88) :le)) (dirs (mem-read 32 (+ o 92) :le)))
                      (declare (type u32 base flags dirs))
                      ;; the directories first, from the last: each lands 16 bytes up; those not kept are 0
                      (dotimes (j 16)
                        (let* ((i (- 15 j)) (kept (or (= i 2) (= i 4) (= i 5) (= i 6) (= i 14)))
                               (v (if (and kept (< i dirs)) (mem-read 64 (+ o 96 (* 8 i)) :le) 0)))
                          (declare (type u32 i) (type u64 v))
                          (mem-write 64 (+ o 112 (* 8 i)) v :le)))
                      ;; the four stack and heap sizes at 72: 4 bytes each become 8, from the last
                      (dotimes (j 4)
                        (let ((v (mem-read 32 (+ o 72 (* 4 (- 3 j))) :le)))
                          (mem-write 64 (+ o 72 (* 8 (- 3 j))) v :le)))
                      (mem-write 32 (+ o 104) flags :le)
                      (mem-write 32 (+ o 108) 16 :le)
                      (mem-write 64 (+ o 24) base :le)       ; BaseOfData's place is ImageBase's low half
                      (mem-write 32 (+ o 16) 0 :le)
                      (mem-write 16 o #x20B :le)
                      (mem-write 16 (+ c 16) 240 :le)
                      (mem-write 16 c machine :le)
                      1))))))))))
