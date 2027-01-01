;;;; ccos.lisp - DEFCC-OS: what an operating system is to a C compiler, each in its own folder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defcc-os NAME (PARENT) property value ...) in src/os/<os>/cc.lisp. A system has what its parent has, and what it
;;;; says itself goes before: Orbis is a FreeBSD of version 9 with macros of its own. The compiler (tools/xcc) has no
;;;; list of systems beside these.
;;;;
;;;;   :names    the words of xcc's --os= (a system without them is there for others to derive from)
;;;;   :triples  the words of Clang's --target= that mean it: the first system that has one of them in the triple
;;;;   :machine  the last part of what -dumpmachine writes
;;;;   :version  the major version, where --target= has no digits after the word
;;;;   :macros   ((NAME VALUE)...), defined before each unit; a VALUE is a string, or a list of strings and :version
;;;;   :macros-64, :macros-c++   the same, for a target with pointers of 64 bits, and in C++
;;;;   :elf t    only for a target whose objects are ELF
;;;;   :wchar n  the bytes of wchar_t, where the system does not take the ABI's; it is unsigned then
;;;;   :errno NAME the function of its C library that gives errno's address, in an object that the system's own linker
;;;;               links (-c --tu-obj)
;;;;   :link TEXT  why xcc links no program for it (it compiles)
;;;;   :libc     the C files of libc/ beside cc.lisp that go into a program with the system's functions
;;;;   :libc-c   those of them that C's own functions need: every program has them
;;;;   :calls    those of them that make the calls of <xcc/sys.h> in a program without a C runtime (--standalone)
;;;;   :layers   the systems whose headers a program sees: without it, the system and those it derives from
;;;;
;;;; (defcc-header OS "name.h" text) in src/os/<os>/chead.lisp: a header of the system, or what it adds to C's header
;;;; of that name. TEXT is evaluated when xcc is built. xcc's library is the C standard's; a program sees these and the
;;;; :libc files with --syslib (tools/xcc/README.md, "The C library and the system").
;;;;
;;;; A macro is defined because the command line names the system (or, on Linux, macOS and Windows, because xcc runs
;;;; there and nothing else was named), never because the host has a system that src/os knows.

(defpackage :os.cc
  (:use :cl)
  (:export #:defcc-os #:cc-os-names #:cc-os-field #:cc-os-own-field #:cc-os-macros #:+cc-version-mark+
           #:defcc-header #:cc-headers #:cc-header-words #:cc-layer-bit #:cc-layer-mask #:cc-os-chain #:cc-all-oses
           #:cc-os-by-name #:cc-os-depth #:cc-layer-mask-of #:cc-os-prio-of))

(in-package :os.cc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +cc-version-mark+ 1 "the character that stands for the version in the text of the macros")

  (defvar *cc-oses* '() "(name parent . properties), in the order of the declarations")

  (defun cc-os-entry (name)
    (or (assoc name *cc-oses*) (error "src/os: no defcc-os ~A" name)))

  (defun cc-os-names ()
    "the systems that the command line can name"
    (loop for (name nil . plist) in *cc-oses* when (getf plist :names) collect name))

  (defun cc-os-own-field (name field)
    (getf (cddr (cc-os-entry name)) field))

  (defun cc-os-field (name field)
    "the property FIELD of the system NAME, or of the nearest it derives from"
    (loop for n = name then (second (cc-os-entry n)) while n
          do (let ((v (getf (cddr (cc-os-entry n)) field :none))) (unless (eq v :none) (return v)))))

  (defun cc-os-macro-list (name field)
    "the macros FIELD of NAME and of what it derives from, the first system's first; a derived one's value stands"
    (when name
      (let* ((e (cc-os-entry name)) (own (getf (cddr e) field)))
        (append (remove-if (lambda (m) (assoc (first m) own :test #'string=)) (cc-os-macro-list (second e) field))
                own))))

  (defun cc-os-macros (name field)
    "the macros FIELD of NAME as #define lines"
    (apply #'concatenate 'string
           (loop for (macro value) in (cc-os-macro-list name field)
                 collect (format nil "#define ~A ~{~A~}~%" macro
                                 (mapcar (lambda (v) (if (eq v :version) (string (code-char +cc-version-mark+)) v))
                                         (if (listp value) value (list value)))))))

  ;;; ---- the headers and the files of a system ----------------------------------------------------------------

  (defvar *cc-headers* '() "(os name text), in the order of the declarations")

  (defun cc-headers () *cc-headers*)

  (defun cc-all-oses () (mapcar #'first *cc-oses*))

  (defun cc-os-chain (name)
    "the systems whose layer a program for NAME sees, the first ancestor first"
    (or (getf (cddr (cc-os-entry name)) :layers)
        (let ((out '()))
          (loop for n = name then (second (cc-os-entry n)) while n do (push n out))
          out)))

  (defun cc-layer-bit (name)
    (ash 1 (position name *cc-oses* :key #'first)))

  (defun cc-layer-mask (name)
    (reduce #'logior (mapcar #'cc-layer-bit (cc-os-chain name)) :initial-value 0))

  (defun cc-os-by-name (os)
    "the canonical defcc-os symbol for OS (symbol or keyword), or NIL"
    (when os
      (or (first (find (symbol-name os) *cc-oses* :key (lambda (e) (symbol-name (first e))) :test #'string-equal))
          (error "src/os: no defcc-os ~A" os))))

  (defun cc-os-depth (os)
    "inheritance depth of OS: 0 for NIL (ISO C), 1 for a root OS, 1 + parent for derived"
    (if (null os)
        0
        (1+ (cc-os-depth (second (cc-os-entry (cc-os-by-name os)))))))

  (defun cc-layer-mask-of (os-spec)
    "layer bitmask for OS-SPEC: NIL -> 0 (ISO C), symbol -> its bit, list -> bitwise OR"
    (cond ((null os-spec) 0)
          ((listp os-spec)
           (reduce #'logior (mapcar (lambda (o) (cc-layer-bit (cc-os-by-name o))) os-spec) :initial-value 0))
          (t (cc-layer-bit (cc-os-by-name os-spec)))))

  (defun cc-os-prio-of (os-spec)
    "override priority for OS-SPEC: 0 for ISO C (NIL), else inheritance depth (min for shared lists)"
    (cond ((null os-spec) 0)
          ((listp os-spec) (reduce #'min (mapcar #'cc-os-depth os-spec)))
          (t (cc-os-depth os-spec))))

  (defun cc-word-char-p (c) (or (alphanumericp c) (char= c #\_)))

  (defun cc-text-words (text)
    "the functions that the C text TEXT declares outside braces and parentheses, and its macros ->
     ((:function . name) ...)"
    (let ((out '()) (depth 0) (at 0) (n (length text)) (bol t))
      (flet ((word-end (i) (or (position-if-not #'cc-word-char-p text :start i) n)))
        (loop while (< at n)
              do (let ((c (char text at)))
                   (cond
                     ((and bol (char= c #\#))
                      (let ((eol (or (position #\Newline text :start at) n)))
                        (when (and (< (+ at 8) n) (string= (subseq text at (+ at 8)) "#define "))
                          (push (cons :macro (subseq text (+ at 8) (word-end (+ at 8)))) out))
                        (setq at eol)))
                     ((cc-word-char-p c)
                      (let ((e (word-end at)))
                        (when (and (= depth 0) (< e n) (char= (char text e) #\())
                          (push (cons :function (subseq text at e)) out))
                        (setq at e bol nil)))
                     (t (case c ((#\( #\{) (incf depth)) ((#\) #\}) (decf depth)))
                        (setq bol (char= c #\Newline))
                        (incf at))))))
      (nreverse out)))

  (defun cc-header-words (c-texts)
    "the words of every system's headers that none of C-TEXTS, C's own headers, has: the ones of a user's names"
    (let ((seen (make-hash-table :test #'equal)) (out '()))
      (dolist (x c-texts) (dolist (w (cc-text-words x)) (setf (gethash (cdr w) seen) t)))
      (loop for (nil nil text) in *cc-headers*
            do (dolist (w (cc-text-words text))
                 (unless (or (gethash (cdr w) seen) (char= (char (cdr w) 0) #\_) (string= (cdr w) "if"))
                   (setf (gethash (cdr w) seen) t)
                   (push w out))))
      (nreverse out)))

  (defun cc-os-add (name parent plist)
    (when parent (cc-os-entry parent))
    (setq *cc-oses* (append (remove name *cc-oses* :key #'first) (list (list* name parent plist))))))

(defmacro defcc-header (os name text)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cc-os-entry ',os)
     (setq *cc-headers* (append *cc-headers* (list (list ',os ,name ,text))))))

(defmacro defcc-os (name (&optional parent) &rest plist)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (cc-os-add ',name ',parent ',plist)))

;; no system: the C standard's macros alone. What --syslib adds is the bitcode's own system, whose calls have the form
;; and the numbers of Linux (src/isa/cbc/sys.lisp) and which every host answers; the other Unix systems' names beside it
(defcc-os none () :layers (unix linux freebsd) :names ("none") :triples ("none" "elf") :machine "elf")
