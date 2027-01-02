;;;; package.lisp - the REC package: the recompiler (guest code -> x86-64 machine code).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; what the recompilers of a kit share (docs/rec.md, "Two recompilers in one kit"): --interp's switch, which of the two
;; is the main one, and how the other asks it to empty the region (block.lisp, DEFINE-REC-REGION-WISH)
(defpackage :rec-kit
  (:use :cl :core)
  (:export #:*rec-enabled* #:*region-full* #:*shared* #:*main*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar rec-kit:*shared* nil "true in a kit whose region has the blocks of two recompilers (second.lisp)"))

(defpackage :rec
  (:use :cl :core :isel)
  (:shadow #:define-entry)
  (:shadowing-import-from :rec-kit #:*rec-enabled*)
  (:export
    ;; the host register map (regmap.lisp)
    #:*rec-regmap* #:rec-reg
    ;; the run loop (run.lisp): a drop-in for the guest's run loop
    #:rec-run #:rec-run-one #:rec-run-until-hook #:rec-reset #:rec-step #:rec-translate
    #:*rec-blocks* #:*rec-native* #:*rec-fallback* #:rec-entered #:rec-linked #:*rec-enabled*
    #:rec-ran #:rec-ran-native #:*rec-resets* #:*rec-lock-waits*
    ;; the emitters made from the isel plans (gen.lisp)
    #:rec-native #:rec-ends-block-p #:rec-hook-p #:rec-covered-names
    ;; declarative CFG, DEFABI prologue, and RTTI function discovery (discover.lisp)
    #:define-rec-discover
    #:+disc-kind-other+ #:+disc-kind-call+ #:+disc-kind-branch+ #:+disc-kind-cond-br+
    #:+disc-kind-ret+ #:+disc-kind-icall+ #:+disc-kind-prologue+ #:+disc-kind-sp-sub+
    #:+disc-kind-invalid+ #:+disc-kind-cond-call+
    #:+disc-src-seed+ #:+disc-src-call+ #:+disc-src-rtti+ #:+disc-src-prologue+))

;; the x86 family's forms by their names (emitx86.lisp, genx86.lisp), in a build whose CPU host is x86-64 or IA-32:
;; an A64 build loads no isa/x86
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :isa.x86) (use-package :isa.x86 :rec)))

;; Shared by standalone branch folds and complete guest translators.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec::rec-word-type (guest ib)
    "the type of GUEST's instruction word, from DEFCONTROL's :insn-bytes IB: u32 for 2 or 4 bytes (every
     guest with words, including 16-bit sub-ISAs, and for instructions of varying size such as the 68000's,
     whose decoder takes their first two 16-bit words), u64 for 8 (the C bitcode's)"
    (case ib
      ((1 2 4 :variable) 'core:u32)
      (8 'core:u64)
      (t (error "the recompiler takes instruction words of 1, 2, 4 or 8 bytes; ~S's DEFCONTROL :insn-bytes is ~S"
                guest ib)))))

;; a word of these files is pure where it is declared to be (core's PURE-OP-P), not by what its body does
(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew (package-name (find-package :rec)) core:*declared-only-packages* :test #'string=))

;; A kit with a second recompiler loads these files once more, under a package of its own (src/rec/files.cmake,
;; XSPE_REC_SECOND; docs/rec.md, "Two recompilers in one kit")
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec::rec-second-p ()
    "are these files the second recompiler's of a kit?"
    (string/= (package-name (find-package :rec)) "REC"))
  (defun rec::rec-entry-name (name)
    "the C name of the entry that the recompiler's files call NAME: the second's begins with its package's"
    (if (rec::rec-second-p)
        (format nil "~A_~A" (substitute #\_ #\- (string-downcase (package-name (find-package :rec)))) name)
        name)))

;; --interp's switch, one for a kit's two recompilers: defined with the first guest's glue
(defmacro rec::define-rec-switch (&optional (value 1))
  (unless (boundp 'rec-kit:*rec-enabled*)
    `(progn (declaim (type core:u8 rec-kit:*rec-enabled*))
            (defparameter rec-kit:*rec-enabled* ,value
              "0: the guests are interpreted, as without src/rec (--interp)"))))

;; the entries of the recompiler's files, whose C names are of the program: each recompiler has its own
(defmacro rec::define-entry (name c-name lambda-list &body body)
  "core's DEFINE-ENTRY, by the C name REC-ENTRY-NAME gives"
  `(core:define-entry ,name ,(rec::rec-entry-name c-name) ,lambda-list ,@body))
