;;;; package.lisp - package OS.CLR: the managed runtime and the base class library of ECMA-335.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.clr
  (:use :cl :core :lib :isa.cil)
  (:shadow #:type-of #:store-value)                           ; an object's type record (word.lisp), object.lisp
  (:export
    ;; what the image loader calls
    #:clr-start #:clr-type-named #:clr-type-instance #:clr-array-of #:clr-array-rank-of #:clr-find-method
    #:clr-find-field #:clr-method-instance #:clr-runtime-method #:clr-array-method #:clr-layout-type
    #:clr-string-new #:clr-intern #:clr-root-add #:clr-root-remove #:clr-note-statics
    #:clr-throw-type #:clr-exit-finalizers #:clr-main-args #:clr-throw-ref
    #:cstr= #:gc-pin #:with-pins #:make-statics #:pointer-to #:ref-type-p #:struct-type-p #:type-fits #:value-bytes
    #:value-align #:string-of-utf8 #:to-string #:utf8-decode #:utf8-encode #:utf8-unit-count
    ;; what the system defines again
    #:clr-module-type #:clr-module-method-instance #:clr-module-method-ready #:clr-os-write #:clr-os-read #:clr-os-utc-ticks #:clr-os-tick-usec #:clr-os-exit
    #:clr-os-self #:clr-os-thread-start #:clr-os-thread-ended-p #:clr-os-pause #:clr-os-slots #:clr-os-slot
    #:clr-os-stop-world #:clr-os-resume-world #:clr-os-file-open #:clr-os-file-size #:clr-os-file-read
    #:clr-os-file-write #:clr-os-file-close #:clr-os-arg #:clr-os-env #:clr-os-native-thunk
    #:clr-os-native-delegate
    #:clr-os-thread-main
    ;; the collector
    #:clr-collect #:clr-heap-live #:clr-collections
    ;; the declarations
    #:defclr-type #:defclr-enum #:defclr-method #:define-clr-library))
