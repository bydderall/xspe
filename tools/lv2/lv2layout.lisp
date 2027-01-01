;;;; lv2layout.lisp - Single source of truth for PS3 LV2 ELF64 executable & image layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares the LV2 program headers, segment bases (both direct LV2 executables and
;;;; unsigned images loaded by tools/lv2/run.c), page alignment, minimum segment file
;;;; padding, output sections, input section patterns, linker-defined symbols, and
;;;; discarded sections ONCE. Both tools/lv2/lv2ld.lisp (which generates lv2.ld for
;;;; ld.lld) and tools/lv2/lv2elf.lisp (the standalone Lisp PPC64 BE static linker)
;;;; consume these exact declarations with zero duplication.

(defpackage :lv2layout
  (:use :cl)
  (:export #:+lv2-page+ #:+lv2-room+ #:+lv2-code-base+ #:+lv2-data-base+
           #:+lv2-image-code+ #:+lv2-image-data+ #:+lv2-entry-name+
           #:+lv2-tls-bias+ #:+lv2-toc-bias+ #:+lv2-elf-osabi+ #:+lv2-max-mem+
           #:+lv2-pt-null+ #:+lv2-pt-load+ #:+lv2-pt-tls+
           #:+lv2-pt-proc-param+ #:+lv2-pt-prx-param+
           #:*lv2-phdrs* #:*lv2-sections* #:*lv2-discard*
           #:lv2-phdr-index #:lv2-section-count))

(in-package :lv2layout)

(defconstant +lv2-page+ #x10000 "LV2 segment page granularity (64 KiB)")
(defconstant +lv2-room+ #x1000 "minimum file padding per PT_LOAD segment (PS3HEN reads >= 0x400)")
(defconstant +lv2-code-base+ #x10000 "default code segment virtual base for direct LV2 executables")
(defconstant +lv2-data-base+ #x10000000 "default constant/data segment virtual base for direct LV2 executables")
(defconstant +lv2-image-code+ #x20000 "code segment virtual base for unsigned images loaded by run.self")
(defconstant +lv2-image-data+ #x10020000 "constant/data segment virtual base for unsigned images loaded by run.self")
(defconstant +lv2-tls-bias+ #x7000 "PowerPC64 Variant I TP offset bias (TLS block begins at r13 - 0x7000)")
(defconstant +lv2-toc-bias+ #x8000 "PowerPC64 ELFv2 .TOC. bias above .got start")
(defconstant +lv2-elf-osabi+ #x66 "ELF EI_OSABI for GameOS / LV2")
(defconstant +lv2-max-mem+ (* 213 1024 1024) "LV2 GameOS static PT_LOAD memory budget (213 MiB)")
(defconstant +lv2-pt-null+ 0)
(defconstant +lv2-pt-load+ 1)
(defconstant +lv2-pt-tls+ 7)
(defconstant +lv2-pt-proc-param+ #x60000001)
(defconstant +lv2-pt-prx-param+ #x60000002)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +lv2-entry-name+ "lv2_start" "ELF e_entry OPD symbol name")

  ;; Eight program headers in the exact order and flags expected by GameOS and PS3HEN.
  ;; Each row: (name type flags &key filehdr-phdrs)
  (defparameter *lv2-phdrs*
    (list (list "text"    +lv2-pt-load+       #x00000005 :filehdr-phdrs t)
          (list "data"    +lv2-pt-load+       #x00000006)
          (list "srodata" +lv2-pt-load+       #x00400004)
          (list "sdata"   +lv2-pt-load+       #x00600006)
          (list "rsx"     +lv2-pt-null+       #x06600006)
          (list "tls"     +lv2-pt-tls+        #x00000004)
          (list "param"   +lv2-pt-proc-param+ #x00000000)
          (list "prx"     +lv2-pt-prx-param+  #x00000000)))

  ;; Ordered output sections matching tools/ctil/resolute/lv2/lv2.ld 1-to-1.
  ;; Keys:
  ;;   :phdrs         list of PHDR names this output section belongs to
  ;;   :inputs        ordered input section patterns (trailing "*" matches prefix, "COMMON" matches SHN_COMMON)
  ;;   :kind          :progbits (default), :room, :codecache, :tdata, :tbss, :bss
  ;;   :align         minimum section alignment (default 1)
  ;;   :end-align     alignment applied at end of section (default 1)
  ;;   :seg-align     if set, aligns dot before this section to start a new PT_LOAD segment
  ;;   :seg-base      :data to jump dot to data-base (0x10000000 / 0x10020000)
  ;;   :keep          emit KEEP(...) in lv2.ld
  ;;   :sort-init     sort .init_array.* by numeric priority before .init_array
  ;;   :toc-base      .TOC. = addr(this section) + +lv2-toc-bias+
  ;;   :start / :end  linker-defined symbols at section start / end
  (defparameter *lv2-sections*
    '((:name ".text" :phdrs ("text")
       :inputs ((".stext" ".stext.*") (".text" ".text.*"))
       :start "__lv2_text_start" :end "__lv2_text_end")
      (:name ".rodata.sceFNID" :phdrs ("text")
       :inputs (".rodata.sceFNID" ".rodata.sceFNID.*") :keep t)
      (:name ".lib.ent" :phdrs ("text")
       :inputs (".lib.ent" ".lib.ent.*") :keep t
       :start "__libentstart" :end "__libentend")
      (:name ".lib.stub" :phdrs ("text") :align 4
       :inputs (".lib.stub" ".lib.stub.*") :keep t
       :start "__libstubstart" :end "__libstubend")
      (:name ".sys_proc_param" :phdrs ("text" "param")
       :inputs (".sys_proc_param") :keep t :end-align 8)
      (:name ".sys_proc_prx_param" :phdrs ("text" "prx")
       :inputs (".sys_proc_prx_param") :keep t)
      (:name ".text.room" :phdrs ("text") :kind :room)
      (:name ".codecache" :phdrs ("text") :kind :codecache
       :start "lv2_codecache" :end "lv2_codecache_end")
      (:name ".data.sceFStub" :phdrs ("data") :seg-align #x10000
       :inputs (".data.sceFStub" ".data.sceFStub.*") :keep t)
      (:name ".init_array" :phdrs ("data")
       :inputs (".init_array.*" ".init_array") :keep t :sort-init t
       :start "__init_array_start" :end "__init_array_end")
      (:name ".data.rel.ro" :phdrs ("data")
       :inputs (".data.rel.ro" ".data.rel.ro.*"))
      (:name ".got" :phdrs ("data")
       :inputs (".got" ".toc") :toc-base t)
      (:name ".branch_lt" :phdrs ("data")
       :inputs (".branch_lt"))
      (:name ".tdata" :phdrs ("data" "tls") :kind :tdata
       :inputs (".tdata" ".tdata.*"))
      (:name ".tbss" :phdrs ("data" "tls") :kind :tbss
       :inputs (".tbss" ".tbss.*"))
      (:name ".data.room" :phdrs ("data") :kind :room)
      (:name ".rodata.lv2opd" :phdrs ("srodata") :seg-base :data
       :inputs (".rodata.lv2opd") :keep t)
      (:name ".rodata" :phdrs ("srodata")
       :inputs (".rodata" ".rodata.*"))
      (:name ".rodata.room" :phdrs ("srodata") :kind :room)
      (:name ".data" :phdrs ("sdata") :seg-align #x10000
       :inputs (".data" ".data.*"))
      (:name ".data.end" :phdrs ("sdata") :kind :room)
      (:name ".bss" :phdrs ("sdata") :kind :bss
       :inputs ((".bss.hole") (".bss" ".bss.*" "COMMON"))
       :start "lv2_bss" :end "_end")))

  ;; Discarded non-allocated or metadata sections (matching lv2.ld /DISCARD/).
  (defparameter *lv2-discard*
    '(".eh_frame" ".eh_frame_hdr" ".comment" ".note.*" ".debug_*" ".llvm_addrsig"))

  (defun lv2-phdr-index (name)
    (or (position name *lv2-phdrs* :key #'first :test #'string=)
        (error "lv2layout: unknown PHDR ~S" name)))

  (defun lv2-section-count ()
    (length *lv2-sections*)))
