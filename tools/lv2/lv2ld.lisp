;;;; lv2ld.lisp - generate ld.lld's LV2 linker script from tools/lv2/lv2layout.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Keeps ld.lld's linker script and tools/lv2/lv2elf.lisp derived from the single
;;;; declarative layout in tools/lv2/lv2layout.lisp so addresses, PHDRs, section
;;;; ordering, and linker-defined symbols are never duplicated by hand.

(in-package :lv2layout)

(defun phdr-type-str (ty)
  (cond ((= ty +lv2-pt-null+) "PT_NULL")
        ((= ty +lv2-pt-load+) "PT_LOAD")
        ((= ty +lv2-pt-tls+) "PT_TLS")
        (t (format nil "0x~X" ty))))

(defun emit-lv2-ld ()
  (format t "/* lv2.ld - generated from tools/lv2/lv2layout.lisp by tools/lv2/lv2ld.lisp: do not edit. */~%")
  (format t "ENTRY(~A)~%~%PHDRS~%{~%" +lv2-entry-name+)
  (dolist (p *lv2-phdrs*)
    (destructuring-bind (name ty flags &key filehdr-phdrs) p
      (format t "	~A ~A~A FLAGS(~A);~%"
              name (phdr-type-str ty)
              (if filehdr-phdrs " FILEHDR PHDRS" "")
              (if (> flags 15) (format nil "0x~8,'0X" flags) (format nil "~D" flags)))))
  (format t "}~%~%SECTIONS~%{~%")
  (format t "	. = (DEFINED(lv2_image) ? 0x~X : 0x~X) + SIZEOF_HEADERS;~%" +lv2-image-code+ +lv2-code-base+)
  (dolist (s *lv2-sections*)
    (let* ((name (getf s :name))
           (phdrs (getf s :phdrs))
           (kind (or (getf s :kind) :progbits))
           (align (getf s :align))
           (end-align (getf s :end-align))
           (seg-align (getf s :seg-align))
           (seg-base (getf s :seg-base))
           (inputs (getf s :inputs))
           (keep (getf s :keep))
           (sort-init (getf s :sort-init))
           (start-sym (getf s :start))
           (end-sym (getf s :end))
           (phdr-str (with-output-to-string (o)
                       (dolist (ph phdrs) (format o " :~A" ph)))))
      (when seg-align
        (format t "~%	. = ALIGN(0x~X);~%" seg-align))
      (when (eq seg-base :data)
        (format t "~%	. = DEFINED(lv2_image) ? 0x~X : 0x~X;~%" +lv2-image-data+ +lv2-data-base+))
      (case kind
        (:room (format t "	~A : { BYTE(0) . += 0x~X; }~A~%" name (1- +lv2-room+) phdr-str))
        (:codecache
          (format t "	~A (NOLOAD) : ALIGN(DEFINED(lv2_code_bytes) ? 0x~X : 1) { ~A = .; . += DEFINED(lv2_code_bytes) ? lv2_code_bytes : 0; ~A = .; }~A~%"
                  name +lv2-page+ start-sym end-sym phdr-str))
        (t
          (format t "	~A :~A {" name (if align (format nil " ALIGN(~D)" align) ""))
          (when start-sym (format t " ~A = .;" start-sym))
          (cond
            (sort-init
             (format t " KEEP(*(SORT_BY_INIT_PRIORITY(.init_array.*) .init_array))"))
            (keep
             (dolist (grp (if (and inputs (consp (first inputs))) inputs (list inputs)))
               (format t " KEEP(*(~{~A~^ ~}))" grp)))
            (t
             (dolist (grp (if (and inputs (consp (first inputs))) inputs (list inputs)))
               (format t " *(~{~A~^ ~})" grp))))
          (when end-align (format t " . = ALIGN(~D);" end-align))
          (when end-sym (format t " ~A = .;" end-sym))
          (format t " }~A~%" phdr-str)))))
  (format t "	ASSERT(!DEFINED(lv2_loader) || 0x~X == lv2_codecache, \"the loader's room for code is not where images are linked for\")~%" +lv2-image-code+)
  (format t "	ASSERT(!DEFINED(lv2_loader) || 0x~X == lv2_bss, \"the loader's room for data is not where images are linked for\")~%" +lv2-image-data+)
  (format t "~%	.symtab 0 : { *(.symtab) }~%	.shstrtab 0 : { *(.shstrtab) }~%	.strtab 0 : { *(.strtab) }~%")
  (format t "	/DISCARD/ : { *(~{~A~^ ~}) }~%}~%" *lv2-discard*))

(emit-lv2-ld)
