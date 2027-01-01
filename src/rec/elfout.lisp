;;;; elfout.lisp - an ELF64 relocatable object for x86-64 or AArch64, written into guest memory: code, data, symbols,
;;;; relocations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ahead-of-time output's object file (Liz's C1 (b) on #214: our own
;;;; writer, no assembler): what the cbcx86 pair's code becomes so that the
;;;; system's linker puts it beside the resolutes. One object has .text,
;;;; .data and .bss, a symbol table and the relocations of .text and .data,
;;;; and, where it has unwind tables, .eh_frame, .gcc_except_table and the
;;;; relocations of .eh_frame
;;;; ([ELF64] the System V ABI's gABI, and its AMD64 supplement [X86PSABI] or
;;;; the Arm ELF for the Arm 64-bit Architecture [AAELF64] for the relocation
;;;; types).
;;;;
;;;;   (elf-reset text data strtab text-room data-room strtab-room machine)
;;;;                                        an empty object, its .text, .data and
;;;;                                        string table built in guest memory at
;;;;                                        those addresses, each with its room,
;;;;                                        for MACHINE (+em-x86-64+, +em-aarch64+)
;;;;   (elf-text-byte b) (elf-data-byte b)  append a byte -> its offset
;;;;   (elf-bss n align)                    N zeroed bytes at ALIGN -> their offset
;;;;   (elf-eh-byte b) (elf-lsda-byte b)    append a byte to .eh_frame, to
;;;;                                        .gcc_except_table -> its offset; their
;;;;                                        sections are +elf-eh+ and +elf-lsda+
;;;;   (elf-symbol name len section value size kind global)
;;;;                                        the LEN bytes at guest address NAME its
;;;;                                        name -> its index: SECTION +elf-text+,
;;;;                                        +elf-data+, +elf-bss+ or +elf-undef+
;;;;                                        (a name another object defines: the
;;;;                                        host's); KIND +elf-func+ or +elf-object+
;;;;   (elf-reloc section offset symbol type addend)
;;;;                                        at OFFSET of SECTION (+elf-text+ or
;;;;                                        +elf-data+): +r-x86-64-64+ the symbol's
;;;;                                        address + ADDEND in 8 bytes,
;;;;                                        +r-x86-64-plt32+ a call's 4 bytes,
;;;;                                        +r-x86-64-pc32+ a relative address's;
;;;;                                        AArch64's +r-aarch64-abs64+, a BL's
;;;;                                        +r-aarch64-call26+, an ADRP's page
;;;;                                        +r-aarch64-adr-prel-pg-hi21+ and the
;;;;                                        ADD after it +r-aarch64-add-abs-lo12-nc+
;;;;   (elf-write ea room)                  the object at guest address EA, in ROOM
;;;;                                        bytes -> its size
;;;;
;;;; Every count has its room: the caller's for the bytes, a fixed one for the
;;;; symbols and relocations (+elf-max-...+). Past it nothing more is stored, but
;;;; the count goes on, so that elf-write says once, for each room that was too
;;;; small and for the object's own, what was needed and the room, writes nothing
;;;; and answers 0.

(defpackage :elfout
  (:use :cl :core)
  (:export #:elf-eh-byte #:elf-lsda-byte #:elf-eh-put4 #:+elf-eh+ #:+elf-lsda+ #:*elf-neh* #:*elf-nlsda*
           #:elf-reset #:elf-set-tables #:elf-set-format #:elf-set-tls #:elf-text-byte #:elf-data-byte #:elf-bss #:elf-symbol #:elf-sym-define #:elf-find-defined-sym #:elf-find-at #:elf-sym-sec #:elf-sym-val #:elf-reloc #:elf-init-add #:elf-write #:elf-exec-write
           #:coff-write #:pe-exec-write #:pe-import-lib-add #:macho-write #:elf-arch-fact
           #:+elf-text+ #:+elf-data+ #:+elf-bss+ #:+elf-tdata+ #:+elf-tbss+ #:+elf-undef+ #:+elf-func+ #:+elf-object+ #:+elf-tls+
           #:+elf-eh-ea+ #:+elf-lsda-ea+ #:*elf-eh-ea* #:*elf-lsda-ea*
           #:+elf-max-syms+ #:+elf-max-relocs+ #:+elf-eh-room+
           #:*elf-max-syms* #:*elf-max-relocs* #:*elf-eh-room*
           #:*elf-text* #:*elf-data* #:*elf-strtab* #:*elf-tdata-ea* #:*elf-ntext* #:*elf-ndata* #:*elf-nstrtab*
           #:*elf-neh* #:*elf-nlsda* #:*elf-ntdata* #:*elf-nsyms* #:*elf-nrel* #:*elf-ninit* #:*exe-min-base*
           #:elf-stream-prepare #:elf-stream-header #:elf-stream-sym-chunk #:elf-stream-rel-chunk
           #:elf-stream-init-rel-chunk #:elf-stream-tail
           #:*elf-st-off-text* #:*elf-st-off-data* #:*elf-st-off-eh* #:*elf-st-off-lsda*
           #:*elf-st-off-tdata* #:*elf-st-off-sym* #:*elf-st-off-str* #:*elf-st-off-rt*
           #:*elf-st-off-sh* #:*elf-st-total* #:*elf-st-symsize* #:*elf-st-relsize* #:*elf-st-cur*
           #:+r-x86-64-64+ #:+r-x86-64-pc32+ #:+r-x86-64-plt32+ #:+r-x86-64-gottpoff+ #:+r-aarch64-abs64+ #:+r-aarch64-call26+
           #:+r-aarch64-jump26+ #:+r-aarch64-adr-prel-pg-hi21+ #:+r-aarch64-add-abs-lo12-nc+
           #:+r-aarch64-tlsie-adr-gottprel-page21+ #:+r-aarch64-tlsie-ld64-gottprel-lo12-nc+
           #:+r-riscv-64+ #:+r-riscv-call-plt+ #:+r-riscv-pcrel-hi20+ #:+r-riscv-pcrel-lo12-i+
           #:+r-ppc64-addr64+ #:+r-ppc64-rel24+ #:+r-ppc64-rel16-lo+ #:+r-ppc64-rel16-ha+
           #:+em-386+ #:+em-m68k+ #:+em-mips+ #:+em-ppc+ #:+em-ppc64+ #:+em-arm+ #:+em-sh+
           #:+em-x86-64+ #:+em-aarch64+ #:+em-riscv+
           #:dwarf-active-p #:dwarf-reset #:dwarf-set-tables #:dwarf-parse-trailer #:dwarf-record-block
           #:dwarf-record-func #:dwarf-append-exe #:dwarf-append-so))

(in-package :elfout)

(defconstant +elf-text+ 1)
(defconstant +elf-data+ 2)
(defconstant +elf-bss+ 3)
(defconstant +elf-undef+ 0)
(defconstant +elf-eh+ 10 "the section .eh_frame")
(defconstant +elf-lsda+ 11 "the section .gcc_except_table")
(defconstant +elf-tdata+ 20 "sentinel section for .tdata (mapped to actual shndx in elf-write)")
(defconstant +elf-tbss+ 21 "sentinel section for .tbss (mapped to actual shndx in elf-write)")
(defconstant +elf-eh-room+ (ash 1 23) "the bytes .eh_frame may take, and .gcc_except_table")
(defconstant +elf-func+ 2)
(defconstant +elf-object+ 1)
(defconstant +elf-tls+ 6)
(defconstant +r-x86-64-64+ 1)
(defconstant +r-x86-64-pc32+ 2)
(defconstant +r-x86-64-plt32+ 4)
(defconstant +r-x86-64-gottpoff+ 22)
(defconstant +r-aarch64-abs64+ 257)
(defconstant +r-aarch64-adr-prel-pg-hi21+ 275)
(defconstant +r-aarch64-add-abs-lo12-nc+ 277)
(defconstant +r-aarch64-jump26+ 282)
(defconstant +r-aarch64-call26+ 283)
(defconstant +r-aarch64-tlsie-adr-gottprel-page21+ 541)
(defconstant +r-aarch64-tlsie-ld64-gottprel-lo12-nc+ 542)
(defconstant +r-riscv-64+ 2)
(defconstant +r-riscv-call-plt+ 19)
(defconstant +r-riscv-pcrel-hi20+ 23)
(defconstant +r-riscv-pcrel-lo12-i+ 24)
(defconstant +r-ppc64-rel24+ 10)
(defconstant +r-ppc64-addr64+ 38)
(defconstant +r-ppc64-rel16-lo+ 250)
(defconstant +r-ppc64-rel16-ha+ 252)
(defconstant +em-386+ 3)
(defconstant +em-m68k+ 4)
(defconstant +em-mips+ 8)
(defconstant +em-ppc+ 20)
(defconstant +em-ppc64+ 21)
(defconstant +em-arm+ 40)
(defconstant +em-sh+ 42)
(defconstant +em-x86-64+ 62)
(defconstant +em-aarch64+ 183)
(defconstant +em-riscv+ 243)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun elf-arch-fact (host key)
    "the ELF64 fact KEY of recompiler host HOST (derived from core:defabi-relocs via core:abi-of-host)"
    (core:abi-reloc-elf (core:abi-of-host host) key)))

(defconstant +elf-max-syms+ (ash 1 17))
(defconstant +elf-max-relocs+ (ash 1 20))
(defconstant +elf-max-init+ 64)

;; Demand-paged flat-memory backing for symbol, relocation, and unwind tables:
;; zero static .bss; physical pages are touched only for entries actually written.
;; Defaults preserve standalone unit-test layout; aot-plan-arena re-places them per image.
(defconstant +elf-sym-ea+  #x05000000 "default 32B/sym: value(0) size(8) name(16) file(20) info(24) sec(25)")
(defconstant +elf-rel-ea+  #x05400000 "default 24B/rel: offset(0) addend(8) sym(16) type(20) sec(22)")
(defconstant +elf-eh-ea+   #x06C00000 "default 8 MiB .eh_frame buffer (untouched when *elf-neh* = 0)")
(defconstant +elf-lsda-ea+ #x07400000 "default 8 MiB .gcc_except_table buffer (untouched when *elf-nlsda* = 0)")

(declaim (type u64 *elf-sym-ea* *elf-rel-ea* *elf-eh-ea* *elf-lsda-ea*)
         (type u32 *elf-max-syms* *elf-max-relocs* *elf-eh-room*))
(defparameter *elf-sym-ea* +elf-sym-ea+)
(defparameter *elf-rel-ea* +elf-rel-ea+)
(defparameter *elf-eh-ea* +elf-eh-ea+)
(defparameter *elf-lsda-ea* +elf-lsda-ea+)
(defparameter *elf-max-syms* +elf-max-syms+)
(defparameter *elf-max-relocs* +elf-max-relocs+)
(defparameter *elf-eh-room* +elf-eh-room+)

(defun elf-set-tables (sym-ea max-syms rel-ea max-relocs eh-ea lsda-ea eh-room)
  "place the flat-memory symbol, relocation, and unwind tables dynamically for the current image"
  (declare (type u64 sym-ea rel-ea eh-ea lsda-ea) (type u32 max-syms max-relocs eh-room))
  (setq *elf-sym-ea* sym-ea *elf-max-syms* max-syms
        *elf-rel-ea* rel-ea *elf-max-relocs* max-relocs
        *elf-eh-ea* eh-ea *elf-lsda-ea* lsda-ea *elf-eh-room* eh-room)
  nil)

(declaim (inline elf-sym-value-at elf-sym-size-at elf-sym-name-at elf-sym-file-at elf-sym-info-at elf-sym-sec-at
                 elf-sym-set-value elf-sym-set-size elf-sym-set-name elf-sym-set-file elf-sym-set-info elf-sym-set-sec
                 elf-rel-offset-at elf-rel-addend-at elf-rel-sym-at elf-rel-type-at elf-rel-sec-at
                 elf-rel-set-offset elf-rel-set-addend elf-rel-set-sym elf-rel-set-type elf-rel-set-sec))
(defun elf-sym-value-at (k) (declare (type u32 k)) (mem-read 64 (+ *elf-sym-ea* (ash (the u64 k) 5))))
(defun elf-sym-size-at  (k) (declare (type u32 k)) (mem-read 64 (+ *elf-sym-ea* (ash (the u64 k) 5) 8)))
(defun elf-sym-name-at  (k) (declare (type u32 k)) (mem-read 32 (+ *elf-sym-ea* (ash (the u64 k) 5) 16)))
(defun elf-sym-file-at  (k) (declare (type u32 k)) (mem-read 32 (+ *elf-sym-ea* (ash (the u64 k) 5) 20)))
(defun elf-sym-info-at  (k) (declare (type u32 k)) (mem-read 8  (+ *elf-sym-ea* (ash (the u64 k) 5) 24)))
(defun elf-sym-sec-at   (k) (declare (type u32 k)) (mem-read 8  (+ *elf-sym-ea* (ash (the u64 k) 5) 25)))
(defun elf-sym-set-value (k v) (declare (type u32 k) (type u64 v)) (mem-write 64 (+ *elf-sym-ea* (ash (the u64 k) 5)) v) nil)
(defun elf-sym-set-size  (k v) (declare (type u32 k) (type u64 v)) (mem-write 64 (+ *elf-sym-ea* (ash (the u64 k) 5) 8) v) nil)
(defun elf-sym-set-name  (k v) (declare (type u32 k v)) (mem-write 32 (+ *elf-sym-ea* (ash (the u64 k) 5) 16) v) nil)
(defun elf-sym-set-file  (k v) (declare (type u32 k v)) (mem-write 32 (+ *elf-sym-ea* (ash (the u64 k) 5) 20) v) nil)
(defun elf-sym-set-info  (k v) (declare (type u32 k) (type u8 v)) (mem-write 8 (+ *elf-sym-ea* (ash (the u64 k) 5) 24) v) nil)
(defun elf-sym-set-sec   (k v) (declare (type u32 k) (type u8 v)) (mem-write 8 (+ *elf-sym-ea* (ash (the u64 k) 5) 25) v) nil)
(defun elf-rel-offset-at (k) (declare (type u32 k)) (mem-read 64 (+ *elf-rel-ea* (* 24 (the u64 k)))))
(defun elf-rel-addend-at (k) (declare (type u32 k)) (mem-read 64 (+ *elf-rel-ea* (* 24 (the u64 k)) 8)))
(defun elf-rel-sym-at    (k) (declare (type u32 k)) (mem-read 32 (+ *elf-rel-ea* (* 24 (the u64 k)) 16)))
(defun elf-rel-type-at   (k) (declare (type u32 k)) (mem-read 16 (+ *elf-rel-ea* (* 24 (the u64 k)) 20)))
(defun elf-rel-sec-at    (k) (declare (type u32 k)) (mem-read 8  (+ *elf-rel-ea* (* 24 (the u64 k)) 22)))
(defun elf-rel-set-offset (k v) (declare (type u32 k) (type u64 v)) (mem-write 64 (+ *elf-rel-ea* (* 24 (the u64 k))) v) nil)
(defun elf-rel-set-addend (k v) (declare (type u32 k) (type u64 v)) (mem-write 64 (+ *elf-rel-ea* (* 24 (the u64 k)) 8) v) nil)
(defun elf-rel-set-sym    (k v) (declare (type u32 k v)) (mem-write 32 (+ *elf-rel-ea* (* 24 (the u64 k)) 16) v) nil)
(defun elf-rel-set-type   (k v) (declare (type u32 k) (type u16 v)) (mem-write 16 (+ *elf-rel-ea* (* 24 (the u64 k)) 20) v) nil)
(defun elf-rel-set-sec    (k v) (declare (type u32 k) (type u8 v)) (mem-write 8 (+ *elf-rel-ea* (* 24 (the u64 k)) 22) v) nil)

(defmacro declare-elf-tables ()
  `(declaim (type u64 *elf-text* *elf-data* *elf-strtab* *elf-text-room* *elf-data-room* *elf-strtab-room*
                  *elf-ntext* *elf-ndata* *elf-nstrtab* *elf-neh* *elf-nlsda*)
            (type u32 *elf-nbss* *elf-bss-align* *elf-nsyms* *elf-nrel* *elf-ninit* *elf-flags*)
            (type u16 *elf-machine*) (type u8 *elf-class* *elf-be* *elf-rela*)
            (type (simple-array u32 (,+elf-max-init+)) *elf-init-sym*)
            (type (simple-array u16 (,+elf-max-init+)) *elf-init-type*)))
(declare-elf-tables)
(defparameter *elf-neh* 0)
(defparameter *elf-nlsda* 0)
(defparameter *elf-text* 0 "the guest address where .text is built")
(defparameter *elf-data* 0 "where .data is")
(defparameter *elf-strtab* 0 "where the string table is")
(defparameter *elf-text-room* 0 "the bytes .text may take from *elf-text*")
(defparameter *elf-data-room* 0)
(defparameter *elf-strtab-room* 0)
(defparameter *elf-ntext* 0)
(defparameter *elf-ndata* 0)
(defparameter *elf-nbss* 0)
(defparameter *elf-bss-align* 1)
(defparameter *elf-nstrtab* 1)
(defparameter *elf-nsyms* 1)
(defparameter *elf-nrel* 0)
(defparameter *elf-ninit* 0)
(defparameter *elf-init-sym* (make-array +elf-max-init+ :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *elf-init-type* (make-array +elf-max-init+ :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *elf-machine* +em-x86-64+ "the object's e_machine, and the executable's (elfexe.lisp)")
(defparameter *elf-class* 2 "ELF EI_CLASS: 1 = ELF32, 2 = ELF64")
(defparameter *elf-be* 0 "ELF EI_DATA: 0 = little-endian (ELFDATA2LSB), 1 = big-endian (ELFDATA2MSB)")
(defparameter *elf-flags* 0 "ELF header e_flags, derived from DEFABI-RELOCS")
(defparameter *elf-rela* 1 "relocation format: 1 = SHT_RELA (explicit addends), 0 = SHT_REL (in-place addends)")
(declaim (type u8 *elf-failed*))
(defparameter *elf-failed* 0 "1 once something did not fit: elf-write says what and refuses the object")

(defun elf-full (what n room)
  "WHAT needed N, and its room is ROOM: said once, by elf-write, when N is past it"
  (declare (type string what) (type u64 n room))
  (when (> n room)
    (host-write-string "elfout: ")
    (host-write-string what)
    (host-write-string " needed ")
    (host-write-udec n)
    (host-write-string ", past their room of ")
    (host-write-udec room)
    (host-newline))
  nil)

(defparameter *elf-tdata-ea* 0)
(defparameter *elf-ntdata* 0)
(defparameter *elf-tdata-align* 1)
(defparameter *elf-ntbss* 0)
(defparameter *elf-tbss-align* 1)
(declaim (type u64 *elf-tdata-ea*) (type u32 *elf-ntdata* *elf-tdata-align* *elf-ntbss* *elf-tbss-align*))

(defun elf-set-tls (tdata-ea ntdata tdata-align ntbss tbss-align)
  "configure .tdata (NTDATA bytes from guest EA TDATA-EA) and .tbss (NTBSS zeroed bytes) TLS sections"
  (declare (type u64 tdata-ea) (type u32 ntdata tdata-align ntbss tbss-align))
  (setq *elf-tdata-ea* tdata-ea *elf-ntdata* ntdata *elf-tdata-align* (max 1 tdata-align)
        *elf-ntbss* ntbss *elf-tbss-align* (max 1 tbss-align))
  nil)

(defun elf-reset (text data strtab text-room data-room strtab-room machine)
  (declare (type u64 text data strtab text-room data-room strtab-room) (type u16 machine))
  (setq *elf-machine* machine *elf-class* 2 *elf-be* 0 *elf-flags* 0 *elf-rela* 1)
  (setq *elf-text* text *elf-data* data *elf-strtab* strtab
        *elf-text-room* text-room *elf-data-room* data-room *elf-strtab-room* strtab-room)
  (setq *elf-ntext* 0 *elf-ndata* 0 *elf-nbss* 0 *elf-bss-align* 1 *elf-nstrtab* 1 *elf-nsyms* 1 *elf-nrel* 0
        *elf-ninit* 0 *elf-failed* 0 *elf-neh* 0 *elf-nlsda* 0
        *elf-tdata-ea* 0 *elf-ntdata* 0 *elf-tdata-align* 1 *elf-ntbss* 0 *elf-tbss-align* 1)
  (mem-write 8 *elf-strtab* 0)
  nil)

(defun elf-set-format (elf-class big-endian flags &optional (rela 1))
  "configure ELF class (1 = ELF32, 2 = ELF64), byte order (0 = LE, 1 = BE), e_flags, and relocation format (1 = RELA, 0 = REL)"
  (declare (type u8 elf-class big-endian rela) (type u32 flags))
  (setq *elf-class* elf-class *elf-be* big-endian *elf-flags* flags *elf-rela* rela)
  nil)

(defun elf-text-byte (b)
  (declare (type u8 b))
  (if (< *elf-ntext* *elf-text-room*)
      (mem-write 8 (+ *elf-text* *elf-ntext*) b)
      (setq *elf-failed* 1))
  (setq *elf-ntext* (+ *elf-ntext* 1))
  (- *elf-ntext* 1))

(defun elf-data-byte (b)
  (declare (type u8 b))
  (if (< *elf-ndata* *elf-data-room*)
      (mem-write 8 (+ *elf-data* *elf-ndata*) b)
      (setq *elf-failed* 1))
  (setq *elf-ndata* (+ *elf-ndata* 1))
  (- *elf-ndata* 1))

(defun elf-eh-byte (b)
  (declare (type u8 b))
  (if (< *elf-neh* *elf-eh-room*) (mem-write 8 (+ *elf-eh-ea* *elf-neh*) b) (setq *elf-failed* 1))
  (setq *elf-neh* (+ *elf-neh* 1))
  (- *elf-neh* 1))

(defun elf-be-p ()
  "true when the configured ELF object is big-endian (ELFDATA2MSB)"
  (/= *elf-be* 0))

(defun elf-32-p ()
  "true when the configured ELF object is ELF32 (EI_CLASS = 1)"
  (= *elf-class* 1))

(defun elf-rela-p ()
  "true when the configured ELF object uses SHT_RELA (explicit addends)"
  (/= *elf-rela* 0))

(defun elf-get4 (ea)
  "read a 32-bit word at EA in the configured ELF object's endianness"
  (declare (type u64 ea))
  (let ((v 0))
    (declare (type u32 v))
    (if (elf-be-p)
        (dotimes (i 4) (setq v (logior v (ash (mem-read 8 (+ ea i)) (* 8 (- 3 i))))))
        (dotimes (i 4) (setq v (logior v (ash (mem-read 8 (+ ea i)) (* 8 i))))))
    v))

(defun elf-eh-put4 (at v)
  "the 4 bytes of .eh_frame at AT, written before, get V"
  (declare (type u64 at) (type u32 v))
  (when (<= (+ at 4) *elf-eh-room*)
    (if (elf-be-p)
        (dotimes (i 4) (mem-write 8 (+ *elf-eh-ea* at i) (ldb (byte 8 (* 8 (- 3 i))) v)))
        (dotimes (i 4) (mem-write 8 (+ *elf-eh-ea* at i) (ldb (byte 8 (* 8 i)) v)))))
  nil)

(defun elf-lsda-byte (b)
  (declare (type u8 b))
  (if (< *elf-nlsda* *elf-eh-room*) (mem-write 8 (+ *elf-lsda-ea* *elf-nlsda*) b) (setq *elf-failed* 1))
  (setq *elf-nlsda* (+ *elf-nlsda* 1))
  (- *elf-nlsda* 1))

(defun elf-bss (n align)
  (declare (type u32 n align))
  (let ((at (* align (ceiling *elf-nbss* align))))
    (setq *elf-nbss* (+ at n) *elf-bss-align* (max *elf-bss-align* align))
    at))

(defun elf-string (ea len)
  "the LEN bytes at guest address EA and a zero into the string table -> their offset"
  (declare (type u64 ea) (type u32 len))
  (let ((at *elf-nstrtab*))
    (if (> (+ at len 1) *elf-strtab-room*)
        (setq *elf-failed* 1)
        (progn (dotimes (i len) (mem-write 8 (+ *elf-strtab* at i) (mem-read 8 (+ ea i))))
               (mem-write 8 (+ *elf-strtab* at len) 0)))
    (setq *elf-nstrtab* (+ at len 1))
    at))

(defun elf-sym-sec (k)
  "the section index of symbol K"
  (declare (type u32 k))
  (elf-sym-sec-at k))

(defun elf-sym-val (k)
  "the section offset/value of symbol K"
  (declare (type u32 k))
  (elf-sym-value-at k))

(defun elf-find-defined-sym (name len)
  "find an already-defined symbol in the ELF symbol table matching LEN bytes at guest address NAME -> sym index, or 0;
   not a thread-local one, which may be a static of one function and has the name of something else in another"
  (declare (type u64 name) (type u32 len))
  (loop for k from 1 below *elf-nsyms*
        do (let ((sec (elf-sym-sec-at k)))
             (declare (type u8 sec))
             (when (and (/= sec +elf-undef+) (/= sec +elf-tdata+) (/= sec +elf-tbss+))
               (let ((off (elf-sym-name-at k)))
                 (declare (type u32 off))
                 (when (and (< (+ off len) *elf-nstrtab*)
                            (= (mem-read 8 (+ *elf-strtab* off len)) 0))
                   (let ((eq t))
                     (dotimes (j len)
                       (when (/= (mem-read 8 (+ *elf-strtab* off j)) (mem-read 8 (+ name j)))
                         (setq eq nil)
                         (return)))
                     (when eq (return-from elf-find-defined-sym k))))))))
  0)

(defun elf-find-at (section value)
  "the first symbol at VALUE of SECTION -> sym index, or 0"
  (declare (type u8 section) (type u64 value))
  (loop for k from 1 below *elf-nsyms*
        do (when (and (= (elf-sym-sec-at k) section) (= (elf-sym-value-at k) value))
             (return-from elf-find-at k)))
  0)

(defun elf-sym-define (k section value size kind global)
  "redefine previously allocated symbol K with SECTION, VALUE, SIZE, KIND and binding GLOBAL (0=local, 1=global, 2=weak)"
  (declare (type u32 k) (type u64 value size) (type u8 section kind global))
  (when (and (> k 0) (< k *elf-max-syms*))
    (elf-sym-set-info k (logior (ash (logand global 15) 4)
                                (if (and (= section +elf-undef+) (/= kind +elf-tls+)) 0 kind)))
    (elf-sym-set-sec k section)
    (elf-sym-set-value k value)
    (elf-sym-set-size k size))
  nil)

(defun elf-symbol (name len section value size kind global)
  (declare (type u64 name value size) (type u32 len) (type u8 section kind global))
  (let ((k *elf-nsyms*))
    (when (>= k *elf-max-syms*)
      (setq *elf-failed* 1 *elf-nsyms* (+ k 1))
      (return-from elf-symbol 0))
    (elf-sym-set-name k (wrap 32 (elf-string name len)))
    (elf-sym-set-info k (logior (ash (logand global 15) 4)
                                (if (and (= section +elf-undef+) (/= kind +elf-tls+)) 0 kind)))
    (elf-sym-set-sec k section)
    (elf-sym-set-value k value)
    (elf-sym-set-size k size)
    (setq *elf-nsyms* (+ k 1))
    k))

(defun elf-reloc (section offset symbol type addend)
  (declare (type u8 section) (type u16 type) (type u64 offset addend) (type u32 symbol))
  (let ((k *elf-nrel*))
    (when (>= k *elf-max-relocs*)
      (setq *elf-failed* 1 *elf-nrel* (+ k 1))
      (return-from elf-reloc nil))
    (elf-rel-set-sec k section)
    (elf-rel-set-offset k offset)
    (elf-rel-set-sym k symbol)
    (elf-rel-set-type k type)
    (elf-rel-set-addend k addend)
    (setq *elf-nrel* (+ k 1))
    nil))

(defun elf-init-add (symbol rtype)
  "register constructor function SYMBOL in .init_array with absolute pointer relocation RTYPE"
  (declare (type u32 symbol) (type u16 rtype))
  (let ((k *elf-ninit*))
    (when (>= k +elf-max-init+)
      (setq *elf-failed* 1 *elf-ninit* (1+ k))
      (return-from elf-init-add nil))
    (setf (aref *elf-init-sym* k) symbol (aref *elf-init-type* k) rtype)
    (setq *elf-ninit* (1+ k))
    nil))

;;; ---- the file --------------------------------------------------------------------------
;;; Sections: 0 null, 1 .text, 2 .data, 3 .bss, 4 .symtab, 5 .strtab, 6 .rela.text, 7 .rela.data,
;;; 8 .shstrtab, 9 .note.GNU-stack (empty: the stack is not executable, which a linker otherwise takes
;;; an object without it to ask); with unwind tables 10 .eh_frame, 11 .gcc_except_table, 12 .rela.eh_frame. The symbol table holds the null symbol, then the locals, then the globals (gABI): the
;;; symbols are written in that order, an index map turning the caller's into the file's.

(defmacro elf-put (n ea v)
  (let ((g-ea (gensym "EA")) (g-v (gensym "V")))
    `(let ((,g-ea ,ea) (,g-v ,v))
       (declare (type u64 ,g-ea ,g-v))
       (if (elf-be-p)
           (dotimes (i ,n) (mem-write 8 (+ ,g-ea i) (ldb (byte 8 (* 8 (- ,n 1 i))) ,g-v)))
           (dotimes (i ,n) (mem-write 8 (+ ,g-ea i) (ldb (byte 8 (* 8 i)) ,g-v)))))))

;; the section names, each | a zero byte:
;; RELA: .text 1, .data 7, .bss 13, .symtab 18, .strtab 26, .rela.text 34, .rela.data 45, .shstrtab 56, .note.GNU-stack 66
;; REL:  .text 1, .data 7, .bss 13, .symtab 18, .strtab 26, .rel.text  34, .rel.data  44, .shstrtab 54, .note.GNU-stack 64
(defconstant +elf-shstrtab+ "|.text|.data|.bss|.symtab|.strtab|.rela.text|.rela.data|.shstrtab|.note.GNU-stack|")
(defconstant +elf-shstrtab-len+ (length +elf-shstrtab+))
(defconstant +elf-shstrtab-rel+ "|.text|.data|.bss|.symtab|.strtab|.rel.text|.rel.data|.shstrtab|.note.GNU-stack|")
(defconstant +elf-shstrtab-rel-len+ (length +elf-shstrtab-rel+))

;; the names' bytes at EA, written out when the writer is built (a string has no run-time form)
(defmacro elf-put-shstrtab (ea)
  `(progn ,@(loop for c across +elf-shstrtab+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

(defmacro elf-put-shstrtab-rel (ea)
  `(progn ,@(loop for c across +elf-shstrtab-rel+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

;; the names of the unwind tables' sections after those: .eh_frame at 0, .gcc_except_table 10, .rela.eh_frame/.rel.eh_frame 28
(defconstant +elf-shstrtab-eh+ ".eh_frame|.gcc_except_table|.rela.eh_frame|")
(defconstant +elf-shstrtab-eh-len+ (length +elf-shstrtab-eh+))
(defconstant +elf-shstrtab-eh-rel+ ".eh_frame|.gcc_except_table|.rel.eh_frame|")
(defconstant +elf-shstrtab-eh-rel-len+ (length +elf-shstrtab-eh-rel+))

(defmacro elf-put-shstrtab-eh (ea)
  `(progn ,@(loop for c across +elf-shstrtab-eh+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

(defmacro elf-put-shstrtab-eh-rel (ea)
  `(progn ,@(loop for c across +elf-shstrtab-eh-rel+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

;; .init_array at 0, .rela.init_array / .rel.init_array at 12
(defconstant +elf-shstrtab-init+ ".init_array|.rela.init_array|")
(defconstant +elf-shstrtab-init-len+ (length +elf-shstrtab-init+))
(defconstant +elf-shstrtab-init-rel+ ".init_array|.rel.init_array|")
(defconstant +elf-shstrtab-init-rel-len+ (length +elf-shstrtab-init-rel+))

(defmacro elf-put-shstrtab-init (ea)
  `(progn ,@(loop for c across +elf-shstrtab-init+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

(defmacro elf-put-shstrtab-init-rel (ea)
  `(progn ,@(loop for c across +elf-shstrtab-init-rel+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

;; .tdata at 0, .tbss at 7
(defconstant +elf-shstrtab-tls+ ".tdata|.tbss|")
(defconstant +elf-shstrtab-tls-len+ (length +elf-shstrtab-tls+))

(defmacro elf-put-shstrtab-tls (ea)
  `(progn ,@(loop for c across +elf-shstrtab-tls+ for i from 0
                  collect `(mem-write 8 (+ ,ea ,i) ,(if (char= c #\|) 0 (char-code c))))))

(defun elf-align (x a) (declare (type u64 x a)) (* a (ceiling x a)))

(defun elf-shdr (ea name type flags off size link info align entsize)
  (declare (type u64 ea name type flags off size link info align entsize))
  (if (elf-32-p)
      (progn
        (elf-put 4 ea name) (elf-put 4 (+ ea 4) type) (elf-put 4 (+ ea 8) flags) (elf-put 4 (+ ea 12) 0)
        (elf-put 4 (+ ea 16) off) (elf-put 4 (+ ea 20) size) (elf-put 4 (+ ea 24) link) (elf-put 4 (+ ea 28) info)
        (elf-put 4 (+ ea 32) align) (elf-put 4 (+ ea 36) entsize))
      (progn
        (elf-put 4 ea name) (elf-put 4 (+ ea 4) type) (elf-put 8 (+ ea 8) flags) (elf-put 8 (+ ea 16) 0)
        (elf-put 8 (+ ea 24) off) (elf-put 8 (+ ea 32) size) (elf-put 4 (+ ea 40) link) (elf-put 4 (+ ea 44) info)
        (elf-put 8 (+ ea 48) align) (elf-put 8 (+ ea 56) entsize)))
  nil)

(defun elf-size ()
  "the object's bytes: the header, the sections' bytes, the symbols, the strings, the relocations, the names and
   the section headers, each at its alignment"
  (let* ((ehsize (if (elf-32-p) 52 64))
         (shsize (if (elf-32-p) 40 64))
         (symsize (if (elf-32-p) 16 24))
         (relsize (cond
                    ((elf-32-p) (if (elf-rela-p) 12 8))
                    ((elf-rela-p) 24)
                    (t 16)))
         (walign (if (elf-32-p) 4 8))
         (off-text (elf-align ehsize 16))
         (off-data (elf-align (+ off-text *elf-ntext*) 16))
         (off-tdata (elf-align (+ off-data *elf-ndata* *elf-neh* *elf-nlsda*) (max 16 *elf-tdata-align*)))
         (off-init (elf-align (+ off-tdata *elf-ntdata*) walign))
         (off-sym (+ off-init (* walign *elf-ninit*)))
         (off-rt (elf-align (+ off-sym (* symsize *elf-nsyms*) *elf-nstrtab*) walign))
         (off-sh (+ off-rt (* relsize (+ *elf-nrel* *elf-ninit*)))))
    (declare (type u64 ehsize shsize symsize relsize walign off-text off-data off-tdata off-init off-sym off-rt off-sh))
    (+ (elf-align (+ off-sh +elf-shstrtab-len+ +elf-shstrtab-eh-len+ +elf-shstrtab-init-len+ +elf-shstrtab-tls-len+) walign) (* 17 shsize))))

(defun elf-write (ea room)
  "the object at guest address EA, in ROOM bytes -> its size in bytes, 0 when something did not fit, said once
   then: each room too small, with what it needed"
  (declare (type u64 ea room))
  (let ((size (elf-size)))
    (declare (type u64 size))
    (when (or (= *elf-failed* 1) (> size room))
      (elf-full ".text's bytes" *elf-ntext* *elf-text-room*)
      (elf-full ".data's bytes" *elf-ndata* *elf-data-room*)
      (elf-full "the string table's bytes" *elf-nstrtab* *elf-strtab-room*)
      (elf-full "the symbols" *elf-nsyms* *elf-max-syms*)
      (elf-full "the relocations" *elf-nrel* *elf-max-relocs*)
      (elf-full ".eh_frame's bytes" *elf-neh* *elf-eh-room*)
      (elf-full ".gcc_except_table's bytes" *elf-nlsda* *elf-eh-room*)
      (elf-full "the object's bytes" size room)
      (return-from elf-write 0)))
  (let* ((is32 (elf-32-p)) (rela (elf-rela-p))
         (ehsize (if is32 52 64)) (shsize (if is32 40 64))
         (symsize (if is32 16 24))
         (relsize (cond
                    (is32 (if rela 12 8))
                    (rela 24)
                    (t 16)))
         (reltype (if rela 4 9))
         (walign (if is32 4 8))
         (base-len (if rela +elf-shstrtab-len+ +elf-shstrtab-rel-len+))
         (eh-len (if rela +elf-shstrtab-eh-len+ +elf-shstrtab-eh-rel-len+))
         (init-len (if rela +elf-shstrtab-init-len+ +elf-shstrtab-init-rel-len+))
         (ntext *elf-ntext*) (ndata *elf-ndata*) (nsyms *elf-nsyms*) (ninit *elf-ninit*)
         (ntdata *elf-ntdata*) (ntbss *elf-ntbss*)
         (nloc 1) (off-text (if is32 64 64)) (off-data (elf-align (+ off-text ntext) 16))
         (neh *elf-neh*) (nlsda *elf-nlsda*) (off-eh (+ off-data ndata)) (off-lsda (+ off-eh neh))
         (off-tdata (if (> ntdata 0) (elf-align (+ off-lsda nlsda) *elf-tdata-align*) (+ off-lsda nlsda)))
         (off-init (elf-align (+ off-tdata ntdata) walign)) (init-bytes (* walign ninit))
         (off-sym (+ off-init init-bytes)) (off-str (+ off-sym (* symsize nsyms)))
         (nreltext 0) (nreldata 0) (nreleh 0)
         (s-init (if (> neh 0) 13 10))
         (init-nm-off (if (> neh 0) (+ base-len eh-len) base-len))
         (s-tls (+ s-init (if (> ninit 0) 2 0)))
         (s-tdata (if (> ntdata 0) s-tls 0))
         (s-tbss (if (> ntbss 0) (+ s-tls (if (> ntdata 0) 1 0)) 0))
         (tls-nm-off (+ init-nm-off (if (> ninit 0) init-len 0)))
         (has-tls (if (or (> ntdata 0) (> ntbss 0)) 1 0))
         (nsh (+ s-tls (if (> ntdata 0) 1 0) (if (> ntbss 0) 1 0)))
         (nnames (+ tls-nm-off (if (/= has-tls 0) +elf-shstrtab-tls-len+ 0))))
    (declare (type u64 ehsize shsize symsize relsize reltype walign base-len eh-len init-len
                   ninit ntdata ntbss nloc off-text off-data off-tdata off-init init-bytes off-sym off-str nreltext nreldata
                   neh nlsda off-eh off-lsda nreleh s-init init-nm-off s-tls s-tdata s-tbss tls-nm-off has-tls nsh nnames))
    ;; the file's order: the null symbol, the locals (STB_LOCAL = 0), then globals & weaks (STB_GLOBAL = 1, STB_WEAK = 2)
    (elf-sym-set-file 0 0)
    (loop for k from 1 below nsyms
          when (= (ash (elf-sym-info-at k) -4) 0)
            do (elf-sym-set-file k (wrap 32 nloc)) (setq nloc (+ nloc 1)))
    (let ((g nloc))
      (declare (type u64 g))
      (loop for k from 1 below nsyms
            when (/= (ash (elf-sym-info-at k) -4) 0)
              do (elf-sym-set-file k (wrap 32 g)) (setq g (+ g 1))))
    (dotimes (k *elf-nrel*)
      (cond ((= (elf-rel-sec-at k) +elf-text+) (setq nreltext (+ nreltext 1)))
            ((= (elf-rel-sec-at k) +elf-eh+) (setq nreleh (+ nreleh 1)))
            (t (setq nreldata (+ nreldata 1)))))
    (let* ((off-rt (elf-align (+ off-str *elf-nstrtab*) walign)) (off-rd (+ off-rt (* relsize nreltext)))
           (off-re (+ off-rd (* relsize nreldata)))
           (off-ri (+ off-re (* relsize nreleh)))
           (off-sh (+ off-ri (* relsize ninit))) (off-shdr (elf-align (+ off-sh nnames) walign)))
      (declare (type u64 off-rt off-rd off-re off-ri off-sh off-shdr))
      ;; the header
      (dotimes (i (+ off-shdr (* nsh shsize))) (mem-write 8 (+ ea i) 0))
      (mem-write 8 ea #x7F) (mem-write 8 (1+ ea) #x45) (mem-write 8 (+ ea 2) #x4C) (mem-write 8 (+ ea 3) #x46)
      (mem-write 8 (+ ea 4) *elf-class*) (mem-write 8 (+ ea 5) (if (elf-be-p) 2 1)) (mem-write 8 (+ ea 6) 1)
      (elf-put 2 (+ ea 16) 1) (elf-put 2 (+ ea 18) *elf-machine*) (elf-put 4 (+ ea 20) 1)
      (if is32
          (progn
            (elf-put 4 (+ ea 32) off-shdr) (elf-put 4 (+ ea 36) *elf-flags*)
            (elf-put 2 (+ ea 40) ehsize) (elf-put 2 (+ ea 46) shsize)
            (elf-put 2 (+ ea 48) nsh) (elf-put 2 (+ ea 50) 8))
          (progn
            (elf-put 8 (+ ea 40) off-shdr) (elf-put 4 (+ ea 48) *elf-flags*)
            (elf-put 2 (+ ea 52) ehsize) (elf-put 2 (+ ea 58) shsize)
            (elf-put 2 (+ ea 60) nsh) (elf-put 2 (+ ea 62) 8)))
      ;; the sections' bytes
      (dotimes (i ntext) (mem-write 8 (+ ea off-text i) (mem-read 8 (+ *elf-text* i))))
      (dotimes (i ndata) (mem-write 8 (+ ea off-data i) (mem-read 8 (+ *elf-data* i))))
      (dotimes (i neh) (mem-write 8 (+ ea off-eh i) (mem-read 8 (+ *elf-eh-ea* i))))
      (dotimes (i nlsda) (mem-write 8 (+ ea off-lsda i) (mem-read 8 (+ *elf-lsda-ea* i))))
      (dotimes (i ntdata) (mem-write 8 (+ ea off-tdata i) (mem-read 8 (+ *elf-tdata-ea* i))))
      (loop for k from 1 below nsyms
            do (let* ((at (+ ea off-sym (* symsize (elf-sym-file-at k))))
                      (raw-sec (elf-sym-sec-at k))
                      (shndx (cond ((= raw-sec +elf-tdata+) s-tdata)
                                   ((= raw-sec +elf-tbss+) s-tbss)
                                   (t raw-sec))))
                 (declare (type u64 at shndx) (type u8 raw-sec))
                 (if is32
                     (progn
                       (elf-put 4 at (elf-sym-name-at k))
                       (elf-put 4 (+ at 4) (elf-sym-value-at k))
                       (elf-put 4 (+ at 8) (elf-sym-size-at k))
                       (mem-write 8 (+ at 12) (elf-sym-info-at k))
                       (elf-put 2 (+ at 14) shndx))
                     (progn
                       (elf-put 4 at (elf-sym-name-at k))
                       (mem-write 8 (+ at 4) (elf-sym-info-at k))
                       (elf-put 2 (+ at 6) shndx)
                       (elf-put 8 (+ at 8) (elf-sym-value-at k))
                       (elf-put 8 (+ at 16) (elf-sym-size-at k))))))
      (dotimes (i *elf-nstrtab*) (mem-write 8 (+ ea off-str i) (mem-read 8 (+ *elf-strtab* i))))
      (let ((t-at off-rt) (d-at off-rd) (e-at off-re))
        (declare (type u64 t-at d-at e-at))
        (dotimes (k *elf-nrel*)
          (let* ((sec (elf-rel-sec-at k))
                 (at (cond ((= sec +elf-text+) t-at) ((= sec +elf-eh+) e-at) (t d-at)))
                 (roff (elf-rel-offset-at k))
                 (fsym (elf-sym-file-at (elf-rel-sym-at k)))
                 (rtype (elf-rel-type-at k))
                 (radd (elf-rel-addend-at k)))
            (declare (type u8 sec) (type u64 at roff radd) (type u32 fsym) (type u16 rtype))
            ;; SHT_REL stores addends in place in the target section word
            (when (and (not rela) (/= radd 0))
              (let ((dst (+ ea (cond ((= sec +elf-text+) off-text) ((= sec +elf-eh+) off-eh) (t off-data)) roff)))
                (declare (type u64 dst))
                (elf-put 4 dst (wrap 32 (+ (elf-get4 dst) (wrap 32 radd))))))
            (if is32
                (progn
                  (elf-put 4 (+ ea at) roff)
                  (elf-put 4 (+ ea at 4) (logior (ash fsym 8) (logand rtype #xFF)))
                  (when rela (elf-put 4 (+ ea at 8) radd)))
                (progn
                  (elf-put 8 (+ ea at) roff)
                  (elf-put 8 (+ ea at 8) (logior (ash fsym 32) rtype))
                  (when rela (elf-put 8 (+ ea at 16) radd))))
            (cond ((= sec +elf-text+) (setq t-at (+ t-at relsize)))
                  ((= sec +elf-eh+) (setq e-at (+ e-at relsize)))
                  (t (setq d-at (+ d-at relsize)))))))
      (dotimes (k ninit)
        (let ((at (+ ea off-ri (* k relsize)))
              (roff (* k walign))
              (fsym (elf-sym-file-at (aref *elf-init-sym* k)))
              (rtype (aref *elf-init-type* k)))
          (declare (type u64 at roff) (type u32 fsym) (type u16 rtype))
          (if is32
              (progn
                (elf-put 4 at roff)
                (elf-put 4 (+ at 4) (logior (ash fsym 8) (logand rtype #xFF)))
                (when rela (elf-put 4 (+ at 8) 0)))
              (progn
                (elf-put 8 at roff)
                (elf-put 8 (+ at 8) (logior (ash fsym 32) rtype))
                (when rela (elf-put 8 (+ at 16) 0))))))
      (if rela (elf-put-shstrtab (+ ea off-sh)) (elf-put-shstrtab-rel (+ ea off-sh)))
      (when (> neh 0)
        (if rela
            (elf-put-shstrtab-eh (+ ea off-sh base-len))
            (elf-put-shstrtab-eh-rel (+ ea off-sh base-len))))
      (when (> ninit 0)
        (if rela
            (elf-put-shstrtab-init (+ ea off-sh init-nm-off))
            (elf-put-shstrtab-init-rel (+ ea off-sh init-nm-off))))
      (when (/= has-tls 0)
        (elf-put-shstrtab-tls (+ ea off-sh tls-nm-off)))
      (let ((sh (+ ea off-shdr))
            (nm-rd (if rela 45 44)) (nm-sh (if rela 56 54)) (nm-gn (if rela 66 64)))
        (declare (type u64 sh nm-rd nm-sh nm-gn))
        (elf-shdr (+ sh (* 1 shsize)) 1 1 6 off-text ntext 0 0 16 0)                    ; .text, AX
        (elf-shdr (+ sh (* 2 shsize)) 7 1 3 off-data ndata 0 0 8 0)                     ; .data, WA
        (elf-shdr (+ sh (* 3 shsize)) 13 8 3 off-data *elf-nbss* 0 0 *elf-bss-align* 0) ; .bss, WA, no bytes
        (elf-shdr (+ sh (* 4 shsize)) 18 2 0 off-sym (* symsize nsyms) 5 nloc walign symsize) ; .symtab
        (elf-shdr (+ sh (* 5 shsize)) 26 3 0 off-str *elf-nstrtab* 0 0 1 0)             ; .strtab
        (elf-shdr (+ sh (* 6 shsize)) 34 reltype #x40 off-rt (* relsize nreltext) 4 1 walign relsize) ; .rel(a).text
        (elf-shdr (+ sh (* 7 shsize)) nm-rd reltype #x40 off-rd (* relsize nreldata) 4 2 walign relsize) ; .rel(a).data
        (elf-shdr (+ sh (* 8 shsize)) nm-sh 3 0 off-sh nnames 0 0 1 0)                  ; .shstrtab
        (elf-shdr (+ sh (* 9 shsize)) nm-gn 1 0 off-sh 0 0 0 1 0)                       ; .note.GNU-stack, no flags
        (when (> neh 0)
          (elf-shdr (+ sh (* 10 shsize)) base-len 1 2 off-eh neh 0 0 walign 0)               ; .eh_frame, A
          (elf-shdr (+ sh (* 11 shsize)) (+ base-len 10) 1 2 off-lsda nlsda 0 0 1 0)         ; .gcc_except_table, A
          (elf-shdr (+ sh (* 12 shsize)) (+ base-len 28) reltype #x40 off-re (* relsize nreleh) 4 10 walign relsize)) ; .rel(a).eh_frame
        (when (> ninit 0)
          (elf-shdr (+ sh (* s-init shsize)) init-nm-off 14 3 off-init init-bytes 0 0 walign walign) ; .init_array, WA
          (elf-shdr (+ sh (* (1+ s-init) shsize)) (+ init-nm-off 12) reltype #x40 off-ri (* relsize ninit) 4 s-init walign relsize)) ; .rel(a).init_array
        (when (> ntdata 0)
          (elf-shdr (+ sh (* s-tdata shsize)) tls-nm-off 1 #x403 off-tdata ntdata 0 0 *elf-tdata-align* 0)) ; .tdata, WAT
        (when (> ntbss 0)
          (elf-shdr (+ sh (* s-tbss shsize)) (+ tls-nm-off 7) 8 #x403 (+ off-tdata ntdata) ntbss 0 0 *elf-tbss-align* 0))) ; .tbss, WAT, NOBITS
      (+ off-shdr (* nsh shsize)))))

;;; ---- zero-copy streaming ELF object writer (avoids duplicating .text + .data into +aot-out+) -------

(declaim (type u64 *elf-st-off-text* *elf-st-off-data* *elf-st-off-eh* *elf-st-off-lsda*
               *elf-st-off-tdata* *elf-st-off-init* *elf-st-off-sym* *elf-st-off-str*
               *elf-st-off-rt* *elf-st-off-rd* *elf-st-off-re* *elf-st-off-ri*
               *elf-st-off-sh* *elf-st-off-shdr* *elf-st-total*
               *elf-st-nloc* *elf-st-nreltext* *elf-st-nreldata* *elf-st-nreleh*
               *elf-st-symsize* *elf-st-relsize* *elf-st-s-tdata* *elf-st-s-tbss*
               *elf-st-nsh* *elf-st-nnames*)
         (type u32 *elf-st-cur*))
(defparameter *elf-st-off-text* 0)
(defparameter *elf-st-off-data* 0)
(defparameter *elf-st-off-eh* 0)
(defparameter *elf-st-off-lsda* 0)
(defparameter *elf-st-off-tdata* 0)
(defparameter *elf-st-off-init* 0)
(defparameter *elf-st-off-sym* 0)
(defparameter *elf-st-off-str* 0)
(defparameter *elf-st-off-rt* 0)
(defparameter *elf-st-off-rd* 0)
(defparameter *elf-st-off-re* 0)
(defparameter *elf-st-off-ri* 0)
(defparameter *elf-st-off-sh* 0)
(defparameter *elf-st-off-shdr* 0)
(defparameter *elf-st-total* 0)
(defparameter *elf-st-nloc* 0)
(defparameter *elf-st-nreltext* 0)
(defparameter *elf-st-nreldata* 0)
(defparameter *elf-st-nreleh* 0)
(defparameter *elf-st-symsize* 0)
(defparameter *elf-st-relsize* 0)
(defparameter *elf-st-s-tdata* 0)
(defparameter *elf-st-s-tbss* 0)
(defparameter *elf-st-nsh* 0)
(defparameter *elf-st-nnames* 0)
(defparameter *elf-st-cur* 0)

(defun elf-stream-prepare ()
  "plan section offsets and symbol ordering for zero-copy ELF streaming -> total file bytes, or 0 on overflow"
  (when (= *elf-failed* 1)
    (elf-full ".text's bytes" *elf-ntext* *elf-text-room*)
    (elf-full ".data's bytes" *elf-ndata* *elf-data-room*)
    (elf-full "the string table's bytes" *elf-nstrtab* *elf-strtab-room*)
    (elf-full "the symbols" *elf-nsyms* *elf-max-syms*)
    (elf-full "the relocations" *elf-nrel* *elf-max-relocs*)
    (elf-full ".eh_frame's bytes" *elf-neh* *elf-eh-room*)
    (elf-full ".gcc_except_table's bytes" *elf-nlsda* *elf-eh-room*)
    (return-from elf-stream-prepare 0))
  (let* ((is32 (elf-32-p)) (rela (elf-rela-p))
         (shsize (if is32 40 64)) (symsize (if is32 16 24))
         (relsize (cond
                    (is32 (if rela 12 8))
                    (rela 24)
                    (t 16)))
         (walign (if is32 4 8))
         (base-len (if rela +elf-shstrtab-len+ +elf-shstrtab-rel-len+))
         (eh-len (if rela +elf-shstrtab-eh-len+ +elf-shstrtab-eh-rel-len+))
         (init-len (if rela +elf-shstrtab-init-len+ +elf-shstrtab-init-rel-len+))
         (ntext *elf-ntext*) (ndata *elf-ndata*) (nsyms *elf-nsyms*) (ninit *elf-ninit*)
         (ntdata *elf-ntdata*) (ntbss *elf-ntbss*) (neh *elf-neh*) (nlsda *elf-nlsda*)
         (nloc 1) (off-text 64) (off-data (elf-align (+ off-text ntext) 16))
         (off-eh (+ off-data ndata)) (off-lsda (+ off-eh neh))
         (off-tdata (if (> ntdata 0) (elf-align (+ off-lsda nlsda) *elf-tdata-align*) (+ off-lsda nlsda)))
         (off-init (elf-align (+ off-tdata ntdata) walign)) (init-bytes (* walign ninit))
         (off-sym (+ off-init init-bytes)) (off-str (+ off-sym (* symsize nsyms)))
         (nreltext 0) (nreldata 0) (nreleh 0)
         (s-init (if (> neh 0) 13 10))
         (init-nm-off (if (> neh 0) (+ base-len eh-len) base-len))
         (s-tls (+ s-init (if (> ninit 0) 2 0)))
         (s-tdata (if (> ntdata 0) s-tls 0))
         (s-tbss (if (> ntbss 0) (+ s-tls (if (> ntdata 0) 1 0)) 0))
         (tls-nm-off (+ init-nm-off (if (> ninit 0) init-len 0)))
         (has-tls (if (or (> ntdata 0) (> ntbss 0)) 1 0))
         (nsh (+ s-tls (if (> ntdata 0) 1 0) (if (> ntbss 0) 1 0)))
         (nnames (+ tls-nm-off (if (/= has-tls 0) +elf-shstrtab-tls-len+ 0))))
    (declare (type u64 shsize symsize relsize walign base-len eh-len init-len
                   ninit ntdata ntbss neh nlsda nloc off-text off-data off-eh off-lsda off-tdata
                   off-init init-bytes off-sym off-str nreltext nreldata nreleh s-init init-nm-off
                   s-tls s-tdata s-tbss tls-nm-off has-tls nsh nnames))
    (elf-sym-set-file 0 0)
    (loop for k from 1 below nsyms
          when (= (ash (elf-sym-info-at k) -4) 0)
            do (elf-sym-set-file k (wrap 32 nloc)) (setq nloc (+ nloc 1)))
    (let ((g nloc))
      (declare (type u64 g))
      (loop for k from 1 below nsyms
            when (/= (ash (elf-sym-info-at k) -4) 0)
              do (elf-sym-set-file k (wrap 32 g)) (setq g (+ g 1))))
    (dotimes (k *elf-nrel*)
      (let ((sec (elf-rel-sec-at k)))
        (declare (type u8 sec))
        (cond ((= sec +elf-text+) (setq nreltext (+ nreltext 1)))
              ((= sec +elf-eh+) (setq nreleh (+ nreleh 1)))
              (t (setq nreldata (+ nreldata 1))))
        ;; SHT_REL stores addends in place in the target section buffer before streaming it out
        (when (and (not rela) (/= (elf-rel-addend-at k) 0))
          (let ((dst (+ (cond ((= sec +elf-text+) *elf-text*)
                              ((= sec +elf-eh+) *elf-eh-ea*)
                              (t *elf-data*))
                        (elf-rel-offset-at k))))
            (declare (type u64 dst))
            (elf-put 4 dst (wrap 32 (+ (elf-get4 dst) (wrap 32 (elf-rel-addend-at k)))))))))
    (let* ((off-rt (elf-align (+ off-str *elf-nstrtab*) walign))
           (off-rd (+ off-rt (* relsize nreltext)))
           (off-re (+ off-rd (* relsize nreldata)))
           (off-ri (+ off-re (* relsize nreleh)))
           (off-sh (+ off-ri (* relsize ninit)))
           (off-shdr (elf-align (+ off-sh nnames) walign))
           (total (+ off-shdr (* nsh shsize))))
      (declare (type u64 off-rt off-rd off-re off-ri off-sh off-shdr total))
      (setq *elf-st-off-text* off-text *elf-st-off-data* off-data *elf-st-off-eh* off-eh
            *elf-st-off-lsda* off-lsda *elf-st-off-tdata* off-tdata *elf-st-off-init* off-init
            *elf-st-off-sym* off-sym *elf-st-off-str* off-str *elf-st-off-rt* off-rt
            *elf-st-off-rd* off-rd *elf-st-off-re* off-re *elf-st-off-ri* off-ri
            *elf-st-off-sh* off-sh *elf-st-off-shdr* off-shdr *elf-st-total* total
            *elf-st-nloc* nloc *elf-st-nreltext* nreltext *elf-st-nreldata* nreldata
            *elf-st-nreleh* nreleh *elf-st-symsize* symsize *elf-st-relsize* relsize
            *elf-st-s-tdata* s-tdata *elf-st-s-tbss* s-tbss *elf-st-nsh* nsh *elf-st-nnames* nnames)
      total)))

(defun elf-stream-header (ea)
  "write the 64-byte ELF header (+ pad to .text) at EA -> 64"
  (declare (type u64 ea))
  (let* ((is32 (elf-32-p)) (ehsize (if is32 52 64)) (shsize (if is32 40 64)))
    (declare (type u64 ehsize shsize))
    (dotimes (i 64) (mem-write 8 (+ ea i) 0))
    (mem-write 8 ea #x7F) (mem-write 8 (+ ea 1) #x45) (mem-write 8 (+ ea 2) #x4C) (mem-write 8 (+ ea 3) #x46)
    (mem-write 8 (+ ea 4) *elf-class*) (mem-write 8 (+ ea 5) (if (elf-be-p) 2 1)) (mem-write 8 (+ ea 6) 1)
    (elf-put 2 (+ ea 16) 1) (elf-put 2 (+ ea 18) *elf-machine*) (elf-put 4 (+ ea 20) 1)
    (if is32
        (progn
          (elf-put 4 (+ ea 32) *elf-st-off-shdr*) (elf-put 4 (+ ea 36) *elf-flags*)
          (elf-put 2 (+ ea 40) ehsize) (elf-put 2 (+ ea 46) shsize)
          (elf-put 2 (+ ea 48) *elf-st-nsh*) (elf-put 2 (+ ea 50) 8))
        (progn
          (elf-put 8 (+ ea 40) *elf-st-off-shdr*) (elf-put 4 (+ ea 48) *elf-flags*)
          (elf-put 2 (+ ea 52) ehsize) (elf-put 2 (+ ea 58) shsize)
          (elf-put 2 (+ ea 60) *elf-st-nsh*) (elf-put 2 (+ ea 62) 8))))
  64)

(defun elf-stream-sym-chunk (ea globals start max-bytes)
  "encode a chunk of .symtab entries into EA (at most MAX-BYTES): GLOBALS=0 null+locals, GLOBALS=1 globals/weaks;
   starts from symbol index START, updates *ELF-ST-CUR* to next index -> bytes written"
  (declare (type u64 ea max-bytes) (type u8 globals) (type u32 start))
  (let ((is32 (elf-32-p)) (symsize *elf-st-symsize*) (pos 0) (k start) (nsyms *elf-nsyms*)
        (s-tdata *elf-st-s-tdata*) (s-tbss *elf-st-s-tbss*))
    (declare (type u64 symsize pos s-tdata s-tbss) (type u32 k nsyms))
    (when (and (= globals 0) (= k 0) (<= symsize max-bytes))
      (dotimes (i symsize) (mem-write 8 (+ ea i) 0))
      (setq pos symsize k 1))
    (loop while (and (< k nsyms) (<= (+ pos symsize) max-bytes))
          do (let ((is-g (if (/= (ash (elf-sym-info-at k) -4) 0) 1 0)))
               (declare (type u8 is-g))
               (when (= is-g globals)
                 (let* ((at (+ ea pos))
                        (raw-sec (elf-sym-sec-at k))
                        (shndx (cond ((= raw-sec +elf-tdata+) s-tdata)
                                     ((= raw-sec +elf-tbss+) s-tbss)
                                     (t raw-sec))))
                   (declare (type u64 at shndx) (type u8 raw-sec))
                   (dotimes (i symsize) (mem-write 8 (+ at i) 0))
                   (if is32
                       (progn
                         (elf-put 4 at (elf-sym-name-at k))
                         (elf-put 4 (+ at 4) (elf-sym-value-at k))
                         (elf-put 4 (+ at 8) (elf-sym-size-at k))
                         (mem-write 8 (+ at 12) (elf-sym-info-at k))
                         (elf-put 2 (+ at 14) shndx))
                       (progn
                         (elf-put 4 at (elf-sym-name-at k))
                         (mem-write 8 (+ at 4) (elf-sym-info-at k))
                         (elf-put 2 (+ at 6) shndx)
                         (elf-put 8 (+ at 8) (elf-sym-value-at k))
                         (elf-put 8 (+ at 16) (elf-sym-size-at k)))))
                 (setq pos (+ pos symsize))))
             (setq k (+ k 1)))
    (setq *elf-st-cur* k)
    pos))

(defun elf-stream-rel-chunk (ea want-sec start max-bytes)
  "encode a chunk of relocations for WANT-SEC (+elf-text+, +elf-data+, or +elf-eh+) into EA -> bytes written"
  (declare (type u64 ea max-bytes) (type u8 want-sec) (type u32 start))
  (let ((is32 (elf-32-p)) (rela (elf-rela-p)) (relsize *elf-st-relsize*)
        (pos 0) (k start) (nrel *elf-nrel*))
    (declare (type u64 relsize pos) (type u32 k nrel))
    (loop while (and (< k nrel) (<= (+ pos relsize) max-bytes))
          do (let* ((sec (elf-rel-sec-at k))
                    (match (cond ((= want-sec +elf-text+) (= sec +elf-text+))
                                 ((= want-sec +elf-eh+) (= sec +elf-eh+))
                                 (t (and (/= sec +elf-text+) (/= sec +elf-eh+))))))
               (declare (type u8 sec))
               (when match
                 (let ((at (+ ea pos))
                       (roff (elf-rel-offset-at k))
                       (fsym (elf-sym-file-at (elf-rel-sym-at k)))
                       (rtype (elf-rel-type-at k))
                       (radd (elf-rel-addend-at k)))
                   (declare (type u64 at roff radd) (type u32 fsym) (type u16 rtype))
                   (if is32
                       (progn
                         (elf-put 4 at roff)
                         (elf-put 4 (+ at 4) (logior (ash fsym 8) (logand rtype #xFF)))
                         (when rela (elf-put 4 (+ at 8) radd)))
                       (progn
                         (elf-put 8 at roff)
                         (elf-put 8 (+ at 8) (logior (ash fsym 32) rtype))
                         (when rela (elf-put 8 (+ at 16) radd)))))
                 (setq pos (+ pos relsize))))
             (setq k (+ k 1)))
    (setq *elf-st-cur* k)
    pos))

(defun elf-stream-init-rel-chunk (ea)
  "encode all .init_array relocations at EA -> bytes written"
  (declare (type u64 ea))
  (let* ((is32 (elf-32-p)) (rela (elf-rela-p)) (relsize *elf-st-relsize*)
         (walign (if is32 4 8)) (ninit *elf-ninit*))
    (declare (type u64 relsize walign ninit))
    (dotimes (k ninit)
      (let ((at (+ ea (* k relsize))) (roff (* k walign))
            (fsym (elf-sym-file-at (aref *elf-init-sym* k))) (rtype (aref *elf-init-type* k)))
        (declare (type u64 at roff) (type u32 fsym) (type u16 rtype))
        (if is32
            (progn (elf-put 4 at roff)
                   (elf-put 4 (+ at 4) (logior (ash fsym 8) (logand rtype #xFF)))
                   (when rela (elf-put 4 (+ at 8) 0)))
            (progn (elf-put 8 at roff)
                   (elf-put 8 (+ at 8) (logior (ash fsym 32) rtype))
                   (when rela (elf-put 8 (+ at 16) 0))))))
    (* relsize ninit)))

(defun elf-stream-tail (ea)
  "encode .shstrtab + alignment pad + all section headers at EA -> bytes written"
  (declare (type u64 ea))
  (let* ((is32 (elf-32-p)) (rela (elf-rela-p))
         (shsize (if is32 40 64)) (reltype (if rela 4 9)) (walign (if is32 4 8))
         (base-len (if rela +elf-shstrtab-len+ +elf-shstrtab-rel-len+))
         (eh-len (if rela +elf-shstrtab-eh-len+ +elf-shstrtab-eh-rel-len+))
         (init-len (if rela +elf-shstrtab-init-len+ +elf-shstrtab-init-rel-len+))
         (neh *elf-neh*) (nlsda *elf-nlsda*) (ninit *elf-ninit*) (ntdata *elf-ntdata*) (ntbss *elf-ntbss*)
         (s-init (if (> neh 0) 13 10))
         (init-nm-off (if (> neh 0) (+ base-len eh-len) base-len))
         (tls-nm-off (+ init-nm-off (if (> ninit 0) init-len 0)))
         (has-tls (if (or (> ntdata 0) (> ntbss 0)) 1 0))
         (pad-sh (- *elf-st-off-shdr* *elf-st-off-sh*))
         (tail-bytes (+ pad-sh (* *elf-st-nsh* shsize)))
         (sh (+ ea pad-sh))
         (nm-rd (if rela 45 44)) (nm-sh (if rela 56 54)) (nm-gn (if rela 66 64)))
    (declare (type u64 shsize reltype walign base-len eh-len init-len neh nlsda ninit ntdata ntbss
                   s-init init-nm-off tls-nm-off has-tls pad-sh tail-bytes sh nm-rd nm-sh nm-gn))
    (dotimes (i tail-bytes) (mem-write 8 (+ ea i) 0))
    (if rela (elf-put-shstrtab ea) (elf-put-shstrtab-rel ea))
    (when (> neh 0)
      (if rela (elf-put-shstrtab-eh (+ ea base-len)) (elf-put-shstrtab-eh-rel (+ ea base-len))))
    (when (> ninit 0)
      (if rela (elf-put-shstrtab-init (+ ea init-nm-off)) (elf-put-shstrtab-init-rel (+ ea init-nm-off))))
    (when (/= has-tls 0)
      (elf-put-shstrtab-tls (+ ea tls-nm-off)))
    (elf-shdr (+ sh (* 1 shsize)) 1 1 6 *elf-st-off-text* *elf-ntext* 0 0 16 0)
    (elf-shdr (+ sh (* 2 shsize)) 7 1 3 *elf-st-off-data* *elf-ndata* 0 0 8 0)
    (elf-shdr (+ sh (* 3 shsize)) 13 8 3 *elf-st-off-data* *elf-nbss* 0 0 *elf-bss-align* 0)
    (elf-shdr (+ sh (* 4 shsize)) 18 2 0 *elf-st-off-sym* (* *elf-st-symsize* *elf-nsyms*) 5 *elf-st-nloc* walign *elf-st-symsize*)
    (elf-shdr (+ sh (* 5 shsize)) 26 3 0 *elf-st-off-str* *elf-nstrtab* 0 0 1 0)
    (elf-shdr (+ sh (* 6 shsize)) 34 reltype #x40 *elf-st-off-rt* (* *elf-st-relsize* *elf-st-nreltext*) 4 1 walign *elf-st-relsize*)
    (elf-shdr (+ sh (* 7 shsize)) nm-rd reltype #x40 *elf-st-off-rd* (* *elf-st-relsize* *elf-st-nreldata*) 4 2 walign *elf-st-relsize*)
    (elf-shdr (+ sh (* 8 shsize)) nm-sh 3 0 *elf-st-off-sh* *elf-st-nnames* 0 0 1 0)
    (elf-shdr (+ sh (* 9 shsize)) nm-gn 1 0 *elf-st-off-sh* 0 0 0 1 0)
    (when (> neh 0)
      (elf-shdr (+ sh (* 10 shsize)) base-len 1 2 *elf-st-off-eh* neh 0 0 walign 0)
      (elf-shdr (+ sh (* 11 shsize)) (+ base-len 10) 1 2 *elf-st-off-lsda* nlsda 0 0 1 0)
      (elf-shdr (+ sh (* 12 shsize)) (+ base-len 28) reltype #x40 *elf-st-off-re* (* *elf-st-relsize* *elf-st-nreleh*) 4 10 walign *elf-st-relsize*))
    (when (> ninit 0)
      (elf-shdr (+ sh (* s-init shsize)) init-nm-off 14 3 *elf-st-off-init* (* walign ninit) 0 0 walign walign)
      (elf-shdr (+ sh (* (+ s-init 1) shsize)) (+ init-nm-off 12) reltype #x40 *elf-st-off-ri* (* *elf-st-relsize* ninit) 4 s-init walign *elf-st-relsize*))
    (when (> ntdata 0)
      (elf-shdr (+ sh (* *elf-st-s-tdata* shsize)) tls-nm-off 1 #x403 *elf-st-off-tdata* ntdata 0 0 *elf-tdata-align* 0))
    (when (> ntbss 0)
      (elf-shdr (+ sh (* *elf-st-s-tbss* shsize)) (+ tls-nm-off 7) 8 #x403 (+ *elf-st-off-tdata* ntdata) ntbss 0 0 *elf-tbss-align* 0))
    tail-bytes))

;; Optional DWARF hooks overridden by tools/cbcaot/dwarf.lisp when loaded.
(declaim (notinline dwarf-active-p dwarf-reset dwarf-set-tables dwarf-parse-trailer dwarf-record-block
                    dwarf-record-func dwarf-append-exe dwarf-append-so))
(defun dwarf-active-p () 0)
(defun dwarf-reset () nil)
(defun dwarf-set-tables (base) (declare (type u64 base) (ignore base)) nil)
(defun dwarf-parse-trailer (at end) (declare (type u64 at end) (ignore at end)) nil)
(defun dwarf-record-block (w0 n text-at block-len ipos)
  (declare (type u32 w0 n text-at block-len) (type (simple-array u32 (64)) ipos)
           (ignore w0 n text-at block-len ipos))
  nil)
(defun dwarf-record-func (name-ea name-len w0 text-off)
  (declare (type u64 name-ea) (type u32 name-len w0 text-off)
           (ignore name-ea name-len w0 text-off))
  nil)
(defun dwarf-append-exe (ea size room text-vaddr ftext ntext)
  (declare (type u64 ea size room text-vaddr ftext) (type u32 ntext)
           (ignore ea room text-vaddr ftext ntext))
  size)
(defun dwarf-append-so (ea off-shstr off-shdr off-text text-size total-size room)
  (declare (type u64 ea off-shstr off-shdr off-text total-size room) (type u32 text-size)
           (ignore ea off-shstr off-shdr off-text text-size room))
  total-size)
