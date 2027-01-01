;;;; machout.lisp - a Mach-O 64-bit relocatable object (.o) for x86-64 or arm64, written from elfout's tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Another object format writer beside elfout.lisp and coffout.lisp, reading
;;;; the exact same section, symbol, string and relocation tables populated via
;;;; elf-reset / elf-text-byte / elf-data-byte / elf-bss / elf-symbol / elf-reloc:
;;;;
;;;;   (macho-write ea room)  write a Mach-O 64 relocatable object at guest address
;;;;                          EA in ROOM bytes -> its size, or 0 on overflow/refusal
;;;;
;;;; Supports CPU_TYPE_X86_64 (0x01000007) and CPU_TYPE_ARM64 (0x0100000C),
;;;; including ARM64_RELOC_ADDEND pairing for non-zero addends and the Mach-O
;;;; leading-underscore C symbol naming convention.

(in-package :elfout)

(defconstant +macho-magic-64+ #xFEEDFACF)
(defconstant +macho-cpu-x86-64+ #x01000007)
(defconstant +macho-cpu-arm64+ #x0100000C)
(defconstant +macho-filetype-object+ 1)
(defconstant +macho-lc-symtab+ 2)
(defconstant +macho-lc-segment-64+ #x19)

;; X86_64_RELOC_*
(defconstant +macho-x86-unsigned+ 0)
(defconstant +macho-x86-signed+ 1)
(defconstant +macho-x86-branch+ 2)
(defconstant +macho-x86-tlv+ 9)

;; ARM64_RELOC_*
(defconstant +macho-arm64-unsigned+ 0)
(defconstant +macho-arm64-branch26+ 2)
(defconstant +macho-arm64-page21+ 3)
(defconstant +macho-arm64-pageoff12+ 4)
(defconstant +macho-arm64-tlvp-page21+ 8)
(defconstant +macho-arm64-tlvp-pageoff12+ 9)
(defconstant +macho-arm64-addend+ 10)

;; section types, the low byte of section_64's flags (<mach-o/loader.h>)
(defconstant +macho-s-zerofill+ #x01)
(defconstant +macho-s-mod-init-func-pointers+ #x09 "__mod_init_func: dyld calls each of its functions before main")
(defconstant +macho-s-thread-local-regular+ #x11 "__thread_data: the initial bytes of each thread's block")
(defconstant +macho-s-thread-local-zerofill+ #x12 "__thread_bss: its zeroed bytes after those")
(defconstant +macho-s-thread-local-variables+ #x13 "__thread_vars: a descriptor {function, key, offset} an object")

;; n_desc of a weak symbol (<mach-o/nlist.h>)
(defconstant +macho-n-weak-ref+ #x40)
(defconstant +macho-n-weak-def+ #x80)

(defconstant +macho-tlv-bytes+ 24 "a descriptor's three 64-bit words")
(defconstant +macho-tlv-init-len+ (length "$tlv$init"))
(defconstant +macho-tlv-bootstrap-len+ (length "_tlv_bootstrap"))

(defun macho-tls-sym-p (k)
  "whether symbol K is a thread-local object that this file defines"
  (declare (type u32 k))
  (let ((sec (elf-sym-sec-at k)))
    (declare (type u8 sec))
    (or (= sec +elf-tdata+) (= sec +elf-tbss+))))

(defun macho-get (n ea)
  (declare (type u32 n) (type u64 ea))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (i n) (setq v (logior v (ash (mem-read 8 (+ ea i)) (* 8 i)))))
    v))

(defun macho-log2 (n)
  (declare (type u32 n))
  (if (<= n 1) 0 (- (integer-length n) 1)))

(defun macho-sym-len (k)
  (declare (type u32 k))
  (let ((base (+ *elf-strtab* (elf-sym-name-at k))) (n 0))
    (declare (type u64 base) (type u32 n))
    (loop (when (or (= (mem-read 8 (+ base n)) 0) (>= n 4096)) (return n))
          (setq n (+ n 1)))))

(defun macho-cpu-type ()
  (cond ((= *elf-machine* +em-x86-64+) +macho-cpu-x86-64+)
        ((= *elf-machine* +em-aarch64+) +macho-cpu-arm64+)
        (t 0)))

(defun macho-cpu-subtype ()
  (if (= *elf-machine* +em-x86-64+) 3 0))

(defun macho-reloc-info (etype)
  "packed (pcrel<<0 | len<<1 | type<<4) for Mach-O, or #xFF if unsupported"
  (declare (type u16 etype))
  (cond ((= *elf-machine* +em-x86-64+)
         (cond ((= etype +r-x86-64-64+) (logior (ash +macho-x86-unsigned+ 4) (ash 3 1) 0))
               ((= etype +r-x86-64-pc32+) (logior (ash +macho-x86-signed+ 4) (ash 2 1) 1))
               ((= etype +r-x86-64-plt32+) (logior (ash +macho-x86-branch+ 4) (ash 2 1) 1))
               ((= etype +r-x86-64-gottpoff+) (logior (ash +macho-x86-tlv+ 4) (ash 2 1) 1))
               (t #xFF)))
        ((= *elf-machine* +em-aarch64+)
         (cond ((= etype +r-aarch64-abs64+) (logior (ash +macho-arm64-unsigned+ 4) (ash 3 1) 0))
               ((or (= etype +r-aarch64-call26+) (= etype +r-aarch64-jump26+))
                (logior (ash +macho-arm64-branch26+ 4) (ash 2 1) 1))
               ((= etype +r-aarch64-adr-prel-pg-hi21+)
                (logior (ash +macho-arm64-page21+ 4) (ash 2 1) 1))
               ((= etype +r-aarch64-add-abs-lo12-nc+)
                (logior (ash +macho-arm64-pageoff12+ 4) (ash 2 1) 0))
               ((= etype +r-aarch64-tlsie-adr-gottprel-page21+)
                (logior (ash +macho-arm64-tlvp-page21+ 4) (ash 2 1) 1))
               ((= etype +r-aarch64-tlsie-ld64-gottprel-lo12-nc+)
                (logior (ash +macho-arm64-tlvp-pageoff12+ 4) (ash 2 1) 0))
               (t #xFF)))
        (t #xFF)))

(defun macho-needs-addend-p (etype addend)
  "true when an ARM64 Mach-O relocation requires a preceding ARM64_RELOC_ADDEND entry"
  (declare (type u16 etype) (type u64 addend))
  (and (= *elf-machine* +em-aarch64+)
       (/= addend 0)
       (or (= etype +r-aarch64-adr-prel-pg-hi21+) (= etype +r-aarch64-add-abs-lo12-nc+))))

(defun macho-pointer-reloc (at place sym)
  "the relocation_info at AT: the 64-bit word at PLACE of its section is the address of nlist symbol SYM"
  (declare (type u64 at place) (type u32 sym))
  (elf-put 4 at place)
  (elf-put 4 (+ at 4) (logior sym (ash 3 25) (ash 1 27)))   ; UNSIGNED, 8 bytes, external: type 0 on both CPUs
  nil)

(defun macho-nlist (at strtab strx ntype sect desc value)
  "the nlist_64 at AT, and the '_' that starts its name at STRX of the string table STRTAB"
  (declare (type u64 at strtab strx value) (type u8 ntype sect) (type u16 desc))
  (elf-put 4 at strx)
  (mem-write 8 (+ at 4) ntype)
  (mem-write 8 (+ at 5) sect)
  (elf-put 2 (+ at 6) desc)
  (elf-put 8 (+ at 8) value)
  (mem-write 8 (+ strtab strx) 95)
  nil)

(defmacro macho-name (ea name)
  "NAME's characters at EA; the bytes after it are 0 already"
  (let ((p (gensym "P")))
    `(let ((,p ,ea))
       (declare (type u64 ,p))
       ,@(loop for c across name for i from 0 collect `(mem-write 8 (+ ,p ,i) ,(char-code c))))))

(defmacro macho-section (ea seg sect addr size off align reloff nreloc flags)
  "the 80-byte section_64 at EA, named SEG,SECT"
  `(progn (macho-name ,ea ,sect) (macho-name (+ ,ea 16) ,seg)
          (macho-sect64 ,ea ,addr ,size ,off ,align ,reloff ,nreloc ,flags)))

(defun macho-sect64 (ea addr size off align reloff nreloc flags)
  "write the numeric fields of an 80-byte section_64 at EA (MACHO-SECTION writes the names)"
  (declare (type u64 ea addr size) (type u32 off align reloff nreloc flags))
  (elf-put 8 (+ ea 32) addr)
  (elf-put 8 (+ ea 40) size)
  (elf-put 4 (+ ea 48) off)
  (elf-put 4 (+ ea 52) align)
  (elf-put 4 (+ ea 56) reloff)
  (elf-put 4 (+ ea 60) nreloc)
  (elf-put 4 (+ ea 64) flags)
  nil)

(defun macho-write (ea room)
  "write the Mach-O 64 relocatable object at guest address EA in ROOM bytes -> size in bytes, 0 on error.
   __text, __data and __bss always; the constructors' pointers and the thread-local sections where there are any,
   between __data and __bss, which is last as every zero-filled section must be"
  (declare (type u64 ea room))
  (let ((cputype (macho-cpu-type)))
    (declare (type u32 cputype))
    (when (= cputype 0)
      (host-write-string "machout: unsupported machine ")
      (host-write-udec *elf-machine*) (host-newline)
      (return-from macho-write 0))
    (when (= *elf-failed* 1)
      (elf-full ".text's bytes" *elf-ntext* *elf-text-room*)
      (elf-full ".data's bytes" *elf-ndata* *elf-data-room*)
      (elf-full "the string table's bytes" *elf-nstrtab* *elf-strtab-room*)
      (elf-full "the symbols" *elf-nsyms* *elf-max-syms*)
      (elf-full "the relocations" *elf-nrel* *elf-max-relocs*)
      (elf-full "the constructors" *elf-ninit* +elf-max-init+)
      (return-from macho-write 0))
    (let ((mreltext 0) (mreldata 0) (str-size 1) (bad-rel 0) (nvar 0))
      (declare (type u64 mreltext mreldata str-size) (type u8 bad-rel) (type u32 nvar))
      (dotimes (k *elf-nrel*)
        (let* ((etype (elf-rel-type-at k))
               (addend (elf-rel-addend-at k))
               (cnt (if (macho-needs-addend-p etype addend) 2 1)))
          (declare (type u16 etype) (type u64 addend) (type u8 cnt))
          (when (= (macho-reloc-info etype) #xFF) (setq bad-rel 1))
          (if (= (elf-rel-sec-at k) +elf-text+)
              (setq mreltext (+ mreltext cnt))
              (setq mreldata (+ mreldata cnt)))))
      (when (= bad-rel 1)
        (host-write-string "machout: unsupported relocation type for Mach-O 64") (host-newline)
        (return-from macho-write 0))
      ;; String table: leading NUL, then '_' + name + NUL for every symbol; a thread-local object of this file has
      ;; a second symbol, NAME$tlv$init, and all of them together dyld's __tlv_bootstrap
      (loop for k from 1 below *elf-nsyms*
            do (setq str-size (+ str-size 1 (macho-sym-len k) 1))
               (when (macho-tls-sym-p k)
                 (setq nvar (+ nvar 1) str-size (+ str-size 1 (macho-sym-len k) +macho-tlv-init-len+ 1))))
      (when (> nvar 0) (setq str-size (+ str-size 1 +macho-tlv-bootstrap-len+ 1)))
      (let* ((ntext *elf-ntext*) (ndata *elf-ndata*) (nself (if (> *elf-nsyms* 0) (- *elf-nsyms* 1) 0))
             (nsyms (if (> nvar 0) (+ nself nvar 1) nself))
             (ninit *elf-ninit*) (ntdata *elf-ntdata*) (ntbss *elf-ntbss*)
             ;; the numbers of the sections, counted from 1, of those that are there
             (s-init 3)
             (s-vars (if (> ninit 0) 4 3))
             (s-tdata (if (> nvar 0) (+ s-vars 1) s-vars))
             (s-tbss (if (> ntdata 0) (+ s-tdata 1) s-tdata))
             (s-bss (if (> ntbss 0) (+ s-tbss 1) s-tbss))
             (seg-size (+ 72 (* 80 s-bss)))
             ;; 32 mach_header_64 + LC_SEGMENT_64 + 24 LC_SYMTAB
             (off-text (elf-align (+ 32 seg-size 24) 16))
             (data-addr (elf-align ntext 16))
             (data-end (+ data-addr ndata))
             (init-addr (if (> ninit 0) (elf-align data-end 8) data-end))
             (init-end (+ init-addr (* 8 ninit)))
             (vars-addr (if (> nvar 0) (elf-align init-end 8) init-end))
             (vars-end (+ vars-addr (* +macho-tlv-bytes+ nvar)))
             (tdata-addr (if (> ntdata 0) (elf-align vars-end *elf-tdata-align*) vars-end))
             (end (+ tdata-addr ntdata))   ; of what the file holds of the sections
             (tbss-addr (if (> ntbss 0) (elf-align end *elf-tbss-align*) end))
             (bss-addr (elf-align (+ tbss-addr ntbss) *elf-bss-align*))
             (off-data (+ off-text data-addr))
             (off-rt (elf-align (+ off-text end) 8))
             (off-rd (+ off-rt (* 8 mreltext)))
             (off-ri (+ off-rd (* 8 mreldata)))
             (off-rv (+ off-ri (* 8 ninit)))
             (off-sym (elf-align (+ off-rv (* 16 nvar)) 8))
             (off-str (+ off-sym (* 16 nsyms)))
             (str-padded (elf-align str-size 8))
             (total (+ off-str str-padded)))
        (declare (type u64 ntext ndata nself nsyms ninit ntdata ntbss s-init s-vars s-tdata s-tbss s-bss seg-size
                       off-text data-addr data-end init-addr init-end vars-addr vars-end tdata-addr end tbss-addr
                       bss-addr off-data off-rt off-rd off-ri off-rv off-sym off-str str-padded total))
        (when (> total room)
          (elf-full "the Mach-O object's bytes" total room)
          (return-from macho-write 0))
        (dotimes (i total) (mem-write 8 (+ ea i) 0))
        ;; mach_header_64 (32 bytes)
        (elf-put 4 ea +macho-magic-64+)
        (elf-put 4 (+ ea 4) cputype)
        (elf-put 4 (+ ea 8) (macho-cpu-subtype))
        (elf-put 4 (+ ea 12) +macho-filetype-object+)
        (elf-put 4 (+ ea 16) 2)
        (elf-put 4 (+ ea 20) (+ seg-size 24))
        (let ((seg (+ ea 32)) (sect (+ ea 24)) (symtab (+ ea 32 seg-size)))   ; SECT + 80 N is section N
          (declare (type u64 seg sect symtab))
          ;; LC_SEGMENT_64
          (elf-put 4 seg +macho-lc-segment-64+)
          (elf-put 4 (+ seg 4) seg-size)
          (elf-put 8 (+ seg 32) (+ bss-addr *elf-nbss*))
          (elf-put 8 (+ seg 40) off-text)
          (elf-put 8 (+ seg 48) end)
          (elf-put 4 (+ seg 56) 7)
          (elf-put 4 (+ seg 60) 7)
          (elf-put 4 (+ seg 64) s-bss)
          (macho-section (+ sect 80) "__TEXT" "__text" 0 ntext (wrap 32 off-text) 4
                         (if (> mreltext 0) (wrap 32 off-rt) 0) (wrap 32 mreltext) #x80000400)
          (macho-section (+ sect 160) "__DATA" "__data" data-addr ndata (wrap 32 off-data) 3
                         (if (> mreldata 0) (wrap 32 off-rd) 0) (wrap 32 mreldata) 0)
          (when (> ninit 0)
            (macho-section (+ sect (* 80 s-init)) "__DATA" "__mod_init_func" init-addr (* 8 ninit)
                           (wrap 32 (+ off-text init-addr)) 3 (wrap 32 off-ri) (wrap 32 ninit)
                           +macho-s-mod-init-func-pointers+))
          (when (> nvar 0)
            (macho-section (+ sect (* 80 s-vars)) "__DATA" "__thread_vars" vars-addr (* +macho-tlv-bytes+ nvar)
                           (wrap 32 (+ off-text vars-addr)) 3 (wrap 32 off-rv) (wrap 32 (* 2 nvar))
                           +macho-s-thread-local-variables+))
          (when (> ntdata 0)
            (macho-section (+ sect (* 80 s-tdata)) "__DATA" "__thread_data" tdata-addr ntdata
                           (wrap 32 (+ off-text tdata-addr)) (macho-log2 *elf-tdata-align*) 0 0
                           +macho-s-thread-local-regular+))
          (when (> ntbss 0)
            (macho-section (+ sect (* 80 s-tbss)) "__DATA" "__thread_bss" tbss-addr ntbss 0
                           (macho-log2 *elf-tbss-align*) 0 0 +macho-s-thread-local-zerofill+))
          (macho-section (+ sect (* 80 s-bss)) "__DATA" "__bss" bss-addr *elf-nbss* 0
                         (macho-log2 *elf-bss-align*) 0 0 +macho-s-zerofill+)
          ;; LC_SYMTAB
          (elf-put 4 symtab +macho-lc-symtab+)
          (elf-put 4 (+ symtab 4) 24)
          (elf-put 4 (+ symtab 8) off-sym)
          (elf-put 4 (+ symtab 12) nsyms)
          (elf-put 4 (+ symtab 16) off-str)
          (elf-put 4 (+ symtab 20) str-padded))
        ;; Raw section bytes
        (dotimes (i ntext) (mem-write 8 (+ ea off-text i) (mem-read 8 (+ *elf-text* i))))
        (dotimes (i ndata) (mem-write 8 (+ ea off-data i) (mem-read 8 (+ *elf-data* i))))
        (dotimes (i ntdata) (mem-write 8 (+ ea off-text tdata-addr i) (mem-read 8 (+ *elf-tdata-ea* i))))
        (dotimes (i ninit)
          (macho-pointer-reloc (+ ea off-ri (* 8 i)) (* 8 i) (- (aref *elf-init-sym* i) 1)))
        ;; Relocations + in-place addends
        (let ((t-at off-rt) (d-at off-rd))
          (declare (type u64 t-at d-at))
          (dotimes (k *elf-nrel*)
            (let* ((sec (elf-rel-sec-at k))
                   (off (elf-rel-offset-at k))
                   (sym (elf-rel-sym-at k))
                   (etype (elf-rel-type-at k))
                   (addend (elf-rel-addend-at k))
                   (mi (macho-reloc-info etype))
                   (pcrel (logand mi 1))
                   (rlen (logand (ash mi -1) 3))
                   (rtype (ash mi -4))
                   (sec-off (if (= sec +elf-text+) off-text off-data))
                   (at (if (= sec +elf-text+) t-at d-at)))
              (declare (type u8 sec mi pcrel rlen rtype) (type u64 off addend sec-off at) (type u32 sym)
                       (type u16 etype))
              ;; In-place addends for UNSIGNED (64-bit) and x86-64 PC32/PLT32 (machine-scoped)
              (cond ((= *elf-machine* +em-x86-64+)
                     (cond ((= etype +r-x86-64-64+)
                            (when (/= addend 0)
                              (elf-put 8 (+ ea sec-off off) (wrap 64 (+ (macho-get 8 (+ ea sec-off off)) addend)))))
                           ((or (= etype +r-x86-64-pc32+) (= etype +r-x86-64-plt32+))
                            (let ((adj (wrap 32 (+ addend 4))))
                              (declare (type u32 adj))
                              (when (/= adj 0)
                                (elf-put 4 (+ ea sec-off off) (wrap 32 (+ (macho-get 4 (+ ea sec-off off)) adj))))))))
                    ((and (= *elf-machine* +em-aarch64+) (= etype +r-aarch64-abs64+))
                     (when (/= addend 0)
                       (elf-put 8 (+ ea sec-off off) (wrap 64 (+ (macho-get 8 (+ ea sec-off off)) addend))))))
              (when (macho-needs-addend-p etype addend)
                (elf-put 4 (+ ea at) off)
                (elf-put 4 (+ ea at 4) (logior (ldb (byte 24 0) addend) (ash 2 25) (ash +macho-arm64-addend+ 28)))
                (setq at (+ at 8)))
              (elf-put 4 (+ ea at) off)
              (elf-put 4 (+ ea at 4)
                       (logior (ldb (byte 24 0) (if (> sym 0) (- sym 1) 0))
                               (ash pcrel 24) (ash rlen 25) (ash 1 27) (ash rtype 28)))
              (setq at (+ at 8))
              (if (= sec +elf-text+) (setq t-at at) (setq d-at at)))))
        ;; Symbol table (nlist_64, 16 bytes each) + string table (leading '_'). A thread-local object's own symbol is its
        ;; descriptor: the function is dyld's until the program is loaded, the offset is the place of NAME$tlv$init
        (let ((str-pos 1) (var 0) (strtab (+ ea off-str)))
          (declare (type u64 str-pos var strtab))
          (loop for k from 1 below *elf-nsyms*
                do (let* ((at (+ ea off-sym (* 16 (- k 1))))
                          (src (+ *elf-strtab* (elf-sym-name-at k)))
                          (len (macho-sym-len k))
                          (sec (elf-sym-sec-at k))
                          (val (elf-sym-value-at k))
                          (tls (macho-tls-sym-p k))
                          (base (cond ((= sec +elf-data+) data-addr)
                                      ((= sec +elf-bss+) bss-addr)
                                      (t 0)))
                          (sect (cond ((= sec +elf-bss+) s-bss) (tls s-vars) (t sec)))
                          (bind (ash (elf-sym-info-at k) -4))     ; 0 local, 1 global, 2 weak
                          (ntype (logior (if (= sec +elf-undef+) 0 #x0E) (if (/= bind 0) 1 0)))
                          (desc (cond ((/= bind 2) 0) ((= sec +elf-undef+) +macho-n-weak-ref+) (t +macho-n-weak-def+))))
                     (declare (type u64 at src val base sect) (type u32 len) (type u8 sec bind ntype) (type u16 desc))
                     (macho-nlist at strtab str-pos ntype (wrap 8 sect) desc
                                  (cond ((= sec +elf-undef+) 0)
                                        (tls (+ vars-addr (* +macho-tlv-bytes+ var)))
                                        (t (+ base val))))
                     (dotimes (j len) (mem-write 8 (+ strtab str-pos 1 j) (mem-read 8 (+ src j))))
                     (setq str-pos (+ str-pos len 2))
                     (when tls
                       (let ((place (* +macho-tlv-bytes+ var)) (rel (+ ea off-rv (* 16 var))) (own (+ nself var)))
                         (declare (type u64 place rel own))
                         (macho-pointer-reloc rel place (wrap 32 (+ nself nvar)))
                         (macho-pointer-reloc (+ rel 8) (+ place 16) (wrap 32 own))
                         (macho-nlist (+ ea off-sym (* 16 own)) strtab str-pos #x0E
                                      (wrap 8 (if (= sec +elf-tdata+) s-tdata s-tbss)) 0
                                      (+ (if (= sec +elf-tdata+) tdata-addr tbss-addr) val)))
                       (dotimes (j len) (mem-write 8 (+ strtab str-pos 1 j) (mem-read 8 (+ src j))))
                       (macho-name (+ strtab str-pos 1 len) "$tlv$init")
                       (setq str-pos (+ str-pos len 2 +macho-tlv-init-len+) var (1+ var)))))
          (when (> nvar 0)
            (macho-nlist (+ ea off-sym (* 16 (+ nself nvar))) strtab str-pos 1 0 0 0)
            (macho-name (+ strtab str-pos 1) "_tlv_bootstrap")))
        total))))
