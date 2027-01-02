;;;; lv2elf.lisp - standalone streaming PPC64 big-endian ELF64 static linker for PS3 LV2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Links PPC64 ELFv2 big-endian relocatable objects (.o from cbcaot, clang, or xcc) into a
;;;; static ELF64 executable or unsigned run.self image using the single declarative layout in
;;;; tools/lv2/lv2layout.lisp and ELF constants from src/rec/elfout.lisp.
;;;;
;;;; CLI:
;;;;   lv2elf -o OUTPUT.elf [--exec] [--code-base HEX] [--data-base HEX] INPUT.o...
;;;;   lv2elf @RSPFILE
;;;;
;;;; Memory model (PS3 LV2 <= 200 MiB, zero overcommit):
;;;;   - Pass 1 opens one input .o at a time, reads only its ELF/section headers, .shstrtab,
;;;;     .symtab (streamed in chunks), and .strtab, then closes it.
;;;;   - Layout computes virtual addresses, file offsets, all 8 LV2 PHDRs, .TOC., and
;;;;     linker-defined symbols purely from tools/lv2/lv2layout.lisp.
;;;;   - Pass 2 streams output headers, zero-filled gaps/rooms, and one input section chunk at
;;;;     a time (patching PPC64 ELFv2 relocations in place as .rela entries stream in), never
;;;;     holding all input objects or the full output ELF in RAM simultaneously.

(defpackage :lv2elf
  (:use :cl :core :lib :run :lv2layout)
  (:import-from :elfout
                #:+em-ppc64+
                #:+r-ppc64-addr64+ #:+r-ppc64-rel24+
                #:+r-ppc64-rel16-lo+ #:+r-ppc64-rel16-ha+))

(in-package :lv2elf)

(define-valloc :packages (:lv2elf))

;;; ---- ELF64 & PPC64 ELFv2 constants ---------------------------------------------------------------

(defconstant +et-rel+ 1)
(defconstant +et-exec+ 2)
(defconstant +sht-null+ 0)
(defconstant +sht-progbits+ 1)
(defconstant +sht-symtab+ 2)
(defconstant +sht-strtab+ 3)
(defconstant +sht-rela+ 4)
(defconstant +sht-nobits+ 8)
(defconstant +sht-init-array+ 14)
(defconstant +shf-alloc+ 2)
(defconstant +shn-undef+ 0)
(defconstant +shn-loreserve+ #xFF00)
(defconstant +shn-abs+ #xFFF1)
(defconstant +shn-common+ #xFFF2)
(defconstant +shn-xindex+ #xFFFF)
(defconstant +stb-local+ 0)
(defconstant +stb-global+ 1)
(defconstant +stb-weak+ 2)
(defconstant +stt-section+ 3)

;; PPC64 ELFv2 relocation types (extending src/rec/elfout.lisp's exported constants)
(defconstant +r-ppc64-none+ 0)
(defconstant +r-ppc64-addr32+ 1)
(defconstant +r-ppc64-addr16-lo+ 4)
(defconstant +r-ppc64-addr16-hi+ 5)
(defconstant +r-ppc64-addr16-ha+ 6)
(defconstant +r-ppc64-rel14+ 11)
(defconstant +r-ppc64-rel32+ 26)
(defconstant +r-ppc64-rel64+ 44)
(defconstant +r-ppc64-toc16+ 47)
(defconstant +r-ppc64-toc16-lo+ 48)
(defconstant +r-ppc64-toc16-hi+ 49)
(defconstant +r-ppc64-toc16-ha+ 50)
(defconstant +r-ppc64-toc+ 51)
(defconstant +r-ppc64-toc16-ds+ 63)
(defconstant +r-ppc64-toc16-lo-ds+ 64)
(defconstant +r-ppc64-tprel16+ 69)
(defconstant +r-ppc64-tprel16-lo+ 70)
(defconstant +r-ppc64-tprel16-hi+ 71)
(defconstant +r-ppc64-tprel16-ha+ 72)
(defconstant +r-ppc64-tprel16-ds+ 95)
(defconstant +r-ppc64-tprel16-lo-ds+ 96)
(defconstant +r-ppc64-rel16+ 249)
(defconstant +r-ppc64-rel16-hi+ 251)

;;; ---- bounded capacities (~10 MiB total across all tables; zero giant static .bss) ----------------

(defconstant +max-args+ 1024)
(defconstant +max-arg-bytes+ 131072)
(defconstant +max-files+ 512)
(defconstant +max-shdrs+ 2048)
(defconstant +max-in-secs+ 16384)
(defconstant +max-gsyms+ 65536)
(defconstant +gsym-ht+ 131072)
(defconstant +str-pool-cap+ (* 2 1024 1024))
(defconstant +max-lsyms+ 65536)
(defconstant +max-commons+ 4096)

;; Guest memory staging windows (fits inside 8 MiB guest memory window):
;;   0x001000..0x001FFF  path/arg staging (4 KiB)
;;   0x002000..0x00FFFF  @RSPFILE staging (56 KiB)
;;   0x010000..0x40FFFF  4 MiB streaming section/output window
;;   0x410000..0x44FFFF  256 KiB streaming .rela / .symtab / zero-fill chunk buffer
;;   0x450000..0x64FFFF  2 MiB per-object .strtab / .shstrtab buffer
(defconstant +ea-path+ #x1000)
(defconstant +ea-path-max+ #x0F00)
(defconstant +ea-rsp+ #x2000)
(defconstant +ea-rsp-max+ #xE000)
(defconstant +ea-io+ #x10000)
(defconstant +io-chunk+ #x400000)
(defconstant +ea-rela+ #x410000)
(defconstant +rela-chunk+ #x40000)
(defconstant +ea-str+ #x450000)
(defconstant +str-buf-max+ #x200000)

;;; ---- flat Data-Oriented stores (0 = invalid/empty, u32 indices) ----------------------------------

(defconstant +n-phdrs+ (length *lv2-phdrs*))
(defconstant +n-osecs+ (length *lv2-sections*))
(defconstant +n-os-cap+ 32)
(defconstant +n-ph-cap+ 16)
(defconstant +one+ 1)
(defconstant +no-sec+ 255)
(defconstant +no-sym+ 0)

(defmacro defstore-valloc (name var &rest slots)
  "DEFSTORE lifting large array slots (>= 4096 elements) to top-level valloc arrays (zero static .bss)"
  (flet ((big-p (s) (and (second s) (>= (symbol-value (second s)) 4096))))
    `(progn
       (defstore ,name ,var ,@(remove-if #'big-p slots))
       ,@(mapcan (lambda (s)
                   (destructuring-bind (slot size &optional (type 'u32)) s
                     (let ((arr (intern (format nil "*~A-~A*" name slot) :lv2elf))
                           (n (symbol-value size)))
                       `((declaim (type (simple-array ,type (,n)) ,arr))
                         (defparameter ,arr (make-array ,n :element-type ',type :initial-element 0))
                         (defmacro ,(intern (format nil "~A-~A" name slot) :lv2elf) (store)
                           (declare (ignore store))
                           ',arr)))))
                 (remove-if-not #'big-p slots)))))

(defstore-valloc lk *lk*
  ;; CLI & response-file expanded arguments
  (nargs) (arg-off +max-args+) (arg-len +max-args+)
  (nargb) (argb +max-arg-bytes+ u8)
  (out-arg) (out-set)
  (code-base +one+ u64) (data-base +one+ u64)
  (code-bytes +one+ u64) (has-code-bytes)
  ;; Input .o files (indices 1..nfiles)
  (nfiles) (f-arg +max-files+)
  ;; Per-file scratch section headers (0..cur-shnum-1)
  (cur-shnum) (sh-name +max-shdrs+) (sh-type +max-shdrs+) (sh-flags +max-shdrs+ u64)
  (sh-off +max-shdrs+ u64) (sh-size +max-shdrs+ u64) (sh-link +max-shdrs+) (sh-info +max-shdrs+)
  (sh-align +max-shdrs+ u64) (sh-entsz +max-shdrs+ u64)
  (sh-insec +max-shdrs+) ; 1-based index into in-sec table, or 0 if not kept
  (sh-shstr-off +one+ u64) (sh-shstr-sz +one+ u64)
  (sh-sym-off +one+ u64) (sh-sym-sz +one+ u64) (sh-sym-entsz +one+ u64) (sh-sym-str-off +one+ u64) (sh-sym-str-sz +one+ u64)
  ;; Kept input section contributions across all files (1..ninsec)
  (ninsec)
  (is-file +max-in-secs+ u16) (is-shndx +max-in-secs+ u16)
  (is-osec +max-in-secs+ u8) (is-nobits +max-in-secs+ u8)
  (is-subkey +max-in-secs+) (is-align +max-in-secs+)
  (is-foff +max-in-secs+ u64) (is-size +max-in-secs+ u64)
  (is-rela-off +max-in-secs+ u64) (is-rela-sz +max-in-secs+ u64)
  (is-out-vaddr +max-in-secs+ u64) (is-out-foff +max-in-secs+ u64)
  (is-tls-off +max-in-secs+ u64)
  ;; Sorted contribution order for layout
  (order +max-in-secs+)
  ;; Output section state (0..+n-osecs+-1)
  (os-vaddr +n-os-cap+ u64) (os-end-vaddr +n-os-cap+ u64)
  (os-foff +n-os-cap+ u64) (os-end-foff +n-os-cap+ u64)
  (os-align +n-os-cap+ u64) (os-has +n-os-cap+ u8)
  ;; 8 output PHDRs
  (ph-type +n-ph-cap+) (ph-flags +n-ph-cap+)
  (ph-off +n-ph-cap+ u64) (ph-vaddr +n-ph-cap+ u64) (ph-filesz +n-ph-cap+ u64) (ph-memsz +n-ph-cap+ u64) (ph-align +n-ph-cap+ u64)
  ;; Global symbol table (1..ngsyms; open-addressed hash table in g-ht)
  (ngsyms) (nstr)
  (g-noff +max-gsyms+) (g-nlen +max-gsyms+)
  (g-val +max-gsyms+ u64)
  (g-insec +max-gsyms+) ; 1-based input section index, or 0 for ABS/linker/undef
  (g-file +max-gsyms+ u16) (g-bind +max-gsyms+ u8) (g-state +max-gsyms+ u8) ; state: 0=undef, 1=defined, 2=abs, 3=common, 4=linker
  (g-locoff +max-gsyms+ u8) (g-tls +max-gsyms+ u8)
  (g-com-align +max-gsyms+) (g-com-size +max-gsyms+ u64)
  (g-ht +gsym-ht+)
  (str-pool +str-pool-cap+ u8)
  ;; Per-file resolved symbol table during Pass 2 (0..cur-nsyms-1)
  (cur-nsyms)
  (ls-val +max-lsyms+ u64) (ls-locoff +max-lsyms+ u8) (ls-tls +max-lsyms+ u8) (ls-def +max-lsyms+ u8)
  ;; Computed link values
  (toc-vaddr +one+ u64) (entry-vaddr +one+ u64)
  (tls-filesz +one+ u64) (tls-memsz +one+ u64) (tls-align +one+ u64)
  (total-file +one+ u64) (failed +one+ u8))

(defmacro lk (slot &optional (i nil ip))
  (let ((acc (intern (format nil "LK-~A" slot) :lv2elf)))
    (if ip `(aref (,acc *lk*) ,i) `(,acc *lk*))))

;;; ---- diagnostics (one clear line naming what failed, actual value, and limit) --------------------

(defun say-err (msg)
  (declare (type string msg))
  (host-console-error 1)
  (host-write-string "lv2elf: ")
  (host-write-string msg)
  (host-newline)
  (host-console-error 0)
  (setf (lk failed 0) 1)
  0)

(defun say-limit (what val lim)
  (declare (type string what) (type u64 val lim))
  (host-console-error 1)
  (host-write-string "lv2elf: ")
  (host-write-string what)
  (host-write-string ": ")
  (host-write-udec val)
  (host-write-string " exceeds limit ")
  (host-write-udec lim)
  (host-newline)
  (host-console-error 0)
  (setf (lk failed 0) 1)
  0)

(defun write-arg-str (a)
  (declare (type u32 a))
  (let ((off (lk arg-off a)) (len (lk arg-len a)))
    (declare (type u32 off len))
    (dotimes (i len) (host-write-char (lk argb (+ off i)))))
  nil)

(defun write-str-pool (off len)
  (declare (type u32 off len))
  (dotimes (i len) (host-write-char (lk str-pool (+ off i))))
  nil)

(defun write-mem-cstr (ea max-len)
  (declare (type u32 ea max-len))
  (dotimes (i max-len)
    (let ((c (mem-read 8 (+ ea i))))
      (declare (type u8 c))
      (when (= c 0) (return))
      (host-write-char c)))
  nil)

(defun say-file-err (file-idx what val)
  (declare (type u32 file-idx) (type string what) (type u64 val))
  (host-console-error 1)
  (host-write-string "lv2elf: ")
  (when (> file-idx 0)
    (write-arg-str (lk f-arg file-idx))
    (host-write-string ": "))
  (host-write-string what)
  (when (/= val 0)
    (host-write-string " (")
    (host-write-udec val)
    (host-write-string ")"))
  (host-newline)
  (host-console-error 0)
  (setf (lk failed 0) 1)
  0)

(defun say-duplicate (gid file-idx)
  "global symbol GID has a strong definition already, and FILE-IDX has another"
  (declare (type u32 gid file-idx))
  (host-console-error 1)
  (host-write-string "lv2elf: duplicate symbol ")
  (write-str-pool (lk g-noff gid) (lk g-nlen gid))
  (host-write-string " in ")
  (write-arg-str (lk f-arg (lk g-file gid)))
  (host-write-string " and ")
  (write-arg-str (lk f-arg file-idx))
  (host-newline)
  (host-console-error 0)
  (setf (lk failed 0) 1)
  0)

;;; ---- big-endian guest memory helpers -------------------------------------------------------------

(defun be-u16 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 8) (mem-read 8 (+ ea 1))))

(defun be-u32 (ea)
  (declare (type u32 ea))
  (logior (ash (mem-read 8 ea) 24) (ash (mem-read 8 (+ ea 1)) 16)
          (ash (mem-read 8 (+ ea 2)) 8) (mem-read 8 (+ ea 3))))

(defun be-u64 (ea)
  (declare (type u32 ea))
  (logior (ash (be-u32 ea) 32) (be-u32 (+ ea 4))))

(defun put-be-u16 (ea v)
  (declare (type u32 ea) (type u64 v))
  (mem-write 8 ea (ldb (byte 8 8) v))
  (mem-write 8 (+ ea 1) (ldb (byte 8 0) v))
  nil)

(defun put-be-u32 (ea v)
  (declare (type u32 ea) (type u64 v))
  (mem-write 8 ea (ldb (byte 8 24) v))
  (mem-write 8 (+ ea 1) (ldb (byte 8 16) v))
  (mem-write 8 (+ ea 2) (ldb (byte 8 8) v))
  (mem-write 8 (+ ea 3) (ldb (byte 8 0) v))
  nil)

(defun put-be-u64 (ea v)
  (declare (type u32 ea) (type u64 v))
  (put-be-u32 ea (ldb (byte 32 32) v))
  (put-be-u32 (+ ea 4) (ldb (byte 32 0) v))
  nil)

(defun align-up (v a)
  (declare (type u64 v a))
  (if (<= a 1) v (logand (+ v (- a 1)) (lognot (- a 1)))))

(defun file-read-exact (h off ea n file-idx)
  "read exactly N bytes from H at OFF into guest EA -> 1 on success, 0 on error"
  (declare (type u32 h ea n file-idx) (type u64 off))
  (let ((done 0))
    (declare (type u32 done))
    (loop while (< done n) do
      (let ((got (host-file-read h (+ off done) (+ ea done) (- n done))))
        (declare (type s64 got))
        (when (<= got 0)
          (return-from file-read-exact (say-file-err file-idx "unexpected end of file reading bytes" (+ off n))))
        (setq done (+ done (wrap 32 got)))))
    1))

(defun file-write-exact (h off ea n)
  "write exactly N bytes from guest EA to H at OFF -> 1 on success, 0 on error"
  (declare (type u32 h ea n) (type u64 off))
  (let ((done 0))
    (declare (type u32 done))
    (loop while (< done n) do
      (let ((w (host-file-write h (+ off done) (+ ea done) (- n done))))
        (declare (type s64 w))
        (when (<= w 0)
          (return-from file-write-exact (say-err "failed writing output ELF")))
        (setq done (+ done (wrap 32 w)))))
    1))

(defun file-write-zeros (h off count)
  "write COUNT zero bytes to H starting at OFF using +ea-rela+ -> 1 or 0"
  (declare (type u32 h) (type u64 off count))
  (let ((clear (min count +rela-chunk+)) (done 0))
    (declare (type u64 clear done))
    (dotimes (i (wrap 32 clear)) (mem-write 8 (+ +ea-rela+ i) 0))
    (loop while (< done count) do
      (let ((chunk (wrap 32 (min (- count done) +rela-chunk+))))
        (declare (type u32 chunk))
        (when (= (file-write-exact h (+ off done) +ea-rela+ chunk) 0)
          (return-from file-write-zeros 0))
        (setq done (+ done chunk))))
    1))

;;; ---- compile-time derivation from tools/lv2/lv2layout.lisp (Condition (a) SSOT) ------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun gen-mem-eq (ea len str)
    `(and (= ,len ,(length str))
          ,@(loop for c across str for i from 0 collect `(= (mem-read 8 (+ ,ea ,i)) ,(char-code c)))))

  (defun gen-mem-prefix (ea len pfx)
    `(and (>= ,len ,(length pfx))
          ,@(loop for c across pfx for i from 0 collect `(= (mem-read 8 (+ ,ea ,i)) ,(char-code c)))))

  (defun gen-pat-match (ea len pat)
    (let ((n (length pat)))
      (if (and (> n 0) (char= (char pat (1- n)) #\*))
          (gen-mem-prefix ea len (subseq pat 0 (1- n)))
          (gen-mem-eq ea len pat)))))

(defmacro define-lv2-layout-matchers ()
  "derive discard predicate, output-section classifier, and layout metadata directly from lv2layout"
  (let ((discard-clauses (mapcar (lambda (p) (gen-pat-match 'ea 'len p)) *lv2-discard*))
        (sec-clauses nil)
        (phdr-inits nil)
        (linker-syms nil)
        (toc-osec nil)
        (tdata-osec nil)
        (tbss-osec nil)
        (bss-osec nil)
        (codecache-osec nil)
        (init-osec nil)
        (param-osec nil)
        (prx-osec nil)
        (sdata-start-osec nil)
        (data-start-osec nil)
        (srodata-start-osec nil))
    (loop for p in *lv2-phdrs* for i from 0
          do (push `(setf (lk ph-type ,i) ,(second p) (lk ph-flags ,i) ,(third p)) phdr-inits))
    (loop for s in *lv2-sections* for idx from 0
          do (let ((name (getf s :name))
                   (inputs (getf s :inputs))
                   (kind (or (getf s :kind) :progbits))
                   (phdrs (getf s :phdrs))
                   (start-sym (getf s :start))
                   (end-sym (getf s :end)))
               (when (getf s :toc-base) (setq toc-osec idx))
               (when (eq kind :tdata) (setq tdata-osec idx))
               (when (eq kind :tbss) (setq tbss-osec idx))
               (when (eq kind :bss) (setq bss-osec idx))
               (when (eq kind :codecache) (setq codecache-osec idx))
               (when (getf s :sort-init) (setq init-osec idx))
               (when (member "param" phdrs :test #'string=) (setq param-osec idx))
               (when (member "prx" phdrs :test #'string=) (setq prx-osec idx))
               (when (and (null data-start-osec) (string= (first phdrs) "data")) (setq data-start-osec idx))
               (when (and (null srodata-start-osec) (string= (first phdrs) "srodata")) (setq srodata-start-osec idx))
               (when (and (null sdata-start-osec) (string= (first phdrs) "sdata")) (setq sdata-start-osec idx))
               (when start-sym (push (list start-sym idx 0) linker-syms))
               (when end-sym (push (list end-sym idx 1) linker-syms))
               (loop for grp in (if (and inputs (consp (first inputs))) inputs (list inputs))
                     for pidx from 0
                     do (dolist (pat grp)
                          (unless (string= pat "COMMON")
                            (push (list (gen-pat-match 'ea 'len pat) idx pidx (getf s :sort-init) name)
                                  sec-clauses))))))
    `(progn
       (defconstant +osec-toc+ ,(or toc-osec 0))
       (defconstant +osec-tdata+ ,(or tdata-osec 0))
       (defconstant +osec-tbss+ ,(or tbss-osec 0))
       (defconstant +osec-bss+ ,(or bss-osec 0))
       (defconstant +osec-codecache+ ,(or codecache-osec 0))
       (defconstant +osec-init+ ,(or init-osec 0))
       (defconstant +osec-param+ ,(or param-osec 0))
       (defconstant +osec-prx+ ,(or prx-osec 0))
       (defconstant +osec-data-start+ ,(or data-start-osec 0))
       (defconstant +osec-srodata-start+ ,(or srodata-start-osec 0))
       (defconstant +osec-sdata-start+ ,(or sdata-start-osec 0))

       (defun lv2-init-phdr-meta ()
         ,@(nreverse phdr-inits)
         nil)

       (defun lv2-discard-p (ea len)
         (declare (type u32 ea len))
         (if (or ,@discard-clauses) 1 0))

       (defun parse-init-prio (ea len)
         "parse numeric priority suffix of .init_array.NNN -> 0..65535, else 65536"
         (declare (type u32 ea len))
         (if (<= len 12)
             65536
             (let ((v 0) (ok 1))
               (declare (type u32 v) (type u8 ok))
               (loop for i from 12 below len do
                 (let ((c (mem-read 8 (+ ea i))))
                   (declare (type u8 c))
                   (if (and (>= c 48) (<= c 57))
                       (setq v (+ (* v 10) (- c 48)))
                       (setq ok 0))))
               (if (and (= ok 1) (< v 65536)) v 65536))))

       (defun lv2-classify-section (ea len)
         "match section name at guest EA (LEN bytes) against tools/lv2/lv2layout.lisp ->
          packed (ash osec 20) | subkey, or (ash +no-sec+ 20) when orphan"
         (declare (type u32 ea len))
         (cond
           ,@(loop for (test idx pidx sort-init) in (nreverse sec-clauses)
                   collect `(,test (logior (ash ,idx 20)
                                           ,(if sort-init '(parse-init-prio ea len) pidx))))
           (t (ash +no-sec+ 20))))

       (defun lv2-register-linker-syms ()
         "pre-register linker-defined symbols derived from lv2layout.lisp"
         (gsym-define-lit "__ehdr_start" 0 4)
         (gsym-define-lit ".TOC." 0 4)
         ,@(loop for (sym _idx _end) in (nreverse (copy-list linker-syms))
                 collect `(gsym-define-lit ,sym 0 4))
         nil)

       (defun lv2-finalize-linker-syms ()
         "populate final addresses of linker-defined symbols after layout"
         (gsym-set-lit "__ehdr_start" (lk code-base 0))
         (gsym-set-lit ".TOC." (lk toc-vaddr 0))
         ,@(loop for (sym idx end-p) in (nreverse linker-syms)
                 collect `(gsym-set-lit ,sym ,(if (= end-p 0) `(lk os-vaddr ,idx) `(lk os-end-vaddr ,idx))))
         nil)

       (defun lv2-sec-kind (osec)
         "0=progbits 1=room 2=codecache 3=tdata 4=tbss 5=bss"
         (declare (type u32 osec))
         (case osec
           ,@(loop for s in *lv2-sections* for idx from 0
                   for k = (ecase (or (getf s :kind) :progbits)
                             (:progbits 0) (:room 1) (:codecache 2) (:tdata 3) (:tbss 4) (:bss 5))
                   when (/= k 0) collect `(,idx ,k))
           (t 0)))

       (defun lv2-sec-min-align (osec)
         (declare (type u32 osec))
         (case osec
           ,@(loop for s in *lv2-sections* for idx from 0
                   for a = (or (getf s :align) 1)
                   when (> a 1) collect `(,idx ,a))
           (t 1)))

       (defun lv2-sec-end-align (osec)
         (declare (type u32 osec))
         (case osec
           ,@(loop for s in *lv2-sections* for idx from 0
                   for a = (or (getf s :end-align) 1)
                   when (> a 1) collect `(,idx ,a))
           (t 1)))

       (defun lv2-sec-seg-break (osec)
         "0=continue, 1=align 64 KiB new PT_LOAD, 2=jump to data-base new PT_LOAD"
         (declare (type u32 osec))
         (case osec
           ,@(loop for s in *lv2-sections* for idx from 0
                   when (getf s :seg-align) collect `(,idx 1)
                   when (eq (getf s :seg-base) :data) collect `(,idx 2))
           (t 0))))))

(define-lv2-layout-matchers)

;;; ---- global symbol table (open-addressed FNV-1a over str-pool) -----------------------------------

(defun str-hash-mem (ea len)
  (declare (type u32 ea len))
  (let ((h 2166136261))
    (declare (type u32 h))
    (dotimes (i len h)
      (setq h (wrap 32 (* (logxor h (mem-read 8 (+ ea i))) 16777619))))))

(defun str-eq-pool-mem (poff plen ea len)
  (declare (type u32 poff plen ea len))
  (when (/= plen len) (return-from str-eq-pool-mem 0))
  (dotimes (i len 1)
    (when (/= (lk str-pool (+ poff i)) (mem-read 8 (+ ea i)))
      (return-from str-eq-pool-mem 0))))

(defun gsym-intern-mem (ea len)
  "intern symbol name at guest EA (LEN bytes) -> 1-based gsym index, or 0 on overflow"
  (declare (type u32 ea len))
  (let* ((mask (- +gsym-ht+ 1))
         (slot (logand (str-hash-mem ea len) mask)))
    (declare (type u32 mask slot))
    (loop
      (let ((id (lk g-ht slot)))
        (declare (type u32 id))
        (when (= id 0)
          (let ((nid (+ (lk ngsyms) 1))
                (noff (lk nstr)))
            (declare (type u32 nid noff))
            (when (>= nid +max-gsyms+)
              (return-from gsym-intern-mem (say-limit "global symbols" nid (- +max-gsyms+ 1))))
            (when (> (+ noff len 1) +str-pool-cap+)
              (return-from gsym-intern-mem (say-limit "symbol string pool bytes" (+ noff len 1) +str-pool-cap+)))
            (dotimes (i len) (setf (lk str-pool (+ noff i)) (mem-read 8 (+ ea i))))
            (setf (lk str-pool (+ noff len)) 0)
            (setf (lk nstr) (+ noff len 1)
                  (lk ngsyms) nid
                  (lk g-noff nid) noff
                  (lk g-nlen nid) len
                  (lk g-val nid) 0
                  (lk g-insec nid) 0
                  (lk g-file nid) 0
                  (lk g-bind nid) 0
                  (lk g-state nid) 0
                  (lk g-locoff nid) 0
                  (lk g-tls nid) 0
                  (lk g-com-align nid) 0
                  (lk g-com-size nid) 0
                  (lk g-ht slot) nid)
            (return-from gsym-intern-mem nid)))
        (when (= (str-eq-pool-mem (lk g-noff id) (lk g-nlen id) ea len) 1)
          (return-from gsym-intern-mem id))
        (setq slot (logand (+ slot 1) mask))))))

(defun stage-lit-to-path (s)
  (declare (type string s))
  (let ((n (length s)))
    (declare (type u32 n))
    (dotimes (i n n)
      (mem-write 8 (+ +ea-path+ i) (char-code (char s i))))))

(defmacro gsym-find-lit (lit)
  (let ((s (if (stringp lit) lit (symbol-value lit))))
    `(progn
       ,@(loop for c across s for i from 0 collect `(mem-write 8 (+ +ea-path+ ,i) ,(char-code c)))
       (gsym-intern-mem +ea-path+ ,(length s)))))

(defmacro gsym-define-lit (lit val state)
  (let ((id (gensym "ID")))
    `(let ((,id (gsym-find-lit ,lit)))
       (declare (type u32 ,id))
       (when (/= ,id 0)
         (setf (lk g-val ,id) ,val (lk g-state ,id) ,state (lk g-bind ,id) +stb-global+))
       ,id)))

(defmacro gsym-set-lit (lit val)
  (let ((id (gensym "ID")))
    `(let ((,id (gsym-find-lit ,lit)))
       (declare (type u32 ,id))
       (when (/= ,id 0)
         (setf (lk g-val ,id) ,val (lk g-state ,id) 4 (lk g-bind ,id) +stb-global+))
       nil)))

;;; ---- CLI & @RSPFILE parsing ----------------------------------------------------------------------

(defun arg-push-mem (ea len)
  (declare (type u32 ea len))
  (let ((n (lk nargs)) (at (lk nargb)))
    (declare (type u32 n at))
    (when (>= n +max-args+) (return-from arg-push-mem (say-limit "CLI arguments" (+ n 1) +max-args+)))
    (when (> (+ at len 1) +max-arg-bytes+)
      (return-from arg-push-mem (say-limit "CLI argument bytes" (+ at len 1) +max-arg-bytes+)))
    (dotimes (i len) (setf (lk argb (+ at i)) (mem-read 8 (+ ea i))))
    (setf (lk argb (+ at len)) 0
          (lk arg-off n) at
          (lk arg-len n) len
          (lk nargs) (+ n 1)
          (lk nargb) (+ at len 1))
    1))

(defun arg-eq-lit-p (a len lit-len)
  (declare (type u32 a len lit-len) (ignore a))
  (= len lit-len))

(defmacro arg-is-p (idx lit)
  (let ((a (gensym "A")) (off (gensym "OFF")))
    `(let ((,a ,idx))
       (declare (type u32 ,a))
       (if (= (lk arg-len ,a) ,(length lit))
           (let ((,off (lk arg-off ,a)))
             (declare (type u32 ,off))
             (and ,@(loop for c across lit for i from 0 collect `(= (lk argb (+ ,off ,i)) ,(char-code c)))))
           nil))))

(defun stage-arg-to-path (a)
  (declare (type u32 a))
  (let ((off (lk arg-off a)) (len (lk arg-len a)))
    (declare (type u32 off len))
    (when (> len +ea-path-max+)
      (say-limit "path length" len +ea-path-max+)
      (return-from stage-arg-to-path 0))
    (dotimes (i len) (mem-write 8 (+ +ea-path+ i) (lk argb (+ off i))))
    (mem-write 8 (+ +ea-path+ len) 0)
    len))

(defun expand-rsp (path-ea path-len depth)
  "read @RSPFILE at PATH-EA (PATH-LEN bytes) and append its tokens to lk args -> 1 or 0"
  (declare (type u32 path-ea path-len depth))
  (when (> depth 4) (return-from expand-rsp (say-limit "@response nesting depth" depth 4)))
  (let ((h (host-file-open path-ea path-len)))
    (declare (type s32 h))
    (when (< h 0)
      (host-console-error 1)
      (host-write-string "lv2elf: cannot open response file: ")
      (write-mem-cstr path-ea path-len)
      (host-newline)
      (host-console-error 0)
      (setf (lk failed 0) 1)
      (return-from expand-rsp 0))
    (let ((sz (host-file-size (wrap 32 h))))
      (declare (type s64 sz))
      (when (or (< sz 0) (> sz +ea-rsp-max+))
        (host-file-close (wrap 32 h))
        (return-from expand-rsp (say-limit "response file bytes" (if (< sz 0) 0 (wrap 64 sz)) +ea-rsp-max+)))
      (let ((n (wrap 32 sz)))
        (declare (type u32 n))
        (when (and (> n 0) (= (file-read-exact (wrap 32 h) 0 +ea-rsp+ n 0) 0))
          (host-file-close (wrap 32 h))
          (return-from expand-rsp 0))
        (host-file-close (wrap 32 h))
        ;; Parse whitespace-separated tokens (double-quoted strings supported)
        (let ((i 0))
          (declare (type u32 i))
          (loop while (< i n) do
            (let ((c (mem-read 8 (+ +ea-rsp+ i))))
              (declare (type u8 c))
              (case c
                ((32 9 10 13) (setq i (+ i 1)))
                (t
                  (let ((tlen 0) (in-q 0))
                    (declare (type u32 tlen) (type u8 in-q))
                    (loop while (< i n) do
                      (let ((ch (mem-read 8 (+ +ea-rsp+ i))))
                        (declare (type u8 ch))
                        (cond
                          ((= ch 34) (setq in-q (- 1 in-q) i (+ i 1)))
                          ((and (= in-q 0) (or (= ch 32) (= ch 9) (= ch 10) (= ch 13))) (return))
                          (t
                           (when (< tlen +ea-path-max+)
                             (mem-write 8 (+ +ea-path+ tlen) ch)
                             (setq tlen (+ tlen 1)))
                           (setq i (+ i 1))))))
                    (when (> tlen 0)
                      (mem-write 8 (+ +ea-path+ tlen) 0)
                      (if (and (> tlen 1) (= (mem-read 8 +ea-path+) 64))
                          (progn
                            ;; Nested @file: reject cleanly if already deep; copy path to end of +ea-path+
                            (return-from expand-rsp (say-err "nested @response files are not supported")))
                          (when (= (arg-push-mem +ea-path+ tlen) 0)
                            (return-from expand-rsp 0))))))))))))
  1))

(defun parse-hex-arg (a)
  (declare (type u32 a))
  (let ((off (lk arg-off a)) (len (lk arg-len a)) (i 0) (v 0))
    (declare (type u32 off len i) (type u64 v))
    (when (and (>= len 2) (= (lk argb off) 48) (or (= (lk argb (+ off 1)) 120) (= (lk argb (+ off 1)) 88)))
      (setq i 2))
    (when (= i len) (return-from parse-hex-arg #xFFFFFFFFFFFFFFFF))
    (loop while (< i len) do
      (let ((c (lk argb (+ off i))))
        (declare (type u8 c))
        (cond ((and (>= c 48) (<= c 57)) (setq v (+ (ash v 4) (- c 48))))
              ((and (>= c 65) (<= c 70)) (setq v (+ (ash v 4) (+ 10 (- c 65)))))
              ((and (>= c 97) (<= c 102)) (setq v (+ (ash v 4) (+ 10 (- c 97)))))
              (t (return-from parse-hex-arg #xFFFFFFFFFFFFFFFF))))
      (setq i (+ i 1)))
    v))

(defun collect-cli-args ()
  "read host CLI args, expand @RSPFILE tokens, parse options and input .o files -> 1 or 0"
  (setf (lk code-base 0) +lv2-image-code+
        (lk data-base 0) +lv2-image-data+
        (lk out-set) 0
        (lk nargs) 0
        (lk nargb) 0
        (lk nfiles) 0)
  ;; Read host CLI args until host-arg returns < 0
  (let ((hi 0))
    (declare (type u32 hi))
    (loop
      (let ((n (host-arg hi +ea-path+ +ea-path-max+)))
        (declare (type s32 n))
        (when (< n 0) (return))
        (let ((un (wrap 32 n)))
          (declare (type u32 un))
          (mem-write 8 (+ +ea-path+ un) 0)
          (if (and (> un 1) (= (mem-read 8 +ea-path+) 64))
              (when (= (expand-rsp (+ +ea-path+ 1) (- un 1) 1) 0)
                (return-from collect-cli-args 0))
              (when (= (arg-push-mem +ea-path+ un) 0)
                (return-from collect-cli-args 0)))))
      (setq hi (+ hi 1))))
  ;; Parse expanded tokens
  (let ((i 0) (n (lk nargs)))
    (declare (type u32 i n))
    (loop while (< i n) do
      (cond
        ((arg-is-p i "-o")
         (when (>= (+ i 1) n) (return-from collect-cli-args (say-err "-o requires an output path")))
         (setf (lk out-arg) (+ i 1) (lk out-set) 1)
         (setq i (+ i 2)))
        ((arg-is-p i "--exec")
         (setf (lk code-base 0) +lv2-code-base+ (lk data-base 0) +lv2-data-base+)
         (setq i (+ i 1)))
        ((arg-is-p i "--image")
         (setf (lk code-base 0) +lv2-image-code+ (lk data-base 0) +lv2-image-data+)
         (setq i (+ i 1)))
        ((arg-is-p i "--code-base")
         (when (>= (+ i 1) n) (return-from collect-cli-args (say-err "--code-base requires a hex address")))
         (let ((v (parse-hex-arg (+ i 1))))
           (declare (type u64 v))
           (when (or (= v #xFFFFFFFFFFFFFFFF) (/= (logand v (- +lv2-page+ 1)) 0))
             (return-from collect-cli-args (say-err "--code-base must be a 64 KiB aligned hex address")))
           (setf (lk code-base 0) v))
         (setq i (+ i 2)))
        ((arg-is-p i "--data-base")
         (when (>= (+ i 1) n) (return-from collect-cli-args (say-err "--data-base requires a hex address")))
         (let ((v (parse-hex-arg (+ i 1))))
           (declare (type u64 v))
           (when (or (= v #xFFFFFFFFFFFFFFFF) (/= (logand v (- +lv2-page+ 1)) 0))
             (return-from collect-cli-args (say-err "--data-base must be a 64 KiB aligned hex address")))
           (setf (lk data-base 0) v))
         (setq i (+ i 2)))
        ((and (> (lk arg-len i) 0) (= (lk argb (lk arg-off i)) 45))
         (host-console-error 1)
         (host-write-string "lv2elf: unknown option: ")
         (write-arg-str i)
         (host-newline)
         (host-console-error 0)
         (setf (lk failed 0) 1)
         (return-from collect-cli-args 0))
        (t
         (let ((nf (+ (lk nfiles) 1)))
           (declare (type u32 nf))
           (when (>= nf +max-files+)
             (return-from collect-cli-args (say-limit "input object files" nf (- +max-files+ 1))))
           (setf (lk nfiles) nf (lk f-arg nf) i))
         (setq i (+ i 1))))))
  (when (= (lk out-set) 0)
    (return-from collect-cli-args (say-err "usage: lv2elf -o OUTPUT.elf [--exec] INPUT.o... (or @RSPFILE)")))
  (when (= (lk nfiles) 0)
    (return-from collect-cli-args (say-err "no input object files given")))
  1)

;;; ---- ELF64 BE object header & section table reader (one file at a time) --------------------------

(defun decode-local-entry (st-other)
  "PPC64 ELFv2 local entry offset from st_other bits 7..5 (0, 0, 4, 8, 16, 32, 64)"
  (declare (type u8 st-other))
  (let ((bits (logand (ash st-other -5) 7)))
    (declare (type u8 bits))
    (if (and (>= bits 2) (<= bits 6)) (wrap 8 (ash 1 bits)) 0)))

(defun open-input-obj (file-idx)
  "open input .o FILE-IDX -> host handle >= 0, or -1 after diagnostic"
  (declare (type u32 file-idx))
  (let ((plen (stage-arg-to-path (lk f-arg file-idx))))
    (declare (type u32 plen))
    (when (= plen 0) (return-from open-input-obj -1))
    (let ((h (host-file-open +ea-path+ plen)))
      (declare (type s32 h))
      (when (< h 0)
        (say-file-err file-idx "cannot open input object" 0)
        (return-from open-input-obj -1))
      h)))

(defun read-obj-headers (h file-idx)
  "validate ELF64 BE PPC64 ET_REL header and load its section headers into lk sh-* -> 1 or 0"
  (declare (type u32 h file-idx))
  (let ((fsz (host-file-size h)))
    (declare (type s64 fsz))
    (when (< fsz 64)
      (return-from read-obj-headers (say-file-err file-idx "file smaller than 64-byte ELF64 header" (if (< fsz 0) 0 (wrap 64 fsz)))))
    (when (= (file-read-exact h 0 +ea-rela+ 64 file-idx) 0)
      (return-from read-obj-headers 0))
    (when (or (/= (mem-read 8 +ea-rela+) #x7F) (/= (mem-read 8 (+ +ea-rela+ 1)) #x45)
              (/= (mem-read 8 (+ +ea-rela+ 2)) #x4C) (/= (mem-read 8 (+ +ea-rela+ 3)) #x46))
      (return-from read-obj-headers (say-file-err file-idx "not an ELF file" 0)))
    (when (or (/= (mem-read 8 (+ +ea-rela+ 4)) 2) (/= (mem-read 8 (+ +ea-rela+ 5)) 2))
      (return-from read-obj-headers (say-file-err file-idx "expected 64-bit big-endian ELF (ELFCLASS64 ELFDATA2MSB)" 0)))
    (let ((etype (be-u16 (+ +ea-rela+ 16)))
          (emach (be-u16 (+ +ea-rela+ 18)))
          (shoff (be-u64 (+ +ea-rela+ 40)))
          (shentsz (be-u16 (+ +ea-rela+ 58)))
          (shnum (be-u16 (+ +ea-rela+ 60)))
          (shstrndx (be-u16 (+ +ea-rela+ 62))))
      (declare (type u64 etype emach shoff shentsz shnum shstrndx))
      (when (/= etype +et-rel+)
        (return-from read-obj-headers (say-file-err file-idx "expected relocatable object (ET_REL=1), got e_type" etype)))
      (when (/= emach +em-ppc64+)
        (return-from read-obj-headers (say-file-err file-idx "expected PPC64 (EM_PPC64=21), got e_machine" emach)))
      (when (or (= shnum 0) (>= shnum +max-shdrs+))
        (return-from read-obj-headers (say-limit "section headers per object" shnum (- +max-shdrs+ 1))))
      (when (or (/= shentsz 64) (> (+ shoff (* shnum 64)) (wrap 64 fsz)))
        (return-from read-obj-headers (say-file-err file-idx "invalid section header table" shnum)))
      (when (>= shstrndx shnum)
        (return-from read-obj-headers (say-file-err file-idx "invalid e_shstrndx" shstrndx)))
      (setf (lk cur-shnum) (wrap 32 shnum)
            (lk sh-sym-off 0) 0 (lk sh-sym-sz 0) 0 (lk sh-sym-entsz 0) 24
            (lk sh-sym-str-off 0) 0 (lk sh-sym-str-sz 0) 0)
      ;; Read section headers into +ea-rela+ (at most 2048 * 64 = 128 KiB <= 256 KiB)
      (when (= (file-read-exact h shoff +ea-rela+ (wrap 32 (* shnum 64)) file-idx) 0)
        (return-from read-obj-headers 0))
      (dotimes (i (wrap 32 shnum))
        (let ((at (+ +ea-rela+ (* i 64))))
          (declare (type u32 at))
          (setf (lk sh-name i) (wrap 32 (be-u32 at))
                (lk sh-type i) (wrap 32 (be-u32 (+ at 4)))
                (lk sh-flags i) (be-u64 (+ at 8))
                (lk sh-off i) (be-u64 (+ at 24))
                (lk sh-size i) (be-u64 (+ at 32))
                (lk sh-link i) (wrap 32 (be-u32 (+ at 40)))
                (lk sh-info i) (wrap 32 (be-u32 (+ at 44)))
                (lk sh-align i) (be-u64 (+ at 48))
                (lk sh-entsz i) (be-u64 (+ at 56))
                (lk sh-insec i) 0)))
      (setf (lk sh-shstr-off 0) (lk sh-off (wrap 32 shstrndx))
            (lk sh-shstr-sz 0) (lk sh-size (wrap 32 shstrndx)))
      ;; Locate SHT_SYMTAB and its linked SHT_STRTAB
      (dotimes (i (wrap 32 shnum))
        (when (= (lk sh-type i) +sht-symtab+)
          (let ((link (lk sh-link i)))
            (declare (type u32 link))
            (when (>= link (wrap 32 shnum))
              (return-from read-obj-headers (say-file-err file-idx "SHT_SYMTAB sh_link out of range" link)))
            (setf (lk sh-sym-off 0) (lk sh-off i)
                  (lk sh-sym-sz 0) (lk sh-size i)
                  (lk sh-sym-entsz 0) (lk sh-entsz i)
                  (lk sh-sym-str-off 0) (lk sh-off link)
                  (lk sh-sym-str-sz 0) (lk sh-size link)))))
      1)))

(defun load-strtab-buf (h off sz file-idx)
  "read a string table (<= +str-buf-max+) into +ea-str+ -> 1 or 0"
  (declare (type u32 h file-idx) (type u64 off sz))
  (when (> sz +str-buf-max+)
    (return-from load-strtab-buf (say-limit "object string table bytes" sz +str-buf-max+)))
  (when (> sz 0)
    (when (= (file-read-exact h off +ea-str+ (wrap 32 sz) file-idx) 0)
      (return-from load-strtab-buf 0)))
  (mem-write 8 (+ +ea-str+ (wrap 32 sz)) 0)
  1)

(defun cstr-len-at (ea max-len)
  (declare (type u32 ea max-len))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (< n max-len) (/= (mem-read 8 (+ ea n)) 0)) do (setq n (+ n 1)))
    n))

;;; ---- Pass 1: scan each .o (sections + global symbols), closing it before the next ----------------

(defun pass1-object (file-idx)
  (declare (type u32 file-idx))
  (let ((h (open-input-obj file-idx)))
    (declare (type s32 h))
    (when (< h 0) (return-from pass1-object 0))
    (let ((uh (wrap 32 h)))
      (declare (type u32 uh))
      (when (= (read-obj-headers uh file-idx) 0)
        (host-file-close uh) (return-from pass1-object 0))
      ;; 1. Load .shstrtab and classify every SHF_ALLOC section
      (when (= (load-strtab-buf uh (lk sh-shstr-off 0) (lk sh-shstr-sz 0) file-idx) 0)
        (host-file-close uh) (return-from pass1-object 0))
      (let ((shnum (lk cur-shnum)) (shstr-sz (wrap 32 (lk sh-shstr-sz 0))))
        (declare (type u32 shnum shstr-sz))
        (dotimes (i shnum)
          (let ((ty (lk sh-type i)) (fl (lk sh-flags i)))
            (declare (type u32 ty) (type u64 fl))
            (when (and (/= ty +sht-null+) (/= (logand fl +shf-alloc+) 0))
              (let* ((noff (lk sh-name i))
                     (nea (+ +ea-str+ (min noff shstr-sz)))
                     (nlen (cstr-len-at nea (- shstr-sz (min noff shstr-sz)))))
                (declare (type u32 noff nea nlen))
                (when (= (lv2-discard-p nea nlen) 0)
                  (let* ((packed (lv2-classify-section nea nlen))
                         (osec (ash packed -20))
                         (subkey (logand packed #xFFFFF)))
                    (declare (type u32 packed osec subkey))
                    (when (= osec +no-sec+)
                      (host-console-error 1)
                      (host-write-string "lv2elf: ")
                      (write-arg-str (lk f-arg file-idx))
                      (host-write-string ": orphan section ")
                      (write-mem-cstr nea nlen)
                      (host-newline)
                      (host-console-error 0)
                      (setf (lk failed 0) 1)
                      (host-file-close uh)
                      (return-from pass1-object 0))
                    (let ((id (+ (lk ninsec) 1))
                          (al (lk sh-align i)))
                      (declare (type u32 id) (type u64 al))
                      (when (>= id +max-in-secs+)
                        (host-file-close uh)
                        (return-from pass1-object (say-limit "input sections" id (- +max-in-secs+ 1))))
                      (setf (lk ninsec) id
                            (lk sh-insec i) id
                            (lk is-file id) (wrap 16 file-idx)
                            (lk is-shndx id) (wrap 16 i)
                            (lk is-osec id) (wrap 8 osec)
                            (lk is-nobits id) (if (= ty +sht-nobits+) 1 0)
                            (lk is-subkey id) subkey
                            (lk is-align id) (if (<= al 1) 1 (wrap 32 al))
                            (lk is-foff id) (lk sh-off i)
                            (lk is-size id) (lk sh-size i)
                            (lk is-rela-off id) 0
                            (lk is-rela-sz id) 0
                            (lk is-out-vaddr id) 0
                            (lk is-out-foff id) 0
                            (lk is-tls-off id) 0))))))))
        ;; 2. Attach SHT_RELA sections to their kept target input sections
        (dotimes (i shnum)
          (when (= (lk sh-type i) +sht-rela+)
            (let ((tgt (lk sh-info i)))
              (declare (type u32 tgt))
              (when (< tgt shnum)
                (let ((id (lk sh-insec tgt)))
                  (declare (type u32 id))
                  (when (/= id 0)
                    (setf (lk is-rela-off id) (lk sh-off i)
                          (lk is-rela-sz id) (lk sh-size i))))))))
        ;; 3. Stream .symtab in chunks, interning GLOBAL/WEAK symbols & SHN_COMMON & lv2_code_bytes
        (let ((sym-off (lk sh-sym-off 0)) (sym-sz (lk sh-sym-sz 0))
              (str-off (lk sh-sym-str-off 0)) (str-sz (lk sh-sym-str-sz 0)))
          (declare (type u64 sym-off sym-sz str-off str-sz))
          (when (> sym-sz 0)
            (when (= (load-strtab-buf uh str-off str-sz file-idx) 0)
              (host-file-close uh) (return-from pass1-object 0))
            (let ((nsyms (floor sym-sz 24)) (done 0) (str-lim (wrap 32 str-sz)))
              (declare (type u64 nsyms done) (type u32 str-lim))
              (loop while (< done nsyms) do
                (let* ((batch (wrap 32 (min (- nsyms done) (floor +rela-chunk+ 24))))
                       (bytes (* batch 24)))
                  (declare (type u32 batch bytes))
                  (when (= (file-read-exact uh (+ sym-off (* done 24)) +ea-rela+ bytes file-idx) 0)
                    (host-file-close uh) (return-from pass1-object 0))
                  (dotimes (k batch)
                    (let* ((at (+ +ea-rela+ (* k 24)))
                           (st-name (wrap 32 (be-u32 at)))
                           (st-info (mem-read 8 (+ at 4)))
                           (st-other (mem-read 8 (+ at 5)))
                           (st-shndx (wrap 32 (be-u16 (+ at 6))))
                           (st-val (be-u64 (+ at 8)))
                           (st-size (be-u64 (+ at 16)))
                           (bind (ash st-info -4)))
                      (declare (type u32 at st-name st-shndx) (type u8 st-info st-other bind) (type u64 st-val st-size))
                      (when (and (or (= bind +stb-global+) (= bind +stb-weak+)) (> st-name 0) (< st-name str-lim))
                        (let* ((nea (+ +ea-str+ st-name))
                               (nlen (cstr-len-at nea (- str-lim st-name)))
                               (gid (if (> nlen 0) (gsym-intern-mem nea nlen) 0)))
                          (declare (type u32 nea nlen gid))
                          (when (= gid 0)
                            (host-file-close uh) (return-from pass1-object 0))
                          (when (= st-shndx +shn-xindex+)
                            (host-file-close uh)
                            (return-from pass1-object (say-file-err file-idx "SHN_XINDEX symbols are not supported" st-shndx)))
                          (cond
                            ((= st-shndx +shn-undef+)
                             ;; Record first referencing file if still undefined
                             (when (and (= (lk g-state gid) 0) (= (lk g-file gid) 0))
                               (setf (lk g-file gid) (wrap 16 file-idx)
                                     (lk g-bind gid) bind)))
                            ((= st-shndx +shn-abs+)
                             ;; Check for lv2_code_bytes (.set lv2_code_bytes, N)
                             (when (and (= nlen 14)
                                        (= (mem-read 8 nea) 108) (= (mem-read 8 (+ nea 1)) 118)
                                        (= (mem-read 8 (+ nea 2)) 50) (= (mem-read 8 (+ nea 3)) 95)
                                        (= (mem-read 8 (+ nea 4)) 99) (= (mem-read 8 (+ nea 5)) 111)
                                        (= (mem-read 8 (+ nea 6)) 100) (= (mem-read 8 (+ nea 7)) 101)
                                        (= (mem-read 8 (+ nea 8)) 95) (= (mem-read 8 (+ nea 9)) 98)
                                        (= (mem-read 8 (+ nea 10)) 121) (= (mem-read 8 (+ nea 11)) 116)
                                        (= (mem-read 8 (+ nea 12)) 101) (= (mem-read 8 (+ nea 13)) 115))
                               (setf (lk code-bytes 0) st-val (lk has-code-bytes) 1))
                             ;; two equal absolute values are one; against a place in a section there is no telling
                             (when (and (= (lk g-bind gid) +stb-global+) (= bind +stb-global+)
                                        (or (= (lk g-state gid) 1)
                                            (and (= (lk g-state gid) 2) (/= (lk g-val gid) st-val))))
                               (host-file-close uh)
                               (return-from pass1-object (say-duplicate gid file-idx)))
                             (when (or (= (lk g-state gid) 0) (= (lk g-state gid) 3)
                                       (and (= (lk g-bind gid) +stb-weak+) (= bind +stb-global+)))
                               (setf (lk g-state gid) 2 (lk g-val gid) st-val (lk g-insec gid) 0
                                     (lk g-file gid) (wrap 16 file-idx) (lk g-bind gid) bind
                                     (lk g-locoff gid) 0 (lk g-tls gid) 0)))
                            ((= st-shndx +shn-common+)
                             (let ((al (if (<= st-val 1) 1 (wrap 32 st-val))))
                               (declare (type u32 al))
                               (cond
                                 ((= (lk g-state gid) 0)
                                  (setf (lk g-state gid) 3 (lk g-com-align gid) al (lk g-com-size gid) st-size
                                        (lk g-file gid) (wrap 16 file-idx) (lk g-bind gid) bind))
                                 ((= (lk g-state gid) 3)
                                  (when (> al (lk g-com-align gid)) (setf (lk g-com-align gid) al))
                                  (when (> st-size (lk g-com-size gid)) (setf (lk g-com-size gid) st-size))))))
                            ((< st-shndx shnum)
                             (let ((insec (lk sh-insec st-shndx)))
                               (declare (type u32 insec))
                               (when (/= insec 0)
                                 (let ((cur-st (lk g-state gid))
                                       (cur-bind (lk g-bind gid)))
                                   (declare (type u8 cur-st cur-bind))
                                   (when (and (or (= cur-st 1) (= cur-st 2)) (= cur-bind +stb-global+) (= bind +stb-global+))
                                     (host-file-close uh)
                                     (return-from pass1-object (say-duplicate gid file-idx)))
                                   ;; Define if undef, common, linker-default, or overriding weak with strong
                                   (when (or (= cur-st 0) (= cur-st 3) (= cur-st 4)
                                             (and (= cur-bind +stb-weak+) (= bind +stb-global+)))
                                     (let ((osec (lk is-osec insec)))
                                       (declare (type u8 osec))
                                       (setf (lk g-state gid) 1
                                             (lk g-val gid) st-val
                                             (lk g-insec gid) insec
                                             (lk g-file gid) (wrap 16 file-idx)
                                             (lk g-bind gid) bind
                                             (lk g-locoff gid) (decode-local-entry st-other)
                                             (lk g-tls gid) (if (or (= osec +osec-tdata+) (= osec +osec-tbss+)) 1 0))))))))))))
                  (setq done (+ done batch)))))))))
      (host-file-close uh)
      1)))

;;; ---- Layout phase: assign vaddr, foff, PHDRs, COMMONs, .TOC., linker symbols ---------------------

(defun order-less-p (a b)
  (declare (type u32 a b))
  (let ((oa (lk is-osec a)) (ob (lk is-osec b)))
    (declare (type u8 oa ob))
    (cond ((/= oa ob) (< oa ob))
          ((/= (lk is-subkey a) (lk is-subkey b)) (< (lk is-subkey a) (lk is-subkey b)))
          ((/= (lk is-file a) (lk is-file b)) (< (lk is-file a) (lk is-file b)))
          (t (< (lk is-shndx a) (lk is-shndx b))))))

(defun sort-contributions ()
  "insertion/shell sort of 1..ninsec into lk order (stable on (osec, subkey, file, shndx))"
  (let ((n (lk ninsec)))
    (declare (type u32 n))
    (dotimes (i n) (setf (lk order i) (+ i 1)))
    (let ((gap 1))
      (declare (type u32 gap))
      (loop while (< gap (floor n 3)) do (setq gap (+ (* gap 3) 1)))
      (loop while (>= gap 1) do
        (loop for i from gap below n do
          (let ((key (lk order i)) (j i))
            (declare (type u32 key j))
            (loop while (and (>= j gap) (order-less-p key (lk order (- j gap)))) do
              (setf (lk order j) (lk order (- j gap)))
              (setq j (- j gap)))
            (setf (lk order j) key)))
        (setq gap (floor gap 3)))))
  nil)

(defun compute-layout ()
  "assign addresses & file offsets from tools/lv2/lv2layout.lisp -> 1 or 0"
  (lv2-init-phdr-meta)
  (sort-contributions)
  (let* ((ehdr-phdrs (+ 64 (* +n-phdrs+ 56)))
         (code-base (lk code-base 0))
         (data-base (lk data-base 0))
         (dot (+ code-base ehdr-phdrs))
         (foff ehdr-phdrs)
         (seg-v0 code-base) (seg-f0 0)
         (seg-v1 0) (seg-f1 0) (seg-m1 0) (seg-fs1 0)
         (seg-v2 0) (seg-f2 0) (seg-m2 0) (seg-fs2 0)
         (seg-v3 0) (seg-f3 0) (seg-m3 0) (seg-fs3 0)
         (seg-fs0 0) (seg-m0 0)
         (tls-v 0) (tls-f 0) (tls-fs 0) (tls-ms 0) (tls-al 1)
         (ord-i 0) (ninsec (lk ninsec)))
    (declare (type u64 ehdr-phdrs code-base data-base dot foff
                   seg-v0 seg-f0 seg-v1 seg-f1 seg-m1 seg-fs1
                   seg-v2 seg-f2 seg-m2 seg-fs2 seg-v3 seg-f3 seg-m3 seg-fs3
                   seg-fs0 seg-m0 tls-v tls-f tls-fs tls-ms tls-al)
             (type u32 ord-i ninsec))
    (dotimes (osec +n-osecs+)
      (let ((kind (lv2-sec-kind osec))
            (min-al (lv2-sec-min-align osec))
            (end-al (lv2-sec-end-align osec)))
        (declare (type u32 kind min-al end-al))
        ;; Segment boundary transitions (exact match to lv2layout.lisp)
        (cond
          ((= osec +osec-data-start+)
           (setq seg-m0 (- dot seg-v0))
           (setq dot (align-up dot +lv2-page+)
                 foff (align-up foff +lv2-page+)
                 seg-v1 dot seg-f1 foff))
          ((= osec +osec-srodata-start+)
           (setq seg-fs1 (- foff seg-f1) seg-m1 (- dot seg-v1))
           (when (> dot data-base)
             (return-from compute-layout (say-limit "code+data end address past data-base" dot data-base)))
           (setq dot data-base
                 foff (align-up foff +lv2-page+)
                 seg-v2 dot seg-f2 foff))
          ((= osec +osec-sdata-start+)
           (setq seg-fs2 (- foff seg-f2) seg-m2 (- dot seg-v2))
           (setq dot (align-up dot +lv2-page+)
                 foff (align-up foff +lv2-page+)
                 seg-v3 dot seg-f3 foff)))
        ;; First compute max alignment of this output section's contributions
        (let ((sec-al min-al) (scan ord-i))
          (declare (type u64 sec-al) (type u32 scan))
          (loop while (and (< scan ninsec) (= (lk is-osec (lk order scan)) osec)) do
            (let ((ca (lk is-align (lk order scan))))
              (declare (type u32 ca))
              (when (> ca sec-al) (setq sec-al ca)))
            (setq scan (+ scan 1)))
          (when (= kind 2) ; :codecache
            (setq sec-al (if (> (lk code-bytes 0) 0) +lv2-page+ 1)))
          (when (= kind 5) ; :bss — include COMMON alignments
            (loop for g from 1 to (lk ngsyms) do
              (when (and (= (lk g-state g) 3) (> (lk g-com-align g) sec-al))
                (setq sec-al (lk g-com-align g)))))
          ;; Align section start
          (cond
            ((= kind 1) ; :room
             (setf (lk os-vaddr osec) dot (lk os-foff osec) foff (lk os-align osec) 1 (lk os-has osec) 1)
             (setq dot (+ dot +lv2-room+) foff (+ foff +lv2-room+))
             (setf (lk os-end-vaddr osec) dot (lk os-end-foff osec) foff)
             (when (= osec (- +osec-codecache+ 1)) (setq seg-fs0 (- foff seg-f0))))
            ((= kind 2) ; :codecache (NOLOAD)
             (setq dot (align-up dot sec-al))
             (setf (lk os-vaddr osec) dot (lk os-foff osec) foff (lk os-align osec) sec-al (lk os-has osec) 1)
             (setq dot (+ dot (lk code-bytes 0)))
             (setf (lk os-end-vaddr osec) dot (lk os-end-foff osec) foff))
            ((= kind 4) ; :tbss (does not advance :data dot or foff!)
             (let ((tbss-off (align-up tls-fs sec-al)) (cur 0))
               (declare (type u64 tbss-off cur))
               (when (> sec-al tls-al) (setq tls-al sec-al))
               (when (= tls-v 0) (setq tls-v dot tls-f foff))
               (setf (lk os-vaddr osec) dot (lk os-foff osec) foff (lk os-align osec) sec-al)
               (setq cur tbss-off)
               (loop while (and (< ord-i ninsec) (= (lk is-osec (lk order ord-i)) osec)) do
                 (let* ((id (lk order ord-i))
                        (al (lk is-align id))
                        (sz (lk is-size id)))
                   (declare (type u32 id al) (type u64 sz))
                   (setq cur (align-up cur al))
                   (setf (lk is-out-vaddr id) (+ tls-v cur)
                         (lk is-out-foff id) foff
                         (lk is-tls-off id) cur
                         (lk os-has osec) 1)
                   (setq cur (+ cur sz) ord-i (+ ord-i 1))))
               (setq tls-ms cur)
               (setf (lk os-end-vaddr osec) dot (lk os-end-foff osec) foff)))
            (t
             ;; Normal :progbits, :tdata, or :bss
             (let ((aligned (align-up dot sec-al)))
               (declare (type u64 aligned))
               (unless (= kind 5) (setq foff (+ foff (- aligned dot))))
               (setq dot aligned))
             (setf (lk os-vaddr osec) dot (lk os-foff osec) foff (lk os-align osec) sec-al)
             (when (= kind 3) ; :tdata
               (setq tls-v dot tls-f foff tls-al sec-al))
             (loop while (and (< ord-i ninsec) (= (lk is-osec (lk order ord-i)) osec)) do
               (let* ((id (lk order ord-i))
                      (al (lk is-align id))
                      (sz (lk is-size id))
                      (aligned (align-up dot al)))
                 (declare (type u32 id al) (type u64 sz aligned))
                 (unless (= kind 5) (setq foff (+ foff (- aligned dot))))
                 (setq dot aligned)
                 (setf (lk is-out-vaddr id) dot
                       (lk is-out-foff id) foff
                       (lk is-tls-off id) (if (= kind 3) (- dot tls-v) 0)
                       (lk os-has osec) 1)
                 (setq dot (+ dot sz))
                 (unless (= kind 5) (setq foff (+ foff sz)))
                 (setq ord-i (+ ord-i 1))))
             ;; Place COMMON symbols in .bss
             (when (= kind 5)
               (loop for g from 1 to (lk ngsyms) do
                 (when (= (lk g-state g) 3)
                   (setq dot (align-up dot (lk g-com-align g)))
                   (setf (lk g-val g) dot (lk g-state g) 1 (lk g-insec g) 0 (lk os-has osec) 1)
                   (setq dot (+ dot (lk g-com-size g))))))
             ;; Optional end alignment (e.g. .sys_proc_param . = ALIGN(8))
             (when (> end-al 1)
               (let ((aligned (align-up dot end-al)))
                 (declare (type u64 aligned))
                 (unless (= kind 5) (setq foff (+ foff (- aligned dot))))
                 (setq dot aligned)))
             (setf (lk os-end-vaddr osec) dot (lk os-end-foff osec) foff)
             (when (= kind 3) ; :tdata
               (setq tls-fs (- dot tls-v) tls-ms tls-fs)))))))
    (setq seg-fs3 (- foff seg-f3) seg-m3 (- dot seg-v3))
    (setf (lk total-file 0) foff)
    (when (> dot #x100000000)
      (return-from compute-layout (say-limit "linked image end address (32-bit LV2 space)" dot #x100000000)))
    ;; Check static GameOS 213 MiB segment memory budget (rounded to 64 KiB pages)
    (let ((mem-total (+ (align-up seg-m0 +lv2-page+) (align-up seg-m1 +lv2-page+)
                        (align-up seg-m2 +lv2-page+) (align-up seg-m3 +lv2-page+))))
      (declare (type u64 mem-total))
      (when (> mem-total +lv2-max-mem+)
        (return-from compute-layout (say-limit "LV2 PT_LOAD static memory bytes" mem-total +lv2-max-mem+))))
    ;; Fill all 8 PHDRs (indices match tools/lv2/lv2layout.lisp *lv2-phdrs*)
    (setf (lk ph-off 0) seg-f0 (lk ph-vaddr 0) seg-v0 (lk ph-filesz 0) seg-fs0 (lk ph-memsz 0) seg-m0 (lk ph-align 0) +lv2-page+)
    (setf (lk ph-off 1) seg-f1 (lk ph-vaddr 1) seg-v1 (lk ph-filesz 1) seg-fs1 (lk ph-memsz 1) seg-m1 (lk ph-align 1) +lv2-page+)
    (setf (lk ph-off 2) seg-f2 (lk ph-vaddr 2) seg-v2 (lk ph-filesz 2) seg-fs2 (lk ph-memsz 2) seg-m2 (lk ph-align 2) +lv2-page+)
    (setf (lk ph-off 3) seg-f3 (lk ph-vaddr 3) seg-v3 (lk ph-filesz 3) seg-fs3 (lk ph-memsz 3) seg-m3 (lk ph-align 3) +lv2-page+)
    (setf (lk ph-off 4) 0 (lk ph-vaddr 4) 0 (lk ph-filesz 4) 0 (lk ph-memsz 4) 0 (lk ph-align 4) 0)
    (setf (lk ph-off 5) tls-f (lk ph-vaddr 5) tls-v (lk ph-filesz 5) tls-fs (lk ph-memsz 5) tls-ms (lk ph-align 5) tls-al)
    (setf (lk ph-off 6) (lk os-foff +osec-param+) (lk ph-vaddr 6) (lk os-vaddr +osec-param+)
          (lk ph-filesz 6) (- (lk os-end-vaddr +osec-param+) (lk os-vaddr +osec-param+))
          (lk ph-memsz 6) (- (lk os-end-vaddr +osec-param+) (lk os-vaddr +osec-param+))
          (lk ph-align 6) (lk os-align +osec-param+))
    (setf (lk ph-off 7) (lk os-foff +osec-prx+) (lk ph-vaddr 7) (lk os-vaddr +osec-prx+)
          (lk ph-filesz 7) (- (lk os-end-vaddr +osec-prx+) (lk os-vaddr +osec-prx+))
          (lk ph-memsz 7) (- (lk os-end-vaddr +osec-prx+) (lk os-vaddr +osec-prx+))
          (lk ph-align 7) (lk os-align +osec-prx+))
    (setf (lk tls-filesz 0) tls-fs (lk tls-memsz 0) tls-ms (lk tls-align 0) tls-al)
    ;; Compute .TOC. = vaddr(.got) + 0x8000 and finalize linker-defined symbols
    (setf (lk toc-vaddr 0) (+ (lk os-vaddr +osec-toc+) +lv2-toc-bias+))
    (lv2-finalize-linker-syms)
    ;; Resolve final addresses of all global defined symbols and check for undefined strong symbols
    (loop for g from 1 to (lk ngsyms) do
      (let ((st (lk g-state g)))
        (declare (type u8 st))
        (case st
          (0
            (when (/= (lk g-bind g) +stb-weak+)
              (host-console-error 1)
              (host-write-string "lv2elf: undefined symbol ")
              (write-str-pool (lk g-noff g) (lk g-nlen g))
              (when (> (lk g-file g) 0)
                (host-write-string " referenced by ")
                (write-arg-str (lk f-arg (lk g-file g))))
              (host-newline)
              (host-console-error 0)
              (setf (lk failed 0) 1)
              (return-from compute-layout 0)))
          (1
            (let ((insec (lk g-insec g)))
              (declare (type u32 insec))
              (when (/= insec 0)
                (if (= (lk g-tls g) 1)
                    (setf (lk g-val g) (+ (lk is-tls-off insec) (lk g-val g)))
                    (setf (lk g-val g) (+ (lk is-out-vaddr insec) (lk g-val g))))))))))
    ;; Resolve entry symbol (from tools/lv2/lv2layout.lisp)
    (let ((ent (gsym-find-lit +lv2-entry-name+)))
      (declare (type u32 ent))
      (when (or (= ent 0) (= (lk g-state ent) 0))
        (return-from compute-layout (say-err "missing entry symbol lv2_start (start.c.o not linked?)")))
      (setf (lk entry-vaddr 0) (lk g-val ent)))
    1))

;;; ---- Pass 2: stream ELF64 BE headers, relocations, and section bytes to output -------------------

(defun write-elf-headers (out-h)
  "write 64-byte big-endian ELF64 header and 8 PHDRs at offset 0 of OUT-H -> 1 or 0"
  (declare (type u32 out-h))
  (let ((hdr-bytes (+ 64 (* +n-phdrs+ 56))))
    (declare (type u32 hdr-bytes))
    (dotimes (i hdr-bytes) (mem-write 8 (+ +ea-rela+ i) 0))
    ;; Elf64_Ehdr
    (mem-write 8 +ea-rela+ #x7F)
    (mem-write 8 (+ +ea-rela+ 1) #x45)
    (mem-write 8 (+ +ea-rela+ 2) #x4C)
    (mem-write 8 (+ +ea-rela+ 3) #x46)
    (mem-write 8 (+ +ea-rela+ 4) 2)               ; ELFCLASS64
    (mem-write 8 (+ +ea-rela+ 5) 2)               ; ELFDATA2MSB
    (mem-write 8 (+ +ea-rela+ 6) 1)               ; EV_CURRENT
    (mem-write 8 (+ +ea-rela+ 7) +lv2-elf-osabi+) ; EI_OSABI = LV2 (0x66)
    (put-be-u16 (+ +ea-rela+ 16) +et-exec+)
    (put-be-u16 (+ +ea-rela+ 18) +em-ppc64+)
    (put-be-u32 (+ +ea-rela+ 20) 1)               ; EV_CURRENT
    (put-be-u64 (+ +ea-rela+ 24) (lk entry-vaddr 0))
    (put-be-u64 (+ +ea-rela+ 32) 64)              ; e_phoff
    (put-be-u64 (+ +ea-rela+ 40) 0)               ; e_shoff (none needed)
    (put-be-u32 (+ +ea-rela+ 48) 1)               ; e_flags = 1 (entry is OPD descriptor, lv2pack.py)
    (put-be-u16 (+ +ea-rela+ 52) 64)              ; e_ehsize
    (put-be-u16 (+ +ea-rela+ 54) 56)              ; e_phentsize
    (put-be-u16 (+ +ea-rela+ 56) +n-phdrs+)       ; e_phnum = 8
    (put-be-u16 (+ +ea-rela+ 58) 0)               ; e_shentsize
    (put-be-u16 (+ +ea-rela+ 60) 0)               ; e_shnum
    (put-be-u16 (+ +ea-rela+ 62) 0)               ; e_shstrndx
    ;; 8 Elf64_Phdr entries
    (dotimes (p +n-phdrs+)
      (let ((at (+ +ea-rela+ 64 (* p 56))))
        (declare (type u32 at))
        (put-be-u32 at (lk ph-type p))
        (put-be-u32 (+ at 4) (lk ph-flags p))
        (put-be-u64 (+ at 8) (lk ph-off p))
        (put-be-u64 (+ at 16) (lk ph-vaddr p))
        (put-be-u64 (+ at 24) (lk ph-vaddr p))
        (put-be-u64 (+ at 32) (lk ph-filesz p))
        (put-be-u64 (+ at 40) (lk ph-memsz p))
        (put-be-u64 (+ at 48) (lk ph-align p))))
    (file-write-exact out-h 0 +ea-rela+ hdr-bytes)))

(defun load-file-syms (uh file-idx)
  "resolve all symbols of input object FILE-IDX into lk ls-* for Pass 2 relocation -> 1 or 0"
  (declare (type u32 uh file-idx))
  (let ((sym-off (lk sh-sym-off 0)) (sym-sz (lk sh-sym-sz 0))
        (str-off (lk sh-sym-str-off 0)) (str-sz (lk sh-sym-str-sz 0))
        (shnum (lk cur-shnum)))
    (declare (type u64 sym-off sym-sz str-off str-sz) (type u32 shnum))
    (setf (lk cur-nsyms) 0)
    (when (= sym-sz 0) (return-from load-file-syms 1))
    (let ((nsyms (floor sym-sz 24)))
      (declare (type u64 nsyms))
      (when (> nsyms +max-lsyms+)
        (return-from load-file-syms (say-limit "symbols in one object" nsyms +max-lsyms+)))
      (when (= (load-strtab-buf uh str-off str-sz file-idx) 0)
        (return-from load-file-syms 0))
      (setf (lk cur-nsyms) (wrap 32 nsyms))
      (let ((done 0) (str-lim (wrap 32 str-sz)))
        (declare (type u64 done) (type u32 str-lim))
        (loop while (< done nsyms) do
          (let* ((batch (wrap 32 (min (- nsyms done) (floor +rela-chunk+ 24))))
                 (bytes (* batch 24)))
            (declare (type u32 batch bytes))
            (when (= (file-read-exact uh (+ sym-off (* done 24)) +ea-rela+ bytes file-idx) 0)
              (return-from load-file-syms 0))
            (dotimes (k batch)
              (let* ((si (+ (wrap 32 done) k))
                     (at (+ +ea-rela+ (* k 24)))
                     (st-name (wrap 32 (be-u32 at)))
                     (st-info (mem-read 8 (+ at 4)))
                     (st-other (mem-read 8 (+ at 5)))
                     (st-shndx (wrap 32 (be-u16 (+ at 6))))
                     (st-val (be-u64 (+ at 8)))
                     (bind (ash st-info -4)))
                (declare (type u32 si at st-name st-shndx) (type u8 st-info st-other bind) (type u64 st-val))
                (setf (lk ls-val si) 0 (lk ls-locoff si) 0 (lk ls-tls si) 0 (lk ls-def si) 0)
                (cond
                  ((= si 0) nil)
                  ((or (= bind +stb-global+) (= bind +stb-weak+))
                   (when (and (> st-name 0) (< st-name str-lim))
                     (let* ((nea (+ +ea-str+ st-name))
                            (nlen (cstr-len-at nea (- str-lim st-name)))
                            (gid (if (> nlen 0) (gsym-intern-mem nea nlen) 0)))
                       (declare (type u32 nea nlen gid))
                       (when (/= gid 0)
                         (setf (lk ls-val si) (lk g-val gid)
                               (lk ls-locoff si) (lk g-locoff gid)
                               (lk ls-tls si) (lk g-tls gid)
                               (lk ls-def si) 1)))))
                  ((= st-shndx +shn-abs+)
                   (setf (lk ls-val si) st-val (lk ls-def si) 1))
                  ((and (> st-shndx 0) (< st-shndx shnum))
                   (let ((insec (lk sh-insec st-shndx)))
                     (declare (type u32 insec))
                     (when (/= insec 0)
                       (let ((osec (lk is-osec insec)))
                         (declare (type u8 osec))
                         (if (or (= osec +osec-tdata+) (= osec +osec-tbss+))
                             (setf (lk ls-val si) (+ (lk is-tls-off insec) st-val)
                                   (lk ls-tls si) 1 (lk ls-def si) 1)
                             (setf (lk ls-val si) (+ (lk is-out-vaddr insec) st-val)
                                   (lk ls-locoff si) (decode-local-entry st-other)
                                   (lk ls-def si) 1)))))))))
            (setq done (+ done batch))))))
    1))

(defun ppc-ha16 (v)
  (declare (type u64 v))
  (ldb (byte 16 16) (wrap 64 (+ v #x8000))))

(defun fits-16-p (d)
  "is D, of 64 bits with a sign, one of 16?"
  (declare (type u64 d))
  (or (< d #x8000) (>= d #xFFFFFFFFFFFF8000)))

(defun say-wide (file-idx what place d)
  "the relocation WHAT at PLACE has 16 bits for the distance D, which needs more"
  (declare (type u32 file-idx) (type string what) (type u64 place d))
  (host-console-error 1)
  (host-write-string "lv2elf: ")
  (write-arg-str (lk f-arg file-idx))
  (host-write-string ": ")
  (host-write-string what)
  (host-write-string " at ")
  (host-write-udec place)
  (host-write-string " has 16 bits with a sign, and the value is ")
  (when (logbitp 63 d) (host-write-string "-"))
  (host-write-udec (if (logbitp 63 d) (wrap 64 (- 0 d)) d))
  (host-newline)
  (host-console-error 0)
  (setf (lk failed 0) 1)
  0)

(defun reloc-bytes (r-type)
  "how many bytes a relocation of R-TYPE writes"
  (declare (type u32 r-type))
  (case r-type
    (#.+r-ppc64-none+ 0)
    ((#.+r-ppc64-addr64+ #.+r-ppc64-rel64+ #.+r-ppc64-toc+) 8)
    ((#.+r-ppc64-addr32+ #.+r-ppc64-rel24+ #.+r-ppc64-rel14+ #.+r-ppc64-rel32+) 4)
    (t 2)))

(defun apply-reloc (file-idx chunk-ea chunk-off chunk-len sec-vaddr r-off r-sym r-type r-add)
  "apply one PPC64 ELFv2 relocation if R-OFF lies inside [CHUNK-OFF, CHUNK-OFF+CHUNK-LEN) -> 1 or 0"
  (declare (type u32 file-idx chunk-ea chunk-len r-sym r-type)
           (type u64 chunk-off sec-vaddr r-off r-add))
  (when (or (= r-type +r-ppc64-none+) (< r-off chunk-off) (>= r-off (+ chunk-off chunk-len)))
    (return-from apply-reloc 1))
  (when (>= r-sym (lk cur-nsyms))
    (return-from apply-reloc (say-file-err file-idx "relocation symbol index out of range" r-sym)))
  (when (and (/= r-sym 0) (= (lk ls-def r-sym) 0))
    (return-from apply-reloc (say-file-err file-idx "relocation against a symbol of a section that is left out, symbol" r-sym)))
  ;; a chunk ends at a multiple of 8, so only one that is not aligned goes over its end
  (when (> (+ r-off (reloc-bytes r-type)) (+ chunk-off chunk-len))
    (return-from apply-reloc (say-file-err file-idx "relocation not aligned across two chunks of a section, at" r-off)))
  (let* ((ea (+ chunk-ea (wrap 32 (- r-off chunk-off))))
         (place (+ sec-vaddr r-off))
         (s (lk ls-val r-sym))
         (loc (lk ls-locoff r-sym))
         (toc (lk toc-vaddr 0))
         (sa (wrap 64 (+ s r-add))))
    (declare (type u32 ea) (type u64 place s toc sa) (type u8 loc))
    (case r-type
      (#.+r-ppc64-addr32+
       (when (> sa #xFFFFFFFF)
         (return-from apply-reloc (say-limit "R_PPC64_ADDR32 value" sa #xFFFFFFFF)))
       (put-be-u32 ea sa))
      (#.+r-ppc64-addr64+
       (put-be-u64 ea sa))
      (#.+r-ppc64-addr16-lo+
       (put-be-u16 ea (ldb (byte 16 0) sa)))
      (#.+r-ppc64-addr16-hi+
       (put-be-u16 ea (ldb (byte 16 16) sa)))
      (#.+r-ppc64-addr16-ha+
       (put-be-u16 ea (ppc-ha16 sa)))
      (#.+r-ppc64-rel24+
       (let ((d (wrap 64 (- (+ s loc r-add) place))))
         (declare (type u64 d))
         (when (/= (logand d 3) 0)
           (return-from apply-reloc (say-file-err file-idx "R_PPC64_REL24 target not 4-byte aligned" place)))
         (when (and (>= d #x2000000) (< d #xFFFFFFFFFE000000))
           (let ((mag (if (< d #x8000000000000000) d (wrap 64 (- 0 d)))))
             (declare (type u64 mag))
             (return-from apply-reloc (say-limit "R_PPC64_REL24 branch distance bytes" mag #x1FFFFFC))))
         (let ((w (be-u32 ea)))
           (declare (type u64 w))
           (put-be-u32 ea (logior (logand w #xFC000003) (logand d #x03FFFFFC))))))
      (#.+r-ppc64-rel14+
       (let ((d (wrap 64 (- (+ s loc r-add) place))))
         (declare (type u64 d))
         (when (or (/= (logand d 3) 0) (and (>= d #x8000) (< d #xFFFFFFFFFFFF8000)))
           (return-from apply-reloc (say-limit "R_PPC64_REL14 branch distance bytes" (logand d #xFFFFFFFF) #x7FFC)))
         (let ((w (be-u32 ea)))
           (declare (type u64 w))
           (put-be-u32 ea (logior (logand w #xFFFF0003) (logand d #x0000FFFC))))))
      (#.+r-ppc64-rel32+
       (let ((d (wrap 64 (- sa place))))
         (declare (type u64 d))
         (when (and (>= d #x80000000) (< d #xFFFFFFFF80000000))
           (return-from apply-reloc (say-limit "R_PPC64_REL32 distance" (ldb (byte 32 0) d) #x7FFFFFFF)))
         (put-be-u32 ea (ldb (byte 32 0) d))))
      (#.+r-ppc64-rel64+
       (put-be-u64 ea (wrap 64 (- sa place))))
      ((#.+r-ppc64-rel16+ #.+r-ppc64-rel16-lo+)
       (let ((d (wrap 64 (- sa place))))
         (declare (type u64 d))
         (when (and (= r-type +r-ppc64-rel16+) (not (fits-16-p d)))
           (return-from apply-reloc (say-wide file-idx "R_PPC64_REL16" place d)))
         (put-be-u16 ea (ldb (byte 16 0) d))))
      (#.+r-ppc64-rel16-hi+
       (put-be-u16 ea (ldb (byte 16 16) (wrap 64 (- sa place)))))
      (#.+r-ppc64-rel16-ha+
       (put-be-u16 ea (ppc-ha16 (wrap 64 (- sa place)))))
      (#.+r-ppc64-toc+
       (put-be-u64 ea toc))
      ((#.+r-ppc64-toc16+ #.+r-ppc64-toc16-lo+)
       (let ((d (wrap 64 (- sa toc))))
         (declare (type u64 d))
         (when (and (= r-type +r-ppc64-toc16+) (not (fits-16-p d)))
           (return-from apply-reloc (say-wide file-idx "R_PPC64_TOC16" place d)))
         (put-be-u16 ea (ldb (byte 16 0) d))))
      (#.+r-ppc64-toc16-hi+
       (put-be-u16 ea (ldb (byte 16 16) (wrap 64 (- sa toc)))))
      (#.+r-ppc64-toc16-ha+
       (put-be-u16 ea (ppc-ha16 (wrap 64 (- sa toc)))))
      ((#.+r-ppc64-toc16-ds+ #.+r-ppc64-toc16-lo-ds+)
       (let ((d (wrap 64 (- sa toc))))
         (declare (type u64 d))
         (when (/= (logand d 3) 0)
           (return-from apply-reloc (say-file-err file-idx "R_PPC64_TOC16_*_DS offset not 4-byte aligned" place)))
         (when (and (= r-type +r-ppc64-toc16-ds+) (not (fits-16-p d)))
           (return-from apply-reloc (say-wide file-idx "R_PPC64_TOC16_DS" place d)))
         (put-be-u16 ea (logior (logand (be-u16 ea) 3) (logand d #xFFFC)))))
      ((#.+r-ppc64-tprel16+ #.+r-ppc64-tprel16-lo+)
       (let ((d (wrap 64 (- sa +lv2-tls-bias+))))
         (declare (type u64 d))
         (when (and (= r-type +r-ppc64-tprel16+) (not (fits-16-p d)))
           (return-from apply-reloc (say-wide file-idx "R_PPC64_TPREL16" place d)))
         (put-be-u16 ea (ldb (byte 16 0) d))))
      (#.+r-ppc64-tprel16-hi+
       (put-be-u16 ea (ldb (byte 16 16) (wrap 64 (- sa +lv2-tls-bias+)))))
      (#.+r-ppc64-tprel16-ha+
       (put-be-u16 ea (ppc-ha16 (wrap 64 (- sa +lv2-tls-bias+)))))
      ((#.+r-ppc64-tprel16-ds+ #.+r-ppc64-tprel16-lo-ds+)
       (let ((d (wrap 64 (- sa +lv2-tls-bias+))))
         (declare (type u64 d))
         (when (/= (logand d 3) 0)
           (return-from apply-reloc (say-file-err file-idx "R_PPC64_TPREL16_*_DS offset not 4-byte aligned" place)))
         (when (and (= r-type +r-ppc64-tprel16-ds+) (not (fits-16-p d)))
           (return-from apply-reloc (say-wide file-idx "R_PPC64_TPREL16_DS" place d)))
         (put-be-u16 ea (logior (logand (be-u16 ea) 3) (logand d #xFFFC)))))
      (t
       (return-from apply-reloc (say-file-err file-idx "unsupported PPC64 relocation type" r-type)))))
  1)

(defun stream-relocate-section (uh out-h file-idx insec)
  "stream input section INSEC through +ea-io+ (4 MiB chunks), applying .rela entries -> 1 or 0"
  (declare (type u32 uh out-h file-idx insec))
  (let ((sz (lk is-size insec))
        (foff (lk is-foff insec))
        (out-foff (lk is-out-foff insec))
        (sec-vaddr (lk is-out-vaddr insec))
        (rela-off (lk is-rela-off insec))
        (rela-sz (lk is-rela-sz insec)))
    (declare (type u64 sz foff out-foff sec-vaddr rela-off rela-sz))
    (when (or (= sz 0) (= (lk is-nobits insec) 1)) (return-from stream-relocate-section 1))
    (let ((chunk-off 0) (nrel (floor rela-sz 24)))
      (declare (type u64 chunk-off nrel))
      (loop while (< chunk-off sz) do
        (let ((chunk-len (wrap 32 (min (- sz chunk-off) +io-chunk+))))
          (declare (type u32 chunk-len))
          (when (= (file-read-exact uh (+ foff chunk-off) +ea-io+ chunk-len file-idx) 0)
            (return-from stream-relocate-section 0))
          ;; Stream .rela entries in 256 KiB batches
          (let ((rdone 0))
            (declare (type u64 rdone))
            (loop while (< rdone nrel) do
              (let* ((rbatch (wrap 32 (min (- nrel rdone) (floor +rela-chunk+ 24))))
                     (rbytes (* rbatch 24)))
                (declare (type u32 rbatch rbytes))
                (when (= (file-read-exact uh (+ rela-off (* rdone 24)) +ea-rela+ rbytes file-idx) 0)
                  (return-from stream-relocate-section 0))
                (dotimes (k rbatch)
                  (let* ((at (+ +ea-rela+ (* k 24)))
                         (r-off (be-u64 at))
                         (r-info (be-u64 (+ at 8)))
                         (r-add (be-u64 (+ at 16)))
                         (r-sym (wrap 32 (ash r-info -32)))
                         (r-type (wrap 32 (logand r-info #xFFFFFFFF))))
                    (declare (type u32 at r-sym r-type) (type u64 r-off r-info r-add))
                    (when (and (= chunk-off 0) (or (> r-off sz) (> (reloc-bytes r-type) (- sz r-off))))
                      (return-from stream-relocate-section
                        (say-file-err file-idx "relocation past the end of its section, at" r-off)))
                    (when (= (apply-reloc file-idx +ea-io+ chunk-off chunk-len sec-vaddr r-off r-sym r-type r-add) 0)
                      (return-from stream-relocate-section 0))))
                (setq rdone (+ rdone rbatch)))))
          (when (= (file-write-exact out-h (+ out-foff chunk-off) +ea-io+ chunk-len) 0)
            (return-from stream-relocate-section 0))
          (setq chunk-off (+ chunk-off chunk-len)))))
    1))

(defun pass2-object (out-h file-idx)
  (declare (type u32 out-h file-idx))
  (let ((h (open-input-obj file-idx)))
    (declare (type s32 h))
    (when (< h 0) (return-from pass2-object 0))
    (let ((uh (wrap 32 h)))
      (declare (type u32 uh))
      (when (= (read-obj-headers uh file-idx) 0)
        (host-file-close uh) (return-from pass2-object 0))
      ;; Rebuild sh-insec map for this file from the already-recorded contributions
      (loop for id from 1 to (lk ninsec) do
        (when (= (lk is-file id) file-idx)
          (setf (lk sh-insec (lk is-shndx id)) id)))
      (when (= (load-file-syms uh file-idx) 0)
        (host-file-close uh) (return-from pass2-object 0))
      (loop for id from 1 to (lk ninsec) do
        (when (= (lk is-file id) file-idx)
          (when (= (stream-relocate-section uh out-h file-idx id) 0)
            (host-file-close uh) (return-from pass2-object 0))))
      (host-file-close uh)
      1)))

;;; ---- top-level entry point -----------------------------------------------------------------------

(defun lv2elf-run ()
  "link input PPC64 BE .o files into an LV2 ELF64 executable/image -> 0 on success, 1 on failure"
  (setf (lk failed 0) 0 (lk ninsec) 0 (lk ngsyms) 0 (lk nstr) 0
        (lk code-bytes 0) 0 (lk has-code-bytes) 0)
  (dotimes (i +gsym-ht+) (setf (lk g-ht i) 0))
  (dotimes (i +n-osecs+) (setf (lk os-vaddr i) 0 (lk os-end-vaddr i) 0 (lk os-foff i) 0 (lk os-end-foff i) 0 (lk os-align i) 1 (lk os-has i) 0))
  (when (= (collect-cli-args) 0) (return-from lv2elf-run 1))
  (lv2-register-linker-syms)
  ;; Pass 1: scan one .o at a time
  (loop for f from 1 to (lk nfiles) do
    (when (= (pass1-object f) 0) (return-from lv2elf-run 1)))
  ;; Layout: derive exact addresses, offsets, and 8 PHDRs from tools/lv2/lv2layout.lisp
  (when (= (compute-layout) 0) (return-from lv2elf-run 1))
  ;; Pass 2: create output file, zero-fill its extent (portable across LV2 FAT/UFS & Unix), write headers + sections
  (let ((plen (stage-arg-to-path (lk out-arg))))
    (declare (type u32 plen))
    (when (= plen 0) (return-from lv2elf-run 1))
    (let ((oh (host-file-create +ea-path+ plen)))
      (declare (type s32 oh))
      (when (< oh 0)
        (say-err "cannot create output ELF file")
        (return-from lv2elf-run 1))
      (let ((uoh (wrap 32 oh)))
        (declare (type u32 uoh))
        ;; Pre-zero output file so inter-section alignment gaps & .room sections are always zeroed
        (when (= (file-write-zeros uoh 0 (lk total-file 0)) 0)
          (host-file-close uoh) (return-from lv2elf-run 1))
        (when (= (write-elf-headers uoh) 0)
          (host-file-close uoh) (return-from lv2elf-run 1))
        (loop for f from 1 to (lk nfiles) do
          (when (= (pass2-object uoh f) 0)
            (host-file-close uoh) (return-from lv2elf-run 1)))
        (host-file-close uoh))))
  0)

(define-entry main "main" ()
  (host-exit-status (lv2elf-run)))
