;;;; loader.lisp - Xbox 360 XEX2, big-endian PPC64 ELF64 and flat binary loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loads:
;;;;   1. XEX2 ("XEX2", #x58455832):
;;;;      - Parses optional header directory (file format info #x000003FF, entry point #x00010100,
;;;;        image base #x00010201, import libraries #x000103FF, default stack #x00020200).
;;;;      - Refuses encrypted basefiles (encryption_type != 0) and LZX/delta compressed basefiles
;;;;        (compression_type >= 2) cleanly by name until keys and LZX decompression are added.
;;;;      - Unpacks uncompressed (compression_type = 0) and basic-compressed (compression_type = 1)
;;;;        basefiles, mapping PE32 sections if an MZ/PE header is present or flat bytes otherwise.
;;;;      - Binds xboxkrnl.exe and xam.xex ordinal imports (type 0 data exports, type 1 function
;;;;        thunks patched to HLE hletrap+blr stubs).
;;;;   2. Big-endian 64-bit PowerPC ELF64 (EI_CLASS=2, EI_DATA=2, e_machine=21 EM_PPC64).
;;;;   3. Raw flat big-endian PPC64 binary at +image-base+ (#x82000000).

(in-package :sys.x360)

(defconstant +xex2-magic+             #x58455832) ; "XEX2"
(defconstant +elf-magic+              #x7F454C46) ; "\x7FELF"
(defconstant +em-ppc64+               21)
(defconstant +mz-magic+               #x4D5A)
(defconstant +pe-magic+               #x50450000)

;; XEX2 optional header keys ([FREE60], [XENIA])
(defconstant +xex-hdr-file-format+    #x000003FF)
(defconstant +xex-hdr-entry-point+    #x00010100)
(defconstant +xex-hdr-image-base+     #x00010201)
(defconstant +xex-hdr-import-libs+    #x000103FF)
(defconstant +xex-hdr-default-stack+  #x00020200)
(defconstant +xex-hdr-execution-info+ #x00040006)

;; XEX2 encryption / compression types
(defconstant +xex-enc-none+           0)
(defconstant +xex-comp-none+          0)
(defconstant +xex-comp-basic+         1)

(defconstant +max-imp-libs+           16)

(declaim (type u32 *x360-entry* *x360-image-base* *x360-image-kind* *x360-imports-bound*
                   *x360-stack-size* *x360-module-flags* *x360-last-error* *x360-title-id*)
         (type (simple-array (unsigned-byte 8) (16)) *imp-lib-kind*))
(defparameter *x360-entry* +image-base+)
(defparameter *x360-image-base* +image-base+)
(defparameter *x360-image-kind* 0)      ; 1: raw, 2: ELF64, 3: XEX2
(defparameter *x360-imports-bound* 0)
(defparameter *x360-stack-size* #x00040000)
(defparameter *x360-module-flags* 0)
(defparameter *x360-last-error* 0)      ; 0: ok, 1: encrypted XEX2, 2: compressed XEX2
(defparameter *x360-title-id* 0)        ; XEX2 ExecutionInfo title_id (0 for raw/ELF or absent)
(defparameter *imp-lib-kind* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun stg-r8 (base off)
  (declare (type u32 base off))
  (mem-read 8 (wrap 32 (+ base off))))

(defun stg-r16 (base off)
  (declare (type u32 base off))
  (mem-read 16 (wrap 32 (+ base off))))

(defun stg-r32 (base off)
  (declare (type u32 base off))
  (mem-read 32 (wrap 32 (+ base off))))

(defun stg-r64 (base off)
  (declare (type u32 base off))
  (mem-read 64 (wrap 32 (+ base off))))

(defun stg-r16-le (base off)
  (declare (type u32 base off))
  (mem-read 16 (wrap 32 (+ base off)) :le))

(defun stg-r32-le (base off)
  (declare (type u32 base off))
  (mem-read 32 (wrap 32 (+ base off)) :le))

(defun classify-import-lib (va)
  "Classify a NUL-terminated library name at guest/staging VA: +lib-xam+ if xam*, else +lib-xboxkrnl+."
  (declare (type u32 va))
  (let ((c0 (logior (mem-read 8 va) #x20))
        (c1 (logior (mem-read 8 (wrap 32 (+ va 1))) #x20))
        (c2 (logior (mem-read 8 (wrap 32 (+ va 2))) #x20)))
    (declare (type u8 c0 c1 c2))
    (if (and (= c0 120) (= c1 97) (= c2 109)) ; "xam"
        +lib-xam+
        +lib-xboxkrnl+)))

(defun map-pe-or-raw (src-base src-len img-base)
  "Map an unpacked XEX2 basefile from SRC-BASE (SRC-LEN bytes) to IMG-BASE.
   Maps PE32 sections when an MZ+PE header is present, or raw bytes otherwise."
  (declare (type u32 src-base src-len img-base))
  (let ((mapped-pe 0))
    (declare (type u8 mapped-pe))
    (when (and (>= src-len #x40) (= (stg-r16 src-base 0) +mz-magic+))
      (let ((pe-off (stg-r32-le src-base #x3C)))
        (declare (type u32 pe-off))
        (when (and (<= (+ pe-off 24) src-len)
                   (= (stg-r32 src-base pe-off) +pe-magic+))
          (let* ((nsec (stg-r16-le src-base (+ pe-off 6)))
                 (opt-sz (stg-r16-le src-base (+ pe-off 20)))
                 (hdr-sz (if (>= opt-sz 64) (stg-r32-le src-base (+ pe-off 24 60)) #x1000))
                 (sec-off (+ pe-off 24 opt-sz)))
            (declare (type u16 nsec opt-sz) (type u32 hdr-sz sec-off))
            (when (<= (+ sec-off (* nsec 40)) src-len)
              (let ((hcopy (min hdr-sz src-len)))
                (declare (type u32 hcopy))
                (dotimes (i hcopy)
                  (mem-write 8 (wrap 32 (+ img-base i)) (stg-r8 src-base i))))
              (dotimes (s nsec)
                (let* ((so (+ sec-off (* s 40)))
                       (vsz (stg-r32-le src-base (+ so 8)))
                       (rva (stg-r32-le src-base (+ so 12)))
                       (rsz (stg-r32-le src-base (+ so 16)))
                       (raw (stg-r32-le src-base (+ so 20)))
                       (dst (wrap 32 (+ img-base rva)))
                       (copy-n (if (<= raw src-len) (min rsz (- src-len raw)) 0)))
                  (declare (type u32 so vsz rva rsz raw dst copy-n))
                  (dotimes (i copy-n)
                    (mem-write 8 (wrap 32 (+ dst i)) (stg-r8 src-base (+ raw i))))
                  (when (> vsz copy-n)
                    (dotimes (i (- vsz copy-n))
                      (mem-write 8 (wrap 32 (+ dst copy-n i)) 0)))))
              (setq mapped-pe 1))))))
    (when (= mapped-pe 0)
      (dotimes (i src-len)
        (mem-write 8 (wrap 32 (+ img-base i)) (stg-r8 src-base i)))))
  nil)

(defun unpack-xex2-basic (base size fmt-off pe-off)
  "Expand XEX2 basic-compressed (data_size, zero_size) blocks into +inflate-scratch+; returns unpacked length."
  (declare (type u32 base size fmt-off pe-off))
  (let* ((info-sz (stg-r32 base fmt-off))
         (nblocks (if (> info-sz 8) (ash (- info-sz 8) -3) 0))
         (src pe-off)
         (dst 0))
    (declare (type u32 info-sz nblocks src dst))
    (dotimes (b nblocks)
      (let* ((bo (+ fmt-off 8 (* b 8)))
             (dsz (if (<= (+ bo 8) size) (stg-r32 base bo) 0))
             (zsz (if (<= (+ bo 8) size) (stg-r32 base (+ bo 4)) 0)))
        (declare (type u32 bo dsz zsz))
        (when (<= (+ src dsz) size)
          (dotimes (i dsz)
            (mem-write 8 (wrap 32 (+ +inflate-scratch+ dst i)) (stg-r8 base (+ src i))))
          (setq src (+ src dsz)
                dst (+ dst dsz)))
        (dotimes (i zsz)
          (mem-write 8 (wrap 32 (+ +inflate-scratch+ dst i)) 0))
        (setq dst (+ dst zsz))))
    dst))

(defun bind-xex2-imports (base size imp-off)
  "Parse XEX2 import libraries table at IMP-OFF and patch IAT/data slots in guest memory."
  (declare (type u32 base size imp-off))
  (when (or (= imp-off 0) (> (+ imp-off 12) size))
    (return-from bind-xex2-imports nil))
  (let* ((tbl-sz (stg-r32 base imp-off))
         (str-sz (stg-r32 base (+ imp-off 4)))
         (str-cnt (stg-r32 base (+ imp-off 8)))
         (str-start (+ imp-off 12))
         (str-end (+ str-start str-sz))
         (tbl-end (min size (+ imp-off tbl-sz))))
    (declare (type u32 tbl-sz str-sz str-cnt str-start str-end tbl-end))
    (when (> str-end tbl-end) (return-from bind-xex2-imports nil))
    ;; Parse string table entries (NUL-terminated, padded to 4-byte boundary)
    (let ((pos str-start)
          (idx 0))
      (declare (type u32 pos idx))
      (loop
        (when (or (>= idx str-cnt) (>= idx +max-imp-libs+) (>= pos str-end)) (return))
        (setf (aref *imp-lib-kind* idx) (classify-import-lib (wrap 32 (+ base pos))))
        ;; Advance past NUL terminator, then align to 4 bytes
        (loop
          (when (>= pos str-end) (return))
          (let ((ch (stg-r8 base pos)))
            (declare (type u8 ch))
            (setq pos (+ pos 1))
            (when (= ch 0) (return))))
        (loop
          (when (or (>= pos str-end) (= (logand (- pos str-start) 3) 0)) (return))
          (setq pos (+ pos 1)))
        (setq idx (+ idx 1))))
    ;; Walk import library blocks following the string table
    (let ((pos str-end))
      (declare (type u32 pos))
      (dotimes (i str-cnt)
        (declare (ignorable i))
        (when (> (+ pos #x28) tbl-end) (return))
        (let* ((blk-sz (stg-r32 base pos))
               (name-idx (stg-r16 base (+ pos #x24)))
               (rec-cnt (stg-r16 base (+ pos #x26)))
               (lib-id (if (< name-idx +max-imp-libs+) (aref *imp-lib-kind* name-idx) +lib-xboxkrnl+)))
          (declare (type u32 blk-sz) (type u16 name-idx rec-cnt) (type u8 lib-id))
          (when (< blk-sz #x28) (return))
          (dotimes (r rec-cnt)
            (let ((roff (+ pos #x28 (* r 4))))
              (declare (type u32 roff))
              (when (<= (+ roff 4) tbl-end)
                (let* ((va (stg-r32 base roff))
                       (word (mem-read 32 va))
                       (itype (ldb (byte 8 24) word))
                       (ord (ldb (byte 16 0) word)))
                  (declare (type u32 va word) (type u8 itype) (type u16 ord))
                  (cond ((= itype 0)
                         (mem-write 32 va (krnl-export-data-addr lib-id ord))
                         (setq *x360-imports-bound* (+ *x360-imports-bound* 1)))
                        ((= itype 1)
                         (mem-write 32 va (krnl-thunk-addr lib-id ord))
                         (setq *x360-imports-bound* (+ *x360-imports-bound* 1))))))))
          (setq pos (+ pos blk-sz))))))
  nil)

(defun load-xex2 (base size)
  "Load an uncompressed or basic-compressed XEX2 image from staging BASE."
  (declare (type u32 base size))
  (when (< size 24) (return-from load-xex2 fmt-e-format))
  (let* ((flags (stg-r32 base 4))
         (pe-off (stg-r32 base 8))
         (hdr-cnt (stg-r32 base 20))
         (fmt-off 0)
         (imp-off 0)
         (exec-off 0)
         (img-base +image-base+)
         (entry +image-base+)
         (stk-sz #x00040000)
         (title-id 0)
         (enc-type +xex-enc-none+)
         (comp-type +xex-comp-none+))
    (declare (type u32 flags pe-off hdr-cnt fmt-off imp-off exec-off img-base entry stk-sz title-id)
             (type u16 enc-type comp-type))
    (when (or (> hdr-cnt 256) (> (+ 24 (* hdr-cnt 8)) size) (> pe-off size))
      (return-from load-xex2 fmt-e-format))
    (dotimes (i hdr-cnt)
      (let* ((ho (+ 24 (* i 8)))
             (key (stg-r32 base ho))
             (val (stg-r32 base (+ ho 4))))
        (declare (type u32 ho key val))
        (cond ((= key +xex-hdr-file-format+) (setq fmt-off val))
              ((= key +xex-hdr-entry-point+) (setq entry val))
              ((= key +xex-hdr-image-base+) (setq img-base val))
              ((= key +xex-hdr-import-libs+) (setq imp-off val))
              ((= key +xex-hdr-default-stack+) (when (> val 0) (setq stk-sz val)))
              ((= key +xex-hdr-execution-info+) (setq exec-off val)))))
    (when (and (/= exec-off 0) (<= exec-off (- size 16)))
      (setq title-id (stg-r32 base (+ exec-off 12))))
    (when (and (/= fmt-off 0) (<= (+ fmt-off 8) size))
      (setq enc-type (stg-r16 base (+ fmt-off 4))
            comp-type (stg-r16 base (+ fmt-off 6))))
    ;; Refuse encrypted or LZX/delta compressed XEX2 sections cleanly by name
    (when (/= enc-type +xex-enc-none+)
      (setq *x360-last-error* 1)
      (say 0 "x360: encrypted XEX2 basefile not supported yet (encryption_type " (udec enc-type) ")")
      (return-from load-xex2 fmt-e-format))
    (when (> comp-type +xex-comp-basic+)
      (setq *x360-last-error* 2)
      (say 0 "x360: compressed XEX2 basefile (LZX/delta) not supported yet (compression_type " (udec comp-type) ")")
      (return-from load-xex2 fmt-e-format))
    (if (= comp-type +xex-comp-basic+)
        (let ((ulen (unpack-xex2-basic base size fmt-off pe-off)))
          (declare (type u32 ulen))
          (map-pe-or-raw +inflate-scratch+ ulen img-base))
        (map-pe-or-raw (wrap 32 (+ base pe-off)) (- size pe-off) img-base))
    (bind-xex2-imports base size imp-off)
    (setq *x360-module-flags* flags
          *x360-image-base* img-base
          *x360-entry* entry
          *x360-stack-size* stk-sz
          *x360-title-id* title-id
          *x360-image-kind* 3
          *x360-last-error* 0)
    fmt-ok))

(defun load-elf64 (base size)
  "Load a big-endian 64-bit PowerPC ELF64 executable (EM_PPC64) from staging BASE."
  (declare (type u32 base size))
  (when (< size 64) (return-from load-elf64 fmt-e-format))
  (let ((entry (wrap 32 (stg-r64 base 24)))
        (phoff (wrap 32 (stg-r64 base 32)))
        (phent (stg-r16 base 54))
        (phnum (stg-r16 base 56)))
    (declare (type u32 entry phoff) (type u16 phent phnum))
    (when (or (< phent 56) (> (+ phoff (* phnum phent)) size))
      (return-from load-elf64 fmt-e-format))
    (dotimes (i phnum)
      (let* ((ph (+ phoff (* i phent)))
             (ptype (stg-r32 base ph))
             (poff (wrap 32 (stg-r64 base (+ ph 8))))
             (vaddr (wrap 32 (stg-r64 base (+ ph 16))))
             (filesz (wrap 32 (stg-r64 base (+ ph 32))))
             (memsz (wrap 32 (stg-r64 base (+ ph 40)))))
        (declare (type u32 ph ptype poff vaddr filesz memsz))
        (when (and (= ptype 1) (> memsz 0))
          (when (or (> (+ poff filesz) size) (> filesz memsz))
            (return-from load-elf64 fmt-e-format))
          (dotimes (k filesz)
            (mem-write 8 (wrap 32 (+ vaddr k)) (stg-r8 base (+ poff k))))
          (when (> memsz filesz)
            (dotimes (k (- memsz filesz))
              (mem-write 8 (wrap 32 (+ vaddr filesz k)) 0))))))
    (setq *x360-entry* entry
          *x360-image-base* entry
          *x360-image-kind* 2
          *x360-last-error* 0)
    fmt-ok))

(defun x360-load-bytes (base size)
  "Load an XEX2 image, big-endian PPC64 ELF64 or flat PPC64 binary from staging BASE."
  (declare (type u32 base size))
  (setq *x360-imports-bound* 0
        *x360-last-error* 0
        *x360-title-id* 0)
  (cond ((< size 4) fmt-e-format)
        ((and (>= size 24) (= (stg-r32 base 0) +xex2-magic+))
         (load-xex2 base size))
        ((and (>= size 64)
              (= (stg-r32 base 0) +elf-magic+)
              (= (stg-r8 base 4) 2)
              (= (stg-r8 base 5) 2)
              (= (stg-r16 base 18) +em-ppc64+))
         (load-elf64 base size))
        (t
         (dotimes (i size)
           (mem-write 8 (wrap 32 (+ +image-base+ i)) (stg-r8 base i)))
         (setq *x360-entry* +image-base+
               *x360-image-base* +image-base+
               *x360-image-kind* 1)
         fmt-ok)))

(defun x360-load-file (path-arg)
  (declare (type u32 path-arg))
  (arg-file-load (size path-arg +stage-base+ 4 #x04000000) "x360" "the executable"
    (x360-load-bytes +stage-base+ size)))

(defun init-xenon-thread (cpu tid)
  (declare (type ppu cpu) (type u8 tid))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0
          (aref (ppu-vr cpu) i) 0))
  (setf (ppu-cr cpu) 0
        (ppu-lr cpu) 0
        (ppu-ctr cpu) 0
        (ppu-xer cpu) 0
        (ppu-fpscr cpu) 0
        (ppu-vscr cpu) 0
        (ppu-vrsave cpu) 0
        (ppu-pc cpu) 0
        (ppu-npc cpu) 0
        (ppu-reserve-addr cpu) 0
        (ppu-reserve-valid cpu) 0
        (ppu-exc cpu) 0)
  (let ((kpcr (wrap 32 (+ +kpcr-base+ (* tid #x1000)))))
    (declare (type u32 kpcr))
    ;; Store KPCR self-pointer and hardware thread number at standard offsets
    (mem-write 32 kpcr kpcr)
    (mem-write 32 (+ kpcr #x100) tid)
    (setf (aref (ppu-gpr cpu) 13) kpcr))
  nil)

(defun x360-boot ()
  "Position Xenon thread 0 at *x360-entry* with stack, KPCR (r13) and ExTerminateThread return LR."
  (init-xenon-thread *thr0* 0)
  (init-xenon-thread *thr1* 1)
  (init-xenon-thread *thr2* 2)
  (init-xenon-thread *thr3* 3)
  (init-xenon-thread *thr4* 4)
  (init-xenon-thread *thr5* 5)
  (x360-select-thread 0)
  (let ((cpu (cur-cpu))
        (exit-thunk (krnl-thunk-addr +lib-xboxkrnl+ +ord-ex-terminate-thread+)))
    (declare (type ppu cpu) (type u32 exit-thunk))
    (setf (ppu-pc cpu) *x360-entry*
          (ppu-npc cpu) *x360-entry*
          (aref (ppu-gpr cpu) 1) (- +stack-top+ #x80)
          (ppu-lr cpu) exit-thunk))
  nil)
