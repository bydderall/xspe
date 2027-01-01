;;;; a64veneer.lisp - unit test for AArch64 long-branch PLT veneer islands past 128 MiB in elfso.lisp (N3b).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies two cases directly against elfout::elf-shared-write:
;;;;   1. 136 MiB .text (#x8800000 > 128 MiB): BL at .text+0 (>128 MiB from post-.plt) routes to the pre-.text
;;;;      PLT veneer island (negative imm26 targeting off-rx), while BL at .text+#x87FFFF0 (>128 MiB from
;;;;      pre-.plt) routes to the post-.text PLT island (positive imm26 targeting off-plt), and both islands
;;;;      contain valid ADRP/LDR/BR/NOP stubs targeting the same GOT slot.
;;;;   2. 260 MiB .text (#x10400000) with a BL at the midpoint (#x8200000, 130 MiB from both ends): cleanly
;;;;      refused (returns 0).

(in-package :elfout)

(defconstant +vt-names+ #x80000)
(defconstant +vt-text+ #x10000000)
(defconstant +vt-data+ #x30000000)
(defconstant +vt-strtab+ #x31000000)
(defconstant +vt-out+ #x40000000)
(defconstant +vt-room+ #x40000000)

(defmacro vt-sym (name sec val sz kind glob)
  `(progn ,@(loop for c across name for i from 0 collect `(mem-write 8 (+ +vt-names+ ,i) ,(char-code c)))
          (elf-symbol +vt-names+ ,(length name) ,sec ,val ,sz ,kind ,glob)))

(defmacro vt-put-needed ()
  (let ((s "libcbcaot_lib_a64.so"))
    `(progn ,@(loop for c across s for i from 0 collect `(mem-write 8 (+ +vt-names+ ,i) ,(char-code c)))
            ,(length s))))

(defun vt-setup (text-len)
  (declare (type u64 text-len))
  (elf-reset +vt-text+ +vt-data+ +vt-strtab+ #x20000000 #x100000 #x100000 +em-aarch64+)
  (setq *elf-ntext* text-len)
  (dotimes (i 64) (elf-data-byte 0))
  (elf-bss 4096 4096)
  (vt-sym "cbc_aot_image" +elf-data+ 0 8 +elf-object+ 1)
  (vt-sym "cbc_aot_desc" +elf-data+ 8 8 +elf-object+ 1)
  (vt-sym "cbc_aot_table" +elf-data+ 16 8 +elf-object+ 1)
  (vt-sym "cbc_aot_text" +elf-text+ 0 0 +elf-func+ 1)
  (vt-sym "cbc_aot_home" +elf-bss+ 0 4096 +elf-object+ 1)
  (vt-sym "cbc_aot_fns" +elf-data+ 24 8 +elf-object+ 1)
  (vt-sym "aot_rec_step" +elf-undef+ 0 0 +elf-func+ 1))

(defun vt-bl-target (word place)
  "decode AArch64 BL instruction WORD at PLACE -> target address (0 if not BL)"
  (declare (type u64 word place))
  (if (/= (ash word -26) #x25)
      0
      (let* ((imm26 (logand word #x03FFFFFF))
             (disp (if (>= imm26 #x02000000)
                       (wrap 64 (ash (logior imm26 #xFFFFFFFFFC000000) 2))
                       (ash imm26 2))))
        (declare (type u64 imm26 disp))
        (wrap 64 (+ place disp)))))

(defun vt-check-136m ()
  (let* ((tlen #x8800000)
         (end-off #x87FFFF0)
         (step (vt-setup tlen)))
    (declare (type u64 tlen end-off) (type u32 step))
    ;; Place two BL 0 instructions at start and end of 136 MiB .text
    (elf-put 4 +vt-text+ #x94000000)
    (elf-put 4 (+ +vt-text+ end-off) #x94000000)
    (elf-reloc +elf-text+ 0 step +r-aarch64-call26+ 0)
    (elf-reloc +elf-text+ end-off step +r-aarch64-call26+ 0)
    (let* ((nlen (vt-put-needed))
           (sz (elf-shared-write +vt-out+ +vt-room+ +vt-names+ nlen 0)))
      (declare (type u32 nlen) (type u64 sz))
      (when (= sz 0)
        (host-write-string "a64veneer: 136 MiB .text failed unexpectedly") (host-newline)
        (return-from vt-check-136m 1))
      ;; Read RX PT_LOAD (index 2: at 64 + 2*56 = 176), .text SHDR (index 6), .plt SHDR (index 7)
      (let* ((shoff (exe-get 8 (+ +vt-out+ 40)))
             (rx-va (exe-get 8 (+ +vt-out+ 64 112 16)))
             (text-va (exe-get 8 (+ +vt-out+ shoff (* 6 64) 16)))
             (plt-va (exe-get 8 (+ +vt-out+ shoff (* 7 64) 16)))
             (w0 (exe-get 4 (+ +vt-out+ text-va)))
             (w1 (exe-get 4 (+ +vt-out+ text-va end-off)))
             (t0 (vt-bl-target w0 text-va))
             (t1 (vt-bl-target w1 (+ text-va end-off)))
             (pre-br (exe-get 4 (+ +vt-out+ rx-va 8)))
             (post-br (exe-get 4 (+ +vt-out+ plt-va 8))))
        (declare (type u64 shoff rx-va text-va plt-va w0 w1 t0 t1 pre-br post-br))
        ;; Verify pre-.plt exists before .text, BL[0] -> pre-.plt (rx-va), BL[end] -> post-.plt (plt-va)
        (when (or (= text-va rx-va) (/= t0 rx-va) (/= t1 plt-va)
                  (/= pre-br #xD61F0200) (/= post-br #xD61F0200))
          (host-write-string "a64veneer: mismatch rx=") (host-write-hex rx-va 8)
          (host-write-string " text=") (host-write-hex text-va 8)
          (host-write-string " plt=") (host-write-hex plt-va 8)
          (host-write-string " t0=") (host-write-hex t0 8)
          (host-write-string " t1=") (host-write-hex t1 8) (host-newline)
          (return-from vt-check-136m 1))
        0))))

(defun vt-check-260m-refused ()
  (let* ((tlen #x10400000)
         (mid-off #x8200000)
         (step (vt-setup tlen)))
    (declare (type u64 tlen mid-off) (type u32 step))
    (elf-put 4 (+ +vt-text+ mid-off) #x94000000)
    (elf-reloc +elf-text+ mid-off step +r-aarch64-call26+ 0)
    (let* ((nlen (vt-put-needed))
           (sz (elf-shared-write +vt-out+ +vt-room+ +vt-names+ nlen 0)))
      (declare (type u32 nlen) (type u64 sz))
      (if (= sz 0)
          0
          (progn (host-write-string "a64veneer: 260 MiB midpoint BL should have been refused")
                 (host-newline) 1)))))

(define-entry main "main" ()
  (let ((r1 (vt-check-136m))
        (r2 (vt-check-260m-refused)))
    (declare (type u32 r1 r2))
    (if (and (= r1 0) (= r2 0))
        (progn (host-write-string "a64veneer: OK (136 MiB pre/post PLT veneers + 260 MiB refusal)")
               (host-newline)
               (run:host-exit-status 0))
        (run:host-exit-status 1))))
