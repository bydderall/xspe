;;;; recmem.lisp - Broadway native integer accesses and the bus paths they must preserve.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(declaim (type u32 *writebacks*))
(defparameter *writebacks* 0)

;; A kept copy in the second page of a split read, and another at a store.
(defun isa.gx:gx-host-write-back (g pa bytes)
  (declare (type isa.gx:flipper g) (type u32 pa bytes) (ignore g))
  (when (= bytes 4)
    (case pa
      (#x10041FFE (setq *writebacks* (logior *writebacks* 1)))
      (#x10043000 (setq *writebacks* (logior *writebacks* 2)))
      ;; MEM1: a kept copy of 1020h bytes from 60000h ends inside its second page
      (#x61000 (setq *writebacks* (logior *writebacks* 4)))
      (#x61040 (setq *writebacks* (logior *writebacks* 8)))))
  ;; no mark is near MEM1's last bytes
  (when (= pa #x017FFFF0)
    (setq *writebacks* (logior *writebacks* 16)))
  nil)

(defmacro ram-program ()
  (let ((words (isa.ppc:ppu-assemble
                '((stwx 6 3 5) (lbzx 7 4 5) (lwzx 8 4 5)
                  (lha 9 4 3) (lhax 10 4 5) (lwbrx 11 4 5)
                  (stwbrx 6 3 12) (lwzu 13 4 3) (stwu 6 8 4)
                  (lwzx 14 0 3) (lwz 15 0 21) (stw 6 0 22)
                  (stw 6 0 23) (stw 6 0 24) (stw 6 0 25) (b 0))
                #x80010000)))
    `(progn
       ,@(loop for w in words for a from #x10000 by 4 collect `(mem-write 32 ,a ,w))
       (setq sys.gc::*insn-limit* ,(length words)))))

(defmacro partial-mem2-program ()
  (let ((words (isa.ppc:ppu-assemble
                '((stw 6 0 3) (lwz 7 0 4) (stw 8 0 5) (lwz 9 0 5) (b 0))
                #x80010200)))
    `(progn
       ,@(loop for w in words for a from #x10200 by 4 collect `(mem-write 32 ,a ,w))
       (setq sys.gc::*insn-limit* (+ sys.gc::*insns* ,(length words))))))

(defmacro stw-index ()
  (core::insn-index (find 'isa.ppc::stw (core::isa-insn-list 'isa.ppc::ppu) :key #'core::insn-name)))

(defmacro lwz-index ()
  (core::insn-index (find 'isa.ppc::lwz (core::isa-insn-list 'isa.ppc::ppu) :key #'core::insn-name)))

(define-entry main "main" ()
  (sys.gc::gc-reset)
  (sys.gc::dol-boot)
  (rec-reset)
  (let* ((cpu sys.gc::*cpu*) (r (ppu-gpr cpu))
         (pages (isa.gx::fl-host-pages sys.gc::*gx*)))
    (setf (ppu-pc cpu) #x80010000 (ppu-npc cpu) #x80010000
          (aref r 3) #x90040000 (aref r 4) #xD0040000
          (aref r 5) 4 (aref r 6) #x89ABCDEF (aref r 12) 12
          (aref r 21) #x90041FFE (aref r 22) #xD0043000 (aref r 23) #x80050000
          (aref r 24) #x80061040 (aref r 25) #x80061000)
    (isa.gx:gx-host-pages-mark sys.gc::*gx* #x60000 #x1020 1)
    (setf (aref pages (isa.gx::gx-page-idx #x10042000)) 1
          (aref pages (isa.gx::gx-page-idx #x10043000)) 1)
    (mem-write 32 #x10041FFE #x12345678)
    (sys.gc::code-mark #x50000)
    (sys.gc::gc-gx-touch-range #x017FFFF0 #x100)
    (sys.gc::gc-gx-touch-range #x20000000 #x100)
    (ram-program)
    (setq *rec-enabled* 1 sys.gc::*cpi* 1)
    (unless (and (rec-translated-p cpu) (= *rec-window-mem2* sys.gc::+mem2-size+)
                 (= (logand (aref *rec-mask* (rec-lookup #x80010000)) #x1FFF) #x1FFF))
      (host-write-string "missing native access") (host-newline) (return-from main 1))
    (sys.gc::gc-run)
    (unless (and (= (aref r 7) #x89) (= (aref r 8) #x89ABCDEF)
                 (= (aref r 9) #xFFFF89AB) (= (aref r 10) #xFFFF89AB)
                 (= (aref r 11) #xEFCDAB89) (= (mem-read 32 #x1004000C) #xEFCDAB89)
                 (= (aref r 3) #x90040004) (= (aref r 4) #xD0040008)
                 (= (aref r 13) #x89ABCDEF) (= (aref r 14) #x89ABCDEF)
                 (= (mem-read 32 #x10040008) #x89ABCDEF))
      (host-write-string "integer access mismatch") (host-newline) (return-from main 1))
    ;; a store behind the copy's end, in its last page, stays native; one inside goes to the write-back. Three of
    ;; the four STW take the interpreter: the kept copy's two and the code line's
    (unless (and (= (aref *rec-interp-counts* (stw-index)) 3)
                 (= (mem-read 32 #x61040) #x89ABCDEF) (= (mem-read 32 #x61000) #x89ABCDEF))
      (host-write-string "kept copy's page: a store outside it left the block") (host-newline) (return-from main 1))
    (unless (and (= *writebacks* 7) (= (aref r 15) #x12345678)
                 (= (mem-read 32 #x10043000) #x89ABCDEF)
                 (= (mem-read 32 #x50000) #x89ABCDEF) (= (aref sys.gc::*code-lines* #x500) 0)
                 (= (rec-phys #x90040000) #xFFFFFFFF))
      (host-write-string "guard mismatch") (host-newline) (return-from main 1))
    ;; Partial cached MEM2 (52 MiB via DBAT4 32 MiB + DBAT6 16 MiB + DBAT7 4 MiB, DBAT5 64 MiB uncached,
    ;; matching SDK OSInit leaving top 12 MiB IOS area unmapped in cached view): the 52 MiB prefix stays
    ;; native while accesses above it (D3400000h) fall back cleanly to the bus.
    (setf (aref (ppu-spr cpu) 568) #x900003FF (aref (ppu-spr cpu) 569) #x10000002
          (aref (ppu-spr cpu) 570) #xD00007FF (aref (ppu-spr cpu) 571) #x1000002A
          (aref (ppu-spr cpu) 572) #x920001FF (aref (ppu-spr cpu) 573) #x12000002
          (aref (ppu-spr cpu) 574) #x9300007F (aref (ppu-spr cpu) 575) #x13000002
          (ppu-pc cpu) #x80010200 (ppu-npc cpu) #x80010200
          (aref r 3) #x933FFFFC (aref r 4) #xD33FFFFC (aref r 5) #xD3400000
          (aref r 6) #x13579BDF (aref r 8) #x2468ACE0)
    (unless (and (rec-translated-p cpu) (= *rec-window-mem2* #x03400000) (= *rec-held* 0))
      (host-write-string "partial MEM2 prefix") (host-newline) (return-from main 1))
    (let ((stw0 (aref *rec-interp-counts* (stw-index)))
          (lwz0 (aref *rec-interp-counts* (lwz-index))))
      (declare (type u64 stw0 lwz0))
      (partial-mem2-program)
      (setq sys.gc::*gc-stop* 0)
      (sys.gc::gc-run)
      ;; 933FFFFCh/D33FFFFCh hit native MEM2 prefix (0 fallbacks); D3400000h falls back (1 stw + 1 lwz).
      (unless (and (= (aref r 7) #x13579BDF) (= (aref r 9) #x2468ACE0)
                   (= (mem-read 32 #x133FFFFC) #x13579BDF) (= (mem-read 32 #x13400000) #x2468ACE0)
                   (= (- (aref *rec-interp-counts* (stw-index)) stw0) 1)
                   (= (- (aref *rec-interp-counts* (lwz-index)) lwz0) 1))
        (host-write-string "partial MEM2 access mismatch") (host-newline) (return-from main 1)))
    ;; Remap DBAT4. MEM1 stays native, but the old MEM2 block must go.
    (setf (aref (ppu-spr cpu) 569) 2 (ppu-pc cpu) #x80010000)
    (unless (and (rec-translated-p cpu) (= *rec-window-mem2* 0) (= *rec-held* 0))
      (host-write-string "stale DBAT") (host-newline) (return-from main 1)))
  (host-write-string "Broadway RAM guards and integer accesses passed") (host-newline)
  0)
