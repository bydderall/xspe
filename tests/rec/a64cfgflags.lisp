;;;; a64cfgflags.lisp - Memoized multi-hop CFG flag-liveness, SMC invalidation,
;;;; and Pass-ON vs Pass-OFF parity proof suite (#2813 Passo 2).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Diamond CFG: both arms kill NZCV -> dead; one arm reads, one kills -> partial live;
;;;;   2. Multi-hop branch chains (3..5 hops via CBZ/CBNZ/B/B.cond), same-page & cross-page;
;;;;   3. Loop / cycle: back-edge without overwrite -> conservatively LIVE; kill before back-edge -> dead;
;;;;   4. Conservative LIVE stops: direct call BL (0-hop & 1-hop), SVC/BRK/NOP fallback,
;;;;      indirect BR/RET/BLR, unmapped/unreadable page (rec-cfg-code-ok-p), FastMem fault with
;;;;      partial :stale-at-fault, and DFS depth cap (without poisoning inner memo entries);
;;;;   5. Memoization reuse (*rec-cfg-hits*) and (pc, mode) key isolation;
;;;;   6. SMC invalidation: cross-page (rec-code-range-gone) & same-page (rec-code-line-gone),
;;;;      even when the modified successor page had zero compiled blocks -> drops dependent block A
;;;;      and invalidates memo entries, re-translates A with exact NZCV;
;;;;   7. Pass-ON vs Pass-OFF parity across structured + 40 pseudo-random multi-block CFG programs
;;;;      plus simulated save-state checkpoint (rec-run -> snapshot -> rec-reset -> interpreter resume);
;;;;   8. #2798 Stop:Branch gap closure measurement (0-hop vs 1-hop straight-line vs multi-hop CFG);
;;;;   9. Persistent AOT cache (XSAC v4) round-trip for CFG-dependent blocks inside module .text,
;;;;      out-of-.text skip, *rec-cfg-liveness*=0 load skip, and post-reload SMC invalidation.

(in-package :rec)

(defconstant +org+ #x8000000)

;; Test-controlled page guard:
;;   *test-allow-xpg* = 0 mimics block.lisp's safe same-page default;
;;   *test-allow-xpg* = 1 permits mapped cross-page fetches except *test-unmapped-pg*.
(declaim (type u64 *test-unmapped-pg*)
         (type u8 *test-allow-xpg*))
(defparameter *test-unmapped-pg* 0)
(defparameter *test-allow-xpg* 1)

(defun rec-cfg-code-ok-p (pc)
  (declare (type u64 pc))
  (cond ((= pc 0) nil)
        ((= *test-allow-xpg* 0)
         (and (/= *rec-cfg-root-pc* 0)
              (= (ash pc -12) (ash *rec-cfg-root-pc* -12))))
        (t
         (or (= *test-unmapped-pg* 0)
             (/= (ash pc -12) *test-unmapped-pg*)))))

;; Exact A64 instruction encoders
(defun enc-b (off)
  (declare (type (signed-byte 32) off))
  (logior #x14000000 (logand (ash off -2) #x3FFFFFF)))

(defun enc-bl (off)
  (declare (type (signed-byte 32) off))
  (logior #x94000000 (logand (ash off -2) #x3FFFFFF)))

(defun enc-bcond (cond-code off)
  (declare (type u32 cond-code) (type (signed-byte 32) off))
  (logior #x54000000 (ash (logand (ash off -2) #x7FFFF) 5) (logand cond-code #xF)))

(defun enc-cbz (rt off)
  (declare (type u32 rt) (type (signed-byte 32) off))
  (logior #xB4000000 (ash (logand (ash off -2) #x7FFFF) 5) (logand rt #x1F)))

(defun enc-cbnz (rt off)
  (declare (type u32 rt) (type (signed-byte 32) off))
  (logior #xB5000000 (ash (logand (ash off -2) #x7FFFF) 5) (logand rt #x1F)))

(defun enc-br (rn)
  (declare (type u32 rn))
  (logior #xD61F0000 (ash (logand rn #x1F) 5)))

(defun enc-blr (rn)
  (declare (type u32 rn))
  (logior #xD63F0000 (ash (logand rn #x1F) 5)))

(defun enc-add-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #x91000000 (ash (logand imm12 #xFFF) 10) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-adds-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #xB1000000 (ash (logand imm12 #xFFF) 10) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-subs-imm (rd rn imm12)
  (declare (type u32 rd rn imm12))
  (logior #xF1000000 (ash (logand imm12 #xFFF) 10) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-adds-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xAB000000 (ash (logand rm #x1F) 16) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-subs-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xEB000000 (ash (logand rm #x1F) 16) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-ands-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xEA000000 (ash (logand rm #x1F) 16) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-adcs-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (logior #xBA000000 (ash (logand rm #x1F) 16) (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-csel (rd rn rm cond-code)
  (declare (type u32 rd rn rm cond-code))
  (logior #x9A800000 (ash (logand rm #x1F) 16) (ash (logand cond-code #xF) 12)
          (ash (logand rn #x1F) 5) (logand rd #x1F)))

(defun enc-ldr-w (rt rn)
  (declare (type u32 rt rn))
  (logior #xB9400000 (ash (logand rn #x1F) 5) (logand rt #x1F)))

(defconstant +ret+   #xD65F03C0)
(defconstant +svc-0+ #xD4000001)
(defconstant +brk-0+ #xD4200000)
(defconstant +nop+   #xD503201F)

(defun put-i (addr word)
  (declare (type u64 addr) (type u32 word))
  (wmem-write 32 addr word))

(declaim (type a64 *ca* *cb* *cc*))
(defvar *ca* (make-a64))
(defvar *cb* (make-a64))
(defvar *cc* (make-a64))

(defun init-a64 (cpu x1 x2 x3 x4 x5 x6 nzcv0)
  (declare (type a64 cpu) (type u64 x1 x2 x3 x4 x5 x6) (type u32 nzcv0))
  (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
  (setf (aref (a64-x cpu) 1) x1
        (aref (a64-x cpu) 2) x2
        (aref (a64-x cpu) 3) x3
        (aref (a64-x cpu) 4) x4
        (aref (a64-x cpu) 5) x5
        (aref (a64-x cpu) 6) x6
        (aref (a64-x cpu) 7) 77
        (aref (a64-x cpu) 8) 88
        (a64-nzcv cpu) nzcv0
        (a64-pc cpu) +org+
        (a64-npc cpu) 0
        (a64-exc cpu) 0)
  nil)

(defun cpu-same-p (a b)
  (declare (type a64 a b))
  (let ((ok (and (= (a64-pc a) (a64-pc b))
                 (= (a64-nzcv a) (a64-nzcv b))
                 (= (a64-exc a) (a64-exc b)))))
    (dotimes (i 32)
      (unless (= (aref (a64-x a) i) (aref (a64-x b) i))
        (setq ok nil)))
    ok))

(defun check-to-brk (x1 x2 x3 x4 x5 x6 nzcv0 &optional (max 200))
  "run interpreter and recompiler to BRK #0 -> 1 on bit-exact match, 0 on mismatch"
  (declare (type u64 x1 x2 x3 x4 x5 x6) (type u32 nzcv0 max))
  (init-a64 *ca* x1 x2 x3 x4 x5 x6 nzcv0)
  (init-a64 *cb* x1 x2 x3 x4 x5 x6 nzcv0)
  (let ((n (rec-run *cb* #xFFFFFFFFFFFFFFFF max)))
    (declare (type u32 n))
    (dotimes (k n) (a64-step *ca*))
    (if (cpu-same-p *ca* *cb*) 1 0)))

(defun check-on-off-savestate (x1 x2 x3 x4 x5 x6 nzcv0 &optional (max 250) (cut 7))
  "verify bit-exact parity across: interpreter, CFG-OFF, CFG-ON, and simulated save-state
   (CFG-ON for CUT steps -> rec-reset -> interpreter resume to completion) -> 1 ok, 0 mismatch"
  (declare (type u64 x1 x2 x3 x4 x5 x6) (type u32 nzcv0 max cut))
  ;; Reference interpreter run
  (init-a64 *ca* x1 x2 x3 x4 x5 x6 nzcv0)
  (a64-run *ca* #xFFFFFFFFFFFFFFFF max)
  ;; CFG-OFF run
  (setq *rec-cfg-liveness* 0)
  (rec-reset)
  (init-a64 *cb* x1 x2 x3 x4 x5 x6 nzcv0)
  (rec-run *cb* #xFFFFFFFFFFFFFFFF max)
  (unless (cpu-same-p *ca* *cb*) (return-from check-on-off-savestate 0))
  ;; CFG-ON run
  (setq *rec-cfg-liveness* 1)
  (rec-reset)
  (init-a64 *cb* x1 x2 x3 x4 x5 x6 nzcv0)
  (rec-run *cb* #xFFFFFFFFFFFFFFFF max)
  (unless (cpu-same-p *ca* *cb*) (return-from check-on-off-savestate 0))
  ;; Simulated save-state at block boundary after CUT steps under CFG-ON, then rec-reset + interpreter resume
  (rec-reset)
  (init-a64 *cc* x1 x2 x3 x4 x5 x6 nzcv0)
  (let ((n1 (rec-run *cc* #xFFFFFFFFFFFFFFFF cut)))
    (declare (type u32 n1))
    (rec-reset)
    (when (and (< n1 max) (= (a64-exc *cc*) 0))
      (a64-run *cc* #xFFFFFFFFFFFFFFFF (- max n1))))
  (if (cpu-same-p *ca* *cc*) 1 0))

;; Simple deterministic LCG for reproducible random CFG parity tests
(declaim (type u64 *rng*))
(defparameter *rng* #x123456789ABCDEF1)
(defun rng-next ()
  (setq *rng* (wrap 64 (+ (wrap 64 (* *rng* 6364136223846793005)) 1442695040888963407)))
  (the u32 (ash *rng* -32)))

(defun fused-dead (successor-live)
  ;; CMP and B.EQ/B.NE fuse. The branch consumes the comparison directly,
  ;; so only the successors need materialized NZCV. CSEL LT reads N and V.
  (declare (type u32 successor-live))
  (logandc2 #xF successor-live))

(defmacro check-value (ok label value expected)
  `(let ((actual ,value))
     (declare (type u64 actual))
     (host-write-string ,label) (host-write-udec actual)
     (unless (= actual ,expected) (setq ,ok 0))))

(defun cfg-dead ()
  (logandc2 #xF (aref *rec-cfg-out-live* 0)))

(defun dead-after-stop ()
  ;; After invalidation a stop replacing the successor must expose all flags.
  (put-i (+ +org+ #x1000) +brk-0+)
  (rec-code-range-gone (+ +org+ #x1000) #x1000)
  (rec-drop-stale)
  (rec-lookup +org+)
  (aref *rec-dead-fields-at* 0))


(defun test-1-diamond ()
  (let ((bad 0) (dead-both 0) (dead-one 0) (bytes-off 0) (bytes-on 0))
    (declare (type u32 bad dead-both dead-one bytes-off bytes-on))
    ;; 1a: Diamond where BOTH arms kill NZCV (after hopping through CBZ/B)
    ;; +0x00: cmp x1, x2; b.eq +0x14
    ;; +0x08: cbz x3, +0x1C (-> +0x24)
    ;; +0x0C: adds x5, x5, #1; b +0x14 (-> +0x20)
    ;; +0x14: subs x6, x6, #1; b +0x08 (-> +0x20)
    ;; +0x20: add x0, x5, #0; brk #0
    ;; +0x24: adds x7, x7, #1; b -4 (-> +0x20)
    (put-i (+ +org+ #x00) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x04) (enc-bcond 0 #x10))      ; b.eq +0x14
    (put-i (+ +org+ #x08) (enc-cbz 3 #x1C))        ; cbz x3, +0x24
    (put-i (+ +org+ #x0C) (enc-adds-imm 5 5 1))
    (put-i (+ +org+ #x10) (enc-b #x10))            ; b +0x20
    (put-i (+ +org+ #x14) (enc-subs-imm 6 6 1))
    (put-i (+ +org+ #x18) (enc-b #x08))            ; b +0x20
    (put-i (+ +org+ #x20) (enc-add-imm 0 5 0))
    (put-i (+ +org+ #x24) +brk-0+)
    ;; Put +0x24 kill at +0x28 and point cbz there
    (put-i (+ +org+ #x08) (enc-cbz 3 #x20))        ; cbz x3, +0x28
    (put-i (+ +org+ #x28) (enc-adds-imm 7 7 1))
    (put-i (+ +org+ #x2C) (enc-b -12))             ; b +0x20
    (setq *rec-cfg-liveness* 0)
    (rec-reset)
    (rec-lookup +org+)
    (setq bytes-off *rec-pos*)
    (setq *rec-cfg-liveness* 1)
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-both (aref *rec-dead-fields-at* 0) bytes-on *rec-pos*)
    (dotimes (p 6)
      (let ((a (if (< p 3) 5 9)) (b 5) (c (logand p 1)))
        (declare (type u64 a b c))
        (when (= (check-to-brk a b c 0 10 20 #xA) 0) (setq bad (+ bad 1)))))
    ;; 1b: Diamond where ONE arm reads N,V (CSEL LT) before overwriting -> N,V live and Z,C dead
    (put-i (+ +org+ #x14) (enc-csel 6 5 6 11))     ; csel x6, x5, x6, lt (reads N, V)
    (put-i (+ +org+ #x18) (enc-adds-imm 7 7 1))
    (put-i (+ +org+ #x1C) (enc-b 4))               ; b +0x20
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-one (aref *rec-dead-fields-at* 0))
    (dotimes (p 6)
      (let ((a (case p (0 5) (1 3) (2 9) (3 #x8000000000000000) (4 #x7FFFFFFFFFFFFFFF) (t 5)))
            (b (case p (0 5) (1 5) (2 5) (3 1) (4 #xFFFFFFFFFFFFFFFF) (t 5))))
        (declare (type u64 a b))
        (when (= (check-to-brk a b (logand p 1) 0 111 222 #xA) 0) (setq bad (+ bad 1)))))
    (host-write-string "1. diamond: dead-both=") (host-write-udec dead-both)
    (host-write-string " dead-one=") (host-write-udec dead-one)
    (host-write-string " smaller=") (host-write-udec (if (< bytes-on bytes-off) 1 0))
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(defun test-2-multihop ()
  (let ((bad 0) (dead-same 0) (dead-xpg 0) (xpg-deps 0))
    (declare (type u32 bad dead-same dead-xpg xpg-deps))
    ;; 2a: 5-hop chain through B.EQ -> CBNZ -> CBZ -> B -> B -> ADDS (same page)
    (put-i (+ +org+ #x00) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x04) (enc-bcond 0 #x1C))      ; b.eq +0x20 (hop1)
    (put-i (+ +org+ #x08) (enc-cbz 3 #x38))        ; cbz x3, +0x40 (hop2)
    (put-i (+ +org+ #x0C) (enc-b #x54))            ; b +0x60 (hop3)
    (put-i (+ +org+ #x20) (enc-cbnz 4 #x20))       ; hop1: cbnz x4, +0x40 (hop2)
    (put-i (+ +org+ #x24) (enc-b #x3C))            ; b +0x60 (hop3)
    (put-i (+ +org+ #x40) (enc-cbz 5 #x40))        ; hop2: cbz x5, +0x80 (hop4)
    (put-i (+ +org+ #x44) (enc-b #x1C))            ; b +0x60 (hop3)
    (put-i (+ +org+ #x60) (enc-b #x20))            ; hop3: b +0x80 (hop4)
    (put-i (+ +org+ #x80) (enc-b #x20))            ; hop4: b +0xA0 (hop5)
    (put-i (+ +org+ #xA0) (enc-adds-imm 0 1 7))    ; hop5: adds x0, x1, #7 (kills NZCV)
    (put-i (+ +org+ #xA4) +brk-0+)
    (setq *rec-cfg-liveness* 1)
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-same (aref *rec-dead-fields-at* 0))
    (dotimes (p 8)
      (when (= (check-to-brk (if (< p 4) 5 9) 5 (logand p 1) (logand (ash p -1) 1)
                             (logand (ash p -2) 1) 0 #xF) 0)
        (setq bad (+ bad 1))))
    ;; 2b: Cross-page 4-page multi-hop chain (Page 0 -> Page 1 -> Page 2 -> Page 3)
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bcond 0 #x0FFC))  ; b.eq Page 1 (+0x1000)
    (put-i (+ +org+ #x0008) (enc-b #x1FF8))        ; b Page 2 (+0x2000)
    (put-i (+ +org+ #x1000) (enc-cbz 3 #x1000))    ; Page 1: cbz x3, Page 2 (+0x2000)
    (put-i (+ +org+ #x1004) (enc-b #x1FFC))        ; b Page 3 (+0x3000)
    (put-i (+ +org+ #x2000) (enc-b #x1000))        ; Page 2: b Page 3 (+0x3000)
    (put-i (+ +org+ #x3000) (enc-adds-imm 0 1 9))  ; Page 3: adds x0, x1, #9 (kills NZCV)
    (put-i (+ +org+ #x3004) +brk-0+)
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-xpg (aref *rec-dead-fields-at* 0)
          xpg-deps *rec-dep-live*)
    (dotimes (p 4)
      (when (= (check-to-brk (if (< p 2) 5 8) 5 (logand p 1) 0 0 0 #xF) 0)
        (setq bad (+ bad 1))))
    (host-write-string "2. multihop: dead-same=") (host-write-udec dead-same)
    (host-write-string " dead-xpg=") (host-write-udec dead-xpg)
    (host-write-string " xpg-deps=") (host-write-udec xpg-deps)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(defun test-3-loops ()
  (let ((bad 0) (dead-cycle 0) (dead-kill-loop 0))
    (declare (type u32 bad dead-cycle dead-kill-loop))
    ;; 3a: Cycle without NZCV overwrite -> conservatively LIVE (dead0 = 0)
    (put-i (+ +org+ #x00) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x04) (enc-bcond 0 #x1C))      ; b.eq +0x20 (loop_hdr)
    (put-i (+ +org+ #x08) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x0C) +brk-0+)
    (put-i (+ +org+ #x20) (enc-add-imm 3 3 1))     ; loop_hdr: add (no flags)
    (put-i (+ +org+ #x24) (enc-cbz 4 #x1C))        ; cbz x4, +0x40 (exit)
    (put-i (+ +org+ #x28) (enc-add-imm 4 4 #xFFF)) ; wait: sub x4, x4, #1 -> #xD1000484
    (put-i (+ +org+ #x28) #xD1000484)              ; sub x4, x4, #1 (no flags)
    (put-i (+ +org+ #x2C) (enc-b -12))             ; b +0x20 (back-edge!)
    (put-i (+ +org+ #x40) (enc-adds-imm 0 3 2))
    (put-i (+ +org+ #x44) +brk-0+)
    (setq *rec-cfg-liveness* 1)
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-cycle (aref *rec-dead-fields-at* 0))
    (when (= (check-to-brk 5 5 0 3 0 0 #xA) 0) (setq bad (+ bad 1)))
    ;; 3b: Loop header kills NZCV BEFORE back-edge -> proved DEAD
    (put-i (+ +org+ #x20) (enc-adds-imm 3 3 1))    ; loop_hdr: adds x3, x3, #1 (kills NZCV!)
    (rec-reset)
    (rec-lookup +org+)
    (setq dead-kill-loop (aref *rec-dead-fields-at* 0))
    (when (= (check-to-brk 5 5 0 3 0 0 #xA) 0) (setq bad (+ bad 1)))
    (host-write-string "3. loops: dead-cycle=") (host-write-udec dead-cycle)
    (host-write-string " dead-kill-loop=") (host-write-udec dead-kill-loop)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(defun test-4-conservative-stops ()
  (let ((ok 1))
    (declare (type u32 ok))
    (setq *rec-cfg-liveness* 1)
    ;; 4a: Call classification & conservative LIVE at BL (0-hop & 1-hop) even when callee kills NZCV
    (unless (and (rec-call-p (enc-bl #x20))
                 (rec-call-p (enc-blr 8))
                 (not (rec-call-p (enc-b #x20)))
                 (not (rec-call-p (enc-bcond 0 #x20)))
                 (not (rec-call-p (enc-cbz 1 #x20)))
                 (not (rec-call-p +ret+)))
      (setq ok 0))
    ;; 0-hop BL at block exit (cross-page callee so same-page leaf-call inlining does not fold it)
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bl #x0FFC))        ; bl +0x1000
    (put-i (+ +org+ #x1000) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x1004) +ret+)
    (rec-reset)
    (rec-lookup +org+)
    (check-value ok "4. dead: bl=" (aref *rec-dead-fields-at* 0) 0)
    ;; 1-hop B.EQ -> BL callee
    (put-i (+ +org+ #x0004) (enc-bcond 0 #x000C))   ; b.eq +0x10
    (put-i (+ +org+ #x0008) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x000C) +brk-0+)
    (put-i (+ +org+ #x0010) (enc-bl #x0FF0))        ; bl +0x1000
    (rec-reset)
    (rec-lookup +org+)
    (check-value ok " bl-hop=" (aref *rec-dead-fields-at* 0) 0)

    ;; 4b: SVC #0 / BRK #0 / NOP fallback -> LIVE
    (put-i (+ +org+ #x10) +svc-0+)
    (put-i (+ +org+ #x14) (enc-adds-imm 0 1 1))
    (rec-reset) (rec-cfg-liveness-query (+ +org+ #x10) 0 0)
    (check-value ok " svc=" (cfg-dead) 0)
    (put-i (+ +org+ #x10) +nop+)
    (rec-reset) (rec-cfg-liveness-query (+ +org+ #x10) 0 0)
    (check-value ok " nop=" (cfg-dead) 0)

    ;; 4c: Indirect BR / RET / BLR -> LIVE
    (put-i (+ +org+ #x10) (enc-br 8))
    (rec-reset) (rec-cfg-liveness-query (+ +org+ #x10) 0 0)
    (check-value ok " br=" (cfg-dead) 0)
    (put-i (+ +org+ #x10) +ret+)
    (rec-reset) (rec-cfg-liveness-query (+ +org+ #x10) 0 0)
    (check-value ok " ret=" (cfg-dead) 0)

    ;; 4d: Unmapped / guarded page AND safe same-page default restriction -> LIVE
    (put-i (+ +org+ #x5000) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x5004) +brk-0+)
    (setq *test-unmapped-pg* (ash (+ +org+ #x5000) -12))
    (rec-reset)
    (rec-cfg-liveness-query (+ +org+ #x5000) 0 0)
    (check-value ok " unmapped=" (cfg-dead) 0)
    (setq *test-unmapped-pg* 0)
    ;; Safe same-page default (*test-allow-xpg* = 0): cross-page branch to Page 1 stays LIVE (dead0=0),
    ;; while same-page target (+0x40) still resolves cleanly.
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bcond 0 #x0FFC))  ; b.eq Page 1 (+0x1000)
    (put-i (+ +org+ #x0008) (enc-adds-imm 5 5 1))
    (put-i (+ +org+ #x000C) +brk-0+)
    (put-i (+ +org+ #x1000) (enc-adds-imm 6 6 1))
    (put-i (+ +org+ #x1004) +brk-0+)
    (setq *test-allow-xpg* 0)
    (rec-reset)
    (rec-lookup +org+)
    (check-value ok " cross-page=" (aref *rec-dead-fields-at* 0) 0)
    ;; Same-page target (+0x40) under *test-allow-xpg* = 0 -> all flags dead
    (put-i (+ +org+ #x0004) (enc-bcond 0 #x003C))  ; b.eq +0x40 (same page!)
    (put-i (+ +org+ #x0040) (enc-adds-imm 6 6 1))
    (put-i (+ +org+ #x0044) +brk-0+)
    (rec-reset)
    (rec-lookup +org+)
    (check-value ok " same-page=" (aref *rec-dead-fields-at* 0) (fused-dead 0))
    ;; Standalone query with *rec-cfg-root-pc* = 0 under same-page default must NOT self-authorize!
    (rec-reset)
    (setq *rec-cfg-root-pc* 0)
    (rec-cfg-liveness-query (+ +org+ #x0040) 0 0)
    (check-value ok " no-root=" (cfg-dead) 0)
    (check-value ok " pages=" *rec-cfg-out-pgn* 0)
    (setq *test-allow-xpg* 1)

    ;; 4e: FastMem fault with partial :stale-at-fault in successor block
    ;; Target +0x6000: LDR W7, [X1]; ADDS X2, X3, #2; BRK #0
    (put-i (+ +org+ #x6000) (enc-ldr-w 7 1))
    (put-i (+ +org+ #x6004) (enc-adds-imm 2 3 2))
    (put-i (+ +org+ #x6008) +brk-0+)
    (rec-reset)
    (rec-track-clear)
    (rec-track-add (slot-offset isa.a64::a64 isa.a64::nzcv) #xF #x3)
    (rec-cfg-liveness-query (+ +org+ #x6000) 0 1)
    ;; N,Z (#xC) non-stale -> LIVE; C,V (#x3) stale-at-fault & overwritten after LDR -> DEAD!
    (check-value ok " partial-fault=" (cfg-dead) #x3)
    ;; With stale=0 and fm-active=1 -> all #xF LIVE!
    (rec-track-clear)
    (rec-track-add (slot-offset isa.a64::a64 isa.a64::nzcv) #xF 0)
    (rec-cfg-liveness-query (+ +org+ #x6000) 0 1)
    (check-value ok " fault=" (cfg-dead) 0)
    (rec-track-clear)

    ;; 4f: Depth cap (> 16 hops -> LIVE & cap=1, without poisoning inner hop10 memo entry!)
    (dotimes (h 20)
      (put-i (+ +org+ #x7000 (* h 8)) (enc-b 8)))
    (put-i (+ +org+ #x7000 (* 20 8)) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x7004 (* 20 8)) +brk-0+)
    (rec-reset)
    (rec-cfg-liveness-query (+ +org+ #x7000) 0 0)
    (check-value ok " depth=" (cfg-dead) 0)
    (check-value ok " depth-cap=" *rec-cfg-out-cap* 1)
    ;; Hop 10 is only 10 hops from ADDS (< 16) -> must resolve cleanly to 0 (dead), NOT poisoned!
    (rec-cfg-liveness-query (+ +org+ #x7000 (* 10 8)) 0 0)
    (check-value ok " inner=" (cfg-dead) #xF)
    (check-value ok " inner-cap=" *rec-cfg-out-cap* 0)

    ;; 4g: Leaf BL..RET trace ends with SVC #0 at the return site. A64 counts the trapping instruction.
    ;;     must NOT query stale *rec-exit-target0* (callee) and falsely kill NZCV before SVC #0!
    (put-i (+ +org+ #x8000) (enc-adds-imm 1 1 1))
    (put-i (+ +org+ #x8004) (enc-bl #x3C))          ; bl +0x8040 (same-page leaf callee)
    (put-i (+ +org+ #x8008) +svc-0+)                ; counted SVC at return site
    (put-i (+ +org+ #x8040) (enc-adds-imm 2 2 1))   ; callee writes NZCV (would look dead if re-queried!)
    (put-i (+ +org+ #x8044) +ret+)
    (rec-reset)
    (rec-lookup (+ +org+ #x8000))
    (check-value ok " trace=" *rec-blk-trace* 1)
    (check-value ok " len=" (aref *rec-len* (rec-slot (+ +org+ #x8000))) 5)
    (check-value ok " return-svc=" (aref *rec-dead-fields-at* 2) 0)

    (host-write-string " ok=") (host-write-udec ok) (host-newline)))

(defun test-5-memo-and-mode ()
  (let ((ok 1))
    (declare (type u32 ok))
    (put-i (+ +org+ #x100) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x104) +brk-0+)
    (rec-reset)
    (let ((h0 *rec-cfg-hits*) (m0 *rec-cfg-misses*))
      (declare (type u64 h0 m0))
      (rec-cfg-liveness-query (+ +org+ #x100) 0 0)
      (unless (and (= (- *rec-cfg-misses* m0) 1) (= (- *rec-cfg-hits* h0) 0)
                   (= (aref *rec-cfg-out-live* 0) 0))
        (setq ok 0))
      ;; Second query at same (pc, mode=0): must hit memo!
      (rec-cfg-liveness-query (+ +org+ #x100) 0 0)
      (unless (and (= (- *rec-cfg-misses* m0) 1) (= (- *rec-cfg-hits* h0) 1)
                   (= (aref *rec-cfg-out-live* 0) 0))
        (setq ok 0))
      ;; Query at same pc with mode=1: distinct key -> miss, then hit!
      (rec-cfg-liveness-query (+ +org+ #x100) 1 0)
      (unless (and (= (- *rec-cfg-misses* m0) 2) (= (- *rec-cfg-hits* h0) 1))
        (setq ok 0))
      (rec-cfg-liveness-query (+ +org+ #x100) 1 0)
      (unless (and (= (- *rec-cfg-misses* m0) 2) (= (- *rec-cfg-hits* h0) 2))
        (setq ok 0)))
    (host-write-string "5. memo-mode: ok=") (host-write-udec ok) (host-newline)))

(defun test-6-smc-invalidation ()
  (let ((bad 0) (ok 1))
    (declare (type u32 bad ok))
    (setq *rec-cfg-liveness* 1)
    ;; 6a: Cross-page SMC via rec-code-range-gone (Page 1 NOT compiled yet when rewritten!)
    ;; Page 0 (+0x0000): CMP X1, X2; B.NE Page1 (+0x1000); ADDS X5, X5, #1; BRK #0
    ;; Page 1 (+0x1000): ADDS X6, X6, #1; BRK #0 (initially overwrites NZCV!)
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bcond 1 #x0FFC))  ; b.ne +0x1000
    (put-i (+ +org+ #x0008) (enc-adds-imm 5 5 1))
    (put-i (+ +org+ #x000C) +brk-0+)
    (put-i (+ +org+ #x1000) (enc-adds-imm 6 6 1))
    (put-i (+ +org+ #x1004) +brk-0+)
    (rec-reset)
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
    ;; Compile Block A first (Page 1 is NEVER compiled), then execute fallthrough path ONLY
    (rec-lookup +org+)
    (check-value ok "6. smc-dead: cross=" (aref *rec-dead-fields-at* 0) (fused-dead 0))
    (when (= (check-to-brk 5 5 0 0 100 200 #xA) 0) (setq bad (+ bad 1)))
    ;; Rewrite Page 1 (+0x1000) to READ N and V via CSEL LT (then ADDS kills remaining C,Z before BRK)!
    (put-i (+ +org+ #x1000) (enc-csel 6 5 6 11))   ; csel x6, x5, x6, lt (reads N, V!)
    (put-i (+ +org+ #x1004) (enc-adds-imm 7 7 1))
    (put-i (+ +org+ #x1008) +brk-0+)
    (let ((inv0 *rec-cfg-invals*) (drop0 *rec-cfg-dep-drops*))
      (declare (type u64 inv0 drop0))
      (rec-code-range-gone (+ +org+ #x1000) #x1000)
      (unless (= *rec-stale* 1) (setq ok 0))
      (rec-drop-stale)
      (unless (and (> *rec-cfg-invals* inv0)
                   (> *rec-cfg-dep-drops* drop0)
                   (/= (host-rec-tag *rec-tag* (rec-slot +org+)) (+ +org+ 1)))
        (setq ok 0)))
    ;; Recompile Block A: must now see N,V live, then execute taken path
    (rec-lookup +org+)
    (check-value ok " cross-lt=" (aref *rec-dead-fields-at* 0) (fused-dead #x9))
    (when (= (check-to-brk 1 5 0 0 111 222 #x0) 0) (setq bad (+ bad 1)))
    (when (= (check-to-brk 5 1 0 0 111 222 #xF) 0) (setq bad (+ bad 1)))
    (check-value ok " stop=" (dead-after-stop) 0)

    ;; 6b: Same-page SMC via rec-code-line-gone (Block B at +0x100, different cache line on same page!)
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bcond 1 #x00FC))  ; b.ne +0x100
    (put-i (+ +org+ #x0008) (enc-adds-imm 5 5 1))
    (put-i (+ +org+ #x000C) +brk-0+)
    (put-i (+ +org+ #x0100) (enc-adds-imm 6 6 1))
    (put-i (+ +org+ #x0104) +brk-0+)
    (rec-reset)
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
    (rec-lookup +org+)
    (check-value ok " same=" (aref *rec-dead-fields-at* 0) (fused-dead 0))
    (when (= (check-to-brk 5 5 0 0 100 200 #xA) 0) (setq bad (+ bad 1)))
    (put-i (+ +org+ #x0100) (enc-csel 6 5 6 11))
    (put-i (+ +org+ #x0104) (enc-adds-imm 7 7 1))
    (put-i (+ +org+ #x0108) +brk-0+)
    (rec-code-line-gone (+ +org+ #x0100))
    (rec-drop-stale)
    (rec-lookup +org+)
    (check-value ok " same-lt=" (aref *rec-dead-fields-at* 0) (fused-dead #x9))
    (when (= (check-to-brk 1 5 0 0 111 222 #x0) 0) (setq bad (+ bad 1)))
    (when (= (check-to-brk 5 1 0 0 111 222 #xF) 0) (setq bad (+ bad 1)))

    ;; 6c: Global invalidation rec-code-range-gone(0, 0) must bump *rec-cfg-epoch* and evict all memos!
    (rec-reset)
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
    (put-i (+ +org+ #x0200) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x0204) +brk-0+)
    (rec-cfg-liveness-query (+ +org+ #x0200) 0 0)
    (let ((ep0 *rec-cfg-epoch*) (inv0 *rec-cfg-invals*) (m0 *rec-cfg-misses*))
      (declare (type u32 ep0) (type u64 inv0 m0))
      (unless (> *rec-cfg-active* 0) (setq ok 0))
      (rec-code-range-gone 0 0)
      (unless (and (/= *rec-cfg-epoch* ep0)
                   (> *rec-cfg-invals* inv0)
                   (= *rec-cfg-active* 0)
                   (= *rec-gone-all* 1)
                   (= *rec-stale* 1))
        (setq ok 0))
      (rec-drop-stale)
      (rec-cfg-liveness-query (+ +org+ #x0200) 0 0)
      (unless (= (- *rec-cfg-misses* m0) 1) (setq ok 0)))

    ;; 6d: Page-bounds short-circuit (#6708): disjoint invalidations skip table scans while
    ;; overlapping invalidations evict matching entries and tighten/reset page bounds.
    (rec-reset)
    (setq *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
    (unless (and (= *rec-cfg-active* 0)
                 (= *rec-cfg-pg-lo* #xFFFFFFFFFFFFFFFF)
                 (= *rec-cfg-pg-hi* 0))
      (setq ok 0))
    (put-i (+ +org+ #x1000) (enc-adds-imm 0 1 1))
    (put-i (+ +org+ #x1004) +brk-0+)
    (put-i (+ +org+ #x3000) (enc-adds-imm 2 3 1))
    (put-i (+ +org+ #x3004) +brk-0+)
    (rec-cfg-liveness-query (+ +org+ #x1000) 0 0)
    (rec-cfg-liveness-query (+ +org+ #x3000) 0 0)
    (let ((p1 (ash (+ +org+ #x1000) -12))
          (p3 (ash (+ +org+ #x3000) -12))
          (ep0 *rec-cfg-epoch*)
          (sc0 *rec-cfg-inval-scans*)
          (inv0 *rec-cfg-invals*)
          (h0 *rec-cfg-hits*)
          (m0 *rec-cfg-misses*))
      (declare (type u64 p1 p3 sc0 inv0 h0 m0) (type u32 ep0))
      (unless (and (= *rec-cfg-active* 2)
                   (= *rec-cfg-pg-lo* p1)
                   (= *rec-cfg-pg-hi* p3))
        (setq ok 0))
      ;; Strictly below *rec-cfg-pg-lo*: epoch bumps, 0 scans, both entries stay cached
      (rec-code-line-gone +org+)
      (unless (and (/= *rec-cfg-epoch* ep0)
                   (= *rec-cfg-inval-scans* sc0)
                   (= *rec-cfg-invals* inv0)
                   (= *rec-cfg-active* 2))
        (setq ok 0))
      (setq ep0 *rec-cfg-epoch*)
      ;; Strictly above *rec-cfg-pg-hi*: epoch bumps, 0 scans, both entries stay cached
      (rec-code-range-gone (+ +org+ #x4000) #x2000)
      (unless (and (/= *rec-cfg-epoch* ep0)
                   (= *rec-cfg-inval-scans* sc0)
                   (= *rec-cfg-invals* inv0)
                   (= *rec-cfg-active* 2))
        (setq ok 0))
      (rec-cfg-liveness-query (+ +org+ #x1000) 0 0)
      (rec-cfg-liveness-query (+ +org+ #x3000) 0 0)
      (unless (and (= (- *rec-cfg-hits* h0) 2) (= *rec-cfg-misses* m0))
        (setq ok 0))
      ;; Gap page inside [p1, p3]: scans once, evicts 0, bounds stay [p1, p3]
      (rec-code-line-gone (+ +org+ #x2000))
      (unless (and (= (- *rec-cfg-inval-scans* sc0) 1)
                   (= *rec-cfg-invals* inv0)
                   (= *rec-cfg-active* 2)
                   (= *rec-cfg-pg-lo* p1)
                   (= *rec-cfg-pg-hi* p3))
        (setq ok 0))
      ;; Upper page p3: scans once, evicts p3 entry, tightens bounds to [p1, p1]
      (rec-code-line-gone (+ +org+ #x3000))
      (unless (and (= (- *rec-cfg-inval-scans* sc0) 2)
                   (= (- *rec-cfg-invals* inv0) 1)
                   (= *rec-cfg-active* 1)
                   (= *rec-cfg-pg-lo* p1)
                   (= *rec-cfg-pg-hi* p1))
        (setq ok 0))
      ;; Re-invalidating p3 now sits above tightened *rec-cfg-pg-hi* = p1: skips scan!
      (rec-code-line-gone (+ +org+ #x3000))
      (unless (= (- *rec-cfg-inval-scans* sc0) 2) (setq ok 0))
      ;; Remaining page p1: scans once, evicts p1 entry, resets bounds when active hits 0
      (rec-code-line-gone (+ +org+ #x1000))
      (unless (and (= (- *rec-cfg-inval-scans* sc0) 3)
                   (= (- *rec-cfg-invals* inv0) 2)
                   (= *rec-cfg-active* 0)
                   (= *rec-cfg-pg-lo* #xFFFFFFFFFFFFFFFF)
                   (= *rec-cfg-pg-hi* 0))
        (setq ok 0)))
    (host-write-string " ok=") (host-write-udec ok)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(defun build-random-cfg (seed)
  "generate a guaranteed-terminating multi-block A64 CFG program at +org+ (12 blocks, forward DAG
   + optional bounded loop + flag writers/readers/calls/branches)"
  (declare (type u32 seed))
  (setq *rng* (logior #x9E3779B97F4A7C15 (the u64 seed)))
  ;; Layout: 12 blocks at +org+ + b * 32 (8 instructions max per block, blocks 0..10 branch strictly
  ;; forward to higher block indices so execution always terminates at block 11 = BRK #0).
  ;; Block 11 (+org+ + 352): final flag reader (CSEL + ADCS) + BRK #0 so any leaked flag bug surfaces!
  (dotimes (b 11)
    (let* ((base (+ +org+ (* b 32)))
           (pos 0)
           (nops (+ 2 (logand (rng-next) 3))))     ; 2..5 body insns
      (declare (type u64 base) (type u32 pos nops))
      (dotimes (j nops)
        (let* ((r (rng-next))
               (kind (mod r 8))
               (rd (+ 1 (mod (ash r -4) 6)))       ; x1..x6
               (rn (+ 1 (mod (ash r -8) 6)))
               (rm (+ 1 (mod (ash r -12) 6)))
               (cc (logand (ash r -16) #xF))
               (imm (+ 1 (logand (ash r -20) 15)))
               (w (case kind
                    (0 (enc-adds-imm rd rn imm))
                    (1 (enc-subs-imm rd rn imm))
                    (2 (enc-subs-reg 31 rn rm))    ; cmp
                    (3 (enc-ands-reg rd rn rm))
                    (4 (enc-add-imm rd rn imm))
                    (5 (enc-csel rd rn rm cc))
                    (6 (enc-adcs-reg rd rn rm))
                    (t (enc-adds-reg rd rn rm)))))
          (declare (type u32 r kind rd rn rm cc imm w))
          (put-i (+ base (* pos 4)) w)
          (setq pos (+ pos 1))))
      ;; Terminator: direct B / B.cond / CBZ / CBNZ strictly forward to (b+1 .. 11)
      (let* ((r (rng-next))
             (tk (mod r 4))
             (t1 (+ b 1 (mod (ash r -4) (- 11 b))))
             (t2 (+ b 1 (mod (ash r -8) (- 11 b))))
             (off1 (- (+ +org+ (* t1 32)) (+ base (* pos 4))))
             (off2 (- (+ +org+ (* t2 32)) (+ base (* (+ pos 1) 4))))
             (cc (logand (ash r -12) #xF))
             (rt (+ 1 (mod (ash r -16) 6))))
        (declare (type u32 r tk t1 t2 cc rt) (type (signed-byte 32) off1 off2))
        (cond ((= tk 0)
               (put-i (+ base (* pos 4)) (enc-b off1)))
              ((= tk 1)
               (put-i (+ base (* pos 4)) (enc-bcond cc off1))
               (put-i (+ base (* (+ pos 1) 4)) (enc-b off2)))
              ((= tk 2)
               (put-i (+ base (* pos 4)) (enc-cbz rt off1))
               (put-i (+ base (* (+ pos 1) 4)) (enc-b off2)))
              (t
               (put-i (+ base (* pos 4)) (enc-cbnz rt off1))
               (put-i (+ base (* (+ pos 1) 4)) (enc-b off2)))))))
  ;; Block 11: final checkpoint reading NZCV (ADCS + CSEL LT + CSEL EQ) then ADDS + BRK #0
  (let ((b11 (+ +org+ (* 11 32))))
    (declare (type u64 b11))
    (put-i (+ b11 0) (enc-adcs-reg 7 1 2))
    (put-i (+ b11 4) (enc-csel 8 3 4 11))
    (put-i (+ b11 8) (enc-csel 0 5 6 0))
    (put-i (+ b11 12) (enc-adds-imm 0 0 1))
    (put-i (+ b11 16) +brk-0+))
  nil)

(defun test-7-parity-and-savestate ()
  (let ((bad 0) (cases 0))
    (declare (type u32 bad cases))
    (dotimes (seed 40)
      (build-random-cfg (+ 1000 seed))
      (dotimes (run 2)
        (let ((x1 (if (= run 0) (+ seed 1) #xFFFFFFFFFFFFFFFD))
              (x2 (if (= run 0) (+ seed 3) #x7FFFFFFFFFFFFFFF))
              (x3 (logand seed 1))
              (x4 (if (= run 0) 0 5))
              (nz (logand (* (+ seed run) 7) #xF)))
          (declare (type u64 x1 x2 x3 x4) (type u32 nz))
          (setq cases (+ cases 1))
          (when (= (check-on-off-savestate x1 x2 x3 x4 17 29 nz 250 (+ 2 (mod seed 5))) 0)
            (setq bad (+ bad 1))))))
    (host-write-string "7. parity-savestate: cases=") (host-write-udec cases)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(defun test-8-gap-measure ()
  "Measure #2798 Stop:Branch gap closure across 16 synthetic B.cond CFG patterns:
   - 4 straight-line kill patterns (captured by 1-hop straight-line lookahead)
   - 10 multi-hop / diamond / cross-page kill patterns (Stop:Branch in straight-line lookahead,
     captured by multi-hop CFG liveness!)
   - 2 genuinely live patterns (reader / call)"
  (let ((n-0hop 0) (n-1hop-sl 0) (n-cfg 0) (total-kill 14))
    (declare (type u32 n-0hop n-1hop-sl n-cfg total-kill))
    ;; Measure each of the 16 patterns
    (dotimes (pat 16)
      ;; Common entry block: CMP X1, X2; B.EQ +0x20; fallthrough +0x08
      (put-i (+ +org+ #x00) (enc-subs-reg 31 1 2))
      (put-i (+ +org+ #x04) (enc-bcond 0 #x1C))    ; b.eq +0x20
      (cond
        ;; Patterns 0..3: straight-line kill on both arms (1-hop straight-line captures these)
        ((< pat 4)
         (put-i (+ +org+ #x08) (enc-adds-imm 5 5 1))
         (put-i (+ +org+ #x0C) +brk-0+)
         (put-i (+ +org+ #x20) (enc-subs-imm 6 6 1))
         (put-i (+ +org+ #x24) +brk-0+)
         (setq n-1hop-sl (+ n-1hop-sl 1)))
        ;; Patterns 4..13: Stop:Branch in straight-line lookahead (1..5 hops through B/CBZ/CBNZ/B.cond,
        ;; diamonds, cross-page) before killing NZCV
        ((< pat 14)
         (let ((hops (+ 1 (mod (- pat 4) 5)))
               (xpg (if (>= pat 10) #x1000 0)))
           (declare (type u32 hops xpg))
           ;; Fallthrough hops through CBZ -> kill
           (put-i (+ +org+ #x08) (enc-cbz 3 (+ #x38 xpg)))
           (put-i (+ +org+ #x0C) (enc-b (+ #x34 xpg)))
           ;; Taken arm (+0x20) chains HOPS direct branches before killing at +0x40+xpg+hops*8
           (put-i (+ +org+ #x20) (enc-b (+ #x20 xpg)))
           (dotimes (h hops)
             (let ((at (+ +org+ #x40 xpg (* h 8))))
               (declare (type u64 at))
               (if (= (logand h 1) 0)
                   (progn (put-i at (enc-cbnz 4 8))
                          (put-i (+ at 4) (enc-b 4)))
                   (put-i at (enc-b 8)))))
           (put-i (+ +org+ #x40 xpg (* hops 8)) (enc-adds-imm 0 1 1))
           (put-i (+ +org+ #x44 xpg (* hops 8)) +brk-0+)))
        ;; Patterns 14..15: genuinely live (CSEL reader / BL call)
        ((= pat 14)
         (put-i (+ +org+ #x08) (enc-adds-imm 5 5 1))
         (put-i (+ +org+ #x0C) +brk-0+)
         (put-i (+ +org+ #x20) (enc-csel 6 5 6 11))
         (put-i (+ +org+ #x24) +brk-0+))
        (t
         (put-i (+ +org+ #x08) (enc-adds-imm 5 5 1))
         (put-i (+ +org+ #x0C) +brk-0+)
         (put-i (+ +org+ #x20) (enc-bl #x10))
         (put-i (+ +org+ #x30) (enc-adds-imm 0 1 1))
         (put-i (+ +org+ #x34) +ret+)))
      (setq *rec-cfg-liveness* 0)
      (rec-reset) (rec-lookup +org+)
      (when (/= (aref *rec-dead-fields-at* 0) 0) (setq n-0hop (+ n-0hop 1)))
      (setq *rec-cfg-liveness* 1)
      (rec-reset) (rec-lookup +org+)
      (when (= (aref *rec-dead-fields-at* 0) (fused-dead 0)) (setq n-cfg (+ n-cfg 1))))
    (host-write-string "8. gap-2798: 0hop=") (host-write-udec n-0hop)
    (host-write-string " 1hop-sl=") (host-write-udec n-1hop-sl)
    (host-write-string " multihop-cfg=") (host-write-udec n-cfg)
    (host-write-string "/") (host-write-udec total-kill) (host-newline)))

(defun test-9-aot-cache-deps ()
  "Verify XSAC v4 persistent AOT cache save/load for CFG-dependent blocks:
   (a) out-of-.text dep page is skipped during recording;
   (b) all dep pages inside module .text are recorded and restored with *rec-cfg-liveness*=1;
   (c) restoring with *rec-cfg-liveness*=0 skips dep-n>0 records;
   (d) restored blocks carry their dep edges and drop cleanly on SMC."
  (let ((ok 1) (bad 0))
    (declare (type u32 ok bad))
    (setq *rec-cfg-liveness* 1 *test-allow-xpg* 1 *test-unmapped-pg* 0)
    ;; Page 0 (+0x0000): CMP X1, X2; B.NE Page 1 (+0x1000); ADDS X5, X5, #1; BRK #0
    ;; Page 1 (+0x1000): ADDS X6, X6, #1; BRK #0
    (put-i (+ +org+ #x0000) (enc-subs-reg 31 1 2))
    (put-i (+ +org+ #x0004) (enc-bcond 1 #x0FFC))
    (put-i (+ +org+ #x0008) (enc-adds-imm 5 5 1))
    (put-i (+ +org+ #x000C) +brk-0+)
    (put-i (+ +org+ #x1000) (enc-adds-imm 6 6 1))
    (put-i (+ +org+ #x1004) +brk-0+)

    ;; 9a: Page 1 outside module .text [+org+, +org+#x1000) -> NOT recorded
    (rec-reset)
    (rec-aot-cache-begin-record 1 2 3)
    (rec-aot-cache-set-text +org+ (+ +org+ #x1000))
    (rec-lookup +org+)
    (let ((nrec-out *rec-aot-nrec*))
      (declare (type u32 nrec-out))
      (setq *rec-aot-cache-rec* 0 *rec-aot-text-lo* 0 *rec-aot-text-hi* 0)
      (check-value ok "9. aot: dead=" (aref *rec-dead-fields-at* 0) (fused-dead 0))
      (check-value ok " outside=" nrec-out 0))

    ;; 9b: Both Page 0 and Page 1 inside module .text [+org+, +org+#x2000) -> recorded!
    (rec-reset)
    (rec-aot-cache-begin-record 1 2 3)
    (rec-aot-cache-set-text +org+ (+ +org+ #x2000))
    (rec-lookup +org+)
    (let ((nbytes *rec-aot-pos*) (nrec-in *rec-aot-nrec*))
      (declare (type u32 nbytes nrec-in))
      (setq *rec-aot-cache-rec* 0 *rec-aot-text-lo* 0 *rec-aot-text-hi* 0)
      (check-value ok " inside=" nrec-in 1)
      (rec-aot-put-u32 0 +rec-aot-blob-magic+)
      (rec-aot-put-u32 4 +rec-aot-blob-ver+)
      (rec-aot-put-u32 8 nrec-in)
      (rec-aot-put-u32 12 (rec-aot-cache-flags))

      ;; 9c: Load with *rec-cfg-liveness*=0 must skip dep-n>0 records
      (rec-reset)
      (setq *rec-cfg-liveness* 0)
      (check-value ok " disabled=" (rec-aot-cache-load-buf nbytes 4 16 0) 0)

      ;; 9d: Load with *rec-cfg-liveness*=1 restores block + 2 dep edges + exact parity
      (rec-reset)
      (setq *rec-cfg-liveness* 1 *rec-stale* 0 *rec-gone-all* 0 *rec-gone-n* 0)
      (let ((loaded (rec-aot-cache-load-buf nbytes 4 16 0))
            (pg1 (ash (+ +org+ #x1000) -12)))
        (declare (type u32 loaded) (type u64 pg1))
        (check-value ok " loaded=" loaded 1)
        (unless (and (= (host-rec-tag *rec-tag* (rec-slot +org+)) (+ +org+ 1))
                     (= *rec-dep-live* 2)
                     (rec-dep-hits-p pg1 pg1))
          (setq ok 0)))
      (when (= (check-to-brk 5 5 0 0 100 200 #xA) 0) (setq bad (+ bad 1)))
      (when (= (check-to-brk 1 5 0 0 100 200 #xA) 0) (setq bad (+ bad 1)))

      ;; 9e: SMC on Page 1 invalidates the AOT-restored block cleanly and recompiles with live N,V
      (put-i (+ +org+ #x1000) (enc-csel 6 5 6 11))
      (put-i (+ +org+ #x1004) (enc-adds-imm 7 7 1))
      (put-i (+ +org+ #x1008) +brk-0+)
      (rec-code-range-gone (+ +org+ #x1000) #x1000)
      (unless (= *rec-stale* 1) (setq ok 0))
      (rec-drop-stale)
      (check-value ok " retained=" (if (= (host-rec-tag *rec-tag* (rec-slot +org+)) (+ +org+ 1)) 1 0) 0)
      (rec-lookup +org+)
      (check-value ok " lt=" (aref *rec-dead-fields-at* 0) (fused-dead #x9))
      (when (= (check-to-brk 1 5 0 0 111 222 #x0) 0) (setq bad (+ bad 1)))
      (when (= (check-to-brk 5 1 0 0 111 222 #xF) 0) (setq bad (+ bad 1))))
    (check-value ok " stop=" (dead-after-stop) 0)
    (host-write-string " ok=") (host-write-udec ok)
    (host-write-string " bad=") (host-write-udec bad) (host-newline)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (test-1-diamond)
  (test-2-multihop)
  (test-3-loops)
  (test-4-conservative-stops)
  (test-5-memo-and-mode)
  (test-6-smc-invalidation)
  (test-7-parity-and-savestate)
  (test-8-gap-measure)
  (test-9-aot-cache-deps)
  0)

#-ctil (main)
