;; The register maps derived from a host's description (src/rec/regmap.lisp, REGMAP-DERIVE): for each CPU host
;; whose ABI declares :host, the registers a role may take, the call sequence's, and the map the rule gives a
;; guest with GPR aliases, checked as a pair's map is (CHECK-REGMAP), and once more with the guest's stack addressed
;; directly where the host has a register for it. RV64 has no hand map: its map comes from its ABI alone. Then every x86-64 pair's map as its pair derives it, against the table the
;; pair wrote by hand before (copied here): "same", or each role that differs (a pair pins it, with its reason).
(in-package :rec)

(defun show-regs (regs) (format nil "~(~{~A~^ ~}~)" (mapcar #'string regs)))

(defun show-map (table)
  (dolist (e table) (format t "  ~(~S~{ ~A~}~)~%" (car e) (cdr e))))

(defun same-map-p (hand derived)
  "print each role or key on which HAND and DERIVED differ (an absent role is one with no register) -> t when none"
  (let ((keys (remove-duplicates (append (mapcar #'car hand) (mapcar #'car derived)) :from-end t)) (same t))
    (dolist (k keys)
      (let ((h (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x)) (cdr (assoc k hand))))
            (d (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x)) (cdr (assoc k derived)))))
        (unless (equal h d)
          (setq same nil)
          (format t "    ~(~S~): hand ~(~{~A~^ ~}~), derived ~(~{~A~^ ~}~)~%" k h d))))
    same))

(defun compare (what hand derived)
  (format t "~A:~%" what)
  (when (same-map-p hand derived) (format t "    same~%")))

(dolist (host '(:x86-64 :i386 :a64 :rv64 :ppc))
  (let ((table (regmap-derive host)))
    (format t "~(~A~) (~(~A~)): may take ~A~%" host (abi-of-host host) (show-regs (regmap-allocatable host)))
    (format t "  call ~A; own ~A~%" (show-regs (host-call-regs host)) (show-regs (host-layer-own host)))
    (show-map table)
    (let ((*rec-regmap* table)) (check-regmap))
    (format t "  checked~%")
    (let ((stack (host-stack-reg host)))
      (if stack
          (let ((*rec-regmap* (regmap-derive host :stack-host stack)))
            (check-regmap)
            (format t "  with a direct stack ~(~A~): scratch ~A; checked~%" stack (show-regs (regmap :scratch))))
          (format t "  no register for a direct stack~%")))))

;; the x86-64 pairs: the hand tables of ppcx86m, spux86m, mipsx86m, n64x86m, ps2x86m, cbcx86m, a64x86m, a32x86m and
;; m68kx86m before their maps were derived
(defparameter *x86-vecs* '(xmm0 xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13 xmm14 xmm15))
(defparameter *x86-wide* '(xmm16 xmm17 xmm18 xmm19 xmm20 xmm21 xmm22 xmm23
                           xmm24 xmm25 xmm26 xmm27 xmm28 xmm29 xmm30 xmm31))
(defun hand-x86 (&key (aliases '(r11 r12 r13 r14 r15)) stack-host (vec-alias nil) keys)
  (append '((:membase r9) (:context r10))
          (and stack-host '((:stack-host rbp)))
          (and aliases (list (cons :gpr-alias aliases)))
          (list (cons :vec-scratch *x86-vecs*) (cons :vec-alias vec-alias)
                (cons :scratch (if stack-host '(rax rcx rdx rsi rdi r8 rbx) '(rax rcx rdx rsi rdi r8 rbx rbp))))
          keys))

(compare "ppu (ppcx86m)" (hand-x86) (regmap-derive :x86-64))
(compare "spu (spux86m), SSE/AVX2" (hand-x86 :aliases nil) (regmap-derive :x86-64 :gpr-alias nil :vec-alias t))
(compare "spu (spux86m), AVX-512VL" (hand-x86 :aliases nil :vec-alias *x86-wide*)
         (regmap-derive :x86-64 :gpr-alias nil :vec-alias t :wide-vectors t))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:npc-step 4))))
  (compare "mips (mipsx86m), the R3000A" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys))
  (compare "mips (mipsx86m), the R3000A, a direct stack" (hand-x86 :stack-host t :keys keys)
           (regmap-derive :x86-64 :stack-host "RBP" :keys keys))
  (compare "rsp (n64x86m)" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys)))
(let ((keys '((:pc-bits 32) (:vec-files vf)))
      (pin '((:gpr-alias (r13 r14 r15 r11) "r12 holds a VU1 block's first cycle (rec-sched-frame-begin)"))))
  (compare "vu1 (ps2x86m), derived alone" (hand-x86 :aliases nil :keys keys) (regmap-derive :x86-64 :keys keys))
  (compare "vu1 (ps2x86m), its pin" (hand-x86 :aliases '(r13 r14 r15 r11) :keys keys)
           (regmap-derive :x86-64 :keys keys :pins pin))
  ;; where the machine's stack is direct, the VU1's map keeps the host's frame pointer out of its scratch (the
  ;; R5900's map holds the guest's stack pointer there) but gives it no role
  (compare "vu1 (ps2x86m), its pin, a direct stack"
           (remove :stack-host (hand-x86 :aliases '(r13 r14 r15 r11) :stack-host t :keys keys) :key #'car)
           (remove :stack-host (regmap-derive :x86-64 :keys keys :stack-host "RBP" :pins pin) :key #'car)))
(compare "cbc (cbcx86m)" (hand-x86) (regmap-derive :x86-64))
(compare "a64 (a64x86m)" (hand-x86) (regmap-derive :x86-64))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:slot-shift 1))))
  (compare "a32 (a32x86m), derived alone"
           (append (remove-if (lambda (e) (member (car e) '(:vec-scratch :vec-alias))) (hand-x86 :keys keys))
                   (list (list :vec-scratch 'xmm0) (cons :vec-alias (cdr *x86-vecs*))))
           (regmap-derive :x86-64 :keys keys))
  (compare "a32 (a32x86m), its pins"
           (append (remove-if (lambda (e) (member (car e) '(:vec-scratch :vec-alias))) (hand-x86 :keys keys))
                   (list (list :vec-scratch 'xmm0) (cons :vec-alias (cdr *x86-vecs*))))
           (regmap-derive :x86-64 :keys keys
                          :pins '((:vec-scratch (xmm0) "the AArch32 bring-up's one vector temporary")
                                  (:vec-alias (xmm1 xmm2 xmm3 xmm4 xmm5 xmm6 xmm7 xmm8 xmm9 xmm10 xmm11 xmm12 xmm13
                                               xmm14 xmm15)
                                   "the AArch32 bring-up's vector aliases")))))
(let ((keys '((:gpr-bits 32) (:pc-bits 32) (:slot-shift 1) (:gprs 8))))
  (compare "m68k (m68kx86m)" (hand-x86 :keys keys) (regmap-derive :x86-64 :keys keys)))

;; the SPU, one file of registers for all: the map that the N64's RSP had by hand there, and one of a guest with fewer registers
(let ((table (regmap-derive :spu :keys '((:gpr-bits 32)))))
  (let ((*rec-regmap* table)) (check-regmap))
  (compare "rsp on the SPU (rspspum)"
           '((:context r2) (:scratch r3 r4 r5 r6 r7 r8 r9 r10)
             (:gpr-alias r32 r33 r34 r35 r36 r37 r38 r39 r40 r41 r42 r43 r44 r45 r46 r47 r48 r49 r50 r51 r52 r53 r54 r55 r56 r57
              r58 r59 r60 r61 r62 r63)
             (:vec-scratch r11 r12 r13 r14 r15 r16 r17 r18 r19 r20 r21 r22 r23 r24 r25) (:vec-alias r26 r27 r28 r29 r30 r31) (:host :spu))
           table))
(format t "a guest of 8 registers there: ~A~%" (show-regs (cdr (assoc :gpr-alias (regmap-derive :spu :gprs 8)))))

;; the other hosts' hand maps, not derived yet: what the rule gives instead
(compare "ppu on a64 (ppca64m), not derived"
         '((:membase x20) (:context x19) (:gpr-alias x21 x22 x23 x24 x25 x26 x27 x28)
           (:scratch x9 x10 x11 x12 x13 x14 x15 x1 x2 x3 x4 x5 x6 x7 x8) (:host :a64))
         (regmap-derive :a64))

;; a pin needs its reason: refused, the build stops
(regmap-derive :x86-64 :pins '((:context (r11))))
(format t "not reached~%")
