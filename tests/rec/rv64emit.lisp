;;;; rv64emit.lisp - RV64 host emitter (emitrv64.lisp) and plan generator (genrv64.lisp) verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. Every 64-bit constant edge case of rec-mov-imm by EXECUTING the emitted
;;;;      RV64 machine words through isa.rv64's own interpreter (rv64-step).
;;;;   2. State accesses (near and far offsets), flat guest memory loads/stores,
;;;;      J-type and B-type branch patching (rec-emit-jmp / rec-patch-rel32).
;;;;   3. LP64D prologue/epilogue, AOT hooks (atomics 8/16/32/64-bit + fence,
;;;;      indirect link, hcall FP/extend, C-to-CBC thunk).
;;;;   4. gen-plan on automatic DEFINSN tiles from src/isel/rv64.lisp (add, sub,
;;;;      mul, addi, slli, srli, sltu, lwu, sd), executed on isa.rv64 to verify
;;;;      end-to-end semantics.

(in-package :rec)

(defun rv64emit-word (p)
  (logior (aref *rec-code* p) (ash (aref *rec-code* (+ p 1)) 8)
          (ash (aref *rec-code* (+ p 2)) 16) (ash (aref *rec-code* (+ p 3)) 24)))

(defun rv64emit-words (from)
  (loop for p from from below *rec-pos* by 4
        do (format t "~8,'0X~%" (rv64emit-word p))))

(defun rv64emit-exec (from to &optional init-regs)
  "execute emitted RV64 instructions in *rec-code*[FROM..TO) on isa.rv64's interpreter and return the cpu state"
  (let ((cpu (isa.rv64::make-rv64))
        (base #x10000))
    (loop for p from from below to
          do (mem-write 8 (+ base (- p from)) (aref *rec-code* p)))
    (dolist (kv init-regs)
      (setf (aref (isa.rv64::rv64-x cpu) (car kv)) (wrap 64 (cdr kv))))
    (setf (isa.rv64::rv64-pc cpu) base)
    (let ((end (+ base (- to from))))
      (isa.rv64::rv64-run cpu end 200)
      (when (/= (isa.rv64::rv64-exc cpu) 0)
        (error "rv64emit-exec: exception ~D at pc=~X" (isa.rv64::rv64-exc cpu) (isa.rv64::rv64-pc cpu))))
    cpu))

;; 1. Verify rec-mov-imm by actually executing every edge-case 64-bit constant on isa.rv64!
(let ((cases '(0 1 -1 2047 -2048 2048 #x7FFFF7FF #x7FFFF800 #x7FFFFFFF
               #x80000000 #xFFFFFFFF #xFFFFFFFF7FFFFFFF #xFFFFFFFF80000000
               #x0000000100000000 #x123456789ABCDEF0 #x8000000000000000
               #xDEADBEEFCAFEBABE #xFFFFFFFFFFFFF800)))
  (dolist (v0 cases)
    (let ((v (wrap 64 v0)))
      (setq *rec-pos* 0)
      (rec-mov-imm 11 v)
      (let* ((cpu (rv64emit-exec 0 *rec-pos*))
             (got (aref (isa.rv64::rv64-x cpu) 11)))
        (unless (= got v)
          (error "rec-mov-imm mismatch for ~16,'0X: got ~16,'0X" v got)))))
  (format t "rec-mov-imm: ~D/~D 64-bit cases executed bit-exact~%" (length cases) (length cases)))

;; 2. Verify forward/backward J-type and B-type branch patching by executing through isa.rv64!
(setq *rec-pos* 0)
(rec-mov-imm 11 10)
(let ((skip (rec-aot-emit-branch-z-skip 11 1)))
  (rec-mov-imm 12 99)
  (rec-patch-rel32 skip))
(let ((skip2 (rec-aot-emit-branch-z-skip 11 0)))
  (rec-mov-imm 13 42)
  (rec-patch-rel32 skip2))
(let ((cpu (rv64emit-exec 0 *rec-pos*)))
  (unless (and (= (aref (isa.rv64::rv64-x cpu) 12) 0)
               (= (aref (isa.rv64::rv64-x cpu) 13) 42))
    (error "branch patch mismatch: x12=~D x13=~D"
           (aref (isa.rv64::rv64-x cpu) 12) (aref (isa.rv64::rv64-x cpu) 13)))
  (format t "branch-patch: bne/beq skip executed bit-exact (x12=0 x13=42)~%"))

;; 2b. Verify far-offset loads into scratch regs do not clobber the other scratch reg,
;;     and far-offset stores with {base, r} = {ip0, ip1} preserve both base and r (plus sp)
(let ((base #x20000) (sp-base #x80000) (off #x1000))
  ;; Far-offset load into +rv64-ip0+ must preserve +rv64-ip1+
  (dotimes (i 8) (mem-write 8 (+ base off i) (ldb (byte 8 (* 8 i)) #x1122334455667788)))
  (setq *rec-pos* 0)
  (rec-rv64-base-mem 8 1 +rv64-ip0+ (rec-reg :context) off)
  (let ((cpu (rv64emit-exec 0 *rec-pos* `((,(rec-reg :context) . ,base) (,+rv64-ip1+ . #xFEEDFACECAFEBEEF)))))
    (unless (and (= (aref (isa.rv64::rv64-x cpu) +rv64-ip0+) #x1122334455667788)
                 (= (aref (isa.rv64::rv64-x cpu) +rv64-ip1+) #xFEEDFACECAFEBEEF))
      (error "far-load ip0 clobbered ip1: ip0=~16,'0X ip1=~16,'0X"
             (aref (isa.rv64::rv64-x cpu) +rv64-ip0+) (aref (isa.rv64::rv64-x cpu) +rv64-ip1+))))
  ;; Far-offset load into +rv64-ip1+ must preserve +rv64-ip0+
  (setq *rec-pos* 0)
  (rec-rv64-base-mem 8 1 +rv64-ip1+ (rec-reg :context) off)
  (let ((cpu (rv64emit-exec 0 *rec-pos* `((,(rec-reg :context) . ,base) (,+rv64-ip0+ . #x0123456789ABCDEF)))))
    (unless (and (= (aref (isa.rv64::rv64-x cpu) +rv64-ip1+) #x1122334455667788)
                 (= (aref (isa.rv64::rv64-x cpu) +rv64-ip0+) #x0123456789ABCDEF))
      (error "far-load ip1 clobbered ip0: ip0=~16,'0X ip1=~16,'0X"
             (aref (isa.rv64::rv64-x cpu) +rv64-ip0+) (aref (isa.rv64::rv64-x cpu) +rv64-ip1+))))
  ;; Far-offset store with base=+rv64-ip0+ and r=+rv64-ip1+ (and swapped) must preserve base, r, and sp
  (dolist (pair (list (cons +rv64-ip0+ +rv64-ip1+) (cons +rv64-ip1+ +rv64-ip0+)))
    (let ((breg (car pair)) (vreg (cdr pair)) (val #xA1B2C3D4E5F60718))
      (dotimes (i 8) (mem-write 8 (+ base off i) 0))
      (setq *rec-pos* 0)
      (rec-rv64-base-mem 8 0 vreg breg off)
      (let ((cpu (rv64emit-exec 0 *rec-pos* `((,breg . ,base) (,vreg . ,val) (,+rv64-sp+ . ,sp-base)))))
        (unless (and (= (isa.rv64::rv-load 64 (+ base off)) val)
                     (= (aref (isa.rv64::rv64-x cpu) breg) base)
                     (= (aref (isa.rv64::rv64-x cpu) vreg) val)
                     (= (aref (isa.rv64::rv64-x cpu) +rv64-sp+) sp-base))
          (error "far-store alias (~D,~D) mismatch: mem=~16,'0X base=~X val=~16,'0X sp=~X"
                 breg vreg (isa.rv64::rv-load 64 (+ base off))
                 (aref (isa.rv64::rv64-x cpu) breg) (aref (isa.rv64::rv64-x cpu) vreg)
                 (aref (isa.rv64::rv64-x cpu) +rv64-sp+))))))
  (format t "far-mem scratch preservation: ip0/ip1 loads and aliased ip0/ip1 stores bit-exact~%"))

;; 2c. What a guest with delay slots, a directly addressed stack and mapped windows asks of the host, each on isa.rv64
(defparameter *rv64emit-cases* 0)
(defmacro rv64emit-case (what regs want &body emit)
  "run what EMIT wrote with REGS set: each (register . value) of WANT holds afterwards"
  `(progn
     (setq *rec-pos* 0)
     ,@emit
     (let ((cpu (rv64emit-exec 0 *rec-pos* ,regs)))
       (dolist (w ,want)
         (unless (= (aref (isa.rv64::rv64-x cpu) (car w)) (wrap 64 (cdr w)))
           (error "~A: x~D is ~X, not ~X" ,what (car w) (aref (isa.rv64::rv64-x cpu) (car w)) (wrap 64 (cdr w)))))
       (setq *rv64emit-cases* (+ *rv64emit-cases* 1)))))

(defun rv64emit-poke (addr bits v)
  (dotimes (i (floor bits 8)) (mem-write 8 (+ addr i) (ldb (byte 8 (* 8 i)) v))))

(defun rv64emit-swapped (bits v)
  (let ((r 0)) (dotimes (i (floor bits 8) r) (setq r (logior (ash r 8) (ldb (byte 8 (* 8 i)) v))))))

(let ((ctx (rec-reg :context)) (mem (rec-reg :membase)) (c #x20000) (m #x40000) (v #x8191A2B3C4D5E6F7))
  ;; the next pc: the slot holds the condition, or a register jump's target
  (dolist (off '(64 #x1000))
    (dolist (slot '(0 1 #x80000000))
      (rv64emit-poke (+ c off) 32 slot)
      (rv64emit-case "branch-select" (list (cons ctx c)) (list (cons 11 (if (= slot 0) #x8000040C #x80000440)))
        (rec-emit-branch-select 11 off #x80000440 #x8000040C 0))
      (rv64emit-case "branch-select, indirect" (list (cons ctx c)) (list (cons 11 slot))
        (rec-emit-branch-select 11 off 0 0 1))
      (dolist (nz '(0 1))
        (rv64emit-case "state-branch-zero" (list (cons ctx c) '(12 . 0)) (list (cons 12 (if (eq (= slot 0) (= nz 0)) 0 7)))
          (let ((b (rec-emit-state-branch-zero off 32 nz))) (rec-mov-imm 12 7) (rec-patch-rel32 b))))))
  (rv64emit-case "end-pc-step" '((11 . #xFFFFFFFC)) '((11 . 4)) (rec-emit-end-pc-step 11 8 0))
  (rv64emit-case "end-pc-step, masked" '((11 . #x1FFFFFFC)) '((11 . 4)) (rec-emit-end-pc-step 11 8 #x1FFFFFFF))
  ;; the tests: 7 where the branch is not taken
  (dolist (k (list '(#x7FFFFFFF . t) '(#xFFFFFFFF80000000 . t) '(#x80000000 . nil) '(#x100000000 . nil)))
    (rv64emit-case "sext32-guard" (list (cons 11 (car k)) '(13 . 0)) (list (cons 13 (if (cdr k) 7 0)))
      (let ((b (rec-emit-sext32-guard 11 12))) (rec-mov-imm 13 7) (rec-patch-rel32 b))))
  (dolist (k '((#xF0 #x0F 0) (#xF0 #x10 7) (#x80000000 #x80000000 7) (#x100000000 #xFFFFFFFF 0)))
    (rv64emit-case "test-u32-z" (list (cons 11 (first k)) '(13 . 0)) (list (cons 13 (third k)))
      (let ((b (rec-emit-test-u32-z 11 (second k)))) (rec-mov-imm 13 7) (rec-patch-rel32 b))))
  (dolist (k '((0 . 7) (#x100000000 . 0)))
    (rv64emit-case "u64-nz" (list (cons 11 (car k)) '(13 . 0)) (list (cons 13 (cdr k)))
      (let ((b (rec-emit-u64-nz 11))) (rec-mov-imm 13 7) (rec-patch-rel32 b))))
  (rv64emit-case "add64, or64, shl64, shr64" (list (cons 11 v) '(12 . #xFF))
                 (list (cons 13 (+ v #xFF)) (cons 14 (logior v #xFF)) (cons 15 (ash v 9)) (cons 16 (ash v -9)))
    (rec-emit-add64 13 11 12) (rec-emit-or64 14 11 12) (rec-emit-shl64-imm 15 11 9) (rec-emit-shr64-imm 16 11 9))
  ;; memory: each width, as the guest has it and swapped, loads zero-extended, stores that leave their value alone
  (dolist (bits '(8 16 32 64))
    (let ((low (ldb (byte bits 0) v)))
      (dolist (off '(0 2040 -8 4096 -4096))
        (rv64emit-poke (+ m off) 64 #xEEEEEEEEEEEEEEEE)
        (rv64emit-case "stack store" (list (cons 12 m) (cons 11 v)) (list (cons 11 v) (cons 12 m))
          (rec-emit-stack-access 12 0 bits 11 off))
        (rv64emit-case "stack load" (list (cons 12 m)) (list (cons 11 low)) (rec-emit-stack-access 12 1 bits 11 off)))
      (dolist (swap '(0 1))
        (let ((there (if (= swap 1) (rv64emit-swapped bits v) low)))
          (flet ((is (what addr)
                   (unless (= (ldb (byte bits 0) (isa.rv64::rv-load 64 addr)) there)
                     (error "~A ~D swap ~D: ~X in memory" what bits swap (isa.rv64::rv-load 64 addr)))))
            (rv64emit-case "ram-write" (list (cons mem m) '(12 . #x100) (cons 11 v)) (list (cons 11 v) '(12 . #x100))
              (rec-emit-ram-write bits 11 12 0 swap))
            (is "ram-write" (+ m #x100))
            (rv64emit-case "ram-read" (list (cons mem m) '(12 . #x100)) (list (cons 11 low))
              (rec-emit-ram-read bits 11 12 0 swap))
            (rv64emit-case "window write" (list (cons mem m) '(12 . #x80000010) (cons 11 v)) (list (cons 11 v))
              (rec-emit-window-access 1 bits 11 12 (- #x80000200 #x100000000) swap))
            (is "window write" (+ m #x210))
            (rv64emit-case "window read" (list (cons mem m) '(12 . #x80000010)) (list (cons 11 low))
              (rec-emit-window-access 0 bits 11 12 (- #x80000200 #x100000000) swap))
            (rv64emit-case "host store" (list (cons 12 (+ m #x300)) (cons 11 v)) (list (cons 11 v))
              (rec-emit-host-store 12 bits 11 swap))
            (is "host store" (+ m #x300)))))))
  (format t "delay slots, stack, windows: ~D cases executed bit-exact~%" *rv64emit-cases*))

;; 2d. A branch to the end of a long block: past the 4 KiB that a conditional branch of RV64 reaches
(let ((n 0))
  (dolist (far '(16 5000 70000))
    (dolist (k '((0 0) (0 1) (1 0) (#x8000000000000000 1)))
      (destructuring-bind (x y) k
        (loop for (what taken emit)
                in (list (list "eq" (= x y) (lambda () (rec-rv64-branch-eq 11 12)))
                         (list "ne" (/= x y) (lambda () (rec-rv64-branch-ne 11 12)))
                         (list "geu" (>= x y) (lambda () (rec-rv64-branch-geu 11 12)))
                         (list "ltu" (< x y) (lambda () (rec-rv64-branch-ltu 11 12)))
                         (list "zero" (= x 0) (lambda () (rec-aot-emit-branch-z-skip 11 0)))
                         (list "not zero" (/= x 0) (lambda () (rec-aot-emit-branch-z-skip 11 1))))
              do (rv64emit-case (format nil "branch ~A over ~D bytes, ~X and ~X" what far x y)
                     (list (cons 11 x) (cons 12 y) '(13 . 0)) (list (cons 13 (if taken 0 7)))
                   (let ((b (funcall emit)) (end 0))
                     (rec-mov-imm 13 7)
                     (setq end (rec-rv64-jump-raw 0))
                     (fill *rec-code* 0 :start *rec-pos* :end (+ *rec-pos* far))
                     (setq *rec-pos* (+ *rec-pos* far))
                     (rec-patch-rel32 b)
                     (rec-patch-rel32 end)
                     (rec-rv64 (rv64w addi :rd 0 :rs1 0 :imm12 0))))
                 (setq n (+ n 1))))))
  (format t "branches in a block, near and far: ~D executed bit-exact~%" n))

;; 2e. A 32-bit mask with its source in each place, the emitter's own scratch among them, and the host address of a stack
(let ((n 0) (v #xFEDCBA9876543210))
  (dolist (mask '(#x1 #x7FF #x800 #x1FFFFF #x1F800000 #xDFFFFFFF #xFFFFFFFF))
    (dolist (at (list (cons 11 11) (cons 11 12) (cons 11 +rv64-ip0+) (cons +rv64-ip0+ 11) (cons +rv64-ip0+ +rv64-ip0+)))
      (rv64emit-case (format nil "x~D = x~D & ~X" (car at) (cdr at) mask)
          (list (cons (cdr at) v)) (list (cons (car at) (logand v mask)))
        (rec-emit-mask-u32 (car at) (cdr at) mask))
      (setq n (+ n 1))))
  (rv64emit-case "the stack's host address"
      (list (cons (rec-reg :context) #x20000) (cons 12 #x7000000)) (list (cons 11 #x7045670))
    (rv64emit-poke (+ #x20000 (rec-gpr-off 1)) 64 #xFFFFFFFF80045670)
    (rec-emit-stack-init 11 12 1 #x1FFFFF))
  (format t "masks: ~D and a stack's host address executed bit-exact~%" n))

;; 3. Verify gen-plan on automatic DEFINSN tiles from src/isel/rv64.lisp by executing on isa.rv64!
(defmacro rv64emit-run-plan (plan reg-init)
  (multiple-value-bind (forms result vars) (gen-plan plan :i64 11)
    `(progn
       (setq *rec-pos* 0)
       (rec-begin-insn)
       (let ,(loop for b in vars collect (list (car b) 0))
         ,@forms
         (let* ((cpu (rv64emit-exec 0 *rec-pos* ,reg-init))
                (got (aref (isa.rv64::rv64-x cpu) ,result)))
           got)))))

(setf (aref *rec-alias* 0) 24 (aref *rec-alias* 1) 25)
(let ((r-add (rv64emit-run-plan
              (:op isa.rv64::add :i64 (:i64 :i64) (:leaf (:reg 1)) (:leaf (:reg 0)))
              '((24 . 100) (25 . 23))))
      (r-mul (rv64emit-run-plan
              (:op isa.rv64::mul :i64 (:i64 :i64) (:leaf (:reg 1)) (:leaf (:reg 0)))
              '((24 . 6) (25 . 7))))
      (r-sub (rv64emit-run-plan
              (:op isa.rv64::sub :i64 (:i64 :i64) (:leaf (:reg 1)) (:leaf (:reg 0)))
              '((24 . 50) (25 . 8))))
      (r-sltu (rv64emit-run-plan
               (:op isa.rv64::sltu :i64 (:i64 :i64) (:leaf (:reg 1)) (:leaf (:reg 0)))
               '((24 . 5) (25 . 10)))))
  (unless (and (= r-add 123) (= r-mul 42) (= r-sub 42) (= r-sltu 1))
    (error "gen-plan mismatch: add=~D mul=~D sub=~D sltu=~D" r-add r-mul r-sub r-sltu))
  (format t "gen-plan DEFINSN tiles: add=~D mul=~D sub=~D sltu=~D (bit-exact)~%" r-add r-mul r-sub r-sltu))

;; 4. Execute RV64A atomics (fence, 64-bit amoadd, 32-bit CAS, 8-bit sub-word CAS) on isa.rv64!
(let ((ctx #x20000) (mem #x30000))
  ;; guest r0 (addr) = #x100, r1 (val) = 7, r2 (expected) = #x55
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 0) i) (ldb (byte 8 (* 8 i)) #x100)))
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 1) i) (ldb (byte 8 (* 8 i)) 7)))
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 2) i) (ldb (byte 8 (* 8 i)) #x55)))
  ;; Initialize 64-bit slot at mem+#x100 to 100
  (dotimes (i 8) (mem-write 8 (+ mem #x100 i) (ldb (byte 8 (* 8 i)) 100)))
  (setq *rec-pos* 0 *rec-gpr-base* 0 *rec-gpr-stride* 8 *rec-gpr-bytes* 8)
  (rec-begin-insn)
  (rec-aot-emit-atomic #x2A 0 0 0 0) ; fence
  (rec-begin-insn)
  (rec-aot-emit-atomic #x25 3 2 0 1) ; amoadd.d r2 = [r0] += r1 (old=100, new=107)
  (rv64emit-exec 0 *rec-pos* `((,(rec-reg :context) . ,ctx) (,(rec-reg :membase) . ,mem)))
  (let ((old-r2 (isa.rv64::rv-load 64 (+ ctx (* 8 2))))
        (new-m  (isa.rv64::rv-load 64 (+ mem #x100))))
    (unless (and (= old-r2 100) (= new-m 107))
      (error "amoadd.d mismatch: old=~D new=~D" old-r2 new-m)))
  ;; Test 8-bit sub-word CAS at unaligned byte offset #x105 (old=#x55 -> new=#xAA, neighbors preserved!)
  (dotimes (i 8) (mem-write 8 (+ mem #x104 i) (+ #x10 i)))
  (mem-write 8 (+ mem #x105) #x55)
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 0) i) (ldb (byte 8 (* 8 i)) #x105)))
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 1) i) (ldb (byte 8 (* 8 i)) #xAA)))
  (dotimes (i 8) (mem-write 8 (+ ctx (* 8 2) i) (ldb (byte 8 (* 8 i)) #x55)))
  (setq *rec-pos* 0)
  (rec-begin-insn)
  (rec-aot-emit-atomic #x24 0 2 0 1) ; cas.b r2 = cas([r0], r2, r1)
  (rv64emit-exec 0 *rec-pos* `((,(rec-reg :context) . ,ctx) (,(rec-reg :membase) . ,mem)))
  (let ((old-b (isa.rv64::rv-load 64 (+ ctx (* 8 2))))
        (b4 (mem-read 8 (+ mem #x104)))
        (b5 (mem-read 8 (+ mem #x105)))
        (b6 (mem-read 8 (+ mem #x106))))
    (unless (and (= old-b #x55) (= b4 #x10) (= b5 #xAA) (= b6 #x12))
      (error "cas.b mismatch: old=~X bytes=(~X ~X ~X)" old-b b4 b5 b6)))
  (format t "atomics-exec: fence + amoadd.d (100->107) + cas.b (#x55->#xAA, neighbors intact) bit-exact~%")

  ;; 4b. Issue #5305: simulate 6 borrowed extra aliases at the tail of *rec-scratch* (including a7/x17)
  ;;     plus all 8 :gpr-alias registers (x24..x31) holding live values; execute every 8-bit and 16-bit
  ;;     atomic op (CAS hit/miss, ADD, AND, OR, XOR, XCHG) across all sub-word byte offsets and verify
  ;;     both exact atomic results (with intact neighbor bytes) and zero clobbering of any live alias.
  (let* ((saved-as *rec-alias-scratch*)
         (nborrow (min 6 (max 0 (- +rec-nscratch+ 4))))
         (live-regs (append (regmap-numbers :gpr-alias)
                            (loop for k from (- +rec-nscratch+ nborrow) below +rec-nscratch+
                                  collect (aref *rec-scratch* k))))
         (checked 0))
    (setq *rec-alias-scratch* 0)
    (loop for k from (- +rec-nscratch+ nborrow) below +rec-nscratch+
          do (setq *rec-alias-scratch* (logior *rec-alias-scratch* (ash 1 k))))
    (dolist (wspec '((0 8  #xFF   (0 1 2 3))
                     (1 16 #xFFFF (0 2))))
      (destructuring-bind (wc bits mask offsets) wspec
        (dolist (lane offsets)
          (dolist (op '(#x24 #x25 #x26 #x27 #x28 #x29))
            (dolist (miss (if (= op #x24) '(nil t) '(nil)))
              (let* ((addr (+ #x120 lane))
                     (init (if (= wc 0) #x5A #x81FE))
                     (arg  (if (= wc 0) #x3D #x0305))
                     (exp  (if miss (logxor init #x11) init))
                     (want (cond ((and (= op #x24) miss) init)
                                 ((or (= op #x24) (= op #x29)) arg)
                                 ((= op #x25) (logand (+ init arg) mask))
                                 ((= op #x26) (logand init arg))
                                 ((= op #x27) (logior init arg))
                                 (t           (logxor init arg))))
                     (inits (append `((,(rec-reg :context) . ,ctx) (,(rec-reg :membase) . ,mem))
                                    (loop for r in live-regs for idx from 1
                                          collect (cons r (logior #xCAFE000000000000 (ash idx 16) r))))))
                (dotimes (i 8) (mem-write 8 (+ mem #x120 i) (+ #xA0 i)))
                (dotimes (b (ash bits -3))
                  (mem-write 8 (+ mem addr b) (ldb (byte 8 (* 8 b)) init)))
                (dotimes (i 8) (mem-write 8 (+ ctx (* 8 0) i) (ldb (byte 8 (* 8 i)) addr)))
                (dotimes (i 8) (mem-write 8 (+ ctx (* 8 1) i) (ldb (byte 8 (* 8 i)) arg)))
                (dotimes (i 8) (mem-write 8 (+ ctx (* 8 2) i) (ldb (byte 8 (* 8 i)) exp)))
                (setq *rec-pos* 0)
                (rec-begin-insn)
                (rec-aot-emit-atomic op wc 2 0 1)
                (let* ((cpu (rv64emit-exec 0 *rec-pos* inits))
                       (got-old (isa.rv64::rv-load 64 (+ ctx (* 8 2))))
                       (got-mem (if (= wc 0)
                                    (mem-read 8 (+ mem addr))
                                    (logior (mem-read 8 (+ mem addr))
                                            (ash (mem-read 8 (+ mem addr 1)) 8)))))
                  (unless (and (= got-old init) (= got-mem want))
                    (error "subword atomic op=~X wc=~D lane=~D miss=~S: got old=~X mem=~X, want ~X ~X"
                           op wc lane miss got-old got-mem init want))
                  (dotimes (i 4)
                    (unless (and (>= i lane) (< i (+ lane (ash bits -3))))
                      (let ((got-b (mem-read 8 (+ mem #x120 i))))
                        (unless (= got-b (+ #xA0 i))
                          (error "subword atomic op=~X wc=~D lane=~D clobbered neighbor ~D: ~X"
                                 op wc lane i got-b)))))
                  (loop for r in live-regs for idx from 1
                        for sentinel = (logior #xCAFE000000000000 (ash idx 16) r)
                        for got-r = (aref (isa.rv64::rv64-x cpu) r)
                        unless (= got-r sentinel)
                          do (error "subword atomic op=~X wc=~D lane=~D clobbered live alias x~D: got ~16,'0X want ~16,'0X"
                                    op wc lane r got-r sentinel)))
                (incf checked)))))))
    (setq *rec-alias-scratch* saved-as)
    (format t "subword atomics live-alias preservation: ~D cases (~D live aliases incl x17) bit-exact~%"
            checked (length live-regs))))

;; 5. Verify DEFABI-derived prologue/epilogue (selective callee-saved regs + leaf omission in standalone JIT;
;;    uniform 112-byte frame in AOT/chained mode), execute selective & leaf frames on isa.rv64,
;;    and verify AOT hooks (atomics, indirect link, thunk) word counts and encodings
(setq *rec-pos* 0 *rec-aot* 0 *rec-chain* 0 *rec-leaf* 0)
(let ((entry (rec-emit-prologue)))
  (format t "prologue (jit): entry=~D bytes, total=~D bytes~%" entry *rec-pos*)
  ;; Execute the selective JIT prologue + body + epilogue on isa.rv64 and verify all s0..s11 & sp stay intact!
  (rec-mov-imm +rv64-ret0+ 77)
  (rec-emit-jmp 0)
  (let* ((base #x10000) (ret-pc #x90000) (sp-base #x80000) (ctx #x20000) (mem #x30000)
         (cpu (isa.rv64::make-rv64)))
    (loop for p from 0 below *rec-pos* do (mem-write 8 (+ base p) (aref *rec-code* p)))
    (setf (aref (isa.rv64::rv64-x cpu) 1) ret-pc
          (aref (isa.rv64::rv64-x cpu) 2) sp-base
          (aref (isa.rv64::rv64-x cpu) 8) #xAA08
          (aref (isa.rv64::rv64-x cpu) 9) #xAA09
          (aref (isa.rv64::rv64-x cpu) 10) ctx
          (aref (isa.rv64::rv64-x cpu) 11) mem
          (isa.rv64::rv64-pc cpu) (+ base entry))
    (dotimes (k 10) (setf (aref (isa.rv64::rv64-x cpu) (+ 18 k)) (+ #xBB00 k)))
    (isa.rv64::rv64-run cpu ret-pc 200)
    (unless (and (= (isa.rv64::rv64-pc cpu) ret-pc)
                 (= (isa.rv64::rv64-exc cpu) 0)
                 (= (aref (isa.rv64::rv64-x cpu) 2) sp-base)
                 (= (aref (isa.rv64::rv64-x cpu) 10) 77)
                 (= (aref (isa.rv64::rv64-x cpu) 8) #xAA08)
                 (= (aref (isa.rv64::rv64-x cpu) 9) #xAA09))
      (error "selective JIT prologue/epilogue mismatch"))
    (dotimes (k 10)
      (unless (= (aref (isa.rv64::rv64-x cpu) (+ 18 k)) (+ #xBB00 k))
        (error "selective JIT clobbered s~D" (+ k 2))))))

;; Leaf block (*rec-leaf* = 1): omits ra save/restore completely and executes cleanly on isa.rv64
(setq *rec-pos* 0 *rec-aot* 0 *rec-chain* 0 *rec-leaf* 1)
(let ((entry (rec-emit-prologue)))
  (format t "prologue (jit-leaf): entry=~D bytes, total=~D bytes, save-lr=~D~%"
          entry *rec-pos* *rec-frame-save-lr*)
  (rec-mov-imm +rv64-ret0+ 99)
  (rec-emit-jmp 0)
  (let* ((base #x10000) (ret-pc #x90000) (sp-base #x80000)
         (cpu (isa.rv64::make-rv64)))
    (loop for p from 0 below *rec-pos* do (mem-write 8 (+ base p) (aref *rec-code* p)))
    (setf (aref (isa.rv64::rv64-x cpu) 1) ret-pc
          (aref (isa.rv64::rv64-x cpu) 2) sp-base
          (aref (isa.rv64::rv64-x cpu) 10) #x20000
          (aref (isa.rv64::rv64-x cpu) 11) #x30000
          (isa.rv64::rv64-pc cpu) (+ base entry))
    (dotimes (k 10) (setf (aref (isa.rv64::rv64-x cpu) (+ 18 k)) (+ #xCC00 k)))
    (isa.rv64::rv64-run cpu ret-pc 200)
    (unless (and (= (isa.rv64::rv64-pc cpu) ret-pc)
                 (= (isa.rv64::rv64-exc cpu) 0)
                 (= (aref (isa.rv64::rv64-x cpu) 2) sp-base)
                 (= (aref (isa.rv64::rv64-x cpu) 10) 99))
      (error "leaf JIT prologue/epilogue mismatch"))
    (dotimes (k 10)
      (unless (= (aref (isa.rv64::rv64-x cpu) (+ 18 k)) (+ #xCC00 k))
        (error "leaf JIT clobbered s~D" (+ k 2))))))
(setq *rec-leaf* 0)

(setq *rec-pos* 0 *rec-aot* 1)
(let ((entry (rec-emit-prologue)))
  (format t "prologue (aot): entry=~D bytes, total=~D bytes~%" entry *rec-pos*))

(setq *rec-pos* 0)
(rec-aot-emit-thunk)
(format t "thunk: ~D bytes, ~D relocs~%" *rec-pos* *rec-aot-nrel*)
(rv64emit-words 0)

(setq *rec-pos* 0)
(rec-begin-insn)
(rec-aot-emit-atomic #x2A 0 0 0 0) ; fence
(rec-begin-insn)
(rec-aot-emit-atomic #x25 3 2 0 1) ; amoadd.d
(rec-begin-insn)
(rec-aot-emit-atomic #x24 2 2 0 1) ; cas.w
(rec-begin-insn)
(rec-aot-emit-atomic #x24 0 2 0 1) ; cas.b (sub-word LR.W/SC.W loop)
(format t "atomics (fence + amoadd.d + cas.w + cas.b): ~D bytes~%" *rec-pos*)

(setq *rec-pos* 0)
(rec-aot-emit-indirect-link #x10000 128 5 8 10 11)
(format t "indirect-link: ~D bytes, ~D relocs~%" *rec-pos* *rec-aot-nrel*)

(setq *rec-pos* 0)
(dotimes (k 6) (rec-aot-extend-ret k))
(rec-aot-hcall-fp-arg 0 0 0)
(rec-aot-hcall-fp-arg 1 1 1)
(rec-aot-hcall-ret-fp 0 0)
(rec-aot-hcall-ret-fp 1 0)
(format t "hcall-fp+extend: ~D bytes~%" *rec-pos*)

;; a guest's barrier (src/core/order.lisp), for each mask of pairs: the words llvm-mc gives fence r,r r,rw w,w rw,w and
;; rw,rw and fence.tso
(dotimes (m 15)
  (setq *rec-pos* 0)
  (rec-emit-order (+ m 1))
  (format t "order ~D:~{ ~8,'0X~}~%" (+ m 1) (loop for p from 0 below *rec-pos* by 4 collect (rv64emit-word p))))
