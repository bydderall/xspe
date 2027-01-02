;;;; known_eval.lisp - guest-neutral DEFINSN constant-fold & Pass-1 define-rec-known tests
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defun find-isa-insn (isa-name sym-name)
  (let ((i (find sym-name (core:isa-insn-list isa-name)
                 :key (lambda (x) (symbol-name (core:insn-name x)))
                 :test #'string=)))
    (unless i (error "known_eval: missing ~A in ~A" sym-name isa-name))
    i))

(defun test-ppc-known ()
  ;; Pure PPC integer/shift/rotate/count instructions (rc=0) must derive fold expressions
  (dolist (nm '("ADDI" "ADDIS" "ORI" "ORIS" "XORI" "XORIS"
                "ADD" "SUBF" "OR" "AND" "ANDC" "XOR" "NEG"
                "RLWINM" "RLDICR" "RLDICL" "RLDIMI" "CNTLZD" "CNTLZW"
                "DIVWU" "DIVDU"))
    (let* ((i (find-isa-insn 'isa.ppc::ppu nm))
           (has-rc (find "RC" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
           (has-oe (find "OE" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))
           (assume (append (when has-rc (list (cons (first has-rc) 0)))
                           (when has-oe (list (cons (first has-oe) 0))))))
      (multiple-value-bind (rd regs expr gw wz)
          (rec-known-insn-expr i :assume assume)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 64))
          (error "known_eval: expected PPC ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  ;; Flag-writing and memory instructions must NOT fold. DIVW/DIVD carry the
  ;; overflow/model arm (UNDEFINED/NIL), so the walker refuses them even though
  ;; their quotient is guarded; DIVWU/DIVDU above are the guarded unsigned forms.
  (dolist (nm '("ADDIC." "LWZ" "STW" "LD" "STD" "DIVW" "DIVD"))
    (let ((i (find-isa-insn 'isa.ppc::ppu nm)))
      (when (rec-known-insn-expr i)
        (error "known_eval: PPC ~A must not fold" nm))))
  ;; rc=1 variant writes CR0 and must NOT fold
  (let* ((i (find-isa-insn 'isa.ppc::ppu "ADD"))
         (rc (first (find "RC" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))))
    (when (rec-known-insn-expr i :assume (list (cons rc 1)))
      (error "known_eval: PPC ADD (rc=1) must not fold")))
  (format t "ppc-known: OK~%"))

(defun test-a64-known ()
  ;; Pure A64 constant builders and shifted-register ALU must fold
  (dolist (nm '("MOVZ-64" "MOVN-64" "MOVK-64" "ADRP" "ADR"
                "ADD-ADDSUB-IMM-64" "SUB-ADDSUB-IMM-64"
                "ORR-LOG-SHIFT-64" "AND-LOG-SHIFT-64" "EOR-LOG-SHIFT-64"))
    (let ((i (find-isa-insn 'isa.a64::a64 nm)))
      (multiple-value-bind (rd regs expr gw wz)
          (rec-known-insn-expr i :pc-var 'isel::pc)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 64))
          (error "known_eval: expected A64 ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  ;; Variable shifts (MOD count), CLS/RBIT and the guarded signed/unsigned divisions fold
  (dolist (nm '("LSLV-32" "LSLV-64" "LSRV-32" "LSRV-64" "ASRV-32" "ASRV-64"
                "RORV-32" "RORV-64" "CLS-INT-32" "CLS-INT-64" "RBIT-INT-32" "RBIT-INT-64"
                "SDIV-32" "SDIV-64" "UDIV-32" "UDIV-64"))
    (let ((i (find-isa-insn 'isa.a64::a64 nm)))
      (multiple-value-bind (rd regs expr gw wz)
          (rec-known-insn-expr i :pc-var 'isel::pc)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 64))
          (error "known_eval: expected A64 ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  ;; Post-index load to XZR (rt=31) touches memory in unassumed semantics and must NEVER fold
  (let* ((i (find-isa-insn 'isa.a64::a64 "LDR-64-POST"))
         (rt (first (find "RT" (core:insn-fields i) :key (lambda (f) (symbol-name (first f))) :test #'string=))))
    (when (rec-known-insn-expr i :pc-var 'isel::pc)
      (error "known_eval: A64 LDR-64-POST must not fold"))
    (when (rec-known-insn-expr i :assume (list (cons rt 31)) :pc-var 'isel::pc)
      (error "known_eval: A64 LDR-64-POST (rt=31) must not fold")))
  (format t "a64-known: OK~%"))

;; Pass-1 define-rec-known test on MIPS (R3000A): verify forward fold, $zero, invalidation, and jump target
(define-rec-known testmips :isa 'isa.mips:r3000a :decode isa.mips::r3000a-decode
  :zero-reg 0 :pc-width 32
  :jump-target-fn #'isel::mips-jump-target)

(defun test-mips-pass1 ()
  (flet ((enc-i (op rs rt imm)
           (logior (ash op 26) (ash rs 21) (ash rt 16) (logand imm #xFFFF)))
         (enc-r (rs rt rd sh fn)
           (logior (ash rs 21) (ash rt 16) (ash rd 11) (ash sh 6) fn)))
    (testmips-fold-begin)
    ;; $zero is known 0
    (assert (logbitp 0 *rec-kn*))
    (assert (= (aref *rec-kv* 0) 0))
    ;; lui $t0(8), 0x8005 -> 0x80050000
    (testmips-fold (enc-i 15 0 8 #x8005))
    (assert (logbitp 8 *rec-kn*))
    (assert (= (aref *rec-kv* 8) #x80050000))
    ;; ori $t0(8), $t0(8), 0x1234 -> 0x80051234
    (testmips-fold (enc-i 13 8 8 #x1234))
    (assert (= (aref *rec-kv* 8) #x80051234))
    ;; addiu $t1(9), $t0(8), 0x10 -> 0x80051244
    (testmips-fold (enc-i 9 8 9 #x10))
    (assert (= (aref *rec-kv* 9) #x80051244))
    ;; jr $t1(9) target resolves via testmips-fold-jump
    (assert (= (testmips-fold-jump (enc-r 9 0 0 0 8) #x80010000) #x80051244))
    ;; Writing $zero via ori $zero, $t0, 0x77 keeps $zero == 0
    (testmips-fold (enc-i 13 8 0 #x77))
    (assert (and (logbitp 0 *rec-kn*) (= (aref *rec-kv* 0) 0)))
    ;; mflo $t0(8) writes ONLY $t0 (from unknown LO), keeping $t1 known
    (testmips-fold (enc-r 0 0 8 0 18))
    (assert (not (logbitp 8 *rec-kn*)))
    (assert (and (logbitp 9 *rec-kn*) (= (aref *rec-kv* 9) #x80051244)))
    ;; jr $t0(8) is now unknown (+rec-no-jump+) while jr $t1(9) still resolves
    (assert (= (testmips-fold-jump (enc-r 8 0 0 0 8) #x80010000) +rec-no-jump+))
    (assert (= (testmips-fold-jump (enc-r 9 0 0 0 8) #x80010000) #x80051244))
    ;; lw $t0(8), 0($t1) on R3000A (load-delay slot) conservatively clears unknown GPRs while keeping $zero == 0
    (testmips-fold (enc-i 35 9 8 0))
    (assert (not (logbitp 8 *rec-kn*)))
    (assert (and (logbitp 0 *rec-kn*) (= (aref *rec-kv* 0) 0))))
  (format t "mips-pass1: OK~%"))

(define-rec-known testa64 :isa 'isa.a64::a64 :decode isa.a64::a64-decode :pc-width 64)

(defun test-a64-pass1-xzr ()
  ;; Verify define-rec-known honors wz (write-z = 31) on conditional-zero/SP guests:
  ;; MOVZ X8, #0x1234 -> X8 = #x1234; ADD SP, X8, #0x10 -> SP (reg 31) = #x1244;
  ;; MOVZ XZR, #0x9999 and ORR XZR, X1, X2 must leave SP (reg 31) untouched and known.
  (testa64-fold-begin)
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::movz-64 :rd 8 :imm16 #x1234 :hw 0))
  (assert (and (logbitp 8 *rec-kn*) (= (aref *rec-kv* 8) #x1234)))
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::add-addsub-imm-64 :rd 31 :rn 8 :imm12 #x10 :sh 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  ;; MOVZ XZR, #0x9999 (rd=31, wz=31): must NOT overwrite SP (#x1244)
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::movz-64 :rd 31 :imm16 #x9999 :hw 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  ;; ORR XZR, X1, X2 (unknown inputs, rd=31, wz=31): must NOT clear SP bit in *rec-kn*
  (testa64-fold (core:isa-encode 'isa.a64::a64 'isa.a64::orr-log-shift-64 :rd 31 :rn 1 :rm 2 :shift 0 :imm6 0))
  (assert (and (logbitp 31 *rec-kn*) (= (aref *rec-kv* 31) #x1244)))
  (format t "a64-pass1-xzr: OK~%"))

;; ---- edge values of the derived fold expressions ----
;; The fold runs while translating, in the kit's compiled code: a division by zero or
;; INT_MIN/-1 must be stopped by the DEFINSN body's own guard that the walker preserves.
;; These helpers evaluate the exact derived expression (not a copy) at concrete inputs.
(defun known-rc-oe-assume (i)
  (let (a)
    (dolist (f (core:insn-fields i))
      (when (member (symbol-name (first f)) '("RC" "OE") :test #'string=)
        (push (cons (first f) 0) a)))
    a))

(defun known-edge-value (isa nm word regs)
  "The fold expression for ISA/NM at WORD, with register reads replaced by the GPRS alist
   ((index . u64)...); decoded fields are bound and the expression is evaluated."
  (let* ((i (find-isa-insn isa nm))
         (fvs (mapcar (lambda (f)
                        (cons (first f) (ldb (byte (third f) (second f)) word)))
                      (core:insn-fields i)))
         (rf (lambda (r)
               (let* ((idx (if (integerp r) r (cdr (assoc r fvs :test #'eq))))
                      (v (and idx (cdr (assoc idx regs :test #'eql)))))
                 (or v 0))))
         (expr (multiple-value-bind (rd regs2 e gw wz)
                   (rec-known-insn-expr i :assume (known-rc-oe-assume i) :read-val-fn rf)
                 (declare (ignore rd regs2 gw wz))
                 e)))
    (unless expr (error "known_eval: edge ~A/~A did not fold" isa nm))
    (eval `(let ,(mapcar (lambda (f) (list (first f) (cdr f))) fvs)
              ,expr))))

(defun known-expect (label isa nm word regs want)
  (let ((got (known-edge-value isa nm word regs)))
    (unless (= got want)
      (error "known_eval: edge ~A got ~X, want ~X" label got want))
    (format t "~A=~X~%" label got)))

(defun test-alx-known ()
  ;; Allegrex BITREV and the variable-count ASH nested in INS must fold (allegrex.lisp
  ;; is added to this test's INPUT in tests/rec/tests.cmake).
  (dolist (nm '("BITREV" "INS"))
    (let ((i (find-isa-insn 'isa.mips::allegrex nm)))
      (multiple-value-bind (rd regs expr gw wz) (rec-known-insn-expr i)
        (declare (ignore regs wz))
        (unless (and rd expr (= gw 32))
          (error "known_eval: expected Allegrex ~A to fold (rd=~S gw=~S)" nm rd gw)))))
  (format t "alx-known: OK~%"))

(defun test-known-edge-values ()
  (let* ((a64 'isa.a64::a64) (ppc 'isa.ppc::ppu) (alx 'isa.mips::allegrex)
         (s32 (core:isa-encode a64 'isa.a64::sdiv-32 :rd 3 :rn 1 :rm 2))
         (s64 (core:isa-encode a64 'isa.a64::sdiv-64 :rd 3 :rn 1 :rm 2))
         (u32 (core:isa-encode a64 'isa.a64::udiv-32 :rd 3 :rn 1 :rm 2))
         (u64 (core:isa-encode a64 'isa.a64::udiv-64 :rd 3 :rn 1 :rm 2))
         (lsl32 (core:isa-encode a64 'isa.a64::lslv-32 :rd 3 :rn 1 :rm 2))
         (lsr32 (core:isa-encode a64 'isa.a64::lsrv-32 :rd 3 :rn 1 :rm 2))
         (asr32 (core:isa-encode a64 'isa.a64::asrv-32 :rd 3 :rn 1 :rm 2))
         (ror32 (core:isa-encode a64 'isa.a64::rorv-32 :rd 3 :rn 1 :rm 2))
         (cls32 (core:isa-encode a64 'isa.a64::cls-int-32 :rd 3 :rn 1))
         (cls64 (core:isa-encode a64 'isa.a64::cls-int-64 :rd 3 :rn 1))
         (rb32 (core:isa-encode a64 'isa.a64::rbit-int-32 :rd 3 :rn 1))
         (rb64 (core:isa-encode a64 'isa.a64::rbit-int-64 :rd 3 :rn 1))
         (dwu (core:isa-encode ppc 'isa.ppc::divwu :rt 3 :ra 1 :rb 2 :oe 0 :rc 0))
         (ddu (core:isa-encode ppc 'isa.ppc::divdu :rt 3 :ra 1 :rb 2 :oe 0 :rc 0))
         (br (core:isa-encode alx 'isa.mips::bitrev :rd 3 :rt 1))
         (ins (core:isa-encode alx 'isa.mips::ins :rt 3 :rs 1 :sa 0 :rd 7))
         (cases
          (list
           (list "sdiv32_y0" a64 "SDIV-32" s32 '((1 . #x12345678) (2 . 0)) 0)
           (list "sdiv32_min_m1" a64 "SDIV-32" s32 '((1 . #x80000000) (2 . #xFFFFFFFF)) #x80000000)
           (list "sdiv32_neg10_3" a64 "SDIV-32" s32 '((1 . #xFFFFFFF6) (2 . 3)) #xFFFFFFFD)
           (list "sdiv64_y0" a64 "SDIV-64" s64 '((1 . #x123456789ABCDEF0) (2 . 0)) 0)
           (list "sdiv64_min_m1" a64 "SDIV-64" s64 '((1 . #x8000000000000000) (2 . #xFFFFFFFFFFFFFFFF)) #x8000000000000000)
           (list "sdiv64_neg10_3" a64 "SDIV-64" s64 '((1 . #xFFFFFFFFFFFFFFF6) (2 . 3)) #xFFFFFFFFFFFFFFFD)
           (list "udiv32_y0" a64 "UDIV-32" u32 '((1 . #x12345678) (2 . 0)) 0)
           (list "udiv32_2e31_max" a64 "UDIV-32" u32 '((1 . #x80000000) (2 . #xFFFFFFFF)) 0)
           (list "udiv32_100_10" a64 "UDIV-32" u32 '((1 . 100) (2 . 10)) 10)
           (list "udiv64_y0" a64 "UDIV-64" u64 '((1 . #x123456789ABCDEF0) (2 . 0)) 0)
           (list "udiv64_2e63_max" a64 "UDIV-64" u64 '((1 . #x8000000000000000) (2 . #xFFFFFFFFFFFFFFFF)) 0)
           (list "udiv64_100_10" a64 "UDIV-64" u64 '((1 . 100) (2 . 10)) 10)
           (list "lslv32_1_4" a64 "LSLV-32" lsl32 '((1 . 1) (2 . 4)) 16)
           (list "lsrv32_min_31" a64 "LSRV-32" lsr32 '((1 . #x80000000) (2 . 31)) 1)
           (list "asrv32_min_31" a64 "ASRV-32" asr32 '((1 . #x80000000) (2 . 31)) #xFFFFFFFF)
           (list "rorv32_12345678_8" a64 "RORV-32" ror32 '((1 . #x12345678) (2 . 8)) #x78123456)
           (list "cls32_0" a64 "CLS-INT-32" cls32 '((1 . 0)) 31)
           (list "cls32_min" a64 "CLS-INT-32" cls32 '((1 . #x80000000)) 0)
           (list "cls64_0" a64 "CLS-INT-64" cls64 '((1 . 0)) 63)
           (list "rbit32_1" a64 "RBIT-INT-32" rb32 '((1 . 1)) #x80000000)
           (list "rbit64_1" a64 "RBIT-INT-64" rb64 '((1 . 1)) #x8000000000000000)
           (list "divwu_y0" ppc "DIVWU" dwu '((1 . 100) (2 . 0)) 0)
           (list "divwu_2e31_max" ppc "DIVWU" dwu '((1 . #x80000000) (2 . #xFFFFFFFF)) 0)
           (list "divwu_100_10" ppc "DIVWU" dwu '((1 . 100) (2 . 10)) 10)
           (list "divdu_y0" ppc "DIVDU" ddu '((1 . 100) (2 . 0)) 0)
           (list "divdu_2e63_max" ppc "DIVDU" ddu '((1 . #x8000000000000000) (2 . #xFFFFFFFFFFFFFFFF)) 0)
           (list "divdu_100_10" ppc "DIVDU" ddu '((1 . 100) (2 . 10)) 10)
           (list "bitrev32_1" alx "BITREV" br '((1 . 1)) #x80000000)
           (list "ins_aa_78" alx "INS" ins '((3 . #xAAAAAAAA) (1 . #x12345678)) #xAAAAAA78))))
    (dolist (c cases)
      (destructuring-bind (label isa nm word regs want) c
        (known-expect label isa nm word regs want)))
    (format t "known-edge: OK~%")))

(defun test-known-wide-ash ()
  ;; No in-tree DEFINSN reaches this shape: every guest shift datum is a WRAP/SEXT GPR
  ;; (<= 64 bits). Drive the walker with a form of our own through a synthetic insn.
  ;; A 64-bit datum shifted left 40 is 104 bits wide; a later variable right shift reads
  ;; high bits that a modulo-2^64 walk would have discarded, so the walker must refuse.
  (let* ((form '(set-reg gpr 3
                  (ash (ash (wrap 64 (reg gpr 1)) 40) (- (wrap 64 (reg gpr 2))))))
         (i (make-insn-info :name 'known-wide-ash :isa 'isa.ppc::ppu :fields nil :body (list form))))
    (when (rec-known-insn-expr i)
      (error "known_eval: a variable right shift of a >64-bit exact datum must not fold")))
  (format t "known-wide-ash: OK~%"))

(test-ppc-known)
(test-a64-known)
(test-a64-pass1-xzr)
(test-mips-pass1)
(test-alx-known)
(test-known-edge-values)
(test-known-wide-ash)
