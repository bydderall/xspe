;;;; ppceguard64.lisp - PowerPC :oea64 (CellHV) MSR[FP] and MSR[VEC] per-block :entry-guard tests (#6779).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies on :oea64 (64-bit MSR, bit 13 FP, bit 25 VEC):
;;;;   1. MSR[FP] link entry guard: linked with FP=1, entered with FP=0 -> 0 insns of block 2 run;
;;;;      re-enabled -> same link runs 65 insns.
;;;;   2. MSR[VEC] link entry guard: linked with VEC=1, entered with VEC=0 (FP=1) -> 0 insns of
;;;;      block 2 run; interpreter traps :vmx-unusable (14) on vor; re-enabled -> same link runs 65 insns.
;;;;   3. Dual FP + VEC entry guard in one block: blocked if either FP=0 or VEC=0, runs when both 1.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +fp-org+   #x10000)
  (defconstant +fp-org2+  #x11000)
  (defconstant +vec-org+  #x12000)
  (defconstant +vec-org2+ #x13000)
  (defconstant +dual+     #x14000)
  (defconstant +vtr0+     #x15000)
  (defconstant +vtr1+     #x15100)
  (defconstant +stop+     #x20000)

  (defconstant +msr-sf+    (ash 1 63))
  (defconstant +msr-fp+    (ash 1 isa.ppc::+msr-fp+))
  (defconstant +msr-vec+   (ash 1 isa.ppc::+msr-vec+))
  (defconstant +msr-both+  (logior +msr-sf+ +msr-fp+ +msr-vec+))
  (defconstant +msr-nofp+  (logior +msr-sf+ +msr-vec+))
  (defconstant +msr-novec+ (logior +msr-sf+ +msr-fp+)))

(declaim (type ppu *pa* *pb*))
(defvar *pa* (make-ppu))
(defvar *pb* (make-ppu))

(defmacro put-asm (base &rest insns)
  (let ((b (eval base)))
    `(progn
       ,@(loop for w across (coerce (ppu-assemble insns b) 'vector) for k from 0
               collect `(mem-write 32 ,(+ b (* 4 k)) ,w)))))

(defun reset-cpu64 (cpu pc msr)
  (declare (type ppu cpu) (type u64 pc msr))
  (dotimes (i 32)
    (setf (aref (ppu-gpr cpu) i) 0
          (aref (ppu-fpr cpu) i) 0
          (aref (ppu-vr cpu) i) (wrap 128 0)))
  (setf (aref (ppu-fpr cpu) 1) #x3FF0000000000000
        (aref (ppu-vr cpu) 1) (logior (ash (wrap 128 #x1122334455667788) 64) (wrap 128 #x99AABBCCDDEEFF00))
        (aref (ppu-vr cpu) 2) (logior (ash (wrap 128 #x0101010101010101) 64) (wrap 128 #x0202020202020202))
        (ppu-msr cpu) msr
        (ppu-fpscr cpu) 0
        (ppu-vscr cpu) #x10000
        (ppu-pc cpu) pc
        (ppu-npc cpu) pc
        (ppu-exc cpu) 0)
  ;; the tests run chains themselves, outside the run loop that binds the interpreter's entry table into the record
  (rec-entries-bind ppu cpu)
  nil)

(defun test-oea64-fp-link ()
  (rec-reset)
  (put-asm +fp-org+
           (addi 1 1 1)
           (b #xFFC))
  (put-asm +fp-org2+
           (addi 2 2 1)
           (fmr 0 1)
           (b #x-1008))
  (reset-cpu64 *pb* +fp-org+ +msr-both+)
  (dotimes (i 6) (rec-run-one *pb* #xFFFFFFFFFFFFFFFF 65))
  (setf (ppu-pc *pb*) +fp-org+ (ppu-npc *pb*) +fp-org+)
  (let* ((slot1 (rec-lookup (rec-mode-key *pb*)))
         (with (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
         (r2-before 0) (off 0) (at 0) (kept 0) (then 0))
    (declare (type u32 slot1 with off kept then) (type u64 r2-before at))
    (setf (ppu-msr *pb*) +msr-nofp+
          (ppu-pc *pb*) +fp-org+
          (ppu-npc *pb*) +fp-org+
          (ppu-exc *pb*) 0
          r2-before (aref (ppu-gpr *pb*) 2)
          off (host-code-run-chain (aref *rec-entry* slot1) *pb* 65)
          at (ppu-pc *pb*)
          kept (if (and (= r2-before (aref (ppu-gpr *pb*) 2))
                        (= (ppu-npc *pb*) at)
                        (= (ppu-exc *pb*) 0))
                   1 0))
    (setf (ppu-msr *pb*) +msr-both+
          (ppu-pc *pb*) +fp-org+
          (ppu-npc *pb*) +fp-org+
          then (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
    (let ((ok (and (= with 65) (= off 2) (= at +fp-org2+) (= kept 1) (= then 65))))
      (host-write-string "oea64-fp-link: with=") (host-write-udec with)
      (host-write-string " off=") (host-write-udec off)
      (host-write-string " kept=") (host-write-udec kept)
      (host-write-string " then=") (host-write-udec then)
      (host-write-string (if ok " ok" " WRONG")) (host-newline)
      (unless ok (host-exit-status 1))))
  nil)

(defun test-oea64-vec-link ()
  (rec-reset)
  (put-asm +vec-org+
           (addi 1 1 1)
           (b #xFFC))
  (put-asm +vec-org2+
           (addi 2 2 1)
           (vor 0 1 2)
           (b #x-1008))
  (reset-cpu64 *pb* +vec-org+ +msr-both+)
  (dotimes (i 6) (rec-run-one *pb* #xFFFFFFFFFFFFFFFF 65))
  (setf (ppu-pc *pb*) +vec-org+ (ppu-npc *pb*) +vec-org+)
  (let* ((slot1 (rec-lookup (rec-mode-key *pb*)))
         (with (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
         (r2-before 0) (off 0) (at 0) (kept 0) (trap-pc 0) (trap-exc 0) (then 0))
    (declare (type u32 slot1 with off kept trap-exc then) (type u64 r2-before at trap-pc))
    ;; Clear MSR[VEC] while keeping MSR[FP] = 1
    (setf (ppu-msr *pb*) +msr-novec+
          (ppu-pc *pb*) +vec-org+
          (ppu-npc *pb*) +vec-org+
          (ppu-exc *pb*) 0
          r2-before (aref (ppu-gpr *pb*) 2)
          off (host-code-run-chain (aref *rec-entry* slot1) *pb* 65)
          at (ppu-pc *pb*)
          kept (if (and (= r2-before (aref (ppu-gpr *pb*) 2))
                        (= (ppu-npc *pb*) at)
                        (= (ppu-exc *pb*) 0))
                   1 0))
    ;; Step Block 2 in the interpreter: addi r2 runs, then vor traps :vmx-unusable (14)
    (ppu-step *pb*)
    (ppu-step *pb*)
    (setq trap-pc (ppu-pc *pb*)
          trap-exc (ppu-exc *pb*))
    ;; Re-enable MSR[VEC] and confirm the same link leads straight back into Block 2
    (setf (ppu-msr *pb*) +msr-both+
          (ppu-exc *pb*) 0
          (ppu-pc *pb*) +vec-org+
          (ppu-npc *pb*) +vec-org+
          then (host-code-run-chain (aref *rec-entry* slot1) *pb* 65))
    (let ((ok (and (= with 65) (= off 2) (= at +vec-org2+) (= kept 1)
                   (= trap-pc (+ +vec-org2+ 4)) (= trap-exc isa.ppc::+exc-vmx-unavailable+)
                   (= then 65))))
      (host-write-string "oea64-vec-link: with=") (host-write-udec with)
      (host-write-string " off=") (host-write-udec off)
      (host-write-string " kept=") (host-write-udec kept)
      (host-write-string " trap-exc=") (host-write-udec trap-exc)
      (host-write-string " then=") (host-write-udec then)
      (host-write-string (if ok " ok" " WRONG")) (host-newline)
      (unless ok (host-exit-status 1))))
  nil)

(defun test-oea64-dual-guard ()
  (rec-reset)
  (put-asm +dual+
           (addi 3 3 1)
           (fmr 0 1)
           (vor 0 1 2)
           (b #xBFF4))
  (let ((slot (rec-lookup +dual+)))
    (declare (type u32 slot))
    ;; FP=0, VEC=1 -> blocked (0 run, r3 untouched)
    (reset-cpu64 *pb* +dual+ +msr-nofp+)
    (let ((n-nofp (host-code-run-chain (aref *rec-entry* slot) *pb* 16))
          (r3-nofp (aref (ppu-gpr *pb*) 3)))
      (declare (type u32 n-nofp) (type u64 r3-nofp))
      ;; FP=1, VEC=0 -> blocked (0 run, r3 untouched)
      (reset-cpu64 *pb* +dual+ +msr-novec+)
      (let ((n-novec (host-code-run-chain (aref *rec-entry* slot) *pb* 16))
            (r3-novec (aref (ppu-gpr *pb*) 3)))
        (declare (type u32 n-novec) (type u64 r3-novec))
        ;; FP=1, VEC=1 -> runs all 4 insns cleanly
        (reset-cpu64 *pb* +dual+ +msr-both+)
        (let* ((n-both (host-code-run-chain (aref *rec-entry* slot) *pb* 16))
               (ok (and (= n-nofp 0) (= r3-nofp 0)
                        (= n-novec 0) (= r3-novec 0)
                        (= n-both 4) (= (aref (ppu-gpr *pb*) 3) 1)
                        (= (aref (ppu-fpr *pb*) 0) #x3FF0000000000000)
                        (= (ppu-pc *pb*) +stop+))))
          (host-write-string "oea64-dual: nofp=") (host-write-udec n-nofp)
          (host-write-string " novec=") (host-write-udec n-novec)
          (host-write-string " both=") (host-write-udec n-both)
          (host-write-string (if ok " ok" " WRONG")) (host-newline)
          (unless ok (host-exit-status 1))))))
  nil)

(define-entry main "main" ()
  (test-oea64-fp-link)
  (test-oea64-vec-link)
  (test-oea64-dual-guard)
  0)
