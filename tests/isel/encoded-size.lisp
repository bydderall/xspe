;;;; Encoded sizes agree with the bytes or parcels the assembler writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun check-form-length (isa name expected &rest operands)
  (let ((got (apply #'isa-insn-bytes isa name operands)))
    (unless (eql expected got) (error "~S ~S size ~S, expected ~S" isa name got expected))))

(dolist (set '(isa.a32::a32 isa.a32::t16 isa.a32::t32))
  (let* ((name (insn-name (first (isa-insn-list set))))
         (units (isa-encode-units set name)))
    (check-form-length set name (* (length units) (/ (isa-width (find-isa set)) 8)))))

(in-package :isa.m6502)
(let* ((isa 'mos6502) (host (isel::host-byte-entries isa))
       (tile (getf host :tile-bytes)))
  (dolist (op (m6502-model-opcodes :mos6502))
    (let ((name (m6502-op-name op)) (n (length (m6502-asm-bytes :mos6502 op nil))))
      (isel::check-form-length isa name n)
      (unless (= n (funcall tile name)) (error "tile length ~S" name))))
  (unless (and (= 5 (funcall tile '(:cc lda-imm jmp-abs))) (null (funcall tile '(:unknown))))
    (error "compound tile accounting")))
(isel::check-form-length 'w65c816 'lda-imm nil)
(let ((tile (getf (isel::host-byte-entries 'w65c816) :tile-bytes)))
  (when (funcall tile '(:cc lda-imm jmp-abs)) (error "unknown immediate width priced")))
(isel::check-form-length 'w65c816 'lda-imm 3 :width 16)

(in-package :isa.m68k)
(dolist (case '((nop nop) (moveq.i.d moveq 7 (d 0)) (movel.ea.ea movel (absl 4096) (d 1))
                (addil.i.ea addil 12 (di 8 1))))
  (isel::check-form-length 'm68000 (first case) (* 2 (length (m68k-assemble :m68000 (list (cdr case)) 0)))
                           :operands (cddr case)))

(in-package :isa.mep)
(dolist (f '((mov_i8 r1 5) (movu_i16 r2 4096)))
  (isel::check-form-length 'mep (car f) (length (mep-assemble (list f)))))

(in-package :isa.clipper)
(dolist (f '((loadq 5 3) (loadi 4096 1) (loada-pc32 16 1)))
  (isel::check-form-length 'clipper (car f) (* 2 (length (clipper-assemble 0 (list f))))))

(in-package :isa.m6800)
(dolist (f '((nop :inh) (lda :imm8 1) (lda :ext 4096)))
  (apply #'isel::check-form-length 'm6800 (car f) (length (m6800-assemble (list f))) (cdr f)))
(in-package :isa.m6809)
(dolist (f '((nop :inh) (lda :imm8 1) (lda :ext 4096)))
  (apply #'isel::check-form-length 'm6809 (car f) (length (m6809-assemble (list f) 0)) (cdr f)))

(in-package :isa.gbsm83)
(isel::check-form-length 'gbsm83 'ld-01 3)
(isel::check-form-length 'gbsm83cb 'cb-bit-7c 2)
(isel::check-form-length 'isa.z80::z80 nil nil)

(in-package :isel)
;; what the word decides and a reader of bodies is not let decide, by name (a hook's read of a fixed vector is rightly one)
(let ((left nil))
  (maphash (lambda (isa info) (declare (ignore info)) (setq left (append left (mapcar #'car (core:undecided-field-calls isa))))) core:*isas*)
  (format t "calls on a word's fields alone left to run time: ~:[none~;~:*~{~(~A~)~^ ~}~]~%" (sort left #'string<)))
