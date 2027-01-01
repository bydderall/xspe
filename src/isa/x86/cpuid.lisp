;;;; cpuid.lisp - CPUID's answer, from the forms this description has: what a program is told is what the interpreter runs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (define-x86-cpuid :states (:x87 :sse)) defines X86-CPUID (state.lisp) for a machine whose system keeps these register
;;;; states for a thread. *X86-CPUID-BITS* says where each feature's bit is; a bit is set when there is a form that names the
;;;; feature in its :cpuid, or, for a feature that no form names, a form of the mnemonic given. Nothing else sets one.

(in-package :isa.x86)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; ([SDM] Vol. 2A, CPUID, tables 3-8, 3-10 and 3-11): (feature leaf subleaf register bit [:mnemonic M] [:state S]), the
  ;; register 1 EBX, 2 ECX, 3 EDX. :state is a register state that the system has to keep besides (Vol. 1, 13.1).
  ;; Left out, with forms: RDRAND and RDSEED, whose hooks may give no number for ever; FSGSBASE and XSAVE, which the system
  ;; has to allow first
  (defparameter *x86-cpuid-bits*
    '((:x87 1 0 3 0 :mnemonic "FLD") (:tsc 1 0 3 4 :mnemonic "RDTSC") (:cx8 1 0 3 8 :mnemonic "CMPXCHG8B")
      (:cmov 1 0 3 15 :mnemonic "CMOVA") (:fxsr 1 0 3 24) (:sse 1 0 3 25) (:sse2 1 0 3 26)
      (:sse3 1 0 2 0) (:pclmulqdq 1 0 2 1) (:ssse3 1 0 2 9) (:fma 1 0 2 12 :state :avx)
      (:cx16 1 0 2 13 :mnemonic "CMPXCHG16B") (:sse4-1 1 0 2 19) (:sse4-2 1 0 2 20) (:movbe 1 0 2 22) (:popcnt 1 0 2 23)
      (:aes 1 0 2 25) (:avx 1 0 2 28 :state :avx) (:f16c 1 0 2 29 :state :avx)
      (:bmi1 7 0 1 3) (:avx2 7 0 1 5 :state :avx) (:bmi2 7 0 1 8) (:adx 7 0 1 19) (:sha 7 0 1 29)
      (:gfni 7 0 2 8) (:vaes 7 0 2 9 :state :avx) (:vpclmulqdq 7 0 2 10 :state :avx)
      (:lahf #x80000001 0 2 0 :mnemonic "LAHF") (:lzcnt #x80000001 0 2 5) (:prefetchw #x80000001 0 2 8)
      (:syscall #x80000001 0 3 11 :mnemonic "SYSCALL") (:rdtscp #x80000001 0 3 27 :mnemonic "RDTSCP"))
    "where CPUID says each feature")

  (defun x86-form-mnemonic-p (form mnemonic)
    "FORM is one of MNEMONIC: its name is that, or that and its operands (CMPXCHG16B.M128)"
    (let* ((name (symbol-name (x86f-name form))) (end (position #\. name)))
      (string= (if end (subseq name 0 end) name) mnemonic)))

  (defun x86-cpuid-features (states)
    "the rows of *X86-CPUID-BITS* that the description has forms of, in the register states STATES"
    (let ((forms (x86-form-list)))
      (remove-if-not (lambda (row)
                       (destructuring-bind (feature leaf sub reg bit &key mnemonic state) row
                         (declare (ignore leaf sub reg bit))
                         (and (or (null state) (member state states))
                              (some (lambda (f) (if mnemonic (x86-form-mnemonic-p f mnemonic) (member feature (x86f-cpuid f))))
                                    forms))))
                     *x86-cpuid-bits*)))

  (defun x86-cpuid-word (rows leaf sub reg)
    "the bits of ROWS in register REG of LEAF and SUB"
    (let ((w 0))
      (dolist (r rows w)
        (when (equal (subseq r 1 4) (list leaf sub reg)) (setq w (logior w (ash 1 (fifth r))))))))

  (defun x86-cpuid-text (text k)
    "the 4 characters of TEXT from 4K on as a register holds them; zeros after its end"
    (loop for i below 4
          sum (let ((at (+ (* 4 k) i))) (if (< at (length text)) (ash (char-code (char text at)) (* 8 i)) 0))))

  (defun x86-cpuid-leaves (states)
    "((leaf sub eax ebx ecx edx)...): the leaves that are not all zeros"
    (let ((rows (x86-cpuid-features states)) (vendor "GenuineIntel") (brand "xspe x86-64 interpreter"))
      (flet ((w (leaf reg) (x86-cpuid-word rows leaf 0 reg)))
        ;; the vendor whose manual this description is read from. The signature is family 6, model 3Ch: Haswell, the first
        ;; with BMI2, MOVBE and LZCNT. One processor, a cache line of 64 bytes
        `((0 0 7 ,(x86-cpuid-text vendor 0) ,(x86-cpuid-text vendor 2) ,(x86-cpuid-text vendor 1))
          (1 0 #x306C3 #x00010800 ,(w 1 2) ,(w 1 3))
          (7 0 0 ,(w 7 1) ,(w 7 2) ,(w 7 3))
          (#x80000000 0 #x80000008 0 0 0)
          ;; bit 29, 64-bit mode: this description is that mode's
          (#x80000001 0 0 0 ,(w #x80000001 2) ,(logior (ash 1 29) (w #x80000001 3)))
          ,@(loop for l below 3
                  collect `(,(+ #x80000002 l) 0 ,@(loop for r below 4 collect (x86-cpuid-text brand (+ (* 4 l) r)))))
          ;; 48 linear address bits
          (#x80000008 0 #x3027 0 0 0))))))

(defmacro define-x86-cpuid (&key (states '(:x87 :sse)))
  "X86-CPUID of a machine whose system keeps the register states STATES for a thread. A leaf above 7 is answered as leaf 7,
   the highest ([SDM] Vol. 2A, CPUID: the data of the highest basic leaf)"
  `(defun x86-cpuid (cpu leaf sub reg)
     (declare (type x86 cpu) (type u64 leaf sub reg) (ignorable cpu))
     (let ((l (if (and (> leaf 7) (or (< leaf #x80000000) (> leaf #x80000008))) 7 leaf)))
       (declare (type u64 l))
       ;; the other leaves here take no notice of a subleaf
       (if (and (= l 7) (/= sub 0))
           0
           (case l
             ,@(loop for (leaf nil . regs) in (x86-cpuid-leaves states)
                     collect `(,leaf (case reg ,@(loop for v in regs for k from 0 collect `(,k ,v)) (otherwise 0))))
             (otherwise 0))))))
