;;;; a57ordinary.lisp - the A64's float instructions recompiled for x86-64-v3, against the interpreter's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Where the result is ordinary and the inexact flag is set already, each is its operation and one test (src/core/fsticky.lisp), and what
;;;; the test finds, or a clear flag, takes another way: an exact zero's plan, the plan of every case, the interpreter. So
;;;; every program runs with the flag set and with it clear, on pairs or triples of values at every edge that the test has:
;;;; zeros, the least normal and its neighbours, a pair whose product is under it, the greatest number, infinities, NaNs,
;;;; the first integers past the ranges. In each rounding mode, and once with FPCR's FZ and DN; a vector's lanes all of one
;;;; value, and each of another. Printed: the cases, those where another flag than inexact is new, how many instructions the
;;;; interpreter took with the flag set and with it clear (none: a form without a plan would show here), and how many
;;;; cases differ. Then one flag changed by hand, which the comparison must see. No half precision: with no AVX-512 it has no plan.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+ #x40000000 "the code's address, 16 bytes a program")
  (defconstant +values+ 16 "values of an operand")
  (defparameter *programs*
    '(("fadd s" 32 2 (fadd-float :ftype 0 :rm 1 :rn 0 :rd 3))
      ("fadd d" 64 2 (fadd-float :ftype 1 :rm 1 :rn 0 :rd 3))
      ("fsub s" 32 2 (fsub-float :ftype 0 :rm 1 :rn 0 :rd 3))
      ("fmul s" 32 2 (fmul-float :ftype 0 :rm 1 :rn 0 :rd 3))
      ("fmul d" 64 2 (fmul-float :ftype 1 :rm 1 :rn 0 :rd 3))
      ("fnmul s" 32 2 (fnmul-float :ftype 0 :rm 1 :rn 0 :rd 3))
      ("fdiv s" 32 2 (fdiv-float :ftype 0 :rm 1 :rn 0 :rd 3))
      ("fdiv d" 64 2 (fdiv-float :ftype 1 :rm 1 :rn 0 :rd 3))
      ("fsqrt s" 32 1 (fsqrt-float :ftype 0 :rn 0 :rd 3))
      ("fsqrt d" 64 1 (fsqrt-float :ftype 1 :rn 0 :rd 3))
      ("fmadd s" 32 3 (fmadd-float :ftype 0 :rm 1 :ra 2 :rn 0 :rd 3))
      ("fcvt s to d" 32 1 (fcvt-float :ftype 0 :opc 1 :rn 0 :rd 3))
      ("fcvt d to s" 64 1 (fcvt-float :ftype 1 :opc 0 :rn 0 :rd 3))
      ("fcmp s" 32 2 (fcmp-float-reg :ftype 0 :rm 1 :rn 0))
      ("fcmp d" 64 2 (fcmp-float-reg :ftype 1 :rm 1 :rn 0))
      ("fcmpe s zero" 32 1 (fcmpe-float-zero :ftype 0 :rm 0 :rn 0))
      ("fccmp d" 64 2 (fccmp-float :ftype 1 :rm 1 :cond 0 :rn 0 :nzcv 5))
      ("fcmp s twice" 32 2 (fcmp-float-reg :ftype 0 :rm 1 :rn 0) (fcmp-float-reg :ftype 0 :rm 0 :rn 1))
      ("frintm s" 32 1 (frintm-float :ftype 0 :rn 0 :rd 3))
      ("frintx d" 64 1 (frintx-float :ftype 1 :rn 0 :rd 3))
      ("scvtf w to s" 32 1 (scvtf-float-int-32 :ftype 0 :rn 0 :rd 3))
      ("scvtf x to d" 64 1 (scvtf-float-int-64 :ftype 1 :rn 0 :rd 3))
      ("ucvtf x to s" 64 1 (ucvtf-float-int-64 :ftype 0 :rn 0 :rd 3))
      ("fcvtzs s to w" 32 1 (fcvtzs-float-int-32 :ftype 0 :rn 0 :rd 3))
      ("fcvtzs d to w" 64 1 (fcvtzs-float-int-32 :ftype 1 :rn 0 :rd 3))
      ("fcvtzs d to x" 64 1 (fcvtzs-float-int-64 :ftype 1 :rn 0 :rd 3))
      ("fcvtzu s to w" 32 1 (fcvtzu-float-int-32 :ftype 0 :rn 0 :rd 3))
      ("fcvtms d to x" 64 1 (fcvtms-float-64 :ftype 1 :rn 0 :rd 3))
      ("fcvtps s to w" 32 1 (fcvtps-float-32 :ftype 0 :rn 0 :rd 3))
      ("fcvtzs s to s" 32 1 (fcvtzs-advsimd-int :sz 0 :rn 0 :rd 3))
      ("fcvtzs 4s" 32 1 (fcvtzs-advsimd-int-bulk-simd :q 1 :sz 0 :rn 0 :rd 3))
      ("fcvtzu 2s" 32 1 (fcvtzu-advsimd-int-bulk-simd :q 0 :sz 0 :rn 0 :rd 3))
      ("fcvtps 4s" 32 1 (fcvtps-advsimd-bulk-simd :q 1 :sz 0 :rn 0 :rd 3))
      ("fcvtmu 4s" 32 1 (fcvtmu-advsimd-bulk-simd :q 1 :sz 0 :rn 0 :rd 3))
      ("ucvtf 4s" 32 1 (ucvtf-advsimd-int-int-simd :q 1 :sz 0 :rn 0 :rd 3))
      ("fcvtzs 2d" 64 1 (fcvtzs-advsimd-int-bulk-simd :q 1 :sz 1 :rn 0 :rd 3))
      ("fcvtmu 2d" 64 1 (fcvtmu-advsimd-bulk-simd :q 1 :sz 1 :rn 0 :rd 3))
      ("scvtf 2d" 64 1 (scvtf-advsimd-int-int-simd :q 1 :sz 1 :rn 0 :rd 3))
      ("ucvtf 2d" 64 1 (ucvtf-advsimd-int-int-simd :q 1 :sz 1 :rn 0 :rd 3))
      ("fadd 4s" 32 2 (fadd-advsimd :q 1 :sz 0 :rm 1 :rn 0 :rd 3))
      ("fmul 4s" 32 2 (fmul-advsimd-vec :q 1 :sz 0 :rm 1 :rn 0 :rd 3))
      ("fadd 2s" 32 2 (fadd-advsimd :q 0 :sz 0 :rm 1 :rn 0 :rd 3))
      ("fmul 2s" 32 2 (fmul-advsimd-vec :q 0 :sz 0 :rm 1 :rn 0 :rd 3))
      ("fmul 2d" 64 2 (fmul-advsimd-vec :q 1 :sz 1 :rm 1 :rn 0 :rd 3))
      ("fmla 4s" 32 3 (fmla-advsimd-vec :q 1 :sz 0 :rm 1 :rn 0 :rd 3))
      ("fmul, fadd, fcvtzs s" 32 3 (fmul-float :ftype 0 :rm 1 :rn 0 :rd 4) (fadd-float :ftype 0 :rm 2 :rn 4 :rd 3) (fcvtzs-float-int-32 :ftype 0 :rn 3 :rd 3))
      ("fmul, fsub, fcmp d" 64 3 (fmul-float :ftype 1 :rm 1 :rn 0 :rd 4) (fsub-float :ftype 1 :rm 2 :rn 4 :rd 3) (fcmp-float-reg :ftype 1 :rm 3 :rn 4)))
    "each program: its name, a lane's bits, how many operands vary, its instructions with their fields, three at most"))
(defconstant +end+ (+ +org+ #x1000) "in the next page, so in no block of a program")

(defmacro define-programs ()
  (let ((n (length *programs*)))
    `(progn
       (defconstant +programs+ ,n)
       (declaim (type (simple-array u32 (,(* 4 n))) *words*) (type (simple-array u8 (,n)) *lane* *vary* *count*))
       ;; four words a program: its instructions and the branch behind them
       (defparameter *words*
         (make-array ,(* 4 n) :element-type '(unsigned-byte 32)
                              :initial-contents
                              ',(loop for (nil nil nil . insns) in *programs* for i from 0
                                      for words = (loop for (insn . fields) in insns
                                                        collect (apply #'isa-encode 'isa.a64::a64 (intern (symbol-name insn) :isa.a64) fields))
                                      append (append words
                                                     (list (isa-encode 'isa.a64::a64 'isa.a64::b-uncond
                                                                       :imm26 (ash (- #x1000 (+ (* 16 i) (* 4 (length words)))) -2)))
                                                     (make-list (- 3 (length words)) :initial-element 0)))))
       (defparameter *lane* (make-array ,n :element-type '(unsigned-byte 8) :initial-contents ',(mapcar #'second *programs*)))
       (defparameter *vary* (make-array ,n :element-type '(unsigned-byte 8) :initial-contents ',(mapcar #'third *programs*)))
       (defparameter *count* (make-array ,n :element-type '(unsigned-byte 8)
                                            :initial-contents ',(mapcar (lambda (p) (length (cdddr p))) *programs*)))
       (defun say-program (i)
         (declare (type u32 i))
         (case i ,@(loop for p in *programs* for i from 0 collect `(,i (host-write-string ,(first p)))) (t nil))
         nil))))
(define-programs)

;; 2^-80 times itself is under the least single's last bit, 2^-550 the same for a double; the last two are 2^31 and the first
;; number under -2^31, for a double 2^63 and the first under -2^63
(declaim (type (simple-array u64 (16)) *singles* *doubles*))
(defparameter *singles*
  (make-array 16 :element-type '(unsigned-byte 64)
                 :initial-contents '(0 #x80000000 #x00800000 #x80800000 1 #x007FFFFF #x3F800000 #xBF7FFFFF #x17800000 #x3FC00000
                                     #x7F800000 #x7FC00001 #xFF800001 #x7F7FFFFF #x4F000000 #xCF000001)))
(defparameter *doubles*
  (make-array 16 :element-type '(unsigned-byte 64)
                 :initial-contents '(0 #x8000000000000000 #x0010000000000000 #x8010000000000000 1 #x000FFFFFFFFFFFFF
                                     #x3FF0000000000000 #xBFEFFFFFFFFFFFFF #x1D90000000000000 #x3FF8000000000000
                                     #x7FF0000000000000 #x7FF8000000000001 #xFFF0000000000001 #x7FEFFFFFFFFFFFFF
                                     #x43E0000000000000 #xC3E0000000000001)))

(declaim (type isa.a64::a64 *a* *b*))
(defvar *a* (isa.a64::make-a64))
(defvar *b* (isa.a64::make-a64))

(defun operand (bits k each)
  "the register of the value K: the lowest lane of BITS has the K-th, the others too or, EACH 1, another each"
  (declare (type u8 bits each) (type u32 k))
  (let ((v 0))
    (declare (type (unsigned-byte 128) v))
    (if (= bits 32)
        (dotimes (j 4) (setq v (logior v (ash (aref *singles* (mod (+ k (* 5 j each)) +values+)) (* 32 j)))))
        (dotimes (j 2) (setq v (logior v (ash (aref *doubles* (mod (+ k (* 7 j each)) +values+)) (* 64 j))))))
    v))

(defun init (cpu)
  "CPU at EL1 with its MMU off"
  (declare (type isa.a64::a64 cpu))
  (setf (isa.a64::a64-mpidr cpu) #x80000000 (isa.a64::a64-rvbar cpu) +org+)
  (isa.a64::a64-reset cpu)
  (setf (aref (isa.a64::a64-sr cpu) isa.a64::+sr-scr-el3+) #x401
        (aref (isa.a64::a64-sr cpu) isa.a64::+sr-hcr-el2+) (ash 1 31)
        (aref (isa.a64::a64-sr cpu) isa.a64::+sr-cpacr-el1+) (ash 3 20))
  (isa.a64::a64-set-pstate cpu #x3C5)   ; EL1h, interrupts masked
  (isa.a64::a64-tlb-flush cpu)
  nil)

(defun begin (cpu i fpcr fpsr va vb vc)
  "CPU at the program I with its operands, the first in X0 too, the third in the result's register too (FMLA adds to it)"
  (declare (type isa.a64::a64 cpu) (type u32 i fpcr fpsr) (type (unsigned-byte 128) va vb vc))
  (setf (isa.a64::a64-pc cpu) (+ +org+ (* 16 i)) (isa.a64::a64-npc cpu) (+ +org+ (* 16 i))
        (isa.a64::a64-fpcr cpu) fpcr (isa.a64::a64-fpsr cpu) fpsr
        (aref (isa.a64::a64-x cpu) 0) (ldb (byte 64 0) va) (aref (isa.a64::a64-x cpu) 3) 0
        (aref (isa.a64::a64-v cpu) 0) va (aref (isa.a64::a64-v cpu) 1) vb
        (aref (isa.a64::a64-v cpu) 2) vc (aref (isa.a64::a64-v cpu) 3) vc (aref (isa.a64::a64-v cpu) 4) 0)
  nil)

(defun same-p ()
  (and (= (isa.a64::a64-pc *a*) (isa.a64::a64-pc *b*)) (= (isa.a64::a64-fpsr *a*) (isa.a64::a64-fpsr *b*))
       (= (isa.a64::a64-nzcv *a*) (isa.a64::a64-nzcv *b*)) (= (aref (isa.a64::a64-x *a*) 3) (aref (isa.a64::a64-x *b*) 3))
       (= (aref (isa.a64::a64-v *a*) 3) (aref (isa.a64::a64-v *b*) 3)) (= (aref (isa.a64::a64-v *a*) 4) (aref (isa.a64::a64-v *b*) 4))))

(declaim (type u32 *cases* *raised* *bad*))
(defparameter *cases* 0)
(defparameter *raised* 0)
(defparameter *bad* 0)

(defun run-case (i fpcr fpsr each a b c)
  "the program I on the values A, B, C, interpreted and recompiled, counted"
  (declare (type u32 i fpcr fpsr a b c) (type u8 each))
  (let* ((bits (aref *lane* i)) (n (+ (aref *count* i) 1)) (va (operand bits a each)) (vb (operand bits b each)) (vc (operand bits c each)))
    (declare (type u8 bits) (type u32 n) (type (unsigned-byte 128) va vb vc))
    (begin *a* i fpcr fpsr va vb vc)
    (begin *b* i fpcr fpsr va vb vc)
    (dotimes (k n) (isa.a64::a64-step *a*))
    (rec-run *b* +end+ n)
    (setq *cases* (+ *cases* 1))
    (when (/= (logand (isa.a64::a64-fpsr *a*) #x8F) 0) (setq *raised* (+ *raised* 1)))
    (unless (same-p)
      (when (= *bad* 0)
        (say-program i) (host-write-string " fpcr ") (host-write-hex fpcr 8) (host-write-string " fpsr ") (host-write-hex fpsr 8)
        (host-write-string " values ") (host-write-udec a) (host-write-string " ") (host-write-udec b) (host-write-string " ") (host-write-udec c)
        (host-write-string ": fpsr ") (host-write-hex (isa.a64::a64-fpsr *a*) 8) (host-write-string "/") (host-write-hex (isa.a64::a64-fpsr *b*) 8)
        (host-write-string " nzcv ") (host-write-hex (isa.a64::a64-nzcv *a*) 1) (host-write-string "/") (host-write-hex (isa.a64::a64-nzcv *b*) 1)
        (host-write-string " x3 ") (host-write-hex (aref (isa.a64::a64-x *a*) 3) 16)
        (host-write-string "/") (host-write-hex (aref (isa.a64::a64-x *b*) 3) 16)
        (host-write-string " v3 ") (host-write-hex (ldb (byte 64 0) (aref (isa.a64::a64-v *a*) 3)) 16)
        (host-write-string "/") (host-write-hex (ldb (byte 64 0) (aref (isa.a64::a64-v *b*) 3)) 16)
        (host-newline))
      (setq *bad* (+ *bad* 1))))
  nil)

(defun run-all (i fpsr)
  "the program I from FPSR on every value -> how many instructions the interpreter took"
  (declare (type u32 i fpsr))
  (let ((left0 *rec-fallback*))
    (declare (type u64 left0))
    ;; FPCR's RMode in bits 22-23: to nearest, up, down, toward zero; then FZ and DN
    (dotimes (m 5)
      (dotimes (each 2)
        (dotimes (a +values+)
          (dotimes (b (if (>= (aref *vary* i) 2) +values+ 1))
            (dotimes (c (if (= (aref *vary* i) 3) +values+ 1))
              (run-case i (if (= m 4) (ash 3 24) (ash m 22)) fpsr each a b c))))))
    (- *rec-fallback* left0)))

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (dotimes (i (* 4 +programs+)) (wmem-write 32 (+ +org+ (* 4 i)) (aref *words* i) :le))
  (init *a*)
  (init *b*)
  (let ((all 0))
    (declare (type u32 all))
    (dotimes (i +programs+)
      (setq *cases* 0 *raised* 0 *bad* 0)
      (let* ((set (run-all i #x10)) (clear (run-all i 0)))
        (declare (type u64 set clear))
        (say-program i) (host-write-string ": cases ") (host-write-udec *cases*)
        (host-write-string ", another flag ") (host-write-udec *raised*)
        (host-write-string ", interpreted ") (host-write-udec set)
        (host-write-string " and ") (host-write-udec clear)
        (host-write-string ", differ ") (host-write-udec *bad*)
        (host-newline)
        (setq all (+ all *bad*))))
    (setf (isa.a64::a64-fpsr *b*) (logxor (isa.a64::a64-fpsr *b*) 8))
    (host-write-string (if (same-p) "a changed flag: NOT SEEN" "a changed flag: seen")) (host-newline)
    (host-write-string (if (= all 0) "all the same" "SOME DIFFER")) (host-newline))
  0)
