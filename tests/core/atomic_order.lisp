;;;; atomic_order.lisp - DEFISA :keeps + DEFINSN :barrier derivation and alignment-conditioned atomic plans.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors

(in-package :core)

(defun fmt-barrier-list (isa bars)
  (if (null bars)
      "none"
      (format nil "~{~A~^; ~}"
              (loop for (insn fields) in bars
                    for word = (and (= (isa-word-bits (find-isa isa)) 32)
                                    (apply #'isa-encode isa (insn-name insn) fields))
                    collect (if word
                                (format nil "~(~A~)~@[ ~S~]=#x~8,'0X" (insn-name insn) fields word)
                                (format nil "~(~A~)~@[ ~S~]" (insn-name insn) fields))))))

(defun fmt-plan-fast (isa fast)
  (if (null fast)
      "none"
      (let ((bars (getf fast :barriers)))
        (format nil "~(~A ~A~) before=[~A] after=[~A]"
                (getf fast :kind) (insn-name (getf fast :insn))
                (fmt-barrier-list isa (getf bars :before))
                (fmt-barrier-list isa (getf bars :after))))))

(defun fmt-plan-sad (sad)
  (cond
    ((null sad) "none")
    ((eq (getf sad :kind) :hw-unaligned)
     (format nil "~(~A ~A ~A~@[ prefix=~A~]~)"
             (getf sad :kind) (getf sad :op-kind) (insn-name (getf sad :insn))
             (getf (getf sad :spec) :prefix)))
    (t
     (format nil "~(~A ~A~)" (getf sad :kind) (getf sad :reason)))))

(defun show-plan (label isa &rest args)
  (let ((p (apply #'atomic-access-plan isa args)))
    (format t "~A: mode=~(~A~) req=~D~@[ check=~(~S~)~] fast=[~A] sad=[~A]~%"
            label (getf p :mode) (getf p :align-req) (getf p :check)
            (fmt-plan-fast isa (getf p :fast))
            (fmt-plan-sad (getf p :sad)))
    p))

;; 1. Derived barrier covers from DEFISA :keeps + DEFINSN :barrier across host ISAs
(dolist (row '(("x86"     isa.x86::x86     (:acquire :release :acq-rel :seq-cst))
               ("m68020"  isa.m68k::m68020 (:acquire :release :acq-rel :seq-cst))
               ("sparcv9" isa.sparc::sparc (:acquire :release :acq-rel :seq-cst))
               ("ppu"     isa.ppc::ppu     ((:ss) :acquire :release :acq-rel :seq-cst))
               ("a64"     isa.a64::a64     ((:ss) :acquire :release :acq-rel :seq-cst))
               ("rv64"    isa.rv64::rv64   ((:ss) :acquire :release :acq-rel :seq-cst))
               ("r5900"   isa.mips::r5900  (:acquire :release :acq-rel :seq-cst))))
  (let ((lbl (first row)) (isa (second row)) (needs (third row)))
    (format t "barriers ~A (keeps=~(~S~)):~%" lbl (isa-memory-keeps isa))
    (dolist (need needs)
      (format t "  ~(~S~): ~A~%" need (fmt-barrier-list isa (isa-barrier-cover isa need))))))

;; Exact word checks for derived acq-rel barriers used by emitisa.lisp (isa-acq-rel-fence-form)
(let* ((ppc-ar (isa-barrier-cover 'isa.ppc::ppu :acq-rel))
       (ppc-sc (isa-barrier-cover 'isa.ppc::ppu :seq-cst))
       (a64-ar (isa-barrier-cover 'isa.a64::a64 :acq-rel))
       (rv-ar  (isa-barrier-cover 'isa.rv64::rv64 :acq-rel))
       (sp-sc  (isa-barrier-cover 'isa.sparc::sparc :seq-cst))
       (w-lwsync (apply #'isa-encode 'isa.ppc::ppu (insn-name (first (first ppc-ar))) (second (first ppc-ar))))
       (w-sync   (apply #'isa-encode 'isa.ppc::ppu (insn-name (first (first ppc-sc))) (second (first ppc-sc))))
       (w-dmb    (apply #'isa-encode 'isa.a64::a64 (insn-name (first (first a64-ar))) (second (first a64-ar))))
       (w-ftso   (apply #'isa-encode 'isa.rv64::rv64 (insn-name (first (first rv-ar))) (second (first rv-ar))))
       (w-membar (apply #'isa-encode 'isa.sparc::sparc (insn-name (first (first sp-sc))) (second (first sp-sc)))))
  (unless (and (= w-lwsync #x7C2004AC)
               (= w-sync   #x7C0004AC)
               (= w-dmb    #xD5033BBF)
               (= w-ftso   #x8330000F)
               (= w-membar #x8143E002)
               (null (isa-barrier-cover 'isa.x86::x86 :acq-rel))
               (null (isa-barrier-cover 'isa.m68k::m68020 :acq-rel))
               (null (isa-barrier-cover 'isa.sparc::sparc :acq-rel)))
    (error "derived barrier encoding mismatch: lwsync=~X sync=~X dmb=~X ftso=~X membar=~X"
           w-lwsync w-sync w-dmb w-ftso w-membar)))

;; Verify every SPARC v9 MEMBAR mmask encoding ([SPARCv9] A.32: LL=1 SL=2 LS=4 SS=8)
(let ((sp-bars (isa-order-barriers 'isa.sparc::sparc)))
  (dolist (row '(((:sl) #x8143E002)
                 ((:ss) #x8143E008)
                 (:acquire #x8143E005)
                 (:release #x8143E00C)
                 (:acq-rel #x8143E00D)
                 (:seq-cst #x8143E00F)))
    (let* ((cov (order-cover (order-need-mask (first row)) nil sp-bars))
           (w (apply #'isa-encode 'isa.sparc::sparc (insn-name (first (first cov))) (second (first cov)))))
      (unless (= w (second row))
        (error "SPARC membar mismatch for ~S: got #x~8,'0X expected #x~8,'0X" (first row) w (second row)))))
  (format t "sparcv9 membar mmask checks: sl=2 ss=8 acq=5 rel=12 acq-rel=13 seq-cst=15 ok~%"))

;; 2. Verify x86 MOV acquires TSO :acquire/:release purely by derivation from DEFISA :keeps (:ll :ls :ss)
(let* ((ld-spec (insn-atomic (find-insn 'isa.x86::x86 'isa.x86::mov.r32.r/m32)))
       (st-spec (insn-atomic (find-insn 'isa.x86::x86 'isa.x86::mov.r/m32.r32)))
       (ld-eff  (atomic-effective-order 'isa.x86::x86 ld-spec))
       (st-eff  (atomic-effective-order 'isa.x86::x86 st-spec)))
  (unless (and (null (getf ld-spec :order)) (null (getf st-spec :order))
               (eq ld-eff :acquire) (eq st-eff :release))
    (error "x86 MOV TSO order derivation failed: ld=~S/~S st=~S/~S"
           (getf ld-spec :order) ld-eff (getf st-spec :order) st-eff))
  (format t "x86 mov TSO derivation: raw=(~(~S~),~(~S~)) derived=(~(~A~),~(~A~))~%"
          (getf ld-spec :order) (getf st-spec :order) ld-eff st-eff))

;; 3. Statically-aligned atomic plans (compiler knows atomic u32/u64 are naturally aligned)
(show-plan "x86 aligned u32 load acq"  'isa.x86::x86 :op :load  :width 32 :align 4 :order :acquire :features '(:sse :sse2))
(show-plan "x86 aligned u32 store rel" 'isa.x86::x86 :op :store :width 32 :align 4 :order :release :features '(:sse :sse2))
(show-plan "x86 aligned u64 load acq"  'isa.x86::x86 :op :load  :width 64 :align 8 :order :acquire :features '(:sse :sse2))
(show-plan "x86 aligned u64 store rel" 'isa.x86::x86 :op :store :width 64 :align 8 :order :release :features '(:sse :sse2))
(show-plan "x86 aligned u32 load sc"   'isa.x86::x86 :op :load  :width 32 :align 4 :order :seq-cst :features '(:sse :sse2))
(show-plan "x86 aligned u32 store sc"  'isa.x86::x86 :op :store :width 32 :align 4 :order :seq-cst :features '(:sse :sse2))
(show-plan "x86 unknown u8 load acq"   'isa.x86::x86 :op :load  :width 8  :align :unknown :order :acquire :features '(:sse :sse2))

(show-plan "ppc aligned u32 load acq"  'isa.ppc::ppu :op :load  :width 32 :align 4 :order :acquire)
(show-plan "ppc aligned u32 store rel" 'isa.ppc::ppu :op :store :width 32 :align 4 :order :release)
(show-plan "ppc aligned u64 load acq"  'isa.ppc::ppu :op :load  :width 64 :align 8 :order :acquire)
(show-plan "ppc aligned u64 store rel" 'isa.ppc::ppu :op :store :width 64 :align 8 :order :release)
(show-plan "a64 aligned u32 load acq"  'isa.a64::a64 :op :load  :width 32 :align 4 :order :acquire)
(show-plan "a64 aligned u32 store rel" 'isa.a64::a64 :op :store :width 32 :align 4 :order :release)
(show-plan "rv64 aligned u32 load acq" 'isa.rv64::rv64 :op :load  :width 32 :align 4 :order :acquire)
(show-plan "rv64 aligned u32 store rel" 'isa.rv64::rv64 :op :store :width 32 :align 4 :order :release)

;; 4. Alignment-guarded and known-misaligned sad paths
(show-plan "x86 unknown u32 load acq"   'isa.x86::x86 :op :load  :width 32 :align :unknown :order :acquire :features '(:sse :sse2))
(show-plan "x86 ro u32 load acq"        'isa.x86::x86 :op :load  :width 32 :align :unknown :order :acquire :writable nil :features '(:sse :sse2))
(show-plan "x86 unknown u32 store rel"  'isa.x86::x86 :op :store :width 32 :align :unknown :order :release :features '(:sse :sse2))
(show-plan "x86 align4 u64 load acq"    'isa.x86::x86 :op :load  :width 64 :align 4        :order :acquire :features '(:sse :sse2))
(show-plan "x86 misalign u32 load acq"  'isa.x86::x86 :op :load  :width 32 :misaligned t   :order :acquire :features '(:sse :sse2))
(show-plan "x86 unknown u128 load acq"  'isa.x86::x86 :op :load  :width 128 :align :unknown :order :acquire :features '(:sse :sse2 :cx16 :avx))
(show-plan "ppc unknown u32 load acq"   'isa.ppc::ppu :op :load  :width 32 :align :unknown :order :acquire)
(show-plan "ppc misalign u32 store rel" 'isa.ppc::ppu :op :store :width 32 :misaligned t   :order :release)
(show-plan "a64 unknown u32 load acq"   'isa.a64::a64 :op :load  :width 32 :align :unknown :order :acquire)
(show-plan "rv64 unknown u32 load acq"  'isa.rv64::rv64 :op :load :width 32 :align :unknown :order :acquire)

;; 5. order-cover :if-missing nil behavior (e.g. TSO without a StoreLoad barrier instruction)
(multiple-value-bind (c-ar ok-ar) (order-cover (order-need-mask :acq-rel) '(:ll :ls :ss) nil nil)
  (multiple-value-bind (c-sc ok-sc) (order-cover (order-need-mask :seq-cst) '(:ll :ls :ss) nil nil)
    (unless (and (null c-ar) ok-ar (null c-sc) (not ok-sc))
      (error "order-cover if-missing check failed: ar=(~S,~S) sc=(~S,~S)" c-ar ok-ar c-sc ok-sc))
    (format t "tso without sl barrier: acq-rel=covered(~A) seq-cst=covered(~A)~%" ok-ar ok-sc)))

;; 6. Every :barrier fact across all loaded ISAs carries a string :ref citation
(let ((missing 0) (total 0))
  (dolist (isa '(isa.x86::x86 isa.m68k::m68020 isa.sparc::sparc isa.ppc::ppu
                 isa.a64::a64 isa.rv64::rv64 isa.mips::r5900))
    (dolist (insn (isa-insn-list isa))
      (dolist (entry (insn-barriers insn))
        (incf total)
        (unless (stringp (getf (rest entry) :ref))
          (incf missing)
          (format t "missing :ref on barrier ~S/~S~%" isa (insn-name insn))))))
  (unless (and (> total 0) (= missing 0))
    (error "barrier citation check failed: total=~D missing=~D" total missing))
  (format t "cited :barrier facts across 7 ISAs: ~D (~D missing :ref)~%" total missing))
