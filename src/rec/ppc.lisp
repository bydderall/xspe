;;;; ppc.lisp - the PowerPC's blocks on every host: the PPU as a guest, its steps, and what runs the PS3's blocks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4379): a processor's glue to its recompiler. Wanted: one form, as DEFINE-REC-M68K-MACHINE is.
;;;;
;;;; The PS3's HLE and MLE run their blocks from the scheduler's step (DEFINE-PPC-SCHED-STEP), its LLE through
;;;; HW-CPU-BLOCK (DEFINE-HW-BLOCK). The GameCube's and the Wii's half of it is a declaration (gc.lisp), and the
;;;; guest is made there, after it.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.ppc :rec))

;; (rec-gc name): the symbol NAME of the GameCube's machine (src/sys/gc) in a build of it, else nil;
;; (rec-hw name): the symbol NAME of the PS3 LLE hardware (src/sys/ps3/hw) in a build of it, else nil
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-gc (name) (and (find-package :sys.gc) (find-symbol name :sys.gc)))
  (defun rec-wiiu (name) (and (find-package :sys.wiiu) (find-symbol name :sys.wiiu)))
  (defun rec-x360 (name) (and (find-package :sys.x360) (find-symbol name :sys.x360)))
  (defun rec-ppc-declared-p () (or (rec-gc "GC-STEPS") (rec-wiiu "WIIU-STEPS")))
  (defun rec-hw (name) (and (find-package :sys.ps3.hw) (find-symbol name :sys.ps3.hw))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-gc-pipe ()
    "the GameCube's bus map's line with :append: (EA SIZE ORDER BUF COUNT OPEN), EA its address in the last, uncached,
     view of MEM1's DBATs; nil where the map has none or the build is of another machine. A build of another machine
     need not have FIND-BUSMAP to name, so it is looked for here; the GameCube's and the Wii's must"
    (let ((find (find-symbol "FIND-BUSMAP" :core)) (gc (rec-gc "GC")))
      (when gc
        (unless (and find (fboundp find))
          (error "REC-GC-PIPE: this build has the GameCube's bus map but no CORE::FIND-BUSMAP (src/core/busmap.lisp)"))
        (destructuring-bind (name options lines) (funcall find gc)
          (declare (ignore name))
          (let ((line (find-if (lambda (l) (getf (cdddr l) :append)) lines)))
            (when line
              (list* (+ (car (last (getf (rec-code-watch-of :sys.gc "rec-gc-pipe") :views))) (second line))
                     (third line) (getf options :order) (getf (cdddr line) :append)))))))))

;; the PS3 LLE's hooks in an interpreted instruction of a block: its block's instructions before it passed, and after
;; it whether the block must be left; elsewhere nothing
(defmacro ppu-step-before (cpu)
  (when (rec-hw "HW-CPU-BLOCK") `(rec-hw-before ,cpu pos)))
(defmacro ppu-step-leave-p (cpu fn)
  (cond ((rec-hw "HW-CPU-BLOCK")
         (if (let ((insn (find fn (isa-insn-list 'ppu) :key #'insn-fn)))
               ;; sync only orders memory accesses (no guest register, MSR, MMU, or MMIO change); icbi only fences
               ;; and marks a written code line via hw-code-stored (saving/restoring fault slots), so if it hits
               ;; translated code *hw-code-dirty* leaves the block below and otherwise nothing changed
               (or (rec-only-memory-p insn 'ppu '(fpr vr) :stores t)
                   (member (symbol-name (insn-name insn)) '("SYNC" "ICBI") :test #'string=)))
             `(or (/= ,(rec-hw "*HW-MMIO-WRITTEN*") 0)
                  (/= ,(rec-hw "*HW-CODE-DIRTY*") 0))
             t))
        ;; Xbox 360 HLE: hletrap/sc may set *x360-stop* or *frame-done* (VdSwap/exit), so leave the block
        ((and (rec-x360 "X360-STEPS")
              (let ((insn (find fn (isa-insn-list 'ppu) :key #'insn-fn)))
                (and insn (ppu-hook-p insn))))
         t)
        ;; the PS3's HLE and MLE: icbi on a line that blocks hold leaves its block, and they are dropped before
        ;; the next run
        ((eq fn (insn-fn (find-insn 'ppu 'isa.ppc::icbi))) '(/= (isa.ppc::ppu-code-gone cpu) 0))
        (t nil)))

(defmacro rec-code-read (addr)
  "the instruction word at guest address ADDR: guest memory's, or the bus-based machine's code reader"
  (cond ((rec-hw "HW-CODE-READ") `(,(rec-hw "HW-CODE-READ") ,addr))
        (t `(mem-read 32 ,addr))))

;; on PS3 LLE a block ends at a 4 KiB page boundary so every instruction in a block shares one physical page
(defmacro define-hw-stop ()
  (when (rec-hw "HW-CPU-BLOCK")
    '(defun rec-stop-p (a) (declare (type u64 a)) (= (logand a #xFFF) 0))))
(define-hw-stop)

;;; ---- the PPU as a guest, on every host ------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ppu-calls-p (insn fns)
    "does INSN's canonical body contain a call to one of FNS?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((member (car x) '(let let*))
                      (or (some (lambda (b) (and (consp b) (walk (second b)))) (second x))
                          (some #'walk (cddr x))))
                     ((and (symbolp (car x)) (member (car x) fns :test #'eq)) t)
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun ppu-raises-kind-p (insn kind)
    "does INSN's canonical body contain (RAISE KIND)? Walks DAGs with an EQ visited table."
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) nil)
                       ((gethash x seen) nil)
                       (t (setf (gethash x seen) t)
                          (if (and (symbolp (car x)) (string= (symbol-name (car x)) "RAISE")
                                   (eq (second x) kind))
                              t
                              (or (walk (car x)) (walk (cdr x))))))))
        (walk (isel::insn-canon insn)))))

  (defun ppu-writes-place-p (insn accessor)
    "does INSN's canonical body contain a SETF to a place headed by ACCESSOR?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((eq (car x) 'setf)
                      (loop for (p v) on (cdr x) by #'cddr
                            thereis (or (and (consp p) (eq (car p) accessor))
                                        (walk p)
                                        (walk v))))
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun ppu-hook-p (insn)
    "does INSN call the HLE's hooks (sc, an HLE thunk)? Those come only first
     in a block: a run loop that dispatches them itself (the loader's) then
     sees each one before it runs a block"
    (let ((hooks (remove nil (list (find-symbol "LV2-SYSCALL" :isa.ppc)
                                   (find-symbol "HLE-TRAP" :isa.ppc)))))
      (and hooks (ppu-calls-p insn hooks))))

  (defun rec-gc-msr-native-p ()
    "true when GameCube/Wii native mfmsr/mtmsr emission is active"
    (and (rec-gc "GC-STEPS") (fboundp 'rec-emit-window-access) (not (rec-i386-p))
         (find 'isa.ppc::mfmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
         (find 'isa.ppc::mtmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
         t))

  (defun ppu-writes-msr-p (insn)
    "does INSN write the MSR (mtmsr, mtmsrd, the returns from an interrupt)?"
    (ppu-writes-place-p insn 'ppu-msr))

  (defun ppu-ends-block-p (insn)
    "does INSN (may) change the flow of control: write npc, or call the HLE?
     Ending blocks there only avoids translating dead code: any instruction
     that branches leaves the block at run time. On GameCube and PS3 LLE one
     that writes the MSR (mtmsr, mtmsrd) ends it for a reason of its own: the
     run loop has to see the interrupt it enabled and the fetch translation it
     turned on or off before the next instruction, and MSR is a declared
     register, so a plan may come to run it as native code, which leaves no
     block; its exit has no link either (REC-PPU-GUEST's :no-chain-p).
     On GameCube/Wii with native MSR emission, mtmsr stays inside the block on
     its fast path (PR=0, only EE/RI changed, no IRQ pending when EE=1) and
     exits via its fallback entry on any mode/translation change or pending IRQ."
    (and (or (ppu-hook-p insn)
             (and (or (rec-ppc-declared-p) (rec-hw "HW-CPU-BLOCK")
                      (isa.ppc::ppu-model-has :oea) (isa.ppc::ppu-model-has :oea64))
                  (ppu-writes-msr-p insn)
                  (not (and (rec-gc-msr-native-p) (eq (insn-name insn) 'isa.ppc::mtmsr))))
             (ppu-writes-place-p insn 'ppu-npc))
         t)))

(defmacro ppu-step-body (fn)
  "one PPU instruction (its function FN) as ppu-step runs it, the decoding done: true when the block must be left. On
   machines using DEFINE-REC-MACHINE (gc.lisp, wiiu.lisp) as the machine declares (REC-STEP-BODY)"
  (if (rec-ppc-declared-p)
      `(rec-step-body (rec-insn-step ppu ,fn) ,fn)
      `(rec-step-body-of ppu ,fn :before (ppu-step-before cpu) :leave (ppu-step-leave-p cpu ,fn))))

;; the word at a pc, and the interpreter for one instruction, called from recompiled code: one step at (ppu-pc cpu); true
;; when the block must be left (an exception, or the instruction went elsewhere than the next one). INSN is the word at
;; pc, decoded already.
(defmacro define-ppu-step ()
  (unless (rec-ppc-declared-p)
    `(progn
       (defun rec-fetch (addr)
         "the instruction word at ADDR"
         (declare (type u64 addr))
         (rec-code-read addr))
       (define-rec-step-entry ppu ppu-step :step-pos ,(and (rec-hw "HW-CPU-BLOCK") t)))))

(define-ppu-step)

(defmacro define-hw-mem-emitter ()
  "the PS3 LLE's accesses of XDR RAM, native behind a look into the state's TLB"
  (when (rec-hw "HW-CPU-BLOCK")
    `(progn
       (defhost host-rec-lines-at ((lines (simple-array u8 (#x100000)))) u64
         (declare (ignore lines))
         0)
       (define-rec-access-emitter (rec-hw-mem at i insn step-addr) ppu
           (:decode ppu-decode :without (:count) :when (rec-emit-tlb-mem-p) :temps 5)
         ;; the host's own order is little-endian: it swaps what the access does not
         (rec-emit-tlb-mem at i insn step-addr store width signed (if (or (= swap 1) (= width 8)) 0 1) update base-zero
                           base index indexed disp value
                           (slot-offset isa.ppc::ppu isa.ppc::msr)
                           (slot-offset isa.ppc::ppu isa.ppc::tlb-ea)
                           (slot-offset isa.ppc::ppu isa.ppc::tlb-pa)
                           #x10000000
                           (host-rec-lines-at ,(rec-hw "*HW-CODE-LINES*")))))))

(define-hw-mem-emitter)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-gc-host-op-units (kind)
    "Millicycle price of scalar host operation KIND (:alu :shift :load :store :branch) derived from
     the build's CPU cost model *COST-CPU* (falling back to GENERIC-CPU), matching COST-UNITS."
    (let* ((m (find-cost-model (or *cost-cpu* 'generic-cpu)))
           (classes (if (eq kind :branch) '(:branch :br) (list kind)))
           (entry (or (some (lambda (c) (cost-class-entry m c :x)) classes)
                      (cost-class-entry 'generic-cpu kind :x))))
      (or (cost-units entry)
          (error "rec-gc-host-op-units: cost model ~S lacks class ~S" (costm-name m) kind)))))

(defmacro define-gc-mem-emitter ()
  "OEA-32 native integer, FPR, paired-single, and SPR emitters for GameCube/Wii and Wii U. Misses use the bus."
  (when (and (or (rec-gc "GC-STEPS") (rec-wiiu "WIIU-STEPS"))
             (fboundp 'rec-emit-window-access) (not (rec-i386-p)))
    (let* ((gc-p (not (null (rec-gc "GC-STEPS"))))
           (wiiu-p (not (null (rec-wiiu "WIIU-STEPS"))))
           (lines (if gc-p (rec-gc "*CODE-LINES*") (rec-wiiu "*CODE-LINES*")))
           (gx (and gc-p (rec-gc "*GX*")))
           (mem1 (and gc-p (rec-gc "+MEM1-SIZE+")))
           (wii (and gc-p (= (symbol-value (rec-gc "+GC-WII+")) 1)))
           (mem2 (and gc-p (rec-gc "+MEM2-BASE+")))
           (npages (and gc-p (symbol-value (find-symbol "+HOST-PAGES+" :isa.gx))))
           (pipe (and gc-p (rec-gc-pipe)))
           (burst (and pipe (symbol-value (rec-gc "+WGP-BURST+"))))
           (gx-pages (and gc-p (find-symbol "FL-HOST-PAGES" :isa.gx)))
           (gx-shift (and gc-p (symbol-value (find-symbol "+HOST-SHIFT+" :isa.gx))))
           (irq-pending (and gc-p (rec-gc "*IRQ-PENDING*")))
           (w-mem2 (and wiiu-p (rec-wiiu "+MEM2-BASE+")))
           (w-size2 (and wiiu-p (rec-wiiu "+MEM2-SIZE+")))
           (w-cw (and wiiu-p (rec-wiiu "+CODE-WATCH-BYTES+")))
           (w-ov (and wiiu-p (rec-wiiu "+OVERLAY-BASE+")))
           (w-ov-sz (and wiiu-p (rec-wiiu "+OVERLAY-SIZE+")))
           (w-ov-ident (and wiiu-p (= (symbol-value w-ov) (symbol-value (rec-wiiu "+OVERLAY-RAM+")))))
           (dr-mask (ash 1 isa.ppc::+msr-dr+))
           (mfmsr-i (find 'isa.ppc::mfmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
           (mtmsr-i (find 'isa.ppc::mtmsr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
           (mtspr-i (find 'isa.ppc::mtspr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
           (mfspr-i (find 'isa.ppc::mfspr (isa-insn-list 'isa.ppc::ppu) :key #'insn-name))
           (oea-p (isa.ppc::ppu-model-has :oea))
           (ps1-p (isa.ppc::ppu-model-has :paired-singles))
           (heat-p (rec-heat-p))
           (host-be (eq (rec-host-key) :ppc))
           (c-alu (and heat-p (rec-gc-host-op-units :alu)))
           (c-shift (and heat-p (rec-gc-host-op-units :shift)))
           (c-load (and heat-p (rec-gc-host-op-units :load)))
           (c-store (and heat-p (rec-gc-host-op-units :store)))
           (c-branch (and heat-p (rec-gc-host-op-units :branch)))
           (c-bswap16 (and heat-p (cond
                                    (host-be 0)
                                    ((member (rec-host-key) '(:x86-64 :i386)) c-shift)
                                    (t c-alu))))
           (c-bswap32 (and heat-p (if host-be 0 c-alu)))
           (c-range (and heat-p (+ (* 3 c-alu) c-branch)))
           (c-cross (and heat-p (+ (* 2 c-alu) c-branch)))
           (c-mark (and heat-p (+ (* 2 c-alu) c-shift c-load c-branch)))
           ;; the singles' moves are the host's plans of what the manual writes: (definition temps vtemps cost)
           (moves (let ((miss (+ (rec-gc-host-op-units :alu) (rec-gc-host-op-units :branch))))
                    (loop for (fn form) in `((rec-gc-widen (isa.ppc::single->double (wrap 32 x)))
                                             (rec-gc-narrow (isa.ppc::double->single-store x))
                                             ,@(and ps1-p '((rec-gc-narrow-flush (isa.ppc::single-ftz x)))))
                          collect (multiple-value-list (gen-moved-number-emitter fn 'isa.ppc::ppu form miss (if ps1-p 5 4))))))
           (move-temps (reduce #'max moves :key #'second)) (move-vtemps (reduce #'max moves :key #'third))
           (c-widen (fourth (first moves))) (c-narrow (fourth (second moves))) (c-flush (fourth (third moves)))
          (fpr-cases
            (loop for spec in '((isa.ppc::lfs    0 32 1 0 0 1)
                                (isa.ppc::lfsu   0 32 1 0 1 0)
                                (isa.ppc::lfsx   0 32 1 1 0 1)
                                (isa.ppc::lfsux  0 32 1 1 1 0)
                                (isa.ppc::lfd    0 64 0 0 0 1)
                                (isa.ppc::lfdu   0 64 0 0 1 0)
                                (isa.ppc::lfdx   0 64 0 1 0 1)
                                (isa.ppc::lfdux  0 64 0 1 1 0)
                                (isa.ppc::stfs   1 32 1 0 0 1)
                                (isa.ppc::stfsu  1 32 1 0 1 0)
                                (isa.ppc::stfsx  1 32 1 1 0 1)
                                (isa.ppc::stfsux 1 32 1 1 1 0)
                                (isa.ppc::stfd   1 64 0 0 0 1)
                                (isa.ppc::stfdu  1 64 0 0 1 0)
                                (isa.ppc::stfdx  1 64 0 1 0 1)
                                (isa.ppc::stfdux 1 64 0 1 1 0)
                                (isa.ppc::stfiwx 1 32 2 1 0 1))
                  for insn = (find (first spec) (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
                  when insn
                    collect (let* ((fs (insn-fields insn))
                                   (vf (or (assoc 'isa.ppc::frt fs) (assoc 'isa.ppc::frs fs)))
                                   (bf (assoc 'isa.ppc::ra fs))
                                   (ifld (assoc 'isa.ppc::rb fs))
                                   (dfld (assoc 'isa.ppc::d fs)))
                              `((,(insn-index insn))
                                (setq store ,(second spec) width ,(third spec) kind ,(fourth spec)
                                      indexed ,(fifth spec) update ,(sixth spec) base-zero ,(seventh spec)
                                      value (ldb (byte ,(third vf) ,(second vf)) insn)
                                      base (ldb (byte ,(third bf) ,(second bf)) insn)
                                      index ,(if ifld `(ldb (byte ,(third ifld) ,(second ifld)) insn) 0)
                                      disp ,(if dfld
                                                `(wrap 32 (sext 16 (ldb (byte ,(third dfld) ,(second dfld)) insn)))
                                                0))))))
          (psq-cases
            (when (and oea-p ps1-p)
              (loop for spec in '((isa.ppc::psq_l    0 0 0 1)
                                  (isa.ppc::psq_lu   0 0 1 0)
                                  (isa.ppc::psq_lx   0 1 0 1)
                                  (isa.ppc::psq_lux  0 1 1 0)
                                  (isa.ppc::psq_st   1 0 0 1)
                                  (isa.ppc::psq_stu  1 0 1 0)
                                  (isa.ppc::psq_stx  1 1 0 1)
                                  (isa.ppc::psq_stux 1 1 1 0))
                    for insn = (find (first spec) (isa-insn-list 'isa.ppc::ppu) :key #'insn-name)
                    when insn
                      collect (let* ((fs (insn-fields insn))
                                     (vf (assoc 'isa.ppc::frt fs))
                                     (bf (assoc 'isa.ppc::ra fs))
                                     (ifld (assoc 'isa.ppc::rb fs))
                                     (dfld (assoc 'isa.ppc::d fs))
                                     (wfld (assoc 'isa.ppc::w fs))
                                     (gfld (assoc 'isa.ppc::i fs)))
                                `((,(insn-index insn))
                                  (setq valid 1 store ,(second spec) indexed ,(third spec)
                                        update ,(fourth spec) base-zero ,(fifth spec)
                                        value (ldb (byte ,(third vf) ,(second vf)) insn)
                                        base (ldb (byte ,(third bf) ,(second bf)) insn)
                                        index ,(if ifld `(ldb (byte ,(third ifld) ,(second ifld)) insn) 0)
                                        disp ,(if dfld
                                                  `(wrap 32 (sext 12 (ldb (byte ,(third dfld) ,(second dfld)) insn)))
                                                  0)
                                        w (ldb (byte ,(third wfld) ,(second wfld)) insn)
                                        gqr-idx (ldb (byte ,(third gfld) ,(second gfld)) insn))))))))
      `(progn
         (define-rec-lines-at ,(if gc-p :sys.gc :sys.wiiu))
         ,@(when gc-p
             `((defhost host-lcode-bytes-at ((b (simple-array u8 (,npages)))) u64
                 (declare (ignore b))
                 0)))
         ,@(when (and mfmsr-i mtmsr-i irq-pending)
             '((defhost host-rec-also-lines-at ((lines (simple-array u8 (1)))) u64
                 (declare (ignore lines))
                 0)))
         ,@(when wii '((declaim (type u32 *rec-gc-mem2-size*)) (defparameter *rec-gc-mem2-size* 0)))
         ,@(when pipe
             `((declaim (type u8 *rec-gc-wgp*)) (defparameter *rec-gc-wgp* 0)
               (defhost host-wgp-buf-at ((b (simple-array u8 (,burst)))) u64
                 (declare (ignore b))
                 0)
               (defhost host-wgp-cell-at ((b (simple-array u8 (1)))) u64
                 (declare (ignore b))
                 0)))
         (defun rec-gc-input (dst g)
           "Copy a guest register without allocating another temporary or clobbering its alias."
           (declare (type u8 dst g))
           (let ((r (aref *rec-alias* g)))
             (declare (type u8 r))
             (if (= r +no-reg+) (rec-load-gpr dst g) (rec-mov-u32 dst r))))
         (defun rec-gc-ea (ea t1 base-zero base indexed index disp update)
           "Compute 32-bit effective address in EA from BASE/INDEX/DISP."
           (declare (type u8 ea t1 base-zero base indexed index update) (type u32 disp))
           (cond ((and (= base-zero 1) (= base 0))
                  (if (= indexed 1) (rec-gc-input ea index) (rec-mov-imm ea disp)))
                 (t
                  (rec-gc-input ea base)
                  (cond ((= indexed 1)
                         (rec-gc-input t1 index)
                         (rec-emit-add-reg3 ea ea t1 32))
                        ((/= disp 0) (rec-emit-stack-add ea disp)))))
           (when (= update 1) (rec-mov-u32 ea ea))
           nil)
         ,@(when heat-p
             `((defun rec-gc-heat-set (cost)
                 "Record derived fast-path host COST (millicycles) for the current custom-emitted instruction."
                 (declare (type u32 cost))
                 (setq *rec-heat-price* (+ 1 (min #xFFFFFFFE cost)))
                 nil)
               (defun rec-gc-heat-input (g)
                 (declare (type u8 g))
                 (if (= (aref *rec-alias* g) +no-reg+) ,c-load ,c-alu))
               (defun rec-gc-heat-gpr-out (g)
                 (declare (type u8 g))
                 (if (= (aref *rec-alias* g) +no-reg+) ,c-store ,c-alu))
               (defun rec-gc-heat-ea (base-zero base indexed index disp update)
                 (declare (type u8 base-zero base indexed index update) (type u32 disp))
                 (wrap 32
                   (cond ((and (= base-zero 1) (= base 0))
                          (if (= indexed 1) (rec-gc-heat-input index) ,c-alu))
                         (t
                          (+ (rec-gc-heat-input base)
                             (cond ((= indexed 1) (+ (rec-gc-heat-input index) ,c-alu))
                                   ((/= disp 0) ,c-alu)
                                   (t 0))
                             (if (= update 1) ,c-alu 0))))))
               (defun rec-gc-heat-mark-span (bytes shift pre-marked)
                 (declare (type u32 bytes shift pre-marked))
                 (let ((n (if (or (<= bytes 1) (and (> pre-marked 0) (<= bytes pre-marked)))
                              1
                              (wrap 32 (+ 2 (floor (- bytes 2) (ash 1 shift)))))))
                   (declare (type u32 n))
                   (wrap 32 (* n ,c-mark))))
               (defun rec-gc-heat-guard (store bytes check-pre)
                 (declare (type u8 store check-pre) (type u32 bytes) (ignorable store bytes check-pre))
                 (wrap 32
                   (+ ,(if wiiu-p `(if (= check-pre 1) ,(+ c-load c-alu c-branch) 0) 0)
                      ,c-range
                      ,(if gc-p `(if (and (> bytes 1) (<= bytes 8)) ,c-cross 0) 0)
                      ,(if gc-p
                           `(+ (rec-gc-heat-mark-span bytes ,gx-shift 8)
                               (if (= store 1) (rec-gc-heat-mark-span bytes 8 8) 0))
                           0))))
               (defun rec-gc-heat-window (store width big)
                 (declare (type u8 store big) (type u32 width))
                 (wrap 32
                   (+ (if (= store 1) ,c-store ,c-load)
                      (if (and (= big 1) (> width 8))
                          (if (= width 16) ,c-bswap16 ,c-bswap32)
                          0))))))
         ,(if gc-p
              `(define-rec-mem-guard rec-gc-guard
                 (:row :mem1
                       :mask #xBFFFFFFF :base #x80000000 :size ,mem1 :pa :offset
                       :cross (:load #x1000 :store #x100)
                       :marks ((:table (host-lcode-bytes-at (,gx-pages ,gx)) :base 0 :shift ,gx-shift :pre-marked 8)
                               (:table (host-rec-lines-at ,lines) :base 0 :shift 8 :stores-only t :single-grain-max 8)))
                 ,@(when wii
                     `((:row :mem2
                             :when (> *rec-gc-mem2-size* 0)
                             :mask #xBFFFFFFF :base (+ #x80000000 ,mem2) :size *rec-gc-mem2-size* :pa :keep
                             :cross (:load #x1000 :store #x100)
                             :marks ((:table (host-lcode-bytes-at (,gx-pages ,gx))
                                      :base (- ,mem2 ,mem1) :shift ,gx-shift :pre-marked 8)))))
                 ,@(when pipe
                     (destructuring-bind (ea size order buf count open) pipe
                       `((:row :pipe
                               :append t :when (= *rec-gc-wgp* 1)
                               :mask #xFFFFFFFF :base ,ea :size ,size
                               :buf (host-wgp-buf-at ,buf) :count (host-wgp-cell-at ,count)
                               :open (host-wgp-cell-at ,open)
                               :cap ,burst :big ,(if (eq order :be) 1 0))))))
              `(define-rec-mem-guard rec-gc-guard
                 (:pre (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                       (rec-guard-miss (rec-emit-test-u32-nz t1 ,dr-mask)))
                 (:init-pa :ea)
                 (:row :mem2 :mask #xFFFFFFFF :base ,w-mem2 :size ,w-size2 :pa :keep)
                 (:row :code-ram
                       :mask #xFFFFFFFF :base 0 :size ,w-cw :pa :keep
                       :cross (:store #x100)
                       :marks ((:table (host-rec-lines-at ,lines) :base 0 :shift 8 :stores-only t :single-grain-max 8)))
                 ,@(when w-ov-ident
                     `((:row :overlay :mask #xFFFFFFFF :base ,w-ov :size ,w-ov-sz :pa :keep)))))
         (define-rec-access-emitter (rec-gc-mem-access at i insn step-addr) ppu (:decode ppu-decode :temps 4)
           (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                   :inline-flush t :vdirty t :begin-insn t :always t)
             (let ((ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                   (bytes (ash width -3)) (big (- 1 swap)))
               (declare (type u8 ea pa t1 t2 big) (type u32 bytes))
               (rec-gc-ea ea t1 base-zero base indexed index disp update)
               ;; PASSES registers from VALUE (a run, lmw and stmw) under one test of the whole span: every pass
               ;; has its address in memory, or the instruction is the interpreter's and no register has changed
               (cond ((= store 0)
                      (rec-gc-guard ea pa 0 (* passes bytes) t1 t2)
                      (dotimes (k passes)
                        (rec-emit-window-access 0 width t1 pa (* k bytes) big)
                        (when (= signed 1)
                          ;; The guest has 32-bit GPRs. Subtract 2^width only for negative loads.
                          (let ((positive (rec-emit-cmp-u32-branch t1 (ash 1 (1- width)) 0)))
                            (declare (type u32 positive))
                            (rec-emit-sub-u32-imm t1 (ash 1 width))
                            (rec-patch-rel32 positive)))
                        (rec-gpr-out (+ value k) t1)))
                     ((= passes 1)
                      (with-rec-mem-append (rec-gc-guard ea pa bytes big t1 t2 :val t1
                                                         :prepare (rec-gc-input t1 value))
                        (rec-emit-window-access 1 width t1 pa 0 big)))
                     (t
                      ;; not WITH-REC-MEM-APPEND, whose row would take a run short enough and write one register
                      (rec-gc-guard ea pa 1 (* passes bytes) t1 t2)
                      (dotimes (k passes)
                        (rec-gc-input t1 (+ value k))
                        (rec-emit-window-access 1 width t1 pa (* k bytes) big))))
               (when (= update 1) (rec-gpr-out base ea))
               ,@(when heat-p
                   `((let ((h (wrap 32
                                (+ (rec-gc-heat-ea base-zero base indexed index disp update)
                                   (rec-gc-heat-guard store (* passes bytes) 1)
                                   (if (= update 1) (rec-gc-heat-gpr-out base) 0)
                                   ,c-branch))))
                       (declare (type u32 h))
                       (dotimes (k passes)
                         (setq h (wrap 32 (+ h (if (= store 0)
                                                   (+ (rec-gc-heat-window 0 width big)
                                                      (if (= signed 1) ,(+ (* 2 c-alu) c-branch) 0)
                                                      (rec-gc-heat-gpr-out (wrap 8 (+ value k))))
                                                   (+ (rec-gc-heat-input (wrap 8 (+ value k)))
                                                      (rec-gc-heat-window 1 width big)))))))
                       (rec-gc-heat-set h)))))))
         ,@(when fpr-cases
             (let ((fp-mask (ash 1 isa.ppc::+msr-fp+)))
               `(,@(mapcar #'first moves)
                 (defun rec-gc-fpr-store-val (kind fpr-off t1)
                   "the payload in T1 of stfd (KIND 0), stfs (1) or stfiwx (2)"
                   (declare (type u8 kind t1) (type u32 fpr-off))
                   (rec-ctx-access 8 1 t1 fpr-off)
                   (when (= kind 1) (rec-gc-narrow t1))
                   nil)
                 (defun rec-gc-fpr (at i insn step-addr emit)
                   "Native OEA-32 FPR loads and stores (lfs*, lfd*, stfs*, stfd*, stfiwx) through RAM views;
                    falls back on MSR[FP]=0, non-RAM/cross/GX/code misses, and the singles that the host's conversions leave."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((width 0) (store 0) (kind 0) (indexed 0) (update 0) (base-zero 0)
                         (value 0) (base 0) (index 0) (disp 0))
                     (declare (type u8 store kind indexed update base-zero value base index)
                              (type u32 width disp))
                     (case (ppu-decode insn) ,@fpr-cases (t nil))
                     (cond
                       ((= width 0) nil)
                       ((not emit)
                        (unless (and (= base-zero 1) (= base 0)) (rec-count base))
                        (when (= indexed 1) (rec-count index))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                        ,@(when ps1-p
                            '((when (and (= kind 1) (= store 0))
                                (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value))))))
                        (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                        (rec-need-temps (if (= kind 1) ,(+ 4 move-temps) 4))
                        (when (= kind 1) (rec-need-vtemps ,move-vtemps))
                        t)
                       (t
                        (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                :inline-flush t :vdirty t :begin-insn t :always t)
                          (when (= kind 1) (rec-vec-begin) (rec-fp-restore-chain))
                          (let ((ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                                (bytes (ash width -3))
                                (fpr-off (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                                ,@(when ps1-p
                                    '((ps1-off (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value))))))
                            (declare (type u8 ea pa t1 t2)
                                     (type u32 bytes fpr-off ,@(when ps1-p '(ps1-off))))
                            ,@(when oea-p
                                (if wiiu-p
                                    `((rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                      (unless (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                        (rec-guard-miss (rec-emit-test-u32-z t1 ,fp-mask)))
                                      (rec-guard-miss (rec-emit-test-u32-nz t1 ,dr-mask)))
                                    `((unless (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                        (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                        (rec-guard-miss (rec-emit-test-u32-z t1 ,fp-mask))))))
                            (rec-gc-ea ea t1 base-zero base indexed index disp update)
                            (if (= store 0)
                                (progn
                                  (rec-gc-guard ea pa 0 bytes t1 t2 ,(if oea-p 0 1))
                                  (if (= kind 0)
                                      (progn
                                        (rec-emit-window-access 0 64 t1 pa 0 1)
                                        (rec-ctx-access 8 0 t1 fpr-off))
                                      (progn
                                        (rec-emit-window-access 0 32 t1 pa 0 1)
                                        (rec-gc-widen t1)
                                        (rec-ctx-access 8 0 t1 fpr-off)
                                        ,@(when ps1-p '((rec-ctx-access 8 0 t1 ps1-off))))))
                                (with-rec-mem-append (rec-gc-guard ea pa bytes 1 t1 t2
                                                                   :check-pre ,(if oea-p 0 1) :val t1
                                                                   :prepare (rec-gc-fpr-store-val kind fpr-off t1))
                                  (rec-emit-window-access 1 width t1 pa 0 1)))
                            (when (= update 1) (rec-gpr-out base ea))
                            ,@(when heat-p
                                `((rec-gc-heat-set
                                    (wrap 32
                                      (+ ,(if oea-p
                                              (if wiiu-p
                                                  `(+ ,(+ c-load c-alu c-branch)
                                                      (if (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                                          0 ,(+ c-alu c-branch)))
                                                  `(if (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                                       0 ,(+ c-load c-alu c-branch)))
                                              0)
                                         (rec-gc-heat-ea base-zero base indexed index disp update)
                                         (rec-gc-heat-guard store bytes ,(if oea-p 0 1))
                                         (if (= store 0)
                                             (if (= kind 0)
                                                 (+ (rec-gc-heat-window 0 64 1) ,c-store)
                                                 (+ (rec-gc-heat-window 0 32 1) ,(+ c-widen c-store (if ps1-p c-store 0))))
                                             (+ ,c-load (if (= kind 1) ,c-narrow 0) (rec-gc-heat-window 1 width 1)))
                                         (if (= update 1) (rec-gc-heat-gpr-out base) 0)
                                         ,c-branch)))))))
                        t)))))))
         ,@(when psq-cases
             (let ((fp-mask (ash 1 isa.ppc::+msr-fp+)))
               `((defun rec-gc-psq-store-val (w fpr-off ps1-off t1 t3)
                   "Prepare 32-bit (W 1) or packed 64-bit (W 0) paired-single store payload in T1."
                   (declare (type u8 w t1 t3) (type u32 fpr-off ps1-off))
                   (if (= w 1)
                       (progn
                         (rec-ctx-access 8 1 t1 fpr-off)
                         (rec-gc-narrow-flush t1))
                       (progn
                         (rec-ctx-access 8 1 t3 fpr-off)
                         (rec-gc-narrow-flush t3)
                         (rec-emit-shl64-imm t3 t3 32)
                         (rec-ctx-access 8 1 t1 ps1-off)
                         (rec-gc-narrow-flush t1)
                         (rec-emit-or64 t1 t1 t3)))
                   nil)
                 (defun rec-gc-psq (at i insn step-addr emit)
                   "Native OEA-32 paired-single float loads/stores (psq_l*, psq_st* when GQR[i] type == 0);
                    falls back on HID2[PSE/LSQE]=0, MSR[FP]=0, quantized/reserved GQR types, non-RAM/cross/GX/code
                    misses, and the singles that the host's conversions leave."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((valid 0) (store 0) (indexed 0) (update 0) (base-zero 0)
                         (value 0) (base 0) (index 0) (w 0) (gqr-idx 0) (disp 0))
                     (declare (type u8 valid store indexed update base-zero value base index w gqr-idx)
                              (type u32 disp))
                     (case (ppu-decode insn) ,@psq-cases (t nil))
                     (cond
                       ((= valid 0) nil)
                       ((not emit)
                        (unless (and (= base-zero 1) (= base 0)) (rec-count base))
                        (when (= indexed 1) (rec-count index))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                        (rec-vslot-ban (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value)))
                        (rec-note-feat (if (= store 1) +rec-feat-store+ +rec-feat-load+))
                        (rec-need-temps (+ (if (= w 1) 4 5) ,move-temps))
                        (rec-need-vtemps ,move-vtemps)
                        t)
                       (t
                        (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                :inline-flush t :vdirty t :begin-insn t :always t)
                          (rec-vec-begin)
                          (rec-fp-restore-chain)
                          (let ((ea (rec-temp)) (pa (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                                (t3 (if (= w 0) (rec-temp) 0))
                                (bytes (if (= w 1) 4 8))
                                (fpr-off (+ (slot-offset isa.ppc::ppu isa.ppc::fpr) (* 8 value)))
                                (ps1-off (+ (slot-offset isa.ppc::ppu isa.ppc::ps1) (* 8 value)))
                                (gqr-off (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 (+ 912 gqr-idx)))))
                            (declare (type u8 ea pa t1 t2 t3)
                                     (type u32 bytes fpr-off ps1-off gqr-off))
                            (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::hid2))
                            (rec-guard-miss (rec-emit-test-u32-z t1 #x20000000))
                            (when (= indexed 0)
                              (rec-guard-miss (rec-emit-test-u32-z t1 #x80000000)))
                            ,@(if wiiu-p
                                  `((rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                    (unless (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                      (rec-guard-miss (rec-emit-test-u32-z t1 ,fp-mask)))
                                    (rec-guard-miss (rec-emit-test-u32-nz t1 ,dr-mask)))
                                  `((unless (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                      (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                      (rec-guard-miss (rec-emit-test-u32-z t1 ,fp-mask)))))
                            (rec-ctx-access 4 1 t1 gqr-off)
                            (rec-guard-miss (rec-emit-test-u32-nz t1 (if (= store 1) #x7 #x70000)))
                            (rec-gc-ea ea t1 base-zero base indexed index disp update)
                            (if (= store 0)
                                (progn
                                  (rec-gc-guard ea pa 0 bytes t1 t2 0)
                                  (if (= w 1)
                                      (progn
                                        (rec-emit-window-access 0 32 t1 pa 0 1)
                                        (rec-gc-widen t1)
                                        (rec-ctx-access 8 0 t1 fpr-off)
                                        (rec-mov-imm t2 #x3FF0000000000000)
                                        (rec-ctx-access 8 0 t2 ps1-off))
                                      (progn
                                        (rec-emit-window-access 0 64 t3 pa 0 1)
                                        (rec-emit-shr64-imm t1 t3 32)
                                        (rec-gc-widen t1)
                                        (rec-mov-u32 pa t3)
                                        (rec-gc-widen pa)
                                        (rec-ctx-access 8 0 t1 fpr-off)
                                        (rec-ctx-access 8 0 pa ps1-off))))
                                (with-rec-mem-append (rec-gc-guard ea pa bytes 1 t1 t2
                                                                   :check-pre 0 :val t1
                                                                   :prepare (rec-gc-psq-store-val w fpr-off ps1-off t1 t3))
                                  (rec-emit-window-access 1 (if (= w 1) 32 64) t1 pa 0 1)))
                            (when (= update 1) (rec-gpr-out base ea))
                            ,@(when heat-p
                                `((rec-gc-heat-set
                                    (wrap 32
                                      (+ (if (rec-entry-guard-ok-p (slot-offset isa.ppc::ppu isa.ppc::msr) ,fp-mask ,fp-mask)
                                             ,(if wiiu-p (+ (* 3 c-load) (* 3 c-alu) (* 3 c-branch))
                                                  (+ (* 2 c-load) (* 2 c-alu) (* 2 c-branch)))
                                             ,(+ (* 3 c-load) (* 3 c-alu) (* 3 c-branch) (if wiiu-p (+ c-alu c-branch) 0)))
                                         (if (= indexed 0) ,(+ c-alu c-branch) 0)
                                         (rec-gc-heat-ea base-zero base indexed index disp update)
                                         (rec-gc-heat-guard store bytes 0)
                                         (if (= store 0)
                                             (if (= w 1)
                                                 (+ (rec-gc-heat-window 0 32 1) ,(+ c-widen (* 2 c-store) c-alu))
                                                 (+ (rec-gc-heat-window 0 64 1) ,(+ (* 2 c-widen) c-shift c-alu (* 2 c-store))))
                                             (if (= w 1)
                                                 (+ ,(+ c-load c-flush) (rec-gc-heat-window 1 32 1))
                                                 (+ ,(+ (* 2 c-load) (* 2 c-flush) c-shift c-alu) (rec-gc-heat-window 1 64 1))))
                                         (if (= update 1) (rec-gc-heat-gpr-out base) 0)
                                         ,c-branch)))))))
                        t)))))))
         ,@(when (and oea-p mtspr-i mfspr-i)
             (let* ((mt-rs (assoc 'isa.ppc::rs (insn-fields mtspr-i)))
                    (mt-spr (assoc 'isa.ppc::spr (insn-fields mtspr-i)))
                    (mf-rt (assoc 'isa.ppc::rt (insn-fields mfspr-i)))
                    (mf-spr (assoc 'isa.ppc::spr (insn-fields mfspr-i)))
                    (pr-mask (ash 1 isa.ppc::+msr-pr+)))
               `((defun rec-gc-pure-mtspr-p (n)
                   "True when supervisor SPR N is pure 32-bit storage in oea-mtspr (e.g. GQR0-7, SPRG0-3, SRR0-1, WPAR, DMAU)."
                   (declare (type u16 n))
                   (and (isa.ppc::oea-spr-p n)
                        (/= (logand n #x10) 0)
                        (/= n 22) (/= n 284) (/= n 285) (/= n 287) (/= n 1023)
                        (/= n 920) (/= n 923) (/= n 1009) (/= n 1011)
                        (not (and (>= n 528) (<= n 543)))
                        (not (and (>= n 560) (<= n 575)))))
                 (defun rec-gc-pure-mfspr-p (n)
                   "True when supervisor SPR N is a pure 32-bit read of (ppu-spr cpu)[N] in oea-mfspr."
                   (declare (type u16 n))
                   (and (isa.ppc::oea-spr-p n)
                        (/= (logand n #x10) 0)
                        (/= n 22) (/= n 287) (/= n 920)))
                 (defun rec-gc-spr (at i insn step-addr emit)
                   "Native OEA-32 mtspr/mfspr for user XER/LR/CTR and pure-storage supervisor SPRs (GQR0-7, SPRG0-3, SRR0-1, etc.)."
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (let ((idx (ppu-decode insn)))
                     (declare (type (signed-byte 32) idx))
                     (cond
                       ((= idx ,(insn-index mtspr-i))
                        (let* ((f (ldb (byte ,(third mt-spr) ,(second mt-spr)) insn))
                               (n (logior (ash (ldb (byte 5 0) f) 5) (ldb (byte 5 5) f))))
                          (declare (type u16 f n))
                          (cond
                            ((or (= n 1) (= n 8) (= n 9))
                             (let ((rs (ldb (byte ,(third mt-rs) ,(second mt-rs)) insn)))
                               (declare (type u8 rs))
                               (if (not emit)
                                   (progn (rec-count rs) (rec-need-temps 1) t)
                                   (let ((t1 (rec-temp)))
                                     (declare (type u8 t1))
                                     (rec-gc-input t1 rs)
                                     (when (= n 1) (rec-emit-mask-u32 t1 t1 #xE000007F))
                                     (rec-state-out (cond ((= n 8) (slot-offset isa.ppc::ppu isa.ppc::lr))
                                                          ((= n 9) (slot-offset isa.ppc::ppu isa.ppc::ctr))
                                                          (t (slot-offset isa.ppc::ppu isa.ppc::xer)))
                                                    64 t1)
                                     ,@(when heat-p
                                         `((rec-gc-heat-set (wrap 32 (+ (rec-gc-heat-input rs) (if (= n 1) ,c-alu 0) ,c-store)))))
                                     t))))
                            ((rec-gc-pure-mtspr-p n)
                             (let ((rs (ldb (byte ,(third mt-rs) ,(second mt-rs)) insn)))
                               (declare (type u8 rs))
                               (if (not emit)
                                   (progn (rec-count rs) (rec-need-temps 1) t)
                                   (progn
                                     (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                             :inline-flush t :vdirty t :begin-insn t :always t)
                                       (let ((t1 (rec-temp)))
                                         (declare (type u8 t1))
                                         (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                         (rec-guard-miss (rec-emit-test-u32-nz t1 ,pr-mask))
                                         (rec-gc-input t1 rs)
                                         (rec-ctx-access 4 0 t1 (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 n)))))
                                     ,@(when heat-p
                                         `((rec-gc-heat-set (wrap 32 (+ ,(+ c-load c-alu c-branch c-store c-branch)
                                                                        (rec-gc-heat-input rs))))))
                                     t))))
                            (t nil))))
                       ((= idx ,(insn-index mfspr-i))
                        (let* ((f (ldb (byte ,(third mf-spr) ,(second mf-spr)) insn))
                               (n (logior (ash (ldb (byte 5 0) f) 5) (ldb (byte 5 5) f))))
                          (declare (type u16 f n))
                          (cond
                            ((or (= n 1) (= n 8) (= n 9))
                             (let ((rt (ldb (byte ,(third mf-rt) ,(second mf-rt)) insn)))
                               (declare (type u8 rt))
                               (if (not emit)
                                   (progn (rec-count rt) (rec-need-temps 1) t)
                                   (let ((t1 (rec-temp)))
                                     (declare (type u8 t1))
                                     (rec-ctx-access 8 1 t1
                                                     (cond ((= n 8) (slot-offset isa.ppc::ppu isa.ppc::lr))
                                                           ((= n 9) (slot-offset isa.ppc::ppu isa.ppc::ctr))
                                                           (t (slot-offset isa.ppc::ppu isa.ppc::xer))))
                                     (rec-gpr-out rt t1)
                                     ,@(when heat-p
                                         `((rec-gc-heat-set (wrap 32 (+ ,c-load (rec-gc-heat-gpr-out rt))))))
                                     t))))
                            ((rec-gc-pure-mfspr-p n)
                             (let ((rt (ldb (byte ,(third mf-rt) ,(second mf-rt)) insn)))
                               (declare (type u8 rt))
                               (if (not emit)
                                   (progn (rec-count rt) (rec-need-temps 1) t)
                                   (progn
                                     (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                             :inline-flush t :vdirty t :begin-insn t :always t)
                                       (let ((t1 (rec-temp)))
                                         (declare (type u8 t1))
                                         (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                         (rec-guard-miss (rec-emit-test-u32-nz t1 ,pr-mask))
                                         (rec-ctx-access 4 1 t1 (+ (slot-offset isa.ppc::ppu isa.ppc::spr) (* 4 n)))
                                         (rec-gpr-out rt t1)))
                                     ,@(when heat-p
                                         `((rec-gc-heat-set (wrap 32 (+ ,(+ (* 2 c-load) c-alu (* 2 c-branch))
                                                                        (rec-gc-heat-gpr-out rt))))))
                                     t))))
                            (t nil))))
                       (t nil)))))))
         ,@(if (and mfmsr-i mtmsr-i irq-pending)
               (let ((rt-f (first (insn-fields mfmsr-i)))
                     (rs-f (first (insn-fields mtmsr-i)))
                     (pr-mask (ash 1 isa.ppc::+msr-pr+))
                     (ee-mask (ash 1 isa.ppc::+msr-ee+))
                     (unsafe-mask (logandc2 #xFFFFFFFF (logior (ash 1 isa.ppc::+msr-ee+) 2))))
                 `((defun rec-gc-msr (at i insn step-addr emit)
                     "Native OEA-32 mfmsr/mtmsr inside blocks when PR=0, only EE/RI change, and no IRQ is pending."
                     (declare (type u64 at step-addr) (type u32 i insn))
                     (let ((idx (ppu-decode insn)))
                       (declare (type (signed-byte 32) idx))
                       (cond
                         ((= idx ,(insn-index mfmsr-i))
                          (let ((rt (ldb (byte ,(third rt-f) ,(second rt-f)) insn)))
                            (declare (type u8 rt))
                            (if (not emit)
                                (progn (rec-count rt) (rec-need-temps 1) t)
                                (progn
                                  (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                          :inline-flush t :vdirty t :begin-insn t :always t)
                                    (let ((t1 (rec-temp)))
                                      (declare (type u8 t1))
                                      (rec-ctx-access 4 1 t1 (slot-offset isa.ppc::ppu isa.ppc::msr))
                                      (rec-guard-miss (rec-emit-test-u32-nz t1 ,pr-mask))
                                      (rec-gpr-out rt t1)))
                                  ,@(when heat-p
                                      `((rec-gc-heat-set (wrap 32 (+ ,(+ c-load c-alu (* 2 c-branch))
                                                                     (rec-gc-heat-gpr-out rt))))))
                                  t))))
                         ((= idx ,(insn-index mtmsr-i))
                          (let ((rs (ldb (byte ,(third rs-f) ,(second rs-f)) insn)))
                            (declare (type u8 rs))
                            (if (not emit)
                                (progn (rec-count rs) (rec-need-temps 4) t)
                                (progn
                                  (let ((o-done0 0))
                                    (declare (type u32 o-done0))
                                    (with-rec-guarded-insn (:fallback (rec-emit-fallback at i insn step-addr)
                                                            :inline-flush t :vdirty t :begin-insn t :always t
                                                            :extra-done (o-done0))
                                      (let ((old (rec-temp)) (new (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp))
                                            (msr-off (slot-offset isa.ppc::ppu isa.ppc::msr))
                                            (irq-addr (host-rec-also-lines-at ,irq-pending))
                                            (o-ee 0))
                                        (declare (type u64 irq-addr) (type u8 old new t1 t2)
                                                 (type u32 msr-off o-ee))
                                        (rec-ctx-access 4 1 old msr-off)
                                        (rec-gc-input new rs)
                                        (rec-guard-miss (rec-emit-test-u32-nz old ,pr-mask))
                                        (rec-guard-miss (rec-emit-reg-diff-mask-nz t1 old new ,unsafe-mask))
                                        (setq o-ee (rec-emit-test-u32-nz new ,ee-mask))
                                        ;; EE = 0: no external/decrementer interrupt can become due
                                        (rec-ctx-access 4 0 new msr-off)
                                        (setq o-done0 (rec-emit-skip))
                                        ;; EE = 1: check *irq-pending*[0] before staying native
                                        (rec-patch-rel32 o-ee)
                                        (rec-mov-imm t1 0)
                                        (rec-guard-miss (rec-emit-code-line-check t1 0 0 irq-addr t1 t2))
                                        (rec-ctx-access 4 0 new msr-off))))
                                  ,@(when heat-p
                                      `((rec-gc-heat-set (wrap 32 (+ ,(+ c-load (* 4 c-alu) (* 4 c-branch) c-store)
                                                                     (rec-gc-heat-input rs))))))
                                  t))))
                         (t nil))))
                   (defun rec-gc-mem (at i insn step-addr emit)
                     (declare (type u64 at step-addr) (type u32 i insn))
                     (or (rec-gc-mem-access at i insn step-addr emit)
                         ,@(when fpr-cases '((rec-gc-fpr at i insn step-addr emit)))
                         ,@(when psq-cases '((rec-gc-psq at i insn step-addr emit)))
                         ,@(when (and oea-p mtspr-i mfspr-i) '((rec-gc-spr at i insn step-addr emit)))
                         (rec-gc-msr at i insn step-addr emit)))))
               `((defun rec-gc-mem (at i insn step-addr emit)
                   (declare (type u64 at step-addr) (type u32 i insn))
                   (or (rec-gc-mem-access at i insn step-addr emit)
                       ,@(when fpr-cases '((rec-gc-fpr at i insn step-addr emit)))
                       ,@(when psq-cases '((rec-gc-psq at i insn step-addr emit)))
                       ,@(when (and oea-p mtspr-i mfspr-i) '((rec-gc-spr at i insn step-addr emit)))))))))))

(define-gc-mem-emitter)

(defmacro rec-ppu-guest (plans &key (chain t))
  "the PPU as a guest of the recompiler (guest.lisp), its plans PLANS: the PS3 HLE/MLE blocks linked (CHAIN nil:
   a host whose links are not written yet, A64's), the GameCube's linked within its event budget with inline RAM
   accesses, and PS3 LLE keyed on (pc, pa) with a per-address-space context tag and exact step position (:step-pos t)"
  (let* ((decl (rec-ppc-declared-p))
        (hw (rec-hw "HW-CPU-BLOCK"))
        (gc-mem (and (or (rec-gc "GC-STEPS") (rec-wiiu "WIIU-STEPS"))
                     (fboundp 'rec-emit-window-access) (not (rec-i386-p))))
        (fpscr-mask (or (cdr (assoc 'isa.ppc::fpscr (core:float-mode-stale-at-fault 'isa.ppc::ppu :mle)
                                    :test #'core::same-name-p))
                        0))
        (oea-p (or (isa.ppc::ppu-model-has :oea) (isa.ppc::ppu-model-has :oea64)))
        (oea64-p (isa.ppc::ppu-model-has :oea64))
        (fp-insns (when oea-p
                    (loop for i in (isa-insn-list 'ppu)
                          when (ppu-raises-kind-p i :cop-unusable) collect (insn-index i))))
        (vec-insns (when oea64-p
                     (loop for i in (isa-insn-list 'ppu)
                           when (ppu-raises-kind-p i :vmx-unusable) collect (insn-index i))))
        (fp-mask (and fp-insns (ash 1 (symbol-value (find-symbol "+MSR-FP+" :isa.ppc)))))
        (vec-mask (and vec-insns (ash 1 (symbol-value (find-symbol "+MSR-VEC+" :isa.ppc)))))
        (guards (append (when fp-insns `((rec-ppu-fp-insn-p isa.ppc::msr ,fp-mask ,fp-mask)))
                        (when vec-insns `((rec-ppu-vec-insn-p isa.ppc::msr ,vec-mask ,vec-mask))))))
    `(progn
       ,@(when hw '((defun rec-link-pc-only-p () nil) (defun rec-link-ctx-p () t)))
       ,@(when fp-insns
           `((defun rec-ppu-fp-insn-p (insn)
               "1 when decoded INSN raises :cop-unusable on MSR[FP]=0 (derived from DEFINSN canonical semantics)"
               (declare (type u32 insn))
               (case (ppu-decode insn)
                 (,fp-insns 1)
                 (t 0)))))
       ,@(when vec-insns
           `((defun rec-ppu-vec-insn-p (insn)
               "1 when decoded INSN raises :vmx-unusable on MSR[VEC]=0 (derived from DEFINSN canonical semantics)"
               (declare (type u32 insn))
               (case (ppu-decode insn)
                 (,vec-insns 1)
                 (t 0)))))
       (define-rec-guest :ppu :isa ppu :prefix rec :decode ppu-decode :fetch rec-fetch
         :plans ,plans :ends-block-p ppu-ends-block-p :hook-p ppu-hook-p
         :step ppu-step-body :step-default rec-step
         :chain ,(cond (decl (and chain (not (rec-i386-p))))
                       (hw (and chain (not (rec-i386-p))))
                       (t chain))
         :no-chain-p ,(and (or decl hw) 'ppu-writes-msr-p)
         :probe ,(and chain (not hw) (not (rec-i386-p)))
         :stop-p ,(and (or decl hw) 'rec-stop-p)
         :keyed ,(and hw t)
         :step-pos ,(and (or decl hw) t)
         :link-ctx ,(and hw 'isa.ppc::link-ctx)
         :entry-guard ,guards
         :emit-mem ,(cond (hw 'rec-hw-mem) (gc-mem 'rec-gc-mem) (t nil))
         :prelink-attach ,(and decl t)
         ;; the LLE keys a block by its physical address too, and a declared machine has a run loop of its own: theirs
         ;; know the start's mode alone
         :mode ,(not (or decl hw))
         ;; CR (CR0..CR7), FPSCR single-op fields (FPRF/FI/FR, :stale-at-fault in MLE), and XER.CA
         :live-flags ((isa.ppc::cr t)
                      ,@(when (/= fpscr-mask 0) `((isa.ppc::fpscr ,fpscr-mask)))
                      (isa.ppc::xer isa.ppc::ca))
         ;; --explore's assembler (src/rec/explore.lisp): the PPU's own (src/isa/ppc/asm.lisp)
         :asm (isa.ppc::ppu-explore-asm-entries)))))

;; when the HLE is part of the build, its scheduler's step (sched-step, in
;; src/sys/ps3/lv2/sched.lisp: the ordinary instructions at pc) runs a block,
;; dropping stale blocks first when guest code went (os-code-gone: a PRX
;; unloaded or dynamic relocations patched live code)
(defmacro define-ppc-sched-step ()
  (let ((name (and (find-package :sys.ps3.lv2) (find-symbol "SCHED-STEP" :sys.ps3.lv2)))
        (insn (and (find-package :sys.ps3.lv2) (find-symbol "*SCHED-INSN*" :sys.ps3.lv2)))
        (hostp (and (find-package :sched) (find-symbol "SCHED-HOST-MODE-P" :sched)))
        (gone (and (find-package :sys.ps3.lv2) (find-symbol "OS-CODE-GONE" :sys.ps3.lv2))))
    (when name
      `(progn
         ;; a thread's slice first drops the blocks of code that went: it holds no machine
         ;; lock here, as a lookup that calls rec-room holds none
         (defun ,name (cpu max)
           (declare (type ppu cpu) (type u64 max))
           (when (/= *rec-stale* 0) (rec-drop-stale))
           (if (= *rec-enabled* 0)
               (progn (ppu-step cpu) 1)
               (let ((n (if ,(if hostp `(,hostp) nil)
                            (rec-run-until-hook cpu #xFFFFFFFFFFFFFFFF (min max #xFFFFFFFF))
                            (rec-run-one cpu #xFFFFFFFFFFFFFFFF (min max #xFFFFFFFF)))))
                 ;; a fault's report names the instruction that faulted (pc stays on it), not the
                 ;; first of the block or chain the slice took the word of
                 ,@(when insn `((unless (= (ppu-exc cpu) 0) (setq ,insn (rec-fetch (ppu-pc cpu))))))
                 n)))
         ;; LV2's OS-CODE-GONE (called from syscalls under the machine lock): the range's blocks wait
         ;; for the drop before the next slice; size 0 drops every block
         ,@(when gone
             `((defun ,gone (a size)
                 (declare (type (unsigned-byte 64) a size))
                 (unless (= *rec-enabled* 0) (rec-code-range-gone a size))
                 nil)))
         ,@(let* ((lp (find-package :sys.ps3.lv2))
                  (mb (and lp (find-symbol "MM-AREAS-BASE" lp)))
                  (nm (and lp (find-symbol "MM-NOT-MEMORY-P" lp))))
             (when (and mb nm (not (rec-hw "HW-CPU-BLOCK")))
               `((defun rec-cfg-code-ok-p (pc)
                   "safe cross-page CFG fetch predicate for PS3 HLE: permits the active block's own 4 KiB
                    page and mapped main/ELF/PRX/HLE code strictly below mm-areas-base (never inside any
                    mmapper-watched area guarded by host-mem-guard or any unbacked 256 MiB region)"
                   (declare (type u64 pc))
                   (and (/= pc 0)
                        (< pc #x100000000)
                        (or (and (/= *rec-cfg-root-pc* 0)
                                 (= (ash pc -12) (ash *rec-cfg-root-pc* -12)))
                            (and (>= pc #x10000)
                                 (< pc ,mb)
                                 (not (,nm pc 4)))))))))))))

;; The loader gives the fold its image reader. The translator prices guarded exits separately,
;; so a host without a guarded emitter can still use a proven target.
(defmacro define-ppc-devirt ()
  (let* ((pkg (find-package :sys.ps3.loader))
         (rtti (and pkg (find-symbol "PS3-RTTI" pkg)))
         (nvt (and pkg (find-symbol "PS3-RTTI-NVT" pkg))))
    (when (and rtti nvt
               (not (rec-gc "GC-STEPS"))
               (not (assoc :ppu *rec-guest-devirt*))
               (macro-function 'define-rec-devirt))
      `(progn
         (define-rec-devirt ps3-dv :isa isa.ppc::ppu :decode isa.ppc:ppu-decode :rtti ,rtti :abi ppc64-elf)
         (define-rec-guest-devirt :ppu ps3-dv ,rtti)))))

(define-ppc-devirt)

(defmacro define-ppu-blocks ()
  "the PPU's guest and its run loops, but for a machine that has its own and makes the guest after its declaration"
  (unless (rec-ppc-declared-p)
    (let ((hw (rec-hw "HW-CPU-BLOCK")))
      `(progn
         (rec-ppu-guest (rec-host-tilings 'isa.ppc::ppu))
         (defhost host-code-run ((entry u32) (cpu ppu)) u32
           (rec-reference-run entry cpu))
         (defhost host-code-run-chain ((entry u32) (cpu ppu) (left u32)) u32
           (rec-reference-chain entry cpu left))
         (define-rec-run-loops :ppu :step ppu-step :step-pos ,(and hw t))
         ,@(when (and (not hw) (macro-function 'define-rec-discover))
             `((define-rec-discover rec-ppu-disc :isa ppu :abi core::ppc64-elf
                 :decode ppu-decode :fetch rec-fetch :lookup rec-lookup
                 :max-funcs :auto :max-blocks :auto)))))))

(define-ppu-blocks)

(defmacro define-ppu-machine-guest ()
  "the PPU as the guest of a machine whose half DEFINE-REC-CPU-LOOP made: after it, as the blocks ask for its parts"
  `(rec-ppu-guest (rec-host-tilings 'isa.ppc::ppu)))

(define-ppc-sched-step)

(defmacro define-ppc-page-fault-capture ()
  "enable block.lisp's fault-map side-table and wire LV2's PAGE-FAULT-CAPTURE-REC to resolve the
   exact faulting instruction PC and live host-register-aliased GPRs on mid-block host page faults"
  (let* ((ok (and (find-package :sys.ps3.lv2) (not (build-has :rec-small))
                  (member (rec-host-key) '(:x86-64 :a64))))
         (fn (and ok (find-symbol "PAGE-FAULT-CAPTURE-REC" :sys.ps3.lv2)))
         (pc-arr (and ok (find-symbol "*PF-CTX-PC*" :sys.ps3.lv2)))
         (gpr-arr (and ok (find-symbol "*PF-CTX-GPR*" :sys.ps3.lv2))))
    (when (and fn pc-arr gpr-arr)
      `(progn
         (define-rec-fault-map :vec nil)       ; what is copied below: the pc and the general registers
         (defun ,fn (slot)
           (declare (type u32 slot))
           (let ((off (host-code-fault-off)))
             (declare (type u32 off))
             (unless (= off +code-full+)
               (rec-lock)
               (let ((b (rec-fm-find off)))
                 (declare (type u32 b))
                 (when (< b +rec-fm-blocks+)
                   (setf (aref ,pc-arr slot) (rec-fm-block-pc b off))
                   (let ((aat (aref *rec-fm-aat* b))
                         (an (aref *rec-fm-an* b))
                         (valid (rec-fm-block-valid b off))
                         (base (* slot 32)))
                     (declare (type u32 aat valid base) (type u8 an))
                     (dotimes (k an)
                       (let* ((pair (aref *rec-fm-alias* (+ aat k)))
                              (g (ash pair -8))
                              (r (logand pair #xFF)))
                         (declare (type u16 pair) (type u32 g r))
                         (when (and (< g 32) (logbitp g valid))
                           (setf (aref ,gpr-arr (+ base g)) (host-code-fault-reg r))))))))
               (host-rec-unlock)))
           nil)))))

(define-ppc-page-fault-capture)

;; PS3 LLE's block runner (sys.ps3.hw): blocks end at 4 KiB page boundaries and are keyed on (pc, pa) in the
;; system table (sys.lisp) so multiple user processes sharing virtual addresses stay cached simultaneously.
;; Any phys-write to a marked 256-byte XDR line bumps that page's generation, clears its line marks, and
;; queues the page for O(blocks-on-page) drop + O(in-degree) link unlinking (rec-sys-drain-dirty).
;; Chained exits compare (pc ^ cpu->link-ctx) against 2-way link cells within the exact DEC/HDEC budget,
;; while :step-pos passes chain->total + i to interpreted steps so mftb remains cycle-exact.
(defmacro define-hw-block ()
  (when (rec-hw "HW-CPU-BLOCK")
    (flet ((h (n) (rec-hw n)))
      (let ((chain-ok (not (rec-i386-p))))
        `(progn
           (defhost host-code-run-wide ((entry u32) (cpu ppu)) u32
             (rec-reference-run entry cpu))
           (defhost host-code-run-chain-wide ((entry u32) (cpu ppu) (left u32)) u32
             (rec-reference-chain entry cpu left))

           (declaim (type (simple-array u64 (4)) *rec-hw-u-gen* *rec-hw-u-ctx*)
                    (type (simple-array u64 (2)) *rec-hw-k-gen* *rec-hw-k-ctx* *rec-hw-r-gen* *rec-hw-r-ctx*)
                    (type u64 *rec-hw-kern-gen* *rec-hw-kern-e* *rec-hw-kern-v* *rec-hw-kern-ctx* *rec-hw-base-i*))
           (define-tls *rec-hw-base-i*)
           ;; by thread, and 2 on for supervisor state
           (defparameter *rec-hw-u-gen* (make-array 4 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-u-ctx* (make-array 4 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-k-gen* (make-array 2 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-k-ctx* (make-array 2 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-r-gen* (make-array 2 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-hw-r-ctx* (make-array 2 :element-type 'u64 :initial-element 0))
           (defparameter *rec-hw-kern-gen* #xFFFFFFFFFFFFFFFF)
           (defparameter *rec-hw-kern-e* 0)
           (defparameter *rec-hw-kern-v* 0)
           (defparameter *rec-hw-kern-ctx* (ash 1 40))
           (defparameter *rec-hw-base-i* 0)

           (defun rec-hw-forget-ctx ()
             "every link's number is given out again: none that this machine keeps is right"
             (setq *rec-hw-kern-gen* #xFFFFFFFFFFFFFFFF)
             (dotimes (j 4) (setf (aref *rec-hw-u-gen* j) #xFFFFFFFFFFFFFFFF))
             (setf (aref *rec-hw-k-gen* 0) #xFFFFFFFFFFFFFFFF
                   (aref *rec-hw-k-gen* 1) #xFFFFFFFFFFFFFFFF
                   (aref *rec-hw-r-gen* 0) #xFFFFFFFFFFFFFFFF
                   (aref *rec-hw-r-gen* 1) #xFFFFFFFFFFFFFFFF)
             nil)

           (define-rec-sys-table :pages 65536 :threads 2 :stale-cap 512
             :dirty (,(h "*HW-CODE-DIRTY*") ,(h "*HW-DIRTY-PG-OVF*") ,(h "*HW-DIRTY-PGN*") ,(h "*HW-DIRTY-PGS*"))
             :stop-world ,(h "HW-SMP-STOP-WORLD") :resume-world ,(h "HW-SMP-RESUME-WORLD"))

           ;; a link's number: bits 59..40 (rec-hw-link-ctx); 1 is the kernel's first
           (define-rec-sys-ctx :low-bit 40 :max #xFFFFE :first 2 :on-reset (rec-hw-forget-ctx))

           (defun ,(h "HW-REC-SYNC-DIRTY") ()
             "called at SMP slice barrier when worker 1 is already parked: drop/unlink dirty code pages
              and recycle any SMP link cells that missed with a stale context/target"
             (rec-sys-sync-dirty)
             nil)

           (defun rec-hw-link-ctx (k cpu pc)
             "link-context tag (bits 59..40) for thread K's current address space and mode at PC. What a link takes for
              granted is where the address it goes on at is translated to, so a tag must die with any change of that"
             (declare (type u32 k) (type ppu cpu) (type u64 pc))
             (let* ((msr (ppu-msr cpu))
                    (ir (ldb (byte 1 5) msr))
                    (pr (ldb (byte 1 14) msr))
                    (hv (ldb (byte 1 60) msr))
                    (sf (ldb (byte 1 63) msr))
                    (e0 (aref (ppu-slb-e cpu) 0)))
               (declare (type u64 msr e0) (type u32 ir pr hv sf))
               (cond
                 ((and (= ir 1) (= pr 0) (= sf 1) (logbitp 27 e0) (= (logand (logxor pc e0) #xFFFFFFFFF0000000) 0))
                  ;; Kernel virtual mode in SLB entry 0's segment, the one slbia keeps: shared by both threads while
                  ;; they have the same entry and nothing the segment's pages hang on changed for either (kern-gen, of
                  ;; which each event moves its own thread's count, so the sum never comes back)
                  (let ((kg (ppu-kern-gen cpu)) (v0 (aref (ppu-slb-v cpu) 0)))
                    (declare (type u64 kg v0))
                    (unless (= (aref *rec-hw-k-gen* k) kg)
                      (let ((sum (wrap 64 (+ (ppu-kern-gen (aref ,(h "*THREADS*") 0))
                                             (ppu-kern-gen (aref ,(h "*THREADS*") 1)))))
                            (ctx 0))
                        (declare (type u64 sum ctx))
                        (rec-lock)
                        (when (and (= sum *rec-hw-kern-gen*) (= e0 *rec-hw-kern-e*) (= v0 *rec-hw-kern-v*))
                          (setq ctx *rec-hw-kern-ctx*))
                        (host-rec-unlock)
                        (when (= ctx 0)
                          (setq ctx (rec-sys-alloc-ctx))
                          (rec-lock)
                          (setq *rec-hw-kern-gen* sum *rec-hw-kern-e* e0 *rec-hw-kern-v* v0 *rec-hw-kern-ctx* ctx)
                          (host-rec-unlock))
                        (setf (aref *rec-hw-k-gen* k) kg
                              (aref *rec-hw-k-ctx* k) ctx)))
                    (aref *rec-hw-k-ctx* k)))
                 ((= ir 1)
                  ;; User virtual mode, 32-bit supervisor state and the kernel's other segments: unique per thread &
                  ;; SLB/HTAB generation
                  (let ((ug (logior (logand (ppu-mmu-gen cpu) #x3FFFFFFFFFFFFFFF) (ash sf 63) (ash pr 62)))
                        (j (if (= pr 1) k (+ k 2))))
                    (declare (type u64 ug) (type u32 j))
                    (unless (= (aref *rec-hw-u-gen* j) ug)
                      (setf (aref *rec-hw-u-gen* j) ug
                            (aref *rec-hw-u-ctx* j) (rec-sys-alloc-ctx)))
                    (aref *rec-hw-u-ctx* j)))
                 (t
                  ;; Real addressing mode
                  (let ((rg (logior (logand (ppu-kern-gen cpu) #x0FFFFFFFFFFFFFFF)
                                    (ash hv 60) (ash sf 61) (ash pr 62))))
                    (declare (type u64 rg))
                    (unless (= (aref *rec-hw-r-gen* k) rg)
                      (setf (aref *rec-hw-r-gen* k) rg
                            (aref *rec-hw-r-ctx* k) (rec-sys-alloc-ctx)))
                    (aref *rec-hw-r-ctx* k))))))

           (defun rec-hw-before (cpu pos)
             "update sys.ps3.hw:*slice-i* before an interpreted instruction inside a chained run so mftb is exact, and
              *pc-now*, the pc a device's messages name"
             (declare (type ppu cpu) (type u32 pos))
             (setq ,(h "*SLICE-I*") (+ *rec-hw-base-i* pos) ,(h "*PC-NOW*") (ppu-pc cpu))
             nil)

           (defun ,(h "HW-CPU-BLOCK") (k cpu left)
             (declare (type u32 k) (type ppu cpu) (type u64 left))
             (,(h "HW-SMP-CHECK-STOP") k)
             (rec-sys-check-dirty)
             (let* ((sf (ldb (byte 1 63) (ppu-msr cpu)))
                    (mg (ppu-mmu-gen cpu))
                    (pc (if (= sf 0) (wrap 32 (ppu-pc cpu)) (ppu-pc cpu))))
               (declare (type u32 sf) (type u64 mg pc) (ignorable mg))
               (if (or (= *rec-enabled* 0) (= pc 0) (/= (logand pc 3) 0)
                       (and (= sf 0) (>= pc #xFFFFF000)))
                   (progn (rec-sys-link-forget k) 0)
                   (let ((pa (,(h "HW-CODE-BLOCK-P") cpu pc)))
                     (declare (type u64 pa))
                     (if (= pa isa.ppc::+ppc64-fault+)
                         (progn (rec-sys-link-forget k) 0)
                         (let* ((pg (wrap 32 (ash pa -12)))
                                (gen (aref ,(h "*HW-PAGE-GEN*") pg))
                                (tag-pa (logior pa (ash (wrap 64 gen) 32)))
                                (key (rec-sys-key pc pa))
                                (hi20 (ldb (byte 20 40) pc))
                                ;; compute link-ctx BEFORE rec-sys-lookup so any ctx-wrap rec-reset happens first
                                (ctx ,(if chain-ok '(if (= hi20 0) (rec-hw-link-ctx k cpu pc) 0) 0)))
                           (declare (type u32 pg gen hi20) (type u64 tag-pa key ctx) (ignorable hi20 ctx))
                           (setq ,(h "*HW-REC-PAGE-PA*") (logand pa #xFFFFFFFFFFFFF000))
                           (let* ((slot (rec-sys-lookup pc key pg tag-pa))
                                  (n (aref *rec-len* slot)))
                             (declare (type u32 slot n))
                             (if (and (> n 0) (<= n left))
                                 ,(if chain-ok
                                      `(let* ((lkey (logxor pc ctx))
                                              (budget (if (= hi20 0) (if (> left #xFFFFFFFF) #xFFFFFFFF (wrap 32 left)) n)))
                                         (declare (type u32 budget) (type u64 lkey))
                                         (when (= hi20 0)
                                           (rec-sys-link-fill k slot lkey n ,(h "*SMP-ON*")))
                                         (rec-sys-link-forget k)
                                         (setf (ppu-link-ctx cpu) ctx)
                                         (setq ,(h "*HW-MMIO-WRITTEN*") 0
                                               *rec-hw-base-i* ,(h "*SLICE-I*"))
                                         (,(h "HW-RUN-MOVE") k)
                                         (if (and (/= ,(h "*SMP-ON*") 0)
                                                  (or (/= (ppu-mmu-gen cpu) mg) (/= ,(h "*SMP-STOP-REQ*") 0)))
                                             ;; the other thread flushed this one's translations since the block was
                                             ;; looked up, or wants it to stop: what was found is not entered
                                             (progn (,(h "HW-RUN-MOVE") k) 0)
                                             (let* ((msr0 (ppu-msr cpu))
                                                    (ran (with-rec-entries (ppu cpu)
                                                           (host-code-run-chain-wide (aref *rec-entry* slot) cpu budget))))
                                               (declare (type u64 msr0) (type u32 ran))
                                               (,(h "HW-RUN-MOVE") k)
                                               (when (= (ldb (byte 1 63) (ppu-msr cpu)) 0)
                                                 (setf (ppu-pc cpu) (wrap 32 (ppu-pc cpu))))
                                               (host-rec-count-add +rec-count-entered+ 1)
                                               (when (> ran n) (host-rec-count-add +rec-count-linked+ 1))
                                               (host-rec-count-add +rec-count-ran+ ran)
                                               (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                                               (let ((lcell (host-code-last-cell))
                                                     (npc (ppu-pc cpu)))
                                                 (declare (type u32 lcell) (type u64 npc))
                                                 (when (and (/= lcell +code-full+)
                                                            (= hi20 0)
                                                            (= (ldb (byte 20 40) npc) 0)
                                                            (= (ppu-exc cpu) 0)
                                                            ;; else HW-KICK ended the run: its last cell is right
                                                            (= (ppu-link-ctx cpu) ctx)
                                                            (= ,(h "*HW-MMIO-WRITTEN*") 0)
                                                            (= ,(h "*HW-CODE-DIRTY*") 0)
                                                            (= (logand (logxor msr0 (ppu-msr cpu)) #x9000000000004020)
                                                               0))
                                                   (rec-sys-link-pend k lcell (logxor npc ctx))))
                                               ran)))
                                      `(progn
                                         (setq ,(h "*HW-MMIO-WRITTEN*") 0
                                               *rec-hw-base-i* ,(h "*SLICE-I*")
                                               *rec-entered* (+ *rec-entered* 1))
                                         (,(h "HW-RUN-MOVE") k)
                                         (if (and (/= ,(h "*SMP-ON*") 0) (/= (ppu-mmu-gen cpu) mg))
                                             (progn (,(h "HW-RUN-MOVE") k) 0)
                                             (let ((ran (with-rec-entries (ppu cpu)
                                                          (host-code-run-wide (aref *rec-entry* slot) cpu))))
                                                 (declare (type u32 ran))
                                                 (,(h "HW-RUN-MOVE") k)
                                                 (when (= (ldb (byte 1 63) (ppu-msr cpu)) 0)
                                                   (setf (ppu-pc cpu) (wrap 32 (ppu-pc cpu))))
                                                 (rec-count-run slot ran)
                                                 ran))))
                                 (progn (rec-sys-link-forget k) 0)))))))))

           (defun ,(h "HW-CPU-BLOCK-SAY") ()
             (when (>= ,(find-symbol "*FMT-VERBOSE*" :lib) 1)
               (host-write-string "run: code lines written ") (host-write-udec ,(h "*HW-CODE-WRITES*"))
               (host-write-string ", page/gen remaps ") (host-write-udec *rec-sys-pa-miss*)
               (host-write-string ", chained runs ") (host-write-udec (rec-linked))
               (host-write-string ", cells unlinked ") (host-write-udec *rec-unlinked*)
               (host-newline)
               (host-write-string "run: flushes of both threads' TLBs ")
               (host-write-udec (+ (aref ,(h "*HW-FLUSHES*") 0) (aref ,(h "*HW-FLUSHES*") 1)))
               (host-write-string ", those that waited for the other thread's run ")
               (host-write-udec (+ (aref ,(h "*HW-FLUSH-WAITS*") 0) (aref ,(h "*HW-FLUSH-WAITS*") 1)))
               (host-newline))
             nil))))))

;; a program that writes its own code says so by icbi, a line at a time (branch.lisp, CODE-LINE-GONE)
(defmacro define-ppc-icache ()
  ;; a machine with its bus under the fetches watches the stores to its code itself: its icbi calls nothing
  (unless (or (rec-ppc-declared-p) (rec-hw "HW-CPU-BLOCK"))
    `(progn
       (define-rec-lines-gone ,(model-prop (isa-model 'ppu) :cache-line) 4)
       (defun isa.ppc::code-line-gone (ea)
         (declare (type (unsigned-byte 64) ea))
         (unless (= *rec-enabled* 0) (rec-code-line-gone ea))
         (if (= *rec-stale* 0) 0 1)))))
(define-ppc-icache)

(define-hw-block)
