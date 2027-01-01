;;;; mips.lisp - a MIPS model's blocks on a host of the x86 family: emitters, branches, loads, the load delay.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; BY HAND (#4379): a processor's glue to its recompiler. Wanted: one form, as DEFINE-REC-M68K-MACHINE is.
;;;;
;;;; The glue of a MIPS CPU (src/isa/mips) on every host of the x86 family,
;;;; whichever model the machine's CPU is (the build model's :cpu,
;;;; XSPE_MACHINE_CPU: the N64's VR4300, the PS1's R3000A). A host's own
;;;; part is its register map (mipsx86m.lisp: a guest register a host
;;;; register; mipsi386m.lisp: a register as two 32-bit halves) and the few
;;;; places below where the hosts differ, each a REC-HOST-CASE: a register's
;;;; offset and a branch's link. A machine's own part is its file of src/rec
;;;; (n64.lisp, or what it declares, cpuloop.lisp, loaded after this one): where code and memory are
;;;; in its map (REC-PHYS, REC-FETCH, REC-MEM-READ), the step entry that a
;;;; block calls the interpreter through (REC-STEP), and its run loop. The
;;;; emitters come from the isel plans of the host's pair for the model
;;;; (src/isel/guest-mips.lisp: MIPS-REC-ROWS and the others,
;;;; by the host's key and the model); an instruction with none runs in the
;;;; interpreter, called from the block (emit.lisp, rec-emit-fallback). The
;;;; rest of src/rec is guest-neutral.
;;;;
;;;; Blocks and the delay slot. A block is straight code up to a branch
;;;; with a static target and its delay slot (below, "The branch at a
;;;; block's end"); no block holds another instruction that writes the flow
;;;; of control (JR, JALR, ERET: npc, nnpc, the taken flag, the pc), and on
;;;; the VR4300 none moves to or from the system coprocessor (MFC0, MTC0:
;;;; Count is exact when one reads it) or works on the TLB or the caches:
;;;; REC-OUTSIDE-P, from what each one writes (its symexec). The run loop
;;;; steps those itself, and an instruction in a delay slot when it starts
;;;; there (bd), so a block always starts with npc = pc + 4 (and nnpc, as
;;;; the step leaves it: emit.lisp's REC-NPC-SYNC).
;;;;
;;;; The load delay (a model with :load-delay, the R3000A; exec.lisp's
;;;; header). A load puts its value in flight (ldr, ldv) and the next
;;;; instruction still reads the register's old value; the value lands after
;;;; that instruction, unless it wrote the register itself. A block starts
;;;; with no load in flight (the run loop's test). The translator knows
;;;; which instruction put a value in flight (a load, MFC0, MFC2: REC-
;;;; INFLIGHT, its register a field) and what the next one writes
;;;; (REC-WRITES-GPR, as the step's M-EXECUTE-W tells it), so the landing is
;;;; code after the next instruction when that one is native (REC-LAND),
;;;; and the interpreter's when it is not: the state holds ldr, ldv and lfv
;;;; between two instructions as the step leaves them.
;;;;
;;;; A second MIPS guest of a build (the N64's RSP, on x86-64: its map and
;;;; glue are the machine's files for the host, n64x86m.lisp and
;;;; n64x86.lisp) takes its emitters and its branches with their delay
;;;; slots from the two macros the CPU's are made with,
;;;; DEFINE-MIPS-EMITTERS and DEFINE-MIPS-BLOCK-GLUE, its functions named
;;;; from its prefix (the CPU's rec: REC-NATIVE, REC-EMIT-ONE..., the hooks
;;;; block.lisp calls); what differs is its own: its accesses (the RSP's
;;;; loads and stores in its DMEM, a window: src/isel/guest-mips.lisp), and
;;;; code addresses that wrap at its 4 KiB IMEM (the context's
;;;; *REC-PC-MASK*).

(in-package :rec)

;;; ---- the model the recompiler runs ---------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-mips-model ()
    "the MIPS model the recompiler runs: the build's CPU (the build model's
     :cpu, XSPE_MACHINE_CPU in the machine's machine.cmake), a keyword"
    (let ((cpu (getf (find-model 'build nil) :cpu)) (models (isa.mips::mips-models)))
      (unless (member cpu models)
        (error "the MIPS recompiler runs the build's CPU, :cpu ~S of the build model (XSPE_MACHINE_CPU): ~
                not one of the build's MIPS models ~S" cpu models))
      cpu))

  (defun rec-mips-isa () (isa.mips::mips-model-isa (rec-mips-model)))

  (defun rec-mips-isas ()
    "the ISAs of the MIPS CPUs whose code this build makes blocks of: the CPU's, then those of the build model's
     :rec-also (\"A second CPU of the machine\", below)"
    (cons (rec-mips-isa) (mapcar #'isa.mips::mips-model-isa (getf (find-model 'build nil) :rec-also))))

  (defun rec-mips-isel-host ()
    "the isel key of the host's pair (src/isel/guest-mips.lisp, DEFINE-MIPS-REC-HOST)"
    (host-layer (rec-host-key) :isel-host)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-control-test (isa test)
    (let ((core::*isa-context* isa)) (core::static-value test nil)))

  (defun mips-load-delay (isa)
    (let ((ld (getf (find-control isa) :load-delay)))
      (and ld (mips-control-test isa (getf ld :when t)) ld)))

  (defun mips-control-off (place &optional carried)
    "The offset of a control place. Check that a boundary flag is in :carried."
    (when (and carried (not (member place (getf (find-control 'isa.mips::mips) :carried) :test #'equal)))
      (error "MIPS: missing carried place ~S" place))
    `(slot-offset isa.mips::mips ,(state-slot 'isa.mips::mips (car place)))))

(defmacro rec-with-load-delay (&body forms)
  "FORMS where the CPU whose block is being written has a load delay"
  (let* ((isas (rec-mips-isas)) (with (remove-if-not #'mips-load-delay isas)))
    (cond ((null with) nil)
          ((= (length with) (length isas)) `(progn ,@forms))
          (t `(when (or ,@(mapcar (lambda (isa) `(= *rec-cpu* ,(position isa isas))) with)) ,@forms)))))

;; A link follows a completed slot. Only the load can still be in
;; flight. Its carried register must be zero and even a load to r0
;; must have left the step's copy equal to the pending value.
(defmacro rec-load-boundary (cpu &key emit)
  (let* ((ld (some #'mips-load-delay (rec-mips-isas)))
         (reg (getf ld :reg)) (copy (getf ld :copy)) (value (getf ld :value)))
    (cond ((null ld) (error "REC-LOAD-BOUNDARY requires a declared load delay"))
          ;; emitted: link-guard accumulator nonzero unless no load is in flight and lfv is ldv
          (emit
           `(progn
              (rec-guard-begin-diff64 ,(mips-control-off copy) ,(mips-control-off value))
              (rec-guard-or-slot8 ,(mips-control-off reg t))))
          ;; REC-BOUNDARY-CLEAR-P already checks every carried register.
          (t `(= (,(car copy) ,cpu) (,(car value) ,cpu))))))

;; A second MIPS guest of the build (the N64's RSP, its glue the machine's
;; file for the host: n64x86.lisp) takes the emitters and the branches of
;; this file through the same two macros, DEFINE-MIPS-EMITTERS and
;; DEFINE-MIPS-BLOCK-GLUE, its functions named from its prefix (the CPU's is
;; rec: block.lisp's hooks) and made from its own model's ISA
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-decoder (isa)
    "the decoder of the MIPS model whose ISA is ISA (exec.lisp, DEFINE-MIPS-CPU)"
    (intern (format nil "~A-DECODE" (symbol-name isa)) :isa.mips))

  (defun mips-rec-name (prefix &rest parts)
    "the symbol PREFIX-PARTS... of a guest's glue"
    (intern (format nil "~A-~{~A~}" (symbol-name prefix) parts) :rec)))

;;; ---- a second CPU of the machine ------------------------------------------------------------------
;;;
;;; A machine may have another CPU of this family beside its main one (the PS2's IOP, an R3000A beside the R5900), its
;;; code in blocks of the same table. The build model's :rec-also names its model (XSPE_MACHINE_REC_ALSO in the
;;; machine's machine.cmake), and it has a register map of its own, keyed by that name (its GPRs may be narrower). A
;;; block's key says whose it is: bit 32, above a MIPS CPU's 32-bit address, is the CPU's place in REC-MIPS-ISAS, so
;;; the two never find each other's blocks, and an exit goes on only into a block of its own CPU: a cell is filled by
;;; the run loop of the CPU whose exit it is. REC-BLOCK-BEGIN sets *REC-CPU* from the key, and the translation of the
;;; block follows it: what this file makes from a model's description is made for each CPU (R5900-REC-NATIVE and
;;; R3000A-REC-NATIVE), and the name that the rest calls (REC-NATIVE) takes the one of *REC-CPU*
;;; (DEFINE-MIPS-CPU-PARTS). A machine's own hooks do the same (DEFINE-REC-BY-CPU: REC-FETCH, REC-MEM-READ). Nothing of
;;; it is asked when a block runs. In a build with one CPU there is one of each, under the name itself.

(declaim (type u8 *rec-cpu*))
(defparameter *rec-cpu* 0 "whose block is being written: the CPU's place in REC-MIPS-ISAS (above)")

(defmacro rec-key-cpu (key)
  "the CPU a block of KEY is of (above)"
  (if (cdr (rec-mips-isas)) `(ldb (byte 1 32) ,key) 0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (cddr (rec-mips-isas))
    (error "the MIPS recompiler takes one CPU beside the build's, a bit of a block's key: :rec-also ~S"
           (getf (find-model 'build nil) :rec-also)))

  (defun mips-cpu-prefix (k)
    "the prefix of what is made for the K-th CPU of REC-MIPS-ISAS: rec in a build of one"
    (let ((isas (rec-mips-isas)))
      (if (cdr isas) (mips-rec-name (nth k isas) "REC") 'rec)))

  (defun mips-cpu-map (isa)
    "the key of the register map of the CPU whose ISA is ISA: the CPU's is the family's"
    (if (eq isa (rec-mips-isa)) :mips (intern (symbol-name isa) :keyword)))

  (defun rec-by-cpu-form (name names args sel)
    "a function NAME of ARGS (its lambda list, declarations after it) that calls the one of NAMES, one for each CPU of
     the build, at SEL"
    (destructuring-bind (ll &rest decls) args
      (let ((calls (mapcar (lambda (n isa) (declare (ignore isa)) (cons n ll)) names (rec-mips-isas))))
        `(defun ,name ,ll
           ,@decls
           ,(if (cdr calls)
                `(case ,sel ,@(loop for (c . more) on calls for k from 0 collect (list (if more k t) c)))
                (first calls))))))

  (defun mips-cpu-dispatch (parts)
    "for each function that every one of PARTS (the expansions for each CPU) defines under its prefix, REC-X of
     *REC-CPU*'s (REC-BLOCK-BEGIN's: of its key, which it sets *REC-CPU* from); an instruction's own (P-NATIVE/ADD)
     only its part calls"
    (let ((tables (loop for part in parts for k from 0
                        for p = (format nil "~A-" (symbol-name (mips-cpu-prefix k)))
                        collect (loop for f in (cdr part)
                                      when (and (consp f) (eq (car f) 'defun) (not (find #\/ (symbol-name (second f)))))
                                        collect (cons (subseq (symbol-name (second f)) (length p)) f)))))
      (loop for (suffix nil name ll . body) in (first tables)
            for names = (cons name (mapcar (lambda (tab)
                                             (or (third (assoc suffix tab :test #'string=))
                                                 (error "~A is made for one MIPS CPU of the build and not for the other"
                                                        name)))
                                           (rest tables)))
            for types = (loop for f in body
                              when (and (consp f) (eq (car f) 'declare))
                                append (remove 'type (cdr f) :key #'car :test-not #'eq))
            collect (rec-by-cpu-form (mips-rec-name 'rec suffix) names (list ll (cons 'declare types))
                                     (if (string= suffix "BLOCK-BEGIN") '(rec-key-cpu key) '*rec-cpu*))))))

(defmacro define-mips-cpu-parts (macro &rest args)
  "MACRO, a definition from a MIPS model's description (:isa, :prefix), for each CPU of the build (above)"
  (let ((parts (loop for isa in (rec-mips-isas) for k from 0
                     collect (macroexpand-1 `(,macro :isa ',isa :prefix ,(mips-cpu-prefix k) ,@args)))))
    (if (cdr parts)
        `(progn ,@parts ,@(mips-cpu-dispatch parts))
        (first parts))))

(defmacro define-rec-by-cpu (name (&rest names) &rest args)
  "NAME, a hook of a machine that has a second CPU: the function of NAMES, one a CPU, of the block being written (the
   first in a build of one). ARGS: the lambda list, then its declarations"
  (rec-by-cpu-form name names args '*rec-cpu*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-plan-place (slot)
    "the control place SLOT is (nnpc, ldv), nil for another"
    (let* ((c (find-control 'isa.mips::mips))
           (value (getf (getf c :load-delay) :value)))
      (dolist (place (list (getf c :nnpc) value))
        (when (and place (core::same-name-p slot (state-slot 'isa.mips::mips (car place))))
          (return-from mips-plan-place place)))
      nil))

  (defun mips-limb-bits () (host-layer (rec-host-key) :word-bits)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun mips-slot-limb (slot)
    "-> (values file k): SLOT as limb K of the register of FILE, a file of one register of the state
     (DEFREGS), its name the file's (limb 0) or WIDE-HI-NAME's of it; nil when SLOT is no such place"
    (let* ((name (symbol-name slot)) (n (length name))
           (files (remove-if #'rf-count (find-regs 'isa.mips::mips)))
           (file (lambda (base) (find base files :key (lambda (r) (symbol-name (rf-name r))) :test #'string=))))
      (cond ((funcall file name) (values (funcall file name) 0))
            ((and (> n 3) (string= "-HI" (subseq name (- n 3))) (funcall file (subseq name 0 (- n 3))))
             (values (funcall file (subseq name 0 (- n 3))) 1))
            (t (let ((at (loop for i downfrom (- n 2) to 0
                               when (and (char= (char name i) #\-) (char= (char name (1+ i)) #\L))
                                 return i)))
                 (when (and at (> (- n at) 2) (every #'digit-char-p (subseq name (+ at 2)))
                            (funcall file (subseq name 0 at)))
                   (values (funcall file (subseq name 0 at)) (parse-integer name :start (+ at 2)))))))))

  (defun mips-slot-known-p (slot)
    "does a plan's (:slot SLOT) name a place of the state (REC-STATE-OFF)?"
    (and (or (mips-plan-place slot) (mips-slot-limb slot)) t)))

;;; ---- the emitters, from the host pair's plans ------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-writes-names (insn)
    "the symbol names in what INSN writes (its symexec), and in its places"
    (let ((out nil))
      (labels ((walk (x) (cond ((symbolp x) (pushnew (symbol-name x) out :test #'string=))
                               ((consp x) (walk (car x)) (walk (cdr x))))))
        (walk (mips-writes insn)))
      out))

  (defun mips-control-names (isa keys)
    (let ((c (find-control isa)))
      (loop for key in keys collect (symbol-name (car (getf c key))))))

  (defun mips-outside-p (insn)
    "does instruction INSN write the flow of control, or (the VR4300) move to
     or from COP0, or work on the TLB or the caches (header)? An exception's
     record (BadVAddr, Cause) and a store (what symexec cannot tell: memory)
     are not: the interpreter runs them in a block, which it leaves on an
     exception (REC-STEP)"
    (let* ((isa (insn-isa insn)) (model (find-model (isa-model isa))))
      (intersection (mips-writes-names insn)
                    (append (mips-control-names isa '(:npc :nnpc :taken :pc))
                            (mapcar #'symbol-name (getf model :serial-effects)) '("NULLIFY"))
                    :test #'string=)))

  (defun mips-static-code (e insn)
    "E, an expression of INSN's fields and of the pc its semantics read
     ((mips-pc cpu), (mips-npc cpu): MIPS-BRANCH-INFO), as code of the
     variables INSN (the word), PC and NPC"
    (let ((x e))
      (loop for (f pos w) in (insn-fields insn)
            do (setq x (subst `(ldb (byte ,w ,pos) insn) f x)))
      (subst 'pc '(isa.mips:mips-pc cpu) (subst 'npc '(isa.mips:mips-npc cpu) x :test #'equal) :test #'equal)))

  (defun mips-field-code (f insn)
    "field F of INSN as code of INSN (the word); a number as it is"
    (if (integerp f)
        f
        (let ((d (or (find f (insn-fields insn) :key #'first) (error "~A: ~S is no field" (insn-name insn) f))))
          `(ldb (byte ,(third d) ,(second d)) insn))))

  ;; The derived pair's plans (isel's DEFINE-AUTO-PAIR: every instruction of the model searched, sampled and
  ;; proved by the generic front, no list): an instruction's native emitter takes them, and a branch's
  ;; condition its (:branch T 1 likely) plan. What the block's own glue runs stays its: the loads and stores
  ;; (the machine's map: REC-MEM-READ, REC-MEM-WRITE and its write tracking), a branch's target, delay slot,
  ;; link and likely skip, and a register jump.
  (defun mips-auto-rows (isa key)
    "((name variant ...) ...): the auto pair's plans of ISA onto host KEY, nil when the build has none"
    (isel:auto-pair-plans-for isa key))

  (defun mips-static-expr-p (x)
    "is X a compile-time expression (no runtime state keywords like :rf/:slot/:reg)?"
    (cond ((atom x) t)
          ((keywordp (car x)) nil)
          (t (every #'mips-static-expr-p (cdr x)))))

  (defun mips-plan-leaves-ok-p (plan)
    "does every leaf of PLAN read a place the block's state names: a GPR, a register of a MIPS file, a
     state slot (MIPS-SLOT-KNOWN-P) or a value of the fields? (A plan is a graph: a shared part is asked once)"
    (flet ((known-p (x)
             (or (not (and (consp x) (keywordp (car x))))
                 (eq (car x) :reg)
                 (and (eq (car x) :slot) (mips-slot-known-p (second x)))
                 ;; narrow flag slot in VMX/SPU word 0: (ash (:slot S) 96)
                 (and (eq (car x) 'ash) (eql (third x) 96) (consp (second x))
                      (eq (car (second x)) :slot) (mips-slot-known-p (second (second x))))
                 ;; a register of a file of the state, or of a :join view (gprq: gen.lisp's GEN-JOIN)
                 (and (eq (car x) :rf) (cddr x) (mips-static-expr-p (third x))
                      (core::regs-file 'isa.mips::mips (second x) nil) t))))
      (not (core::dag-some (lambda (p) (and (eq (car p) :leaf) (not (known-p (second p))))) plan))))

  (defun mips-inflight-native-p (i)
    "may instruction I's plan write its value in flight itself: it puts one (SET-REG-LOAD) and reads no GPR, so
     the value in flight before it may land first (the block's glue, P-NATIVE-LANDED)"
    (labels ((reads-reg-p (e) (cond ((atom e) nil) ((eq (car e) :reg) t) (t (some #'reads-reg-p e)))))
      (and (mips-inflight-rt i)
           (notany (lambda (w) (reads-reg-p (cdr w))) (isel::mips-writes i)))))

  (defun mips-auto-native-variants (row &optional inflight)
    "ROW's (MIPS-AUTO-ROWS) variants whose writes a native emitter commits, a GPR's word, a state slot's
     (REC-STATE-OFF), a flat memory store (:store: dedicated data memory outside code-watched RAM, such as
     VU0 DMEM and RSP DMEM; bus and window stores are taken by MIPS-AUTO-TAKEN first), a declared call and
     the trap conditions (:trap), and whose plans read the block's state; nil when one of its variants
     writes anything else (a branch's goal: the block's glue)"
    (let ((ok (lambda (v)
                (every (lambda (w)
                         (and (case (caar w)
                                ((:gpr :gpr-then :trap :store) t)
                                ;; a register of a file of the state, or of a :join view (gprq: GEN-JOIN)
                                (:rf (mips-plan-leaves-ok-p (list :leaf (car w))))
                                ;; a value in flight's place too, for an instruction that MIPS-INFLIGHT-NATIVE-P
                                (:slot (and (or inflight (not (mips-plan-place (second (car w)))))
                                            (mips-slot-known-p (second (car w)))))
                                ;; a call the semantics declares (DEFCALL), and its arguments (GEN-VARIANT)
                                ((:call :call-arg) t)
                                (t nil))
                              (or (eq (caar w) :call) (mips-plan-leaves-ok-p (cdr w)))))
                       (third v)))))
      (and (every ok (cdr row)) (cdr row))))

  (defun mips-auto-branch-variants (row)
    "the variants of ROW (MIPS-AUTO-ROWS), a delay-slot branch's, as the block's condition plans: each one's
     (:branch T 1 likely) write, the condition 0 or 1, to nnpc (MIPS-REC-BRANCH-WRITES'
     place), keeping any (:trap) check (COP1 unusable) and leaving its links (the glue's) out; nil when a
     variant has no such write or another one"
    (let ((out (loop for v in (cdr row)
                     for b = (find :branch (third v) :key #'caar)
                     for tr = (find :trap (third v) :key #'caar)
                     collect (and b (every (lambda (w) (member (caar w) '(:branch :trap :gpr :gpr-then))) (third v))
                                  (mips-plan-leaves-ok-p (cdr b))
                                  (or (null tr) (mips-plan-leaves-ok-p (cdr tr)))
                                  (list (first v) (second v)
                                        (append (and tr (list tr)) (list (cons (list :slot 'nnpc 32) (cdr b))))
                                        (fourth v))))))
      (and out (every #'identity out) out)))

  (defun mips-auto-branch-info (row)
    "(:cond :auto :target V :links nil :likely L) from an auto-pair delay-slot branch row whose
     (:branch T 1 L) write has a static target and no links (e.g. VR4300 BC1*, which carries a COP1-unusable
     trap and so is skipped by MIPS-BRANCH-INFO); nil otherwise"
    (let ((target nil) (likely nil) (ok (consp (cdr row))))
      (dolist (v (cdr row))
        (let ((b (find :branch (third v) :key #'caar)))
          (if (and b (eql (third (car b)) 1)
                   (notany (lambda (w) (member (caar w) '(:gpr :gpr-then))) (third v))
                   (or (null target) (and (equal target (second (car b))) (eq likely (fourth (car b))))))
              (setq target (second (car b)) likely (fourth (car b)))
              (setq ok nil))))
      (when (and ok target (consp target) (eq (car target) 'wrap) (eql (second target) 32) (consp (third target)))
        (let* ((inner (third target))
               (v (if (and (symbolp (car inner)) (string= (symbol-name (car inner)) "VR4300-PC-TARGET"))
                      (third inner)
                      target)))
          (when (and v (mips-static-expr-p v))
            (list :cond :auto :target (subst '(isa.mips:mips-pc cpu) 'isel::pc v)
                  :links nil :likely likely))))))

  (defun mips-vaddr (insn)
    "the virtual address a load or store INSN accesses, as code of INSN (the
     word) and CPU: the address its VR4300-TRANSLATE effect translates (a
     model with :translate), or the one its access of the machine's bus
     names (the R3000A's; an unaligned access's word); nil for an
     instruction with no access"
    (let* ((isa (insn-isa insn))
           (canon (when (isel::guest-predicate-carried-p isa insn)
                    (loop for (cval) in (isel::guest-predicate-carried-cases isa insn)
                          for c = (and cval (isel::guest-predicate-canon isa insn cval))
                          when (and c (or (isel:mips-load-info insn c) (isel:mips-store-info insn c)))
                            return c)))
           (writes (mips-writes insn (isel::guest-assumptions insn) canon))
           (translate (getf (find-model (isa-model isa)) :address-translation))
           (tr (cdr (find-if (lambda (w) (and (consp (car w)) (eq (car (car w)) :effect)
                                              (eq (second (car w)) translate)))
                            writes)))
          (bus nil))
      (labels ((find-bus (e)
                 (cond ((or (atom e) bus))
                       ((and (symbolp (car e)) isa.mips::*mips-bus* (consp (cdr e))
                             (let ((n (symbol-name (car e))) (p (symbol-name isa.mips::*mips-bus*)))
                               (and (> (length n) (length p)) (string= p (subseq n 0 (length p)))
                                    (or (search "-READ" n) (search "-WRITE" n)))))
                        (setq bus (second e)))
                       (t (mapc #'find-bus e)))))
        (mapc (lambda (w) (find-bus (cdr w))) writes))
      ;; a model that translates its addresses (:translate) names them in its translation only
      (let ((x (cond ((and (consp tr) (not (eq tr :unknown))) (third tr))
                     ((not translate) bus))))
        (when x
          (loop for (f pos w) in (insn-fields insn)
                do (setq x (subst `(aref (isa.mips::mips-gpr cpu) (ldb (byte ,w ,pos) insn)) (list :reg f) x
                                  :test #'equal)
                         x (subst `(ldb (byte ,w ,pos) insn) f x)))
          x))))

  (defun mips-gpr-written (i)
    "the GPR instruction I writes (or puts in flight), as code of INSN (the
     word), 0 for none: the step's M-EXECUTE-W leaf (exec.lisp)"
    (let ((writes (isa.mips::mips-body-gpr-writes (isa.mips::mips-expand-own (insn-body i) (insn-isa i)))))
      (cond ((null writes) 0)
            ((cdr writes) (error "~A writes more than one GPR (~S): the load delay needs one" (insn-name i) writes))
            (t (mips-field-code (car writes) i)))))

  (defun mips-inflight-rt (i)
    "the GPR instruction I puts a value in flight to (a load, MFC0, MFC2), as
     code of INSN, or nil when it puts none: its body's SET-REG-LOAD (and a
     load in flight written out, (setf (mips-ldr cpu) n ...)), read as the
     step reads what an instruction writes (exec.lisp, MIPS-EXPAND-OWN)"
    (let ((out nil) (reg (getf (mips-load-delay (insn-isa i)) :reg)))
      (labels ((walk (x)
                 (when (and (consp x) (not (eq (car x) 'quote)) (null (cdr (last x))))
                   (cond ((and (eq (car x) 'isa.mips::set-reg-load) (symbolp (second x))
                               (string= (symbol-name (second x)) "GPR"))
                          (pushnew (third x) out :test #'equal))
                         ((and (eq (car x) 'setf) (equal (second x) reg))
                          (pushnew (third x) out :test #'equal)))
                   (mapc #'walk x))))
        (walk (isa.mips::mips-expand-own (insn-body i) (insn-isa i))))
      (when (cdr out) (error "~A puts more than one GPR in flight (~S)" (insn-name i) out))
      (and out (mips-field-code (car out) i))))

  (defun mips-parts-fit-p (i &rest parts)
    "does each of PARTS, (proved variants . glue-reserved scratch registers) of the instruction I, have a variant that
     fits? What the emitters leave out is said (REC-SAY-UNFIT)"
    (let ((fit t))
      (loop for (variants . held) in parts
            do (let ((*rec-gen-held-temps* held)) (unless (rec-say-unfit i variants) (setq fit nil))))
      fit))

  (defun load-defs (isa prefix)
    "the loads a block runs natively (the pair's :loads plans), PREFIX's:
     P-LOAD-BITS (the access's bits, 0 none), P-LOAD-ADDR (the address
     plans, into the kept registers the machine's REC-MEM-READ reads),
     P-LOAD-VALUE (the value plans, the loaded bits as (:reg +LOADED-REG+),
     with (:reg +LOADED-HIGH-REG+) their high word on a host that holds them
     as halves: to the
     register, or into flight, (:slot ldv 64))"
    (let ((defs nil) (bits nil) (addrs nil) (values nil) (highs nil) (decode (mips-decoder isa)))
      (dolist (row (isel:mips-rec-load-variants (rec-mips-isel-host) isa))
        (destructuring-bind (name n avs vvs) row
          (let ((i (find-insn isa name)) (held (if (and (= (mips-limb-bits) 32) (= n 64)) 2 1)))
            (when (mips-parts-fit-p i (list* avs 0) (list* vvs held))
              (let* ((k (insn-index i))
                     (info (isel:mips-load-info i))
                     (high (getf info :high))
                     (dest (getf info :dest))
                     (fa (mips-rec-name prefix "LOAD-ADDR/" (symbol-name name)))
                     (fv (mips-rec-name prefix "LOAD-VALUE/" (symbol-name name))))
                (push (gen-emitter fa i avs) defs)
                (let ((*rec-gen-held-temps* held))
                  (push (gen-emitter fv i vvs) defs))
                (push `(,k ,n) bits)
                (push `(,k (,fa insn emit)) addrs)
                (push `(,k (,fv insn emit)) values)
                ;; (:rf FILE field): its register's 64 bits in the state (0 when destination is r0/vf0)
                (when high
                  (let ((reg (mips-field-code (third high) i)))
                    (push (if (or (getf info :high-zero) (and (symbolp dest) (eq (third high) dest)))
                              `(,k (let ((r ,reg))
                                     (declare (type u32 r))
                                     (if (= r 0) 0 (+ (slot-offset isa.mips::mips ,(second high)) (* 8 r)))))
                              `(,k (+ (slot-offset isa.mips::mips ,(second high)) (* 8 ,reg))))
                          highs))))))))
      `(,@(nreverse defs)
        (defun ,(mips-rec-name prefix "LOAD-HIGH") (insn)
          "a 128-bit load's high 64 bits: the state offset of the register they go to (MIPS-LOAD-INFO's :high),
           0 none"
          (declare (type u32 insn) (ignorable insn))
          (case (,decode insn) ,@(nreverse highs) (t 0)))
        (defun ,(mips-rec-name prefix "LOAD-BITS") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse bits) (t 0)))
        (defun ,(mips-rec-name prefix "LOAD-ADDR") (insn emit)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse addrs) (t nil)))
        (defun ,(mips-rec-name prefix "LOAD-VALUE") (insn emit)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse values) (t nil))))))

  (defun store-defs (isa prefix)
    "the stores a block runs natively (the pair's store plans, isel's MIPS-REC-STORE-VARIANTS), PREFIX's: P-STORE-BITS
     (the access's bits, 0 none), P-STORE-ADDR (the address plans, into (:keep 0), which the machine's
     REC-MEM-WRITE tests), P-STORE-VALUE (the value plans, into (:keep 1)), P-STORE-HIGH (a 128-bit
     store's high 64 bits, a register of a file the plans do not hold: its offset in the state, 0 none),
     and P-STORE-RMW (1 for read-modify-write stores such as SWL/SWR/SDL/SDR, 0 otherwise)"
    (let ((defs nil) (bits nil) (addrs nil) (values nil) (highs nil) (rmws nil) (decode (mips-decoder isa)))
      (dolist (row (isel:mips-rec-store-variants (rec-mips-isel-host) isa))
        (destructuring-bind (name n avs vvs) row
          (let* ((i (find-insn isa name))
                 (info (isel:mips-store-info i))
                 (held (if (getf info :rmw) 2 1)))
            (when (mips-parts-fit-p i (list* avs 0) (list* vvs held))
              (let* ((k (insn-index i))
                     (high (getf info :high))
                     (fa (mips-rec-name prefix "STORE-ADDR/" (symbol-name name)))
                     (fv (mips-rec-name prefix "STORE-VALUE/" (symbol-name name))))
                (push (gen-emitter fa i avs) defs)
                (let ((*rec-gen-held-temps* held))
                  (push (gen-emitter fv i vvs) defs))
                (push `(,k ,n) bits)
                (push `(,k (,fa insn emit)) addrs)
                (push `(,k (,fv insn emit)) values)
                (when (getf info :rmw) (push `(,k 1) rmws))
                ;; (:rf FILE field): its register's 64 bits in the state
                (when high
                  (push `(,k (+ (slot-offset isa.mips::mips ,(second high)) (* 8 ,(mips-field-code (third high) i))))
                        highs)))))))
      `(,@(nreverse defs)
        (defun ,(mips-rec-name prefix "STORE-BITS") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse bits) (t 0)))
        (defun ,(mips-rec-name prefix "STORE-ADDR") (insn emit)
          (declare (type u32 insn) (ignorable insn emit))
          (case (,decode insn) ,@(nreverse addrs) (t nil)))
        (defun ,(mips-rec-name prefix "STORE-VALUE") (insn emit)
          (declare (type u32 insn) (ignorable insn emit))
          (case (,decode insn) ,@(nreverse values) (t nil)))
        (defun ,(mips-rec-name prefix "STORE-HIGH") (insn)
          (declare (type u32 insn) (ignorable insn))
          (case (,decode insn) ,@(nreverse highs) (t 0)))
        (defun ,(mips-rec-name prefix "STORE-RMW") (insn)
          (declare (type u32 insn) (ignorable insn))
          (case (,decode insn) ,@(nreverse rmws) (t 0))))))

  (defun guard-defs (isa prefix)
    "P-ACCESS-GUARDED-P (does a load or store trap on state alone, as a coprocessor's use?) and P-ACCESS-GUARD (that
     trap's plan into (:keep 0), nonzero where it traps; EMIT nil counts). A guarded one with no plan is refused"
    (let ((defs nil) (guards nil) (decode (mips-decoder isa)) (key (rec-mips-isel-host)))
      (dolist (i (isa-insn-list isa))
        (let* ((info (or (isel:mips-load-info i) (isel:mips-store-info i)))
               (traps (remove-if-not #'core:state-trap-p (getf info :traps))))
          (when traps
            (let* ((fn (mips-rec-name prefix "ACCESS-GUARD/" (symbol-name (insn-name i))))
                   (c (if (cdr traps) `(or ,@traps) (first traps)))
                   (variants (isel::with-mips-rec-leaves (key i)
                               (let ((plan (funcall (isel::mips-rec-host key isa :cond) i c)))
                                 (and plan (isel::mips-rec-search key i (list (cons '(:keep 0) plan)))))))
                   (fits (rec-say-unfit i variants)))
              (when fits (push (gen-emitter fn i variants) defs))
              (push `(,(insn-index i) ,(if fits `(progn (,fn insn emit) t) :none))
                    guards)))))
      (setq guards (nreverse guards))
      `(,@(nreverse defs)
        (defun ,(mips-rec-name prefix "ACCESS-GUARDED-P") (insn)
          (declare (type u32 insn) (ignorable insn))
          (case (,decode insn) (,(mapcar #'first guards) t) (t nil)))
        (defun ,(mips-rec-name prefix "ACCESS-GUARD") (insn emit)
          (declare (type u32 insn) (ignorable insn emit))
          (case (,decode insn)
            ,@(loop for (k form) in guards unless (eq form :none) collect `(,k ,form))
            (t nil))))))

  (defun vaddr-defs (isa prefix)
    "P-VADDR: the address a load or store accesses (64 bits on the
     VR4300, 32 on the R3000A), 1 for another instruction (no access is at
     an odd address and of a word: never direct, so the caller tells them
     apart by the machine's test)"
    (let ((cases nil))
      (dolist (i (isa-insn-list isa))
        (let ((v (mips-vaddr i)))
          (when v (push `(,(insn-index i) (wrap 64 ,v)) cases))))
      `((defun ,(mips-rec-name prefix "VADDR") (insn cpu)
          (declare (type u32 insn) (type isa.mips::mips cpu))
          (case (,(mips-decoder isa) insn) ,@(nreverse cases) (t 1))))))

  (defun delay-defs (isa prefix)
    "a model with a load delay: P-INFLIGHT (32 + the GPR an instruction
     puts a value in flight to, r0 too; 0 none) and P-WRITES-GPR (the GPR
     it writes, its own load's included, 0 none); in another model both are
     0"
    (let ((rts nil) (ws nil))
      (when (mips-load-delay isa)
        (dolist (i (isa-insn-list isa))
          (let ((rt (mips-inflight-rt i)) (w (mips-gpr-written i)))
            (when rt (push `(,(insn-index i) (+ 32 ,rt)) rts))
            (unless (eql w 0) (push `(,(insn-index i) ,w) ws)))))
      `((defun ,(mips-rec-name prefix "INFLIGHT") (insn)
          (declare (type u32 insn) (ignorable insn))
          (case (,(mips-decoder isa) insn) ,@(nreverse rts) (t 0)))
        (defun ,(mips-rec-name prefix "WRITES-GPR") (insn)
          (declare (type u32 insn) (ignorable insn))
          (case (,(mips-decoder isa) insn) ,@(nreverse ws) (t 0))))))

  ;; The direct guest stack (below, "The direct guest stack"): what each instruction does to and through the
  ;; guest's stack pointer, read from its semantics. Made only in a build whose map holds the stack pointer's host
  ;; address (regmap.lisp, :stack-host): elsewhere nothing of it exists.
  (defun mips-unwrap (x)
    (loop while (and (consp x) (eq (car x) 'wrap) (member (second x) '(32 64))) do (setq x (third x)))
    x)

  (defun mips-base-static (e)
    "(field . static) when E is (+ (:reg field) static) under wraps of 32 or 64 bits, else nil"
    (let ((x (mips-unwrap e)))
      (and (consp x) (eq (car x) '+) (= (length x) 3)
           (consp (second x)) (eq (car (second x)) :reg) (symbolp (second (second x)))
           (isel::static-p (third x))
           (cons (second (second x)) (third x)))))

  (defun mips-bus-access (insn)
    "(:n bits :va VA :store-p T-or-nil :value X) of INSN's one access of the machine's bus (*MIPS-BUS*'s READn or
     WRITEn: VA its address, X a store's data lines), in the guest's terms; nil for none or several"
    (let ((found nil))
      (labels ((walk (e)
                 (when (and (consp e) (not (eq (car e) 'quote)))
                   (if (and (symbolp (car e)) isa.mips::*mips-bus*)
                       (let ((n (symbol-name (car e))) (p (format nil "~A-" (symbol-name isa.mips::*mips-bus*))))
                         (loop for (kind . bits) in '(("READ" . 8) ("READ" . 16) ("READ" . 32) ("WRITE" . 8)
                                                      ("WRITE" . 16) ("WRITE" . 32))
                               when (string= n (format nil "~A~A~D" p kind bits))
                                 do (pushnew (list :n bits :va (second e) :store-p (string= kind "WRITE")
                                                   :value (third e))
                                             found :test #'equal))
                         (mapc #'walk (cdr e)))
                       (mapc #'walk e)))))
        (dolist (w (mips-writes insn)) (walk (cdr w))))
      (and found (null (cdr found)) (first found))))

  (defun stack-defs (isa prefix)
    "P-GPR-DEST (the GPR an instruction writes or puts in flight, 0 none, 255 more than one), P-ADD-BASE and
     P-ADD-OFF (an instruction whose one result is a register plus a static value: the register's field, 255
     for another, and the value), P-ACC-BASE, P-ACC-OFF and P-ACC-BITS (an access of the bus at a register
     plus a static offset: the base's field, 255 for another, the offset and the bits) and P-ACC-SRC (a store's
     data register's field, 255 for a load or another)"
    (let ((dests nil) (abase nil) (aoff nil) (bases nil) (offs nil) (bits nil) (srcs nil))
      (dolist (i (isa-insn-list isa))
        ;; a field's width bound: an offset of fields is static (isel's STATIC-P)
        (let* ((isel::*field-widths* (isel:mips-field-widths i))
               (k (insn-index i))
               (d (let ((ws (isa.mips::mips-body-gpr-writes (isa.mips::mips-expand-own (insn-body i) (insn-isa i)))))
                   (cond ((null ws) 0) ((cdr ws) 255) (t (mips-field-code (car ws) i))))))
          (unless (eql d 0) (push `(,k ,d) dests))
          (multiple-value-bind (dest e traps ok) (isel::mips-guest-raw i)
            (let ((bs (and ok dest (null traps) (mips-base-static e))))
              (when bs
                (push `(,k ,(mips-field-code (car bs) i)) abase)
                (push `(,k ,(mips-static-code (cdr bs) i)) aoff))))
          (let* ((acc (mips-bus-access i)) (bs (and acc (mips-base-static (getf acc :va)))))
            (when bs
              (push `(,k ,(mips-field-code (car bs) i)) bases)
              (push `(,k ,(mips-static-code (cdr bs) i)) offs)
              (push `(,k ,(getf acc :n)) bits)
              (when (getf acc :store-p)
                ;; the data lines carry one register (SB and SH drive it on the address's lanes, which the
                ;; machine's bus takes back: its low bits are what memory gets)
                (let ((regs nil))
                  (labels ((walk (e) (cond ((and (consp e) (eq (car e) :reg) (symbolp (second e)))
                                            (pushnew (second e) regs))
                                           ((consp e) (mapc #'walk e)))))
                    (walk (getf acc :value)))
                  (setq regs (remove (car bs) regs))
                  (when (= (length regs) 1)
                    (push `(,k ,(mips-field-code (first regs) i)) srcs))))))))
      (flet ((fn (name cases default)
               `(defun ,(mips-rec-name prefix name) (insn)
                  (declare (type u32 insn) (ignorable insn))
                  (wrap 32 (case (,(mips-decoder isa) insn) ,@(nreverse cases) (t ,default))))))
        (list (fn "GPR-DEST" dests 0)
              (fn "ADD-BASE" abase 255) (fn "ADD-OFF" aoff 0)
              (fn "ACC-BASE" bases 255) (fn "ACC-OFF" offs 0) (fn "ACC-BITS" bits 0)
              (fn "ACC-SRC" srcs 255)))))

  (defun mips-reg-jump-info (insn)
    "for a jump taken always whose target is a GPR as it is, (wrap 32 (:reg F)) or (:reg F) on :pc64
     (JR, JALR: guest-mips.lisp, MIPS-JUMP-TARGET), and which writes nothing else but GPR links of
     static values: (:reg F :links ((field-or-number . value) ...)); nil for any other instruction"
    (let* ((e (isel::mips-jump-target insn))
           (reg (cond ((and (consp e) (eq (car e) 'wrap) (eql (second e) 32)
                            (consp (third e)) (eq (car (third e)) :reg) (symbolp (second (third e))))
                       (second (third e)))
                      ((and (consp e) (eq (car e) :reg) (symbolp (second e)))
                       (second e)))))
      (when reg
        (let ((links nil) (ok t))
          (labels ((reads-reg-p (x) (cond ((atom x) nil) ((eq (car x) :reg) t) (t (some #'reads-reg-p x)))))
            (dolist (x (isel::mips-writes insn))
              (let ((k (car x)) (v (cdr x)))
                (cond ((member (isel::mips-place-name k) (mips-control-names (insn-isa insn) '(:taken :nnpc)) :test #'equal))
                      ((and (consp k) (eq (car k) :effect)
                            (member (symbol-name (second k))
                                    (cons "VR4300-PC-TARGET" (mips-control-names (insn-isa insn) '(:npc :pc)))
                                    :test #'string=)))
                      ((and (consp k) (eq (car k) :reg) (not (reads-reg-p v))) (push (cons (second k) v) links))
                      (t (setq ok nil))))))
          (and ok (list :reg reg :links links))))))

  (defun branch-defs (isa prefix key mask)
    "the branches a block holds (guest-mips.lisp, MIPS-BRANCH-INFO) of the
     model whose ISA is ISA, PREFIX's: P-BRANCH-KIND (0 none, 1 a condition
     with a plan, 2 always; + 4 likely; + 8 the target a GPR's, a register
     jump: MIPS-REG-JUMP-INFO, where the model's code addresses do not wrap,
     and on 64-bit hosts for :pc64 models), P-BRANCH-COND (the condition's plan,
     into nnpc), P-BRANCH-TARGET (the target, from the branch's own address
     PC; cut to MASK where the model's code addresses wrap: the RSP's),
     P-BRANCH-REG (a register jump's GPR, 255 for none),
     P-BRANCH-LINK-REG and P-BRANCH-LINK (a link's register, 255 for none,
     and its value)"
    (let* ((variants (isel:mips-rec-branch-variants key isa)) (decode (mips-decoder isa))
           (auto (mips-auto-rows isa key))
           (pc64 (model-has-all (isa-model isa) '(:pc64)))
           (defs nil) (kinds nil) (conds nil) (targets nil) (lregs nil) (lvals nil) (bregs nil))
      (dolist (i (isa-insn-list isa))
        (let* ((r (assoc (insn-name i) auto))
               (a (and r (mips-auto-branch-variants r)))
               (info (or (mips-branch-info i) (and a (mips-auto-branch-info r))))
               (k (insn-index i))
               (rj (and (not mask) (or (not pc64) (= (rec-word-bits) 64)) (mips-reg-jump-info i))))
          (when (and rj (not info))
            (push `(,k 10) kinds)
            (push `(,k ,(mips-static-code (getf rj :reg) i)) bregs)
            (dolist (l (getf rj :links))
              (when (cdr (getf rj :links)) (error "~A: more than one link" (insn-name i)))
              (push `(,k ,(mips-static-code (car l) i)) lregs)
              (push `(,k ,(mips-static-code (cdr l) i)) lvals)))
          (when info
            (let* ((always (eq (getf info :cond) t))
                   ;; the derived pair's condition first (MIPS-AUTO-BRANCH-VARIANTS), else the block's glue's
                   (vs (or (and a (some (fits-on isa) a) a)
                           (second (assoc (insn-name i) variants))))
                   (fits (rec-say-unfit i vs)))
              (when (or always fits)
                (unless always
                  (let ((fn (mips-rec-name prefix "BRANCH-COND/" (symbol-name (insn-name i)))))
                    (push (gen-emitter fn i vs) defs)
                    (push `(,k (,fn insn emit)) conds)))
                (push `(,k ,(+ (if always 2 1) (if (getf info :likely) 4 0))) kinds)
                (push `(,k ,(mips-static-code (getf info :target) i)) targets)
                (when (getf info :links)
                  (when (cdr (getf info :links)) (error "~A: more than one link" (insn-name i)))
                  (let ((l (first (getf info :links))))
                    (push `(,k ,(mips-static-code (car l) i)) lregs)
                    (push `(,k ,(mips-static-code (cdr l) i)) lvals))))))))
      `(,@(nreverse defs)
        (defun ,(mips-rec-name prefix "BRANCH-KIND") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse kinds) (t 0)))
        (defun ,(mips-rec-name prefix "BRANCH-COND") (insn emit)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse conds) (t nil)))
        (defun ,(mips-rec-name prefix "BRANCH-TARGET") (insn pc)
          (declare (type u32 insn pc) (ignorable pc))
          (let ((npc (wrap 32 (+ pc 4))))
            (declare (type u32 npc) (ignorable npc))
            ,(let ((x `(case (,decode insn) ,@(nreverse targets) (t 0))))
               (if mask `(logand ,x ,mask) `(wrap 64 ,x)))))
        (defun ,(mips-rec-name prefix "BRANCH-REG") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse bregs) (t 255)))
        (defun ,(mips-rec-name prefix "BRANCH-LINK-REG") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse lregs) (t 255)))
        (defun ,(mips-rec-name prefix "BRANCH-LINK") (insn pc)
          (declare (type u32 insn pc) (ignorable pc))
          (let ((npc (wrap 32 (+ pc 4))))
            (declare (type u32 npc) (ignorable npc))
            (wrap 64 (case (,decode insn) ,@(nreverse lvals) (t 0))))))))

  (defun window-defs (isa prefix key)
    "the loads and stores a block runs natively in a window (the RSP's DMEM:
     src/isel/guest-mips.lisp, \"Windows\"), PREFIX's: P-WINDOW-BITS (the
     access's bits, 0 none), P-WINDOW-STORE-P, P-WINDOW-ADDR (the offset's
     plans, into (:keep 0)) and P-WINDOW-VALUE (a load's value plans, the
     loaded bits as (:reg +LOADED-REG+), or a store's register's, into (:keep 1)),
     P-WINDOW-NAMES"
    (let ((defs nil) (bits nil) (stores nil) (addrs nil) (values nil) (names nil) (decode (mips-decoder isa)))
      (dolist (row (isel:mips-rec-window-variants key isa))
        (destructuring-bind (name kind n avs vvs) row
          (when (mips-parts-fit-p (find-insn isa name) (list* avs 0) (list* vvs 0))
            (let* ((i (find-insn isa name)) (k (insn-index i))
                   (fa (mips-rec-name prefix "WINDOW-ADDR/" (symbol-name name)))
                   (fv (mips-rec-name prefix "WINDOW-VALUE/" (symbol-name name))))
              (push (gen-emitter fa i avs) defs)
              (push (gen-emitter fv i vvs) defs)
              (push `(,k ,n) bits)
              (when (eq kind :store) (push k stores))
              (push `(,k (,fa insn emit)) addrs)
              (push `(,k (,fv insn emit)) values)
              (push (string-downcase (symbol-name name)) names)))))
      `(,@(nreverse defs)
        (defun ,(mips-rec-name prefix "WINDOW-BITS") (insn)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse bits) (t 0)))
        (defun ,(mips-rec-name prefix "WINDOW-STORE-P") (insn)
          (declare (type u32 insn))
          (case (,decode insn) (,stores t) (t nil)))
        (defun ,(mips-rec-name prefix "WINDOW-ADDR") (insn emit)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse addrs) (t nil)))
        (defun ,(mips-rec-name prefix "WINDOW-VALUE") (insn emit)
          (declare (type u32 insn))
          (case (,decode insn) ,@(nreverse values) (t nil)))
        (eval-when (:compile-toplevel :load-toplevel :execute)
          (defun ,(mips-rec-name prefix "WINDOW-NAMES") () ',(reverse names)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *mips-left* nil "((name . why) ...): the planned instructions that MIPS-AUTO-TAKEN leaves to the interpreter")

  (defun mips-auto-taken (isa access r)
    "the variants of R, a row of the derived pair's, that an emitter of ISA's takes: no load, store or branch, which
     the block's glue runs (of a window's load only the form to r0, which takes no code), and every place one a
     block commits (MIPS-AUTO-NATIVE-VARIANTS). One refused for another reason than the glue's is noted in
     *MIPS-LEFT*"
    (let* ((i (find-insn isa (first r)))
           (window-load (and (eq access :window) (isel:window-load-info i)))
           (glue (or (mips-branch-info i)
                     ;; a transfer to a register, or one with a trap condition: the glue's too
                     (some (lambda (w) (member (isel::mips-place-name (car w)) '("MIPS-NNPC" "MIPS-JMP") :test #'equal))
                           (isel::mips-writes i))
                     (if (eq access :window)
                         (isel:window-store-info i)
                         (or (isel:mips-load-info i) (isel:mips-store-info i)))))
           ;; on the R3000A, COP0 writes (MTC0/RFE: SR.IsC and interrupts) stay on REC-STEP inside blocks
           (cop0 (and (eq isa 'isa.mips::r3000a)
                      (some (lambda (v)
                              (some (lambda (w) (and (eq (caar w) :rf) (core::same-name-p (second (car w)) 'cop0)))
                                    (third v)))
                            (cdr r))))
           (taken (unless (or glue cop0)
                    (if window-load
                        (remove-if #'third (cdr r))
                        (variants-static-split (mips-auto-native-variants r (mips-inflight-native-p i)))))))
      (unless (or taken glue window-load)
        (push (cons (first r) (if cop0 "writes COP0" "a write that no block commits")) *mips-left*))
      taken))

  (defun mips-emitter-rows (isa key access)
    "(name variants) of each instruction of ISA with a native emitter: the derived pair's variants onto host KEY
     (MIPS-AUTO-TAKEN; a trap condition is a (:trap) write of their own). ACCESS is whose memory the block's glue
     runs the loads and stores in, :memory or :window"
    (let* ((*rec-fit-tally* (list 0 0 0))
           (rows (isel:mips-rec-rows key isa :fits (fits-on isa)
                                             :take (lambda (r)
                                                     (let ((taken (mips-auto-taken isa access r)))
                                                       (rec-say-unfit (find-insn isa (first r)) taken)
                                                       taken))))
           (line (rec-fit-summary isa)))
      (when line (format t "~A~%" line))
      rows)))

;; The emitters of a guest of the model whose ISA is ISA (the build's CPU
;; when absent) from its pair KEY's plans (the host's), named from PREFIX
;; (rec when absent: block.lisp's hooks): P-NATIVE (an instruction with one
;; GPR result), P-OUTSIDE-P (one no block holds), the branches
;; (BRANCH-DEFS, the targets cut to MASK) and its accesses: ACCESS :memory
;; (when absent) the machine's CPU's loads, its load delay and block.lisp's
;; hooks; :window the RSP's DMEM (WINDOW-DEFS); P-COVERED-NAMES
(declaim (type u64 *rec-carried*))
(defparameter *rec-carried* 0 "block-carried predicate state from key >> 32 (DEFPREDICATE :carried)")

(defmacro define-mips-emitters (&key (isa '(rec-mips-isa)) (prefix 'rec) (key '(rec-mips-isel-host)) mask
                                     (access :memory) step-address)
  (let* ((*rec-gen-step* (and step-address `(,step-address insn)))
         (*mips-left* nil)
         (defs nil) (cases nil) (names nil) (outside nil) (twoways nil) (isa (eval isa)) (key (eval key))
         (pred (find-predicate isa))
         (csym (and pred (getf pred :carried) (isel:guest-predicate-carried-sym pred)))
         (*rec-statics* (if (and csym (not (assoc csym *rec-statics*)))
                            (cons (list csym '*rec-carried*) *rec-statics*)
                            *rec-statics*))
         ;; the spill area of the state (MIPS-REC-CONTEXT's *REC-SPILL-BASE*), as REC-GUEST-EMITTERS binds it
         (*rec-gen-spill-slots* (rec-spill-slots 'isa.mips::mips))
         (*rec-gen-vec-files* (if (and (> +rec-nvscratch+ 0) (eq isa 'isa.mips::rsp))
                                  (cons 'isa.mips::rspvr *rec-gen-vec-files*)
                                  *rec-gen-vec-files*)))
    (dolist (i (isa-insn-list isa))
      (when (mips-outside-p i) (push (insn-index i) outside)))
    (dolist (x (mips-emitter-rows isa key access))
      (destructuring-bind (name variants) x
        (let ((insn (find-insn isa name))
              (fn (mips-rec-name prefix "NATIVE/" (symbol-name name))))
          (if (member (insn-index insn) outside)
              (push (cons name "no block holds it") *mips-left*)
              (progn
            (push (gen-emitter fn insn variants) defs)
            (push `(,(insn-index insn) (,fn insn emit)) cases)
            ;; a way through the interpreter besides its native code (a trap condition, isel's (:trap))
            (when (some (lambda (v) (find :trap (third v) :key #'caar)) variants)
              (push (insn-index insn) twoways))
            ;; covered by the tiles, not only in its r0 form (isel's MIPS-NOOP-VARIANT-P)
            (when (some #'third variants) (push name names)))))))
    ;; an instruction whose description writes nothing and has no trap condition (SYNC, PREF, the R5900's
    ;; CACHE) changes no state: native with no code, where a call of the interpreter would run nothing
    (dolist (i (isa-insn-list isa))
      (unless (or (member (insn-index i) outside) (assoc (insn-index i) cases))
        (let ((wt (ignore-errors (cons :ok (multiple-value-list (isel::mips-writes i))))))
          (when (and wt (null (second wt)) (null (third wt)))
            (push `(,(insn-index i) t) cases)))))
    `(progn
       ,@(nreverse defs)
       (defun ,(mips-rec-name prefix "NATIVE-CASE") (insn emit)
         "P-NATIVE's dispatch: INSN's emitter"
         (declare (type u32 insn))
         (case (,(mips-decoder isa) insn)
           ,@(sort cases #'< :key #'car)
           (t nil)))
       (defun ,(mips-rec-name prefix "SAY-LEFT") ()
         "the instructions with a plan that no block runs natively, each with why"
         ,@(loop for (name . why) in (sort (copy-list *mips-left*) #'string< :key (lambda (x) (symbol-name (car x))))
                 collect `(progn (host-write-string ,(format nil "planned, not native: ~A, ~A" (symbol-name name) why))
                                 (host-newline)))
         nil)
       (define-rec-refused ,(mips-rec-name prefix "REFUSED") ,isa)
       (defun ,(mips-rec-name prefix "NATIVE") (insn emit)
         "INSN's native emitter (EMIT: write its code, else count its
          registers) -> t, or nil: no plan, a guard fails, or its code was taken back (gen.lisp, WITH-REC-UNDO)"
         (declare (type u32 insn))
         (if emit
             (let ((ok (with-rec-undo (,(mips-rec-name prefix "REFUSED") (wrap 32 (,(mips-decoder isa) insn)))
                         (,(mips-rec-name prefix "NATIVE-CASE") insn t))))
               ,@(when (eq prefix 'rec) '((when ok (rec-emit-units insn))))
               ok)
             (,(mips-rec-name prefix "NATIVE-CASE") insn nil)))
       (defun ,(mips-rec-name prefix "OUTSIDE-P") (insn)
         (declare (type u32 insn))
         (case (,(mips-decoder isa) insn) (,outside t) (t nil)))
       (defun ,(mips-rec-name prefix "TWO-WAYS-P") (insn)
         "has INSN's native code a way through the interpreter (a trap condition's: REC-TRAP-JOIN)?"
         (declare (type u32 insn))
         (case (,(mips-decoder isa) insn) (,twoways t) (t nil)))
       ,@(branch-defs isa prefix key mask)
       ,@(ecase access
           (:memory `(,@(vaddr-defs isa prefix)
                      ,@(load-defs isa prefix)
                      ,@(store-defs isa prefix)
                      ,@(guard-defs isa prefix)
                      ,@(delay-defs isa prefix)
                      ,@(and (regmap-opt :stack-host) (stack-defs isa prefix))))
           (:window (window-defs isa prefix key)))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defun ,(mips-rec-name prefix "COVERED-NAMES") () ',(reverse names))))))

(define-mips-cpu-parts define-mips-emitters :step-address rec-step-address)

;; a machine may end blocks at a word of its own (the N64's libultra sites: n64.lisp)
(declaim (notinline rec-ends-block-p))
(defun rec-ends-block-p (insn) (declare (type u32 insn) (ignore insn)) nil)
(defun rec-hook-p (insn) (declare (type u32 insn) (ignore insn)) nil)

;;; ---- the block's known values (shared guest-neutral fold in src/rec/known.lisp) -------------------
;;; Delegates to DEFINE-REC-KNOWN so MIPS shares the exact DEFINSN-derived per-block constant fold
;;; with every other guest (keeping REC-FOLD-JUMP for PS1 BIOS syscall binding and skipping in-flight
;;; delay-slot hazards via ISEL::MIPS-INFLIGHT-P).

(defmacro define-mips-fold (&key (isa '(rec-mips-isa)) (prefix 'rec))
  (let ((isa-val (eval isa)))
    ;; Expand DEFINE-REC-KNOWN here so DEFINE-MIPS-CPU-PARTS sees the top-level
    ;; DEFUN forms (rec0/rec1-fold-begin, -fold-jump, -fold) on multi-CPU MIPS
    ;; machines such as PS2 (EE + IOP) and emits the REC-FOLD-* dispatchers.
    (macroexpand-1
      `(define-rec-known ,prefix :isa ',isa-val :decode ,(mips-decoder isa-val)
         :zero-reg 0 :pc-width 32
         :jump-target-fn #'isel::mips-jump-target
         :skip-p #'isel::mips-inflight-p))))

(define-mips-cpu-parts define-mips-fold)

;;; A call site's specialised form. The block's branch, a JAL (or any branch that links r31) whose
;;; target is static and whose delay slot is native, at a function the machine knows a plan of
;;; (REC-CALL-SITE-PLAN: the N64's libultra, src/sys/n64/libultra.lisp; its :inline clause, the
;;; hook grammar's): where the fold knows the size the plan needs, the block emits the plan in host
;;; code after the slot (with its guards; where one fails, the call) and goes on past the slot, the
;;; link written as the call would (REC-EMIT-CALL-PLAN, the host's). A size not known: the call.
(declaim (type u64 *rec-call-plan* *rec-call-n* *rec-call-plans*) (type u32 *rec-cnt-br-pc* *rec-cnt-br-insn*)
         (type u8 *rec-cnt-slot-native* *rec-cnt-state*))
(defparameter *rec-call-plan* 0 "the plan the block emits at its call (REC-CALL-SITE-PLAN's word), 0 none")
(defparameter *rec-call-n* 0 "its size, known")
(defparameter *rec-call-plans* 0 "call sites translated with their plan")
(defparameter *rec-cnt-br-pc* 0)
(defparameter *rec-cnt-br-insn* 0)
(defparameter *rec-cnt-slot-native* 0)
(defparameter *rec-cnt-state* 0 "the first pass: 0 before the block's branch, 1 its slot next, 2 after")

;; the machine's: the plan word of the function at TARGET (0 none); none by default
(declaim (notinline rec-call-site-plan))
(defun rec-call-site-plan (target) (declare (type u32 target) (ignore target)) 0)

(defconstant +rec-call-max+ 4096 "the largest size a call's plan takes")

;; the host's (the machine's memory map): the plan PLAN of size N in host code, the call's state left as
;; past it, RA the address past the slot; where a guard fails, the call's (nnpc 1); none by default
;; after an instruction's native code, the charge of the units it waits for or keeps busy (a machine whose step
;; declares them, guest.lisp's DEFINE-REC-COSTED-STEP, redefines it)
(declaim (notinline rec-emit-units))
(defun rec-emit-units (insn) (declare (type u32 insn) (ignore insn)) nil)

(declaim (notinline rec-emit-call-plan))
(defun rec-emit-call-plan (plan n ra) (declare (type u64 plan n) (type u32 ra) (ignore plan n ra)) nil)

(defun rec-call-decide ()
  "after the first pass: the plan of the block's call, when it has one and the fold knows its size"
  (setq *rec-call-plan* 0 *rec-call-n* 0)
  (when (and (= *rec-cnt-state* 2) (= *rec-cnt-slot-native* 1) (= (rec-branch-link-reg *rec-cnt-br-insn*) 31)
             (= (logand (rec-branch-kind *rec-cnt-br-insn*) 11) 2))
    (let* ((target (wrap 32 (rec-branch-target *rec-cnt-br-insn* *rec-cnt-br-pc*)))
           (plan (rec-call-site-plan target)))
      (declare (type u32 target) (type u64 plan))
      (unless (= plan 0)
        (let ((nreg (ldb (byte 8 24) plan)))
          (when (and (logbitp nreg *rec-kn*) (<= (aref *rec-kv* nreg) +rec-call-max+) (> (aref *rec-kv* nreg) 0)
                     ;; the plan's registers not the link's, nor in flight
                     (/= (ldb (byte 8 8) plan) 31) (/= (ldb (byte 8 16) plan) 31))
            (setq *rec-blk-image* 1     ; the function's words, which are not among the block's, gave the plan
                  *rec-call-plan* plan *rec-call-n* (aref *rec-kv* nreg)
                  *rec-call-plans* (+ *rec-call-plans* 1)))))))
  nil)


;;; Syscall-like hooks (src/core/hook.lisp, "Addresses"; docs/rec.md, "Solver strategies"): the
;;; machine's declarations name entries, each an address and a selector register (the PS1 BIOS's
;;; A0h/B0h/C0h and t1). A block whose jump (taken always) goes to an entry, its target known to the
;;; fold (a J's, or a JR's register), and whose selector the fold knows after the jump's slot (the
;;; number loaded before the jump or in its slot) binds the call to the one hook (entry, number) with
;;; no dispatch on the selector at run time; a selector not known: the entry's dispatch. The entries
;;; come from the build's ABI's declarations (HOOK-SYSCALL-ENTRIES), loaded before this file; none,
;;; none bound. Counted here; the bound call's host code is the next step (docs/todo.md).
(defmacro define-rec-syscalls ()
  (let* ((abi (abi-of-build))
         (es (and abi (hook-syscall-entries (intern (symbol-name abi) :keyword)))))
    `(progn
       (defun rec-syscall-any () "1 when the build declares a syscall-like entry" ,(if es 1 0))
       (defun rec-syscall-entry (target)
         "the index of the syscall-like entry at TARGET, 255 for none"
         (declare (type u64 target))
         (cond ,@(loop for (at nil) in es for i from 0 collect `((= target ,(wrap 32 at)) ,i)) (t 255)))
       (defun rec-syscall-reg (i)
         (declare (type u32 i) (ignorable i))
         (case i ,@(loop for (nil reg) in es for i from 0 collect `(,i ,(abi-reg-number abi reg))) (t 0)))
       (defun rec-syscall-mask (i)
         (declare (type u32 i) (ignorable i))
         (case i ,@(loop for (nil nil m) in es for i from 0 collect `(,i ,(wrap 32 m))) (t 0))))))

(define-rec-syscalls)

(declaim (type u64 *rec-sys-bound* *rec-sys-dispatched* *rec-sys-value*) (type u32 *rec-sys-entry* *rec-sys-state*))
(defparameter *rec-sys-bound* 0 "syscall-like call sites whose selector was known: bound to their hook")
(defparameter *rec-sys-dispatched* 0 "those whose selector was not: the entry's dispatch")
(defparameter *rec-sys-entry* 255 "the block's jump's entry (REC-SYSCALL-ENTRY), 255 none")
(defparameter *rec-sys-state* 0 "0 no jump to an entry yet, 1 its slot next, 2 judged")
(defparameter *rec-sys-value* 0 "the selector's value at the last bound site")

(defun rec-syscall-judge ()
  "the block's syscall-like site: bound where the fold knows the selector"
  (let ((r (rec-syscall-reg *rec-sys-entry*)))
    (if (logbitp r *rec-kn*)
        (setq *rec-sys-bound* (+ *rec-sys-bound* 1)
              *rec-sys-value* (logand (aref *rec-kv* r) (rec-syscall-mask *rec-sys-entry*)))
        (setq *rec-sys-dispatched* (+ *rec-sys-dispatched* 1)))
    (setq *rec-sys-state* 2))
  nil)

(defun rec-syscall-before (insn pc)
  "before the fold takes INSN at PC (the first pass): a jump to an entry starts the site, its slot judges it"
  (declare (type u32 insn pc))
  (cond ((= *rec-sys-state* 1) (setq *rec-sys-state* 3))
        ((= *rec-sys-state* 0)
         (let ((e (rec-syscall-entry (rec-fold-jump insn pc))))
           (unless (= e 255) (setq *rec-sys-entry* e *rec-sys-state* 1)))))
  nil)

(defun rec-syscall-after ()
  "after the fold took an instruction: the slot's done, the site judged"
  (when (= *rec-sys-state* 3) (rec-syscall-judge))
  nil)

(defun rec-syscall-end (n)
  "the block of N instructions ends: a site whose slot is not in it is judged by what the fold knows; a
   block that ends before a jump it does not hold (a register jump: the interpreter's) has the jump and its
   slot folded after it, as they run next"
  (declare (type u32 n))
  (cond ((= *rec-sys-state* 1) (rec-syscall-judge))
        ((and (= *rec-sys-state* 0) (> n 0) (= (rec-syscall-any) 1))
         (let* ((pc (wrap 32 (+ *rec-insn-pc* (rec-insn-bytes (rec-block-word *rec-insn-pc*)))))
                (insn (rec-block-word pc))
                (e (rec-syscall-entry (rec-fold-jump insn pc))))
           (declare (type u32 pc insn) (type u8 e))
           (unless (= e 255)
             (setq *rec-sys-entry* e)
             (rec-fold insn)
             (rec-fold (rec-block-word (wrap 32 (+ pc (rec-insn-bytes insn)))))
             (rec-syscall-judge)))))
  nil)

(defun rec-syscall-summary ()
  "the syscall-like call sites' counts, for a machine summary (nothing when the build declares no entry)"
  (when (> (+ *rec-sys-bound* *rec-sys-dispatched*) 0)
    (host-write-string "; syscall-like sites: ") (host-write-udec *rec-sys-bound*)
    (host-write-string " bound statically, ") (host-write-udec *rec-sys-dispatched*)
    (host-write-string " dispatched"))
  nil)

;;; ---- the state --------------------------------------------------------------------------------

;; Guest GPR, FPR, PC and NPC offsets are emit.lisp's shared REC-GPR-OFF, REC-FPR-OFF, REC-PC-OFF
;; and REC-NPC-OFF, from the context MIPS-REC-CONTEXT gives: G below 32 is register G's 8-byte slot;
;; on IA-32, whose map holds a register as two halves (:gprs 64, :gpr-bits 32), G 32-63 is the high
;; word of register G - 32's slot (the low word first: the state is the host's order). A guest file
;; does not define them again: a kit with more than one guest (the PS2's EE and VU1) would take that
;; layout for every guest (VU1's VI written into VF).
(defmacro define-mips-control-offsets ()
  (let* ((c (find-control 'isa.mips::mips)) (ld (getf c :load-delay)))
    `(progn
       (defun rec-nnpc-off () ,(mips-control-off (getf c :nnpc)))
       (defun rec-ldv-off () ,(mips-control-off (getf ld :value)))
       (defun rec-ldr-off () ,(mips-control-off (getf ld :reg) t))
       (defun rec-lfv-off () ,(mips-control-off (getf ld :copy))))))

(define-mips-control-offsets)

;; the state slots a plan writes: nnpc, where a block keeps its branch's
;; condition; ldv, a load's value in flight (the R3000A's); and a register of
;; a file of one (DEFREGS: HI, LO), whole or as a host word of it: the auto
;; pair's plans (isel's autopair.lisp) hold a register wider than the host's
;; as host words, isel's WIDE-HI-NAME naming the upper ones (HI-HI, the bits
;; 32 to 63 on IA-32), each in its own place of the state's word (the host's
;; byte order: limb k at k host words past the register)
(defmacro rec-state-off (slot)
  (if (and (symbolp slot) (string= (symbol-name slot) "REC-SCRATCH"))
      (rec-scratch-off-form 'isa.mips::mips)
      (let ((place (mips-plan-place slot)))
        (if place
            (mips-control-off place)
            (multiple-value-bind (f k) (mips-slot-limb slot)
              (unless f (error "No MIPS plan place ~S: no control place, no register of a file of one" slot))
              `(+ (slot-offset isa.mips::mips ,(state-slot 'isa.mips::mips (rf-slot f)))
                  ,(* k (floor (mips-limb-bits) 8))))))))
(defmacro rec-state-width (slot)
  (let ((c (find-control 'isa.mips::mips)) (place (mips-plan-place slot)))
    (cond ((and (symbolp slot) (string= (symbol-name slot) "REC-SCRATCH")) 32)
          ((equal place (getf c :nnpc)) (getf c :addr-width))
          (place 64)
          ;; a register's place a host register holds: a host word of it at most
          (t (multiple-value-bind (f k) (mips-slot-limb slot)
               (unless f (error "No MIPS plan place ~S" slot))
               (if (> k 0)
                   (mips-limb-bits)
                   (min (rf-unit-bits 'isa.mips::mips f) (mips-limb-bits))))))))

;; a register of a file of the state, isel's (:rf FILE n) (the R5900's gprhi, a GPR's high 64 bits, which a
;; multimedia instruction's plans read and write): its offset, N an expression of the fields, and its bits, from
;; DEFREGS (as guest.lisp's REC-GUEST-SLOTS gives them)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-mips-file (file)
    (or (find (symbol-name file) (find-regs 'isa.mips::mips) :key (lambda (r) (symbol-name (rf-name r))) :test #'string=)
        (error "the MIPS state has no register file ~S (DEFREGS)" file))))
(defmacro rec-file-off (file n)
  (let ((f (rec-mips-file file)))
    `(+ (slot-offset isa.mips::mips ,(state-slot 'isa.mips::mips (rf-slot f))) (* ,(floor (rf-width f) 8) ,n))))
(defmacro rec-file-width (file) (rf-width (rec-mips-file file)))

;; the translator's hooks (block.lisp): every instruction is a word, one
;; mode (the key is the address), no static state
(defun rec-insn-bytes (insn) (declare (type u32 insn) (ignore insn)) 4)
(defun rec-insn-done (insn fallback) (declare (type u32 insn) (type u8 fallback) (ignore insn fallback)) nil)
(defun rec-block-end-sync (at) (declare (type u64 at) (ignore at)) nil)
(defun rec-block-counted (n) (declare (type u32 n)) (rec-call-decide) (rec-syscall-end n) n)

;;; ---- the load delay ---------------------------------------------------------------------------------

(declaim (type u8 *rec-ld*))
(defparameter *rec-ld* 0
  "32 + the GPR the instruction just translated put a value in flight to (r0 too), 0 when it put none (REC-INFLIGHT)")

(defun rec-load-may-be-inflight-p ()
  "whether the block's last instruction put a delayed load in flight (skips link-guard load checks when 0)"
  (/= *rec-ld* 0))

(defun rec-land (prev insn)
  "INSN, native, ran with a value in flight (PREV: 32 + its GPR, 0 none,
   *REC-LD*'s): as the step leaves the state after it, lfv holds that value,
   the value lands in its GPR unless INSN wrote it (or it is r0), and
   nothing is in flight. A load (REC-EMIT-LOAD) lands the value before its
   own, and only when it is to another GPR: one to the same replaces it,
   ldr as it was"
  (declare (type u8 prev) (type u32 insn) (ignorable prev insn))
  (rec-with-load-delay
    (when (/= prev 0)
      (let ((r (wrap 8 (- prev 32))) (load (/= (rec-inflight insn) 0)))
        (declare (type u8 r))
        (rec-begin-insn)
        (let ((t0 (rec-state-in (rec-ldv-off) 64)))
          (rec-state-out (rec-lfv-off) 64 t0)
          (unless (or (= r 0) (= (rec-writes-gpr insn) r))
            (rec-gpr-out r t0)))
        (unless (and load (= (rec-writes-gpr insn) r))
          (rec-store-state-imm (rec-ldr-off) 8 0)))))
  nil)

;;; The branch at a block's end. A branch or jump whose target is static in
;;; the block (REC-BRANCH-KIND: its address and fields give it) and whose
;;; condition has a plan is the block's last instruction but one; its delay
;;; slot is the last (block.lisp, REC-DELAY-BRANCH-P). The block keeps the
;;; condition, 0 or 1, in the nnpc slot (the plan's write; 1 for a jump)
;;; while the slot runs, then makes the state the interpreter's after the
;;; two steps: pc the target or the address past the slot, npc and nnpc
;;; after it. A likely branch not taken leaves the block before its slot (it
;;; skips it, NULLIFY). A delay slot that the interpreter runs gets the
;;; state after the branch's step first (npc the next pc, jmp the
;;; condition, bd 1, and with a load delay bt the condition: the R3000A's
;;; Cause.BT), as the step expects in a delay slot; a model whose step
;;; leaves bd jmp (the Allegrex, the R5900) gets bd the condition. The
;;; Allegrex's step (allegrex.lisp, ALX-SLOT-POST) leaves slotk not 0 after
;;; a taken branch, which the slot's step turns into slota, the
;;; branch's target: a native slot after a taken branch leaves slota the
;;; target (REC-BLOCK-END-PC).

(declaim (type u8 *rec-br* *rec-br-slot*) (type u32 *rec-br-pc* *rec-br-target*))
(defparameter *rec-br* 0 "1: the block's branch was translated; the next instruction is its slot")
(defparameter *rec-br-slot* 0 "1: the block's delay slot is native")
(defparameter *rec-br-pc* 0 "the block's branch's address")
(defparameter *rec-br-target* 0 "its target")
(declaim (type u8 *rec-br-reg* *rec-br-exit*))
(defparameter *rec-br-reg* 0 "1: the block's branch is a register jump: its target, not its condition, in nnpc")
(defparameter *rec-br-exit* 0
  "exit classification for a MIPS branch+delay slot: 0 indirect (jr/jalr), 1 direct jump to *rec-br-target*,
   2 conditional direct branch (*rec-br-target* or past), 3 a call with its plan: past where the plan's guards
   hold, *rec-br-target* where one fails")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mips-rec-context (map mask)
    "the forms that make the emitter's context (emit.lisp) the guest's whose
     register map is MAP: its GPRs' count and width, its pc's, its aliases,
     and the bits its code addresses keep, MASK (nil: all)"
    (let* ((m (or (cdr (assoc map *rec-regmaps*)) (error "no register map ~S for a MIPS guest" map)))
           (aliases (guest-regmap-numbers map :gpr-alias))
           (c (find-control 'isa.mips::mips)))
      `((setq *rec-gprs* ,(or (second (assoc :gprs m)) 32)
              *rec-gpr-count* 32
              *rec-gpr-stride* 8
              *rec-gpr-base* (slot-offset isa.mips::mips isa.mips::gpr)
              *rec-fpr-base* (slot-offset isa.mips::mips isa.mips::gpr)
              *rec-pc-at* ,(mips-control-off (getf c :pc))
              *rec-npc-at* ,(mips-control-off (getf c :npc))
              *rec-gprs-held* ,(or (second (assoc :held m)) (min (or (second (assoc :gprs m)) 32) 64))
              *rec-gpr-bytes* ,(floor (or (second (assoc :gpr-bits m)) 64) 8)
              *rec-pc-bytes* ,(floor (or (second (assoc :pc-bits m)) 64) 8)
              *rec-nalias* ,(length aliases)
              *rec-pc-mask* ,(or mask #xFFFFFFFFFFFFFFFF)
              *rec-spill-base* (slot-offset isa.mips::mips isa.mips::rec-spill)
              *rec-entries-off* (+ ,(rec-scratch-off-form 'isa.mips::mips) 8))
        ,@(loop for r in aliases for k from 0 collect `(setf (aref *rec-alias-regs* ,k) ,r))))))

(defmacro define-mips-call-entries ()
  (let ((calls (mapcar #'core:call-name
                       (sort (remove-if-not (lambda (c) (eq (core:call-state-type c) 'isa.mips::mips))
                                            (copy-list (core:all-calls)))
                             #'string< :key #'core:call-c-name))))
    `(define-rec-entry-group mips-rec-call-entries ,@calls)))
(define-mips-call-entries)

;; A guest's branches with their delay slots, its emitters and its accesses
;; put together, named from PREFIX (rec when absent: block.lisp's hooks), for
;; the model whose ISA is ISA (the build's CPU when absent):
;; P-BLOCK-BEGIN (the context its register map MAP gives; MASK the bits its
;; code addresses keep, nil all), P-DELAY-BRANCH-P, P-COUNT-ONE and
;; P-EMIT-ONE (the two passes of an instruction: a branch, an access,
;; ACCESS-P true, counted by COUNT-ACCESS and written by EMIT-ACCESS, or one
;; P-NATIVE has, else the interpreter entry STEP-ADDRESS gives),
;; P-EMIT-BRANCH, P-BRANCH-NEXT, P-BRANCH-LINK-OUT and P-BLOCK-END-PC, and
;; the counts *P-BRANCHES* and *P-SLOTS-NATIVE*. CPU true: a CPU of the machine's,
;; whose glue keeps a value in flight (REC-INFLIGHT, REC-LAND: a load delay,
;; nothing on a model without one) and the loads' mask
(defmacro define-mips-block-glue (&key (prefix 'rec) (isa '(rec-mips-isa)) map step-address mask cpu
                                         access-p count-access emit-access)
  (let* ((isa (eval isa))
         (map (or map (mips-cpu-map isa)))
         (pc64 (model-has-all (isa-model isa) '(:pc64)))
         (control (find-control isa))
         (slot (getf control :delay-state))
         (bytes (getf control :insn-bytes))
         (past (* bytes (1+ (getf control :delay))))
         (delay (mips-load-delay isa))
         (target-slot (mips-control-test isa (getf slot :when)))
         (taken-only (mips-control-test isa (getf slot :taken-only)))
         (flag (mips-control-off (getf slot :flag) t)))
    (unless (= (getf control :delay) 1)
      (error "MIPS block glue needs one delay slot for ~S" isa))
    (flet ((n (&rest parts) (apply #'mips-rec-name prefix parts))
           (cut (form) (if mask `(logand ,form ,mask) `(wrap 32 ,form))))
      (let ((branches (intern (format nil "*~A-BRANCHES*" (symbol-name prefix)) :rec))
            (slots (intern (format nil "*~A-SLOTS-NATIVE*" (symbol-name prefix)) :rec))
            (kind (n "BRANCH-KIND")) (bcond (n "BRANCH-COND")) (target (n "BRANCH-TARGET")) (breg (n "BRANCH-REG"))
            (link-reg (n "BRANCH-LINK-REG")) (link (n "BRANCH-LINK")) (native (n "NATIVE")) (two-ways (n "TWO-WAYS-P"))
            (next (n "BRANCH-NEXT")) (link-out (n "BRANCH-LINK-OUT")) (emit-branch (n "EMIT-BRANCH"))
            (slot-state (n "SLOT-STATE"))
            (land (lambda (prev) (and delay `((rec-land ,prev insn))))))
        `(progn
           (declaim (type u64 ,branches ,slots))
           (defparameter ,branches 0 "branches translated at a block's end")
           (defparameter ,slots 0 "of their delay slots, native")

           (defun ,(n "BLOCK-BEGIN") (key)
             (declare (type u64 key) (ignorable key))
             ,@(when (and (find-predicate isa) (getf (find-predicate isa) :carried))
                 '((setq *rec-carried* (ash key -32))))
             ,@(when cpu `((setq *rec-cpu* ,(position isa (rec-mips-isas)))))
             ,@(mips-rec-context map mask)
             (mips-rec-call-entries)
             (setq *rec-br* 0 *rec-br-slot* 0 *rec-br-reg* 0 *rec-br-exit* 0 *rec-ld* 0
                   *rec-br-capture* #xFFFFFFFF *rec-br-kept* 0)
             ,@(when cpu '((rec-stack-begin)))
             ;; the fold (DEFINE-MIPS-FOLD) and the call's record start again (the first pass's)
             ,@(when cpu '((setq *rec-kn* 1 *rec-cnt-state* 0 *rec-cnt-slot-native* 0 *rec-sys-state* 0)))
             nil)

           (defun ,(n "DELAY-BRANCH-P") (at insn)
             ,(if pc64
                  "is INSN at AT a branch a block holds with its slot: on the VR4300 a
                   target that is a 32-bit address (HLE), no gap (vr4300-pc-target) to
                   refuse"
                  "is INSN at AT a branch a block holds with its slot")
             (declare (type u64 at) (type u32 insn) (ignorable at))
             (and (/= (,kind insn) 0)
                  ,@(when target-slot
                      ;; the Allegrex's taken branch leaves slota its target, a static one here (BLOCK-END-PC)
                      `((= (logand (,kind insn) 8) 0)))
                  ;; its condition's plan holds under the fields (a guard of every variant fails: no plan)
                  (or (= (logand (,kind insn) 3) 2) (,bcond insn nil))
                  ,(if pc64
                       `(or (/= (logand (,kind insn) 8) 0)
                            (let ((v (,target insn (wrap 32 at))))
                              (= v (wrap 64 (sext 32 v)))))
                       t)))

           (defun ,(n "COUNT-ONE") (insn)
             (declare (type u32 insn))
             ,@(when cpu
                 `(;; the call's record (REC-CALL-DECIDE): the block's branch, then whether its slot is native
                   ;; (call-plan inlining skips two-way trapping delay slots so an inlined callee plan never
                   ;; runs after a slot that may trap and exit to the interpreter)
                   (cond ((= *rec-cnt-state* 1)
                          (setq *rec-cnt-slot-native* (if (and (not (,two-ways insn)) (,native insn nil)) 1 0)
                                *rec-cnt-state* 2))
                         ((and (= *rec-cnt-state* 0) (/= (,kind insn) 0))
                          (setq *rec-cnt-br-pc* (wrap 32 *rec-insn-pc*) *rec-cnt-br-insn* insn *rec-cnt-state* 1)))
                   (rec-syscall-before insn (wrap 32 *rec-insn-pc*))
                   (,(n "FOLD") insn)
                   (rec-syscall-after)))
             (let ((native (cond ((/= (,kind insn) 0)
                                  (if (/= (logand (,kind insn) 8) 0) (rec-count (,breg insn)) (,bcond insn nil))
                                  ,@(when pc64
                                      `((when (/= (logand (,kind insn) 8) 0)
                                          (let ((lg (,link-reg insn)))
                                            (when (and (/= lg 255) (/= lg 0))
                                              (rec-gpr-count lg)
                                              (rec-gpr-write lg))))))
                                  (rec-need-temps ,(if pc64 `(if (/= (logand (,kind insn) 8) 0) 2 1) 1)) t)
                                 ;; the value's plans counted too: the temporaries they hold decide the registers
                                 ;; the block saves
                                 ((,access-p insn) (,count-access insn) t)
                                 (t (,native insn nil)))))
               ,@(when cpu '((rec-stack-after insn native nil)))
               (unless native (rec-note-feat +rec-feat-fallback+))
               native))

           (defun ,next (r)
             "host register R (a scratch one) = the pc after the slot: an unconditional jump's target, a
              constant, else the condition in nnpc selects the target or the address past the slot,
              branch-free; a register jump's target is in nnpc itself. A call with its plan is one of the
              selected ones: the plan's code writes nnpc, 1 where a guard fails and the call is made"
             (declare (type u8 r))
             (cond ((= *rec-br-exit* 1) (rec-mov-imm r *rec-br-target*))
                   (t (rec-emit-branch-select r (rec-nnpc-off) *rec-br-target* ,(cut `(+ *rec-br-pc* ,past)) *rec-br-reg*))))

           (defun ,link-out (insn pc)
             "the branch's link, a static value, to its register (on IA-32 its two
              halves; a 32-bit model's 32 bits)"
             (declare (type u32 insn pc))
             (let ((g (,link-reg insn)))
               (when (and (/= g 255) (/= g 0))
                 (let ((v (,link insn pc)))
                   (rec-begin-insn)
                   (let ((r (rec-temp)))
                     (rec-mov-imm r ,(if (> (rec-ngprs) 32) '(wrap 32 v) 'v))
                     (rec-gpr-out g r)
                     ,@(when (> (rec-ngprs) 32)
                         '((rec-mov-imm r (wrap 32 (ash v -32)))
                           (rec-gpr-out (+ g 32) r)))))))
             nil)

           (defun ,emit-branch (at i insn prev)
             "the block's branch at AT, its I-th instruction, PREV the GPR a value is in flight to (0 none)"
             (declare (type u64 at) (type u32 i insn) (type u8 prev) (ignorable prev))
             (let ((kind (,kind insn)))
               (setq ,branches (+ ,branches 1))
               (rec-clear-const-gpr)
               (setq *rec-br* 1 *rec-br-pc* (wrap 32 at) *rec-br-target* (wrap 32 (,target insn (wrap 32 at)))
                     *rec-br-reg* (if (/= (logand kind 8) 0) 1 0)
                     *rec-br-exit* (cond ((/= (logand kind 8) 0) 0)
                                         ((= (logand kind 3) 2)
                                          ,(if cpu '(if (= *rec-call-plan* 0) 1 3) 1))
                                         (t 2)))
               (cond ((= *rec-br-reg* 1)
                      ;; a register jump: its target, the GPR's low 32 bits as the branch reads them (before
                      ;; its link and a value in flight land), in nnpc. On :pc64 (VR4300), a non-sign-extended
                      ;; 64-bit target falls back to the interpreter (VR4300-PC-TARGET) before link or slot.
                      (rec-begin-insn)
                      ,(if pc64
                           `(let* ((r (rec-gpr-in (,breg insn)))
                                   (tmp (rec-temp))
                                   (bad (rec-emit-sext32-guard r tmp)))
                              (declare (type u8 r tmp) (type u32 bad))
                              (setq *rec-br-capture* (rec-nnpc-off))
                              (rec-state-out (rec-nnpc-off) 32 r)
                              (setq *rec-br-capture* #xFFFFFFFF)
                              (let ((ok (rec-emit-skip)))
                                (declare (type u32 ok))
                                (rec-patch-rel32 bad)
                                (let ((dirty *rec-dirty*) (vdirty *rec-vdirty*) (kept *rec-br-kept*))
                                  (declare (type u64 dirty) (type u32 vdirty) (type u8 kept))
                                  (rec-emit-fallback at i insn (,step-address insn))
                                  (when (= *rec-chain* 1)
                                    (rec-emit-chain-add-native *rec-native-before*))
                                  (rec-exit-with (1+ i))
                                  (setq *rec-dirty* dirty *rec-vdirty* vdirty *rec-br-kept* kept))
                                (rec-patch-rel32 ok)))
                           `(progn
                              (setq *rec-br-capture* (rec-nnpc-off))
                              (rec-state-out (rec-nnpc-off) 32 (rec-gpr-in (,breg insn)))
                              (setq *rec-br-capture* #xFFFFFFFF))))
                     ((= (logand kind 3) 2)
                      ;; an unconditional jump: its target is static (*rec-br-exit* 1), so no round-trip through
                      ;; [ctx + nnpc] is needed. A call with its plan (3): taken for the slot, so that the call
                      ;; is made if the block is left there. After it the plan's code writes nnpc, for only the
                      ;; run knows whether its guards hold (REC-EMIT-CALL-PLAN)
                      ,(if cpu
                           '(when (= *rec-br-exit* 3) (rec-store-state-imm (rec-nnpc-off) 32 1))
                           nil))
                     (t (setq *rec-br-capture* (rec-nnpc-off))
                        (,bcond insn t)
                        (setq *rec-br-capture* #xFFFFFFFF)))
               (,link-out insn (wrap 32 at))
               ,@(funcall land 'prev)
               (when (/= (logand kind 4) 0)
                 ;; likely, not taken: the slot is skipped; the block ends past it
                 (rec-flush-dirty)
                 (let ((patch (rec-emit-state-branch-zero (rec-nnpc-off) 32 1)) (past ,(cut `(+ at ,past))))
                   (rec-store-pc (rec-pc-off) past)
                   (rec-npc-sync past)
                   (when (= *rec-chain* 1)
                     ;; a linked block's native instructions, the branch's own too, in the chain record
                     (rec-emit-chain-add-native (+ *rec-native-before* 1)))
                   (rec-exit-with (1+ i))
                   (rec-patch-rel32 patch)))
               t))

           (defun ,slot-state ()
             "the state after the branch's step, for its delay slot the interpreter runs: npc the next pc, jmp the
              condition, bd 1 (with a load delay, bt the condition; the Allegrex's and the R5900's bd the
              condition, the Allegrex's slotk not 0 when taken); the pc's sync left out (*REC-NO-SYNC*)"
             (let ((taken (rec-reg :scratch 1)) (pc (rec-reg :scratch)))
               (cond ((= *rec-br-exit* 1) (rec-mov-imm taken 1))
                     (t (rec-emit-branch-taken taken (rec-nnpc-off) *rec-br-reg*)))
               (rec-state-out ,(mips-control-off (getf control :taken)) 8 taken)
               ,@(when delay
                   `((rec-state-out ,(mips-control-off (getf slot :taken) t) 8 taken)))
               ,@(when taken-only `((rec-state-out ,flag 8 taken)))
               ,@(when target-slot
                   ;; The slot cannot itself branch, so the taken bit suffices for the kind.
                   `((rec-state-out ,(mips-control-off (getf slot :kind) t) 8 taken)))
               (,next pc)
               (rec-store-next-pc pc))
             ,@(unless taken-only
                 `((rec-store-state-imm ,flag 8 1)))
             (setq *rec-no-sync* 1)
             nil)

           ,@(when cpu
               `((defun ,(n "ACCESS-FALLBACK") (at i insn)
                   "the interpreter's way of a load or store at AT, the block's I-th: in the block's delay slot
                    (its branch translated, *REC-BR* 2) the slot's, after which the block leaves, the slot's step
                    having made pc, npc and nnpc (the native slot's end reads nnpc as the branch left it)"
                   (declare (type u64 at) (type u32 i insn))
                   (if (= *rec-br* 2)
                       (let ((kept *rec-br-kept*))
                         (declare (type u8 kept))
                         (,slot-state)
                         (rec-emit-fallback at i insn (,step-address insn))
                         (when (= *rec-chain* 1)
                           (rec-emit-chain-add-native *rec-native-before*))
                         (rec-exit-with (1+ i))
                         (setq *rec-br-kept* kept))
                       (rec-emit-fallback at i insn (,step-address insn)))
                   nil)))

           (defun ,(n "NATIVE-LANDED") (insn prev)
             "INSN's native code and the landing of the value in flight before it (PREV, REC-LAND) -> was it native?
              An instruction that writes its own value in flight (MIPS-INFLIGHT-NATIVE-P) does so after the landing"
             (declare (type u32 insn) (type u8 prev) (ignorable prev))
             ,(if delay
                  `(if (and (/= prev 0) (/= (rec-inflight insn) 0) (,native insn nil))
                       (progn (rec-land prev insn) (,native insn t))
                       (let ((ok (,native insn t)))
                         (when ok (rec-land prev insn))
                         ok))
                  `(,native insn t)))

           (defun ,(n "EMIT-ONE") (at i insn)
             "INSN at AT, the block's I-th: native, or through the interpreter -> true when native"
             (declare (type u64 at) (type u32 i insn))
             (let ((prev *rec-ld*) (native nil))
               (declare (type u8 prev) (ignorable prev))
               (setq native
                     (cond
                       ((= *rec-br* 1)
                        ;; the delay slot: under :cpu t, trapping two-way and seeded ALU instructions
                        ;; (ADD/ADDI/SUB/DADD/DADDI/DSUB, ...) run natively on the hot path and emit
                        ;; delay-slot state only on their slow trap/seed path (REC-SEED-JOIN with
                        ;; *REC-SLOT-EXIT* = 1, *REC-TCOLD-ON* = 0; zero cost when no join is emitted)
                        (setq *rec-br* 2)
                        ,(if cpu
                             `(let ((saved-tcold *rec-tcold-on*))
                                (declare (type u8 saved-tcold))
                                (setq *rec-tcold-on* 0 *rec-slot-exit* 1)
                                (let ((ok (,(n "NATIVE-LANDED") insn prev)))
                                  (setq *rec-tcold-on* saved-tcold *rec-slot-exit* 0 *rec-no-sync* 0)
                                  (if ok
                                      (progn (setq *rec-br-slot* 1 ,slots (+ ,slots 1)) t)
                                      (if (,access-p insn)
                                          ;; a load or store with a native way: its slow way is the interpreter's
                                          ;; slot (REC-ACCESS-FALLBACK)
                                          (progn (,emit-access at i insn prev)
                                                 (setq *rec-br-slot* 1 ,slots (+ ,slots 1)) t)
                                          (progn (,slot-state)
                                                 (rec-emit-fallback at i insn (,step-address insn))
                                                 nil)))))
                             `(if (and (not (,two-ways insn)) (,(n "NATIVE-LANDED") insn prev))
                                  (progn (setq *rec-br-slot* 1 ,slots (+ ,slots 1)) t)
                                  (progn (,slot-state)
                                         (rec-emit-fallback at i insn (,step-address insn))
                                         nil))))
                       ((/= (,kind insn) 0) (,emit-branch at i insn prev))
                       ((,access-p insn) (,emit-access at i insn prev))
                       ((,(n "NATIVE-LANDED") insn prev) t)
                       (t (rec-emit-fallback at i insn (,step-address insn)) nil)))
               ;; the value this instruction put in flight, natively or not: the next lands it
               ,(if delay '(setq *rec-ld* (rec-inflight insn)) '(setq *rec-ld* 0))
               ,@(when cpu '((rec-stack-after insn native t)))
               native))

           (defun ,(n "BLOCK-END-PC") (at)
             "after a native delay slot: pc, npc and nnpc from the branch's condition,
              as the slot's step leaves them (npc and nnpc the pc + 4, cut to the code
              addresses' bits: REC-NPC-SYNC)"
             (declare (type u64 at) (ignore at))
             (when (= *rec-br-slot* 1)
               (rec-flush-dirty)
               ,@(when cpu `((unless (= *rec-call-plan* 0) (rec-emit-call-plan *rec-call-plan* *rec-call-n*
                                                                               (wrap 32 (+ *rec-br-pc* ,past))))))
               ,@(when target-slot
                   ;; a taken branch: the slot's step left slota its target
                   `((cond ((= *rec-br-exit* 1)
                            (rec-store-state-imm ,(mips-control-off (getf slot :target)) 32 *rec-br-target*))
                           (t (let ((patch (rec-emit-state-branch-zero (rec-nnpc-off) 32 0)))
                                (rec-store-state-imm ,(mips-control-off (getf slot :target)) 32 *rec-br-target*)
                                (rec-patch-rel32 patch))))))
               (let ((r (rec-reg :scratch)))
                 (,next r)
                 (rec-state-out (rec-pc-off) 32 r)
                 (rec-emit-end-pc-keep r)
                 (rec-emit-end-pc-step r ,bytes ,(or mask 0))
                 (rec-store-next-pc r)
                 (rec-state-out (rec-nnpc-off) 32 r))
               (setq *rec-br-kept* 0)
               ;; one next pc needs no check in the block's link, two do: a call with its plan has two
               (cond ((= *rec-br-exit* 1) (rec-note-exit-1 *rec-br-target*))
                     ((/= *rec-br-exit* 0) (rec-note-exit-2 *rec-br-target* ,(cut `(+ *rec-br-pc* ,past)))))
               t)))))))

;;; ---- the direct guest stack ---------------------------------------------------------------------------
;;;
;;; Where the machine declares that its programs keep a well-behaved stack
;;; (its ABI, XSPE_MACHINE_ABI, names the stack pointer; XSPE_MACHINE_STACK_RAM
;;; the RAM it lives in, mapped directly: docs/relaxations.md, "The guest
;;; stack is always ours"), the map holds the stack pointer's host address in
;;; a register of its own (regmap.lisp, :stack-host: H = guest memory's base +
;;; the pointer's offset in its RAM), and an access at a static offset from
;;; the stack pointer is one host access at that offset from H: no address
;;; arithmetic, no test of the map, no interpreter's way for a load.
;;;
;;; The facts. The machine's run loop says whether blocks may use H
;;; (*REC-SP-DIRECT*, with the RAM range *REC-SP-BASE*, *REC-SP-SIZE* the
;;; pointer is in): it tests, before a run, that the stack pointer is in that
;;; range and aligned to the widest access a block makes directly (the GPR's
;;; bytes), and translates again otherwise. A block starts with
;;; the fact that H is right (the entry computes it: REC-EMIT-ENTRY-FACTS).
;;; An instruction whose one result is the stack pointer plus a static value
;;; aligned as above (ADDIU sp, sp, n, as its semantics give it: REC-ADD-BASE)
;;; moves H along and keeps the fact (the stack stays in its RAM: the
;;; relaxation); any other write of the stack pointer, natively, by the
;;; interpreter, or a load put in flight to it, ends the fact for the rest of
;;; the block, whose accesses through the stack pointer then take the generic
;;; way. A block whose fact ended tests the pointer again before it goes on
;;; into another (REC-EMIT-LINK-GUARD). The first pass and the
;;; second follow the fact alike (REC-STACK-AFTER), so that both see the same
;;; accesses as direct.
;;;
;;; A store through the stack pointer is native too, in a machine whose code
;;; is written as data: it still tells the code table (the machine's
;;; REC-STACK-STORE-CHECK: the PS1's code lines), and a store into a line of
;;; translated code goes the interpreter's way, which drops the blocks.

(defmacro rec-stack-if (then &optional else)
  "THEN in a build whose map holds the guest stack pointer's host address (header), else ELSE"
  (if (regmap-opt :stack-host) then else))

(defmacro rec-sp-reg ()
  "the guest's stack pointer, its ABI's (src/core/abi.lisp: the build's XSPE_MACHINE_ABI), a constant"
  (let ((abi (abi-of-build)))
    (if (abi abi :sp) (abi-reg-number abi (abi abi :sp)) 0)))

(defmacro rec-sp-align ()
  "the alignment of the stack pointer the run loop checks: the widest access a block makes directly, a GPR's
   bytes (a static offset aligned to its access then gives an aligned address)"
  (min 4 (floor (rec-gpr-bits) 8)))

(declaim (type u8 *rec-sp-known* *rec-sp-direct*) (type u32 *rec-sp-base* *rec-sp-size*)
         (type u64 *rec-sp-loads* *rec-sp-stores* *rec-sp-generic*))
(defparameter *rec-sp-direct* 0 "1: blocks translated now may address the stack directly (header)")
(defparameter *rec-sp-base* 0 "the RAM range the stack pointer is in for them: its first address")
(defparameter *rec-sp-size* 0 "and its size (a power of two, the base a multiple of it)")
(defparameter *rec-sp-known* 0 "1: at the instruction being translated, H is the stack pointer's host address")
(defparameter *rec-sp-loads* 0 "loads through the stack pointer translated as one host load")
(defparameter *rec-sp-stores* 0 "stores through the stack pointer translated as one host store")
(defparameter *rec-sp-generic* 0 "accesses through the stack pointer translated the generic way: no fact")

(defun rec-stack-access-p (insn)
  "is INSN an access through the stack pointer at a static offset aligned to its size, with the fact (header)?"
  (declare (type u32 insn))
  (rec-stack-if
   (let ((n (rec-acc-bits insn)))
     (declare (type u32 n))
     (and (/= n 0) (not (rec-access-guarded-p insn)) (= (rec-acc-base insn) (rec-sp-reg))
          (= *rec-sp-known* 1) (= (logand (rec-acc-off insn) (- (ash n -3) 1)) 0)))
   nil))

(defun rec-stack-store-p (insn)
  "is INSN a store through the stack pointer a block makes natively?"
  (declare (type u32 insn))
  (rec-stack-if (and (/= (rec-acc-src insn) 255) (rec-stack-access-p insn)) nil))

(defun rec-stack-after (insn native emit)
  "INSN translated (NATIVE: by its code, else by the interpreter; EMIT: in the second pass): the fact after it
   (header), H moved along a native adjustment of the stack pointer"
  (declare (type u32 insn))
  (rec-stack-if
   (progn
   ;; the second pass counts the accesses through the stack pointer, direct or not
   (when (and emit (/= (rec-acc-bits insn) 0) (= (rec-acc-base insn) (rec-sp-reg)))
     (if (and native (rec-stack-access-p insn) (or (/= (rec-load-bits insn) 0) (/= (rec-acc-src insn) 255)))
         (if (/= (rec-load-bits insn) 0)
             (setq *rec-sp-loads* (+ *rec-sp-loads* 1))
             (setq *rec-sp-stores* (+ *rec-sp-stores* 1)))
         (setq *rec-sp-generic* (+ *rec-sp-generic* 1))))
   (when (= *rec-sp-known* 1)
     (let ((d (rec-gpr-dest insn)) (sp (rec-sp-reg)))
       (declare (type u32 d))
       (when (or (= d sp) (= d 255) (= (rec-inflight insn) (+ 32 sp)))
         (let ((off (rec-add-off insn)))
           (declare (type u32 off))
           (if (and native (= d sp) (= (rec-add-base insn) sp) (= (rec-inflight insn) 0)
                    (= (logand off (- (rec-sp-align) 1)) 0))
               (when (and emit (/= off 0))
                 (rec-emit-stack-add (rec-reg :stack-host) off))
               (setq *rec-sp-known* 0)))))))
   nil)
  nil)

(defun rec-stack-begin ()
  "a block's start (both passes): the fact holds where the run loop lets blocks use H; H is a register the
   block holds (its trampolines save it)"
  (rec-stack-if
   (progn (setq *rec-sp-known* *rec-sp-direct*)
          (setq *rec-held-host* (if (= *rec-sp-direct* 1) (ash 1 (rec-reg :stack-host)) 0)))
   nil)
  nil)

(rec-stack-if
 (defun rec-emit-entry-facts ()
   "the entry (after the aliases are loaded): H = guest memory's base + the stack pointer's offset
    in its RAM range"
   (when (= *rec-sp-direct* 1)
     (rec-emit-stack-init (rec-reg :stack-host) (rec-reg :membase) (rec-sp-reg) (- *rec-sp-size* 1)))
   nil))

(defun rec-emit-stack-load (at i insn prev)
  "load INSN through the stack pointer, with the fact (header): one host load at its offset from H"
  (declare (type u64 at) (type u32 i insn) (type u8 prev) (ignore at i))
  (rec-stack-if
   (let ((n (rec-acc-bits insn)) (off (sext 32 (rec-acc-off insn))))
     (declare (type u32 n) (type (signed-byte 32) off))
     (setq *rec-reserved* 0)
     ;; the value in flight lands first (it read the register's old value); one to this load's register stays,
     ;; replaced (REC-LAND)
     (unless (= prev 0) (rec-land prev insn))
     (rec-begin-insn)
     (let ((k (rec-temp)))
       (declare (type u8 k))
       (rec-emit-stack-access (rec-reg :stack-host) 1 n k off)
       (setf (aref *rec-kept* 0) k (aref *rec-loaded* 0) k)
       (setq *rec-reserved* 0)
       (rec-reserve k)
       (rec-load-value insn t)
       (setq *rec-reserved* 0))
     (let ((rt (rec-inflight insn)))
       (declare (type u8 rt) (ignorable rt))
       (rec-with-load-delay (rec-store-state-imm (rec-ldr-off) 8 (wrap 8 (- rt 32))))))
   nil)
  t)

(defun rec-emit-stack-store (at i insn prev)
  "store INSN through the stack pointer, with the fact (header): the machine's code check (REC-STACK-STORE-CHECK,
   its jumps out to the interpreter's way), then one host store at its offset from H; the value in flight lands
   after it (the store read the register's old value)"
  (declare (type u64 at) (type u32 i insn) (type u8 prev))
  (rec-stack-if
   (let ((n (rec-acc-bits insn)) (off (sext 32 (rec-acc-off insn))))
     (declare (type u32 n) (type (signed-byte 32) off))
     (with-rec-guarded-insn (:outs :ram :always t :fallback (rec-access-fallback at i insn))
       (setq *rec-reserved* 0)
       (rec-begin-insn)
       (let ((v (rec-gpr-in (rec-acc-src insn))))
         (declare (type u8 v))
         (rec-stack-store-check off v)
         (rec-emit-stack-access (rec-reg :stack-host) 0 n v off))
       (unless (= prev 0) (rec-land prev insn))))
   nil)
  t)

(defun rec-guard-ok-p (insn)
  "is INSN free of a trap on state, or has that trap a plan? (The plan's temporaries counted)"
  (declare (type u32 insn))
  (or (not (rec-access-guarded-p insn)) (rec-access-guard insn nil)))

(defun rec-emit-guard (insn)
  "an access's trap on state (a coprocessor's use), before the native way: to the interpreter's way where it traps"
  (declare (type u32 insn))
  (when (rec-access-guard insn t)
    (rec-record-out (rec-emit-test-u32-nz (aref *rec-kept* 0) 1))
    (setq *rec-reserved* 0))
  nil)

(defun rec-native-store-p (insn)
  "is INSN a store with plans that the machine's map may write natively (DEFINE-REC-RAM-WRITE)? (Its address
   plans counted)"
  (declare (type u32 insn))
  (and (/= (rec-store-bits insn) 0) (rec-ram-writes-p) (rec-store-addr insn nil) (rec-guard-ok-p insn) t))

(defun rec-store-count (insn)
  "the value's plans of a store the first pass counts (its address's REC-NATIVE-STORE-P counted)"
  (declare (type u32 insn))
  (let ((before *rec-temps-max*) (held (if (= (rec-store-rmw insn) 1) 2 1)))
    (declare (type u8 before held))
    (setq *rec-temps-max* 0)
    (rec-store-value insn nil)
    (let ((need (min (+ *rec-temps-max* held) +rec-nscratch+)))
      (declare (type u8 need))
      (setq *rec-temps-max* (if (> before need) before need))))
  (rec-need-temps (rec-ram-write-temps))
  nil)

;;; A store in a block (memwin.lisp, DEFINE-REC-RAM-WRITE). The block computes the address (REC-STORE-ADDR, plans)
;;; and the value (REC-STORE-VALUE), and the machine's REC-MEM-WRITE writes it where its map's steps hold, its
;;; jumps out to the interpreter's way recorded (REC-RECORD-OUT); the interpreter's way gets the state before the
;;; store, as a load's. A value in flight (a load delay) lands after the store, which read the register's old value.
(defun rec-emit-store (at i insn prev)
  "store INSN at AT, the block's I-th, PREV the GPR a value is in flight to (0 none): to the machine's memory
   natively, else through the interpreter"
  (declare (type u64 at) (type u32 i insn) (type u8 prev))
  (let ((n (rec-store-bits insn)))
    (declare (type u32 n))
    (with-rec-guarded-insn (:outs :ram :fallback (rec-access-fallback at i insn))
      (setq *rec-reserved* 0)
      (rec-begin-insn)
      (rec-emit-guard insn)
      (rec-store-addr insn t)
      (if (= (rec-store-rmw insn) 1)
          (progn
            (setq *rec-acc-insn-i* i)
            (rec-mem-rmw-read n)
            (let ((off (aref *rec-kept* 0)) (ld (aref *rec-loaded* 0)))
              (declare (type u8 off ld))
              (setq *rec-reserved* 0)
              (rec-reserve off)
              (rec-reserve ld)
              (rec-store-value insn t)
              (setf (aref *rec-kept* 0) off)
              (rec-mem-rmw-write n)))
          (progn
            (rec-store-value insn t)
            (rec-mem-write n (rec-store-high insn))))
      (setq *rec-reserved* 0)
      (unless (= prev 0) (rec-land prev insn))
      ;; a unit it waits for (the GTE, by SWC2), on the native way: the interpreter's charges its own
      (rec-emit-units insn)))
  t)

(defun rec-native-access-p (insn)
  "is INSN a load with a native way (REC-NATIVE-LOAD-P), a store through the stack pointer a block makes
   natively, or a store the machine's map may write (REC-NATIVE-STORE-P)?"
  (declare (type u32 insn))
  (or (rec-native-load-p insn) (rec-stack-store-p insn) (rec-native-store-p insn)))

(defun rec-access-count (insn)
  (declare (type u32 insn))
  (cond ((/= (rec-load-bits insn) 0) (rec-load-count insn))
        ((rec-stack-store-p insn)
         (rec-stack-if (progn (rec-count (rec-acc-src insn)) (rec-need-temps 3) nil) nil))
        (t (rec-store-count insn))))

(defun rec-emit-access (at i insn prev)
  (declare (type u64 at) (type u32 i insn) (type u8 prev))
  (cond ((/= (rec-load-bits insn) 0)
         (rec-stack-if
          (if (rec-stack-access-p insn) (rec-emit-stack-load at i insn prev) (rec-emit-load at i insn prev))
          (rec-emit-load at i insn prev)))
        ((rec-stack-store-p insn) (rec-emit-stack-store at i insn prev))
        (t (rec-emit-store at i insn prev))))

(defun rec-native-load-p (insn)
  "is INSN a load with a native way whose address plan holds under its fields? (A value plan that does not, a
   load to r0's on the VR4300, writes nothing, as the load does)"
  (declare (type u32 insn))
  (and (/= (rec-load-bits insn) 0) (rec-load-addr insn nil) (rec-guard-ok-p insn)))

(defun rec-load-count (insn)
  "the value's plans of a load the first pass counts (its address's REC-NATIVE-LOAD-P counted)"
  (declare (type u32 insn))
  (let ((before *rec-temps-max*) (held (if (and (= (rec-word-bits) 32) (= (rec-load-bits insn) 64)) 2 1)))
    (declare (type u8 before held))
    (setq *rec-temps-max* 0)
    (rec-load-value insn nil)
    (let ((need (min (+ *rec-temps-max* held) +rec-nscratch+)))
      (declare (type u8 need))
      (setq *rec-temps-max* (if (> before need) before need))))
  (rec-need-temps 3)
  nil)

;;; A load in a block. The block computes the address (REC-LOAD-ADDR,
;;; plans), and the machine's REC-MEM-READ tests that it is one the host
;;; map gives directly (the N64's RDRAM through KSEG0 or KSEG1, the PS1's
;;; RAM), aligned, and reads it into the kept register, its jumps out to the
;;; interpreter's way recorded (REC-OUT); the value's plans (REC-LOAD-VALUE)
;;; then write it to the register, or into flight with its register in ldr
;;; (a load delay). Any other access (a device, a TLB-mapped, a 64-bit or
;;; misaligned address) is the interpreter's, called from the block
;;; (REC-STEP), as before. With a load delay, the value a former
;;; instruction put in flight lands on the native way once the memory is
;;; read (the address read the register's old value), unless this load is
;;; to the same register: then the native way replaces it. The interpreter's
;;; way gets the state before the load, the value still in flight: its step
;;; computes the address from the base's old value (the base may be the
;;; register in flight) and lands it, or an exception does.

;;; A load in a block (step/window definitions live in memwin.lisp).
(defun rec-emit-load (at i insn prev)
  "load INSN at AT, the block's I-th, PREV the GPR a value is in flight to
   (0 none): from the machine's memory natively, else through the interpreter"
  (declare (type u64 at) (type u32 i insn) (type u8 prev))
  (let ((n (rec-load-bits insn)))
    (declare (type u32 n))
    (with-rec-guarded-insn (:outs :ram :fallback (rec-access-fallback at i insn))
      ;; the temporaries free again: REC-NATIVE-LOAD-P counted the plans
      (setq *rec-reserved* 0)
      (rec-begin-insn)
      (rec-emit-guard insn)
      (rec-load-addr insn t)
      (setq *rec-acc-insn-i* i)
      (rec-mem-read n (rec-load-high insn))
      ;; the value's plans
      (setf (aref *rec-loaded* 0) (aref *rec-kept* 0))
      (setq *rec-reserved* 0)
      (rec-reserve (aref *rec-kept* 0))
      (when (= (rec-word-bits) 32)
        (setf (aref *rec-loaded* 1) (aref *rec-kept* 1))
        (when (= n 64) (rec-reserve (aref *rec-kept* 1))))
      ;; the value in flight lands on the native way only: the interpreter's way runs the load's step from the state
      ;; before it, which reads the base's old value and lands it itself (the base may be the register it lands in)
      (unless (= prev 0)
        (rec-land prev insn))
      (rec-load-value insn t)
      (setq *rec-reserved* 0)
      (let ((rt (rec-inflight insn)))
        (declare (type u8 rt) (ignorable rt))
        (rec-with-load-delay (rec-store-state-imm (rec-ldr-off) 8 (wrap 8 (- rt 32)))))))
  t)

;;; ---- an instruction's own interpreter entry ---------------------------------------------------------------
;;; (define-mips-rec-steps M ENTRY BODY [:prefix P] [:pos T] [:fetch T] [:address A]): for each instruction of model M (a keyword), an
;;; entry (C name p_<index>, P's name in lower case: rec_step_<index> by default) of (cpu insn pos), or of (cpu
;;; insn) with :pos nil, whose word was decoded when its block was translated: BODY, a macro of one form, around
;;; the instruction's function as M's step runs it (exec.lisp, MIPS-INSN-STEP: no decoding switch);
;;; and A (P-ADDRESS by default: REC-STEP-ADDRESS), which gives it, or ENTRY (the machine's step that fetches and decodes) for a
;;; word that no instruction decodes, counted in *REC-DECODING-STEPS* (the interpreter calls translated to the
;;; step that decodes). FETCH keeps the fetch for a bus that charges it or translates the address. A translated
;;; word is valid until a write drops its block. Each machine still supplies the whole step for the reference.

(declaim (type u64 *rec-decoding-steps* *rec-calls-run*))
(defparameter *rec-calls-run* 0 "interpreter calls blocks made at run time (a machine's BODY counts them)")
(defparameter *rec-decoding-steps* 0 "interpreter calls translated to the step that decodes, not to an own entry (above)")

(defmacro define-mips-rec-steps (m entry body &key (prefix "REC-STEP") (pos t) fetch address)
  (let* ((isa (isa.mips:mips-model-isa m))
         (insns (isa-insn-list isa))
         (decode (intern (format nil "~A-DECODE" (symbol-name m)) :isa.mips))
         (c (substitute #\_ #\- (string-downcase prefix)))
         (plen (length prefix))
         (count-prefix (intern (if (and (> plen 5) (string= (subseq prefix (- plen 5)) "-STEP"))
                                   (subseq prefix 0 (- plen 5))
                                   prefix)
                               :rec))
         (counts (intern (format nil "*~A-INTERP-COUNTS*" (symbol-name count-prefix)) :rec)))
    (flet ((name (i) (intern (format nil "~A/~A" prefix (symbol-name (insn-name i))) :rec)))
      `(progn
         (define-rec-interp-counts ,count-prefix
           ,(loop for i in insns collect (cons (insn-index i) (string-downcase (symbol-name (insn-name i))))))
         ,@(loop for i in insns
                 for idx = (insn-index i)
                 collect `(define-entry ,(name i) ,(format nil "~A_~D" c idx)
                              ,(if pos '(cpu insn pos) '(cpu insn))
                            (declare (type isa.mips::mips cpu) (type u32 insn ,@(when pos '(pos))))
                            (setf (aref ,counts ,idx) (wrap 64 (+ (aref ,counts ,idx) 1)))
                            (,body (isa.mips::mips-insn-step ,m ,(insn-name i) ,fetch))))
         (define-rec-entry-group ,(intern (format nil "~A-STEP-ENTRIES" (symbol-name count-prefix)) :rec)
           ,@(loop for i in insns collect (name i))
           ,entry)
         (defun ,(or address (intern (format nil "~A-ADDRESS" prefix) :rec)) (insn)
           "the interpreter entry for INSN: its instruction's own, else the step that decodes (above)"
           (declare (type u32 insn))
           (,(intern (format nil "~A-STEP-ENTRIES" (symbol-name count-prefix)) :rec))
           (case (,decode insn)
             ,@(loop for i in insns
                     collect `(,(insn-index i) (entry-address ,(name i))))
             (t (setq *rec-decoding-steps* (+ *rec-decoding-steps* 1))
                (entry-address ,entry))))))))

(define-mips-cpu-parts define-mips-block-glue :step-address rec-step-address :cpu t
  :access-p rec-native-access-p :count-access rec-access-count :emit-access rec-emit-access)

(defun rec-emit-slot-state ()
  "emit MIPS delay-slot architectural state before a trapping delay-slot fallback (rec-seed-join)"
  (rec-slot-state))

;; the summary's MIPS part (block.lisp's REC-SAY-BLOCKS before it): the code lines dropped (DEFINE-REC-CODE-CHECK)
;; and the branches in blocks (DEFINE-MIPS-BLOCK-GLUE's counts)
(defmacro rec-say-mips-code (&key (cpu 0) (dropped '*rec-dropped*))
  "CPU: the place of the CPU in REC-MIPS-ISAS; DROPPED: the count of the code lines dropped of its code memory"
  (flet ((count-of (n) (intern (format nil "*~A-~A*" (symbol-name (mips-cpu-prefix cpu)) n) :rec)))
    `(progn (host-write-string ", lines dropped ") (host-write-udec ,dropped)
            (host-write-string ", branches ") (host-write-udec ,(count-of "BRANCHES"))
            (host-write-string " (native slots ") (host-write-udec ,(count-of "SLOTS-NATIVE")) (host-write-string ")")
            nil)))

;;; BY HAND (#1299): a wait loop found by its shape. Wanted: DEFINE-WAIT-TURN, which proves one turn.
;; (define-rec-self-loop RAM-BYTES): REC-SELF-LOOP, whether the code at a pc is a branch to itself whose delay slot
;; is the canonical NOP (word 0, SLL r0, r0, 0) -> 0: none; 1: an unconditional one; 2: a conditional one. What
;; the branch is comes from the blocks' own reading of it (REC-BRANCH-KIND, REC-BRANCH-TARGET); the machine gives
;; REC-PHYS (where a block may start) and RAM-BYTES, its RAM's size (a form). A run loop runs such a loop's
;; instructions at once (the N64's CPU-STEPS).
(defmacro define-rec-self-loop (ram-bytes)
  `(defun rec-self-loop (pc)
     "0: the code at PC is no self-loop; 1: an unconditional one; 2: a conditional one (mips.lisp)"
     (declare (type u64 pc))
     (let ((p (rec-phys pc)))
       (if (and (/= p #xFFFFFFFF) (< (+ p 4) ,ram-bytes) (= (isa.mips::mips-bus-read32 (+ p 4)) 0))
           (let* ((w (isa.mips::mips-bus-read32 p)) (kind (rec-branch-kind w)))
             (if (and (/= kind 0) (= (logand kind 8) 0) (= (rec-branch-target w (wrap 32 pc)) (wrap 64 (sext 32 pc))))
                 (if (= (logand kind 3) 2) 1 2)
                 0))
           0))))

;;; ---- a machine's devices, reached from inside a block ----------------------------------------------------------

(defmacro define-mips-io-entries (machine retired)
  "what a block calls for an aligned access that its memory has not (DEFINE-CPU-SLICE :io): the bus's own, with the clock, the
   instructions counted in RETIRED, right; no register alias is written back or read again. The bus takes an 8- or 16-bit
   store in its byte lanes of the word. A store returns whether it dirtied translated code, where the block is left"
  (flet ((of (n) (or (find-symbol n (find-package machine)) (error "define-mips-io-entries: ~S has no ~A" machine n)))
         (named (way n) (intern (format nil "REC-IO-~A~D" way n) :rec))
         (c-name (way n) (format nil "rec_io_~(~A~)~D" way n))
         (bus (way n) (or (find-symbol (format nil "MIPS-BUS-~A~D" way n) :isa.mips) (error "no MIPS-BUS-~A~D" way n))))
    (let ((sizes '(8 16 32 64)) (clock `(setf ,retired (wrap 64 (+ *rec-blk-retired* pos)))))
      `(progn
         ,@(loop for n in sizes
                 collect `(define-entry ,(named "READ" n) ,(c-name "READ" n) (cpu addr pos)
                            (declare (type isa.mips::mips cpu) (type u32 addr pos))
                            ,clock
                            (the u64 (,(bus "READ" n) addr)))
                 collect `(define-entry ,(named "WRITE" n) ,(c-name "WRITE" n) (cpu addr val pos)
                            (declare (type isa.mips::mips cpu) (type u32 addr pos) (type u64 val))
                            ,clock
                            (,(bus "WRITE" n) addr
                             ,(cond ((= n 64) 'val)
                                    ((= n 32) '(ldb (byte 32 0) val))
                                    (t `(wrap 32 (ash (ldb (byte 32 0) val) (* 8 (logand addr ,(- 4 (floor n 8)))))))))
                            (or (/= ,(of "*CODE-NDIRTY*") 0) (/= ,(of "*CODE-OVERFLOW*") 0))))
         (define-rec-entry-group rec-io-entries
           ,@(loop for way in '("READ" "WRITE") append (loop for n in sizes collect (named way n))))
         ,@(loop for way in '("READ" "WRITE")
                 collect `(defun ,(intern (format nil "REC-IO-~A-ENTRY" way) :rec) (n)
                            (declare (type u32 n))
                            (rec-io-entries)
                            (case n
                              ,@(loop for n in sizes collect `(,n (entry-address ,(named way n))))
                              (t 0))))))))
