;;;; spu.lisp - host-neutral SPU recompiler glue: local code, interpreter entries and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host-neutral glue of the SPU guest (src/isa/spu), shared across
;;;; hosts with derived register maps (define-auto-regmap). Its code lives in
;;;; its local store, which jobs, DMA, the HLE and its own stores rewrite:
;;;; blocks are kept by their words (lcode.lisp), one table instance per
;;;; local store. On 64-bit hosts with vector registers and local-code
;;;; chaining (:lcode-chain t: x86-64, A64), plans come from rec-host-tilings and blocks
;;;; chain per instance; on 32-bit scalar hosts (:word-bits 32, :lcode-chain
;;;; nil), strided 32-bit word plans lower to (:word n) and blocks run one at
;;;; a time.
;;;;
;;;; (spu-rec-run cpu inst limit) is isa.spu:spu-run's contract with blocks:
;;;; run until the SPU stops, halts or blocks on a channel, or LIMIT
;;;; instructions ran (a SPU blocked on a channel that became ready resumes
;;;; first) -> the number run. INST names its local store's instance.
;;;; With *spu-rec-lockstep* 1 every block is checked against the
;;;; interpreter run from the same state: every slot of the state compared
;;;; (define-state-mirror), the block's words compared on every entry
;;;; (*lcode-check*), a difference said and counted in *spu-rec-mismatches*
;;;; and the run going on from the interpreter's state. A block that ended
;;;; by a call into the machine (a channel, a stop, a halt) is checked up to
;;;; the call, against the state the call began from: what the MFC does
;;;; reaches main memory, which the check does not copy, so a second run of
;;;; the call would see the first one's DMA (a putllc over the line the
;;;; first one wrote fails). They are counted in *spu-rec-calls*.

(in-package :rec)

;;; ---- its local code ---------------------------------------------------------------------------

(defun spu-rec-fetch (ls addr)
  "the instruction word at ADDR of the local store LS (big-endian)"
  (declare (type (simple-array (unsigned-byte 8) (262144)) ls) (type u32 addr))
  (logior (ash (aref ls addr) 24) (ash (aref ls (1+ addr)) 16) (ash (aref ls (+ addr 2)) 8)
          (aref ls (+ addr 3))))

;; one table instance per local store; with the PS3's HLE in the build, its
;; SPU pool must fit (spu.lisp's SPU-MAX), or the build stops
(defmacro define-spu-local-code ()
  `(define-local-code isa.spu::spu
     :machine (let ((s (and (find-package :sys.ps3.lv2) (find-symbol "SPU-MAX" :sys.ps3.lv2))))
                (and s (boundp s) (symbol-value s)))
     :fetch spu-rec-fetch :mem-type (simple-array (unsigned-byte 8) (262144))
     ,@(when (host-layer (rec-host-key) :lcode-chain)
         '(:fast-bits 16 :slot-bits 18 :pool-bits 22))))

(define-spu-local-code)

;; an SPU instruction's own write into its local store (a store, the MFC's
;; DMA), through the space's write hook (defmem spu): a write that hits a
;; block of the running instance makes the block leave after it
(defun isa.spu::spu-mem-wrote (cpu addr nbytes)
  (declare (type isa.spu:spu cpu) (type u32 addr nbytes))
  (if (lcode-written addr nbytes)
      (progn (setf (isa.spu::spu-chain-leave cpu) 1) t)
      nil))

;;; ---- the guest ---------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spu-machine-call-p (insn)
    "does INSN call into the machine (a channel: an effect of a defined
     function other than a memory write)? Read from its
     semantics, with the SPU's state readers pure (isel's GUEST-READERS).
     What such a call does may reach past the SPU's state (the MFC's DMA
     into main memory)"
    (let ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu)))
      (some (lambda (p)
              (let ((k (car p)))
                (and (consp k) (eq (car k) :effect) (symbolp (second k)) (fboundp (second k))
                     (not (member (symbol-name (second k)) '("SMEM-WRITE" "WMEM-WRITE" "MEM-WRITE")
                                  :test #'string=)))))
            (isel::guest-writes insn (isel::guest-assumptions insn)))))

  (defun spu-ends-block-p (insn)
    "does INSN end a block: it writes npc (DEFCONTROL) or the status
     (DEFEXCEPTIONS' place: a stop, a halt, which the run loop reads), or it
     calls into the machine (spu-machine-call-p)?"
    (and (or (spu-machine-call-p insn)
             (let ((ends (list (getf (find-control 'isa.spu::spu) :npc)
                               (core::exct-place (find-exceptions 'isa.spu::spu))))
                   (isel::*pure-fns* (isel::guest-readers 'isa.spu::spu)))
               (some (lambda (p) (and (consp (car p)) (eq (caar p) :place) (member (second (car p)) ends :test #'equal)))
                     (isel::guest-writes insn (isel::guest-assumptions insn)))))
         t))

  (defvar *spu-rec-clock* (if (find-package :sys.ps3.lv2) :system :insns)
    "what SPU-TIMEBASE counts: :INSNS, the instructions that the SPU ran (an SPU alone, src/isa/spu/chan.lisp), whose
     count moves when a run of blocks returns, so that a block that asks for the time ends the run and none goes on
     into it; or :SYSTEM, a clock of the machine's own (LV2's, the PPU's time base), the same in a run as after it")

  (defun spu-no-chain-p (insn)
    "does INSN disable chaining out of its block? Nothing does where the clock is the system's: a channel that changes
     what may interrupt leaves by its guard while interrupts are on (spu-event-channel-p). Where the clock counts
     instructions, channels that alter the decrementer, unmask/acknowledge/read events, or read the decrementer; and
     bisled. E=1, D=0 indirect branches and wrch MFC_Cmd/MFC_WrListStallAck chain through rec-emit-link-guard"
    (when (eq *spu-rec-clock* :insns) (spu-time-or-event-p insn)))

  (defun spu-event-channel-p (insn)
    "does INSN, where the clock is the system's, change what may interrupt the SPU, or when: a channel of the events or
     the decrementer's write? The block goes on into the next one while interrupts are off (rec-emit-link-guard)"
    (when (eq *spu-rec-clock* :system) (spu-time-or-event-p insn)))

  (defun spu-time-or-event-p (insn)
    "does INSN alter or read the decrementer, unmask, acknowledge or read events, or is it bisled? -> nil, T, or a form
     of the instruction word INSN"
    (let* ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
           (writes (isel::guest-writes insn (isel::guest-assumptions insn)))
           (has-effect (lambda (name)
                         (some (lambda (p)
                                 (let ((k (car p)))
                                   (and (consp k) (eq (car k) :effect) (symbolp (second k))
                                        (string= (symbol-name (second k)) name))))
                               writes))))
      (cond
        ((funcall has-effect "SPU-CHAN-WRITE")
         `(case (ldb (byte 7 7) insn)
            ((,isa.spu::+spu-rdeventstat+ ,isa.spu::+spu-wreventmask+ ,isa.spu::+spu-wreventack+
              ,isa.spu::+spu-wrdec+) t)
            (t nil)))
        ((funcall has-effect "SPU-CHAN-READ")
         `(case (ldb (byte 7 7) insn)
            ((,isa.spu::+spu-rdeventstat+ ,isa.spu::+spu-rddec+) t)
            (t nil)))
        ((funcall has-effect "SPU-CHAN-COUNT")
         `(= (ldb (byte 7 7) insn) ,isa.spu::+spu-rdeventstat+))
        ((funcall has-effect "SPU-EVENT-PENDING") t)
        (t nil))))

  (defun spu-mfc-cmd-write-p (insn)
    "does INSN write channels (wrch)?"
    (let* ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
           (writes (isel::guest-writes insn (isel::guest-assumptions insn))))
      (and (some (lambda (p)
                   (let ((k (car p)))
                     (and (consp k) (eq (car k) :effect) (symbolp (second k))
                          (string= (symbol-name (second k)) "SPU-CHAN-WRITE"))))
                 writes)
           t)))

  (defun spu-ie-enable-p (insn)
    "does INSN write spu-ie (an indirect branch with D/E bits)?"
    (let* ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
           (writes (isel::guest-writes insn (isel::guest-assumptions insn))))
      (and (some (lambda (p)
                   (and (consp (car p)) (eq (caar p) :place)
                        (equal (second (car p)) '(isa.spu:spu-ie cpu))))
                 writes)
           t)))

  (defun spu-timebase-read-p (insn)
    "does INSN read a spu-timebase that counts instructions (decrementer or event status read/write/ack, or bisled)?"
    (when (eq *spu-rec-clock* :insns) (spu-reads-time-p insn)))

  (defun spu-reads-time-p (insn)
    "does INSN read spu-timebase (decrementer or event status read/write/ack, or bisled)?"
    (let* ((isel::*pure-fns* (isel::guest-readers 'isa.spu::spu))
           (writes (isel::guest-writes insn (isel::guest-assumptions insn)))
           (has-effect (lambda (name)
                         (some (lambda (p)
                                 (let ((k (car p)))
                                   (and (consp k) (eq (car k) :effect) (symbolp (second k))
                                        (string= (symbol-name (second k)) name))))
                               writes))))
      (cond
        ((funcall has-effect "SPU-CHAN-WRITE")
         `(case (ldb (byte 7 7) insn)
            ((,isa.spu::+spu-rdeventstat+ ,isa.spu::+spu-wreventack+ ,isa.spu::+spu-wrdec+) t)
            (t nil)))
        ((funcall has-effect "SPU-CHAN-READ")
         `(case (ldb (byte 7 7) insn)
            ((,isa.spu::+spu-rdeventstat+ ,isa.spu::+spu-rddec+) t)
            (t nil)))
        ((funcall has-effect "SPU-CHAN-COUNT")
         `(= (ldb (byte 7 7) insn) ,isa.spu::+spu-rdeventstat+))
        ((funcall has-effect "SPU-EVENT-PENDING") t)
        (t nil)))))

(defmacro define-spu-timebase-p ()
  (let ((clauses nil))
    (dolist (i (isa-insn-list 'isa.spu::spu))
      (let ((r (spu-timebase-read-p i)))
        (when r
          (push `(and (= (logand insn ,(insn-mask i)) ,(insn-match i))
                      ,(if (eq r t) t r))
                clauses))))
    `(defun spu-rec-timebase-p (insn)
       "T when SPU instruction word INSN reads the decrementer or event status"
       (declare (type u32 insn))
       (or ,@(nreverse clauses)))))

(define-spu-timebase-p)

(defmacro define-spu-event-channel-p ()
  (let ((clauses nil))
    (dolist (i (isa-insn-list 'isa.spu::spu))
      (let ((r (spu-event-channel-p i)))
        (when r
          (push `(and (= (logand insn ,(insn-mask i)) ,(insn-match i)) ,r) clauses))))
    `(defun spu-rec-event-channel-p (insn)
       "T when SPU instruction word INSN changes what may interrupt, in a run that goes on past it (spu-event-channel-p)"
       (declare (type u32 insn) (ignorable insn))
       (or ,@(nreverse clauses)))))

(define-spu-event-channel-p)

(defmacro define-spu-ie-branch-p ()
  (let ((clauses nil))
    (dolist (i (isa-insn-list 'isa.spu::spu))
      (when (spu-ie-enable-p i)
        (push `(= (logand insn ,(insn-mask i)) ,(insn-match i)) clauses)))
    `(defun spu-rec-ie-branch-p (insn)
       "T when SPU instruction word INSN is an indirect branch with E=1, D=0 (bits 18=1, 19=0)"
       (declare (type u32 insn))
       (and (logbitp 18 insn) (not (logbitp 19 insn))
            (or ,@(nreverse clauses))))))

(define-spu-ie-branch-p)

(defmacro define-spu-mfc-cmd-p ()
  (let ((clauses nil))
    (dolist (i (isa-insn-list 'isa.spu::spu))
      (when (spu-mfc-cmd-write-p i)
        (push `(= (logand insn ,(insn-mask i)) ,(insn-match i)) clauses)))
    `(defun spu-rec-mfc-cmd-p (insn)
       "T when SPU instruction word INSN is wrch to MFC_Cmd or MFC_WrListStallAck"
       (declare (type u32 insn))
       (and (let ((ch (ldb (byte 7 7) insn)))
              (or (= ch ,isa.spu::+mfc-cmd+) (= ch ,isa.spu::+mfc-wrliststallack+)))
            (or ,@(nreverse clauses))))))

(define-spu-mfc-cmd-p)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun spu-hook-p (insn)
    "no SPU instruction calls the HLE's hooks"
    (declare (ignore insn))
    nil)

  (defun spu-word-form (x)
    "X, a part of a 32-bit-host isel variant, with its strided word leaves and targets in
     gen.lisp's terms: (:reg f) / (:reg (+ (* k 128) f)) -> (:word (+ (* 4 f) k)),
     (:gpr ...) -> (:word ...), (:gpr-then ...) / (:gpr-seq ...) -> (:word-then ...)."
    (labels ((word-index (arg)
               (cond ((integerp arg) (* 4 arg))
                     ((symbolp arg) `(* 4 ,arg))
                     ((and (consp arg) (eq (car arg) '+) (= (length arg) 3))
                      (let* ((a (second arg)) (b (third arg))
                             (off (cond ((integerp a) a) ((integerp b) b)))
                             (f (cond ((integerp a) b) ((integerp b) a))))
                        (cond ((and off (symbolp f) (zerop (mod off 128)))
                               (let ((k (floor off 128)))
                                 (if (= k 0) `(* 4 ,f) `(+ (* 4 ,f) ,k))))
                              ((and (consp a) (eq (car a) '*) (= (length a) 3)
                                    (integerp (second a)) (eql (third a) 128) (symbolp b))
                               (let ((k (second a)))
                                 (if (= k 0) `(* 4 ,b) `(+ (* 4 ,b) ,k))))
                              ((and (consp a) (eq (car a) '*) (= (length a) 3)
                                    (eql (second a) 128) (integerp (third a)) (symbolp b))
                               (let ((k (third a)))
                                 (if (= k 0) `(* 4 ,b) `(+ (* 4 ,b) ,k))))
                              (t arg))))
                     (t arg))))
      (cond ((atom x) x)
            ((eq (car x) 'quote) x)
            ((and (eq (car x) :reg) (consp (cdr x)))
             (list :word (word-index (second x))))
            ((eq (car x) :gpr)
             (list :word (word-index (second x))))
            ((member (car x) '(:gpr-then :gpr-seq))
             (list :word-then (word-index (second x))))
            (t (cons (spu-word-form (car x)) (spu-word-form (cdr x)))))))

  (defun spu-word-unmapped-slot-p (x slots32)
    "True if X targets or reads a :slot not in SLOTS32 (e.g., 128-bit fpscr and
     its synthetic multi-limb fpscr-hi/l2/l3 slots, or 8-bit ie), or a native
     :call (32-bit hosts do not lower defcall natively)."
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((member (car x) '(:call :call-arg :call-result)) t)
          ((and (eq (car x) :slot) (consp (cdr x)) (symbolp (second x)))
           (not (member (second x) slots32)))
          (t (or (spu-word-unmapped-slot-p (car x) slots32)
                 (spu-word-unmapped-slot-p (cdr x) slots32)))))

  (defun spu-rec-plans ()
    "the SPU plans for the active host: strided 32-bit words on 32-bit hosts, else rec-host-tilings
     with inline write-filter slot writes stripped where rec-space-store-check handles them"
    (let ((plans (rec-host-tilings 'isa.spu::spu 'isa.spu::spu)))
      (if (= (host-layer (rec-host-key) :word-bits) 32)
          (let ((slots32 (loop for (s . w) in (isel::guest-slots 'isa.spu::spu)
                               when (eql w 32) collect s)))
            (loop for (name . variants) in plans
                  for kept = (remove-if (lambda (v) (spu-word-unmapped-slot-p v slots32)) variants)
                  when kept collect (cons name (mapcar #'spu-word-form kept))))
          (rec-space-strip-filter-plans 'isa.spu::spu plans)))))

;;; ---- lockstep ----------------------------------------------------------------------------------

(declaim (type u8 *spu-rec-enabled* *spu-rec-lockstep*)
         (type u64 *spu-rec-checked* *spu-rec-mismatches* *spu-rec-calls*)
         (type u8 *spu-rec-pre-taken*) (type u32 *spu-rec-pre-word* *spu-rec-pre-index*)
         (type isa.spu:spu *spu-rec-ref* *spu-rec-pre*))
(defparameter *spu-rec-enabled* 1 "0: SPUs run interpreted")
(defparameter *spu-rec-lockstep* 0 "1: every block checked against the interpreter (spu-rec-set-lockstep)")

(defun spu-rec-set-lockstep (v)
  "lockstep on (V 1) or off, the table's compare on every entry with it: set
   before any SPU runs, so the run loops of several threads only read them"
  (declare (type u8 v))
  (setq *spu-rec-lockstep* v *lcode-check* v)
  nil)
(defparameter *spu-rec-checked* 0 "blocks checked against the interpreter")
(defparameter *spu-rec-mismatches* 0 "blocks whose state differed from the interpreter's")
(defparameter *spu-rec-calls* 0
  "of the blocks checked, those that ended by a call into the machine: checked up to the call")
(defparameter *spu-rec-ref* (isa.spu:make-spu) "the interpreter's state, in lockstep")
(defparameter *spu-rec-pre* (isa.spu:make-spu) "lockstep: the block's state as its call into the machine began")
(defparameter *spu-rec-pre-taken* 0 "1: the block ran a call into the machine, *spu-rec-pre* its state then")
(defparameter *spu-rec-pre-word* 0 "the word the call's entry was given")
(defparameter *spu-rec-pre-index* 0 "the instruction whose entry the call was")

(define-state-mirror spu-mirror-copy spu-mirror-same isa.spu:spu
  ;; the write filter's pages (defmem spu): the run loop's, which an interpreter alone keeps none of;
  ;; chain-leave and the recompiler's spill area
  :unchecked (code-pages written-pages wanted-pages chain-leave rec-spill))

;; why the singles left the host's own operation (core's MODE-LEAVE-TESTS): each step of one is asked, so where the cold
;; end calls the interpreter (*REC-COLD-EXACT* 0, or no room there) the counts are of all that left
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *spu-leave-reasons* '(:other :large :denormal :small))
  (defparameter *spu-leaves*
    (loop for i in (isa-insn-list 'isa.spu::spu)
          for writes = (isel:guest-effects 'isa.spu::spu i (isel::guest-assumptions i) :memory-model #'identity)
          for (nil op args params vecs flags) = (and (consp writes) (core::mode-lane-map writes 'isa.spu::spu))
          when op collect (list i op args params vecs flags))
    "((insn op args params registers flags) ...): the instructions of singles")
  (unless *spu-leaves* (error "the SPU has no instruction of singles whose leaves can be counted (MODE-LANE-MAP)"))
  (defun spu-leave-form (i insn run)
    "RUN, the step of I, one of *SPU-LEAVES*, whose word is INSN, and its count: the first reason of the first lane that has
     one. The result asked is the instruction's own, so an operand of the exponent 255 is asked for beside it"
    (destructuring-bind (op args params vecs flags) (cdr (assoc i *spu-leaves*))
      (flet ((lanes (field)
               (let ((f (find field (insn-fields i) :key #'first :test #'core::same-name-p)))
                 `(aref (isa.spu:spu-gpr cpu) (ldb (byte ,(third f) ,(second f)) ,insn)))))
        (let ((regs (loop for nil in vecs collect (gensym "V"))) (r (gensym "R")))
          `(let ,(loop for v in regs for x in vecs collect `(,v ,(lanes (find-if #'symbolp (reverse (if (consp (car (last x))) (car (last x)) x))))))
             (declare (type u128 ,@regs))
             ,run
             (let ((why 0) (result ,(lanes 'rt)))
               (declare (type u32 why) (type u128 result))
               (dotimes (lane 4)
                 (let (,@(loop for p in params for v in regs collect `(,p (ldb (byte 32 (* 32 lane)) ,v)))
                       (,r (ldb (byte 32 (* 32 lane)) result)))
                   (declare (type u32 ,@params ,r))
                   (when (= why 0)
                     (setq why (cond ((or ,@(loop for p in params collect `(= (logand ,p #x7F800000) #x7F800000))) 1)
                                     ,@(loop for (reason . tests) in (core::mode-leave-tests op args params r flags)
                                             collect `((or ,@tests) ,(position reason *spu-leave-reasons*)))
                                     (t 0))))))
               (spu-left ,(position i *spu-leaves* :key #'first) why))))))))

(defmacro define-spu-leave-counts ()
  (let ((n (* (length *spu-leaves*) (length *spu-leave-reasons*))))
    `(progn
       (declaim (type (simple-array u64 (,n)) *spu-rec-leaves*))
       (defparameter *spu-rec-leaves* (make-array ,n :element-type 'u64 :initial-element 0)
         "the singles' steps by instruction (*SPU-LEAVES*) and reason (*SPU-LEAVE-REASONS*)")
       (defun spu-left (k why)
         (declare (type u32 k why))
         (let ((at (+ (* ,(length *spu-leave-reasons*) k) why)))
           (setf (aref *spu-rec-leaves* at) (wrap 64 (+ (aref *spu-rec-leaves* at) 1))))
         nil)
       (defun spu-rec-say-leaves ()
         "a line of the instructions of singles that ran interpreted, by reason"
         (let ((said 0))
           (declare (type u8 said))
           ,@(loop for (i) in *spu-leaves* for k from 0
                   for at = (* k (length *spu-leave-reasons*))
                   collect `(unless (= 0 ,@(loop for j below (length *spu-leave-reasons*) collect `(aref *spu-rec-leaves* ,(+ at j))))
                              (host-write-string (if (= said 0) "run: spu singles off the host's operation: " "; "))
                              (setq said 1)
                              (host-write-string ,(string-downcase (symbol-name (insn-name i))))
                              ,@(loop for reason in *spu-leave-reasons* for j from 0
                                      append `((host-write-string ,(format nil " ~(~A~) " reason))
                                               (host-write-udec (aref *spu-rec-leaves* ,(+ at j)))))))
           (when (= said 1) (host-newline)))
         nil))))
(define-spu-leave-counts)

(defmacro spu-step-body (fn)
  "one SPU instruction (its function FN) as spu-step runs it, the decoding
   done, its count left to the run loop: true when the block must be left
   (the SPU stopped, halted or blocks, it went elsewhere than the next
   instruction, or it wrote into a block of its own). In lockstep, a call
   into the machine keeps the state it began from (spu-rec-check)"
  (let* ((c (find-control 'isa.spu::spu)) (aw (getf c :addr-width)) (ib (getf c :insn-bytes))
         (i (find fn (isa-insn-list 'isa.spu::spu) :key #'insn-fn :test #'equal))
         (call (and i (spu-machine-call-p i))))
    `(with-isa (isa.spu::spu)
       (let ((pc (isa.spu:spu-pc cpu)))
         ,@(when call
             `((unless (= *spu-rec-lockstep* 0)
                 (spu-mirror-copy *spu-rec-pre* cpu)
                 ;; npc is dead here: step-begin below writes it from pc
                 ;; before the instruction runs. Native code leaves it as
                 ;; the block found it; the interpreter, between two
                 ;; instructions, holds it equal to pc (step-end)
                 (setf (isa.spu:spu-npc *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*))
                 (setq *spu-rec-pre-taken* 1 *spu-rec-pre-word* insn *spu-rec-pre-index* ,(insn-index i)))))
         (step-begin)
         ,(if (assoc i *spu-leaves*) (spu-leave-form i 'insn `(,fn cpu insn)) `(,fn cpu insn))
         (step-end)
         (or (not (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+))
             (/= (isa.spu:spu-pc cpu) (wrap ,aw (+ pc ,ib)))
             (/= (host-lcode-leave) 0))))))

;; a word that is no instruction: executed (an invalid one halts the SPU)
(define-entry spu-rec-step "spu_rec_step" (cpu insn)
  (declare (type isa.spu:spu cpu) (type u32 insn))
  (spu-step-body isa.spu:spu-execute))

;; lockstep hook called right before a native machine defcall (channels), on hosts with local-code chaining
(defmacro define-spu-guest ()
  (if (host-layer (rec-host-key) :lcode-chain)
      '(progn
         (define-entry spu-rec-pre-call "spu_rec_pre_call" (cpu insn)
           (declare (type isa.spu:spu cpu) (type u32 insn))
           (unless (= *spu-rec-lockstep* 0)
             (spu-mirror-copy *spu-rec-pre* cpu)
             (setf (isa.spu:spu-npc *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*))
             (setq *spu-rec-pre-taken* 1 *spu-rec-pre-word* insn *spu-rec-pre-index* (isa.spu:spu-decode insn)))
           nil)
         (defun rec-emit-link-guard ()
           "on SPU E=1, D=0 indirect branches, leave when spu-ie is 1 and
            (event-mask & (event-stat | +spu-event-tm+)) != 0. Any event the SPU can raise
            itself while interrupts are on is either the decrementer (+spu-event-tm+, which
            leaves here so spu-rec-run caps the budget) or from its own MFC command (whose
            guard below leaves whenever spu-ie is 1); a channel that changes the event mask or
            the decrementer ends the chain (spu-no-chain-p), or leaves here when spu-ie is 1
            (spu-event-channel-p), and events raised by another thread have no fixed
            instruction boundary and may be taken at the end of the turn. On wrch MFC_Cmd /
            MFC_WrListStallAck, leave when chain-leave is set (DMA wrote a code page or
            spu-ie is 1)"
           (cond
             ((/= *rec-cell-per-inst* 1) 0)
             ((spu-rec-ie-branch-p *rec-insn-word*)
              (rec-guard-slot8-mask-or-imm (slot-offset isa.spu::spu isa.spu::ie)
                                           (slot-offset isa.spu::spu isa.spu::event-mask)
                                           (slot-offset isa.spu::spu isa.spu::event-stat)
                                           isa.spu:+spu-event-tm+))
             ((spu-rec-mfc-cmd-p *rec-insn-word*)
              (rec-guard-slot8 (slot-offset isa.spu::spu isa.spu::chain-leave)))
             ((spu-rec-event-channel-p *rec-insn-word*)
              (rec-guard-slot8 (slot-offset isa.spu::spu isa.spu::ie)))
             (t 0)))
         (define-rec-space isa.spu::spu)
         (define-rec-guest :spu :isa isa.spu::spu :prefix spu-rec :table :local :decode isa.spu:spu-decode
           :fetch spu-rec-fetch :plans (spu-rec-plans) :ends-block-p spu-ends-block-p :hook-p spu-hook-p
           :step spu-step-body :step-default spu-rec-step :chain t :probe t
           :no-chain-p spu-no-chain-p :no-probe-in-p spu-rec-timebase-p
           :call-hook spu-rec-pre-call :call-hook-if (/= *spu-rec-lockstep* 0)))
      '(progn
         (defun rec-emit-link-guard ()
           "on SPU E=1, D=0 indirect branches, leave when spu-ie is 1 and
            (event-mask & (event-stat | +spu-event-tm+)) != 0. Any event the SPU can raise
            itself while interrupts are on is either the decrementer (+spu-event-tm+, which
            leaves here so spu-rec-run caps the budget) or from its own MFC command (whose
            guard below leaves whenever spu-ie is 1); a channel that changes the event mask or
            the decrementer ends the chain (spu-no-chain-p), or leaves here when spu-ie is 1
            (spu-event-channel-p), and events raised by another thread have no fixed
            instruction boundary and may be taken at the end of the turn. On wrch MFC_Cmd /
            MFC_WrListStallAck, leave when chain-leave is set (DMA wrote a code page or
            spu-ie is 1)"
           (cond
             ((/= *rec-cell-per-inst* 1) 0)
             ((spu-rec-ie-branch-p *rec-insn-word*)
              (rec-guard-slot8-mask-or-imm (slot-offset isa.spu::spu isa.spu::ie)
                                           (slot-offset isa.spu::spu isa.spu::event-mask)
                                           (slot-offset isa.spu::spu isa.spu::event-stat)
                                           isa.spu:+spu-event-tm+))
             ((spu-rec-mfc-cmd-p *rec-insn-word*)
              (rec-guard-slot8 (slot-offset isa.spu::spu isa.spu::chain-leave)))
             ((spu-rec-event-channel-p *rec-insn-word*)
              (rec-guard-slot8 (slot-offset isa.spu::spu isa.spu::ie)))
             (t 0)))
         (define-rec-space isa.spu::spu)
         (define-rec-guest :spu :isa isa.spu::spu :prefix spu-rec :table :local :decode isa.spu:spu-decode
           :fetch spu-rec-fetch :plans (spu-rec-plans) :ends-block-p spu-ends-block-p :hook-p spu-hook-p
           :step spu-step-body :step-default spu-rec-step :chain nil))))

(define-spu-guest)

;;; ---- running blocks -----------------------------------------------------------------------------

;; a block of SPU code: uint32_t (*)(spu *cpu, uint8_t *mem) -> the
;; instructions run; the reference interprets the block's words with the
;; block's exit rules, for a Lisp that runs no machine code
(defhost host-code-run-spu ((entry u32) (cpu isa.spu:spu)) u32
  (spu-rec-reference-run entry cpu))

(defmacro define-spu-chain-helpers ()
  (if (host-layer (rec-host-key) :lcode-chain)
      '(progn
         ;; the blocks' links (hosts.lisp): the block at ENTRY and those its normal exits link to, within LEFT
         ;; instructions, through the cells of the instance the run named (host-code-chain-ctx) whose target
         ;; block's pages are stamped no later than the epoch the cell was filled in; the reference follows
         ;; them as the exits' code does
         (defhost host-code-run-chain-spu ((entry u32) (cpu isa.spu:spu) (left u32)) u32
           (spu-rec-reference-chain entry cpu left))

         (declaim (type u8 *spu-ref-normal*))
         (defparameter *spu-ref-normal* 0 "reference only: the last block ended normally (its exit may link)")

         (defun spu-rec-reference-block (slot cpu)
           "the block in SLOT run by the interpreter -> its instructions; *spu-ref-normal* 1 when it ended
            normally: every instruction the interpreter stood in for went on to the next one"
           (let ((len (aref *lcode-len* slot)) (mask (aref *lcode-mask* slot)) (ls (isa.spu:spu-ls cpu)) (n 0))
             (setq *spu-ref-normal* 1)
             (loop
               (when (>= n len) (return n))
               (let ((leave (spu-rec-step cpu (spu-rec-fetch ls (isa.spu:spu-pc cpu)))))
                 (setq n (1+ n))
                 (when (and leave (not (logbitp (1- n) mask)))
                   (setq *spu-ref-normal* 0)
                   (return n))))))

         (defun spu-rec-reference-chain (entry cpu left)
           (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+ *ref-chain-native* 0
                 *ref-chain-probed* 0)
           (let* ((inst (host-lcode-unit)) (ls (isa.spu:spu-ls cpu)) (slot (lcode-find inst ls (isa.spu:spu-pc cpu))))
             (unless (= (aref *lcode-entry* slot) entry)
               (error "no SPU block at ~X has entry ~D" (isa.spu:spu-pc cpu) entry))
             (loop
               (let* ((bpc (isa.spu:spu-pc cpu))
                      (blen (aref *lcode-len* slot))
                      (last-word (if (> blen 0)
                                     (spu-rec-fetch ls (logand (+ bpc (* +lcode-insn-bytes+ (1- blen)))
                                                               +lcode-addr-mask+))
                                     0))
                      (mask (aref *lcode-mask* slot)) (n (spu-rec-reference-block slot cpu))
                      (native (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1))))))
                 (when (= *spu-ref-normal* 0)
                   (setq *ref-chain-native* (+ *ref-chain-native* native))
                   (return (+ *ref-chain-total* n)))
                 (setq *ref-chain-total* (+ *ref-chain-total* n) *ref-chain-left* (- *ref-chain-left* n)
                       *ref-chain-native* (+ *ref-chain-native* native))
                 (if (or (= (aref *lcode-cell* slot) +code-full+)
                         (and (spu-rec-ie-branch-p last-word)
                              (/= (isa.spu:spu-ie cpu) 0)
                              (/= (logand (isa.spu:spu-event-mask cpu)
                                          (logior (isa.spu:spu-event-stat cpu) isa.spu:+spu-event-tm+))
                                  0))
                         (and (spu-rec-mfc-cmd-p last-word)
                              (/= (isa.spu::spu-chain-leave cpu) 0))
                         (and (spu-rec-event-channel-p last-word)
                              (/= (isa.spu:spu-ie cpu) 0)))
                     (return *ref-chain-total*)
                     (let* ((base-cell (aref *lcode-cell* slot))
                            (known (aref *lcode-known* slot))
                            (cell (+ base-cell (* (- 2 known) *ref-chain-inst*)))
                            (pc (isa.spu:spu-pc cpu))
                            (base (* *ref-chain-inst* +lcode-names+))
                            (c (if (and (= known 0) (/= (aref *ref-link-entry* cell) 0) (/= (aref *ref-link-pc* cell) pc))
                                   (1+ cell)
                                   cell))
                            (e (aref *ref-link-entry* c))
                            (le (aref *ref-link-epoch* c))
                            (pages (aref *ref-link-pages* c))
                            (p0 (logand pages #xFF))
                            (p1 (ash pages -8)))
                       (cond
                         ((and (/= e 0)
                               (= (aref *ref-link-pc* c) pc)
                               (<= (aref *lcode-stamp* (+ base p0)) le)
                               (<= (aref *lcode-stamp* (+ base p1)) le)
                               (<= (aref *ref-link-len* c) *ref-chain-left*))
                          (setq slot (lcode-find inst ls pc))
                          (unless (= (aref *lcode-entry* slot) (1- e))
                            (error "the SPU link at ~X names entry ~D, the block there has ~D" pc (1- e)
                                   (aref *lcode-entry* slot))))
                         ((and (/= e 0)
                               (/= (aref *ref-link-pc* c) pc)
                               (/= (aref *ref-link-probe* base-cell) 0)
                               (let ((p (lcode-reference-probe inst pc *ref-chain-left*)))
                                 (when (/= p +lcode-none+) (setq slot p) t)))
                          nil)
                         (t (setq *ref-chain-last* c)
                            (return *ref-chain-total*)))))))))

         (defun spu-rec-link-pending (inst ls pc slot)
           "the run at PC (its block in SLOT) follows the exit the last run returned from: that exit's cell,
            the instance's own, names this block with the instance's epoch now, unless a drop came in between
            or this block is marked noprobe (ends in a timebase/event-polling instruction)"
           (declare (type u32 inst pc slot) (type (simple-array (unsigned-byte 8) (262144)) ls) (ignore ls))
           (let ((cell (host-rec-pending-cell)))
             (when (and (/= cell +code-full+) (= pc (host-rec-pending-pc)) (= (host-rec-pending-gen) *rec-gen*)
                        (= (aref *lcode-noprobe* slot) 0))
               (host-code-link-own cell (aref *lcode-entry* slot) pc (aref *lcode-len* slot) (aref *lcode-epoch* inst)
                                   (lcode-names inst pc))))
           (host-rec-pending-set +code-full+ 0 0)
           nil)

         (defun spu-rec-chain-budget (cpu len avail)
           "instruction budget for a chain starting with a block of LEN instructions within AVAIL:
            when interrupts are disabled (spu-ie = 0), no interrupt can fire mid-chain (an E-bit
            indirect branch, or a channel of the events, leaves by rec-emit-link-guard), so the chain gets the full
            turn budget without reading spu-timebase"
           (declare (type isa.spu:spu cpu) (type u32 len) (type u64 avail))
           (let ((cap (min avail #xFFFFFFFF)))
             (declare (type u32 cap))
             (if (= (isa.spu:spu-ie cpu) 0)
                 cap
                 (let ((mask (isa.spu:spu-event-mask cpu)))
                   (declare (type u32 mask))
                   (cond
                     ((/= (logand (isa.spu:spu-event-stat cpu) mask) 0) len)
                     ((and (logtest mask isa.spu:+spu-event-tm+) (= (isa.spu:spu-dec-frozen cpu) 0))
                      (let ((rem (wrap 64 (- (isa.spu:spu-dec cpu)
                                             (wrap 64 (- (isa.spu:spu-timebase cpu) (isa.spu:spu-dec-tb cpu)))))))
                        (declare (type u64 rem))
                        (if (/= (ash rem -32) 0)
                            len
                            (let ((until (if (>= rem #xFFFFFFFE) #xFFFFFFFF (+ (wrap 32 rem) 1))))
                              (declare (type u32 until))
                              (min cap (max len until))))))
                     (t cap)))))))
      '(defun spu-rec-native-of (slot k)
         "of the first K instructions of the block in SLOT, the native ones"
         (declare (type u32 slot k))
         (let ((mask (aref *lcode-mask* slot)))
           (logcount (if (>= k 64) mask (logand mask (- (ash 1 k) 1))))))))

(define-spu-chain-helpers)

(defun spu-rec-reference-run (entry cpu)
  (let* ((ls (isa.spu:spu-ls cpu)) (pc (isa.spu:spu-pc cpu))
         (slot (lcode-find (host-lcode-unit) ls pc)) (len (aref *lcode-len* slot)) (n 0))
    (unless (= (aref *lcode-entry* slot) entry)
      (error "no SPU block at ~X has entry ~D" pc entry))
    (loop
      (when (>= n len) (return n))
      (setq n (1+ n))
      (when (spu-rec-step cpu (spu-rec-fetch ls (isa.spu:spu-pc cpu))) (return n)))))



(defun spu-rec-check (cpu k)
  "lockstep: the interpreter runs the K instructions the block ran from the
   state before it; any slot that differs is said and counted, and the run
   goes on from the interpreter's state. A block that ended by a call into
   the machine is checked up to the call: the interpreter runs the
   instructions before it and is compared with the state the call began
   from (*spu-rec-pre*, its npc the pc: dead at an instruction's entry,
   spu-step-body), and the call's entry and word with the word there;
   the call ran once, the interpreter's own function, since what it does
   may reach main memory, which a second run would see changed (a putllc
   over the line the first one wrote fails)"
  (declare (type isa.spu:spu cpu) (type u32 k))
  (let* ((inst (host-lcode-unit)) (call (= *spu-rec-pre-taken* 1))
         (pc (isa.spu:spu-pc *spu-rec-ref*))
         (word (if call (spu-rec-fetch (isa.spu:spu-ls *spu-rec-pre*) (isa.spu:spu-pc *spu-rec-pre*)) 0))
         (same-call (or (not call)
                        (and (= *spu-rec-pre-word* word) (= *spu-rec-pre-index* (isa.spu:spu-decode word))))))
    (declare (type u32 pc word))
    ;; the interpreter's own writes are not the run's: no epoch moves for them
    (host-lcode-arm +lcode-none+)
    (setq *spu-rec-pre-taken* 0)
    (dotimes (j (if call (1- k) k)) (isa.spu:spu-step *spu-rec-ref*))
    (host-lcode-arm inst)
    (setq *spu-rec-checked* (wrap 64 (+ *spu-rec-checked* 1)))
    (when call
      (setq *spu-rec-calls* (wrap 64 (+ *spu-rec-calls* 1)))
      ;; the block's count is the run loop's, added after it: the K - 1 before the call
      (setf (isa.spu:spu-insn-count *spu-rec-pre*) (wrap 64 (+ (isa.spu:spu-insn-count *spu-rec-pre*) (1- k)))))
    (unless same-call
      (host-write-string "lockstep: the call at ") (host-write-hex (isa.spu:spu-pc *spu-rec-pre*) 5)
      (host-write-string " ran instruction ") (host-write-udec *spu-rec-pre-index*)
      (host-write-string " with word ") (host-write-hex *spu-rec-pre-word* 8)
      (host-write-string "; the word there is ") (host-write-hex word 8)
      (host-write-string ", instruction ") (host-write-udec (isa.spu:spu-decode word)) (host-newline))
    (unless (and same-call (spu-mirror-same (if call *spu-rec-pre* cpu) *spu-rec-ref*))
      (host-write-string "lockstep: SPU ") (host-write-udec inst)
      (host-write-string ", the block at ") (host-write-hex pc 5)
      (host-write-string ", ") (host-write-udec k) (host-write-string " instructions")
      (when call (host-write-string ", up to its call"))
      (host-newline)
      (setq *spu-rec-mismatches* (wrap 64 (+ *spu-rec-mismatches* 1)))
      ;; after a call the run keeps its own state: the call happened
      (unless call (spu-mirror-copy cpu *spu-rec-ref*))
      (lcode-bump inst)))
  nil)

(defmacro define-spu-run ()
  `(defun spu-rec-run (cpu inst limit)
     "isa.spu:spu-run's contract with recompiled blocks, INST its local store's instance"
     (declare (type isa.spu:spu cpu) (type u32 inst) (type u64 limit))
     (isa.spu:spu-resume cpu)
     (host-lcode-arm inst)
     ,@(when (host-layer (rec-host-key) :lcode-chain)
         ;; a link is filled by the thread that runs its instance: none carries over from another slice
         '((host-rec-pending-set +code-full+ 0 0)))
     (let ((ran 0) (ent 0) (blk-ran 0) (ran-nat 0) (lnk 0) (prb 0) (ls (isa.spu:spu-ls cpu)))
       (declare (type u64 ran ent blk-ran ran-nat lnk prb))
       (loop while (and (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+) (< ran limit)) do
         ;; an interrupt is taken between two blocks: every branch and every
         ;; channel instruction ends one (spu-ends-block-p)
         (when (= (isa.spu:spu-ie cpu) 1) (isa.spu:spu-take-interrupt cpu))
         (let* ((pc (isa.spu:spu-pc cpu))
                (slot (spu-rec-lookup inst ls pc))
                (len (aref *lcode-len* slot)))
           ;; the stores' write filter reads the instance's code pages from the state (defmem spu): a
           ;; copy of the table's, made after every lookup, which is where they grow
           (setf (isa.spu:spu-code-pages cpu) (aref *lcode-pages* inst))
           (if (<= len (- limit ran))
               (progn
                 (when (= *spu-rec-lockstep* 1) (spu-mirror-copy *spu-rec-ref* cpu))
                 ,@(if (host-layer (rec-host-key) :lcode-chain)
                       '((spu-rec-link-pending inst ls pc slot)
                         (host-code-chain-ctx inst *lcode-stamp*)
                         ;; the block and those its exits link to (hosts.lisp), counted as one entry:
                         ;; spu-rec-chain-budget gives full turn budget when spu-ie = 0, and caps at
                         ;; pending events / decrementer underflow when spu-ie = 1
                         (let ((k (with-rec-entries (isa.spu:spu cpu)
                                    (host-code-run-chain-spu (aref *lcode-entry* slot) cpu
                                                             (spu-rec-chain-budget cpu len (- limit ran))))))
                           (declare (type u32 k))
                           (setq ent (1+ ent)
                                 blk-ran (+ blk-ran k)
                                 ran-nat (+ ran-nat (host-code-chain-native))
                                 prb (+ prb (host-code-chain-probed)))
                           (when (> k len) (setq lnk (1+ lnk)))
                           ;; in lockstep, do not link past a block that ran a machine call: spu-rec-check checks up to the
                           ;; call and must not re-run an earlier call through a chain
                           (host-rec-pending-set (if (and (= *spu-rec-lockstep* 1) (= *spu-rec-pre-taken* 1))
                                                     +code-full+ (host-code-last-cell))
                                                 (isa.spu:spu-pc cpu) *rec-gen*)
                           (setf (isa.spu:spu-insn-count cpu) (wrap 64 (+ (isa.spu:spu-insn-count cpu) k))
                                 (isa.spu::spu-chain-leave cpu) 0)
                           (host-lcode-leave-set 0)
                           (when (= *spu-rec-lockstep* 1) (spu-rec-check cpu k))
                           (setq ran (+ ran k))))
                       '((let ((k (with-rec-entries (isa.spu:spu cpu)
                                    (host-code-run-spu (aref *lcode-entry* slot) cpu))))
                           (declare (type u32 k))
                           (setq ent (1+ ent)
                                 blk-ran (+ blk-ran k)
                                 ran-nat (+ ran-nat (spu-rec-native-of slot k)))
                           (setf (isa.spu:spu-insn-count cpu) (wrap 64 (+ (isa.spu:spu-insn-count cpu) k))
                                 (isa.spu::spu-chain-leave cpu) 0)
                           (host-lcode-leave-set 0)
                           (when (= *spu-rec-lockstep* 1) (spu-rec-check cpu k))
                           (setq ran (+ ran k))))))
               ;; less budget than the block: the interpreter, up to the budget
               ;; (the block at each next address reaches as far: none fits)
               (let ((n 0))
                 (declare (type u32 n))
                 (loop
                   (let ((p0 (isa.spu:spu-pc cpu)))
                     (isa.spu:spu-step cpu)
                     (setq n (1+ n) ran (1+ ran))
                     (when (or (>= n len) (>= ran limit) (/= (host-lcode-leave) 0)
                               (not (logtest (isa.spu:spu-status cpu) isa.spu::+spu-running+))
                               (/= (isa.spu:spu-pc cpu) (logand (+ p0 +lcode-insn-bytes+) +lcode-addr-mask+)))
                       (return))))
                 (host-lcode-leave-set 0)))))
       (when (/= ent 0)
         (host-rec-count-add +lcode-count-entered+ ent)
         (host-rec-count-add +lcode-count-ran+ blk-ran)
         (host-rec-count-add +lcode-count-ran-native+ ran-nat)
         (when (/= lnk 0) (host-rec-count-add +lcode-count-linked+ lnk))
         (when (/= prb 0) (host-rec-count-add +lcode-count-probed+ prb)))
       (setf (isa.spu:spu-written-pages cpu) 0)
       (host-lcode-arm +lcode-none+)
       ran)))

(define-spu-run)

;;; ---- the PS3 HLE's SPU pool, when it is in the build (spu.lisp) -----------------------------

;; its slice runs the slot's SPU through blocks, and its writes into a
;; slot's local store are told to the table
(defmacro define-spu-hle-hooks ()
  (let ((slice (and (find-package :sys.ps3.lv2) (find-symbol "SPU-EXEC-SLICE" :sys.ps3.lv2)))
        (changed (and (find-package :sys.ps3.lv2) (find-symbol "SPU-LS-CHANGED" :sys.ps3.lv2))))
    `(progn
       ,@(when (and slice (fboundp slice))
           `((defun ,slice (slot cpu budget)
               (declare (type u32 slot) (type isa.spu:spu cpu) (type u64 budget))
               (if (= *spu-rec-enabled* 0)
                   (isa.spu:spu-run cpu budget)
                   (spu-rec-run cpu slot budget)))))
       ,@(when (and changed (fboundp changed))
           `((defun ,changed (slot addr nbytes)
               (declare (type u32 slot addr nbytes))
               (lcode-wrote slot addr nbytes)
               nil))))))

(define-spu-hle-hooks)

;; the PPU's switch: with no PPU glue in the build (standalone SPU tests), the PPU is interpreted
(define-rec-switch 0)
