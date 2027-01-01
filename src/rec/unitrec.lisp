;;;; unitrec.lisp - a unit of the machine (DEFUNIT, core/unit.lisp) in blocks of its own on the host, beside the main processor's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's second processor whose code is in a small memory of its own (the N64's RSP). Everything is from the unit's
;;;; declaration and its ISA's: the code memory (:code), the window of memory that its loads and stores wrap in (:memory),
;;;; the step (:step), the places of its pc, its delay slot and its exception (DEFCONTROL, DEFEXCEPTIONS). Its emitters and
;;;; its branches come from its family's glue, whose forms are found by the state's name (DEFINE-MIPS-EMITTERS,
;;;; DEFINE-MIPS-BLOCK-GLUE, DEFINE-MIPS-REC-STEPS), under the prefix <unit>-rec; its blocks are kept by content (lcode.lisp).
;;;;
;;;; The machine has from DEFUNIT <unit>-block-steps, which this defines again, and tells a write into the code memory with
;;;; <unit>-code-written. Where the build has no register map of the unit's ISA (cmake/recpairs.cmake) this is nothing and the
;;;; unit runs in its interpreter.
;;;;
;;;; Loaded after the main processor's glue.

(in-package :rec)

;;; ---- a unit on a thread of its own ------------------------------------------------------------------------------

;; A unit of the machine's on a host thread of its own (the unit, src/core/sched/unit.lisp) translates and runs blocks of its own
;; there while this thread runs the main processor's, in the same code region. A translation of either takes the
;; translation lock (the lookup of either), and every block is dropped only while no unit's thread runs:
;; REC-STOP-WORLD waits for their windows' ends (UNITS-REST), and a block that the unit's thread cannot fit drops nothing there:
;; it asks this thread (*REC-ROOM-WANTED*), which drops them at its next step (CPU-STEPS). In step and in turns there is one
;; thread and UNITS-REST does nothing: that a region is full is the host's affair, and the guest's time must not see it.
(defun rec-stop-world () (units-rest) nil)
(defun rec-resume-world () nil)

(declaim (type u8 *rec-room-wanted*) (type u32 *rec-room-gen*))
(defparameter *rec-room-wanted* 0 "why the unit's thread wanted every block dropped (rec-full-cause), 0: it did not")
(defparameter *rec-room-gen* 0 "the table's generation it found full")

(defun rec-room-wanted ()
  "the drop the unit's thread wanted (above), on this thread: its window over first"
  (let ((cause *rec-room-wanted*) (gen *rec-room-gen*))
    (declare (type u8 cause) (type u32 gen))
    (setq *rec-room-wanted* 0)
    (rec-room gen cause))
  nil)

;;; ---- the unit's blocks ---------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-unit-misfit (isa code memory)
    "why a unit of ISA with :CODE and :MEMORY has no blocks here, nil when it has"
    (let ((c (find-control isa)))
      (cond ((not (and (eql (getf c :delay) 1) (integerp (getf c :insn-bytes)))) "its branches have not one delay slot")
            ((rest memory) "it has more than one memory")
            ((not (subsetp '(:read :write) (cddr (first memory)))) "its memory is not both read and written")
            ((not (and (= (logcount (second code)) 1) (= (logcount (second (first memory))) 1)))
             "its code or its memory is no power of two"))))

  (defun rec-unit-named (form prefix)
    "FORM with each symbol of this package that says UNIT-REC, and HOST-CODE-RUN-UNIT, by the unit's own name"
    (cond ((consp form) (cons (rec-unit-named (car form) prefix) (rec-unit-named (cdr form) prefix)))
          ((and form (symbolp form) (eq (symbol-package form) (find-package :rec)))
           (let* ((n (symbol-name form)) (at (search "UNIT-REC" n)))
             (when (string= n "HOST-CODE-RUN-UNIT") (setq at 14))
             (if at (intern (concatenate 'string (subseq n 0 at) prefix (subseq n (+ at 4))) :rec) form)))
          (t form))))

(defmacro define-rec-unit-code ()
  "the blocks of the machine's :ISA unit (above), where the build has a register map of its ISA"
  (let* ((unit (car (find-if (lambda (u) (eq (core:unit-kind (car u)) :isa)) core:*units*)))
         (isa (and unit (core:unit-get unit :isa)))
         (map (and unit (intern (symbol-name isa) :keyword))))
    (when (and unit (assoc map *rec-regmaps*))
      (let* ((state (isa-state (find-isa isa))) (c (find-control state)) (slot (getf c :delay-state))
             (code (core:unit-get unit :code)) (memory (core:unit-get unit :memory)) (data (first memory))
             (why (rec-unit-misfit isa code memory))
             (ib (getf c :insn-bytes)) (bits (* 8 ib)) (shift (1- (integer-length ib))) (words (floor (second code) ib))
             (space (1- (integer-length (second code)))) (word-bits (1- (integer-length words))) (mask (- (second code) ib))
             (step (core:unit-get unit :step))
             (pc (rec-guest-place (getf c :pc) "pc (DEFCONTROL :pc)" state))
             (taken (rec-guest-place (getf c :taken) "taken branch (DEFCONTROL :taken)" state))
             (flag (rec-guest-place (getf slot :flag) "delay slot (DEFCONTROL :delay-state)" state))
             (exc (rec-guest-place (core::exct-place (find-exceptions state)) "exception (DEFEXCEPTIONS :place)" state))
             (side (and (member unit (core:units-windowed)) (list (core:unit-symbol unit "~A-SIDE-P")))))
        (when why (error "the unit ~A has no blocks: ~A" unit why))
        (flet ((family (fmt) (or (find-symbol (format nil (concatenate 'string "DEFINE-" fmt) (symbol-name state)) :rec)
                                 (error "the unit ~A has no blocks: no form ~A for ~A" unit fmt state)))
               (named (s) (rec-unit-named s (symbol-name unit))))
          (named
           `(progn
             (,(family "~A-EMITTERS") :isa ',isa :prefix unit-rec :mask ,mask :access :window
               :step-address unit-rec-step-address)

             (defun unit-rec-window-p (insn)
               "is INSN an access of its memory with a native way whose plans hold under its
                fields (a guard, as a base or a register r0 may fail one: then it is the
                interpreter's whole)? Counts their registers (the first pass)"
               (declare (type u32 insn))
               (and (/= (unit-rec-window-bits insn) 0) (unit-rec-window-addr insn nil) (unit-rec-window-value insn nil)))

             (defun unit-rec-window-count (insn)
               "an access's temporaries, the first pass (UNIT-REC-WINDOW-P counted its registers)"
               (declare (type u32 insn) (ignore insn))
               (rec-need-temps 3)
               nil)

             (define-rec-window unit-rec (:wrap-window ,(first data) ,(second data)) :bswap)

             (,(family "~A-BLOCK-GLUE") :prefix unit-rec :isa ',isa :map ,map :step-address unit-rec-step-address :mask ,mask
               :access-p unit-rec-window-p :count-access unit-rec-window-count :emit-access unit-rec-emit-window)

             (defun unit-rec-fetch (mem addr)
               "the instruction word at the offset ADDR in the code memory, as the unit's own fetch reads it, never through the
                machine's bus: a wait there for the unit's window would be one for itself (MEM, the table's memory, names none)"
               (declare (type u32 mem addr) (ignore mem))
               (mem-read ,bits (+ ,(first code) (logand addr ,mask))))

             ;; one unit: one instance, whose words fill a fast table; slots for 16 programs of a block a word, and their words
             (define-local-code ,isa :instances 1 :space ,space :fetch unit-rec-fetch :mem-type u32
               :slot-bits ,(+ word-bits 4) :pool-bits ,(+ word-bits 6))

             ;; whether a block starts at each word (UNIT-REC-BLOCK-AT): known not
             ;; to, remembered until the word or the one after it (a branch's slot) is
             ;; written
             (declaim (type (simple-array u8 (,words)) *unit-rec-start*))
             (defparameter *unit-rec-start* (make-array ,words :element-type '(unsigned-byte 8) :initial-element 0)
               "each word of the code: 1 no block starts there (an instruction no block holds, or a branch whose slot none does),
                0 not known")

             ;; every write into the code memory, which the machine tells: the blocks on the pages it touched are compared again, and
             ;; a block that is running leaves after the instruction that made the write (UNIT-REC-STEP)
             (defun ,(core:unit-symbol unit "~A-CODE-WRITTEN") (addr nbytes)
               (declare (type u32 addr nbytes))
               (when (lcode-wrote 0 addr nbytes) (host-lcode-leave-set 1))
               ;; the words written and the one before (whose slot one may be) are not known any more
               (let ((w (logand (- (ash addr ,(- shift)) 1) ,(1- words))))
                 (declare (type u32 w))
                 (dotimes (k (min ,words (+ (ash (+ nbytes ,(1- ib)) ,(- shift)) 2)))
                   (setf (aref *unit-rec-start* (logand (+ w k) ,(1- words))) 0)))
               nil)

             (defmacro unit-rec-step-body (form)
               "FORM, a step of the unit at its pc, then whether the block must be left"
               (subst form 'the-step
                      ',`(let ((pc ,pc))
                           the-step
                           (or (/= ,exc 0) (/= ,pc (logand (+ pc ,ib) ,mask)) (/= ,taken 0) (/= (host-lcode-leave) 0)))))

             ;; a word no instruction encodes: the whole step (which fetches it again)
             (define-entry unit-rec-step ,(substitute #\_ #\- (string-downcase (symbol-name (named 'unit-rec-step)))) (cpu insn)
               (declare (type ,state cpu) (type u32 insn) (ignore insn))
               (unit-rec-step-body (,step cpu)))

             (,(family "~A-REC-STEPS") ,(intern (symbol-name isa) :keyword) unit-rec-step unit-rec-step-body
              :prefix ,(symbol-name (named 'unit-rec-step)) :pos nil)

             (declaim (type u8 *unit-rec-enabled*) (type u64 *unit-rec-native* *unit-rec-fallback*))
             (defparameter *unit-rec-enabled* 1 "0: the unit runs in its interpreter")
             (defparameter *unit-rec-native* 0 "instructions translated natively")
             (defparameter *unit-rec-fallback* 0 "instructions translated as interpreter calls")

             (defun unit-rec-slot-ok (mem at insn)
               "is INSN at AT a branch a block holds with its delay slot, the next word,
                which is neither outside nor such a branch (the two end the block)?"
               (declare (type u32 mem at insn))
               (and (unit-rec-delay-branch-p at insn)
                    (let* ((sa (logand (+ at ,ib) ,mask)) (slot (unit-rec-fetch mem sa)))
                      (not (or (unit-rec-outside-p slot) (unit-rec-delay-branch-p sa slot))))))

             (defun unit-rec-starts-p (pc)
               "does a block start at PC: the instruction there is one a block holds?"
               (declare (type u32 pc))
               (let ((insn (unit-rec-fetch 0 pc)))
                 (if (/= (unit-rec-branch-kind insn) 0)
                     (unit-rec-slot-ok 0 pc insn)
                     (not (unit-rec-outside-p insn)))))

             (defun unit-rec-translate (inst mem pc)
               "translate the unit's block at PC, an offset in its code (INST and MEM the
                table's: one instance, its memory guest memory) -> its slot, or
                +rec-no-room+. As block.lisp's REC-TRANSLATE-KEY: a pass that counts the
                registers, up to an instruction no block holds or a branch and its slot,
                then the code"
               (declare (type u32 inst mem pc))
               (let ((n 0) (end nil) (at pc))
                 (declare (type u32 n at))
                 (unit-rec-block-begin 0)
                 (dotimes (g *rec-gprs-held*) (setf (aref *rec-uses* g) 0 (aref *rec-gpr-first* g) 0))
                 (setq *rec-temps-max* 0 *rec-blk-feats* 0 *rec-blk-start-pc* pc *rec-chain* 0 *rec-step-pos* 0)
                 (rec-vbegin-block)
                 (loop
                   (when (or end (>= n +rec-max-insns+)) (return))
                   (let ((insn (unit-rec-fetch mem at)))
                     (cond
                       ((and (/= (unit-rec-branch-kind insn) 0) (<= (+ n 2) +rec-max-insns+) (unit-rec-slot-ok mem at insn))
                        (dotimes (k 2)
                          (let ((w (unit-rec-fetch mem at)))
                            (setq *rec-insn-pc* at)
                            (unit-rec-count-one w)
                            (setq at (logand (+ at ,ib) ,mask) n (1+ n))))
                        (setq end t))
                       ((unit-rec-outside-p insn) (setq end t))
                       (t
                        (setq *rec-insn-pc* at)
                        (unit-rec-count-one insn)
                        (setq at (logand (+ at ,ib) ,mask) n (1+ n))))))
                 (rec-choose-hot)
                 (unit-rec-block-begin 0)
                 (let ((entry (rec-emit-prologue)) (mask 0))
                   (declare (type u64 mask))
                   (setq at pc)
                   (dotimes (i n)
                     (let ((insn (unit-rec-fetch mem at)))
                       (rec-begin-insn)
                       (setq *rec-insn-pc* at *rec-insn-index* i)
                       (if (unit-rec-emit-one at i insn)
                           (setq *unit-rec-native* (+ *unit-rec-native* 1) mask (logior mask (ash 1 i)))
                           (setq *unit-rec-fallback* (+ *unit-rec-fallback* 1)))
                       (setq at (logand (+ at ,ib) ,mask))))
                   (rec-emit-end at n (unit-rec-block-end-pc at))
                   (lcode-commit inst mem pc n entry mask))))

             (defun unit-rec-lookup (inst mem pc)
               "the slot of the unit's block at PC, translated if need be under the
                translation lock (lcode.lisp's lookup, as define-rec-guest makes it for a
                local table), or +lcode-none+: on a thread of its own a block that does
                not fit drops nothing, the main processor may be in one of its blocks;
                it asks that thread to (*REC-ROOM-WANTED*), and the unit steps until it has"
               (declare (type u32 inst mem pc))
               (let ((slot (lcode-find inst mem pc)))
                 (if (= slot +lcode-none+)
                     (loop
                       (rec-lock)
                       (let* ((s (lcode-find inst mem pc))
                              (r (if (= s +lcode-none+) (unit-rec-translate inst mem pc) s))
                              (gen *rec-gen*) (cause *rec-room-cause*))
                         (declare (type u32 s r gen) (type u8 cause))
                         (host-rec-unlock)
                         (cond ((/= r +rec-no-room+) (return r))
                               (,side
                                (setq *rec-room-gen* gen *rec-room-wanted* cause)
                                (return +lcode-none+))
                               (t (rec-room gen cause)))))
                     slot)))

             ;; a block of the unit's code: uint32_t (*)(state *cpu, uint8_t *mem) -> the
             ;; instructions run. A Lisp runs no machine code: the reference interprets
             ;; the instructions the block was made from, with its exit rules
             (defhost host-code-run-unit ((entry u32) (cpu ,state)) u32
               (unit-rec-reference-run entry cpu))

             (defun unit-rec-reference-run (entry cpu)
               (let* ((pc ,pc) (slot (lcode-find 0 0 pc)) (len (aref *lcode-len* slot)) (n 0))
                 (unless (= (aref *lcode-entry* slot) entry)
                   (error "no block of the unit's at ~X has entry ~D" pc entry))
                 (loop
                   (when (>= n len) (return n))
                   (setq n (1+ n))
                   (when (unit-rec-step cpu 0) (return n)))))

             (defun unit-rec-block-at (pc)
               "the slot of the unit's block at PC, translated if need be, or +lcode-none+
                where none starts (remembered: *unit-rec-start*), or while the code
                region waits to be emptied (UNIT-REC-LOOKUP). A block found by its words
                started there when it was translated, from the same words"
               (declare (type u32 pc))
               (let ((slot (lcode-find 0 0 pc)))
                 (cond ((/= slot +lcode-none+) slot)
                       ((/= *rec-room-wanted* 0) +lcode-none+)
                       ((unit-rec-starts-p pc) (unit-rec-lookup 0 0 pc))
                       (t (setf (aref *unit-rec-start* (ash pc ,(- shift))) 1) +lcode-none+))))

             (defun unit-rec-steps (cpu max)
               "the unit's blocks from its pc, one after another, each when one starts at
                the pc, it is not in a delay slot, the last one ran whole with no stop
                request, and it has at most what is left of MAX instructions -> the
                instructions they ran; 0: none ran, the run steps one. Nothing
                the run does between two steps changes then (a stop or a halt is a stop
                request), so this is as many steps"
               (declare (type ,state cpu) (type u32 max))
               (let ((ran 0) (entered 0) (native 0) (go (= *unit-rec-enabled* 1)))
                 (declare (type u32 ran entered native))
                 (host-lcode-leave-set 0)
                 (loop
                   (unless go (return))
                   (setq go nil)
                   (let ((pc ,pc))
                     (when (and (= ,flag 0) (= (aref *unit-rec-start* (ash pc ,(- shift))) 0))
                       (let ((slot (unit-rec-block-at pc)))
                         (when (/= slot +lcode-none+)
                           (let ((len (aref *lcode-len* slot)))
                             (when (<= len (- max ran))
                               (let ((n (with-rec-entries (,state cpu)
                                          (host-code-run-unit (aref *lcode-entry* slot) cpu)))
                                     (mask (aref *lcode-mask* slot)))
                                 (declare (type u32 n) (type u64 mask))
                                 (setq ran (+ ran n) entered (1+ entered)
                                       native (+ native (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1)))))
                                       go (and (= n len) (= ,exc 0) (= (host-lcode-leave) 0)))))))))))
                 (host-lcode-leave-set 0)
                 (unless (= entered 0)
                   (host-rec-count-add +lcode-count-entered+ entered)
                   (host-rec-count-add +lcode-count-ran+ ran)
                   (host-rec-count-add +lcode-count-ran-native+ native))
                 ran))

             (defun ,(core:unit-symbol unit "~A-BLOCK-STEPS") (cpu max)
               (declare (type ,state cpu) (type u32 max))
               (unit-rec-steps cpu max))

             (defun unit-rec-summary ()
               "the unit's recompiler counts, after the run's summary"
               (host-write-string ,(format nil "rec: ~A blocks " (symbol-name unit))) (host-write-udec *lcode-blocks*)
               (host-write-string " (") (host-write-udec *unit-rec-native*) (host-write-string " native, ")
               (host-write-udec *unit-rec-fallback*) (host-write-string " interpreter calls), found by content ")
               (host-write-udec (lcode-found)) (host-write-string ", writes over code ") (host-write-udec (lcode-bumps))
               (host-write-string ", branches ") (host-write-udec *unit-rec-branches*)
               (host-write-string " (native slots ") (host-write-udec *unit-rec-slots-native*) (host-write-string ")")
               (host-write-string "; ran ") (host-write-udec (lcode-entered)) (host-write-string " blocks, ")
               (host-write-udec (lcode-ran)) (host-write-string " instructions (") (host-write-udec (lcode-ran-native))
               (host-write-string " native)")
               (host-newline)
               nil))))))))

(define-rec-unit-code)
