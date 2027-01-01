;;;; cpuloop.lisp - the recompiler in a machine's loop, all of it from what the machine and the ISA declare.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (define-rec-cpu-loop MACHINE): the machine's half for a processor of variable length instructions whose clock goes from
;;;; event to event (core's DEFINE-CPU-LOOP, in MACHINE's package). Nothing is said twice here:
;;;;
;;;;   where code lies        the lines of the machine's DEFBUSMAP: its ROMs, and the RAM of its DEFINE-CODE-WATCH
;;;;                          (REC-CODE-ROOM, core's DEFINE-BUSMAP-CODE)
;;;;   when it is other code  a place that those lines rest on changed, a bank or an overlay (BUSMAP-CODE-STATE): every
;;;;                          block goes. The machine tells of none
;;;;   a word of code         the units of DEFCONTROL's :insn-align that fill the decoder's word, in DEFMEM's order, by the
;;;;                          peek of the ISA's bus (DEFBUS :peek)
;;;;   what it costs          DEFINE-ACCESS-COSTS :fixed; a block stops before the instruction that would pass the next event
;;;;   who may run a block    nothing is halted or stepped alone (DEFHALT), no interrupt is to be taken (DEFEXCEPTIONS)
;;;;
;;;; or, for a machine that counts a slice's instructions itself (DEFINE-CPU-SLICE), the run of that slice: its blocks start
;;;; in the code memory of its DEFINE-CODE-WATCH, and the written lines' are dropped before; a machine without one, whose
;;;; loader says what code went, runs through the blocks' links. With a clock of its own or a run of the interpreter
;;;; (DEFINE-CPU-SLICE :clock, :run) it is DEFINE-REC-MACHINE's (guest.lisp), from the same declarations: what halts the CPU
;;;; or leaves it between two instructions is the ISA's (DEFHALT), the RAM that a block reaches the map's line.
;;;;
;;;; A block is entered only where a plan takes its first instruction; else the machine's step runs one.
;;;; Loaded by src/rec/files.cmake, which writes the one form that calls it for a machine with a DEFINE-CPU-LOOP.

(in-package :rec)

(defmacro define-rec-cpu-loop (machine)
  (let ((l (or (find-cpu-loop machine) (error "define-rec-cpu-loop: ~S declares no DEFINE-CPU-LOOP" machine))))
    (cond ((getf l :facts) `(define-rec-clocked ,machine ,(getf l :state) ,(getf l :slice) ,@(getf l :facts)))
          ((getf l :slice) `(define-rec-slice ,machine ,(getf l :state) ,(getf l :slice)))
          (t `(define-rec-event-loop ,machine)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-ram-steps (machine map)
    "the steps of DEFINE-REC-RAM-READ for the RAM of MAP that holds MACHINE's code (DEFINE-CODE-WATCH): the address's bits
     that the line compares and those of its offset, and the line's range. An error for a line that is not so plain"
    (destructuring-bind (prefix options lines) (core::find-busmap map)
      (let* ((w (rec-code-watch-of machine "define-rec-cpu-loop")) (bits (getf options :bits 32))
             (rows (mapcar (lambda (l) (core::parse-bus-line prefix bits l)) (core::bus-rows prefix lines)))
             (l (first rows)) (size (core::bl l :mirror)) (test (core::bl-test l)))
        (unless (and (core::bl l :ram) test size (eql (eval (core::bl l :ram)) (getf w :base)) (= size (getf w :bytes))
                     (= (getf w :base) (cdr test))
                     (notany (lambda (k) (core::bl l k)) '(:when :from :limit :wraps :before :after :before-read :after-read :before-write)))
          (error "define-rec-cpu-loop: ~S's first line, ~S, is not its code memory alone, mirrored" map (core::bl-name l)))
        `(:align (:mask ,(logior (car test) (1- size))) (:in ,(getf w :base) ,(+ (getf w :base) size)))))))

(defmacro define-rec-clocked (machine state name &key (isa state) step insns run clock map pending takes translate)
  (let* ((halt (core:find-halt state nil)) (carried (getf (find-control state) :carried))
         (steps (when map (rec-ram-steps machine map)))
         ;; a guest whose glue is made after its machine's, by its name
         (late (find-symbol (format nil "DEFINE-~A-MACHINE-GUEST" (symbol-name state)) :rec))
         (clock (when clock
                  `(,@clock ,@(when halt `(:waits ,(halt-asleep-form state 'cpu)))
                            ,@(when late '(:links (not (rec-i386-p))))))))
    `(progn
       ,@(when steps `((define-rec-ram-read ,@steps) (define-rec-ram-write ,@steps (:code ,machine))))
       (define-rec-machine ,machine ,isa
         :step ,(or step (core::isa-step-function isa)) :steps ,name :insns ,insns
         ,@(when run `(:run ,run)) ,@(when clock `(:clock ,clock)) ,@(when takes `(:takes ,takes))
         ,@(when late '(:entries :guest)) ,@(when translate `(:translate ,translate))
         :pending (,@(when halt
                       (loop for f in (halt-alone-forms state 'cpu)
                             ;; a place of DEFCONTROL's :carried by its name: no block starts there as it is
                             collect (if (member (first f) carried :key #'car) (first f) `(/= ,f 0))))
                   ,@(mapcar (lambda (f) (if (symbolp f) f (core::cpu-form f 'cpu))) pending)))
       ,@(when late `((,late))))))

(defmacro define-rec-slice (machine state name)
  (let* ((w (cdr (assoc (package-name (find-package machine)) *code-watches* :test #'string=)))
         (ctrl (find-control state)) (pc (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
         (most (* +rec-max-insns+ (rec-most-insn-bytes state)))
         (carried (and w (rec-carried-key-shift state))))
    `(progn
       ,@(when carried
           '((declaim (type u8 *rec-carried-keys*))
             (defparameter *rec-carried-keys* 0
               "1 once a block's key held state that the instruction before it left (DEFPREDICATE :carried): a written line of
                code then drops every block, as no address gives such a key")))
       ,@(when w
           `((define-rec-code-check ,machine ,state :keep-marks t :unfindable ,(when carried '*rec-carried-keys*))))
       (defun ,name (cpu max)
         "up to MAX instructions at CPU's pc -> how many ran, in blocks where they may"
         (declare (type ,state cpu) (type u64 max))
         ,(if w
              `(progn
                 ,(if (getf w :stored)
                      `(unless (= ,(find-symbol "*CODE-STORED*" machine) 0) (rec-code-check))
                      '(rec-code-check))
                 (if (and (/= *rec-enabled* 0)
                          (< (wrap 32 (- ,pc ,(getf w :base))) ,(- (getf w :bytes) most)))
                     (progn
                       ,@(when carried
                           `((unless (= (ash (rec-key cpu) ,(- carried)) 0) (setq *rec-carried-keys* 1))))
                       (rec-run-one cpu max))
                     (progn (,(core::isa-step-function state) cpu) 1)))
              `(if (= *rec-enabled* 0)
                   (progn (,(core::isa-step-function state) cpu) 1)
                   ;; no address to stop at
                   (rec-run cpu #xFFFFFFFFFFFFFFFF (wrap 32 (min max #xFFFFFFFF)))))))))

(defmacro define-rec-event-loop (machine)
  (let* ((pkg (or (find-package machine) (error "define-rec-cpu-loop: no package ~S" machine)))
         (l (find-cpu-loop machine))
         (isa (getf l :isa)) (state (isa-state (find-isa isa))) (ctrl (find-control state)) (mem (find-mem state))
         (unit (getf ctrl :insn-align)) (bits (* 8 unit)) (units (floor 4 unit))
         (pc (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
         (peek (let ((name (format nil "~A-PEEK~D" (symbol-name (or (getf mem :bus) state)) bits)))
                 (or (find-symbol name (symbol-package state))
                     (error "define-rec-cpu-loop: ~S has no ~A (DEFBUS :peek ~D)" state name bits))))
         (map (getf l :map))
         (mask (let ((options (second (find-busmap map)))) (or (getf options :mask) (1- (ash 1 (getf options :bits 32))))))
         (w (rec-code-watch-of machine "define-rec-cpu-loop"))
         (base (getf w :base)) (places (busmap-code-state map machine bits))
         (step (getf l :step)) (now (getf l :now)) (next (getf l :next-event))
         (insns (getf l :insns)) (limit (getf l :insn-limit)))
    `(progn
       (define-busmap-code rec-code-room ,map ,machine ,bits)

       (defun rec-code-p (pc)
         "may a block start at PC: an instruction's address, and room for a whole block in one memory?"
         (declare (type u32 pc))
         (and (= (logand pc ,(1- unit)) 0) (> (rec-code-room pc) (* ,unit +rec-max-insns+))))

       (defun rec-code-word (a)
         "the decoder's word at A, with no effect on the machine"
         (declare (type u32 a))
         (logior ,@(loop for k below units
                         collect `(ash (,peek (logand (+ a ,(* k unit)) ,mask))
                                       ,(* bits (if (eq (getf mem :order) :be) (- units 1 k) k))))))

       (defun rec-fetch (addr)
         "the decoder's word at ADDR (a block's), its line marked where it may be written"
         (declare (type u64 addr))
         (let ((a (logand addr ,mask)))
           (declare (type u32 a))
           (when (and (>= a ,base) (< a ,(+ base (getf w :bytes)))) (,(find-symbol "CODE-MARK" pkg) a))
           (rec-code-word a)))

       (define-rec-prefix-run ,state :step ,(core::isa-step-function isa) :stops (,(getf (core:find-halt state) :place))
         :cost (access-cost-step ,machine) :charge (access-cost-charge ,machine n cpu))

       (define-rec-code-check ,machine ,state)

       ,@(when places
           `((declaim (type (simple-array u32 (,(1+ (length places)))) *rec-code-state*))
             (defparameter *rec-code-state* (make-array ,(1+ (length places)) :element-type '(unsigned-byte 32) :initial-element 0)
               "1, and what the map of code rested on as the blocks were made")))

       (defun ,(getf l :block) (cpu)
         "a recompiled block at CPU's pc where one may run, else a step"
         (declare (type ,state cpu))
         (let ((pc ,pc))
           (declare (type u32 pc))
           (if (or (= *rec-enabled* 0)
                   ,@(loop for f in (halt-alone-forms state 'cpu) collect `(/= ,f 0))
                   (with-isa (,isa) (interrupt-p))
                   (not (rec-code-p pc))
                   (not (rec-native-p (rec-code-word pc)))
                   (and (/= ,limit 0) (>= ,insns ,limit)))
               (,step cpu)
               (progn
                 ,@(when places
                     `((when (rec-changed-p *rec-code-state* ,@places) (setq ,(find-symbol "*CODE-OVERFLOW*" pkg) 1))))
                 (rec-code-check)
                 (let* ((end ,next)
                        (ran (rec-run-prefix cpu (rec-lookup pc) (if (> end ,now) (- end ,now) 0)
                                             (if (= ,limit 0) 0 (- ,limit ,insns)))))
                   (declare (type u64 end) (type u32 ran))
                   (if (= ran 0)
                       (,step cpu)
                       (progn
                         (setq ,insns (wrap 64 (+ ,insns ran)))
                         (when ,(halt-asleep-form state 'cpu) (access-cost-idle ,machine ,now ,next))))))))
         nil)

       (defun rec-summary ()
         "the recompiler's counts, after the run's summary"
         (rec-say-blocks)
         (host-write-string ", code lines dropped ") (host-write-udec *rec-dropped*)
         (rec-say-runs ,insns)))))
