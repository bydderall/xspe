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
;;;; A block is entered only where a plan takes its first instruction; else the machine's step runs one.
;;;; Loaded by src/rec/files.cmake, which writes the one form that calls it for a machine with a DEFINE-CPU-LOOP.

(in-package :rec)

(defmacro define-rec-cpu-loop (machine)
  (let* ((pkg (or (find-package machine) (error "define-rec-cpu-loop: no package ~S" machine)))
         (l (or (find-cpu-loop machine) (error "define-rec-cpu-loop: ~S declares no DEFINE-CPU-LOOP" machine)))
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
