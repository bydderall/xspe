;;;; cpuloop.lisp - a processor in its machine's loop, declared once: when it sleeps, one step of it, what a step costs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An ISA says when its processor runs no instruction, or one at a time:
;;;;
;;;;   (defhalt STATE :place PLACE :asleep N [:alone (FORM ...)])
;;;;       PLACE of the state is 0 while it runs and N while it waits for an interrupt; anything else is a stop that the
;;;;       machine looks at. While a FORM of CPU is not 0 each instruction is a step of the interpreter (a trace bit)
;;;;
;;;; A machine whose time goes from event to event says which processor it steps, in its own package:
;;;;
;;;;   (define-cpu-loop ISA STEP :map MAP [:block NAME] [:now FORM] [:next-event FORM] [:insns PLACE] [:insn-limit PLACE])
;;;;       MAP is the bus that the processor is on (DEFBUSMAP). NOW, NEXT-EVENT (*now*, *next-event*: DEFINE-EVENT-SLOTS),
;;;;       INSNS and INSN-LIMIT (*insns*, *insn-limit*; no limit: 0) are the machine's own. What time an instruction takes
;;;;       is the package's DEFINE-ACCESS-COSTS :fixed, declared before. It makes
;;;;
;;;;         (STEP cpu)        one instruction of the interpreter, counted; asleep, the clock goes on to the next event
;;;;         (STEP-BLOCK cpu)  what the machine's loop calls: here the same. NAME is another name for it
;;;;
;;;;       and records the declaration, from which a recompiler makes STEP-BLOCK again (src/rec/cpuloop.lisp,
;;;;       DEFINE-REC-CPU-LOOP), with where code lies from MAP (DEFINE-BUSMAP-CODE, busmap.lisp).
;;;;
;;;; A machine that counts the instructions of a slice itself says instead
;;;;
;;;;   (define-cpu-slice STATE NAME [:once t])
;;;;       (NAME cpu max): up to MAX instructions, to an exception, a call of the system or a store into code at the
;;;;       latest -> how many ran. Here the interpreter's one; DEFINE-REC-CPU-LOOP makes it again of blocks.
;;;;       :once, of a block and those linked to it: the machine looks at the pc after each
;;;;
;;;;   (define-cpu-slice STATE NAME [:isa ISA] [:step STEP] :insns PLACE :run RUN | :clock (:one ONE :each EACH ...) [:map MAP]
;;;;                     [:pending (FORM ...)] ...)
;;;;       of a CPU with instructions of one length whose clock the machine keeps beside it: (NAME cpu max), by default
;;;;       (RUN cpu #xFFFFFFFF max), or, with :clock, (NAME cpu each): at least one instruction, each of EACH cycles, by
;;;;       default (ONE cpu each). STEP is one instruction (ISA's own step by default). While a FORM of CPU holds no block
;;;;       runs, as while the ISA's DEFHALT says so. MAP (DEFBUSMAP) has the RAM that a block may reach by itself. The
;;;;       rest is DEFINE-REC-MACHINE's (src/rec/guest.lisp), whose half of the recompiler this declares
;;;;
;;;;       ALONE in :clock (:one ONE :alone ALONE ...) is the step without a recompiler or with it off (one that looks for
;;;;       waiting loops itself), where it is not ONE. :prof names the guest profiler's CPU (DEFINE-GUEST-PROF-CPU) that what
;;;;       the blocks ran is told to. In :translate, :map has the lines that a block's loads and stores may reach by themselves
;;;;       beside the code memory: each further RAM and each line of :append that the code memory's views show
;;;;       In :run, :retired is the place where the clock is counted in instructions, right before each that a block leaves to
;;;;       the interpreter; with :io the blocks reach the devices by themselves, through the bus
;;;;   (define-second-cpu-slice STATE NAME :second CPU :isa ISA :machine CODE :map MAP :on PLACE :running FORM :retired PLACE
;;;;                            :moves (PLACE ...) :takes FN :pending (FORM ...) :from ADDRESS)
;;;;       the machine's second processor, CPU its name, whose code memory is the package CODE's: (NAME cpu max), up to MAX
;;;;       instructions -> how many ran, 0 where no block may, and always without a recompiler. ON is 1 while it runs in blocks,
;;;;       RUNNING holds while it is the one that runs, and a block leaves where a place of MOVES changed. No block starts below
;;;;       FROM
;;;;   (define-cpu-slice STATE NAME :isa ISA :costs STEP :insns PLACE :map MAP [:takes FN] [:pending (FORM ...)])
;;;;       of one whose instructions have the package's DEFINE-ACCESS-COSTS :pipeline: (NAME cpu), by default (STEP cpu), one
;;;;       instruction and what it costs. MAP has the RAM and the scratchpads that a block may reach by itself, and the
;;;;       conditions under which its RAM is not there: no block runs then. TAKES is called where one ended in an exception
;;;;
;;;; A machine whose processor runs the operating system too, its code read through the tables of its MMU, says
;;;;
;;;;   (define-cpu-system-blocks STATE NAME :cpu VAR [:first FORM] [:say SAY])
;;;;       (NAME most): blocks of the CPU in VAR, up to MOST, a time or a count that the machine's LLE-QUIET-INSNS makes
;;;;       instructions -> how many ran, 0 where the machine must step. FORM comes before them. (SAY) prints their counts.
;;;;       Here 0 and nothing; the machine's hooks are those of the ISA's recompiler (src/rec/a32.lisp)
;;;;
;;;; An ISA whose processor its machines step within a budget of cycles says, in its own package:
;;;;
;;;;   (define-cpu-budget-step ISA NAME :cycles PLACE :ran VAR :bytes FN :cost FN [:extra (FN PLACE WIDTH)]
;;;;                           :code-p HOOK :peek HOOK :forget HOOK)
;;;;       An instruction's word goes to the three functions: its BYTES, its cycles (COST) where that is one number, and
;;;;       what it adds to the low WIDTH bits of another PLACE. Of CPU, CYCLES counts them. It makes
;;;;
;;;;         (NAME cpu budget room &optional (min-cycles 0))  an instruction -> its cycles, MIN-CYCLES at the least; VAR is
;;;;                         how many ran. A recompiler makes it again of blocks: no instruction begins once BUDGET cycles
;;;;                         passed, and ROOM instructions at the most
;;;;
;;;;       and the three hooks of a recompiler, which a machine defines again: (CODE-P addr), may blocks be made of the byte
;;;;       there? (PEEK addr), the byte, with no effect; (FORGET), called by the machine when code changed
;;;;
;;;; No plan search reads this file: an ISA or machine that declares one names XSPE_CORE_CPULOOP (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defhalt find-halt halt-place halt-asleep-form halt-alone-forms define-cpu-loop define-cpu-slice define-second-cpu-slice
            define-cpu-system-blocks define-cpu-budget-step find-cpu-loop))

  (defvar *halts* nil "((state . plist) ...): DEFHALT's")
  (defvar *cpu-loops* nil "((package-name . plist) ...): what the forms below declare")

  (defun cpu-form (form cpu)
    "FORM, an ISA's or a machine's, with its variable CPU as CPU"
    (cond ((null form) nil)
          ((symbolp form) (if (and (not (keywordp form)) (string= (symbol-name form) "CPU")) cpu form))
          ((consp form) (cons (cpu-form (car form) cpu) (cpu-form (cdr form) cpu)))
          (t form)))

  (defun find-halt (state &optional (errorp t))
    (or (cdr (assoc state *halts*)) (and errorp (error "~S does not say when it sleeps (DEFHALT)" state))))

  (defun halt-place (state cpu) (cpu-form (getf (find-halt state) :place) cpu))

  (defun halt-asleep-form (state cpu)
    "does STATE in the variable CPU wait for an interrupt?"
    `(= ,(halt-place state cpu) ,(getf (find-halt state) :asleep)))

  (defun halt-alone-forms (state cpu)
    "the forms that are all 0 while the instructions of STATE in the variable CPU need no step each"
    (cons (halt-place state cpu) (cpu-form (getf (find-halt state) :alone) cpu)))

  (defun find-cpu-loop (machine)
    "what the package MACHINE (or its name) declares of its processor's loop, one of the forms here, or nil"
    (cdr (assoc (package-name (or (find-package machine) (error "no package ~S" machine))) *cpu-loops* :test #'string=)))

  (defun note-cpu-loop (package plist)
    (setq *cpu-loops* (acons package plist (remove package *cpu-loops* :key #'car :test #'string=))))

  (defvar *second-cpus* nil "what each package declares of its machine's second processor (DEFINE-SECOND-CPU-SLICE)")

  (defun find-second-cpu (machine)
    (cdr (assoc (package-name (or (find-package machine) (error "no package ~S" machine))) *second-cpus* :test #'string=)))

  (defun note-second-cpu (package plist)
    (setq *second-cpus* (acons package plist (remove package *second-cpus* :key #'car :test #'string=))))

  (defun isa-step-function (isa)
    "the interpreter's step of ISA (DEFINE-EXECUTOR's name for it)"
    (let ((name (format nil "~A-STEP" (symbol-name isa))))
      (or (find-symbol name (symbol-package isa)) (error "~S has no ~A" isa name)))))

(defmacro defhalt (state &key place (asleep 1) alone)
  (unless place (error "DEFHALT ~S: no :place" state))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *halts* (acons ',state '(:place ,place :asleep ,asleep :alone ,alone) (remove ',state *halts* :key #'car)))
     ',state))

(defmacro define-cpu-loop (isa step &key map (block (intern (format nil "~A-BLOCK" (symbol-name step)) (symbol-package step)))
                                         (now (intern "*NOW*" *package*)) (next-event (intern "*NEXT-EVENT*" *package*))
                                         (insns (intern "*INSNS*" *package*)) (insn-limit (intern "*INSN-LIMIT*" *package*)))
  (let* ((state (isa-state (find-isa isa))) (key (package-name *package*)))
    (find-busmap map)
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (note-cpu-loop ,key '(:isa ,isa :step ,step :block ,block :map ,map :now ,now :next-event ,next-event
                               :insns ,insns :insn-limit ,insn-limit)))
       (defun ,step (cpu)
         "one instruction of the interpreter; asleep, the clock goes on to the next event"
         (declare (type ,state cpu))
         (,(isa-step-function isa) cpu)
         (setq ,insns (wrap 64 (+ ,insns 1)))
         (when ,(halt-asleep-form state 'cpu) (access-cost-idle ,key ,now ,next-event))
         nil)
       (declaim (notinline ,block))
       (defun ,block (cpu)
         "one instruction, or a recompiled block where the kit has a recompiler (which defines this again)"
         (declare (type ,state cpu))
         (,step cpu)))))

(defmacro define-cpu-slice (state name &rest facts &key isa run clock costs once &allow-other-keys)
  (when (> (count nil (list run clock costs) :test-not #'eq) 1) (error "DEFINE-CPU-SLICE ~S: one of :run, :clock and :costs" name))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (note-cpu-loop ,(package-name *package*) '(:state ,state :slice ,name :once ,once ,@(when (or isa run clock costs) `(:facts ,facts)))))
     (declaim (notinline ,name))
     ,(cond (clock `(defun ,name (cpu each)
                      "the instructions at CPU's pc, each of EACH cycles: one, unless the kit has a recompiler"
                      (declare (type ,state cpu) (type u32 each))
                      (,(or (getf clock :alone) (getf clock :one)) cpu each)
                      nil))
            (costs `(defun ,name (cpu)
                      "the instructions at CPU's pc: one, unless the kit has a recompiler"
                      (declare (type ,state cpu))
                      (,costs cpu)
                      nil))
            (run `(defun ,name (cpu max)
                    "up to MAX instructions at CPU's pc -> how many ran: the interpreter's, unless the kit has a recompiler"
                    (declare (type ,state cpu) (type u32 max))
                    (,run cpu #xFFFFFFFF max)))
            (t `(defun ,name (cpu max)
                  "up to MAX instructions at CPU's pc -> how many ran: one of the interpreter, unless the kit has a recompiler"
                  (declare (type ,state cpu) (type u64 max) (ignore max))
                  (,(isa-step-function state) cpu)
                  1)))))

(defmacro define-second-cpu-slice (state name &rest facts &key second isa machine map &allow-other-keys)
  (unless (and second isa machine map) (error "DEFINE-SECOND-CPU-SLICE ~S: :second, :isa, :machine and :map are to be said" name))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (note-second-cpu ,(package-name *package*) '(:state ,state :slice ,name ,@facts)))
     (declaim (notinline ,name))
     (defun ,name (cpu max)
       "up to MAX instructions at CPU's pc -> how many ran, 0 where no block may: always, unless the kit has a recompiler"
       (declare (type ,state cpu) (type u32 max) (ignore cpu max))
       0)))

(defmacro define-cpu-system-blocks (state name &key cpu first say)
  (unless cpu (error "DEFINE-CPU-SYSTEM-BLOCKS ~S: no :cpu" name))
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (note-cpu-loop ,(package-name *package*) '(:state ,state :system-blocks ,name :cpu ,cpu :first ,first :say ,say)))
     (declaim (notinline ,name ,@(when say `(,say))))
     (defun ,name (most)
       "up to MOST in blocks -> the instructions run, 0 where the CPU must step: here always"
       (declare (type u64 most) (ignore most))
       0)
     ,@(when say `((defun ,say () "the blocks' line of the summary: none without a recompiler" nil)))))

(defmacro define-cpu-budget-step (isa name &key cycles ran bytes cost extra code-p peek forget)
  (dolist (x (list cycles ran bytes cost code-p peek forget))
    (unless x (error "DEFINE-CPU-BUDGET-STEP ~S: all but :extra is to be said" name)))
  (let ((state (isa-state (find-isa isa))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (note-cpu-loop ,(package-name *package*)
                        '(:isa ,isa :budget-step ,name :cycles ,cycles :ran ,ran :bytes ,bytes :cost ,cost :extra ,extra
                          :code-p ,code-p :peek ,peek :forget ,forget)))
       (declaim (type u32 ,ran) (notinline ,name ,code-p ,peek ,forget))
       (defparameter ,ran 1 "guest instructions that the last budgeted step ran")
       (defun ,code-p (addr) (declare (type u32 addr) (ignore addr)) nil)
       (defun ,peek (addr) (declare (type u32 addr) (ignore addr)) #xFF)
       (defun ,forget () nil)
       (defun ,name (cpu budget room &optional (min-cycles 0))
         "one instruction -> its cycles, MIN-CYCLES at the least (a block where the kit has a recompiler, which defines this again)"
         (declare (type ,state cpu) (type u32 budget room min-cycles) (ignore budget room))
         (setq ,ran 1)
         (let ((before ,cycles))
           (declare (type u64 before))
           (,(isa-step-function isa) cpu)
           (max min-cycles (wrap 32 (- ,cycles before))))))))
