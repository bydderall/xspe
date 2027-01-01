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
;;;; or, where the package's DEFINE-ACCESS-COSTS are a :pipeline's (DEFINE-CPU-SLICE :costs), DEFINE-REC-MACHINE's :costs: the
;;;; RAM and the scratchpad that a block reaches by itself, and what it leaves for, are the map's (REC-MAP-MEMORY).
;;;;
;;;; or, for an ISA whose machines step it within a budget of cycles (DEFINE-CPU-BUDGET-STEP, in the ISA's package), that step
;;;; for all of them. Code is where the machine's hook says so, byte by byte: an instruction with a byte outside ends the block
;;;; before it. A block stops before the instruction that would begin past the budget, and every block goes when the machine
;;;; says that code changed.
;;;;
;;;; A block is entered only where a plan takes its first instruction; else the machine's step runs one.
;;;; Loaded by src/rec/files.cmake, which writes the one form that calls it (cmake/recpairs.cmake, xspe_rec_cpu_loop).

(in-package :rec)

(defmacro define-rec-cpu-loop (machine)
  (let ((l (or (find-cpu-loop machine) (error "define-rec-cpu-loop: ~S declares no DEFINE-CPU-LOOP" machine))))
    (cond ((getf l :system-blocks)
           ;; the glue of an ISA with an MMU has the form
           (let ((form (format nil "DEFINE-~A-SYSTEM-BLOCKS" (symbol-name (getf l :state)))))
             `(,(or (find-symbol form :rec) (error "define-rec-cpu-loop: no ~A" form))
               ,machine ,(getf l :system-blocks) ,(getf l :cpu) :first ,(getf l :first) :say ,(getf l :say))))
          ((getf l :budget-step) `(define-rec-budget-step ,machine))
          ((getf l :facts) `(define-rec-clocked ,machine ,(getf l :state) ,(getf l :slice) ,@(getf l :facts)))
          ((getf l :slice) `(define-rec-slice ,machine ,(getf l :state) ,(getf l :slice) ,(getf l :once)))
          (t `(define-rec-event-loop ,machine)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-map-rows (map)
    "MAP's lines as DEFBUSMAP reads them, and the bits of its addresses"
    (destructuring-bind (prefix options lines) (core::find-busmap map)
      (let ((bits (getf options :bits 32)))
        (values (mapcar (lambda (l) (core::parse-bus-line prefix bits l)) (core::bus-rows prefix lines)) bits))))

  (defun rec-line-memory (l)
    "where line L's memory starts in the guest's, or nil for a line of none"
    (and (core::bl l :ram) (eval (core::bl l :ram))))

  (defun rec-views-steps (machine map)
    "the steps of DEFINE-REC-RAM-READ for MAP where several of its lines are views of MACHINE's code memory: the widest set of
     addresses that one test tells, each of which the map has in such a line, those that have none of some bits set; before
     it the other memories whose line is a plain range that does nothing beside the access"
    (multiple-value-bind (rows bits) (rec-map-rows map)
      (let* ((w (rec-code-watch-of machine "define-rec-cpu-loop")) (size (getf w :bytes)) (low (integer-length (1- size)))
             (high (- bits low)) (all (1- (ash 1 high))))
        (labels ((view-p (l) (and (eql (rec-line-memory l) (getf w :base)) (eql (core::bl l :mirror) size) (not (core::bl l :when))))
                 (reaches-p (l lo)      ; an address of the SIZE bytes from LO
                   (let ((test (or (core::bl-test l) '(0 . 0))))
                     (and (< lo (core::bl-hi l)) (< (core::bl-lo l) (+ lo size))
                          (= (logand (logxor lo (cdr test)) (logandc2 (car test) (1- size))) 0))))
                 (ram-p (k)             ; are the SIZE bytes at K times SIZE the code memory, before any other line?
                   (let* ((lo (* k size)) (l (find-if (lambda (r) (reaches-p r lo)) rows)))
                     (and l (view-p l) (<= (core::bl-lo l) lo) (<= (+ lo size) (core::bl-hi l)))))
                 (told-p (clear) (loop for k from 0 to all always (or (/= (logand k clear) 0) (ram-p k)))))
          (let ((clear (or (loop for n from 0 to high
                                 thereis (loop for m from 0 to all when (and (= (logcount m) n) (told-p m)) return m))
                           (error "define-rec-cpu-loop: no address of ~S is ~S's code memory" map machine))))
            `(:align
              ,@(loop for l in rows
                      when (and (rec-line-memory l) (not (view-p l)) (null (core::bl-test l))
                                (notany (lambda (k) (core::bl l k))
                                        '(:when :mirror :before :after :before-read :after-read :before-write :after-write)))
                        collect `(:window ,(core::bl-lo l) ,(- (core::bl-hi l) (core::bl-lo l))
                                          ,@(unless (= (rec-line-memory l) (core::bl-lo l)) `(:flat ,(rec-line-memory l)))))
              (:clear ,(ash clear low)) (:mask ,(1- size))))))))

  (defun rec-second-ram (code map)
    "the code memory of the package CODE in a second processor's MAP -> DEFINE-REC-RAM-READ's (:range ...) of its first mirror,
     and the address it starts at there"
    (multiple-value-bind (rows bits) (rec-map-rows map)
      (let* ((w (rec-code-watch-of code "define-rec-cpu-loop")) (base (getf w :base)) (size (getf w :bytes))
             (l (find base rows :key #'rec-line-memory)))
        (unless (and l (eq l (first rows)) (null (core::bl-test l)) (eql (core::bl l :mirror) size))
          (error "define-rec-cpu-loop: ~S's first line is not ~S's code memory" map code))
        (let ((flat (- base (core::bl-lo l))))
          (values `(:range ,(1- (ash 1 bits)) ,(ldb (byte 32 0) (- flat)) ,(+ base size)) (core::bl-lo l))))))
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-map-memory (machine map)
    "MACHINE's code memory and the scratchpad beside it, as MAP (DEFBUSMAP) has them for the segments that its programs use
     (DEFINE-CODE-WATCH :views) -> (:steps S :inside I :pending P): the steps of DEFINE-REC-RAM-READ, DEFINE-REC-OUTSIDE's
     words, and the conditions of the lines before the RAM's, while which it is not there. An error for a map not so plain"
    (destructuring-bind (prefix options lines) (core::find-busmap map)
      (let* ((w (rec-code-watch-of machine "define-rec-cpu-loop")) (bits (getf options :bits 32)) (top (ash 1 bits))
             (rows (mapcar (lambda (l) (core::parse-bus-line prefix bits l)) (core::bus-rows prefix lines)))
             (ram (or (find-if (lambda (l) (and (core::bl l :ram) (eql (eval (core::bl l :ram)) (getf w :base)))) rows)
                      (error "define-rec-cpu-loop: ~S has no line of ~S's code memory" map machine)))
             (before (ldiff rows (member ram rows)))
             (hides (remove-if (lambda (l) (core::bl l :when)) before)))
        (labels ((decode (l)            ; (MASK . VALUE), every address bit that the line compares
                   (let* ((lo (core::bl-lo l)) (size (- (core::bl-hi l) lo)) (test (or (core::bl-test l) '(0 . 0))))
                     (unless (and (= (logcount size) 1) (= (logand lo (1- size)) 0))
                       (error "define-rec-cpu-loop: ~S's ~S is no power of two" map (core::bl-name l)))
                     (cons (logior (- top size) (car test)) (logior lo (cdr test)))))
                 (in-p (a l)
                   (and (<= (core::bl-lo l) a) (< a (core::bl-hi l))
                        (or (null (core::bl-test l)) (= (logand a (car (core::bl-test l))) (cdr (core::bl-test l))))))
                 (span (d) (logand (car d) (- (car d)))) ; the bytes below the bits compared
                 (waits-p (l) (and (or (core::bl l :before-read) (core::bl l :before)) t))
                 (seen (l base)         ; the views through which BASE is L's
                   (remove-if-not (lambda (v) (eq (find-if (lambda (r) (in-p (+ base v) r)) (remove-if (lambda (r) (core::bl r :when)) rows)) l))
                                  (getf w :views))))
          (let* ((d (decode ram)) (mirror (core::bl ram :mirror))
                 ;; what hides the RAM is at the top: below it every address that the RAM's bits match is the RAM's
                 (below (reduce #'min hides :key #'core::bl-lo :initial-value top))
                 (pads (remove-if-not (lambda (l) (and (core::bl l :ram) (not (eq l ram)) (not (core::bl l :when)))) rows))
                 (pad (first pads)) (pd (and pad (decode pad)))
                 (views (and pad (seen pad (cdr pd)))) (free (reduce #'logior views :initial-value 0)))
            (unless (and (eql (getf w :base) 0) (= (cdr d) 0) mirror (= mirror (getf w :bytes)) (<= (length pads) 1)
                         (getf options :aligned) (= (length (seen ram 0)) (length (getf w :views)))
                         (every (lambda (l) (or (core::bl l :when) (>= (core::bl-lo l) below))) before))
              (error "define-rec-cpu-loop: ~S's code memory is not one RAM at 0, mirrored, all of whose views ~S has" machine map))
            (when pad
              (unless (and (eql (eval (core::bl pad :ram)) (cdr pd)) (eql (core::bl pad :mirror) (span pd))
                           (= (length views) (ash 1 (logcount free))) (= (logand free (car pd)) 0))
                (error "define-rec-cpu-loop: ~S's ~S is not one memory at its place, seen through ~X" map (core::bl-name pad) views)))
            `(:steps (:align ,@(when (< below top) `((:below ,below))) (:clear ,(car d)) (:mask ,(1- mirror)))
              :window ,(when pad `((:window ,(cdr pd) ,(span pd) ,(logxor (1- top) free)
                                            ;; a load there costs nothing where the RAM's waits
                                            ,@(when (and (waits-p ram) (not (waits-p pad))) '(:zero-wait t)))))
              :inside (:below ,below
                       :mask ,(1- (ash 1 (integer-length (if pad (logand (car d) (car pd)) (car d)))))
                       :ranges ((0 ,(span d)) ,@(when pad `((,(cdr pd) ,(span pd))))))
              :pending ,(remove-duplicates (mapcan (lambda (l) (when (core::bl l :when) (list (core::bl l :when)))) before)
                                           :test #'equal))))))))

(defmacro define-rec-billed-step (name state step &key each alone)
  "(NAME cpu), with EACH (NAME cpu each): STEP, an instruction of the interpreter, billed to :step (no-op when already in
   :step); ALONE, where there is one, while the recompiler is off"
  (let ((args `(cpu ,@(when each '(each)))))
    `(defun ,name ,args
       (declare (type ,state cpu) ,@(when each '((type u32 each))))
       (lib:with-time-bucket-void (:step)
         ,(if alone
              `(if (= *rec-enabled* 0) (,alone ,@args) (,step ,@args))
              `(,step ,@args)))
       nil)))

(defmacro define-rec-cpu-bucket ()
  `(defun lib:cpu-bucket ()
     "the bucket of the machine's run loop: :cpu while its blocks run, :step under --interp"
     (if (= *rec-enabled* 0) lib:+tb-step+ lib:+tb-cpu+)))

(defmacro define-rec-costed (machine state name &key isa costs insns map takes pending)
  (let ((m (rec-map-memory machine map)) (pkg (find-package machine)))
    `(progn
       (define-rec-ram-read ,@(getf m :steps) ,@(getf m :window))
       (define-rec-ram-write ,@(getf m :steps) (:code ,machine) ,@(getf m :window))
       (define-rec-billed-step rec-billed-step ,state ,costs)
       (with-access-costs (,machine :one rec-billed-step :next-event ,(or (find-symbol "*NEXT-EVENT*" pkg)
                                                                         (error "define-rec-cpu-loop: ~S has no *NEXT-EVENT*" machine)))
         (define-rec-machine ,machine ,isa
           :step ,(core::isa-step-function isa) :steps ,name :insns ,insns :takes ,takes :costs :access-costs
           :inside ,(getf m :inside) :pending ,(mapcar (lambda (f) (core::cpu-form f 'cpu)) (append (getf m :pending) pending))))
       (define-rec-cpu-bucket))))

(defmacro define-rec-clocked (machine state name &rest facts &key costs &allow-other-keys)
  (if costs
      `(define-rec-costed ,machine ,state ,name ,@facts)
      `(define-rec-clocked-run ,machine ,state ,name ,@facts)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-read-back-form (machine map)
    "what MAP does before a read of MACHINE's code memory, for the 4 bytes at P that are read as code; nil for nothing"
    (when map
      (let* ((w (rec-code-watch-of machine "define-rec-cpu-loop"))
             (line (or (find (getf w :base) (third (core::find-busmap map)) :key #'second :test #'eql)
                       (error "define-rec-cpu-loop: ~S has no line at ~S's code memory" map machine)))
             (pkg (find-package machine)))
        (subst 'p (find-symbol "A" pkg)
               (subst 4 (find-symbol "BYTES" pkg) (or (getf (cdddr line) :before) (getf (cdddr line) :before-read)))))))

  (defun rec-profiled-p ()
    "does the build profile its guest (core/guestprof.lisp)?"
    (let ((m (find-symbol "IF-GUEST-PROFILE" :core)))
      (and m (macro-function m) (macroexpand-1 `(,m t nil)))))

  (defun rec-bucketed-p ()
    "does the build have its machine's run loop billed (LIB:CPU-BUCKET)? A test may have no LIB"
    (let ((pkg (find-package :lib)))
      (and pkg (find-symbol "CPU-BUCKET" pkg) t))))

(defmacro define-rec-clocked-run (machine state name &key (isa state) step insns run clock map pending takes translate prof
                                                          retired io)
  (let* ((told (and prof (rec-profiled-p))) (steps-name (if told 'rec-told-steps name))
         (billed (rec-bucketed-p)) (one (getf clock :one)) (alone (getf clock :alone))
         (by-step (or step (core::isa-step-function isa)))
         ;; a machine with a second processor has the translator's hooks of each, by a name of its own
         (second (core::find-second-cpu machine)) (hooks (and second 'main))
         (halt (core:find-halt state nil)) (carried (getf (find-control state) :carried))
         (steps (when map
                  (if (= (count (getf (rec-code-watch-of machine "define-rec-cpu-loop") :base) (rec-map-rows map)
                                :key #'rec-line-memory)
                         1)
                      (rec-ram-steps machine map)
                      (rec-views-steps machine map))))
         (io-read (when io '((:io rec-io-read-entry)))) (io-write (when io '((:io rec-io-write-entry))))
         ;; a guest whose glue is made after its machine's, by its name
         (late (find-symbol (format nil "DEFINE-~A-MACHINE-GUEST" (symbol-name state)) :rec))
         (clock (when clock
                  `(:one ,(if billed 'rec-billed-step one)
                            ,@(loop for (k v) on clock by #'cddr unless (member k '(:one :alone)) append (list k v))
                            ,@(when halt `(:waits ,(halt-asleep-form state 'cpu)))
                            ,@(when late '(:links (not (rec-i386-p))))))))
    `(progn
       ,@(when io
           `((,(or (find-symbol (format nil "DEFINE-~A-IO-ENTRIES" (symbol-name state)) :rec)
                   (error "define-rec-cpu-loop: no form makes ~S's accesses to its devices" state))
              ,machine ,(core::cpu-form retired 'cpu))))
       ,@(when steps
           `((define-rec-ram-read-of ,(or hooks 'rec) ,@steps ,@io-read)
             (define-rec-lines-at ,machine)
             (define-rec-ram-write-of ,(or hooks 'rec) ,@steps (:code ,machine) ,@io-write)))
       ,@(when billed
           `((define-rec-billed-step rec-billed-step ,state ,(if clock one by-step) :each ,(and clock t) :alone ,alone)
             (define-rec-cpu-bucket)))
       (define-rec-machine ,machine ,isa
         :step ,(if (and billed (not clock)) 'rec-billed-step by-step) :steps ,steps-name :insns ,insns
         ,@(when hooks `(:hooks ,hooks)) ,@(when retired `(:retired ,(core::cpu-form retired 'cpu)))
         ,@(when run `(:run ,run)) ,@(when clock `(:clock ,clock)) ,@(when takes `(:takes ,takes))
         ,@(when late '(:entries :guest)) ,@(when translate
               `(:translate (,@translate
                             ;; a map of what loads and stores may reach: natively, where the host's emitter can
                             ,@(when (getf translate :map)
                                 '(:native (and (fboundp 'rec-emit-window-access) (not (rec-i386-p))))))))
         ,@(let ((touch (rec-read-back-form machine (getf translate :map)))) (when touch `(:touch ,touch)))
         :pending (,@(when halt
                       (loop for f in (halt-alone-forms state 'cpu)
                             ;; a place of DEFCONTROL's :carried by its name: no block starts there as it is
                             collect (if (member (first f) carried :key #'car) (first f) `(/= ,f 0))))
                   ,@(mapcar (lambda (f) (if (symbolp f) f (core::cpu-form f 'cpu))) pending)))
       ,@(when told
           `((defun ,name (cpu each)
               "the blocks' step, what they ran told to the guest profiler"
               (declare (type ,state cpu) (type u32 each))
               (let ((before (rec-ran)))
                 (declare (type u64 before))
                 (,steps-name cpu each)
                 (let ((after (rec-ran)))
                   (declare (type u64 after))
                   (when (> after before)
                     (,(find-symbol "GUEST-PROF-RECOMPILED" :core) ,prof (- after before)))))
               nil)))
       ,@(when late `((,late)))
       ,@(when second `((define-rec-second-slice ,state ,hooks ,@second))))))

(defmacro define-rec-second-slice (state first &key slice second isa machine map on running retired moves takes pending from
                                                     &allow-other-keys)
  "the machine's second processor (DEFINE-SECOND-CPU-SLICE), in a build that makes blocks of its code, and the translator's
   hooks of both"
  (let ((isas (find-symbol (format nil "REC-~A-ISAS" (symbol-name state)) :rec)))
    (unless isas (error "define-rec-cpu-loop: no REC-~A-ISAS says whose code the build makes blocks of" state))
    `(progn
       ,@(when (member isa (rest (funcall isas)))
           (multiple-value-bind (range at) (rec-second-ram machine map)
             `((define-rec-ram-read-of ,second :align ,range)
               (define-rec-lines-at ,machine :host host-rec-also-lines-at)
               (define-rec-ram-write-of ,second :align ,range (:code ,machine))
               ,@(when (rec-bucketed-p)
                   `((define-rec-billed-step rec-billed-second-step ,state ,(core::isa-step-function isa))))
               (define-rec-machine ,machine ,isa :second ,second
                 :step ,(if (rec-bucketed-p) 'rec-billed-second-step (core::isa-step-function isa)) :steps ,slice
                 :on ,on :running ,running :retired ,retired :moves ,moves :takes ,takes
                 :pending ,(mapcar (lambda (f) (core::cpu-form f 'cpu)) pending) :at ,at :from ,from))))
       (define-rec-cpus ,state ,first ,second))))

(defmacro define-rec-slice (machine state name &optional once)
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
                   ,(if once
                        '(rec-run-chain cpu max)
                        ;; no address to stop at
                        '(rec-run cpu #xFFFFFFFFFFFFFFFF (wrap 32 (min max #xFFFFFFFF))))))))))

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

(defmacro define-rec-budget-step (package)
  (let* ((l (find-cpu-loop package)) (isa (getf l :isa)) (state (isa-state (find-isa isa))) (ctrl (find-control state))
         (pc (rec-guest-place (getf ctrl :pc) "pc (DEFCONTROL :pc)" state))
         (mask (1- (ash 1 (getf ctrl :addr-width 32)))) (order (getf (find-mem state) :order))
         (code-p (getf l :code-p)) (peek (getf l :peek)) (ran (getf l :ran)) (cycles (getf l :cycles)) (name (getf l :budget-step)))
    (unless (= (getf ctrl :insn-align) 1) (error "define-rec-budget-step: ~S's code is not made of bytes" state))
    `(progn
       (declaim (type u8 *rec-fetch-ok* *rec-code-stale*) (type u64 *rec-code-resets*))
       (define-tls *rec-fetch-ok*)
       (defparameter *rec-fetch-ok* 0 "which of the bytes of REC-FETCH's last word lie in code, a bit each, the first's the lowest")
       (defparameter *rec-code-stale* 0 "1: every block goes before the next lookup")
       (defparameter *rec-code-resets* 0 "how often they went so")

       (defun rec-fetch (addr)
         "the decoder's word at ADDR, with no effect on the machine: a byte outside the code is 0, the first FFh; *REC-FETCH-OK*"
         (declare (type u64 addr))
         (let ((a (logand addr ,mask)) (ok 0) (w 0))
           (declare (type u32 a w) (type u8 ok))
           (if (not (,code-p a))
               (setq w ,(if (eq order :be) #xFF000000 #xFF))
               (progn
                 ,@(loop for k below 4
                         collect `(let ((b (logand (+ a ,k) ,mask)))
                                    (declare (type u32 b))
                                    (when ,(if (= k 0) t `(,code-p b))
                                      (setq ok (logior ok ,(ash 1 k))
                                            w (logior w (ash (the u32 (,peek b)) ,(* 8 (if (eq order :be) (- 3 k) k))))))))))
           (setq *rec-fetch-ok* ok)
           w))

       (defun rec-fetched-outside-p (insn)
         "does a byte of INSN, REC-FETCH's last, lie outside the code?"
         (declare (type u32 insn))
         (let ((need (- (ash 1 (the u32 (,(getf l :bytes) insn))) 1)))
           (declare (type u32 need))
           (/= (logand *rec-fetch-ok* need) need)))

       (define-rec-block-guest ,isa :insn-bytes ,(getf l :bytes) :cycles ,(getf l :cost)
         ,@(when (getf l :extra) `(:extra ,(first (getf l :extra)))) :outside-p rec-fetched-outside-p)

       (define-rec-prefix-run ,state :step ,(core::isa-step-function isa) :cost :per-insn
         :stops (,(getf (core:find-halt state) :place))
         :charge (progn
                   (setf ,cycles (wrap 64 (+ ,cycles cycles)))
                   ,@(when (getf l :extra)
                       (destructuring-bind (fn place width) (getf l :extra)
                         (declare (ignore fn))
                         `((setf (ldb (byte ,width 0) ,place) (ldb (byte ,width 0) (+ ,place extra))))))))

       (defun ,(getf l :forget) ()
         "code changed: every block goes before the next lookup"
         (setq *rec-code-stale* 1)
         nil)

       (defun ,name (cpu budget room &optional (min-cycles 0))
         "a recompiled block at CPU's pc where one may run, else an instruction -> its cycles, MIN-CYCLES at the least"
         (declare (type ,state cpu) (type u32 budget room min-cycles))
         (let ((pc ,pc) (before ,cycles) (n 0))
           (declare (type u32 pc n) (type u64 before))
           (unless (or (= *rec-enabled* 0)
                       ,@(loop for f in (halt-alone-forms state 'cpu) collect `(/= ,f 0))
                       (with-isa (,isa) (interrupt-p))
                       (let ((w (rec-fetch pc)))
                         (declare (type u32 w))
                         (or (not (rec-native-p w)) (rec-fetched-outside-p w))))
             (when (/= *rec-code-stale* 0)
               (rec-reset)
               (setq *rec-code-stale* 0 *rec-code-resets* (+ *rec-code-resets* 1)))
             (setq n (rec-run-prefix cpu (rec-lookup pc) budget room)))
           (when (= n 0)
             (,(core::isa-step-function isa) cpu)
             (setq n 1))
           (setq ,ran n)
           (max min-cycles (wrap 32 (- ,cycles before)))))

       (defun rec-summary ()
         "the recompiler's counts, after the run's summary"
         (rec-say-blocks)
         (host-write-string " (invalidations ") (host-write-udec *rec-code-resets*) (host-write-string ")")
         (rec-say-runs)))))
