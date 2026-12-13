;;;; autopair.lisp - a pair's plans with no list: every instruction of a DEFINSN guest, searched, sampled and proved.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A recompiler takes a guest instruction natively when a plan of it on the host's tiles exists and is
;;;; proved. A pair file used to name the instructions to search (a hand list, a64x86.lisp's groups):
;;;; the search of the whole ISA did not end, because one instruction's search could fill ctil's cons
;;;; container and stop the map. Here no list is written:
;;;;
;;;;   1. the search (GUEST-SEARCH, the :cover strategy) takes every instruction of the guest, each in a
;;;;      worker of its own (WORKER-MAP :failed, src/core/worker.lisp) with an effort budget, a count
;;;;      of its steps (*AUTO-PAIR-BUDGET*: symexec forms, SIMPs, static splits, cover nodes; WITH-EFFORT), so what it cuts is the same on
;;;;      every machine: an instruction whose search fills a container, fails, or passes the budget is
;;;;      refused with that reason, and the others go on. The clock only stops a search that would not
;;;;      end (*AUTO-PAIR-LIMIT*): such an instruction is timed out, not refused;
;;;;   2. each variant of a plan is checked on samples (VERIFY-GUEST-VARIANT) and proved by SAT
;;;;      (PROVE-GUEST-VARIANT), again each instruction in a worker with a limit;
;;;;   3. only the variants that hold on every sample and are proved are kept. An instruction with none
;;;;      left runs in the interpreter, called from its block; its reason is kept.
;;;;
;;;; The result is the pair's plans and a refusal per instruction with no plan: (name reason). A pair
;;;; then needs no file of its own in isel: DEFINE-AUTO-PAIR gives the plans' variable, function, dump
;;;; (cut into parts that search at once: cmake/pairplans.cmake) and the coverage report. The guest needs
;;;; DEFINSN semantics (and its DEFCONTROL); the host an isel table (ISEL-HOST).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-plans auto-pair-plans auto-pair-refusals define-auto-pair print-auto-pair
            guest-write-plan guest-write-plans print-write-plans))

  (defvar *auto-pair-budget* 40000000
    "the steps (core's EFFORT-CHECK) one instruction's search may take in GUEST-PLANS (WITH-EFFORT): past
     it the instruction is refused, the same on every machine and at every load, and a search refused so
     may run again with a larger budget. Measured on A64 -> x86-64 (819 searches): the median takes 1248
     steps; the heaviest that end take 30545589 (SUBS of an extended register, 32 bits) and 23956122 (the
     same, 64 bits); CRC32 and CRC32C take past 50000000, and are cut. A worker's earlier items change an
     instruction's steps by about a tenth (GUEST-SEARCH :fresh), so no search is near the budget. About
     70000 steps a second: the heaviest search that ends takes some 400 s")

  (defvar *auto-pair-limit* 900
    "the seconds by the clock one instruction's search, or its checks and proofs, may take in GUEST-PLANS:
     a stop for a search that would not end, not a budget. An instruction stopped so is timed out, not
     refused, and a result with one is not kept in the search cache")

  (defvar *auto-pair-samples* 8 "the samples each variant is checked on in GUEST-PLANS")

  (defun auto-pair-reason (message)
    "a worker's failure MESSAGE as a short reason: the container or the limit named, else the error's
     text without its file, line and form"
    (cond ((search "container is full" message)
           (let* ((at (search "the " message))
                  (end (and at (search " container is full" message :start2 at))))
             (if (and at end)
                 (format nil "~A container is full (its search or proof)" (subseq message at end))
                 "a container of ctil is full (its search or proof)")))
          ((search "time limit" message)
           (format nil "timed out: past the clock's stop of ~D s" *auto-pair-limit*))
          (t
           ;; "<file>:<line>: text: (FORM ...)": the text alone
           (let* ((s (let ((k (search ".lisp:" message)))
                       (if k
                           (let ((c (position #\: message :start (+ k 6))))
                             (if c (string-left-trim " " (subseq message (1+ c))) message))
                           message)))
                  (form (search ": (" s)))
             (let ((s (if form (subseq s 0 form) s)))
               (if (> (length s) 120) (subseq s 0 120) s))))))

  (defun auto-pair-variant (isa host name variant)
    "VARIANT of ISA instruction NAME on HOST checked on *AUTO-PAIR-SAMPLES* samples and proved -> nil when it
     holds, else the reason it is dropped"
    (multiple-value-bind (ok n)
        (let ((*seed* (guest-sample-seed name)))
          (verify-guest-variant isa host name variant *auto-pair-samples*))
      (if (< ok n)
          (format nil "a sample disagrees (~D of ~D hold)" ok n)
          (let ((r (prove-guest-variant isa host name variant)))
            (if (eq (car r) :proved)
                nil
                (format nil "not proved: ~(~A~)~@[ (~A)~]" (car r)
                        (let ((why (second r))) (and (stringp why) (if (> (length why) 80) (subseq why 0 80) why)))))))))

  (defun auto-pair-check (isa host entry)
    "ENTRY (name variant ...) with its variants checked and proved -> (name kept-variants dropped-reasons)"
    (destructuring-bind (name . variants) entry
      (let ((kept nil) (why nil))
        (dolist (v variants)
          (let ((r (auto-pair-variant isa host name v)))
            (if r (push r why) (push v kept))))
        (list name (nreverse kept) (nreverse why)))))

  (defun guest-plans (isa host &key names (part 0) (parts 1))
    "the plans of ISA's instructions on HOST (an isel table), every one of them (or of NAMES), the PART-th of
     PARTS (each instruction whose index is PART modulo PARTS): -> (values plans refusals), PLANS
     ((name variant ...) ...) in the ISA's order, the instructions with a proved variant; REFUSALS
     ((name reason) ...) the others, and the instructions some of whose variants were dropped, with the
     first reason (a partial plan: the dropped guards run in the interpreter)"
    (let* ((todo (loop for i in (sort (copy-list (isa-insn-list isa)) #'< :key #'insn-index)
                       when (and (= (mod (insn-index i) parts) part)
                                 (or (null names) (member (insn-name i) names)))
                         collect (insn-name i)))
           (found (guest-search isa host :names todo :why t :limit *auto-pair-limit* :budget *auto-pair-budget*
                                         :failed (lambda (name message)
                                                   (list name :refused (auto-pair-reason message)))))
           (refused (loop for e in found when (eq (second e) :refused) collect (list (first e) (third e))))
           (planned (remove-if (lambda (e) (eq (second e) :refused)) found))
           (checked (worker-map (lambda (e) (auto-pair-check isa host e)) planned
                                :what (format nil "the ~(~A~) plans' checks" (core::isa-key isa))
                                :name #'first :limit *auto-pair-limit*
                                :failed (lambda (e message)
                                          (list (first e) nil (list (auto-pair-reason message))))))
           (plans nil))
      (dolist (c checked)
        (destructuring-bind (name kept why) c
          (when kept (push (cons name kept) plans))
          (when why
            (push (list name (if kept (format nil "partial: ~A" (first why)) (first why))) refused))))
      (flet ((at (e) (position (first e) todo)))
        (values (sort plans #'< :key #'at)
                (sort refused #'< :key #'at)))))

  (defun auto-pair-plans (what isa host &key (part 0) (parts 1) names)
    "GUEST-PLANS of ISA on HOST (of NAMES, or every instruction), from the build's search cache under WHAT
     (and the part) when it has them (PAIR-SEARCH): (plans . refusals). Each instruction has its own
     limit, not the pair's"
    (let* ((what (if (= parts 1) what (format nil "~A, part ~D of ~D" what (1+ part) parts)))
           (file (search-cache-file what))
           (kept (and file (%cache-read file))))
      (if kept
          (search-cache-plans kept)
          (let ((r (multiple-value-bind (plans refusals) (guest-plans isa host :part part :parts parts :names names)
                     (cons plans refusals))))
            ;; a result the clock stopped depends on the machine: not kept
            (when (and file (notany #'auto-pair-timed-out-p (cdr r)))
              (let ((text (search-cache-text r)))
                (unless (same-plans-p (search-cache-plans text) r)
                  (error "isel: the ~A plans do not read back as they print: the search cache cannot keep them" what))
                (%cache-write file text)))
            r))))

  (defun auto-pair-timed-out-p (refusal)
    "is REFUSAL (name reason) one the clock stopped, not a refusal of the search?"
    (eql 0 (search "timed out" (second refusal))))

  (defun print-auto-pair (title isa plans refusals)
    "the coverage of PLANS and REFUSALS (AUTO-PAIR-PLANS's) of ISA: the counts, then each refusal by its reason"
    (let* ((total (length (isa-insn-list isa)))
           (partial (count-if (lambda (r) (search "partial: " (second r))) refusals))
           (timed (count-if #'auto-pair-timed-out-p refusals)))
      (format t "~A: ~D of ~D instructions with a proved plan (~D variants), ~D of them partial; ~D refused~
                 ~:[~;, ~:*~D timed out (the clock's stop, not a refusal: this machine's)~]~%"
              title (length plans) total (reduce #'+ plans :key (lambda (p) (length (cdr p))))
              partial (- (length refusals) partial timed) (and (> timed 0) timed))
      (let ((reasons nil))
        (dolist (r refusals)
          (let ((e (assoc (second r) reasons :test #'string=)))
            (if e (push (first r) (cdr e)) (push (list (second r) (first r)) reasons))))
        (dolist (e (sort reasons #'> :key (lambda (e) (length (cdr e)))))
          (format t "  ~D ~A:~{ ~(~A~)~}~%" (length (cdr e)) (car e) (reverse (cdr e)))))))

  ;; ---- each write a result of its own ------------------------------------------------
  ;; A guest whose instructions write a register and its flags (the 6502: A, N, Z, C, V) has few instructions
  ;; whose every write a host with no flags covers. GUEST-WRITE-PLANS takes each write alone, as the front
  ;; gives it (GUEST-EFFECTS under *GUEST-EFFECTS-EACH*: a write it cannot take is refused alone, with its
  ;; reason), covers it with the host's tiles and proves the covering by SAT, under the case's guards and a
  ;; static flag's (*STATIC-FLAGS*). It is the pair's measure, write by write: a recompiler takes an
  ;; instruction only when every write of it has a plan (GUEST-PLANS).

  (defun guest-write-plan (isa host insn sl fl extra-readers memos)
    "the writes of INSN of ISA on HOST, each alone: ((target status cost plan-or-reason) ...), STATUS :proved,
     :refuted (the covering's proof failed: the reason), :no-cover or :refused (the front's reason)"
    (let* ((*guest-effects-each* t)
           (*field-widths* (guest-field-widths isa insn))
           (*guest-effects-why* nil)
           (*uwidth-memo* (make-hash-table :test 'equal))
           (*const-range-memo* (make-hash-table :test 'equal))
           (*synth-cache* (make-hash-table :test 'equal))
           (front (guest-front isa host :slots sl :files fl :extra-readers extra-readers))
           ;; a register's value wrapped to the host's register width (INSN-HOST's :gpr-width), not to 64 bits
           ;; as COVER-STRATEGY's: a host of other registers' width (the 6600's 60) covers none so
           (hw (host-entry host :gpr-width 64))
           (strategy (let ((memo (guest-memo isa insn memos)))
                       (lambda (target e assume guards)
                         (declare (ignore assume guards))
                         (let* ((kind (write-kind target))
                                (x (static-split (simp e))))
                           ;; the value as it is, else its HW-bit wrap, which SIMP would drop where the value
                           ;; fits: the host's tiles' bodies are wrapped so (the 6600's BX forms)
                           (multiple-value-bind (c p) (cover x kind nil memo)
                             (if (or c (not (eq kind :i64)))
                                 (values c p)
                                 (cover `(wrap ,hw ,x) kind nil memo)))))))
           (items (funcall front insn))
           (static-guards (guest-static-flag-guards isa))
           (out nil))
      (when (null items)
        (return-from guest-write-plan
          (list (list nil :refused nil (format nil "no case: ~A" (or *guest-effects-why* "the front takes none of its effects"))))))
      (dolist (item items (nreverse out))
        (destructuring-bind (assume effects guards &optional seed-guards) item
          (declare (ignore seed-guards))
          (let* ((guards (if (functionp guards) (funcall guards) guards))
                 (proof (let ((*guest-effects-each* t))
                          (guest-effects isa insn assume :host host :memory-model #'identity :slots sl :files fl
                                         :extra-readers extra-readers))))
            (dolist (e effects)
              (if (eq (car e) :refused)
                  (push (list (cadr e) :refused nil (cddr e)) out)
                  (multiple-value-bind (cost plan) (funcall strategy (car e) (cdr e) assume (lambda () guards))
                    (if (null cost)
                        (push (list (car e) :no-cover nil nil) out)
                        (let* ((g (and (listp proof) (assoc (car e) proof :test #'equal)))
                               (r (if g
                                      (prove-writes (list g) (list (cons (car e) plan)) :host host
                                                    :fields *field-widths* :slots sl
                                                    :assume `(and ,@guards ,@static-guards) :isa isa)
                                      (list :unsupported "the proof's effects lack the write"))))
                          (push (if (eq (car r) :proved)
                                    (list (car e) :proved cost plan)
                                    (list (car e) :refuted cost (format nil "~(~A~)" (car r))))
                                out)))))))))))

  (defun guest-write-plans (isa host &key names (extra-readers (mapcar #'first (state-fields isa))))
    "GUEST-WRITE-PLAN of every instruction of ISA (or of NAMES) on HOST, in WORKER-COUNT workers, each under the
     effort budget and the clock's stop of GUEST-PLANS: ((name . writes) ...) in the ISA's order; an
     instruction whose search fails is ((name (nil :refused nil reason))). EXTRA-READERS: the state's
     accessors a value may read as pure, by default those of its plain fields (STATE-FIELDS: the 6502's
     interrupt lines, which its cycle bookkeeping reads)"
    (let* ((sl (guest-slots isa))
           (fl (guest-files isa))
           (todo (loop for i in (sort (copy-list (isa-insn-list isa)) #'< :key #'insn-index)
                       when (or (null names) (member (insn-name i) names)) collect i)))
      (with-isel-host (host)
        (let ((*static-p* #'static-p)
              (*uwidth-leaf* (guest-uwidth-leaf-for isa :slots sl))
              (*pure-fns* (guest-readers isa :extra extra-readers))
              (*prove-isa* isa)
              (*tile-source* (let ((source *tile-source*) (mine nil))
                               (lambda () (or mine (setq mine (guest-tiles isa source :slots sl :files fl)))))))
          (funcall *tile-source*)
          (worker-map (lambda (insn)
                        (let ((r (with-effort (*auto-pair-budget*)
                                   (guest-write-plan isa host insn sl fl extra-readers (make-hash-table :test 'equal)))))
                          (cons (insn-name insn)
                                (if (eq r :past-budget)
                                    (list (list nil :refused nil (format nil "past the effort budget of ~D search steps"
                                                                         *auto-pair-budget*)))
                                    r))))
                      todo
                      :what (format nil "the ~(~A~) write plans" (core::isa-key isa))
                      :name #'insn-name :limit *auto-pair-limit*
                      :failed (lambda (insn message)
                                (list (insn-name insn) (list nil :refused nil (auto-pair-reason message)))))))))

  (defun print-write-plans (title rows &key plans)
    "the write coverage of ROWS (GUEST-WRITE-PLANS's): the counts, the instructions whose every write is proved,
     then each write not proved by its reason (the first 8 instructions of each); with PLANS, each proved plan"
    (let* ((writes (loop for r in rows append (cdr r)))
           (proved (count :proved writes :key #'second))
           (refuted (count :refuted writes :key #'second))
           (whole (remove-if-not (lambda (r) (and (cdr r) (every (lambda (w) (eq (second w) :proved)) (cdr r)))) rows))
           (reasons nil)
           (*print-pretty* nil))
      (format t "~A: ~D of ~D writes covered and proved, ~D refuted by the proof; ~D of ~D instructions with every write~%"
              title proved (length writes) refuted (length whole) (length rows))
      (dolist (r rows)
        (dolist (w (cdr r))
          (unless (eq (second w) :proved)
            (let* ((why (case (second w)
                          (:no-cover "no covering: the host's tiles cover none")
                          (:refuted (format nil "refuted by the proof: ~A" (fourth w)))
                          (t (let ((s (fourth w))) (if (> (length s) 90) (subseq s 0 90) s)))))
                   (e (assoc why reasons :test #'string=)))
              (if e (incf (second e)) (push (list why 1 nil) reasons))
              (let ((e (assoc why reasons :test #'string=)))
                (pushnew (first r) (third e)))))))
      (dolist (e (sort reasons #'> :key #'second))
        (let ((ns (reverse (third e))))
          (format t "  ~D ~A:~{ ~(~A~)~}~:[~; ...~]~%" (second e) (first e)
                  (subseq ns 0 (min 8 (length ns))) (> (length ns) 8))))
      (format t "every write proved:~{ ~(~A~)~}~%" (mapcar #'first whole))
      (when plans
        (dolist (r rows)
          (dolist (w (cdr r))
            (when (eq (second w) :proved)
              (format t "  ~(~A~) ~(~S~) [~D]~{ ~(~A~)~}~%" (first r) (first w) (third w) (plan-ssa (fourth w)))))))
      proved))

  (defmacro define-auto-pair (name &key guest host var (parts 1))
    "pair NAME (the build's name, \"a64x86\"): GUEST (an ISA) on HOST (an ISEL-HOST key) with no list. VAR
     holds (plans . refusals) once known: the build's plans files (PARTS of them, searched at once,
     DEFINE-PAIR-PLANS) append to it, else the first call of (NAME-PLANS) searches. Defines NAME-PLANS (the
     recompiler's plans), NAME-REFUSALS and DUMP-NAME-PLANS"
    (let ((plans (intern (format nil "~:@(~A~)-PLANS" name)))
          (refusals (intern (format nil "~:@(~A~)-REFUSALS" name)))
          (dump (intern (format nil "DUMP-~:@(~A~)-PLANS" name)))
          (what (format nil "~(~A~) -> ~(~A~), every instruction" guest host)))
      `(progn
         (defvar ,var nil ,(format nil "the ~A plans and refusals of this build: (plans . refusals)" name))
         (defun ,plans ()
           ,(format nil "the ~A recompiler's plans: every ~(~A~) instruction searched, checked and proved" name guest)
           (car (or ,var
                    (setq ,var (let ((all (loop for k from 0 below ,parts
                                                collect (auto-pair-plans ,what ',guest (isel-host ,host)
                                                                         :part k :parts ,parts))))
                                 (cons (sort (loop for a in all append (car a)) #'<
                                             :key (lambda (e) (insn-index (find-insn ',guest (first e)))))
                                       (sort (loop for a in all append (cdr a)) #'<
                                             :key (lambda (e) (insn-index (find-insn ',guest (first e)))))))))))
         (defun ,refusals () (,plans) (cdr ,var))
         (defun ,dump (&optional (part 0) (parts 1))
           ,(format nil "print part PART of PARTS of the ~A plans as a file that adds them to ~A" name var)
           (let ((r (auto-pair-plans ,what ',guest (isel-host ,host) :part part :parts parts))
                 (*print-pretty* nil))
             (format t ";;;; ~(~A~)pl~D.lisp - the ~A plans of this build, part ~D of ~D (cmake/isplans.cmake). GENERATED.~%"
                     ,name part ,name (1+ part) parts)
             (format t "(in-package :isel)~%")
             (let ((*package* (find-package :keyword)))
               (format t "(setq ~S (cons (append (car ~S) '" ',var ',var)
               (prin1 (car r))
               (format t ") (append (cdr ~S) '" ',var)
               (prin1 (cdr r))
               (format t ")))~%")))
           nil)
         (define-pair-plans ,name ,dump :parts ,parts)))))
