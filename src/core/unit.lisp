;;;; unit.lisp - a unit of a machine that another processor may run: its program, its state and what it touches, declared once.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine may have a small processor beside its main one, with a memory of its own, and the host one that is good at just
;;;; that. The machine says what the unit is, and nothing of who runs it or how:
;;;;
;;;;   (defunit NAME
;;;;     :isa ISA :cpu FORM :step FUNCTION       ; its instructions, its state, and one of them by the machine itself, (FUNCTION cpu)
;;;;     :code (PLACE BYTES :read [:new VAR])    ; where its instructions are; VAR is 1 when they may have changed since it was cleared
;;;;     :memory ((PLACE BYTES KIND ...) ...)    ; what else it touches, KIND :read and :write
;;;;     :registers ((READ WRITE) (N DEVICE) ...) ; the functions by which its instructions reach registers by number: from N on they
;;;;                                             ; are the words of DEVICE (DEFDEVICE)
;;;;     :ran FORM                               ; how many instructions it ran, which the machine counts
;;;;     :pages (FROM TO)                        ; guest memory that is nobody's, for the way to another processor and back
;;;;     :lost FORM                              ; done when that processor is lost and nobody can say what :MEMORY is
;;;;     ;; for a machine whose unit may run in windows of its time (src/core/sched/unit.lisp), all but :APART needed:
;;;;     :clock FORM :window N                   ; the machine's time, and how much of it is a window
;;;;     :span FUNCTION                          ; (FUNCTION n): the unit runs N of that time
;;;;     :idle FORM                              ; T while it has nothing to run
;;;;     :apart FORM                             ; T when this run may have it on a host thread (left out: always)
;;;;     :leaves ((NAME KIND ARGS FORM) ...))    ; what it changes of the main processor's: FORM does it there, NAME is called for it
;;;;
;;;; PLACE is an address in guest memory. All that follows from it is derived where it is used:
;;;;
;;;;   (unit-get NAME KEY)      what the declaration has for KEY, each PLACE its number
;;;;   (unit-words NAME)        the registers that are only words while the unit runs, ((READ (n) ...) (WRITE (n mask) ...)): a read
;;;;                            that neither changes anything nor moves with time, a write that keeps bits which a read gives back and
;;;;                            does no more, by the DEFDEVREGs; and no register whose read has another one that is so written. So a
;;;;                            copy of them made before a run is right until its end, and goes back by WRITE whether the unit wrote
;;;;                            it or not. Asked after the last DEFDEVREG
;;;;
;;;; DEFUNIT makes these of the machine's, by its name:
;;;;
;;;;   *NAME-RUNNER*            who runs it: 0 the host's own processor; 1 another; 2 the own one for a while, as the other does not
;;;;                            pay: until :RAN is *NAME-HOST-UNTIL*
;;;;   (NAME-UNIT-OPEN check)   another processor takes it, up to frame CHECK with the machine's own steps beside it -> 1; 0 there is
;;;;                            one, and the host gives it not, which is said; 2 this kit has no code for one
;;;;   (NAME-UNIT-STEPS max)    at most MAX instructions there -> how many ran; 0: the next one is :STEP's
;;;;   (NAME-UNIT-HOME)         what is there of its state comes back
;;;;   (NAME-UNIT-CLOSE)        the run's end
;;;;   (NAME-BLOCK-STEPS cpu max)        at most MAX instructions on the host's own processor in recompiled blocks -> how many
;;;;                            ran; 0: the next one is :STEP's
;;;;   (NAME-CODE-WRITTEN at bytes)      the machine says that BYTES bytes at the offset AT of :CODE were written
;;;;
;;;; Here they do nothing. Who writes a unit's code for another processor defines them again. The machine runs its unit by
;;;; UNIT-STEPS, UNIT-AGAIN and UNIT-HOME.
;;;;
;;;; That is within a run of the unit. When a run is, by the machine's time, and on which host thread, is the windows' affair: a
;;;; unit on a thread of its own may have its instructions run by another processor from there.
;;;;
;;;; A unit whose work is a host function over queued items (a GPU command stream, an audio mixer, a DMA/display queue) is
;;;; declared without :ISA:
;;;;
;;;;   (defunit NAME
;;;;     :body FUNCTION                          ; (FUNCTION a0 ...) runs one item (1..4 u64 arguments, :arity defaults to 2)
;;;;     :batch-body FUNCTION                    ; optional (FUNCTION n a0-arr ...) runs a batch of N items directly on the worker
;;;;     :items N                                ; ring capacity, power of two 4..65536 (default 64)
;;;;     :batch N                                ; max items staged/popped per lock acquisition (default min(16, items))
;;;;     :arity K                                ; 1..4 u64 arguments per item (default 2)
;;;;     :apart FORM                             ; T when this run may offload onto a host thread (default T)
;;;;     :worked FORM                            ; asked once after an item, or after a batch of them: NIL when all of it only
;;;;                                             ; looked and found nothing to do.
;;;;                                             ; Such a look is no measure of the unit's work (default T)
;;;;     :leaves ((NAME KIND ARGS FORM) ...))    ; deferred main-thread effects drained at NAME-SYNC
;;;;
;;;; Both :ISA and :STREAM units accept optional CORE:CONCPLAN / CORE:PASSPLAN solver metadata:
;;;;   :role (:compute | :latency | :io-wait)    ; thread placement class (default :compute)
;;;;   :work-ns N :work-max-ns N :switches N     ; optional turn work (ns) hint (omit to self-time at runtime) and switches per turn
;;;;   :reads (...) :writes (...)                ; declarative state read/write tags
;;;;   :syncs ((NAME :wait-ns N :wait-p99-ns N :waiters N :late-weight N :fd-mux-p BOOL) ...)
;;;;   :pass-op KEYWORD                          ; optional passplan execution-domain op
;;;;   :pass-item KEYWORD                        ; optional passplan work-item unit (e.g. :pixel, :sample; default :item)
;;;;
;;;;   (units-rest)             before the host drops or changes code that units run: each that is on a thread of its own rests

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defunit unit-get unit-kind unit-symbol unit-words unit-register-writes unit-steps unit-again unit-home
            unit-memory-read-bytes unit-memory-write-bytes unit-code-bytes
            units-windowed units-stream units-scheduled units-rest units-pass-op
            unit-role-code unit-conc-tasks unit-conc-syncs *units*
            unit-set-passplan-host unit-passplan-host unit-passplan-pick-fn unit-passplan-unit-suffix
            unit-pass-op-kind unit-pass-op-item define-unit-passplan))

  (defvar *units* nil "((NAME . plist) ...), each unit declared, in order")

  (defun unit-place (where place bytes kinds known)
    "(PLACE BYTES KIND ...) with PLACE's number, each kind one of KNOWN"
    (let ((at (eval place)))
      ;; another processor moves whole quadwords, and finds an address in a power of two by its low bits
      (unless (and (integerp at) (= 0 (mod at 16))) (error "~A: ~S is ~S, no address of a quadword" where place at))
      (unless (and (integerp bytes) (>= bytes 16) (= (logcount bytes) 1)) (error "~A: ~S bytes at ~S: no power of two from 16 on" where bytes place))
      (loop for k in kinds by (lambda (l) (if (eq (car l) :new) (cddr l) (cdr l)))
            do (unless (member k known) (error "~A: ~S is not one of ~{~S~^, ~}" where k known)))
      (let ((new (member :new kinds)))
        (when (and new (or (null (second new)) (not (symbolp (second new))) (keywordp (second new))))
          (error "~A: ~S has :new and no variable after it" where place)))
      (unless (intersection '(:read :write) kinds) (error "~A: ~S is neither read nor written" where place))
      (list* at bytes kinds)))

  (defun unit-apart-check (where ranges)
    "no two of RANGES, ((KEY FROM TO) ...), have a byte in common"
    (loop for ((key from to) . rest) on ranges
          do (loop for (other from2 to2) in rest
                   do (when (and (< from to2) (< from2 to))
                        (error "~A: ~S, ~X to ~X, and ~S, ~X to ~X, have memory in common" where key from to other from2 to2)))))

  (defun unit-left-check (where left)
    "what stands in :LEAVES has a kind that is known, and its arguments"
    (let* ((kind (second left)) (args (third left)) (size (case kind (:last (second (first args))) (:each (second args)))))
      (unless (and (= (length left) 4) (symbolp (first left))
                   (case kind
                     (:last (and (= (length args) 2) (consp (first args)) (integerp size) (<= 1 size 256)))
                     (:each (and (= (length args) 3) (integerp size) (> size 0) (= (logcount size) 1)))
                     (:once (null args))))
        (error "~A: what :leaves has as ~S is none of (NAME :last ((KEY N) VALUE) FORM), (NAME :each (AT BYTES END) FORM), (NAME :once () FORM)" where left))))

  (defun unit-meta-check (where role work-ns work-max-ns switches syncs)
    "validate shared concplan/passplan solver metadata for a unit"
    (unless (member role '(:compute :latency :io-wait))
      (error "~A: :role ~S is not one of :compute, :latency, :io-wait" where role))
    (when work-ns
      (unless (and (integerp work-ns) (> work-ns 0))
        (error "~A: :work-ns ~S is not a positive integer" where work-ns)))
    (when work-max-ns
      (unless (and (integerp work-max-ns) (> work-max-ns 0)
                   (or (null work-ns) (>= work-max-ns work-ns)))
        (error "~A: :work-max-ns ~S is not a positive integer >= :work-ns (~S)" where work-max-ns work-ns)))
    (unless (and (integerp switches) (>= switches 0))
      (error "~A: :switches ~S is not a non-negative integer" where switches))
    (dolist (s syncs)
      (unless (and (consp s) (symbolp (first s)) (evenp (length (rest s))))
        (error "~A: :syncs entry ~S is not (NAME &key wait-ns wait-p99-ns waiters late-weight fd-mux-p)" where s))
      (destructuring-bind (sname &key (wait-ns 10000) (wait-p99-ns nil p99-p) (waiters 1) (late-weight 2) fd-mux-p) s
        (declare (ignore fd-mux-p))
        (unless (and (integerp wait-ns) (> wait-ns 0))
          (error "~A: :syncs ~S :wait-ns ~S is not a positive integer" where sname wait-ns))
        (when p99-p
          (unless (and (integerp wait-p99-ns) (>= wait-p99-ns wait-ns))
            (error "~A: :syncs ~S :wait-p99-ns ~S is not an integer >= :wait-ns (~D)" where sname wait-p99-ns wait-ns)))
        (unless (and (integerp waiters) (> waiters 0))
          (error "~A: :syncs ~S :waiters ~S is not a positive integer" where sname waiters))
        (unless (and (integerp late-weight) (> late-weight 0))
          (error "~A: :syncs ~S :late-weight ~S is not a positive integer" where sname late-weight)))))

  (defun unit-declare (name options)
    (let ((where (format nil "defunit ~A" name)))
      (if (and (getf options :body) (not (getf options :isa)))
          (destructuring-bind (&key body batch-body (items 64) batch (arity 2) (apart t) (worked t) leaves
                                    (role :compute) (work-ns nil) (work-max-ns nil work-max-p) (switches 1)
                                    reads writes syncs pass-op pass-item) options
            (unless (and (symbolp body) (not (keywordp body)))
              (error "~A: :body ~S is not a function name" where body))
            (when batch-body
              (unless (and (symbolp batch-body) (not (keywordp batch-body)))
                (error "~A: :batch-body ~S is not a function name" where batch-body)))
            (unless (and (integerp items) (<= 4 items 65536) (= (logcount items) 1))
              (error "~A: :items ~S is not a power of two from 4 to 65536" where items))
            (let ((b (or batch (min 16 items)))
                  (wmax (if work-max-p work-max-ns (and (integerp work-ns) (* 4 work-ns)))))
              (unless (and (integerp b) (<= 1 b items))
                (error "~A: :batch ~S is not from 1 to :items (~D)" where b items))
              (unless (and (integerp arity) (<= 1 arity 4))
                (error "~A: :arity ~S is not from 1 to 4" where arity))
              (when (and pass-item (not (keywordp pass-item)))
                (error "~A: :pass-item ~S is not a keyword" where pass-item))
              (dolist (l leaves) (unit-left-check where l))
              (unit-meta-check where role work-ns wmax switches syncs)
              (setq *units*
                    (append (remove name *units* :key #'car :test #'same-name-p)
                            (list (list name :package (package-name *package*) :kind :stream
                                             :body body :batch-body batch-body :items items :batch b :arity arity :apart apart :worked worked :leaves leaves
                                             :role role :work-ns work-ns :work-max-ns wmax :switches switches
                                             :reads reads :writes writes :syncs syncs
                                             :pass-op pass-op :pass-item pass-item))))
              name))
          (destructuring-bind (&key isa cpu step code memory registers ran pages lost clock window span (idle nil idle-given) (apart t) leaves
                                    (role :compute) (work-ns nil) (work-max-ns nil work-max-p) (switches 1)
                                    reads writes syncs pass-op pass-item) options
            (loop for (key value) in `((:isa ,isa) (:cpu ,cpu) (:step ,step) (:code ,code) (:memory ,memory) (:ran ,ran) (:pages ,pages) (:lost ,lost))
                  do (unless value (error "~A: ~S is needed" where key)))
            (find-isa isa)
            (unless (and (= (length pages) 2) (every #'integerp pages) (< (first pages) (second pages)) (= 0 (mod (first pages) 65536)))
              (error "~A: :pages ~S is not (FROM TO), FROM a multiple of 64 KiB" where pages))
            (when registers
              (unless (and (= (length (first registers)) 2) (rest registers)) (error "~A: :registers ~S is not ((READ WRITE) (N DEVICE) ...)" where registers))
              (loop for ((from) (next)) on (rest registers)
                    do (when (and next (<= next from)) (error "~A: the registers from ~D on come after those from ~D on" where next from))))
            (when (or clock window span idle-given leaves)
              (loop for (key value) in `((:clock ,clock) (:window ,window) (:span ,span) (:idle ,idle-given))
                    do (unless value (error "~A: ~S is needed too for a unit in windows of time" where key)))
              (unless (and (integerp window) (<= 1 window #xFFFF)) (error "~A: :window ~S is not from 1 to ~D" where window #xFFFF))
              (dolist (l leaves) (unit-left-check where l)))
            (when (and pass-item (not (keywordp pass-item)))
              (error "~A: :pass-item ~S is not a keyword" where pass-item))
            (let ((wmax (if work-max-p work-max-ns (and (integerp work-ns) (* 4 work-ns)))))
              (unit-meta-check where role work-ns wmax switches syncs)
              (let ((code (unit-place where (first code) (second code) (cddr code) '(:read :new)))
                    (memory (loop for (place bytes . kinds) in memory collect (unit-place where place bytes kinds '(:read :write)))))
                (unit-apart-check where (list* (list :code (first code) (+ (first code) (second code))) (cons :pages pages)
                                               (loop for (at bytes) in memory collect (list :memory at (+ at bytes)))))
                (setq *units*
                      (append (remove name *units* :key #'car :test #'same-name-p)
                              (list (list name :package (package-name *package*) :kind :isa
                                               :isa isa :cpu cpu :step step :code code :memory memory
                                               :registers registers :ran ran :pages pages :lost lost
                                               :clock clock :window window :span span :idle idle :apart apart :leaves leaves
                                               :role role :work-ns work-ns :work-max-ns wmax :switches switches
                                               :reads reads :writes writes :syncs syncs
                                               :pass-op pass-op :pass-item pass-item)))))
              name)))))

  (defun unit-entry (name)
    (or (assoc name *units* :test #'same-name-p)
        (error "no unit ~A is declared (DEFUNIT); there are ~{~A~^, ~}" name (mapcar #'car *units*))))

  (defun unit-get (name key) (getf (cdr (unit-entry name)) key))

  (defun unit-kind (name)
    "the unit's kind: :ISA (guest-ISA processor) or :STREAM (host-function item queue)"
    (or (unit-get name :kind) :isa))

  (defun unit-memory-read-bytes (name)
    "total bytes of :MEMORY regions read per job by :ISA unit NAME"
    (loop for (nil bytes . kinds) in (unit-get name :memory)
          when (member :read kinds) sum bytes))

  (defun unit-memory-write-bytes (name)
    "total bytes of :MEMORY regions written per job by :ISA unit NAME"
    (loop for (nil bytes . kinds) in (unit-get name :memory)
          when (member :write kinds) sum bytes))

  (defun unit-code-bytes (name)
    "code memory size in bytes declared by :CODE on :ISA unit NAME (0 when none)"
    (or (second (unit-get name :code)) 0))

  (defun units-windowed () "the names of the units that a machine runs in windows of time, in order"
    (loop for (name . has) in *units* when (getf has :span) collect name))

  (defun units-stream () "the names of the stream units (:BODY item queues), in order"
    (loop for (name . has) in *units* when (eq (getf has :kind) :stream) collect name))

  (defun units-scheduled () "the names of all scheduled units (windowed ISA and stream units), in order: a place in it is the unit's number there"
    (loop for (name . has) in *units* when (or (getf has :span) (eq (getf has :kind) :stream)) collect name))

  (defun units-pass-op ()
    "the names of all declared units that carry a :PASS-OP tag, in declaration order"
    (loop for (name . has) in *units* when (getf has :pass-op) collect name))

  (defun unit-set-passplan-host (host &key (pick-fn 'pp-rt-pick-domain) (unit-suffix ""))
    "register HOST as the active host pass-planner for DEFUNIT :PASS-OP runtime selection"
    (setf (get '*unit-passplan* :host) host
          (get '*unit-passplan* :pick-fn) pick-fn
          (get '*unit-passplan* :unit-suffix) unit-suffix)
    host)

  (defun unit-passplan-host ()
    "active registered pass-planner host keyword for DEFUNIT :PASS-OP units (defaults to :cpu)"
    (let ((h (get '*unit-passplan* :host)))
      (if (and h (assoc h *passplan-hosts*)) h :cpu)))

  (defun unit-passplan-pick-fn ()
    "runtime domain picker symbol for DEFUNIT :PASS-OP units"
    (let ((fn (get '*unit-passplan* :pick-fn)))
      (if (and fn (fboundp fn)) fn 'pp-rt-pick-domain)))

  (defun unit-passplan-unit-suffix ()
    "cost unit suffix string for passplan logs"
    (or (get '*unit-passplan* :unit-suffix) ""))

  (defun unit-pass-op-kind (pass-op)
    "map a DEFUNIT :PASS-OP keyword to a CORE:PASSPLAN op capability keyword"
    (case pass-op
      (:gfx-raster :draw)
      (:gfx-clear  :clear)
      (:gfx-copy   :copy)
      (:audio-mix  :dispatch)
      (:compute    :dispatch)
      (otherwise   pass-op)))

  (defun unit-pass-op-item (name)
    "declared work-item unit keyword for :PASS-OP unit NAME (e.g. :PIXEL, default :ITEM)"
    (or (unit-get name :pass-item) :item))

  (defun unit-role-code (name)
    "the +CC-ROLE-*+ runtime code for unit NAME's declared :ROLE"
    (case (unit-get name :role)
      (:latency +cc-role-latency+)
      (:io-wait +cc-role-io-wait+)
      (t +cc-role-compute+)))

  (defun unit-conc-tasks (&optional (main-work-ns 500000))
    "derive CORE:CONCPLAN tasks (main processor + all scheduled units) from DEFUNIT declarations"
    (cons (make-conc-task :id 0 :role :latency :work-ns main-work-ns :work-max-ns (* 2 main-work-ns)
                          :switches 1 :label "main")
          (loop for name in (units-scheduled)
                for id from 1
                for w = (or (unit-get name :work-ns) 50000)
                collect (make-conc-task :id id
                                        :role (or (unit-get name :role) :compute)
                                        :work-ns w
                                        :work-max-ns (max w (or (unit-get name :work-max-ns) (* 4 w)))
                                        :switches (or (unit-get name :switches) 1)
                                        :label (string-downcase (symbol-name name))))))

  (defun unit-conc-syncs ()
    "derive CORE:CONCPLAN syncpoints from declared :SYNCS on all scheduled units"
    (let ((out nil) (id 1))
      (dolist (name (units-scheduled))
        (dolist (s (unit-get name :syncs))
          (destructuring-bind (sname &key (wait-ns 10000) (wait-p99-ns nil p99-p) (waiters 1) (late-weight 2) fd-mux-p) s
            (push (make-conc-sync :id id
                                  :wait-ns wait-ns
                                  :wait-p99-ns (if p99-p wait-p99-ns (* 4 wait-ns))
                                  :waiters waiters
                                  :late-weight late-weight
                                  :fd-mux-p fd-mux-p
                                  :label (format nil "~(~A~).~(~A~)" name sname))
                  out)
            (incf id))))
      (nreverse out)))

  (defun unit-symbol (name fmt)
    "the symbol FMT, with the unit's name for its ~A, of the package that declares the unit NAME"
    (intern (format nil fmt (symbol-name (first (unit-entry name)))) (unit-get name :package)))

  (defun unit-read-form (device at)
    "what a read of DEVICE at AT gives"
    (let ((r (find-if (lambda (r) (member at (reg-offsets r))) (device-registers device))))
      (if r
          (reg-read-form device r (when (getf r :indexed) (floor (- at (getf r :offset)) (getf r :stride))))
          (getf (cdr (device-entry device)) :rest))))

  (defun unit-reads-place-p (form place)
    "is the register PLACE (DEVREG-PLACE) in FORM? One of several whose number FORM reckons is taken for each of them. What a
     function reads that FORM calls is not seen"
    (cond ((equal form place) t)
          ((atom form) nil)
          ((eq (car form) 'devreg) (unit-reads-place-p (apply #'devreg-place (cdr form)) place))
          ((and (eq (car form) 'aref) (consp place) (equal (second form) (second place)) (not (integerp (third form)))) t)
          (t (loop for l = form then (cdr l) while (consp l) thereis (unit-reads-place-p (car l) place)))))

  (defun unit-words (name)
    "see the header"
    (destructuring-bind (&optional functions &rest places) (unit-get name :registers)
      (let ((reads nil) (writes nil) (forms nil) (stores nil))
        (loop for ((from device) (next)) on places
              do (loop for at from 0 below (getf (cdr (device-entry device)) :size) by 4
                       for n from from
                       until (and next (>= n next))
                       do (unless (or (devreg-read-changes-p device at) (devreg-moves-p device at))
                            (push (list n) reads)
                            (push (list n (unit-read-form device at)) forms)
                            (let ((store (devreg-plain-store device at)))
                              (when (and store (equal (first store) (unit-read-form device at)))
                                (push (list n (first store)) stores)
                                (push (list n (second store)) writes))))))
        ;; a write in a run changes the copy of its own word alone: a register that gives another written one's bits is no word
        (loop for (n form) in forms
              do (when (loop for (m place) in stores thereis (and (/= m n) (unit-reads-place-p form place)))
                   (setq reads (remove n reads :key #'first) writes (remove n writes :key #'first))))
        (and functions (list (cons (first functions) (nreverse reads)) (cons (second functions) (nreverse writes)))))))

  (defun unit-idle-masks (form places)
    "collect ((place . mask) ...) for bit tests (/= (logand PLACE MASK) 0) guaranteed to imply FORM (DEFUNIT :idle)
     over PLACES; walks only top-level OR disjuncts and predicate macro-expansions, stopping on NOT/AND/IF/COND/WHEN/UNLESS"
    (let ((out nil))
      (labels ((const-int (x)
                 (cond ((integerp x) x)
                       ((and (symbolp x) (boundp x) (constantp x) (integerp (symbol-value x))) (symbol-value x))
                       (t nil)))
               (resolve-place (x)
                 (cond ((member x places :test #'equal) x)
                       ((and (consp x) (eq (car x) 'devreg))
                        (let ((p (ignore-errors (apply #'devreg-place (cdr x)))))
                          (and p (member p places :test #'equal) p)))
                       (t nil)))
               (record (p m)
                 (when (and p m (/= m 0))
                   (let ((e (assoc p out :test #'equal)))
                     (if e (setf (cdr e) (logior (cdr e) m))
                         (push (cons p m) out)))))
               (walk (x)
                 (cond ((atom x) nil)
                       ((eq (car x) 'or)
                        (dolist (a (cdr x)) (walk a)))
                       ((member (car x) '(not and if cond when unless))
                        nil)
                       ((and (symbolp (car x)) (macro-function (car x)))
                        (let ((exp (ignore-errors (macroexpand-1 x))))
                          (when (and exp (not (equal exp x))) (walk exp))))
                       ((and (eq (car x) '/=) (= (length x) 3)
                             (or (eql (third x) 0) (eql (second x) 0)))
                        (let ((inner (if (eql (third x) 0) (second x) (third x))))
                          (when (and (consp inner) (eq (car inner) 'logand) (= (length inner) 3))
                            (let* ((a (second inner)) (b (third inner))
                                   (pa (resolve-place a)) (pb (resolve-place b)))
                              (cond (pa (record pa (const-int b)))
                                    (pb (record pb (const-int a))))))))
                       (t nil))))
        (walk form)
        (nreverse out))))

  (defun unit-register-writes (name)
    "declarative state-writes for every register of unit NAME that can run inline (with optional :leave-when):
       (:read-fn RFN :write-fn WFN :slots ((slot-n place width write-p) ...)
        :reads ((n . writes) ...) :writes ((n . writes) ...))
     Every (:place P) in WRITES is mapped to (:unit-reg slot-n). Derived directly from DEVREG-STATE-WRITES
     and DEFUNIT's :registers and :idle."
    (destructuring-bind (&optional functions &rest reg-specs) (unit-get name :registers)
      (when functions
        (let ((moving-places nil) (place-slot nil) (entries nil))
          (loop for ((from device) (next)) on reg-specs
                for w = (device-width device)
                do (loop for at from 0 below (getf (cdr (device-entry device)) :size) by 4
                         for n from from
                         until (and next (>= n next))
                         do (let ((there (registers-at device at)))
                              (push (list n device at w) entries)
                              (dolist (r there)
                                (when (reg-slot-p r)
                                  (let ((p (devreg-place device (getf r :name)
                                                         (when (getf r :indexed) (position at (reg-offsets r))))))
                                    (if (or (getf r :moves) (getf r :when))
                                        (pushnew p moving-places :test #'equal)
                                        (unless (assoc p place-slot :test #'equal)
                                          (push (list p n w) place-slot)))))))))
          (setq entries (nreverse entries)
                place-slot (remove-if (lambda (e) (member (first e) moving-places :test #'equal)) (nreverse place-slot)))
          (let* ((idle-masks (unit-idle-masks (unit-get name :idle) (mapcar #'first place-slot)))
                 (zero-masks (loop for (p . m) in idle-masks
                                   for e = (assoc p place-slot :test #'equal)
                                   when e collect (cons (list :unit-reg (second e)) m)))
                 (reads nil) (writes nil) (used-slots nil) (written-slots nil))
            (labels ((map-places (expr)
                       (cond ((atom expr) expr)
                             ((and (eq (car expr) :place) (= (length expr) 2))
                              (let ((e (assoc (second expr) place-slot :test #'equal)))
                                (unless e (throw 'u-unmapped :unknown))
                                (pushnew (second e) used-slots)
                                (list :unit-reg (second e))))
                             (t (cons (map-places (car expr)) (map-places (cdr expr))))))
                     (simp-cond (c w)
                       (cond ((atom c) c)
                             ((eq (car c) 'and) (devreg-and-conds (mapcar (lambda (a) (simp-cond a w)) (cdr c))))
                             ((eq (car c) 'or) (devreg-or-conds (mapcar (lambda (a) (simp-cond a w)) (cdr c))))
                             ((and (eq (car c) '/=) (= (length c) 3) (eql (third c) 0))
                              (let ((p (devreg-mask-expr (second c) (word-mask w) w zero-masks)))
                                (if (eql p 0) nil `(/= ,p 0))))
                             (t c)))
                     (convert (raw w dir)
                       (if (eq raw :unknown)
                           :unknown
                           (catch 'u-unmapped
                             (let ((out nil) (lw nil))
                               (dolist (pair raw)
                                 (let ((k (car pair)) (v (cdr pair)))
                                   (cond ((eq k :value) (push (cons :value (map-places v)) out))
                                         ((eq k :leave-when)
                                          (let ((sc (simp-cond (map-places v) w)))
                                            (when sc (push sc lw))))
                                         (t (let ((e (assoc k place-slot :test #'equal)))
                                              (unless e (throw 'u-unmapped :unknown))
                                              (pushnew (second e) used-slots)
                                              (pushnew (second e) written-slots)
                                              (let ((mv (map-places v)))
                                                (push (cons (list :unit-reg (second e)) mv) out)
                                                (when (eq dir :write)
                                                  (let ((im (cdr (assoc k idle-masks :test #'equal))))
                                                    (when im
                                                      (let ((proj (devreg-mask-expr mv im w zero-masks)))
                                                        (unless (eql proj 0)
                                                          (push `(/= ,proj 0) lw))))))))))))
                               (let ((cond-all (devreg-or-conds (nreverse lw))))
                                 (when (eq cond-all t) (throw 'u-unmapped :unknown))
                                 (append (nreverse out) (when cond-all (list (cons :leave-when cond-all))))))))))
              (dolist (ent entries)
                (destructuring-bind (n device at w) ent
                  (let ((rw (convert (devreg-state-writes device at :read) w :read)))
                    (unless (eq rw :unknown) (push (cons n rw) reads)))
                  (let ((ww (convert (devreg-state-writes device at :write) w :write)))
                    (unless (eq ww :unknown) (push (cons n ww) writes)))))
              ;; every register place referenced by any inline read or write is synced at boundaries
              (let ((slots (sort (loop for (p sn sw) in place-slot
                                       when (member sn used-slots)
                                         collect (list sn p sw (and (member sn written-slots) t)))
                                 #'< :key #'first)))
                (list :read-fn (first functions) :write-fn (second functions)
                      :slots slots :reads (nreverse reads) :writes (nreverse writes))))))))))

(defmacro defunit (name &rest options)
  (if (and (getf options :body) (not (getf options :isa)))
      `(eval-when (:compile-toplevel :load-toplevel :execute) (unit-declare ',name ',options))
      (flet ((own (fmt) (intern (format nil fmt (symbol-name name)))))
        (let ((runner (own "*~A-RUNNER*")) (until (own "*~A-HOST-UNTIL*"))
              (open (own "~A-UNIT-OPEN")) (steps (own "~A-UNIT-STEPS")) (home (own "~A-UNIT-HOME")) (close (own "~A-UNIT-CLOSE"))
              (blocks (own "~A-BLOCK-STEPS")) (written (own "~A-CODE-WRITTEN")))
          `(progn
             (eval-when (:compile-toplevel :load-toplevel :execute) (unit-declare ',name ',options))
             (declaim (type u8 ,runner) (type u64 ,until) (notinline ,open ,steps ,home ,close))
             (defparameter ,runner 0)
             (defparameter ,until 0)
             (define-run-variables ,runner ,until)
             (defun ,open (check) (declare (type u32 check) (ignore check)) 2)
             (defun ,steps (max) (declare (type u32 max) (ignore max)) 0)
             (defun ,home () nil)
             (defun ,close () nil)
             (declaim (notinline ,blocks ,written))
             (defun ,blocks (cpu max) (declare (type ,(isa-state (find-isa (getf options :isa))) cpu) (type u32 max) (ignore cpu max)) 0)
             (defun ,written (addr nbytes) (declare (type u32 addr nbytes) (ignore addr nbytes)) nil))))))

(defmacro unit-steps (name max own)
  "at most MAX instructions of the unit NAME by who runs it -> how many ran; 0: the next one is its :STEP's. OWN is that on the
   host's own processor"
  `(if (= ,(unit-symbol name "*~A-RUNNER*") 1) (,(unit-symbol name "~A-UNIT-STEPS") ,max) ,own))

(defmacro unit-again (name)
  "the host's own processor has had its while: the other one is asked again"
  (let ((runner (unit-symbol name "*~A-RUNNER*")))
    `(when (and (= ,runner 2) (>= ,(unit-get name :ran) ,(unit-symbol name "*~A-HOST-UNTIL*"))) (setq ,runner 1))))

(defmacro unit-home (name)
  "a run's end: whoever looks at the unit between two of its runs finds it whole"
  `(if (= ,(unit-symbol name "*~A-RUNNER*") 1) (,(unit-symbol name "~A-UNIT-HOME")) (unit-again ,name)))

(defmacro units-rest ()
  "see the header"
  `(progn ,@(mapcar (lambda (name) (list (unit-symbol name "~A-THREAD-REST"))) (units-scheduled)) nil))

(defmacro define-unit-passplan (&key host units)
  "Generate zero-allocation C99-lowerable runtime host domain selection and logging for every
   DEFUNIT declaring :PASS-OP, baked from the active CORE:PASSPLAN host model.
   Startup (before any frame runs) chooses strictly from each domain's declared static slope k
   and fixed launch overhead (zero invented item counts, independent of any ring :ITEMS capacity).
   Frame boundaries pass real measured (ITEMS, READBACK-BYTES) into the active host picker."
  (let* ((units (or units (units-pass-op)))
         (h-key (or host (unit-passplan-host)))
         (h (passplan-host h-key))
         (engines (getf h :engines))
         (mems (getf h :memories))
         (nd (min +pp-rt-max-domains+ (length engines)))
         (picker (unit-passplan-pick-fn))
         (suffix (unit-passplan-unit-suffix))
         (pkg *package*)
         (host-mem (or (position (getf (cdar engines) :memory) mems) 0))
         (gpu-mask 0)
         (first-gpu #xFFFFFFFF)
         (first-cpu #xFFFFFFFF)
         (gpu-mem #xFFFFFFFF))
    (loop for e in engines for d from 0 below nd do
      (if (getf (cdr e) :pass-capable)
          (progn
            (setq gpu-mask (logior gpu-mask (ash 1 d)))
            (when (= first-gpu #xFFFFFFFF)
              (setq first-gpu d
                    gpu-mem (or (position (getf (cdr e) :memory) mems) #xFFFFFFFF))))
          (when (= first-cpu #xFFFFFFFF)
            (setq first-cpu d))))
    (flet ((ps (name) (intern name pkg)))
      (let ((c-host-mem (ps "+UNIT-PASS-HOST-MEM+"))
            (c-gpu-mem  (ps "+UNIT-PASS-GPU-MEM+"))
            (c-gpu-mask (ps "+UNIT-PASS-GPU-MASK+"))
            (c-gpu-dom  (ps "+UNIT-PASS-FIRST-GPU-DOM+"))
            (c-cpu-dom  (ps "+UNIT-PASS-CPU-DOM+"))
            (init-fn    (ps "UNIT-PASSPLAN-INIT-TABLE"))
            (name-fn    (ps "UNIT-PASSPLAN-DOMAIN-NAME")))
        `(progn
           (defconstant ,c-host-mem ,host-mem)
           (defconstant ,c-gpu-mem  ,gpu-mem)
           (defconstant ,c-gpu-mask ,gpu-mask)
           (defconstant ,c-gpu-dom  ,first-gpu)
           (defconstant ,c-cpu-dom  ,first-cpu)
           (define-passplan-rt-table ,init-fn ,h-key)
           (defun ,name-fn (dom)
             (declare (type u32 dom))
             (case dom
               ,@(loop for (ename . nil) in engines for d from 0 below nd
                       collect `(,d ,(string-downcase (symbol-name ename))))
               (t "none")))
           ,@(loop for u in units
                   for s = (lambda (fmt) (unit-symbol u fmt))
                   for op-kind = (unit-pass-op-kind (unit-get u :pass-op))
                   for op-code = (passplan-op-kind-code op-kind h-key)
                   for item-label = (string-downcase (symbol-name (unit-pass-op-item u)))
                   for item-plural = (concatenate 'string " " item-label "s, ")
                   for slope-unit = (concatenate 'string suffix "/" item-label)
                   for label = (string-downcase (symbol-name u))
                   for tbl-var = (funcall s "*~A-PASS-TABLE*")
                   for ready-var = (funcall s "*~A-PASS-READY*")
                   for dom-var = (funcall s "*~A-PASS-DOMAIN*")
                   for items-var = (funcall s "*~A-PASS-ITEMS*")
                   for rb-var = (funcall s "*~A-PASS-READBACK*")
                   for meas-var = (funcall s "*~A-PASS-MEASURED*")
                   for ensure-fn = (funcall s "~A-PASS-ENSURE-INIT")
                   for avail-fn = (funcall s "~A-PASS-SET-GPU-AVAIL")
                   for slope-fn = (funcall s "~A-PASS-DOMAIN-SLOPE")
                   for launch-fn = (funcall s "~A-PASS-DOMAIN-LAUNCH")
                   for cost-fn = (funcall s "~A-PASS-DOMAIN-COST")
                   for pick-static-fn = (funcall s "~A-PASS-PICK-STATIC")
                   for pick-fn = (funcall s "~A-PASS-PICK")
                   for gpu-p-fn = (funcall s "~A-PASS-GPU-P")
                   for say-fn = (funcall s "~A-PASS-SAY")
                   for threaded-sym = (funcall s "~A-THREADED-P")
                   for has-threaded = (and (macro-function threaded-sym) t)
                   for capable-doms = (loop for (ename . ep) in engines
                                            for d from 0 below nd
                                            when (member op-kind (getf ep :ops))
                                              collect (list d (string-downcase (symbol-name ename))
                                                            (if (getf ep :pass-capable) 1 0)))
                   append
                   `((declaim (type pp-rt-table ,tbl-var)
                              (type u8 ,ready-var ,meas-var)
                              (type u32 ,dom-var)
                              (type u64 ,items-var ,rb-var))
                     (defparameter ,tbl-var (make-pp-rt-table))
                     (defparameter ,ready-var 0)
                     (defparameter ,dom-var #xFFFFFFFF)
                     (defparameter ,items-var 0)
                     (defparameter ,rb-var 0)
                     (defparameter ,meas-var 0)
                     (defun ,ensure-fn ()
                       (when (= ,ready-var 0)
                         (,init-fn ,tbl-var)
                         (setq ,ready-var 1))
                       ,tbl-var)
                     (defun ,avail-fn (avail)
                       (declare (type u32 avail))
                       (,ensure-fn)
                       ,@(loop for d from 0 below nd
                               when (logbitp d gpu-mask)
                                 collect `(pp-rt-set-domain-avail ,tbl-var ,d avail))
                       nil)
                     (defun ,slope-fn (dom)
                       (declare (type u32 dom))
                       (,ensure-fn)
                       (let ((avail (pprt-dom-avail ,tbl-var))
                             (op-bit ,(ash 1 (logand op-code 31))))
                         (declare (type u32 avail op-bit))
                         (if (and (< dom (pprt-ndomains ,tbl-var))
                                  (logbitp dom avail)
                                  (/= (logand (aref (pprt-dom-op-mask ,tbl-var) dom) op-bit) 0))
                             (aref (pprt-dom-per-item ,tbl-var) (+ (* dom 32) ,(logand op-code 31)))
                             #xFFFFFFFFFFFFFFFF)))
                     (defun ,launch-fn (dom src-mem)
                       (declare (type u32 dom src-mem))
                       (,ensure-fn)
                       (let ((avail (pprt-dom-avail ,tbl-var))
                             (op-bit ,(ash 1 (logand op-code 31))))
                         (declare (type u32 avail op-bit))
                         (if (and (< dom (pprt-ndomains ,tbl-var))
                                  (logbitp dom avail)
                                  (/= (logand (aref (pprt-dom-op-mask ,tbl-var) dom) op-bit) 0))
                             (let* ((mem (aref (pprt-dom-mem ,tbl-var) dom))
                                    (launch (aref (pprt-dom-launch ,tbl-var) dom))
                                    (cin (if (< src-mem +pp-rt-max-mems+)
                                             (pp-rt-xfer-cost ,tbl-var src-mem mem 0)
                                             0)))
                               (declare (type u32 mem) (type u64 launch cin))
                               (pp-rt-sat-add launch cin))
                             #xFFFFFFFFFFFFFFFF)))
                     (defun ,cost-fn (dom items readback-bytes src-mem)
                       (declare (type u32 dom src-mem) (type u64 items readback-bytes))
                       (,ensure-fn)
                       (let ((avail (pprt-dom-avail ,tbl-var))
                             (op-bit ,(ash 1 (logand op-code 31)))
                             (dst-mem (if (> readback-bytes 0) src-mem #xFFFFFFFF)))
                         (declare (type u32 avail op-bit dst-mem))
                         (if (and (< dom (pprt-ndomains ,tbl-var))
                                  (logbitp dom avail)
                                  (/= (logand (aref (pprt-dom-op-mask ,tbl-var) dom) op-bit) 0))
                             (let ((cap (aref (pprt-dom-cap ,tbl-var) dom))
                                   (minb (aref (pprt-dom-min-bytes ,tbl-var) dom)))
                               (declare (type u64 cap minb))
                               (if (and (or (= cap 0) (<= readback-bytes cap))
                                        (or (= readback-bytes 0) (>= readback-bytes minb)))
                                   (let* ((mem (aref (pprt-dom-mem ,tbl-var) dom))
                                          (exec (pp-rt-exec-cost ,tbl-var dom ,op-code items))
                                          (cin (if (< src-mem +pp-rt-max-mems+)
                                                   (pp-rt-xfer-cost ,tbl-var src-mem mem readback-bytes)
                                                   0))
                                          (cout (if (< dst-mem +pp-rt-max-mems+)
                                                    (pp-rt-xfer-cost ,tbl-var mem dst-mem readback-bytes)
                                                    0)))
                                     (declare (type u32 mem) (type u64 exec cin cout))
                                     (pp-rt-sat-add exec (pp-rt-sat-add cin cout)))
                                   #xFFFFFFFFFFFFFFFF))
                             #xFFFFFFFFFFFFFFFF)))
                     (defun ,pick-static-fn (src-mem)
                       (declare (type u32 src-mem))
                       (,ensure-fn)
                       (let ((best #xFFFFFFFF)
                             (best-k #xFFFFFFFFFFFFFFFF)
                             (best-l #xFFFFFFFFFFFFFFFF)
                             (nd (pprt-ndomains ,tbl-var)))
                         (declare (type u32 best nd) (type u64 best-k best-l))
                         (dotimes (d nd)
                           (let ((k (,slope-fn d)))
                             (declare (type u64 k))
                             (when (/= k #xFFFFFFFFFFFFFFFF)
                               (let ((l (,launch-fn d src-mem)))
                                 (declare (type u64 l))
                                 (when (or (= best #xFFFFFFFF)
                                           (< k best-k)
                                           (and (= k best-k) (< l best-l)))
                                   (setq best d best-k k best-l l))))))
                         (setq ,dom-var best
                               ,items-var 0
                               ,rb-var 0
                               ,meas-var 0)
                         best))
                     (defun ,pick-fn (items readback-bytes src-mem)
                       (declare (type u32 src-mem) (type u64 items readback-bytes))
                       (,ensure-fn)
                       (let* ((dst-mem (if (> readback-bytes 0) src-mem #xFFFFFFFF))
                              (d (,picker ,tbl-var ,op-code items readback-bytes src-mem dst-mem)))
                         (declare (type u32 dst-mem d))
                         (setq ,dom-var d
                               ,items-var items
                               ,rb-var readback-bytes
                               ,meas-var 1)
                         d))
                     (defun ,gpu-p-fn ()
                       (if (and (< ,dom-var +pp-rt-max-domains+)
                                (/= (logand ,c-gpu-mask (ash 1 ,dom-var)) 0))
                           1 0))
                     (defun ,say-fn (src-mem override-dom)
                       (declare (type u32 src-mem override-dom))
                       (,ensure-fn)
                       (when (= ,dom-var #xFFFFFFFF)
                         (,pick-static-fn src-mem))
                       (let ((shown (if (= override-dom #xFFFFFFFF) ,dom-var override-dom)))
                         (declare (type u32 shown))
                         (host-write-string ,(concatenate 'string label ": "))
                         (host-write-string (,name-fn shown))
                         (host-write-string " (")
                         (when (and (/= override-dom #xFFFFFFFF) (/= override-dom ,dom-var))
                           (host-write-string "override; planner: ")
                           (host-write-string (,name-fn ,dom-var))
                           (host-write-string ", "))
                         (if (= ,meas-var 0)
                             (host-write-string "startup; ")
                             (progn
                               (host-write-udec ,items-var)
                               (host-write-string ,item-plural)
                               (host-write-udec ,rb-var)
                               (host-write-string " B readback; ")))
                         ,@(loop for (d dname gpu-p) in capable-doms
                                 for first-p = t then nil
                                 append
                                 `(,@(unless first-p `((host-write-string ", ")))
                                   (host-write-string ,dname)
                                   ,@(when (and (= gpu-p 0) has-threaded)
                                       `((when (,threaded-sym)
                                           (host-write-string " [worker]"))))
                                   (host-write-string " ")
                                   (if (= ,meas-var 0)
                                       (let ((k (,slope-fn ,d)))
                                         (declare (type u64 k))
                                         (if (= k #xFFFFFFFFFFFFFFFF)
                                             (host-write-string "unavailable")
                                             (let ((l (,launch-fn ,d src-mem)))
                                               (declare (type u64 l))
                                               (host-write-udec k)
                                               (host-write-string ,slope-unit)
                                               (host-write-string " + ")
                                               (host-write-udec l)
                                               ,@(when (> (length suffix) 0)
                                                   `((host-write-string ,suffix))))))
                                       (let ((c (,cost-fn ,d ,items-var ,rb-var src-mem)))
                                         (declare (type u64 c))
                                         (if (= c #xFFFFFFFFFFFFFFFF)
                                             (host-write-string "unavailable")
                                             (progn
                                               (host-write-udec c)
                                               ,@(when (> (length suffix) 0)
                                                   `((host-write-string ,suffix)))))))))
                         (host-write-string ")")
                         (host-newline))
                       nil))))))))
