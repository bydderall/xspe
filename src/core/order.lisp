;;;; order.lisp - the order a guest asks for between its memory accesses, and what a host needs to give it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One thread sees its own accesses in its program's order. Another thread that runs at the same time sees them in
;;;; the order the processor keeps, which is four questions, one for each pair of an earlier and a later access to
;;;; plain memory:
;;;;
;;;;   :ll  load, then load      :ls  load, then store
;;;;   :ss  store, then store    :sl  store, then load
;;;;
;;;; A barrier of a guest says which of them it orders, in its description: (order-accesses :ll :ls :ss) is the
;;;; PowerPC's lwsync. A host says which it keeps by itself (x86 all but :sl) and which each of its own barriers orders,
;;;; at what cost. What the guest asks for and the host does not keep is then given by the cheapest barriers that cover
;;;; it (ORDER-COVER): derived for each pair of guest and host, written for none. The recompiler does so for its blocks
;;;; (src/rec/emit.lisp, DEFINE-REC-ORDER); the compiled description calls HOST-BARRIER, which the resolute gives and
;;;; which no compiler moves an access over, in a host that needs no instruction for it too.
;;;;
;;;; A barrier asks for something only where two threads of the guest run at once: in a build with the threads-host
;;;; switch (cmake/switch.cmake). In every other one ORDER-ACCESSES is nothing, and costs nothing. A run of such a build
;;;; may still have its guest threads take turns on one host thread (--deterministic): it says so before it starts
;;;; (*GUESTS-AT-ONCE*), and the C asks no barrier of the host, and a block, made in the run, has none.
;;;;
;;;; An access that carries an order of its own (A64's LDAR and STLR) asks for the same pairs, between itself and the ones
;;;; before or after it: DEFINSN's (:order PAIRS-BEFORE PAIRS-AFTER), a barrier before the access and one after it. What
;;;; reads the instruction's body (isel, the costs) sees the access alone, INSN-ORDERING says the rest.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *order-pairs* '((:ll . 1) (:ls . 2) (:ss . 4) (:sl . 8)) "each pair's bit in an order's mask")

  (defun order-mask (pairs)
    "the mask of PAIRS, a list of :ll :ls :ss :sl"
    (let ((m 0))
      (dolist (p pairs m)
        (setq m (logior m (or (cdr (assoc p *order-pairs*))
                              (error "~S is no pair of accesses: an order is of ~{~S~^ ~}" p
                                     (mapcar #'car *order-pairs*))))))))

  (defun order-cover (need keeps barriers &optional (if-missing :error))
    "the cheapest of BARRIERS ((pairs cost . what) ...) that together order each pair of the mask NEED which the host
     does not keep (KEEPS, a list of pairs), as a list of their WHAT; nil when it keeps them all.
     Returns (values whats covered-p); when uncovered, errors if IF-MISSING is :error else returns (values nil nil)"
    (let ((want (logandc2 need (order-mask keeps))) (best nil) (price nil))
      (when (= want 0) (return-from order-cover (values nil t)))
      (dotimes (set (ash 1 (length barriers)))
        (let ((got 0) (cost 0) (whats nil))
          (loop for (pairs c . what) in barriers for i from 0
                when (logbitp i set)
                  do (setq got (logior got (order-mask pairs)) cost (+ cost c)) (push what whats))
          (when (and (= (logandc2 want got) 0) (or (null price) (< cost price)))
            (setq best (nreverse whats) price cost))))
      (cond (best (values best t))
            ((eq if-missing :error)
             (error "no barrier of the host orders ~{~S~^ ~}: it has ~{~S~^, ~}"
                    (loop for (p . b) in *order-pairs* when (logtest b want) collect p) (mapcar #'car barriers)))
            (t (values nil nil))))))

;; the accesses before this one and after it stay in order for the pairs of the mask ORDER, for every other thread; no
;; compiler moves one over it. The reference runs one thread
(defhost host-barrier ((order (unsigned-byte 8))) nil
  nil)

(declaim (type (unsigned-byte 8) *guests-at-once*))
(defparameter *guests-at-once* 1
  "0: this run's guest threads take turns on one host thread, so that a barrier has nobody to order for. Set before the
   run's first guest instruction (the scheduler's SCHED-HOST-SET, the PS3's lle) and not changed in it")

(defmacro order-accesses (&rest pairs)
  "a barrier of the guest: each PAIR (:ll :ls :ss :sl) of an access before it and one after it stays in order"
  (let ((m (order-mask pairs)))
    (and (/= m 0) (build-has :threads-host) `(when (/= *guests-at-once* 0) (host-barrier ,m)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun insn-ordering (insn)
    "the masks of the barriers INSN's own order asks for before and after its access; 0 and 0 when it has none, and in a
     build whose guest threads never run at once"
    (destructuring-bind (&optional before after) (and (build-has :threads-host) (getf (insn-props insn) :order))
      (values (order-mask before) (order-mask after))))

  (defun order-need-mask (need)
    "normalize NEED (an integer mask 0..15, a list of :ll/:ls/:ss/:sl pairs, or a C11 memory-order keyword)
     to a 4-bit order mask"
    (cond ((integerp need) (logand need 15))
          ((listp need) (order-mask need))
          (t (ecase need
               (:relaxed 0)
               (:acquire (order-mask '(:ll :ls)))
               (:release (order-mask '(:ls :ss)))
               (:acq-rel (order-mask '(:ll :ls :ss)))
               (:seq-cst (order-mask '(:ll :ls :ss :sl)))))))

  (defun insn-barriers (insn)
    "the list of :barrier specs declared on INSN, or nil"
    (getf (insn-props insn) :barrier))

  (defun validate-barrier-entries (isa name entries)
    (unless (and (consp entries) (every #'consp entries))
      (error "barrier declaration on ~S/~S: expected non-empty list of (pairs &key fields cost when ref), got ~S"
             isa name entries))
    (dolist (e entries)
      (let* ((pairs (first e))
             (plist (rest e))
             (cost (getf plist :cost 4))
             (ref (getf plist :ref)))
        (unless (and (consp pairs) (/= (order-mask pairs) 0))
          (error "barrier declaration on ~S/~S: empty or invalid pair list ~S" isa name pairs))
        (unless (and (integerp cost) (plusp cost))
          (error "barrier declaration on ~S/~S: :cost must be a positive integer, got ~S" isa name cost))
        (unless (stringp ref)
          (error "barrier declaration on ~S/~S: string :ref citation is required, got ~S" isa name e)))))

  (defun declare-insn-barrier (isa name entries)
    "attach architectural :barrier specs ENTRIES to instruction NAME of ISA"
    (let ((insn (find-insn isa name)))
      (validate-barrier-entries isa name entries)
      (setf (getf (insn-props insn) :barrier) entries)))

  (defun barrier-when-ok-p (isa spec features)
    "true when barrier SPEC's :when feature requirement holds under FEATURES"
    (let ((need (getf spec :when)))
      (if (null need)
          t
          (let ((reqs (if (listp need) need (list need))))
            (case features
              (:model
                (let ((m (isa-model isa nil)))
                  (and m (model-has-all m reqs))))
              (:all t)
              (t (every (lambda (f) (member f features)) reqs)))))))

  (defun isa-memory-keeps (isa)
    "the list of memory-order pairs (:ll :ls :ss :sl) preserved automatically by ISA on plain memory accesses,
     from DEFISA :keeps; signals an error when ISA does not declare :keeps (never assumes strong ordering)"
    (let ((info (find-isa isa)))
      (unless (isa-keeps-declared info)
        (error "ISA ~S does not declare :keeps on DEFISA (declare :keeps () or explicit ordered pairs)"
               (isa-name info)))
      (isa-keeps info)))

  (defun isa-order-barriers (isa &key (features :model) cost-fn)
    "all barrier encodings declared on DEFINSNs of ISA as ((pairs cost insn fields spec) ...),
     sorted by ascending cost then instruction index"
    (let ((out nil))
      (dolist (insn (isa-insn-list isa))
        (dolist (entry (insn-barriers insn))
          (let* ((pairs (first entry))
                 (plist (rest entry)))
            (when (barrier-when-ok-p isa plist features)
              (let ((c (if cost-fn
                           (funcall cost-fn insn plist)
                           (or (getf plist :cost) 4))))
                (push (list pairs c insn (getf plist :fields) plist) out))))))
      (sort (nreverse out)
            (lambda (a b)
              (cond ((/= (second a) (second b)) (< (second a) (second b)))
                    ((/= (logcount (order-mask (first a))) (logcount (order-mask (first b))))
                     (< (logcount (order-mask (first a))) (logcount (order-mask (first b)))))
                    (t (< (insn-index (third a)) (insn-index (third b)))))))))

  (defun isa-barrier-cover (isa need &key (features :model) cost-fn (if-missing :error))
    "derive the cheapest list of (insn fields spec) barrier encodings on ISA covering NEED
     (an order mask, pair list, or C11 order keyword) beyond (isa-memory-keeps isa); NIL when
     hardware ordering already satisfies NEED. Returns (values cover covered-p)."
    (let ((mask (order-need-mask need)))
      (when (= mask 0) (return-from isa-barrier-cover (values nil t)))
      (order-cover mask (isa-memory-keeps isa)
                   (isa-order-barriers isa :features features :cost-fn cost-fn)
                   if-missing))))
