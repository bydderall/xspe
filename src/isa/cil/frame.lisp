;;;; frame.lisp - .NET CIL method frames, and exceptions: the two passes over the clause tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A frame, from low slots to high: arguments (the caller's pushes), locals, the link (+FRAME-*+), a slot for each
;;;; exception clause, the evaluation stack.
;;;;
;;;; Exceptions are ECMA-335 I.12.4.2's: the first pass goes from the throw outwards and asks each protected block
;;;; that covers it, filters included, without changing a frame; the second runs the finally and fault handlers
;;;; between the throw and the handler found, innermost first, and enters the handler. A filter, finally or fault
;;;; handler runs in a frame of its own (+HOW-FILTER+, +HOW-FINALLY+) with its method's arguments and locals, so
;;;; that whatever lies above those in the stack stays as it is. Such a frame, and one that CIL-INVOKE entered, is
;;;; a boundary: an exception that nothing inside it handles is pending (+EXC-THROWN+, CIL-EXO) for the one who
;;;; made the frame, and CIL-DISPATCH there goes on with it. So the first pass ends at a boundary that CIL-INVOKE
;;;; made, and the second has run up to it before the pass goes on beyond: native code lies in between, whose own
;;;; unwinding is not ours to precede.

(in-package :isa.cil)

(defmacro raised-p () "has the instruction raised?" `(/= (cil-exc cpu) 0))
(defmacro top-slot (k) "the number of the slot K from the stack pointer" `(wrap 16 (+ (reg sp) ,k)))
(defmacro frame-word (link name) "a word of the frame whose link starts at slot LINK" `(reg slot (wrap 16 (+ ,link ,name))))
(defmacro set-frame-word (link name v)
  `(progn (set-reg slot (wrap 16 (+ ,link ,name)) ,v)
          (set-reg kind (wrap 16 (+ ,link ,name)) 0)))

(declaim (notinline cil-run-until))
(defun cil-run-until (cpu depth)
  "step until the frame at DEPTH is the current one again, or the machine stops or an exception is pending.
exec.lisp defines it over the build's model"
  (declare (type cil cpu) (type (unsigned-byte 16) depth) (ignore depth))
  (with-isa (cil) (raise :refused))
  nil)

(defun cil-eval-base (cpu)
  "the first slot of the current frame's evaluation stack"
  (declare (type cil cpu))
  (with-isa (cil)
    (wrap 16 (+ (reg fp) +frame-link-words+ (if (= (cil-mth cpu) 0) 0 (mem 32 (+ (cil-mth cpu) +mth-n-eh+)))))))

(defun cil-link-frame (cpu mth cb ap lp link how lo hi)
  "make the frame of MTH, its code at CB, with its link at slot LINK; the caller's state goes into the link. The
next instruction is at CB + LO"
  (declare (type cil cpu) (type (unsigned-byte 32) mth cb lo hi) (type (unsigned-byte 16) ap lp link)
           (type (unsigned-byte 8) how))
  (with-isa (cil)
    (let ((n-eh (mem 32 (+ mth +mth-n-eh+))))
      (declare (type (unsigned-byte 32) n-eh))
      (set-frame-word link +frame-pc+ (cil-npc cpu))
      (set-frame-word link +frame-ap+ (reg ap))
      (set-frame-word link +frame-lp+ (reg lp))
      (set-frame-word link +frame-sp+ (if (or (= how +how-call+) (= how +how-invoke+)) ap link))
      (set-frame-word link +frame-fp+ (reg fp))
      (set-frame-word link +frame-cb+ (cil-cb cpu))
      (set-frame-word link +frame-mth+ (cil-mth cpu))
      (set-frame-word link +frame-how+ how)
      (set-frame-word link +frame-lo+ lo)
      (set-frame-word link +frame-hi+ hi)
      (set-frame-word link +frame-lmem+ (cil-lmem cpu))
      (let ((i 0))
        (declare (type (unsigned-byte 32) i))
        (loop (when (>= i n-eh) (return))
              (set-frame-word link (+ +frame-link-words+ i) 0)
              (setq i (+ i 1))))
      (set-reg ap ap)
      (set-reg lp lp)
      (set-reg fp link)
      (set-reg sp (wrap 16 (+ link +frame-link-words+ n-eh)))
      (setf (cil-cb cpu) cb
            (cil-mth cpu) mth
            (cil-depth cpu) (wrap 16 (+ (cil-depth cpu) 1)))
      (branch-to (+ cb lo))))
  nil)

(defun cil-unlink-frame (cpu)
  "drop the current frame: its caller's registers, its arguments off the stack, the caller's next instruction next"
  (declare (type cil cpu))
  (with-isa (cil)
    (let ((f (reg fp)))
      (declare (type (unsigned-byte 16) f))
      (branch-to (frame-word f +frame-pc+))
      (set-reg ap (wrap 16 (frame-word f +frame-ap+)))
      (set-reg lp (wrap 16 (frame-word f +frame-lp+)))
      (set-reg sp (wrap 16 (frame-word f +frame-sp+)))
      (setf (cil-cb cpu) (wrap 32 (frame-word f +frame-cb+))
            (cil-mth cpu) (wrap 32 (frame-word f +frame-mth+))
            (cil-lmem cpu) (frame-word f +frame-lmem+)
            (cil-depth cpu) (wrap 16 (- (cil-depth cpu) 1)))
      (set-reg fp (wrap 16 (frame-word f +frame-fp+)))))
  nil)

;;; ---- entering and leaving a method ----------------------------------------------------------------

(defun cil-room-p (cpu mth)
  "1 when the slot file has room for the frame of MTH and for a handler's frame above it"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let ((limit 65535) (nlocals (mem 32 (+ mth +mth-nlocals+))) (stack (mem 32 (+ mth +mth-max-stack+)))
          (n-eh (mem 32 (+ mth +mth-n-eh+))))
      (declare (type (unsigned-byte 32) limit nlocals stack n-eh))
      (b2i (<= (+ (reg sp) nlocals stack (* 2 n-eh) (* 2 (+ +frame-link-words+ 2))) limit)))))

(defun cil-coerce-args (cpu mth)
  "the arguments on the stack become what the signature of MTH says (III.1.6)"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let* ((nargs (mem 32 (+ mth +mth-nargs+))) (nlocals (mem 32 (+ mth +mth-nlocals+))) (i 0)
           (n (wrap 16 (- (reg sp) nargs))))
      (declare (type (unsigned-byte 32) nargs nlocals i) (type (unsigned-byte 16) n))
      (loop
        (when (>= i nargs) (return))
        (let ((type (cil-slot-type cpu mth (wrap 32 (+ nlocals i)))))
          (declare (type (unsigned-byte 32) type))
          (when (/= type 0)
            (let ((k (cil-type-kind cpu type)))
              (declare (type (unsigned-byte 8) k))
              (cil-coerce cpu n k)
              (set-reg kind n (logior +k-declared+ k)))))
        (setq i (+ i 1)
              n (wrap 16 (+ n 1))))))
  nil)

(defun cil-synchronize-frame (cpu enter)
  "take (ENTER 1) or give back (0) the lock of the current method: its object's, or its type's for a static one
(II.15.4.3.3)"
  (declare (type cil cpu) (type (unsigned-byte 8) enter))
  (with-isa (cil)
    (cil-synchronize cpu (cil-mth cpu)
                     (if (flag-p (mem 32 (+ (cil-mth cpu) +mth-flags+)) +mthf-static+) 0 (reg slot (reg ap)))
                     enter))
  nil)

(defun cil-enter-as (cpu mth how)
  "the frame of MTH, whose arguments are on the stack; HOW is +HOW-CALL+ or +HOW-INVOKE+. Nothing after a raise"
  (declare (type cil cpu) (type (unsigned-byte 32) mth) (type (unsigned-byte 8) how))
  (with-isa (cil)
    (let* ((code (mem 32 (+ mth +mth-code+))) (nlocals (mem 32 (+ mth +mth-nlocals+)))
           (nargs (mem 32 (+ mth +mth-nargs+))) (lp (reg sp)) (i 0))
      (declare (type (unsigned-byte 32) code nlocals nargs i) (type (unsigned-byte 16) lp))
      (cond ((= code 0) (raise :unresolved :address mth))
            ((= (cil-room-p cpu mth) 0) (raise :stack-overflow))
            (t
             (cil-coerce-args cpu mth)
             ;; every local is zero, whether the method asks for it (II.25.4.4) or leaves it open, and a struct's box
             ;; is made before the frame is: while it is, SP covers the locals for the collector
             (loop
               (when (or (>= i nlocals) (raised-p)) (return))
               (let* ((type (cil-slot-type cpu mth i)) (k (if (= type 0) +k-i8+ (cil-type-kind cpu type)))
                      (n (reg sp)))
                 (declare (type (unsigned-byte 32) type) (type (unsigned-byte 8) k) (type (unsigned-byte 16) n))
                 (set-reg slot n (if (= k +k-struct+) (cil-box-data cpu type 0) 0))
                 (set-reg kind n (if (= type 0) +k-i8+ (logior +k-declared+ k)))
                 (move-sp 1))
               (setq i (+ i 1)))
             (if (raised-p)
                 (set-reg sp lp)
                 (progn
                   (cil-link-frame cpu mth code (wrap 16 (- lp nargs)) lp (reg sp) how 0 0)
                   (when (flag-p (mem 32 (+ mth +mth-flags+)) +mthf-synchronized+)
                     (cil-synchronize-frame cpu 1))))))))
  nil)

(defun cil-settle-new (cpu)
  "after a constructor: where newobj made a value type that is no struct, its home gives the value (III.4.21)"
  (declare (type cil cpu))
  (with-isa (cil)
    (when (= (kind-at -1) +k-home+)
      (let* ((home (stack-u64 -1)) (type (cil-vector-elem cpu home)) (k (cil-type-kind cpu type)))
        (declare (type (unsigned-byte 64) home) (type (unsigned-byte 32) type) (type (unsigned-byte 8) k))
        (set-stack-u64 -1 (cil-load-value cpu k type (+ home +obj-header+)))
        (set-kind-at -1 (cil-stack-kind k)))))
  nil)

(defun cil-result-kind (cpu mth)
  "the kind of the result of MTH, +P-NONE+ when its type is unknown"
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let ((type (cil-slot-type cpu mth (wrap 32 (+ (mem 32 (+ mth +mth-nlocals+)) (mem 32 (+ mth +mth-nargs+)))))))
      (declare (type (unsigned-byte 32) type))
      (if (= type 0) +p-none+ (cil-type-kind cpu type)))))

(defun cil-do-ret (cpu)
  "III.3.57. In the frame that the machine started in (depth 0) the result goes to slot LP and the machine halts"
  (declare (type cil cpu))
  (with-isa (cil)
    (let* ((m (cil-mth cpu)) (f (reg fp)) (d (cil-depth cpu)) (v 0) (k 0)
           (result (mem 32 (+ m +mth-ret-kind+)))
           (how (if (= d 0) +how-call+ (wrap 8 (frame-word f +frame-how+)))))
      (declare (type (unsigned-byte 32) m result) (type (unsigned-byte 16) f d) (type (unsigned-byte 64) v)
               (type (unsigned-byte 8) k how))
      (if (>= how +how-filter+)
          (raise :illegal)                    ; no ret out of a handler (III.3.57)
          (progn
            (when (= result +ret-val+)
              (let ((rk (cil-result-kind cpu m)))
                (declare (type (unsigned-byte 8) rk))
                (when (/= rk +p-none+) (cil-coerce cpu (top-slot -1) rk)))
              (setq v (stack-u64 -1)
                    k (kind-at -1)))
            (when (flag-p (mem 32 (+ m +mth-flags+)) +mthf-synchronized+) (cil-synchronize-frame cpu 0))
            (unless (raised-p)
              (if (= d 0)
                  (progn
                    (when (= result +ret-val+)
                      (set-reg slot (reg lp) v)
                      (set-reg kind (reg lp) k))
                    (setf (cil-halt cpu) +halt-return+))
                  (progn
                    (cil-unlink-frame cpu)
                    (if (= result +ret-val+)
                        (push-typed v k)
                        (cil-settle-new cpu)))))))))
  nil)

;;; ---- clauses ----------------------------------------------------------------------------------------

(defconstant +no-clause+ #xFFFFFFFF)

(defmacro clause-word (mth i name) `(mem 32 (+ (mem 32 (+ ,mth +mth-eh+)) (* +ehc-size+ ,i) ,name)))

(defun cil-covers-p (cpu mth i off how lo hi)
  "does the protected block of clause I of MTH cover the offset OFF? In a handler's frame (HOW, from LO to HI) only
the blocks inside that handler count: the ones around it are its maker's"
  (declare (type cil cpu) (type (unsigned-byte 32) mth i off lo hi) (type (unsigned-byte 8) how) (ignorable cpu))
  (with-isa (cil)
    (let* ((from (clause-word mth i +ehc-try+)) (n (clause-word mth i +ehc-try-len+)))
      (declare (type (unsigned-byte 32) from n))
      (b2i (and (>= off from) (< (- off from) n)
                (or (< how +how-filter+) (and (>= from lo) (<= (+ from n) hi))))))))

(defun cil-run-handler (cpu mth cb ap lp lo hi how)
  "run the instructions of MTH from offset LO, in a frame of their own above the stack, to their endfinally or
endfilter -> 1. 0 when an exception left them, which is pending, or the machine stopped; PC is then where it did"
  (declare (type cil cpu) (type (unsigned-byte 32) mth cb lo hi) (type (unsigned-byte 16) ap lp)
           (type (unsigned-byte 8) how))
  (with-isa (cil)
    (let ((pc (cil-pc cpu)) (npc (cil-npc cpu)) (d (cil-depth cpu)) (kept (reg sp)))
      (declare (type (unsigned-byte 32) pc npc) (type (unsigned-byte 16) d kept))
      ;; the exception in flight waits in a slot, where the collector sees it
      (push-typed (cil-exo cpu) +k-ref+)
      (cil-link-frame cpu mth cb ap lp (reg sp) how lo hi)
      (when (= how +how-filter+) (push-typed (cil-exo cpu) +k-ref+))
      (setf (cil-pc cpu) (cil-npc cpu))
      (cil-run-until cpu d)
      (cond ((and (= (cil-exc cpu) 0) (= (cil-halt cpu) +halt-run+) (= (cil-depth cpu) d))
             (setf (cil-pc cpu) pc
                   (cil-npc cpu) npc
                   (cil-exo cpu) (reg slot kept))
             (set-reg sp kept)
             1)
            (t 0)))))

(defun cil-match-clause (cpu mth cb ap lp off how lo hi)
  "the first clause of MTH that handles the exception CIL-EXO thrown at OFF, or +NO-CLAUSE+; the caller looks at
CIL-EXC. The table has inner blocks before outer ones (II.19)"
  (declare (type cil cpu) (type (unsigned-byte 32) mth cb off lo hi) (type (unsigned-byte 16) ap lp)
           (type (unsigned-byte 8) how))
  (with-isa (cil)
    (let ((n (if (= mth 0) 0 (mem 32 (+ mth +mth-n-eh+)))) (i 0))
      (declare (type (unsigned-byte 32) n i))
      (loop
        (when (>= i n) (return-from cil-match-clause +no-clause+))
        (when (= (cil-covers-p cpu mth i off how lo hi) 1)
          (let ((flags (clause-word mth i +ehc-flags+)) (class (clause-word mth i +ehc-class+)))
            (declare (type (unsigned-byte 32) flags class))
            (cond ((= flags +eh-catch+)
                   (let ((type (cil-resolve-token cpu mth class)))
                     (declare (type (unsigned-byte 32) type))
                     (when (raised-p) (return-from cil-match-clause +no-clause+))
                     (when (= (cil-cast-p cpu (cil-exo cpu) type) 1)
                       (return-from cil-match-clause i))))
                  ((= flags +eh-filter+)
                   (let ((exo (cil-exo cpu)) (pc (cil-pc cpu)) (npc (cil-npc cpu)) (kept (reg sp)))
                     (declare (type (unsigned-byte 64) exo) (type (unsigned-byte 32) pc npc)
                              (type (unsigned-byte 16) kept))
                     ;; the filter block ends where its handler begins (II.25.4.6, II.19.4)
                     (cond ((= (cil-run-handler cpu mth cb ap lp class (clause-word mth i +ehc-handler+) +how-filter+) 1)
                            (when (/= (cil-verdict cpu) 0) (return-from cil-match-clause i)))
                           ((= (cil-exc cpu) +exc-thrown+)
                            ;; an exception that leaves a filter is dropped, and the filter's answer is no
                            ;; (I.12.4.2.5). The first one is still in the slot where the handler's frame stood
                            (setq exo (reg slot kept))
                            (setf (cil-exc cpu) 0
                                  (cil-exo cpu) exo
                                  (cil-pc cpu) pc
                                  (cil-npc cpu) npc)
                            (set-reg sp kept))
                           (t (return-from cil-match-clause +no-clause+))))))))
        (setq i (+ i 1))))))

(defun cil-search (cpu)
  "the first pass: 1 when a clause handles CIL-EXO, with the frame's depth and the clause in CIL-HIT-DEPTH and
CIL-HIT-CLAUSE; 0 when the search ended at the boundary frame, or the first frame, at CIL-HIT-DEPTH"
  (declare (type cil cpu))
  (with-isa (cil)
    (let* ((m (cil-mth cpu)) (cb (cil-cb cpu)) (f (reg fp)) (ap (reg ap)) (lp (reg lp)) (d (cil-depth cpu))
           (off (wrap 32 (- (cil-pc cpu) cb))) (how 0) (i 0))
      (declare (type (unsigned-byte 32) m cb off i) (type (unsigned-byte 16) f ap lp d) (type (unsigned-byte 8) how))
      (loop
        (setq how (if (= d 0) +how-call+ (wrap 8 (frame-word f +frame-how+))))
        (setq i (cil-match-clause cpu m cb ap lp off how
                                  (if (= d 0) 0 (wrap 32 (frame-word f +frame-lo+)))
                                  (if (= d 0) 0 (wrap 32 (frame-word f +frame-hi+)))))
        (setf (cil-hit-depth cpu) d
              (cil-hit-clause cpu) i)
        (when (/= i +no-clause+) (return-from cil-search 1))
        (when (or (raised-p) (/= (cil-halt cpu) +halt-run+) (= d 0) (/= how +how-call+))
          (return-from cil-search 0))
        ;; the caller, at the call: its return address is the instruction after it
        (let ((link f))
          (declare (type (unsigned-byte 16) link))
          (setq m (wrap 32 (frame-word link +frame-mth+))
                cb (wrap 32 (frame-word link +frame-cb+))
                ap (wrap 16 (frame-word link +frame-ap+))
                lp (wrap 16 (frame-word link +frame-lp+))
                f (wrap 16 (frame-word link +frame-fp+))
                off (wrap 32 (- (frame-word link +frame-pc+) cb 1))
                d (wrap 16 (- d 1))))))))

(defun cil-run-finallys (cpu off target limit faults)
  "in the current frame, run the finally handlers (and with FAULTS 1 the fault handlers) of the blocks that cover
OFF and not TARGET, of the clauses before LIMIT -> 1, or 0 when an exception left one of them or the machine stopped"
  (declare (type cil cpu) (type (unsigned-byte 32) off target limit) (type (unsigned-byte 8) faults))
  (with-isa (cil)
    (let* ((m (cil-mth cpu)) (n (if (= m 0) 0 (mem 32 (+ m +mth-n-eh+)))) (i 0) (f (reg fp)) (d (cil-depth cpu))
           (how (if (= d 0) +how-call+ (wrap 8 (frame-word f +frame-how+))))
           (lo (if (= d 0) 0 (wrap 32 (frame-word f +frame-lo+))))
           (hi (if (= d 0) 0 (wrap 32 (frame-word f +frame-hi+)))))
      (declare (type (unsigned-byte 32) m n i lo hi) (type (unsigned-byte 16) f d) (type (unsigned-byte 8) how))
      (set-reg sp (cil-eval-base cpu))
      (loop
        (when (or (>= i n) (>= i limit)) (return-from cil-run-finallys 1))
        (let ((flags (clause-word m i +ehc-flags+)))
          (declare (type (unsigned-byte 32) flags))
          (when (and (or (= flags +eh-finally+) (and (= flags +eh-fault+) (= faults 1)))
                     (= (cil-covers-p cpu m i off how lo hi) 1)
                     (= (cil-covers-p cpu m i target how lo hi) 0))
            (let ((start (clause-word m i +ehc-handler+)))
              (declare (type (unsigned-byte 32) start))
              (when (= (cil-run-handler cpu m (cil-cb cpu) (reg ap) (reg lp)
                                        start (wrap 32 (+ start (clause-word m i +ehc-handler-len+))) +how-finally+)
                       0)
                (return-from cil-run-finallys 0)))))
        (setq i (+ i 1))))))

(defun cil-drop-frame (cpu)
  "the current frame ends by an exception; PC is then in its caller's call -> 1, or 0 after a raise"
  (declare (type cil cpu))
  (with-isa (cil)
    (when (and (flag-p (mem 32 (+ (cil-mth cpu) +mth-flags+)) +mthf-synchronized+)
               (< (wrap 8 (frame-word (reg fp) +frame-how+)) +how-filter+))
      (cil-synchronize-frame cpu 0))
    (cond ((raised-p) 0)
          (t (cil-unlink-frame cpu)
             (setf (cil-pc cpu) (wrap 32 (- (cil-npc cpu) 1)))
             1))))

(defun cil-unwind (cpu depth limit)
  "the second pass: run the handlers of the frames above DEPTH, dropping those frames, and of the clauses before
LIMIT in the frame at DEPTH -> 1, or 0 when an exception left one of them: the current frame is then the one whose
handler it was, and PC is in that handler"
  (declare (type cil cpu) (type (unsigned-byte 16) depth) (type (unsigned-byte 32) limit))
  (with-isa (cil)
    (loop
      (let ((here (b2i (= (cil-depth cpu) depth))) (off (wrap 32 (- (cil-pc cpu) (cil-cb cpu)))))
        (declare (type (unsigned-byte 8) here) (type (unsigned-byte 32) off))
        (when (= (cil-run-finallys cpu off #xFFFFFFFF (if (= here 1) limit +no-clause+) 1) 0)
          (return-from cil-unwind 0))
        (when (= here 1) (return-from cil-unwind 1))
        (when (= (cil-drop-frame cpu) 0) (return-from cil-unwind 0))))))

(defun cil-enter-catch (cpu i)
  "the current frame goes on in the handler of its clause I, the exception alone on its evaluation stack"
  (declare (type cil cpu) (type (unsigned-byte 32) i))
  (with-isa (cil)
    (let ((n (wrap 16 (+ (reg fp) +frame-link-words+ i))))
      (declare (type (unsigned-byte 16) n))
      (set-reg sp (cil-eval-base cpu))
      (push-typed (cil-exo cpu) +k-ref+)
      (set-reg slot n (cil-exo cpu))               ; for rethrow
      (set-reg kind n +k-ref+)
      (setf (cil-exo cpu) 0
            (cil-pc cpu) (wrap 32 (+ (cil-cb cpu) (clause-word (cil-mth cpu) i +ehc-handler+)))
            (cil-npc cpu) (cil-pc cpu))))
  nil)

(defun cil-stop-code-p (code)
  "1 for a code that is this description's refusal and no exception of the program"
  (declare (type (unsigned-byte 8) code))
  (b2i (or (= code +exc-unresolved+) (= code +exc-refused+))))

(defun cil-frame-link (cpu depth)
  "the slot of the link of the frame at DEPTH, which is not 0"
  (declare (type cil cpu) (type (unsigned-byte 16) depth))
  (with-isa (cil)
    (let ((f (reg fp)) (d (cil-depth cpu)))
      (declare (type (unsigned-byte 16) f d))
      (loop
        (when (<= d depth) (return f))
        (setq f (wrap 16 (frame-word f +frame-fp+))
              d (- d 1))))))

(defun cil-outermost-p (cpu depth)
  "1 when no managed frame is outside the one at DEPTH: it is the first, or CIL-INVOKE made it from none"
  (declare (type cil cpu) (type (unsigned-byte 16) depth))
  (with-isa (cil)
    (if (= depth 0)
        1
        (let ((f (cil-frame-link cpu depth)))
          (declare (type (unsigned-byte 16) f))
          (b2i (and (= depth 1) (= (frame-word f +frame-how+) +how-invoke+) (= (frame-word f +frame-mth+) 0)))))))

(defun cil-dispatch (cpu)
  "the instruction at PC raised. Where a managed handler takes the exception, PC is in it and CIL-EXC is 0. Else
CIL-EXC stays: +EXC-THROWN+ at the boundary of a CIL-INVOKE or a handler, whose frame is gone; a trap's own code
when the library has no exception object for it; a refusal's"
  (declare (type cil cpu))
  (with-isa (cil)
    (let ((code (cil-exc cpu)))
      (declare (type (unsigned-byte 8) code))
      (setf (cil-pfx cpu) 0
            (cil-ctype cpu) 0)
      (when (= (cil-stop-code-p code) 1) (return-from cil-dispatch nil))
      (when (/= code +exc-thrown+)
        (setf (cil-exc cpu) 0)
        (let ((obj (cil-throw-kind cpu code)))
          (declare (type (unsigned-byte 64) obj))
          (when (= obj 0)
            (when (= (cil-exc cpu) 0) (setf (cil-exc cpu) code))
            (return-from cil-dispatch nil))
          (setf (cil-exo cpu) obj
                (cil-xarg cpu) (wrap 32 obj))))
      (loop
        (setf (cil-exc cpu) 0)
        (let ((found (cil-search cpu)) (d 0) (i 0))
          (declare (type (unsigned-byte 8) found) (type (unsigned-byte 16) d) (type (unsigned-byte 32) i))
          (when (or (raised-p) (/= (cil-halt cpu) +halt-run+)) (return-from cil-dispatch nil))
          (setq d (cil-hit-depth cpu)
                i (cil-hit-clause cpu))
          ;; no managed frame is left to ask: before anything unwinds, as the system's own unhandled case is
          (when (and (= found 0)
                     (= (cil-outermost-p cpu d) 1))
            (cil-unhandled cpu (cil-exo cpu))
            (when (or (raised-p) (/= (cil-halt cpu) +halt-run+)) (return-from cil-dispatch nil))
            (when (= d 0)
              (setf (cil-halt cpu) +halt-uncaught+)
              (raise :thrown)
              (return-from cil-dispatch nil)))
          (cond ((= (cil-unwind cpu d i) 1)
                 (when (= found 1)
                   (cil-enter-catch cpu i)
                   (return-from cil-dispatch nil))
                 ;; the boundary's frame goes too. A handler's PC stays, for the search goes on from there
                 (let ((pc (cil-pc cpu)) (how (wrap 8 (frame-word (reg fp) +frame-how+))))
                   (declare (type (unsigned-byte 32) pc) (type (unsigned-byte 8) how))
                   (when (= (cil-drop-frame cpu) 0) (return-from cil-dispatch nil))
                   (when (>= how +how-filter+) (setf (cil-pc cpu) pc)))
                 (raise :thrown)
                 (return-from cil-dispatch nil))
                ((/= (cil-exc cpu) +exc-thrown+) (return-from cil-dispatch nil)))))))
  nil)

;;; ---- the instructions ---------------------------------------------------------------------------------

(defun cil-throw (cpu ref)
  "make the object REF the pending exception, as the instruction throw does (III.4.31); the step that runs when the
caller returns looks for its handler"
  (declare (type cil cpu) (type (unsigned-byte 64) ref))
  (with-isa (cil)
    (if (= ref 0)
        (raise :null-ref)
        (progn
          (setf (cil-exo cpu) ref)
          (raise :thrown :address (wrap 32 ref)))))
  nil)

(defun cil-do-throw (cpu)
  (declare (type cil cpu))
  (with-isa (cil) (cil-throw cpu (stack-u64 -1)))
  nil)

(defun cil-do-rethrow (cpu)
  "III.4.24: the exception of the innermost catch handler around the instruction"
  (declare (type cil cpu))
  (with-isa (cil)
    (let* ((m (cil-mth cpu)) (n (mem 32 (+ m +mth-n-eh+))) (off (wrap 32 (- (cil-pc cpu) (cil-cb cpu)))) (i 0))
      (declare (type (unsigned-byte 32) m n off i))
      (loop
        (when (>= i n) (raise :illegal) (return))
        (let ((flags (clause-word m i +ehc-flags+)) (from (clause-word m i +ehc-handler+)))
          (declare (type (unsigned-byte 32) flags from))
          (when (and (<= flags +eh-filter+) (>= off from) (< (- off from) (clause-word m i +ehc-handler-len+)))
            (cil-throw cpu (reg slot (wrap 16 (+ (reg fp) +frame-link-words+ i))))
            (return)))
        (setq i (+ i 1)))))
  nil)

(defun cil-do-leave (cpu target)
  "III.3.46: empties the evaluation stack, runs the finally handlers on the way, goes on at TARGET"
  (declare (type cil cpu) (type (unsigned-byte 32) target))
  (with-isa (cil)
    (let ((cb (cil-cb cpu)))
      (declare (type (unsigned-byte 32) cb))
      (when (= (cil-run-finallys cpu (wrap 32 (- (cil-pc cpu) cb)) (wrap 32 (- target cb)) +no-clause+ 0) 1)
        (branch-to target))))
  nil)

(defun cil-end-handler (cpu how)
  (declare (type cil cpu) (type (unsigned-byte 8) how))
  (with-isa (cil)
    (if (and (/= (cil-depth cpu) 0) (= (wrap 8 (frame-word (reg fp) +frame-how+)) how))
        (cil-unlink-frame cpu)
        (raise :illegal)))
  nil)

(defun cil-do-endfinally (cpu)
  (declare (type cil cpu))
  (cil-end-handler cpu +how-finally+)
  nil)

(defun cil-do-endfilter (cpu)
  "III.3.34: 1 takes the exception, 0 lets the search go on"
  (declare (type cil cpu))
  (with-isa (cil) (setf (cil-verdict cpu) (wrap 32 (stack-u64 -1))))
  (cil-end-handler cpu +how-filter+)
  nil)
