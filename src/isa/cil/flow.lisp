;;;; flow.lisp - .NET CIL branches, switch, calls, exceptions and prefixes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defmacro jump (off) `(branch-to (pc-rel ,off)))

;;; A branch's offset is from the next instruction, in 8 bits (.s) or 32 (ECMA-335 III.3.5 to 18)
(defmacro defbranch (name (&rest operands) &optional test)
  "the branches NAME and NAME.s on TEST, a form or the name of a condition (arith.lisp)"
  (flet ((body (width w)
           (let ((go `(jump (sext ,width offset))))
             (if test `(when ,(if (keywordp test) (cil-condition test w) test) ,go) go))))
    `(progn
       ,@(loop for (suffix width) in '((".S" 8) ("" 32))
               collect `(defcil ,(intern (concatenate 'string (symbol-name name) suffix) :isa.cil) ,operands
                          ,@(when (keywordp test) `((:i4 ,(body width 32)) (:r ,(body width :f))))
                          ,(body width 64))))))

(defbranch br ())
(defbranch brfalse (v) (= v 0))
(defbranch brtrue (v) (/= v 0))
(defbranch beq (a b) :eq)
(defbranch bge (a b) :ge)
(defbranch bgt (a b) :gt)
(defbranch ble (a b) :le)
(defbranch blt (a b) :lt)
(defbranch bne.un (a b) :ne.un)
(defbranch bge.un (a b) :ge.un)
(defbranch bgt.un (a b) :gt.un)
(defbranch ble.un (a b) :le.un)
(defbranch blt.un (a b) :lt.un)

;;; Multi-way switch: switch <u32 N> <i32 rel_0> ... <i32 rel_{N-1}>
(defcil switch (idx)
  (let* ((p (+ (insn-pc) 1))
         (n (mem 32 p))
         (u (wrap 32 idx)))
    (when (< u n)
      (branch-to (wrap 32 (+ (cil-npc cpu) (sext 32 (mem 32 (+ p 4 (* 4 u))))))))))

;;; ---- calls --------------------------------------------------------------------------------------
;;; The frames are frame.lisp's; what these instructions do with a method record is call.lisp's. Each runs its
;;; callee's frame in the same loop, so that a guest's recursion is none of the host's.

(defcil call ()      (:raw) (cil-do-call cpu tok))
(defcil callvirt ()  (:raw) (cil-do-callvirt cpu tok))
(defcil calli ()     (:raw) (cil-do-calli cpu tok))
(defcil jmp ()       (:raw) (cil-do-jmp cpu tok))
(defcil newobj ()    (:raw) (cil-do-newobj cpu tok))
(defcil ldftn ()     (:raw) (cil-do-ldftn cpu tok))
(defcil ldvirtftn () (:raw) (cil-do-ldvirtftn cpu tok))
(defcil ret ()       (:raw) (cil-do-ret cpu))

;;; ---- exceptions (III.3.30, 31, 46, III.4.24, III.4.31; the search is frame.lisp's) --------------

(defcil throw ()      (:raw) (cil-do-throw cpu))
(defcil rethrow ()    (:raw) (cil-do-rethrow cpu))
(defcil leave ()      (:raw) (cil-do-leave cpu (wrap 32 (pc-rel (sext 32 offset)))))
(defcil leave.s ()    (:raw) (cil-do-leave cpu (wrap 32 (pc-rel (sext 8 offset)))))
(defcil endfinally () (:raw) (cil-do-endfinally cpu))
(defcil endfilter ()  (:raw) (cil-do-endfilter cpu))

;;; ---- prefixes (III.2) ---------------------------------------------------------------------------
;;; A prefix is an instruction that leaves its mark for the next one; CIL-FINISH takes the marks away. Two have no
;;; effect: unaligned., because every access here may be at any address, and no., because the checks that it lets an
;;; implementation leave out (III.2.2) are all made.

(defcil unaligned. ()   nil)
(defcil no. ()          nil)
(defcil volatile. ()
  (order-accesses :ll :ls :ss :sl)
  (setf (cil-pfx cpu) (logior (cil-pfx cpu) +pfx-volatile+)))
(defcil tail. ()        (setf (cil-pfx cpu) (logior (cil-pfx cpu) +pfx-tail+)))
(defcil readonly. ()    (setf (cil-pfx cpu) (logior (cil-pfx cpu) +pfx-readonly+)))
(defcil constrained. () (:raw) (cil-do-constrained cpu tok))
