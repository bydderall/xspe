;;;; a57ctx.lisp - rec-a57-block must compute link ctx after rec-a57-lookup (#6639 M3)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(defconstant +org+ #x40000000)
(defvar *cpu* (make-a64))

(defun init-a57-cpu (el pc)
  (declare (type u8 el) (type u64 pc))
  (dotimes (i 32) (setf (aref (a64-x *cpu*) i) 0))
  (setf (a64-pc *cpu*) pc
        (a64-npc *cpu*) pc
        (a64-exc *cpu*) 0
        (a64-wait *cpu*) 0
        (isa.a64::a64-pstate *cpu*) (ash el 2)
        (a64-link-ctx *cpu*) 0)
  nil)

(defun test-reset-during-lookup ()
  (rec-reset)
  ;; Put a simple NOP + B . at +org+ (direct RAM)
  (wmem-write 32 +org+ #xD503201F)       ; nop
  (wmem-write 32 (+ +org+ 4) #x14000000) ; b .
  ;; Allocate space 1 (EL1) and space 2 (EL0) so *rec-a57-ctx-next* becomes 3
  (init-a57-cpu 1 +org+)
  (let ((c1 (rec-a57-link-ctx *cpu* 0)))
    (declare (type u64 c1))
    (init-a57-cpu 0 +org+)
    (let ((c2 (rec-a57-link-ctx *cpu* 0)))
      (declare (type u64 c2))
      (unless (and (= (ash c1 -40) 1) (= (ash c2 -40) 2) (= *rec-a57-ctx-next* 3))
        (format t "FAIL setup c1=~D c2=~D next=~D~%" (ash c1 -40) (ash c2 -40) *rec-a57-ctx-next*)
        (return-from test-reset-during-lookup 1))))
  ;; Force rec-room inside rec-a57-lookup to trigger rec-reset
  (setq *rec-held* +rec-held-max+)
  (let ((resets-before *rec-resets*))
    (declare (type u32 resets-before))
    (init-a57-cpu 0 +org+)
    (rec-a57-block *cpu* #xFFFFFFFFFFFFFFFF 1)
    (unless (> *rec-resets* resets-before)
      (format t "FAIL expected rec-reset during rec-a57-lookup~%")
      (return-from test-reset-during-lookup 1))
    ;; After rec-reset, rec-a57-block must have computed a fresh post-reset ctx (< *rec-a57-ctx-next*)
    (let* ((got-ctx (a64-link-ctx *cpu*))
           (got-id (wrap 32 (ash got-ctx -40)))
           (next *rec-a57-ctx-next*))
      (declare (type u64 got-ctx) (type u32 got-id next))
      (unless (and (> got-id 0) (< got-id next))
        (format t "FAIL stale link-ctx id=~D after rec-reset (ctx-next=~D)~%" got-id next)
        (return-from test-reset-during-lookup 1))
      (format t "a57ctx: reset-during-lookup OK (ctx-id=~D ctx-next=~D)~%" got-id next)
      0)))

(defun test-ctx-overflow-before-lookup ()
  (rec-reset)
  (wmem-write 32 +org+ #xD503201F)       ; nop
  (wmem-write 32 (+ +org+ 4) #x14000000) ; b .
  ;; Prime the block at EL1, then force context-epoch exhaustion (#x7FFFE) on a new EL0 space
  (init-a57-cpu 1 +org+)
  (rec-a57-block *cpu* #xFFFFFFFFFFFFFFFF 1)
  (setq *rec-a57-ctx-next* #x7FFFE)
  (let ((gen-before *rec-gen*))
    (declare (type u32 gen-before))
    (init-a57-cpu 0 +org+)
    (let ((ran (rec-a57-block *cpu* #xFFFFFFFFFFFFFFFF 1)))
      (declare (type u32 ran))
      (unless (and (> *rec-gen* gen-before) (= ran 1))
        (format t "FAIL ctx-overflow gen=~D->~D ran=~D~%" gen-before *rec-gen* ran)
        (return-from test-ctx-overflow-before-lookup 1))
      (let* ((got-id (wrap 32 (ash (a64-link-ctx *cpu*) -40)))
             (next *rec-a57-ctx-next*)
             (ready *rec-a57-pages-ready*)
             (held *rec-held*))
        (declare (type u32 got-id next held) (type u8 ready))
        (unless (and (= got-id 1) (= next 2) (= ready 1) (> held 0))
          (format t "FAIL ctx-overflow ctx-id=~D ctx-next=~D pages-ready=~D held=~D~%" got-id next ready held)
          (return-from test-ctx-overflow-before-lookup 1))
        (format t "a57ctx: ctx-overflow-before-lookup OK (ctx-id=~D ctx-next=~D ran=~D)~%" got-id next ran)
        0))))

(define-entry main "main" ()
  (host-wmem-reserve 32)
  (let ((r1 (test-reset-during-lookup))
        (r2 (test-ctx-overflow-before-lookup)))
    (declare (type u32 r1 r2))
    (if (and (= r1 0) (= r2 0)) 0 1)))
