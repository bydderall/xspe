;;;; loop.lisp - Dreamcast reset, HLE boot and deterministic SH-4 run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

(defun dreamcast-reset ()
  "Reset all Dreamcast state variables and sub-systems."
  (dc-units-reset)
  (setq *now* 0)
  (setq *insns* 0)
  (setq *frames* 0)
  (setq *dc-stop* 0)
  (setq *frame-done* 0)
  (setq *unmapped* 0)
  (setq *ta-writes* 0)
  (setq *ta-poly-count* 0)
  (setq *scif-bytes* 0)
  (setq *code-ndirty* 0)
  (setq *code-overflow* 0)
  (dotimes (i 4194304) (setf (aref *code-lines* i) 0))
  (sched-reset)
  (sh4io-reset)
  (holly-reset)
  (pvr-reset)
  (aica-reset)
  (maple-reset)
  (gdrom-reset)
  (flash-reset)
  (bios-reset)
  nil)

(defun dreamcast-boot ()
  "Start the SH-4 CPU: cold reset at 0xA0000000 in LLE or when a real Boot ROM is loaded, else HLE handoff."
  (build-case
    (:lle
     (isa.sh::sh4-reset *cpu*))
    (t
     (if (> *bios-size* 0)
         (progn
           (isa.sh::sh4-start *cpu* #xA0000000 0)
           (setf (sh-vbr *cpu*) 0))
         (let ((sp (if (/= *cdisc-open* 0) #x8C00F400 #x8CFFFF00)))
           (declare (type u32 sp))
           (isa.sh::sh4-start *cpu* *entry* sp)
           (setf (sh-vbr *cpu*) (if (/= *cdisc-open* 0) #x8C00F400 #x8C000000))
           (bios-install-hle)))))
  nil)

(declaim (type (simple-array u32 (32)) *dc-pc-ring*)
         (type u32 *dc-pc-idx*))
(defparameter *dc-pc-ring* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *dc-pc-idx* 0)

(defun dreamcast-step (cpu cpi)
  "Execute one SH-4 instruction and advance simulation time."
  (declare (type sh cpu) (type u32 cpi))
  (setf (aref *dc-pc-ring* (logand *dc-pc-idx* 31)) (sh-pc cpu))
  (setq *dc-pc-idx* (wrap 32 (+ *dc-pc-idx* 1)))
  (build-case
    (:lle nil)
    (t
     (when (= *bios-size* 0)
       (let ((pa (logand (sh-pc cpu) #x1FFFFFFF)))
         (declare (type u32 pa))
         (when (and (>= pa +bios-stub-sysinfo+) (<= pa +bios-stub-system+) (= (logand pa #xF) 0))
           (dc-bios-syscall cpu pa))))))
  (isa.sh::sh4-step cpu)
  (setq *insns* (wrap 64 (+ *insns* 1)))
  (setq *now* (+ *now* cpi))
  (when (= (sh-stop cpu) 1)
    (when (> *next-event* *now*)
      (setq *now* *next-event*)))
  (when (>= *now* *next-event*)
    (run-events))
  nil)

;; no block runs while addresses are translated (MMUCR.AT)
(define-cpu-slice sh dreamcast-step-block :isa sh4 :insns *insns*
  :clock (:one dreamcast-step :each cpi :now *now* :next-event *next-event* :events run-events :limit *insn-limit*)
  :pending ((logbitp 0 (sh-mmucr cpu))))

(defun dreamcast-run ()
  "Run the Dreamcast until frame end, CPU stop, or instruction limit."
  (let ((cpu *cpu*)
        (cpi *cpi*))
    (declare (type sh cpu) (type u32 cpi))
    (run-until-frame-end (*dc-stop* *frame-done* *insns* *insn-limit* *frames* *frame-limit*)
      (sh-step-or-fault cpu (dreamcast-step-block cpu cpi) *dc-stop*))))
