;;;; loop.lisp - Nintendo 3DS LLE dual-CPU + DSP step/run loop and sys.ctr entry hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(defconstant +lle-cpi+ 64)

(defun lle-take-events ()
  "after instructions: the GPU's interrupts to the GIC, and the exceptions raised entered"
  (lle-poll-gpu-irq)
  (when (/= (arm-exc *arm11-0*) 0)
    (when (= (arm-take-exception *arm11-0*) 0)
      (setq *lle-fault* 1 *lle-stop* 1)))
  (when (and (= *arm11-1-awake* 1) (/= (arm-exc *arm11-1*) 0))
    (when (= (arm-take-exception *arm11-1*) 0)
      (setq *lle-fault* 1 *lle-stop* 1)))
  (when (/= (arm-exc *arm9*) 0)
    (when (= (arm-take-exception-of arm946e *arm9*) 0)
      (setq *lle-fault* 1 *lle-stop* 1)))
  nil)

(defun lle-others-step ()
  "after one instruction of the first core: the second core's, the ARM9's at 1:2, the timers and the Teak DSP"
  (setq *lle-insns* (+ *lle-insns* 1)
        *cpu-insns* *lle-insns*
        *lle-ticks* (+ *lle-ticks* +lle-cpi+)
        *ticks* *lle-ticks*)
  (when (= *arm11-1-awake* 1)
    (setq *bus-master* 1)
    (arm-step *arm11-1*)
    (lle-priv-timer-tick +lle-cpi+))
  (when (= (logand *lle-insns* 1) 0)
    (setq *bus-master* 2)
    (arm-step-of arm946e *arm9*)
    (setq *lle-arm9-insns* (+ *lle-arm9-insns* 1))
    (lle-timer9-tick (* 2 +lle-cpi+)))
  (setq *bus-master* 0)
  (lle-priv-timer-tick +lle-cpi+)
  (dsp-step-tick 1)
  nil)

(defun lle-step ()
  "Run one ARM11 instruction step, paired ARM9 at 1:2 ratio, timers, and Teak DSP."
  (setq *bus-master* 0)
  (arm-step *arm11-0*)
  (lle-others-step)
  (lle-take-events)
  nil)

;;; ---- recompiled blocks of the ARM11 ----------------------------------------------------------------------------
;;; The first core runs blocks (DEFINE-CPU-SYSTEM-BLOCKS below) while nobody else runs an instruction: the ARM9 and the second
;;; core sleep (WFI) or are off. Then only the timers and the DSP go on, and each comes out as after single steps:
;;;
;;;   LLE-QUIET-INSNS      how many instructions may run before a timer acts (the last of them the one after which it
;;;                        does) or the frame ends: blocks run within them, and LLE-PASS lets their time pass at once
;;;   LLE-DEVICE-TOUCHED   an access of a device in a block: the time of the instructions before it passes first, and
;;;                        the block ends behind it, as the device may wake a core, raise an interrupt or start a
;;;                        timer. What follows that one instruction is a single step's (LLE-BLOCK-END)
;;;   LLE-BLOCK-LEFT-P     after an interpreted instruction: must the block end there? A store in it reached code, it
;;;                        wrote CP15, sleeps, or lets in an interrupt that waits
;;;
;;; One thing comes later than by single steps: while the DSP runs, its steps follow those of the block, so an interrupt
;;; it raises waits up to +LLE-DSP-LATE+ of the ARM11's instructions. The two have no common clock on the console
;;; either.

(defconstant +lle-dsp-late+ 64)

(defmacro asleep-p (cpu) "CPU waits for an interrupt, and none has come"
  `(and (= (arm-halted ,cpu) 1) (= (arm-irq-line ,cpu) 0) (= (arm-fiq-line ,cpu) 0)))

(defmacro ceil-div (a b) `(floor (+ ,a ,b -1) ,b))

(defmacro steps-to (need sub per)
  "the steps of PER cycles until SUB reaches NEED: at least 1, as a timer looks only when its next step comes, also
   where a program made the prescaler of a running one smaller and SUB is past NEED"
  `(let ((need ,need) (sub ,sub))
     (declare (type u64 need sub))
     (if (<= need sub) 1 (ceil-div (- need sub) ,per))))

(defun lle-timer11-due (ctl cnt sub isr line)
  "the instructions after which a private timer or a watchdog of these registers acts; all ones: never. One that ran
   out, whose interrupt nobody took back and that loads no new count (bit 1) nor resets (bit 3), only says so again:
   nothing new where its LINE to the GIC is high or it drives none (bit 2)"
  (declare (type u32 ctl cnt sub isr line))
  (if (or (not (logbitp 0 ctl))
          (and (= isr 1) (= cnt 0) (= (logand ctl #b1010) 0) (or (= line 1) (not (logbitp 2 ctl)))))
      #xFFFFFFFF
      (min #xFFFFFFFF (steps-to (* (+ (the u64 cnt) 1) (+ 1 (ldb (byte 8 8) ctl))) sub +lle-cpi+))))

(defmacro gic-line-p (core id) "the level of CORE's private line ID"
  `(aref (dev.irq.gic::gic-line *gic*) (dev.irq.gic::gic-slot ,core ,id)))

(defun lle-timer9-due ()
  "the ARM11's instructions after which one of the ARM9's timers overflows (one that counts another's follows it)"
  (let ((n #xFFFFFFFF))
    (declare (type u32 n))
    (dotimes (i 4)
      (let ((cnt (aref *tm9-cnt* i)))
        (declare (type u16 cnt))
        (when (and (logbitp 7 cnt) (or (= i 0) (not (logbitp 2 cnt))))
          ;; a tick of theirs each second instruction
          (let ((k (steps-to (* (- #x10000 (aref *tm9-val* i)) (tm9-prescaler (logand cnt 3))) (aref *tm9-sub* i)
                             (* 2 +lle-cpi+))))
            (declare (type u32 k))
            (setq n (min n (- (* 2 k) (wrap 32 (logand *lle-insns* 1)))))))))
    n))

(defun lle-quiet-insns (until)
  "how many instructions the first core may run at once before the clock reaches UNTIL or a timer acts"
  (declare (type u64 until))
  (let ((n (if (> until *lle-ticks*) (min #xFFFFFF (ceil-div (- until *lle-ticks*) +lle-cpi+)) 0)))
    (declare (type u32 n))
    (dotimes (c (if (= *arm11-1-awake* 1) 2 1))
      (setq n (min n
                   (lle-timer11-due (aref *priv-ctl* c) (aref *priv-cnt* c) (aref *priv-sub* c) (aref *priv-isr* c)
                                    (gic-line-p c 29))
                   (lle-timer11-due (aref *wdt-ctl* c) (aref *wdt-cnt* c) (aref *wdt-sub* c) (aref *wdt-isr* c)
                                    (gic-line-p c 30)))))
    (setq n (min n (lle-timer9-due)))
    (if (and (not (logbitp 0 *dsp-pcfg*)) (= (ceva-stop *dsp*) 0)) (min n +lle-dsp-late+) n)))

(defun lle-pass (n)
  "the time of N instructions of the first core, which ran within LLE-QUIET-INSNS"
  (declare (type u32 n))
  (when (= n 0) (return-from lle-pass nil))     ; a timer looks at its count at a step, and there was none
  (let ((k (wrap 32 (- (ash (+ *lle-insns* n) -1) (ash *lle-insns* -1)))))
    (declare (type u32 k))
    (setq *lle-insns* (+ *lle-insns* n)
          *cpu-insns* *lle-insns*
          *lle-ticks* (+ *lle-ticks* (* (the u64 n) +lle-cpi+))
          *ticks* *lle-ticks*)
    (when (= *arm11-1-awake* 1)
      (setq *bus-master* 1)
      (lle-priv-timer-tick (* n +lle-cpi+))
      (setq *bus-master* 0))
    (when (> k 0)
      (setq *lle-arm9-insns* (+ *lle-arm9-insns* k))
      (lle-timer9-tick (* k 2 +lle-cpi+)))
    (lle-priv-timer-tick (* n +lle-cpi+))
    (dotimes (i n) (dsp-step-tick 1)))
  nil)

(defun lle-device-touched ()
  (when (and (/= *lle-block-bytes* 0) (= *lle-block-touched* 0))
    (setq *lle-leave* 1 *lle-block-touched* 1)
    (lle-pass (floor (wrap 32 (- (arm-pc *arm11-0*) *lle-block-pc*)) *lle-block-bytes*)))
  nil)

(defun lle-block-begin ()
  "a block of the first core's runs from its pc"
  (setq *lle-leave* 0 *lle-block-touched* 0
        *lle-block-pc* (arm-pc *arm11-0*)
        *lle-block-bytes* (if (logbitp 5 (arm-cpsr *arm11-0*)) 2 4))
  nil)

(defun lle-block-end (ran)
  "the block ran RAN instructions: their time passes"
  (declare (type u32 ran))
  (setq *lle-block-bytes* 0)
  (if (= *lle-block-touched* 1) (lle-others-step) (lle-pass ran))
  nil)

(defun lle-block-left-p (cpu)
  (declare (type arm cpu))
  (or (= *lle-leave* 1) (/= *code-stored* 0) (/= (arm-halted cpu) 0)
      (with-isa (isa.a32::a32) (interrupt-p))))

(defun lle-blocks-run-p ()
  "may the first core run a block?"
  (and (= (arm-halted *arm11-0*) 0) (let ((cpu *arm11-0*)) (with-isa (isa.a32::a32) (not (interrupt-p)))) (asleep-p *arm9*)
       (or (= *arm11-1-awake* 0) (asleep-p *arm11-1*))))

;; the page a block's code is read from (src/rec/a32.lisp, LLE-CODE-READ): the pc's, translated once for the block,
;; which ends where the page does
(declaim (type u32 *lle-code-at*))
(defparameter *lle-code-at* 0)
(define-run-variables *lle-code-at*)

(defun lle-code-page (va)
  "the page of code at VA, counted from the first a block may be of; all ones where VA is of no such page"
  (declare (type u32 va))
  (let ((pa (lle-va->pa11 va)))
    (declare (type s64 pa))
    (if (and (>= pa #x1FF80000) (< pa (if (logbitp 2 *cfg11-socinfo*) #x30000000 #x28000000)))
        (progn (setq *lle-code-at* (wrap 32 (logand pa #xFFFFF000)))
               (wrap 32 (ash (- pa #x1FF80000) -12)))
        #xFFFFFFFF)))

(defun lle-code-read (bits va)
  "BITS (16 or 32) of a block's code at VA, in the page LLE-CODE-PAGE found; its line then holds code"
  (declare (type u32 bits va))
  (let ((p (logior *lle-code-at* (logand va #xFFF))))
    (declare (type u32 p))
    (code-mark p)
    (if (= bits 16) (mem-read 16 p :le) (mem-read 32 p :le))))

;; the first core's blocks until the clock reaches a time or something else has to happen
(define-cpu-system-blocks arm lle-arm11-blocks :cpu *arm11-0* :first (setq *bus-master* 0))

(defun lle-run (until)
  "Step LLE until *LLE-TICKS* reaches UNTIL (0: next vblank); -> +CPU-GO+, +CPU-STOP+, or 1."
  (declare (type u64 until))
  (let ((target (if (= until 0) *lle-next-vblank* until)))
    (declare (type u64 target))
    (loop while (and (< *lle-ticks* target) (= *lle-stop* 0))
          do (if (= (lle-arm11-blocks (min target *lle-next-vblank*)) 0)
                 (lle-step)
                 (lle-take-events))
             (when (>= *lle-ticks* *lle-next-vblank*)
               (setq *lle-frames* (+ *lle-frames* 1)
                     *vblanks* *lle-frames*
                     *lle-next-vblank* (+ *lle-next-vblank* +frame-ticks+))
               (pdc-on-vblank)
               (ctr-gpu-vblank)))
    (cond
      ((= *lle-fault* 1) 1)
      ((= *lle-stop* 1) +cpu-stop+)
      (t +cpu-go+))))

(defun lle-boot (img n b9 b9n b11 b11n)
  "Initialize 3DS LLE hardware, load optional boot9/boot11, and load FIRM IMAGE."
  (declare (type u32 img n b9 b9n b11 b11n))
  (lle-reset)
  (when (> b9n 0)
    (when (< (lle-load-file b9 b9n +boot9+ #x10000) 0)
      (return-from lle-boot fmt-e-io)))
  (when (> b11n 0)
    (when (< (lle-load-file b11 b11n +boot11+ #x10000) 0)
      (return-from lle-boot fmt-e-io)))
  (if (> n 0)
      (let* ((stage #x27000000)
             (bytes (lle-load-file img n stage #x01000000)))
        (declare (type u32 stage) (type s64 bytes))
        (if (or (<= bytes 0) (= (lle-load-firm-mem stage (wrap 32 bytes)) 0))
            fmt-e-io
            0))
      (progn
        (when (or (> b9n 0) (> b11n 0))
          (lle-coldboot-reset))
        0)))

(setq *lle-active* 1)

(defun sys.ctr::ctr-lle-boot (img n b9 b9n b11 b11n)
  (declare (type u32 img n b9 b9n b11 b11n))
  (lle-boot img n b9 b9n b11 b11n))

(defun sys.ctr::ctr-lle-load-nand (path len)
  (declare (type u32 path len))
  (if (or (= len 0) (>= (tmio-load-nand-file path len) 0)) 0 fmt-e-io))

(defun sys.ctr::ctr-lle-load-sd (path len)
  (declare (type u32 path len))
  (if (or (= len 0) (>= (tmio-load-sd-file path len) 0)) 0 fmt-e-io))

(defun sys.ctr::ctr-lle-load-otp (path len)
  (declare (type u32 path len))
  (if (or (= len 0) (>= (lle-load-file path len +otp+ #x100) 0)) 0 fmt-e-io))

(defun sys.ctr::ctr-lle-run (until)
  (declare (type u64 until) (ignorable until))
  (lle-run 0))

(defun sys.ctr::ctr-lle-peek (address)
  (declare (type u32 address))
  (lle-read32 0 address))

(defun sys.ctr::ctr-lle-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "lle: insns11 " (udec *lle-insns*)
       " insns9 " (udec *lle-arm9-insns*)
       " dsp " (udec *lle-dsp-insns*)
       " frames " (udec *lle-frames*)
       " real " (udec (floor real-us 1000)) " ms")
  nil)
