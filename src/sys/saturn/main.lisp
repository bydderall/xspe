;;;; main.lisp - Saturn as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.saturn.main
  (:use :cl :core :lib :isa.sh :sys.saturn :run))

(in-package :sys.saturn.main)

(declaim (type u64 *opt-hash* *opt-load*)
         (type u32 *opt-bios*))
(defparameter *opt-hash* 0)
(defparameter *opt-load* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: a Saturn disc (.cue, .chd, .iso), raw SH-2 binary (.bin) or big-endian SH-2 ELF32 (.elf)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:number "--load" *opt-load* "ADDR" "load/entry address in decimal for raw binaries (default 0: 06004000h)")
  (:path "--bios" *opt-bios* "PATH" "optional 512 KiB Saturn Boot ROM for LLE boot"))

(define-state :packages (:sys.saturn))

(defun machine-deterministic-p ()
  "T when Saturn runs completely on the main thread (--deterministic, no host threads, or 1-thread host)."
  (or (= *opt-deterministic* 1)
      (not (build-has :threads-host))
      (= (sched:sched-conc-units-default-p) 0)))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (build-case (:threads-host
               (sched:sched-conc-set-deterministic (if (= *opt-deterministic* 1) 1 0))
               (sched:sched-host-set (if (machine-deterministic-p) 0 1))))
  nil)

(defun virtual-usec () (saturn-clock-usec))
(defun machine-size () (saturn-size))
(defun machine-title-id ()
  "the 10-byte Saturn IP.BIN product number (06002020h..06002029h) when a disc booted"
  (and (= sys.saturn::*sat-image-kind* 3)
       (title-bytes (+ sys.saturn::+wramh-base+ #x2020) 10)))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec)
  :loaded ((saturn-units-sync) (apply-options) (saturn-units-start)))

(defun machine-before-save ()
  (saturn-units-sync)
  nil)

(defun machine-before-load ()
  (saturn-units-sync)
  nil)

(defun machine-peek (address)
  (declare (type u32 address))
  (sat-peek32 address))

(defun machine-boot ()
  (apply-options)
  (saturn-reset)
  (when (/= *opt-load* 0) (setq *sat-load-addr* (wrap 32 *opt-load*)))
  (when (/= *opt-bios* arg-none)
    (let ((br (saturn-load-bios *opt-bios*)))
      (when (/= br 0) (return-from machine-boot br))))
  (let ((r (saturn-load-file *opt-image*)))
    (when (= r 0)
      (saturn-boot)
      (saturn-units-start))
    r))

(defun machine-open ()
  (present:present-video-mode *screen-w* *screen-h* 4 3)
  0)

(define-machine-frame saturn-run-frame *saturn-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (saturn-units-sync)
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (sh-pc *msh2*) 8)
       " ssh2 " (udec *ssh2-on*))
  nil)

(defmacro saturn-rec-summary ()
  (let* ((p (find-package :rec))
         (f (and p (find-symbol "REC-SUMMARY" p))))
    (when (and f (fboundp f))
      (let ((top (find-symbol "REC-SAY-INTERP-TOP10" p)))
        `(when (= *opt-interp* 0)
           (,(find-symbol "REC-SUMMARY" p))
           ,@(when (and top (fboundp top))
               `((when (>= *fmt-verbose* 1) (,top)))))))))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (saturn-units-sync)
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", vdp1 " (udec *vdp1-cmds-run*) ", dma " (udec *scu-dma-count*)
         ", cdb " (udec *cdb-cmds-run*) ", bios " (udec *bios-calls*)
         ", m68k " (udec *m68k-insns*) ", pc " (hex (sh-pc *msh2*) 8))
    (say-run-times virtual real-us *frames* *insns*)
    (saturn-rec-summary))
  nil)

(define-machine-entry)
