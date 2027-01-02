;;;; main.lisp - Xbox 360 LLE executable kit: 6-thread Xenon CPU, Southbridge, Xenos GPU and 1BL/ELF boot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.x360.hw.main
  (:use :cl :core :lib :isa.ppc :sys.x360.hw :run))

(in-package :sys.x360.hw.main)

(declaim (type u32 *frames* *opt-rev*)
         (type u64 *next-frame* *opt-hash*))
(defparameter *frames*     0)
(defparameter *next-frame* 0)
(defparameter *opt-hash*   0)
(defparameter *opt-rev*    0)

(define-machine-options "IMAGE: optional big-endian PPC64 ELF64 or flat binary (e.g. XeLL / Linux); or use --1bl"
  (:path   "--1bl"        sys.x360.hw:*opt-1bl*   "FILE" "32 KiB 1BL Boot ROM dump (cold reset at PA 0x20000000100)")
  (:path   "--nand"       sys.x360.hw:*opt-nand*  "FILE" "NAND flash dump (16/64/256/512 MiB raw or stripped) for SFCX")
  (:path   "--fuses"      sys.x360.hw:*opt-fuses* "FILE" "eFuses (96-byte raw, 16-byte CPU key or text fuseset dump)")
  (:path   "--elf"        sys.x360.hw:*opt-elf*   "FILE" "boot-direct PPC64 ELF64 or flat binary placed in GDDR3 RAM")
  (:path   "--hdd"        sys.x360.hw:*opt-hdd*   "FILE" "SATA HDD disk image (0xEA001300)")
  (:path   "--odd"        sys.x360.hw:*opt-odd*   "FILE" "SATA ODD optical disc ISO image (0xEA001200)")
  (:number "--rev"        *opt-rev*               "N"    "select subscribed x360hw revision index (0 = first, default 0)")
  (:number "--frame-hash" *opt-hash*              "N"    "print a hash of the Xenos display picture every N frames (default 0)"))

(defun machine-image-optional-p () t)
(defun machine-options-check () 0)

(define-state :packages (:sys.x360.hw) :variables (*frames* *next-frame* *state-version*)
  :except (sys.x360.hw::*pc-now* sys.x360.hw::*now* sys.x360.hw::*slice-i*
           sys.x360.hw::*wmem-reserved*
           sys.x360.hw::*nand-fd* sys.x360.hw::*nand-stage-buf*
           sys.x360.hw::*sata-fds* sys.x360.hw::*sata-stage*
           sys.x360.hw::*smc-uart-stage*
           sys.x360.hw::*opt-1bl* sys.x360.hw::*opt-nand* sys.x360.hw::*opt-fuses*
           sys.x360.hw::*opt-hdd* sys.x360.hw::*opt-odd* sys.x360.hw::*opt-elf*
           sys.x360.hw::*boot-stage*))
(define-state-version 1) ; 1: dev.usb.core:usb-dev kind, port and per-endpoint halt fields

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (hw-rev-select (wrap 8 *opt-rev*))
  nil)

(defun machine-size () (xgpu-size))

(defun machine-open ()
  (present:present-video-mode *xgpu-fb-w* *xgpu-fb-h* 16 9)
  0)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (floor *ticks* (floor +cpu-hz+ 1000000))
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (wrap 32 (phys-read address 4)))

(defun present-xgpu-fb ()
  (when (= *xgpu-fb-enabled* 1)
    (let ((w *xgpu-fb-w*)
          (h *xgpu-fb-h*))
      (declare (type u32 w h))
      (when (and (> w 0) (> h 0) (<= w 1920) (<= h 1080)
                 (= (present:present-picture w h) 1))
        (dotimes (y h)
          (let ((row (* y w)))
            (declare (type u32 row))
            (dotimes (x w)
              (present:present-picture-put (+ row x) (bswap 32 (logior (ash (xgpu-pixel x y) 8) #xFF))))))
        (present:present-show))))
  (when (and (> *opt-hash* 0) (= (mod *frames* *opt-hash*) 0))
    (let ((sz (xgpu-size)))
      (declare (type u32 sz))
      (say 0 "frame " (udec *frames*) " size " (udec (logand sz #xFFFF)) "x" (udec (ash sz -16))
           " hash " (hex (xgpu-frame-hash) 16))))
  nil)

(defun machine-boot ()
  (apply-options)
  (stage-reset)
  (let ((r (boot-system *opt-image*)))
    (declare (type s32 r))
    (unless (= r 0) (return-from machine-boot r)))
  (setq *frames* 0 *next-frame* sys.x360.hw::+frame-ticks+)
  (say-boot)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run *next-frame*)))
    (declare (type u32 r))
    (when (= r +cpu-go+)
      (setq *frames* (+ *frames* 1)
            *next-frame* (+ *next-frame* sys.x360.hw::+frame-ticks+))
      (present-xgpu-fb))
    (cond
      ((= r +cpu-exit+) +run-exit+)
      ((= r +cpu-stop+) +run-fault+)
      (t +run-go+))))

(defun machine-exit-status ()
  (wrap 32 *exit-code*))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " rev " (udec (hw-rev-board-id)))
  (say-cpu))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (smc-uart-flush)
  (when (>= *fmt-verbose* 2) (say-cpu))
  (say-sec)
  (say-iic)
  (say-pci)
  (say-smc)
  (say-sfcx)
  (say-sata)
  (say-usb)
  (say-enet)
  (say-audio)
  (say-xgpu)
  (say-unassigned)
  (say 1 "run: exceptions " (udec *faults*) ", interrupts " (udec *intrs*))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", virtual "
       (udec (floor *ticks* (floor +cpu-hz+ 1000))) " ms, real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
