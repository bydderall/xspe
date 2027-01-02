;;;; main.lisp - ARM Virt / SBSA Reference kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.arm.main
  (:use :cl :core :lib :sys.virt.arm :run))

(in-package :sys.virt.arm.main)

(defconstant +slice+ 100000)

(declaim (type u64 *opt-ram* *opt-model-idx* *slices*)
         (type u32 *opt-bios* *opt-pflash1* *opt-drive* *opt-net-forward*))
(defparameter *opt-ram* 128)
(defparameter *opt-model-idx* 0)
(defparameter *opt-bios* arg-none)
(defparameter *opt-pflash1* arg-none)
(defparameter *opt-drive* arg-none)
(defparameter *opt-net-forward* arg-none)
(defparameter *slices* 0)

(define-machine-options "IMAGE: ELF64/ELF32, ARM64 Linux Image, or raw firmware blob (optional with --bios)"
  (:path "--bios" *opt-bios* "FILE" "pflash0 firmware image (UEFI/AAVMF or bare-metal ROM)")
  (:path "--pflash1" *opt-pflash1* "FILE" "pflash1 variable store image")
  (:path "--drive" *opt-drive* "FILE" "raw block image for VirtIO-blk / SBSA AHCI")
  (:path "--net-forward" *opt-net-forward* "SPEC" "forward tcp:HOSTPORT:PORT on 127.0.0.1 to the console")
  (:number "--ram" *opt-ram* "MIB" "guest RAM size in MiB (default 128)" :range (16 1024))
  (:number "--model" *opt-model-idx* "IDX" "active machine revision index when multiple revisions are subscribed" :range (0 15)))

(define-state :packages (:sys.virt.arm :sys.virt.arm.main :dev.bus.pci :dev.bus.virtio :dev.storage.blk)
              :variables (*state-version*))
;; 1: xhci devices; 2: xhci er-full, psc-pending, monotonic wake counters, and usb-dev speed
(defconstant virt-arm-state-version 2)

(defun machine-image-optional-p () t)

(defun machine-before-save () (dev.storage.blk:blk-state-note) (setq *state-version* virt-arm-state-version) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) (lan-before-load) (setq *state-version* 0) nil)
(defun machine-state-check (r)
  (declare (type (signed-byte 32) r))
  (dev.storage.blk:blk-state-check (state-version-check r virt-arm-state-version)))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index virt_arm (wrap 8 *opt-model-idx*))
  nil)

(define-machine-counters :frames *slices* :insns *insns* :clock (floor *cycles* +arm-cycles-per-us+)
                         :loaded ((apply-options) (lan-loaded)))

(defun machine-peek (address)
  (declare (type u32 address))
  (arm-virt-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 39)
  (setq *ram-size* (ash *opt-ram* 20))
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-bios* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (arm-virt-load-pflash 0 p (wrap 32 n)) fmt-e-io))
        (when (= r fmt-ok) (setq *entry* 0 *start-el* 3))))
    (when (and (= r fmt-ok) (/= *opt-pflash1* arg-none))
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-pflash1* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (arm-virt-load-pflash 1 p (wrap 32 n)) fmt-e-io))))
    (when (and (= r fmt-ok) (/= *opt-drive* arg-none))
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-drive* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (arm-virt-attach-disk p (wrap 32 n)) fmt-e-io))))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (arm-virt-load-image p (wrap 32 n)) fmt-e-io))))
    (when (and (= r fmt-ok) (/= *opt-net-forward* arg-none))
      (let* ((p (stage-alloc 128)) (n (host-arg *opt-net-forward* p 120)))
        (declare (type u32 p) (type s32 n))
        (let ((fw (if (> n 0) (vnet-parse-forward p (wrap 32 n)) 0)))
          (declare (type u32 fw))
          (if (= fw 0)
              (progn (say 0 "virt-arm: invalid --net-forward (expected tcp:HOSTPORT:PORT)")
                     (setq r fmt-e-format))
              (lan-forward-add (ash fw -16) (logand fw #xFFFF))))))
    (when (= r fmt-ok)
      (arm-virt-boot)
      (say 1 "virt-arm: booted at pc " (hex *entry* 16) " ram " (udec *opt-ram*) " MiB"))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *slices* (+ *slices* 1))
  (let ((st (arm-virt-run-slice +slice+)))
    (declare (type u8 st))
    (cond ((= st +stop-none+) +run-go+)
          ((= st +stop-exit+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () *exit-status*)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " pc " (hex (arm-virt-pc) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "virt-arm: insns " (udec *insns*) " pc " (hex (arm-virt-pc) 16))
  nil)

(define-machine-entry)
