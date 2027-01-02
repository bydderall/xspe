;;;; units.lisp - N64 RDP and AI :STREAM units planned by CORE:CONCPLAN alongside windowed RSP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares two :STREAM units for the N64 alongside the windowed :ISA RSP unit (rspunit.lisp):
;;;;   1. N64-RDP (:role :compute): asynchronous RDP software command-stream rasterization (16384-word
;;;;      64-bit DOD ring, 256-word staging/worker batch + bulk batch body), active when CPU software
;;;;      RDP rasterization runs ((RDP-PAIR *RDP*) = 0; paired GPU presenters Voodoo2 and rdpcard keep
;;;;      drawing on the presenter/main thread). Main-thread shadow command framing applies SYNC_FULL
;;;;      deterministically without stalling the worker, and exact sync barriers drain before VI scanout,
;;;;      DP interrupt acknowledgement, DPC reads/flushes, LLE hidden-bit/ebus accesses, MI repeat writes,
;;;;      RSP window dispatch, reset, save/load, and summary.
;;;;   2. N64-AI (:role :io-wait): asynchronous AI DMA stereo s16be -> host-rate linear resampling and
;;;;      audio output delivery, snapshotting each queued RDRAM buffer into a bounded 32-slot DOD pool
;;;;      (32 > :items 16 + :batch 4 max in-flight) so guest RDRAM overwrites never race with the worker.
;;;;
;;;; CORE:CONCPLAN derives worker assignment and thread count from host topology and runtime self-timing
;;;; (zero hardcoded thread counts, :work-ns literals, or *-apart* toggles); 1-thread, CTIL_ONE_THREAD,
;;;; non-:threads-host, and --deterministic runs fold all units inline automatically.

(in-package :sys.n64)

;; Snapshot pool for N64-AI: 32 slots (> :items 16 + :batch 4 = 20 max in-flight) x 4096 stereo frames (16 KiB/slot).
(defconstant +n64-ai-slots+ 32)
(defconstant +n64-ai-max-frames+ 4096)

;; Main-thread-only dirty flags, shadow RDP framing, LLE counter baseline, worker guard, and AI snapshot pool.
;; All runtime-only (excluded from save states via DEFINE-RUN-VARIABLES so state version 3 layout stays intact).
(declaim (type u8 *n64-rdp-async-dirty* *n64-ai-async-dirty* *n64-rdp-in-worker* *rdp-lle-pending* *ai-out*
               *ai-count-silent* *rdp-sh-cycle* *dp-sync-pending*)
         (type u32 *rdp-sh-len* *rdp-sh-need* *rdp-sh-op* *n64-ai-slot*)
         (type u64 *rdp-lle-cmds0* *rdp-lle-pix0* *rdp-lle-tmem0* *ai-samples*
               *rdp-sh-w0* *rdp-sh-w1* *rdp-sh-w2* *rdp-sh-w3* *rdp-busy-until*)
         (type s32 *ai-last-l* *ai-last-r*)
         (type (simple-array u32 (131072)) *n64-ai-buf*))
(defparameter *n64-rdp-async-dirty* 0)
(defparameter *n64-ai-async-dirty* 0)
(defparameter *n64-rdp-in-worker* 0)
(define-tls *n64-rdp-in-worker*)
(defparameter *rdp-lle-pending* 0)
(defparameter *ai-out* 0)
(defparameter *ai-count-silent* 0)
(defparameter *rdp-sh-cycle* 0)
(defparameter *dp-sync-pending* 0)
(defparameter *rdp-sh-len* 0)
(defparameter *rdp-sh-need* 0)
(defparameter *rdp-sh-op* 0)
(defparameter *rdp-sh-w0* 0)
(defparameter *rdp-sh-w1* 0)
(defparameter *rdp-sh-w2* 0)
(defparameter *rdp-sh-w3* 0)
(defparameter *rdp-busy-until* 0)
(defparameter *rdp-lle-cmds0* 0)
(defparameter *rdp-lle-pix0* 0)
(defparameter *rdp-lle-tmem0* 0)
(defparameter *n64-ai-slot* 0)
(defparameter *ai-samples* 0)
(defparameter *ai-last-l* 0)
(defparameter *ai-last-r* 0)
(defparameter *n64-ai-buf* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0))
(define-run-variables *n64-rdp-async-dirty* *n64-ai-async-dirty* *n64-rdp-in-worker* *rdp-lle-pending* *ai-out*
                      *ai-count-silent* *rdp-sh-cycle* *dp-sync-pending* *rdp-sh-len* *rdp-sh-need* *rdp-sh-op*
                      *rdp-sh-w0* *rdp-sh-w1* *rdp-sh-w2* *rdp-sh-w3* *rdp-busy-until*
                      *rdp-lle-cmds0* *rdp-lle-pix0* *rdp-lle-tmem0* *n64-ai-slot* *ai-samples* *ai-last-l* *ai-last-r*
                      *n64-ai-buf*)

(declaim (notinline n64-rdp-step n64-rdp-step-batch n64-ai-step n64-rdp-lle-finish
                    n64-units-start n64-units-sync n64-units-reset))

(defunit n64-rdp
  :body n64-rdp-step :batch-body n64-rdp-step-batch :items 16384 :batch 256 :arity 1
  :apart (= (isa.rdp::rdp-pair *rdp*) 0)
  :role :compute :switches 1
  :reads (rdram dmem) :writes (rdram) :pass-op :gfx-raster :pass-item :pixel
  :syncs ((rdp-vblank :wait-ns 15000 :late-weight 3)
          (rdp-dpc    :wait-ns 15000 :late-weight 2)))

(defunit n64-ai
  :body n64-ai-step :items 16 :batch 4 :arity 3
  :role :io-wait :switches 1
  :reads (rdram) :writes (pcm)
  :syncs ((ai-reset :wait-ns 10000 :late-weight 2)
          (ai-audio :wait-ns 12000 :late-weight 2)))

(sched:define-unit-stream n64-rdp)
(sched:define-unit-stream n64-ai)

(defun n64-rdp-lle-finish ()
  "Apply deferred LLE DPC_PIPEBUSY / DPC_TMEM counter deltas after N64-RDP drains (redefined in dp.lisp)."
  nil)

(defun n64-rdp-sync-all ()
  "Drain all staged and in-flight N64-RDP command words (zero lock cost when idle)."
  (when (/= *n64-rdp-async-dirty* 0)
    (n64-rdp-sync)
    (setq *n64-rdp-async-dirty* 0)
    (n64-rdp-lle-finish))
  nil)

(defun n64-ai-sync-all ()
  "Drain all queued and in-flight N64-AI audio resampling work (zero lock cost when idle)."
  (when (/= *n64-ai-async-dirty* 0)
    (n64-ai-sync)
    (setq *n64-ai-async-dirty* 0))
  nil)
