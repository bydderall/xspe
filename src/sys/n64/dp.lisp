;;;; dp.lisp - the RDP's command registers (DPC); its span registers (DPS) passed on; a command list handed to the RDP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [AETHER64] src/rdp/rdp.c, its register interface ([N64BREW]
;;;; "Reality Display Processor/Interface"). At 0410_0000h:
;;;;
;;;;   00h DPC_START     the list's start (sets START_VALID; while that is
;;;;                     set a second write is ignored)
;;;;   04h DPC_END       the list's end; writing it starts the RDP: CURRENT
;;;;                     goes to START if START_VALID was set
;;;;   08h DPC_CURRENT   where the RDP reads
;;;;   0Ch DPC_STATUS    read: XBUS (0), FREEZE (1), FLUSH (2), START_GCLK
;;;;                     (3), TMEM busy (4), PIPE_BUSY (5), CMD busy (6),
;;;;                     CBUF_READY (7), DMA busy (8), END_VALID (9),
;;;;                     START_VALID (10); written: clear/set bits for XBUS,
;;;;                     FREEZE, FLUSH, and clears of TMEM, PIPEBUSY,
;;;;                     BUFBUSY and the clock
;;;;   10h DPC_CLOCK     the RCP's clock (2/3 of PClock) in 24 bits, from
;;;;                     its last clear
;;;;   14h DPC_BUFBUSY, 18h DPC_PIPEBUSY, 1Ch DPC_TMEM
;;;;
;;;; The RDP (src/isa/rdp, the contract in README.md) reads the list from
;;;; RDRAM, or from DMEM with XBUS, as soon as END is written (not while
;;;; FREEZE is set; unfreezing resumes), and runs it to the end: it always
;;;; looks idle. CURRENT only moves forward: an END below it (Ocarina of
;;;; Time writes 0) leaves the RDP nothing to do. Writing END starts the
;;;; pipeline's clock: PIPE_BUSY and START_GCLK stay set until a SYNC_FULL,
;;;; which also raises the DP interrupt (RDP-SYNC-FULL).
;;;;
;;;; The span registers at 0420_0000h (DPS_TBIST, TEST_MODE, BUFTEST_ADDR,
;;;; BUFTEST_DATA: the rasterizer's own buffer, for test programs) go to the
;;;; RDP (rdp-span-read, rdp-span-write), which does not describe them: it
;;;; refuses them, reads 0, and counts and names the gap ('rdp: ...').
;;;;
;;;; The graphics HLE's check (the n64-gfx-check switch, src/sys/n64/gfx):
;;;; while *DP-CAPTURE* is 1 or 2, a list goes to the capture buffer of
;;;; that number instead of the RDP (DP-CAPTURE, which also moves CURRENT
;;;; to END: the RDP looks done with it).
;;;;
;;;; LLE only: simultaneous set+clear cancel-out on DPC_STATUS XBUS/FREEZE/
;;;; FLUSH, END_VALID/DMA_BUSY/CMD_BUSY while frozen, FLUSH pipeline drain
;;;; and gating, and 24-bit DPC_BUFBUSY/DPC_PIPEBUSY/DPC_TMEM counters.

(in-package :sys.n64)

(defconstant dpc-xbus #x1)
(defconstant dpc-freeze #x2)
(defconstant dpc-flush #x4)
(defconstant dpc-start-gclk #x8)
(defconstant dpc-tmem-busy #x10)
(defconstant dpc-pipe-busy #x20)
(defconstant dpc-cmd-busy #x40)
(defconstant dpc-cbuf-ready #x80)
(defconstant dpc-dma-busy #x100)
(defconstant dpc-end-valid #x200)
(defconstant dpc-start-valid #x400)

;; the CPU has them at 0410_0000h, the RSP by number (MFC0, MTC0 of 8 to 15)
(defdevice dpc :size #x20)
(defdevreg dpc start #x00 :access :ro
  :write ((when (= 0 (devfield dpc status start-valid)) (setf (devreg dpc start) (logand v #x00FFFFF8)))
          (set-devfield dpc status start-valid 1)))
(defdevreg dpc end #x04 :keep #x00FFFFF8
  :write ((when (= 1 (devfield dpc status start-valid))
            (setf (devreg dpc current) (devreg dpc start))
            (set-devfield dpc status start-valid 0))
          (setf (devreg dpc status) (logior (devreg dpc status) dpc-pipe-busy dpc-start-gclk))
          ;; LLE: while FREEZE or FLUSH holds the command list, mark END_VALID/DMA_BUSY/CMD_BUSY
          ;; ([N64BREW] "Reality Display Processor/Interface"; no game inspects them while frozen)
          (build-case
            (:hle nil)
            (t (when (and (/= (logand *dpc-status* (logior dpc-freeze dpc-flush)) 0)
                          (< *dpc-current* *dpc-end*))
                 (setq *dpc-status* (logior *dpc-status* dpc-end-valid dpc-dma-busy dpc-cmd-busy)))))
          (dp-process)))
(defdevreg dpc current #x08 :access :ro)
;; LLE: simultaneous clear+set pairs on XBUS/FREEZE/FLUSH preserve the previous state, and setting
;; FLUSH flushes the RDP pipeline ([N64BREW] "Reality Display Processor/Interface")
(build-case
  (:hle
   (defdevreg dpc status #x0C :reset dpc-cbuf-ready
     :fields ((xbus 0 1 :clear-set 0) (freeze 1 1 :clear-set 2) (flush 2 1 :clear-set 4) (start-gclk 3 1 :ro) (tmem-busy 4 1 :ro)
              (pipe-busy 5 1 :ro) (command-busy 6 1 :ro) (cbuf-ready 7 1 :ro) (dma-busy 8 1 :ro) (end-valid 9 1 :ro) (start-valid 10 1 :ro)
              (clear-tmem 6 1 :act ((n64-rdp-sync-all) (setf (devreg dpc tmem) 0)))
              (clear-pipebusy 7 1 :act ((n64-rdp-sync-all) (setf (devreg dpc pipebusy) 0)))
              (clear-bufbusy 8 1 :act ((n64-rdp-sync-all) (setf (devreg dpc bufbusy) 0)))
              (clear-clock 9 1 :act ((setq *dpc-clock-zero* (rcp-cycles)))))
     :write ((when (logbitp 2 v) (dp-process)))))                    ; unfreezing resumes a list
  (t
   (defdevreg dpc status #x0C :reset dpc-cbuf-ready
     :fields ((xbus 0 1 :clear-set 0 :keep) (freeze 1 1 :clear-set 2 :keep) (flush 2 1 :clear-set 4 :keep)
              (start-gclk 3 1 :ro) (tmem-busy 4 1 :ro) (pipe-busy 5 1 :ro) (command-busy 6 1 :ro) (cbuf-ready 7 1 :ro)
              (dma-busy 8 1 :ro) (end-valid 9 1 :ro) (start-valid 10 1 :ro)
              (clear-tmem 6 1 :act ((n64-rdp-sync-all) (setf (devreg dpc tmem) 0)))
              (clear-pipebusy 7 1 :act ((n64-rdp-sync-all) (setf (devreg dpc pipebusy) 0)))
              (clear-bufbusy 8 1 :act ((n64-rdp-sync-all) (setf (devreg dpc bufbusy) 0)))
              (clear-clock 9 1 :act ((setq *dpc-clock-zero* (rcp-cycles)))))
     :write ((when (and (logbitp 5 v) (not (logbitp 4 v)))
               (n64-rdp-sync-all)
               (rdp-flush *rdp*)
               (setq *dpc-status* (logand *dpc-status* (lognot (logior dpc-end-valid dpc-dma-busy dpc-cmd-busy)))))
             (when (or (and (logbitp 2 v) (not (logbitp 3 v)))
                       (and (logbitp 4 v) (not (logbitp 5 v))))
               (dp-process))))))
(defdevreg dpc clock #x10 :access :ro :read (logand (- (rcp-cycles) *dpc-clock-zero*) #xFFFFFF) :moves t)
(defdevreg dpc bufbusy #x14 :access :ro)
(defdevreg dpc pipebusy #x18 :access :ro)
(defdevreg dpc tmem #x1C :access :ro)
(define-device-access dpc)

(declaim (type u64 *dpc-clock-zero*))
(defparameter *dpc-clock-zero* 0)

(defun dp-reset ()
  (n64-rdp-sync-all)
  (sched-cancel ev-dp-sync)
  (dpc-registers-reset)
  (setq *dpc-clock-zero* 0 *rdp-sh-len* 0 *rdp-sh-need* 0 *rdp-sh-op* 0
        *rdp-sh-cycle* 0 *rdp-sh-w0* 0 *rdp-sh-w1* 0 *rdp-sh-w2* 0 *rdp-sh-w3* 0
        *rdp-busy-until* 0 *dp-sync-pending* 0 *rdp-lle-pending* 0)
  nil)

(defun n64-rdp-lle-finish ()
  "Apply deferred LLE DPC_PIPEBUSY / DPC_TMEM counter deltas after N64-RDP drains."
  (build-case
    (:hle nil)
    (t (when (/= *rdp-lle-pending* 0)
         (let ((dcmds (wrap 32 (- (rdp-commands *rdp*) *rdp-lle-cmds0*)))
               (dpix (wrap 32 (- (rdp-pixels *rdp*) *rdp-lle-pix0*)))
               (dtmem (wrap 32 (- (rdp-tmem-loads *rdp*) *rdp-lle-tmem0*))))
           (declare (type u32 dcmds dpix dtmem))
           (setf (devreg dpc pipebusy) (logand (+ (devreg dpc pipebusy) dpix dcmds) #xFFFFFF)
                 (devreg dpc tmem) (logand (+ (devreg dpc tmem) dtmem) #xFFFFFF))
           (setq *rdp-lle-pending* 0)))))
  nil)

(defun dp-apply-sync-full ()
  "everything drawn: the pipeline idle, the DP interrupt"
  ;; LLE: clear TMEM/CMD/DMA busy and END_VALID along with PIPE_BUSY/START_GCLK, keeping CBUF_READY set
  (build-case
    (:hle (setq *dpc-status* (logand *dpc-status* (lognot (logior dpc-pipe-busy dpc-start-gclk)))))
    (t (setq *dpc-status* (logior (logand *dpc-status*
                                          (lognot (logior dpc-pipe-busy dpc-start-gclk dpc-tmem-busy
                                                          dpc-cmd-busy dpc-dma-busy dpc-end-valid)))
                                  dpc-cbuf-ready))))
  (mi-raise +mi-dp+)
  nil)

;; the RDP's SYNC_FULL (src/isa/rdp declares it notinline; this is the machine's)
(defun rdp-sync-full ()
  "inline path SYNC_FULL hook; suppressed in N64-RDP worker threads (TLS *N64-RDP-IN-WORKER*)"
  (when (= *n64-rdp-in-worker* 0)
    (dp-apply-sync-full))
  nil)

(defun n64-rdp-exec-word (w)
  "Feed one 64-bit RDP command word W into *RDP*."
  (declare (type u64 w))
  (let* ((rdp *rdp*)
         (n (isa.rdp::rdp-cmd-len rdp)))
    (declare (type u32 n))
    (setf (aref (isa.rdp::rdp-cmd rdp) n) w
          (isa.rdp::rdp-cmd-len rdp) (1+ n))
    (when (>= (isa.rdp::rdp-cmd-len rdp) (isa.rdp::rdp-words (aref (isa.rdp::rdp-cmd rdp) 0)))
      (isa.rdp::rdp-run rdp)
      (setf (isa.rdp::rdp-cmd-len rdp) 0)))
  nil)

(defun n64-rdp-step (w)
  "N64-RDP :STREAM unit single-item body: execute one 64-bit RDP command word."
  (declare (type u64 w))
  (setq *n64-rdp-in-worker* 1)
  (n64-rdp-exec-word w)
  (setq *n64-rdp-in-worker* 0)
  nil)

(defun n64-rdp-step-batch (n a0)
  "N64-RDP :STREAM unit batch body: execute N contiguous 64-bit RDP command words."
  (declare (type u32 n) (type (simple-array u64 (256)) a0))
  (setq *n64-rdp-in-worker* 1)
  (dotimes (i n)
    (n64-rdp-exec-word (aref a0 i)))
  (setq *n64-rdp-in-worker* 0)
  nil)

;; Machine-described RDP timing: the RCP runs at 62.5 MHz = 2/3 of VR4300 PClock (93.75 MHz),
;; so 1 RCP cycle = 3/2 PClocks. Command fetch consumes 1 RCP cycle per 64-bit word; rasterization
;; throughput is 1 px/cycle (1-cycle mode), 2 cycles/px (2-cycle mode), and 4 px/cycle (copy/fill),
;; with 64-bit TMEM loads at 4 texels/cycle ([N64BREW], src/isa/rdp/exec.lisp).
(defconstant +rdp-rcp-num+ 3)
(defconstant +rdp-rcp-den+ 2)

(defun dp-rcp-to-pclock (rcp)
  "Convert RCP cycles (62.5 MHz) to VR4300 PClock cycles (93.75 MHz), minimum 1."
  (declare (type u64 rcp))
  (max 1 (floor (* rcp +rdp-rcp-num+) +rdp-rcp-den+)))

(defun dp-pixels-to-rcp (pixels cycle)
  "RCP cycles for PIXELS in SET_OTHER_MODES cycle mode CYCLE (0: 1-cyc, 1: 2-cyc, 2/3: copy/fill)."
  (declare (type u64 pixels) (type u8 cycle))
  (cond ((= cycle 0) pixels)
        ((= cycle 1) (* pixels 2))
        (t (ash (+ pixels 3) -2))))

(defun dp-rect-pixels (w0)
  "Pixel area of a Fill/Texture Rectangle command word W0 (10.2 fixed-point xl,yl,xh,yh)."
  (declare (type u64 w0))
  (let ((xl (ldb (byte 12 44) w0)) (yl (ldb (byte 12 32) w0))
        (xh (ldb (byte 12 12) w0)) (yh (ldb (byte 12 0) w0)))
    (declare (type u32 xl yl xh yh))
    (if (and (>= xl xh) (>= yl yh))
        (let ((w (+ 1 (- (ash xl -2) (ash xh -2))))
              (h (+ 1 (- (ash yl -2) (ash yh -2)))))
          (declare (type u32 w h))
          (* (the u64 w) h))
        0)))

(defun dp-load-pixels (w0)
  "Texel count of a Load Tile / Load TLUT command word W0 (10.2 fixed-point sl,tl,sh,th)."
  (declare (type u64 w0))
  (let ((sl (ash (ldb (byte 12 44) w0) -2)) (tl (ash (ldb (byte 12 32) w0) -2))
        (sh (ash (ldb (byte 12 12) w0) -2)) (th (ash (ldb (byte 12 0) w0) -2)))
    (declare (type u32 sl tl sh th))
    (if (and (>= sh sl) (>= th tl))
        (* (the u64 (+ 1 (- sh sl))) (+ 1 (- th tl)))
        0)))

(defun dp-tri-pixels (w0 w1 w2 w3)
  "Approximate pixel area of a Triangle command from edge words W0..W3."
  (declare (type u64 w0 w1 w2 w3))
  (let* ((yl (sext 14 (ldb (byte 14 32) w0)))
         (ym (sext 14 (ldb (byte 14 16) w0)))
         (yh (sext 14 (ldb (byte 14 0) w0)))
         (h (if (> yl yh) (min 1024 (ash (- yl yh) -2)) 0)))
    (declare (type s64 yl ym yh h))
    (if (= h 0)
        0
        (let* ((dy (if (> ym yh) (min 1024 (ash (- ym yh) -2)) 0))
               (xl (ash (sext 28 (ldb (byte 32 32) w1)) -16))
               (xh (ash (sext 28 (ldb (byte 32 32) w2)) -16))
               (xm (ash (sext 28 (ldb (byte 32 32) w3)) -16))
               (dxh (ash (sext 30 w2) -16))
               (dxm (ash (sext 30 w3) -16))
               (xhm (+ xh (* dxh dy)))
               (xmm (+ xm (* dxm dy)))
               (d1 (- xh xm)) (d2 (- xhm xmm)) (d3 (- xhm xl))
               (w1a (if (>= d1 0) d1 (- d1)))
               (w2a (if (>= d2 0) d2 (- d2)))
               (w3a (if (>= d3 0) d3 (- d3)))
               (w (min 1024 (max w1a (max w2a w3a)))))
          (declare (type s64 dy xl xh xm dxh dxm xhm xmm d1 d2 d3 w1a w2a w3a w))
          (ash (* (the u64 w) (the u64 h)) -1)))))

(defun dp-cmd-rcp-cycles (op words w0 w1 w2 w3)
  "Machine-described RCP cycle cost of RDP command OP (WORDS 64-bit words, first four W0..W3)."
  (declare (type u32 op words) (type u64 w0 w1 w2 w3))
  (cond ((= op #x2F)
         (setq *rdp-sh-cycle* (wrap 8 (ldb (byte 2 52) w0)))
         1)
        ((= op #x36)
         (+ 1 (dp-pixels-to-rcp (dp-rect-pixels w0) *rdp-sh-cycle*)))
        ((or (= op #x24) (= op #x25))
         (+ 2 (dp-pixels-to-rcp (dp-rect-pixels w0) *rdp-sh-cycle*)))
        ((and (>= op #x08) (<= op #x0F))
         (+ (the u64 words) (dp-pixels-to-rcp (dp-tri-pixels w0 w1 w2 w3) *rdp-sh-cycle*)))
        ((or (= op #x30) (= op #x34))
         (+ 1 (ash (+ (dp-load-pixels w0) 3) -2)))
        ((= op #x33)
         (let ((sl (ldb (byte 12 44) w0)) (sh (ldb (byte 12 12) w0)))
           (declare (type u32 sl sh))
           (+ 1 (if (>= sh sl) (ash (+ (the u64 (+ 1 (- sh sl))) 3) -2) 0))))
        (t (the u64 words))))

(defun dp-schedule-sync-full ()
  "Schedule EV-DP-SYNC at the machine-described RDP completion PClock timestamp."
  (let ((target (max *rdp-busy-until* (+ *now* 1))))
    (declare (type u64 target))
    (setq *dp-sync-pending* 1)
    (sched-at ev-dp-sync target))
  nil)

(defun dp-sync-full-event ()
  "EV-DP-SYNC handler: RDP pipeline finished at its scheduled completion time."
  (setq *dp-sync-pending* 0)
  (dp-apply-sync-full)
  nil)

(defun dp-sync-shadow ()
  "Sync main-thread shadow command framing and cycle mode from *RDP* after an inline run."
  (let ((n (isa.rdp::rdp-cmd-len *rdp*)))
    (declare (type u32 n))
    (setq *rdp-sh-cycle* (wrap 8 (ldb (byte 2 52) (isa.rdp::rdp-other-modes *rdp*))))
    (if (= n 0)
        (setq *rdp-sh-len* 0 *rdp-sh-need* 0 *rdp-sh-op* 0
              *rdp-sh-w0* 0 *rdp-sh-w1* 0 *rdp-sh-w2* 0 *rdp-sh-w3* 0)
        (let ((w0 (aref (isa.rdp::rdp-cmd *rdp*) 0)))
          (declare (type u64 w0))
          (setq *rdp-sh-len* n
                *rdp-sh-need* (isa.rdp::rdp-words w0)
                *rdp-sh-op* (wrap 32 (ldb (byte 6 56) w0))
                *rdp-sh-w0* w0
                *rdp-sh-w1* (if (> n 1) (aref (isa.rdp::rdp-cmd *rdp*) 1) 0)
                *rdp-sh-w2* (if (> n 2) (aref (isa.rdp::rdp-cmd *rdp*) 2) 0)
                *rdp-sh-w3* (if (> n 3) (aref (isa.rdp::rdp-cmd *rdp*) 3) 0)))))
  nil)

(defun dp-stage-list (start end xbus)
  "Stage 64-bit RDP command words from START below END onto N64-RDP and schedule SYNC_FULL at RDP completion time."
  (declare (type u32 start end xbus))
  (let ((cur start))
    (declare (type u32 cur))
    (loop while (< cur end) do
      (let ((w (if (/= xbus 0)
                   (mem-read 64 (+ #x04000000 (logand cur #xFF8)))
                   (mem-read 64 (logand cur #xFFFFF8)))))
        (declare (type u64 w))
        (if (= *rdp-sh-need* 0)
            (setq *rdp-sh-need* (isa.rdp::rdp-words w)
                  *rdp-sh-len* 1
                  *rdp-sh-op* (wrap 32 (ldb (byte 6 56) w))
                  *rdp-sh-w0* w *rdp-sh-w1* 0 *rdp-sh-w2* 0 *rdp-sh-w3* 0)
            (progn
              (setq *rdp-sh-len* (+ *rdp-sh-len* 1))
              (cond ((= *rdp-sh-len* 2) (setq *rdp-sh-w1* w))
                    ((= *rdp-sh-len* 3) (setq *rdp-sh-w2* w))
                    ((= *rdp-sh-len* 4) (setq *rdp-sh-w3* w)))))
        (n64-rdp-stage w)
        (setq cur (wrap 32 (+ cur 8)))
        (when (>= *rdp-sh-len* *rdp-sh-need*)
          (let* ((op *rdp-sh-op*)
                 (need *rdp-sh-need*)
                 (rcp (dp-cmd-rcp-cycles op need *rdp-sh-w0* *rdp-sh-w1* *rdp-sh-w2* *rdp-sh-w3*)))
            (declare (type u32 op need) (type u64 rcp))
            (setq *rdp-busy-until* (+ (max *rdp-busy-until* *now*) (dp-rcp-to-pclock rcp))
                  *rdp-sh-len* 0 *rdp-sh-need* 0)
            (when (= op #x29) (dp-schedule-sync-full))))))
    (setq *dpc-current* cur)
    (build-case
      (:hle nil)
      (t (let ((words (if (> cur start) (ash (- cur start) -3) 0)))
           (declare (type u32 words))
           (setf (devreg dpc bufbusy) (logand (+ (devreg dpc bufbusy) words) #xFFFFFF))
           (setq *dpc-status* (logand *dpc-status* (lognot (logior dpc-end-valid dpc-dma-busy dpc-cmd-busy)))))))
    (n64-rdp-flush))
  nil)

;; The lists recorded for a replay (--rdp-record FILE, --rdp-frames A-B, the unix
;; resolute; tests/sys/n64/rdpreplay.lisp): (host-n64-rdp-recorded FRAME) is 1 for a frame
;; recorded; (host-n64-rdp-record KIND A B), KIND 1 RDRAM's word at A is B; 2 the hidden bytes
;; of 16-bit words A..A+3 are B; 3 a list from A to B ran (B's bit 31: from DMEM); 4 DMEM's
;; word at A is B; 5 frame A ended. What changed since the last list is found against a copy at +DP-SHADOW+
;; (RDRAM's words, then their hidden bytes), touched only while recording.
(defhost host-n64-rdp-recorded ((frame u32)) u32 0)
(defhost host-n64-rdp-record ((kind u32) (a u32) (b u32)) nil nil)
(defconstant +dp-shadow+ #x30000000)
(declaim (type u32 *dp-record-frame*))
(defparameter *dp-record-frame* #xFFFFFFFF)

(defun dp-record-changes (out)
  "RDRAM's words and hidden bytes that differ from the copy: the copy updated, each recorded
   when OUT is 1"
  (declare (type u8 out))
  (let ((size (rdp-rdram-size *rdp*)))
    (declare (type u32 size))
    (loop for a of-type u32 from 0 below size by 4 do
      (let ((w (mem-read 32 a)))
        (unless (= w (mem-read 32 (+ +dp-shadow+ a)))
          (mem-write 32 (+ +dp-shadow+ a) w)
          (when (= out 1) (host-n64-rdp-record 1 a w)))))
    (loop for i of-type u32 from 0 below (ash size -1) by 4 do
      (let ((w (mem-read 32 (+ +rdp-hidden-base+ i))))
        (unless (= w (mem-read 32 (+ +dp-shadow+ size i)))
          (mem-write 32 (+ +dp-shadow+ size i) w)
          (when (= out 1) (host-n64-rdp-record 2 i w))))))
  nil)

;; the check's capture (src/sys/n64/gfx/check.lisp defines DP-CAPTURE again)
(declaim (type u8 *dp-capture*))
(defparameter *dp-capture* 0)
(declaim (notinline dp-capture))
(defun dp-capture () nil)

(defun dp-process ()
  "the list from CURRENT to END to the RDP, unless frozen (or flushing in LLE)"
  (when (and (= (logand *dpc-status*
                        ;; LLE: FLUSH holds command fetching until cleared
                        (build-case (:hle dpc-freeze) (t (logior dpc-freeze dpc-flush))))
                0)
             (< *dpc-current* *dpc-end*))
    (with-time-bucket-id-void ((if (rsp-side-p) +tb-none+ +tb-draw+))
      (if (build-case (:n64-gfx-check (/= *dp-capture* 0)) (t nil))
          (progn
            (unless (rsp-side-p) (n64-rdp-sync-all))
            (dp-capture))
          (let ((xbus (logand *dpc-status* dpc-xbus)) (rec (host-n64-rdp-recorded *frames*)))
            (declare (type u32 xbus rec))
            (if (and (n64-rdp-threaded-p)
                     (not (rsp-side-p))
                     (= rec 0)
                     (= (isa.rdp::rdp-pair *rdp*) 0)
                     (or (/= xbus 0) (<= *dpc-end* (rdp-rdram-size *rdp*))))
                (progn
                  (when (= *n64-rdp-async-dirty* 0)
                    (dp-sync-shadow)
                    (setq *n64-rdp-async-dirty* 1)
                    (build-case
                      (:hle nil)
                      (t (when (= *rdp-lle-pending* 0)
                           (setq *rdp-lle-pending* 1
                                 *rdp-lle-cmds0* (rdp-commands *rdp*)
                                 *rdp-lle-pix0* (rdp-pixels *rdp*)
                                 *rdp-lle-tmem0* (rdp-tmem-loads *rdp*))))))
                  (dp-stage-list *dpc-current* *dpc-end* xbus))
                (progn
                  (unless (rsp-side-p) (n64-rdp-sync-all))
                  (let ((cur0 *dpc-current*)
                        (cmds0 (rdp-commands *rdp*)) (pix0 (rdp-pixels *rdp*)) (tmem0 (rdp-tmem-loads *rdp*)))
                    (declare (type u32 cur0) (type u64 cmds0 pix0 tmem0) (ignorable cur0 cmds0 pix0 tmem0))
                    (when (= rec 1)
                      (unless (= *dp-record-frame* *frames*)
                        (unless (= *dp-record-frame* #xFFFFFFFF) (host-n64-rdp-record 5 *dp-record-frame* 0))
                        (setq *dp-record-frame* *frames*))
                      (dp-record-changes 1)
                      (when (= xbus 1)
                        (loop for a of-type u32 from (logand *dpc-current* #xFF8) below #x1000 by 4 do
                          (host-n64-rdp-record 4 a (mem-read 32 (+ #x04000000 a)))))
                      (host-n64-rdp-record 3 *dpc-current* (logior *dpc-end* (ash xbus 31))))
                    (setq *dpc-current* (rdp-process *rdp* *dpc-current* *dpc-end* xbus))
                    ;; LLE: accumulate 24-bit DPC_BUFBUSY, DPC_PIPEBUSY and DPC_TMEM counters (cycle weights *(unverified)*)
                    ;; and clear END_VALID/DMA_BUSY/CMD_BUSY once the list is consumed
                    (build-case
                      (:hle nil)
                      (t (let ((words (if (> *dpc-current* cur0) (ash (- *dpc-current* cur0) -3) 0))
                               (dcmds (wrap 32 (- (rdp-commands *rdp*) cmds0)))
                               (dpix (wrap 32 (- (rdp-pixels *rdp*) pix0)))
                               (dtmem (wrap 32 (- (rdp-tmem-loads *rdp*) tmem0))))
                           (declare (type u32 words dcmds dpix dtmem))
                           (setf (devreg dpc bufbusy) (logand (+ (devreg dpc bufbusy) words) #xFFFFFF)
                                 (devreg dpc pipebusy) (logand (+ (devreg dpc pipebusy) dpix dcmds) #xFFFFFF)
                                 (devreg dpc tmem) (logand (+ (devreg dpc tmem) dtmem) #xFFFFFF))
                           (setq *dpc-status* (logand *dpc-status* (lognot (logior dpc-end-valid dpc-dma-busy dpc-cmd-busy)))))))
                    ;; what the RDP wrote is the replay's own
                    (when (= rec 1) (dp-record-changes 0)))))))))
  nil)

;; on the RSP's thread (rspunit.lisp) the time is its window's start, not the CPU's
(defun rcp-cycles () (floor (* (rsp-now) 2) 3))

(defun dpc-cpu-read (p)
  "CPU read of DPC register P: drain any in-flight N64-RDP work first."
  (declare (type u32 p))
  (n64-rdp-sync-all)
  (dpc-read p))

(defun dp-span-read (p)
  "a span register: the RDP's (refused there, a named gap)"
  (declare (type u32 p))
  (n64-rdp-sync-all)
  (rdp-span-read *rdp* (logand (ash p -2) 3)))

(defun dp-span-write (p v)
  (declare (type u32 p v))
  (n64-rdp-sync-all)
  (rdp-span-write *rdp* (logand (ash p -2) 3) v)
  nil)
