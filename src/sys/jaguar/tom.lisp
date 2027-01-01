;;;; tom.lisp - Jaguar Tom custom chip ($F00000-$F0FFFF): MEMCON1/2, VMODE, BG, BORD1/2, VI/VC,
;;;;            INT1/2, PIT0/1, CLUT, OLP Object Processor (RGB16 & CRY16 -> 320x240), Blitter,
;;;;            4 KiB GPU SRAM ($F03000-$F03FFF), and clean JRISC GPU execution refusal.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.jaguar)

(declaim (type u32 *olp* *pit-cnt* *op-objects* *blits-run* *vi-irqs*
                   *gpu-flags* *gpu-ctrl* *gpu-pc*
                   *a1-base* *a1-flags* *a1-pixel* *a1-step*
                   *a2-base* *a2-flags* *a2-pixel* *a2-step*
                   *b-cmd* *b-count* *b-patd-hi* *b-patd-lo*)
         (type op *op*)
         (type (simple-array (unsigned-byte 8) (4096)) *gpu-sram*))

(defparameter *pit-cnt* 0)
(defparameter *olp* 0)
(defparameter *op-objects* 0)
(defparameter *blits-run* 0)
(defparameter *vi-irqs* 0)
(defparameter *gpu-flags* 0)
(defparameter *gpu-ctrl* 0)
(defparameter *gpu-pc* 0)
;; Blitter state
(defparameter *a1-base* 0)
(defparameter *a1-flags* 0)
(defparameter *a1-pixel* 0)
(defparameter *a1-step* 0)
(defparameter *a2-base* 0)
(defparameter *a2-flags* 0)
(defparameter *a2-pixel* 0)
(defparameter *a2-step* 0)
(defparameter *b-cmd* 0)
(defparameter *b-count* 0)
(defparameter *b-patd-hi* 0)
(defparameter *b-patd-lo* 0)
;; the object processor (src/isa/jagtom): this machine walks the list and counts a bitmap's pixels, the instructions do the rest
(defvar *op* (make-op))
(defparameter *gpu-sram* (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))

;;; The registers and the CLUT, 16 bits each. $3000-$3FFF is the GPU's SRAM and no register (the bus map below).
;;; A 32-bit register is two, the high word first (but OLP's).
(defdevice tom :size #x10000 :width 16)
(defdevreg tom memcon1 #x0000 :var *memcon1* :reset #x1861) ; bit 0 ROMHI=1 after boot (0 when Boot ROM overlays $000000)
(defdevreg tom memcon2 #x0002 :var *memcon2* :reset #x35CC)
(defdevreg tom hc      #x0004 :var *hc*)
(defdevreg tom vc      #x0006 :var *vc*)
;; OLP is low-word at $F00020, high-word at $F00022 (68000 swaps words before writing)
(defdevreg tom olp-low  #x0020 :place (ldb (byte 16 0) *olp*) :keep #xFFF8)
(defdevreg tom olp-high #x0022 :place (ldb (byte 16 16) *olp*) :keep #x00FF)
(defdevreg tom obf     #x0026 :var *obf* :access :wo)
(defdevreg tom vmode   #x0028 :var *vmode*)
(defdevreg tom bord1   #x002A :var *bord1*)
(defdevreg tom bord2   #x002C :var *bord2*)
(defdevreg tom vi      #x004E :var *vi* :reset #xFFFF)
(defdevreg tom pit0    #x0050 :var *pit0* :access :wo)
(defdevreg tom pit1    #x0052 :var *pit1* :access :wo :write ((setq *pit-cnt* v)))
(defdevreg tom bg      #x0058 :var *bg*)
;; INT1: a read gives the pending bits; a write stores the enables, and bits 8-12 clear pending ones
(defdevreg tom int1-pending #x00E0 :var *int1-pend* :access :ro)
(defdevreg tom int1-control #x00E0 :var *int1-enable* :access :wo :keep #x001F
  :write ((setq *int1-pend* (logand *int1-pend* (logxor #xFFFF (ldb (byte 5 8) v))))
          (tom-update-irq)))
(defdevreg tom int2    #x00E2 :access :wo :keep 0 :write ((tom-update-irq))) ; interrupt resume acknowledge
(defdevreg tom clut    (#x0400 :count 256 :stride 2) :place (aref (op-clut *op*) i))
;; GPU control registers ($F02100-$F0211F); G_CTRL's bit 0 is GO, which nothing runs yet
(defdevreg tom gpu-flags-high #x2100 :place (ldb (byte 16 16) *gpu-flags*))
(defdevreg tom gpu-flags-low  #x2102 :place (ldb (byte 16 0) *gpu-flags*))
(defdevreg tom gpu-pc-high #x2110 :place (ldb (byte 16 16) *gpu-pc*))
(defdevreg tom gpu-pc-low  #x2112 :place (ldb (byte 16 0) *gpu-pc*))
(defdevreg tom gpu-ctrl-high #x2114 :place (ldb (byte 16 16) *gpu-ctrl*))
(defdevreg tom gpu-ctrl-low  #x2116 :place (ldb (byte 16 0) *gpu-ctrl*) :keep #xFFFE
  :write ((when (/= (logand v 1) 0)
            (setq *jrisc-refusals* (+ *jrisc-refusals* 1)
                  *jag-stop* 2)
            (say 0 "jaguar: Tom JRISC GPU execution (G_CTRL GO=1, G_PC 0x"
                 (hex *gpu-pc* 6) ") is not described yet"))))
;; Blitter registers ($F02200-$F0229F)
(defdevreg tom a1-base-high #x2200 :place (ldb (byte 16 16) *a1-base*))
(defdevreg tom a1-base-low  #x2202 :place (ldb (byte 16 0) *a1-base*))
(defdevreg tom a1-flags-high #x2204 :place (ldb (byte 16 16) *a1-flags*) :access :wo)
(defdevreg tom a1-flags-low  #x2206 :place (ldb (byte 16 0) *a1-flags*) :access :wo)
(defdevreg tom a1-pixel-high #x220C :place (ldb (byte 16 16) *a1-pixel*))
(defdevreg tom a1-pixel-low  #x220E :place (ldb (byte 16 0) *a1-pixel*))
(defdevreg tom a1-step-high #x2210 :place (ldb (byte 16 16) *a1-step*) :access :wo)
(defdevreg tom a1-step-low  #x2212 :place (ldb (byte 16 0) *a1-step*) :access :wo)
(defdevreg tom a2-base-high #x2224 :place (ldb (byte 16 16) *a2-base*) :access :wo)
(defdevreg tom a2-base-low  #x2226 :place (ldb (byte 16 0) *a2-base*) :access :wo)
(defdevreg tom a2-flags-high #x2228 :place (ldb (byte 16 16) *a2-flags*) :access :wo)
(defdevreg tom a2-flags-low  #x222A :place (ldb (byte 16 0) *a2-flags*) :access :wo)
(defdevreg tom a2-pixel-high #x2230 :place (ldb (byte 16 16) *a2-pixel*) :access :wo)
(defdevreg tom a2-pixel-low  #x2232 :place (ldb (byte 16 0) *a2-pixel*) :access :wo)
(defdevreg tom a2-step-high #x2234 :place (ldb (byte 16 16) *a2-step*) :access :wo)
(defdevreg tom a2-step-low  #x2236 :place (ldb (byte 16 0) *a2-step*) :access :wo)
(defdevreg tom b-cmd-high #x2238 :place (ldb (byte 16 16) *b-cmd*) :access :wo)
;; B_CMD: a write of the low word runs the blit; read, bit 0 = 1 is idle
(defdevreg tom b-status   #x223A :access :ro :read 1)
(defdevreg tom b-cmd-low  #x223A :access :wo :keep 0 :write ((blitter-run (logior (logand *b-cmd* #xFFFF0000) v))))
(defdevreg tom b-count-high #x223C :place (ldb (byte 16 16) *b-count*) :access :wo)
(defdevreg tom b-count-low  #x223E :place (ldb (byte 16 0) *b-count*) :access :wo)
(defdevreg tom b-patd-hi-high #x2268 :place (ldb (byte 16 16) *b-patd-hi*) :access :wo)
(defdevreg tom b-patd-hi-low  #x226A :place (ldb (byte 16 0) *b-patd-hi*) :access :wo)
(defdevreg tom b-patd-lo-high #x226C :place (ldb (byte 16 16) *b-patd-lo*) :access :wo)
(defdevreg tom b-patd-lo-low  #x226E :place (ldb (byte 16 0) *b-patd-lo*) :access :wo)
(define-device-access tom :read tom-reg-read :write tom-reg-write)

(defun tom-reset ()
  (tom-registers-reset)
  (setq *pit-cnt* 0 *olp* 0
        *op-objects* 0 *blits-run* 0 *vi-irqs* 0 *jrisc-refusals* 0
        *gpu-flags* 0 *gpu-ctrl* 0 *gpu-pc* 0
        *a1-base* 0 *a1-flags* 0 *a1-pixel* 0 *a1-step* 0
        *a2-base* 0 *a2-flags* 0 *a2-pixel* 0 *a2-step* 0
        *b-cmd* 0 *b-count* 0 *b-patd-hi* 0 *b-patd-lo* 0)
  (let ((clut (op-clut *op*)))
    (dotimes (i 256) (setf (aref clut i) 0)))
  (dotimes (i 4096) (setf (aref *gpu-sram* i) 0))
  nil)

;;; ---- Interrupt controller (INT1/INT2 -> MC68000 IPL 2, user vector $40) --------------------

(defun tom-update-irq ()
  "Drive MC68000 IPL level 2 when any enabled Tom/Jerry IRQ source is pending."
  (if (/= (logand *int1-pend* *int1-enable*) 0)
      (setf (m68k-irq *cpu*) 2
            (m68k-ivec *cpu*) +tom-vector+)
      (setf (m68k-irq *cpu*) 0))
  nil)

(defun tom-raise-irq (mask)
  (declare (type u16 mask))
  (setq *int1-pend* (logior *int1-pend* (logand mask #x001F)))
  (tom-update-irq)
  nil)

(defun tom-step-pit ()
  "Tick Tom programmable timer (PIT0/PIT1) once per scanline."
  (when (and (> *pit0* 0) (> *pit1* 0))
    (if (> *pit-cnt* 0)
        (setq *pit-cnt* (- *pit-cnt* 1))
        (progn
          (setq *pit-cnt* *pit1*)
          (tom-raise-irq #x0008))))     ; bit 3: Tom PIT IRQ
  nil)

;;; ---- Tom Object Processor (bitmap, branch, GPU, stop objects -> 320x240) -------------------

(defun dram-r32 (addr)
  (declare (type u32 addr))
  (mem-read 32 (+ +dram-base+ (logand addr #x1FFFFC))))

(defun dram-w32 (addr v)
  (declare (type u32 addr v))
  (let ((off (logand addr #x1FFFFC)))
    (declare (type u32 off))
    (mem-write 32 (+ +dram-base+ off) v)
    (code-line-check off))
  nil)

(defun dram-w8 (addr v)
  (declare (type u32 addr) (type u8 v))
  (let ((off (logand addr #x1FFFFF)))
    (declare (type u32 off))
    (mem-write 8 (+ +dram-base+ off) v)
    (code-line-check off))
  nil)

(defun tom-draw-bitmap (s at)
  "the line of the bitmap whose first phrase at AT was just read; then that phrase is written back"
  (declare (type op s) (type u32 at))
  (let ((hi (dram-r32 (wrap 32 (+ at 8)))) (lo (dram-r32 (wrap 32 (+ at 12)))))
    (declare (type u32 hi lo))
    (op-shape-step s (logior (ash hi 32) lo)))
  (op-assemble s)
  (let ((i (op-first s)))
    (declare (type u32 i))
    (loop
      (when (>= i (op-past s)) (return))
      (setf (op-i s) i)
      (dotimes (k +op-steps+) (op-pixel-step s (aref (op-program s) k)))
      (setq i (1+ i))))
  (op-retire-step s 0)
  (code-line-check (logand at #x1FFFF8)))

(defun tom-colour (vmode pix)
  "the 16-bit pixel PIX as #xRRGGBB under VMODE (src/isa/jagtom/screen.lisp), for who has one pixel"
  (declare (type u32 vmode) (type u16 pix))
  (let ((s *op*))
    (declare (type op s))
    (setf (op-x s) 0 (aref (op-line s) 0) pix)
    (op-screen-step s (op-screen-insn vmode))
    (op-rgb s)))

(defun rgb16-to-rgb888 (c) (declare (type u16 c)) (tom-colour #x0006 c))
(defun cry16-to-rgb888 (c) (declare (type u16 c)) (tom-colour 0 c))

(defun tom-walk-op ()
  "Walk the object list from *OLP* for the line at *VC* into the line buffer."
  (when (or (= (logand *vmode* 1) 0) (= *olp* 0) (>= *olp* +dram-size+))
    (return-from tom-walk-op nil))
  (let ((s *op*))
    (declare (type op s))
    (setf (op-vc s) *vc* (op-obf s) *obf* (op-next s) (logand *olp* #x1FFFF8) (op-done s) 0)
    (dotimes (step 256)
      (let ((at (op-next s)))
        (declare (type u32 at))
        (when (or (= (op-done s) 1) (>= at +dram-size+)) (return))
        (setf (op-at s) at (op-draw s) 0 (op-irq s) 0)
        (let ((hi (dram-r32 at)) (lo (dram-r32 (wrap 32 (+ at 4)))))
          (declare (type u32 hi lo))
          (op-step s (logior (ash hi 32) lo)))
        (when (/= (op-irq s) 0) (tom-raise-irq (op-irq s)))
        (when (= (op-draw s) 1)
          (setq *op-objects* (+ *op-objects* 1))
          (tom-draw-bitmap s at)))))
  nil)

(defun tom-render-line (scanline)
  "Update VC, fire VI IRQ if VC == VI, and render visible scanline into +screen+."
  (declare (type u32 scanline))
  (setq *vc* (logand (* scanline 2) #x7FF))
  (when (and (> *vi* 0) (= *vc* (logand *vi* #x7FF)))
    (setq *vi-irqs* (+ *vi-irqs* 1))
    (tom-raise-irq #x0001))             ; bit 0: Video VI IRQ
  (when (and (>= scanline +vdisp-start+) (< scanline (+ +vdisp-start+ +screen-h+)))
    (let ((buffer (op-line *op*))
          (ground (if (/= (logand *vmode* 1) 0) *bg* (ash 1 24)))   ; the video off: black
          (row (+ +screen+ (* (- scanline +vdisp-start+) +screen-w+ 4))))
      (declare (type (simple-array u32 (320)) buffer) (type u32 ground row))
      (dotimes (x +screen-w+) (setf (aref buffer x) ground))
      (tom-walk-op)
      (let ((s *op*) (insn (op-screen-insn *vmode*)))
        (declare (type op s) (type u32 insn))
        (dotimes (x +screen-w+)
          (setf (op-x s) x)
          (op-screen-step s insn)
          (mem-write 32 (+ row (* x 4)) (op-rgb s))))))
  nil)

;;; ---- Tom Blitter ($F02200-$F0229F): basic A1/A2/B_CMD fill & copy --------------------------

;; the blitter (src/isa/jagtom/blit.lisp): this machine counts the rows and pixels, the instructions do the rest
(declaim (type blit *blit*))
(defvar *blit* (make-blit))

(defun blitter-setup (s)
  "the registers as they stand, to the set-up's instructions: a stage's number above the register"
  (declare (type blit s))
  (setf (blit-base1 s) *a1-base* (blit-base2 s) *a2-base* (blit-pattern s) *b-patd-lo*)
  (blit-setup-step s *a1-flags*)
  (blit-setup-step s (logior (ash 1 32) *a2-flags*))
  (blit-setup-step s (logior (ash 2 32) *a1-pixel*))
  (blit-setup-step s (logior (ash 3 32) *a2-pixel*))
  (blit-setup-step s (logior (ash 4 32) *a1-step*))
  (blit-setup-step s (logior (ash 5 32) *a2-step*))
  (blit-setup-step s (logior (ash 6 32) *b-count*))
  nil)

(defun blitter-run (cmd)
  "Execute synchronous Tom Blitter fill/copy/LFU op on A1/A2 (supports LFU bits 24..21 and DSTA2 bit 11) [JAG-SRM; MAME]."
  (declare (type u32 cmd))
  (setq *b-cmd* cmd
        *blits-run* (+ *blits-run* 1))
  (let ((s *blit*))
    (declare (type blit s))
    (blitter-setup s)
    ;; a pixel's instructions: its places (bit 11, DSTA2), the pattern or the source (bit 0), the logic unit where PATDSEL
    ;; (bit 16) is off and it has a bit set, the store, the pointers on
    (let ((place (ash (ldb (byte 1 11) cmd) 2))
          (source (logior #x0100 (ash (logand cmd 1) 2) (blit-size s)))
          (logic (if (logbitp 16 cmd) 0 (ldb (byte 4 21) cmd)))
          (store (logior #x0200 (blit-size s))))
      (declare (type u32 place source logic store))
      (dotimes (row (blit-outer s))
        (dotimes (col (blit-inner s))
          (blit-pixel-step s place)
          (blit-pixel-step s source)
          (when (/= logic 0) (blit-pixel-step s (logior #x0400 (ash logic 4) (blit-size s))))
          (blit-pixel-step s store)
          (code-line-check (logand (blit-dst s) #x1FFFFF))
          (blit-pixel-step s #x0300))
        (blit-row-step s cmd)))
    (setq *a1-pixel* (logior (ash (logand (blit-y1 s) #xFFFF) 16) (logand (blit-x1 s) #xFFFF))
          *a2-pixel* (logior (ash (logand (blit-y2 s) #xFFFF) 16) (logand (blit-x2 s) #xFFFF))))
  nil)

;;; ---- Tom MMIO register & GPU SRAM access ($F00000-$F0FFFF) ---------------------------------

(defun gpu-sram-w8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *gpu-sram* (logand off #xFFF)) v)
  nil)

(defun gpu-sram-r16 (off)
  (declare (type u32 off))
  (logior (ash (aref *gpu-sram* off) 8) (aref *gpu-sram* (1+ off))))

(defun gpu-sram-w16 (off v)
  (declare (type u32 off) (type u16 v))
  (setf (aref *gpu-sram* off) (ldb (byte 8 8) v)
        (aref *gpu-sram* (1+ off)) (ldb (byte 8 0) v))
  nil)

;; The GPU's SRAM lies in the middle of the registers, as Jerry's does (jerry.lisp): TOM-READ16 and TOM-WRITE16 take the
;; offset from $F00000, the bytes are the board's.
(defbusmap tom (:bits 16 :sizes (8 16) :order :be :aligned :even :open 0)
  (gpu-sram  #x3000 #x1000  :read (gpu-sram-r16 off) :write (gpu-sram-w16 off v) :sizes (16))
  (registers #x0000 #x10000 :read (tom-reg-read off) :write (tom-reg-write off v) :sizes (16)))

(defun tom-read32 (off)
  (declare (type u32 off))
  (logior (ash (tom-read16 off) 16) (tom-read16 (+ off 2))))

(defun tom-write32 (off v)
  (declare (type u32 off v))
  (tom-write16 off (ldb (byte 16 16) v))
  (tom-write16 (+ off 2) (ldb (byte 16 0) v))
  nil)
