;;;; z80diff.lisp - differential test of the Z80 -> x86-64 auto-pair recompiler against its interpreter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Runs directed and pseudo-random Z80 programs containing all 131 declared
;;;; single-byte 4 T-state opcodes (plus fallback memory, branch, Q-latch, and
;;;; LD A,R sequences), prefix-exit budget cuts, and cache invalidation with
;;;; *REC-ENABLED* = 0 (interpreter) and 1 (recompiler), checking bit-exact
;;;; agreement of every Z80 register, undocumented flag, WZ, Q, R, cycles,
;;;; instruction count, and RAM hash.

(in-package :rec)

(defconstant +z80-diff-rom-size+ #x4000)
(defconstant +z80-diff-nprogs+ 24)
(defconstant +z80-diff-steps+ 200)

(declaim (type (simple-array u8 (65536)) *z80-mem*)
         (type u8 *z80-ref-a* *z80-ref-f* *z80-ref-b* *z80-ref-c*
               *z80-ref-d* *z80-ref-e* *z80-ref-h* *z80-ref-l*
               *z80-ref-a2* *z80-ref-f2* *z80-ref-b2* *z80-ref-c2*
               *z80-ref-d2* *z80-ref-e2* *z80-ref-h2* *z80-ref-l2*
               *z80-ref-q* *z80-ref-i* *z80-ref-r* *z80-ref-iff1*
               *z80-ref-iff2* *z80-ref-im* *z80-ref-halt* *z80-ref-exc*)
         (type u16 *z80-ref-ix* *z80-ref-iy* *z80-ref-sp* *z80-ref-pc* *z80-ref-wz*)
         (type u32 *z80-ref-ram-hash* *z80-diff-fails*)
         (type u64 *z80-ref-cycles* *z80-ref-insns* *z80-diff-seed*))

(defparameter *z80-mem* (make-array 65536 :element-type 'u8 :initial-element 0))
(defparameter *z80-ref-a* 0) (defparameter *z80-ref-f* 0)
(defparameter *z80-ref-b* 0) (defparameter *z80-ref-c* 0)
(defparameter *z80-ref-d* 0) (defparameter *z80-ref-e* 0)
(defparameter *z80-ref-h* 0) (defparameter *z80-ref-l* 0)
(defparameter *z80-ref-a2* 0) (defparameter *z80-ref-f2* 0)
(defparameter *z80-ref-b2* 0) (defparameter *z80-ref-c2* 0)
(defparameter *z80-ref-d2* 0) (defparameter *z80-ref-e2* 0)
(defparameter *z80-ref-h2* 0) (defparameter *z80-ref-l2* 0)
(defparameter *z80-ref-ix* 0) (defparameter *z80-ref-iy* 0)
(defparameter *z80-ref-sp* 0) (defparameter *z80-ref-pc* 0)
(defparameter *z80-ref-wz* 0) (defparameter *z80-ref-q* 0)
(defparameter *z80-ref-i* 0) (defparameter *z80-ref-r* 0)
(defparameter *z80-ref-iff1* 0) (defparameter *z80-ref-iff2* 0)
(defparameter *z80-ref-im* 0) (defparameter *z80-ref-halt* 0)
(defparameter *z80-ref-exc* 0)
(defparameter *z80-ref-cycles* 0) (defparameter *z80-ref-insns* 0)
(defparameter *z80-ref-ram-hash* 0)
(defparameter *z80-diff-fails* 0)
(defparameter *z80-diff-seed* #x5A8020261220)
(defparameter *z80-diff-cpu* (isa.z80::make-z80))

(defparameter *z80-native-ops*
  (make-array 131 :element-type 'u8
              :initial-contents
              '(#x00 #x08 #xD9 #xEB #x07 #x0F #x17 #x1F #x27 #x2F #x37 #x3F
                #x04 #x0C #x14 #x1C #x24 #x2C #x3C
                #x05 #x0D #x15 #x1D #x25 #x2D #x3D
                #x40 #x41 #x42 #x43 #x44 #x45 #x47
                #x48 #x49 #x4A #x4B #x4C #x4D #x4F
                #x50 #x51 #x52 #x53 #x54 #x55 #x57
                #x58 #x59 #x5A #x5B #x5C #x5D #x5F
                #x60 #x61 #x62 #x63 #x64 #x65 #x67
                #x68 #x69 #x6A #x6B #x6C #x6D #x6F
                #x78 #x79 #x7A #x7B #x7C #x7D #x7F
                #x80 #x81 #x82 #x83 #x84 #x85 #x87
                #x88 #x89 #x8A #x8B #x8C #x8D #x8F
                #x90 #x91 #x92 #x93 #x94 #x95 #x97
                #x98 #x99 #x9A #x9B #x9C #x9D #x9F
                #xA0 #xA1 #xA2 #xA3 #xA4 #xA5 #xA7
                #xA8 #xA9 #xAA #xAB #xAC #xAD #xAF
                #xB0 #xB1 #xB2 #xB3 #xB4 #xB5 #xB7
                #xB8 #xB9 #xBA #xBB #xBC #xBD #xBF)))

(defun isa.z80::z80-bus-read8 (a)
  (declare (type u32 a))
  (aref *z80-mem* (logand a #xFFFF)))

(defun isa.z80::z80-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (let ((addr (logand a #xFFFF)))
    (declare (type u16 addr))
    (when (>= addr +z80-diff-rom-size+)
      (setf (aref *z80-mem* addr) v)))
  nil)

(defun isa.z80::z80-rec-code-p (a)
  (declare (type u32 a))
  (< (logand a #xFFFF) +z80-diff-rom-size+))

(defun isa.z80::z80-rec-peek8 (a)
  (declare (type u32 a))
  (aref *z80-mem* (logand a #xFFFF)))

(defun z80-diff-rand (n)
  (declare (type u32 n))
  (setq *z80-diff-seed* (wrap 64 (+ (* *z80-diff-seed* 6364136223846793005) 1442695040888963407)))
  (mod (wrap 32 (ash *z80-diff-seed* -24)) n))

(defun z80-diff-ram-hash ()
  (let ((h #x811C9DC5))
    (declare (type u32 h))
    (dotimes (i 256)
      (setq h (wrap 32 (* (logxor h (aref *z80-mem* (+ #x8000 i))) #x01000193))))
    h))

(defun z80-diff-init-cpu (cpu seed)
  (declare (type isa.z80::z80 cpu) (type u64 seed))
  (setq *z80-diff-seed* seed)
  (isa.z80::z80-reset cpu)
  (setf (isa.z80::z80-a cpu) (z80-diff-rand 256)
        (isa.z80::z80-f cpu) (z80-diff-rand 256)
        (isa.z80::z80-b cpu) (z80-diff-rand 256)
        (isa.z80::z80-c cpu) (z80-diff-rand 256)
        (isa.z80::z80-d cpu) (z80-diff-rand 256)
        (isa.z80::z80-e cpu) (z80-diff-rand 256)
        (isa.z80::z80-h cpu) #x80
        (isa.z80::z80-l cpu) (z80-diff-rand 64)
        (isa.z80::z80-a2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-f2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-b2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-c2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-d2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-e2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-h2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-l2 cpu) (z80-diff-rand 256)
        (isa.z80::z80-q cpu) (z80-diff-rand 256)
        (isa.z80::z80-r cpu) (z80-diff-rand 256)
        (isa.z80::z80-sp cpu) #x80F0
        (isa.z80::z80-pc cpu) #x0000)
  (dotimes (i 256) (setf (aref *z80-mem* (+ #x8000 i)) (z80-diff-rand 256)))
  nil)

(defun z80-diff-run (cpu mode seed steps budget)
  (declare (type isa.z80::z80 cpu) (type u8 mode) (type u64 seed) (type u32 steps budget))
  (z80-diff-init-cpu cpu seed)
  (rec-reset)
  (setq *rec-enabled* mode
        *rec-code-stale* 0)
  (let ((ran 0))
    (declare (type u64 ran))
    (loop while (and (< ran steps) (= (isa.z80::z80-exc cpu) 0) (= (isa.z80::z80-halt cpu) 0)) do
      (let* ((left (- steps ran))
             (room (if (> left 64) 64 (wrap 32 left))))
        (declare (type u64 left) (type u32 room))
        (isa.z80::z80-step-block-dt cpu budget room)
        (setq ran (+ ran isa.z80::*z80-last-ran*))))
    ran))

(defun z80-diff-save (cpu insns)
  (declare (type isa.z80::z80 cpu) (type u64 insns))
  (setq *z80-ref-a* (isa.z80::z80-a cpu) *z80-ref-f* (isa.z80::z80-f cpu)
        *z80-ref-b* (isa.z80::z80-b cpu) *z80-ref-c* (isa.z80::z80-c cpu)
        *z80-ref-d* (isa.z80::z80-d cpu) *z80-ref-e* (isa.z80::z80-e cpu)
        *z80-ref-h* (isa.z80::z80-h cpu) *z80-ref-l* (isa.z80::z80-l cpu)
        *z80-ref-a2* (isa.z80::z80-a2 cpu) *z80-ref-f2* (isa.z80::z80-f2 cpu)
        *z80-ref-b2* (isa.z80::z80-b2 cpu) *z80-ref-c2* (isa.z80::z80-c2 cpu)
        *z80-ref-d2* (isa.z80::z80-d2 cpu) *z80-ref-e2* (isa.z80::z80-e2 cpu)
        *z80-ref-h2* (isa.z80::z80-h2 cpu) *z80-ref-l2* (isa.z80::z80-l2 cpu)
        *z80-ref-ix* (isa.z80::z80-ix cpu) *z80-ref-iy* (isa.z80::z80-iy cpu)
        *z80-ref-sp* (isa.z80::z80-sp cpu) *z80-ref-pc* (isa.z80::z80-pc cpu)
        *z80-ref-wz* (isa.z80::z80-wz cpu) *z80-ref-q* (isa.z80::z80-q cpu)
        *z80-ref-i* (isa.z80::z80-i cpu) *z80-ref-r* (isa.z80::z80-r cpu)
        *z80-ref-iff1* (isa.z80::z80-iff1 cpu) *z80-ref-iff2* (isa.z80::z80-iff2 cpu)
        *z80-ref-im* (isa.z80::z80-im cpu) *z80-ref-halt* (isa.z80::z80-halt cpu)
        *z80-ref-exc* (isa.z80::z80-exc cpu)
        *z80-ref-cycles* (isa.z80::z80-cycles cpu)
        *z80-ref-insns* insns
        *z80-ref-ram-hash* (z80-diff-ram-hash))
  nil)

(defun z80-diff-check (cpu insns tag)
  (declare (type isa.z80::z80 cpu) (type u64 insns) (type u32 tag))
  (let ((ok 1))
    (declare (type u8 ok))
    (when (or (/= (isa.z80::z80-a cpu) *z80-ref-a*)
              (/= (isa.z80::z80-f cpu) *z80-ref-f*)
              (/= (isa.z80::z80-b cpu) *z80-ref-b*)
              (/= (isa.z80::z80-c cpu) *z80-ref-c*)
              (/= (isa.z80::z80-d cpu) *z80-ref-d*)
              (/= (isa.z80::z80-e cpu) *z80-ref-e*)
              (/= (isa.z80::z80-h cpu) *z80-ref-h*)
              (/= (isa.z80::z80-l cpu) *z80-ref-l*)
              (/= (isa.z80::z80-a2 cpu) *z80-ref-a2*)
              (/= (isa.z80::z80-f2 cpu) *z80-ref-f2*)
              (/= (isa.z80::z80-b2 cpu) *z80-ref-b2*)
              (/= (isa.z80::z80-c2 cpu) *z80-ref-c2*)
              (/= (isa.z80::z80-d2 cpu) *z80-ref-d2*)
              (/= (isa.z80::z80-e2 cpu) *z80-ref-e2*)
              (/= (isa.z80::z80-h2 cpu) *z80-ref-h2*)
              (/= (isa.z80::z80-l2 cpu) *z80-ref-l2*)
              (/= (isa.z80::z80-ix cpu) *z80-ref-ix*)
              (/= (isa.z80::z80-iy cpu) *z80-ref-iy*)
              (/= (isa.z80::z80-sp cpu) *z80-ref-sp*)
              (/= (isa.z80::z80-pc cpu) *z80-ref-pc*)
              (/= (isa.z80::z80-wz cpu) *z80-ref-wz*)
              (/= (isa.z80::z80-q cpu) *z80-ref-q*)
              (/= (isa.z80::z80-i cpu) *z80-ref-i*)
              (/= (isa.z80::z80-r cpu) *z80-ref-r*)
              (/= (isa.z80::z80-iff1 cpu) *z80-ref-iff1*)
              (/= (isa.z80::z80-iff2 cpu) *z80-ref-iff2*)
              (/= (isa.z80::z80-im cpu) *z80-ref-im*)
              (/= (isa.z80::z80-halt cpu) *z80-ref-halt*)
              (/= (isa.z80::z80-exc cpu) *z80-ref-exc*)
              (/= (isa.z80::z80-cycles cpu) *z80-ref-cycles*)
              (/= insns *z80-ref-insns*)
              (/= (z80-diff-ram-hash) *z80-ref-ram-hash*))
      (setq ok 0))
    (when (= ok 0)
      (setq *z80-diff-fails* (+ *z80-diff-fails* 1))
      (host-write-string "DIFFER tag ") (host-write-udec tag)
      (host-write-string " pc ") (host-write-hex (isa.z80::z80-pc cpu) 4)
      (host-write-string "/") (host-write-hex *z80-ref-pc* 4)
      (host-write-string " a ") (host-write-hex (isa.z80::z80-a cpu) 2)
      (host-write-string "/") (host-write-hex *z80-ref-a* 2)
      (host-write-string " f ") (host-write-hex (isa.z80::z80-f cpu) 2)
      (host-write-string "/") (host-write-hex *z80-ref-f* 2)
      (host-write-string " q ") (host-write-hex (isa.z80::z80-q cpu) 2)
      (host-write-string "/") (host-write-hex *z80-ref-q* 2)
      (host-write-string " r ") (host-write-hex (isa.z80::z80-r cpu) 2)
      (host-write-string "/") (host-write-hex *z80-ref-r* 2)
      (host-write-string " wz ") (host-write-hex (isa.z80::z80-wz cpu) 4)
      (host-write-string "/") (host-write-hex *z80-ref-wz* 4)
      (host-write-string " cyc ") (host-write-udec (isa.z80::z80-cycles cpu))
      (host-write-string "/") (host-write-udec *z80-ref-cycles*)
      (host-newline)))
  nil)

(defun z80-diff-write-all-ops ()
  "program 0: executes all 131 native ops in sequence, then LD A,R (ED 5F) and HALT"
  (let ((p 0))
    (declare (type u32 p))
    (dotimes (i 131)
      (setf (aref *z80-mem* p) (aref *z80-native-ops* i))
      (setq p (+ p 1)))
    ;; SCF then CCF immediately after non-flag LD A,A (verifies Q latch = 0 and Q latch = F)
    (setf (aref *z80-mem* p) #x37 (aref *z80-mem* (+ p 1)) #x7F (aref *z80-mem* (+ p 2)) #x3F)
    (setq p (+ p 3))
    ;; ED 5F: LD A, R (verifies exact 7-bit refresh counter)
    (setf (aref *z80-mem* p) #xED (aref *z80-mem* (+ p 1)) #x5F)
    (setq p (+ p 2))
    (setf (aref *z80-mem* p) #x76)) ; HALT
  nil)

(defun z80-diff-write-random (seed)
  (declare (type u64 seed))
  (setq *z80-diff-seed* seed)
  (let ((p 0))
    (declare (type u32 p))
    (dotimes (k 48)
      (let ((roll (z80-diff-rand 10)))
        (declare (type u32 roll))
        (cond
          ((< roll 8)
           (setf (aref *z80-mem* p) (aref *z80-native-ops* (z80-diff-rand 131)))
           (setq p (+ p 1)))
          ((= roll 8)
           ;; LD (HL), A (memory fallback ending native block)
           (setf (aref *z80-mem* p) #x77)
           (setq p (+ p 1)))
          (t
           ;; LD A, imm8 (2-byte fallback)
           (setf (aref *z80-mem* p) #x3E (aref *z80-mem* (+ p 1)) (z80-diff-rand 256))
           (setq p (+ p 2))))))
    (setf (aref *z80-mem* p) #xED (aref *z80-mem* (+ p 1)) #x5F)
    (setf (aref *z80-mem* (+ p 2)) #x76))
  nil)

(defparameter *z80-expanded-ops*
  (make-array 43 :element-type 'u8
              :initial-contents
              '(#x06 #x0E #x16 #x1E #x26 #x2E #x3E
                #x01 #x11 #x21 #x31
                #x03 #x13 #x23 #x33
                #x0B #x1B #x2B #x3B
                #xF9 #x09 #x19 #x29 #x39
                #xC6 #xCE #xD6 #xDE #xE6 #xEE #xF6 #xFE
                #x18 #xC3 #xE9
                #xC2 #xCA #xD2 #xDA #xE2 #xEA #xF2 #xFA)))

(defun z80-diff-write-expanded ()
  "directed program covering 1-3 byte immediate loads, 16-bit inc/dec/add, ALU imm, JR, JP, JP cc, JP (HL)"
  (let ((p 0))
    (declare (type u32 p))
    ;; LD rr, nn & LD r, n & INC/DEC rr & ADD HL, rr & LD SP, HL
    (setf (aref *z80-mem* p) #x01 (aref *z80-mem* (+ p 1)) #x34 (aref *z80-mem* (+ p 2)) #x12 ; LD BC, 1234h
          (aref *z80-mem* (+ p 3)) #x11 (aref *z80-mem* (+ p 4)) #xFF (aref *z80-mem* (+ p 5)) #xFF ; LD DE, FFFFh
          (aref *z80-mem* (+ p 6)) #x21 (aref *z80-mem* (+ p 7)) #x80 (aref *z80-mem* (+ p 8)) #x00 ; LD HL, 0080h
          (aref *z80-mem* (+ p 9)) #x31 (aref *z80-mem* (+ p 10)) #x00 (aref *z80-mem* (+ p 11)) #x81) ; LD SP, 8100h
    (setq p (+ p 12))
    (setf (aref *z80-mem* p) #x03 (aref *z80-mem* (+ p 1)) #x13 (aref *z80-mem* (+ p 2)) #x2B
          (aref *z80-mem* (+ p 3)) #x3B (aref *z80-mem* (+ p 4)) #x09 (aref *z80-mem* (+ p 5)) #x19
          (aref *z80-mem* (+ p 6)) #x29 (aref *z80-mem* (+ p 7)) #x39 (aref *z80-mem* (+ p 8)) #xF9)
    (setq p (+ p 9))
    ;; LD r, n + ALU A, n (ADD/ADC/SUB/SBC/AND/XOR/OR/CP)
    (setf (aref *z80-mem* p) #x3E (aref *z80-mem* (+ p 1)) #x42
          (aref *z80-mem* (+ p 2)) #x06 (aref *z80-mem* (+ p 3)) #x11
          (aref *z80-mem* (+ p 4)) #xC6 (aref *z80-mem* (+ p 5)) #x19
          (aref *z80-mem* (+ p 6)) #xCE (aref *z80-mem* (+ p 7)) #x22
          (aref *z80-mem* (+ p 8)) #xD6 (aref *z80-mem* (+ p 9)) #x0F
          (aref *z80-mem* (+ p 10)) #xDE (aref *z80-mem* (+ p 11)) #x03
          (aref *z80-mem* (+ p 12)) #xE6 (aref *z80-mem* (+ p 13)) #x7F
          (aref *z80-mem* (+ p 14)) #xEE (aref *z80-mem* (+ p 15)) #x55
          (aref *z80-mem* (+ p 16)) #xF6 (aref *z80-mem* (+ p 17)) #x0A
          (aref *z80-mem* (+ p 18)) #xFE (aref *z80-mem* (+ p 19)) #x5A)
    (setq p (+ p 20))
    ;; JR +2 over NOP;NOP, JP NZ taken, JP Z not-taken (checks WZ), JP (HL)
    (setf (aref *z80-mem* p) #x18 (aref *z80-mem* (+ p 1)) #x02
          (aref *z80-mem* (+ p 2)) #x00 (aref *z80-mem* (+ p 3)) #x00)
    (setq p (+ p 4))
    (setf (aref *z80-mem* p) #xCA (aref *z80-mem* (+ p 1)) #x40 (aref *z80-mem* (+ p 2)) #x00 ; JP Z, 0040h (not taken)
          (aref *z80-mem* (+ p 3)) #x21 (aref *z80-mem* (+ p 4)) #x60 (aref *z80-mem* (+ p 5)) #x00 ; LD HL, 0060h
          (aref *z80-mem* (+ p 6)) #xE9)                                                          ; JP (HL) -> 0060h
    (setf (aref *z80-mem* #x0060) #xC3 (aref *z80-mem* #x0061) #x70 (aref *z80-mem* #x0062) #x00) ; JP 0070h
    (setf (aref *z80-mem* #x0070) #xED (aref *z80-mem* #x0071) #x5F                               ; LD A, R
          (aref *z80-mem* #x0072) #x76))                                                          ; HALT
  nil)

(defun z80-diff-write-mixed (seed)
  (declare (type u64 seed))
  (setq *z80-diff-seed* seed)
  (let ((p 0))
    (declare (type u32 p))
    (dotimes (k 32)
      (let ((roll (z80-diff-rand 10)))
        (declare (type u32 roll))
        (cond
          ((< roll 5)
           (setf (aref *z80-mem* p) (aref *z80-native-ops* (z80-diff-rand 131)))
           (setq p (+ p 1)))
          ((< roll 9)
           (let* ((op (aref *z80-expanded-ops* (z80-diff-rand 32))) ; non-branch expanded ops
                  (nb (isa.z80::z80-insn-bytes op)))
             (declare (type u8 op) (type u32 nb))
             (setf (aref *z80-mem* p) op)
             (when (>= nb 2) (setf (aref *z80-mem* (+ p 1)) (z80-diff-rand 256)))
             (when (= nb 3) (setf (aref *z80-mem* (+ p 2)) (z80-diff-rand 256)))
             (setq p (+ p nb))))
          (t
           (setf (aref *z80-mem* p) #x77) ; LD (HL), A fallback
           (setq p (+ p 1))))))
    (setf (aref *z80-mem* p) #xED (aref *z80-mem* (+ p 1)) #x5F
          (aref *z80-mem* (+ p 2)) #x76))
  nil)

(defun z80-diff-test-expanded (cpu)
  (declare (type isa.z80::z80 cpu))
  ;; Directed multi-byte + branch suite at normal and tight mixed-T budgets
  (z80-diff-write-expanded)
  (let ((n0 (z80-diff-run cpu 0 #x76543210 +z80-diff-steps+ 200)))
    (z80-diff-save cpu n0))
  (z80-diff-check cpu (z80-diff-run cpu 1 #x76543210 +z80-diff-steps+ 200) 500)
  (z80-diff-check cpu (z80-diff-run cpu 1 #x76543210 +z80-diff-steps+ 19) 501)
  ;; Random mixed 1..3 byte + fallback runs
  (dotimes (i 8)
    (let ((seed (+ #x30300000 (* i 7919))))
      (declare (type u64 seed))
      (z80-diff-write-mixed seed)
      (let ((n0 (z80-diff-run cpu 0 seed +z80-diff-steps+ 228)))
        (z80-diff-save cpu n0))
      (z80-diff-check cpu (z80-diff-run cpu 1 seed +z80-diff-steps+ 228) (+ 510 i))
      (z80-diff-check cpu (z80-diff-run cpu 1 seed +z80-diff-steps+ 13) (+ 520 i))))
  ;; Boundary straddle: LD HL, 1234h across code boundary #x3FFF/#x4000
  (setf (aref *z80-mem* #x3FFE) #x21 (aref *z80-mem* #x3FFF) #x34
        (aref *z80-mem* #x4000) #x12 (aref *z80-mem* #x4001) #x76)
  (z80-diff-init-cpu cpu #xCAFE1234)
  (setf (isa.z80::z80-pc cpu) #x3FFE)
  (rec-reset)
  (setq *rec-enabled* 0)
  (isa.z80::z80-step-block-dt cpu 200 10)
  (z80-diff-save cpu 1)
  (z80-diff-init-cpu cpu #xCAFE1234)
  (setf (isa.z80::z80-pc cpu) #x3FFE)
  (rec-reset)
  (setq *rec-enabled* 1)
  (isa.z80::z80-step-block-dt cpu 200 10)
  (z80-diff-check cpu 1 530)
  nil)

(defun z80-diff-test ()
  "every program -> 0 when none differs"
  (let ((cpu *z80-diff-cpu*)
        (total-native 0)
        (total-blocks 0))
    (declare (type isa.z80::z80 cpu) (type u64 total-native total-blocks))
    ;; 1. Directed test of all 131 native opcodes (full budget + tight prefix-exit budget)
    (z80-diff-write-all-ops)
    (let ((n0 (z80-diff-run cpu 0 #x12345678 +z80-diff-steps+ 200)))
      (z80-diff-save cpu n0))
    (let ((n1 (z80-diff-run cpu 1 #x12345678 +z80-diff-steps+ 200)))
      (z80-diff-check cpu n1 0)
      (setq total-native (+ total-native (rec-ran-native))
            total-blocks (+ total-blocks *rec-entered*)))
    ;; Tight prefix-exit budget (17 T-states = at most 4 native ops per block entry)
    (let ((n1 (z80-diff-run cpu 1 #x12345678 +z80-diff-steps+ 17)))
      (z80-diff-check cpu n1 1)
      (setq total-native (+ total-native (rec-ran-native))
            total-blocks (+ total-blocks *rec-entered*)))
    (z80-diff-test-expanded cpu)
    ;; 2. Random mixed native + fallback programs
    (dotimes (i +z80-diff-nprogs+)
      (let ((seed (+ #x20260000 (* i 7919))))
        (declare (type u64 seed))
        (z80-diff-write-random seed)
        (let ((n0 (z80-diff-run cpu 0 seed +z80-diff-steps+ 228)))
          (z80-diff-save cpu n0))
        (let ((n1 (z80-diff-run cpu 1 seed +z80-diff-steps+ 228)))
          (z80-diff-check cpu n1 (+ 10 i))
          (setq total-native (+ total-native (rec-ran-native))
                total-blocks (+ total-blocks *rec-entered*)))))
    ;; 3. Cache invalidation check: rewrite opcode 0 from INC A (3Ch) to DEC A (3Dh)
    (setf (aref *z80-mem* 0) #x3C (aref *z80-mem* 1) #x76)
    (z80-diff-init-cpu cpu #xCAFEBABE)
    (rec-reset)
    (setq *rec-enabled* 1)
    (isa.z80::z80-step-block-dt cpu 200 10)
    (let ((a-inc (isa.z80::z80-a cpu)))
      (declare (type u8 a-inc))
      (setf (aref *z80-mem* 0) #x3D)
      (isa.z80::z80-rec-invalidate)
      (z80-diff-init-cpu cpu #xCAFEBABE)
      (isa.z80::z80-step-block-dt cpu 200 10)
      (when (/= (wrap 8 (- (isa.z80::z80-a cpu) a-inc)) #xFE)
        (setq *z80-diff-fails* (+ *z80-diff-fails* 1))
        (host-write-string "DIFFER invalidate") (host-newline)))
    (if (and (= *z80-diff-fails* 0) (> total-native 0) (> total-blocks 0))
        (progn (host-write-string "rec_z80_x86: OK") (host-newline) 0)
        (progn (host-write-string "rec_z80_x86: FAIL ") (host-write-udec *z80-diff-fails*)
               (host-write-string " native ") (host-write-udec total-native)
               (host-write-string " blocks ") (host-write-udec total-blocks)
               (host-newline) 1))))

(define-entry main "main" () (z80-diff-test))
