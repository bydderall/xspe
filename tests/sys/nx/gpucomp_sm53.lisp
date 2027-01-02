;;;; gpucomp_sm53.lisp - Maxwell SM53 CPU compute runner regression tests (gpucomp-sm53.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +code-va+ #x20000)
(defconstant +out-va+ #x50000)
(defconstant +ch+ 24)
(defconstant +sm53-sched-nop+ #x001FC000FC0007E0)
(defconstant +sm53-exit+ #xE30000000007000F)

(defun gput32 (gva v)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) v))
  (wmem-write 32 (ldb (byte 39 0) (gmmu-translate gva)) v))

(defun gget32 (gva)
  (declare (type (unsigned-byte 64) gva))
  (wmem-read 32 (ldb (byte 39 0) (gmmu-translate gva))))

(defun gput64 (gva w)
  (declare (type (unsigned-byte 64) gva w))
  (gput32 gva (ldb (byte 32 0) w))
  (gput32 (wrap 64 (+ gva 4)) (ldb (byte 32 32) w)))

(defun check= (label got want)
  (unless (= got want)
    (error "~A: expected #x~X (~D), got #x~X (~D)" label want want got got)))

(defun put-sm53-words (base insns)
  "Write 64-bit SM53 instruction words at BASE with scheduling words at indices 0, 4, 8, ..."
  (let ((wi 0))
    (dolist (w insns)
      (when (= (logand wi 3) 0)
        (gput64 (+ base (* wi 8)) +sm53-sched-nop+)
        (setq wi (1+ wi)))
      (gput64 (+ base (* wi 8)) w)
      (setq wi (1+ wi)))))

(defun launch-sm53-direct (code-va gx gy gz tx ty tz)
  (setf (aref *mx-launch-grid* 0) gx (aref *mx-launch-grid* 1) gy (aref *mx-launch-grid* 2) gz
        (aref *mx-launch-block* 0) tx (aref *mx-launch-block* 1) ty (aref *mx-launch-block* 2) tz
        *mx-launch-code* code-va
        *mx-launch-shared* 0
        *mx-launch-cb-on* 0
        *mx-launch-indirect-addr* 0
        (aref *mx-qmd* 0) 0)
  (mx-comp-launch present:*present* +ch+))

(defun setup-sm53 ()
  (maxwell-reset)
  (gmmu-map 0 +guest+ #x100000 0)
  (setf (present:pr-open present:*present*) 0))

;; Test 1: Undecoded 64-bit SM53 word must not trap on unsigned-byte 32 range check and must halt cleanly
(setup-sm53)
(check= "t1 sm53-decode(0) is -1" (isa.nvsass::sm53-decode 0) -1)
(gput32 +out-va+ #x12345678)
;; Slot 1: valid MOV32I + STG sentinel; Slot 3: undecoded 0 word; Slot 5: would overwrite sentinel if not halted
(put-sm53-words
 +code-va+
 (list (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::mov32i :rd 1 :imm32 +out-va+ :pred 7)
       (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::mov32i :rd 2 :imm32 #x5A5A5A5A :pred 7)
       (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 2 :ra 1 :offset 0 :size 4 :pred 7)
       0
       (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::mov32i :rd 2 :imm32 #xDEADDEAD :pred 7)
       (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 2 :ra 1 :offset 0 :size 4 :pred 7)
       +sm53-exit+))
(launch-sm53-direct +code-va+ 1 1 1 4 1 1)
(check= "t1 halted before overwrite" (gget32 +out-va+) #x5A5A5A5A)
;; Word index 5 is the 4th instruction (indices: 0=sched, 1=mov, 2=mov, 3=stg, 4=sched, 5=undecoded 0)
(check= "t1 cached undecoded sentinel" (aref (mxc-prog-op *mx-comp*) 5) #xFFFFFFFE)

;; Test 2: SM53 CPU compute VOTE (ANY + ALL) and SHFL.BFLY across 4 active lanes
(setup-sm53)
(dotimes (i 16) (gput32 (+ +out-va+ (* i 4)) 0))
(put-sm53-words
 +code-va+
 (list
  ;; r0 = tid.x (0..3)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::s2r :rd 0 :sr #x21 :pred 7)
  ;; r1 = tid.x + 10 (10, 11, 12, 13)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd32i :rd 1 :ra 0 :imm32 10 :pred 7)
  ;; r6 = tid.x & 1; P0 = (r6 == 0) -> true on lanes 0, 2; false on lanes 1, 3
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::lop32i :rd 6 :ra 0 :imm32 1 :op 0 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::isetp-r
                   :ra 6 :rb 255 :cmp 2 :signed 0 :pred-s 7 :pred-d 0 :pred-dn 7 :pred 7)
  ;; VOTE.ANY P1, R2, P0 -> R2 = #b0101 (5), P1 = 1
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::vote :rd 2 :f48w2 1 :f45w3 1 :b42 0 :f39w3 0 :pred 7)
  ;; VOTE.ALL P2, R3, P0 -> R3 = #b0101 (5), P2 = 0
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::vote :rd 3 :f48w2 0 :f45w3 2 :b42 0 :f39w3 0 :pred 7)
  ;; SHFL.BFLY P3, R4, R1, 1, #x1F -> lanes get (11, 10, 13, 12), P3 = 1
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::shfl
                   :rd 4 :ra 1 :rb 1 :b28 1 :b29 1 :f30w2 3 :f34w13 #x1F :f48w3 3 :pred 7)
  ;; Pack P1 | (P2 << 1) | (P3 << 2) into R5 (expect 1 | 0 | 4 = 5)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::mov32i :rd 5 :imm32 0 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::mov32i :rd 5 :imm32 1 :pred 1)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd32i :rd 5 :ra 5 :imm32 2 :pred 2)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd32i :rd 5 :ra 5 :imm32 4 :pred 3)
  ;; r8 = +out-va+ + (tid.x * 4)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd-r :rd 7 :ra 0 :rb 0 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd-r :rd 7 :ra 7 :rb 7 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::iadd32i :rd 8 :ra 7 :imm32 +out-va+ :pred 7)
  ;; Store R2 (ballot), R3 (ballot), R4 (shfl), R5 (preds)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 2 :ra 8 :offset 0 :size 4 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 3 :ra 8 :offset #x10 :size 4 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 4 :ra 8 :offset #x20 :size 4 :pred 7)
  (core:isa-encode 'isa.nvsass::sm53 'isa.nvsass::stg :rd 5 :ra 8 :offset #x30 :size 4 :pred 7)
  +sm53-exit+))
(launch-sm53-direct +code-va+ 1 1 1 4 1 1)
(dotimes (l 4)
  (check= (format nil "t2 vote.any ballot[~D]" l) (gget32 (+ +out-va+ (* l 4))) #b0101)
  (check= (format nil "t2 vote.all ballot[~D]" l) (gget32 (+ +out-va+ #x10 (* l 4))) #b0101)
  (check= (format nil "t2 shfl.bfly[~D]" l) (gget32 (+ +out-va+ #x20 (* l 4))) (+ (logxor l 1) 10))
  (check= (format nil "t2 preds[~D]" l) (gget32 (+ +out-va+ #x30 (* l 4))) 5))
(check= "t2 warp lanes cleared" core:*shade-warp-lanes* 0)
(check= "t2 shfl lanes cleared" isa.nvsass::*sm53-shfl-lanes* 0)

(format t "PASS: nx_gpucomp_sm53~%")
