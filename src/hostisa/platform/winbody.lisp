;;;; winbody.lisp - Win32 platform shared host state and constant/no-op DEFHOST bodies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declares state shared with tools/ctil/resolute/win32/win32.c once in Lisp via DEFINE-HOST-VAR
;;;; (sched_held, code_chain, control_arg) and folds Win32 constants and no-ops
;;;; directly into the lowered kit.

(in-package :core)

(declaim (type u8 *host-sched-held*)
         (type u64 *host-control-arg*)
         (type host-code-chain *host-code-chain*))

(defvar *host-sched-held* 0)
(define-host-var *host-sched-held* "sched_held" :tls t)

(defvar *host-code-chain* (make-host-code-chain))
(define-host-var *host-code-chain* "code_chain" :tls t)

(defvar *host-control-arg* 0)
(define-host-var *host-control-arg* "control_arg")

(defhost-if "HOST-SCHED-HELD" () *host-sched-held*)
(defhost-if "HOST-REC-PENDING-SET" (cell pc gen)
  (setf (host-code-chain-pending-cell *host-code-chain*) cell
        (host-code-chain-pending-pc *host-code-chain*) pc
        (host-code-chain-pending-gen *host-code-chain*) gen)
  nil)
(defhost-if "HOST-REC-PENDING-CELL" () (host-code-chain-pending-cell *host-code-chain*))
(defhost-if "HOST-REC-PENDING-PC" () (host-code-chain-pending-pc *host-code-chain*))
(defhost-if "HOST-REC-PENDING-GEN" () (host-code-chain-pending-gen *host-code-chain*))
(defhost-if "HOST-CODE-CHAIN-NATIVE" () (host-code-chain-native *host-code-chain*))
(defhost-if "HOST-CODE-CHAIN-PROBED" () (host-code-chain-probed *host-code-chain*))
(defhost-if "HOST-CODE-LINK-PROBE-SET" (cell v) nil)
(defhost-if "HOST-CONTROL-ARG" () *host-control-arg*)

;; Win32 constants and no-ops.
(defhost-if "HOST-STOP-REQUESTED" () 0)
(defhost-if "HOST-MEM-GUARD" (ea size on) -1)
(defhost-if "HOST-FS-NAME-MAX" () 255)
(defhost-if "HOST-HAND-CLOSE" () 0)
(defhost-if "HOST-SYNTH-OPEN" (chip) 0)
(defhost-if "HOST-SYNTH-PENDING" () 0)
(defhost-if "HOST-SYNTH-WRITE" (reg val frame) nil)
(defhost-if "HOST-FILE-CHMOD-EXEC" (path len) 0)
(defhost-if "HOST-FMEM-DISPLAY" (from size) nil)

;;; ---- local time offset via Win32 TZ APIs (#4166) -----------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun wb-abi-get (key)
    (let ((m (find-model 'host-os nil)))
      (and m (getf (getf m :abi) key))))
  (defun wb-has-tz-p ()
    (and (wb-abi-get :st-size) (wb-abi-get :ft-size)
         (wb-abi-get :tzi-size) (wb-abi-get :tzi-bias-off))))

(declaim (type u8 *win-tz-said*))
(defvar *win-tz-said* 0)

(defmacro wb-define-local-offset ()
  (if (wb-has-tz-p)
      (let* ((st-sz (wb-abi-get :st-size))
             (ft-sz (wb-abi-get :ft-size))
             (tzi-sz (wb-abi-get :tzi-size))
             (bias-off (wb-abi-get :tzi-bias-off))
             (off-ft-loc ft-sz)
             (off-st-utc (+ off-ft-loc ft-sz))
             (off-st-loc (+ off-st-utc st-sz))
             (off-tzi (+ off-st-loc st-sz))
             (total (+ off-tzi tzi-sz)))
        `(progn
           (defos-call win-ft-to-st "FileTimeToSystemTime" ((ft :ptr) (st :ptr)) s32 :conv :stdcall :effects (:writes t))
           (defos-call win-st-to-local "SystemTimeToTzSpecificLocalTime" ((tzi :ptr) (utc :ptr) (loc :ptr)) s32 :conv :stdcall :effects (:writes t))
           (defos-call win-st-to-ft "SystemTimeToFileTime" ((st :ptr) (ft :ptr)) s32 :conv :stdcall :effects (:writes t))
           (defos-call win-get-tzi-year "GetTimeZoneInformationForYear" ((yr u16) (dtzi :ptr) (tzi :ptr)) s32 :conv :stdcall :effects (:writes t))
           (declaim (type (simple-array u8 (,total)) *win-tz-buf*))
           (defvar *win-tz-buf* (make-array ,total :element-type 'u8 :initial-element 0))
           (defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
             (let ((ft-utc (wrap 64 (* (+ utc-sec 11644473600) 10000000)))
                   (p-ft-utc (host-buf-addr *win-tz-buf* 0))
                   (p-ft-loc (host-buf-addr *win-tz-buf* ,off-ft-loc))
                   (p-st-utc (host-buf-addr *win-tz-buf* ,off-st-utc))
                   (p-st-loc (host-buf-addr *win-tz-buf* ,off-st-loc))
                   (p-tzi (host-buf-addr *win-tz-buf* ,off-tzi)))
               (declare (type u64 ft-utc p-ft-utc p-ft-loc p-st-utc p-st-loc p-tzi))
               (host-poke64 p-ft-utc ft-utc)
               (if (and (/= (win-ft-to-st p-ft-utc p-st-utc) 0)
                        (/= (win-st-to-local 0 p-st-utc p-st-loc) 0)
                        (/= (win-st-to-ft p-st-loc p-ft-loc) 0))
                   (let* ((ft-loc (host-peek64 p-ft-loc))
                          (off-sec (truncate (- (sext 64 ft-loc) (sext 64 ft-utc)) 10000000))
                          (wyear (host-peek16 p-st-utc))
                          (dst 0))
                     (declare (type u64 ft-loc) (type s64 off-sec) (type u16 wyear) (type u8 dst))
                     (when (/= (win-get-tzi-year wyear 0 p-tzi) 0)
                       (let ((std-off (- (* (sext 32 (host-peek32 (+ p-tzi ,bias-off))) 60))))
                         (declare (type s64 std-off))
                         (when (/= off-sec std-off) (setq dst 1))))
                     (sext 64 (logior (logand (wrap 64 off-sec) #xFFFFFFFF)
                                      (if (/= dst 0) (ash 1 32) 0))))
                   (progn
                     (when (= *win-tz-said* 0)
                       (setq *win-tz-said* 1)
                       (host-write-string "time: Win32 local-time conversion failed: using UTC (0)")
                       (host-newline))
                     0))))))
      '(defhost-if "HOST-LOCAL-OFFSET" (utc-sec)
         (declare (ignore utc-sec))
         (when (= *win-tz-said* 0)
           (setq *win-tz-said* 1)
           (host-write-string "time: this host cannot report its local time offset: using UTC (0)")
           (host-newline))
         0)))

(wb-define-local-offset)
