;;;; ucb.lisp - win32_ucb: a window's messages reach its procedure from inside the system calls (src/os/win32/nt/ucb.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No guest code runs: the test stands where KiUserCallbackDispatcher is, reads what it is given, and answers with
;;;; UCB-RETURN, as NtCallbackReturn does. It asks for each system call the messages in their order, what their
;;;; parameters point at, the thread's registers after the last, and the call's result.

(in-package :os.win32)

(defvar *t-fail* 0)
(defun t-check (what got want)
  (unless (eql got want)
    (incf *t-fail*)
    (format t "FAIL: ~A: got ~X, want ~X~%" what got want)))

(defconstant +t-dispatcher+ #x5000)
(defconstant +t-proc+ #x6000)
(defconstant +t-stub+ #x7000)
(defconstant +t-sp+ #x13FFF008)
(defun ucb-dispatcher () +t-dispatcher+)
(defparameter *surf-dirty* 0)          ; nt/surface.lisp's, which is not loaded
(defun surf-free (s) (declare (ignore s)) nil)
(defun surf-shown (s) (declare (ignore s)) nil)

(defmacro t-syscall (&body body)
  "a system call whose body is BODY, as SYSCALL-CALL runs it: its result in RAX when it returns at once"
  `(progn (cpu-set-sp +t-sp+)
          (mem-write 64 (- +t-sp+ 8) +t-stub+ :le)
          (cpu-set-pc 0)
          (cpu-set-reg 3 #x3333)
          (setq *cpu-rip-set* 0 *sys-in* 1)
          (cpu-set-ret (wrap 64 (progn ,@body)))
          (setq *sys-in* 0)
          (ucb-begin)))

(defun t-answer (v)
  "the callback ends with the LRESULT V: the registers it has used are not the system call's"
  (mem-write 64 #x8000 v :le)
  (cpu-set-reg 3 #x4444)
  (setq *cpu-rip-set* 0)
  (ucb-return #x8000 8 0))

(defun t-args () (nt-ptr (+ (cpu-sp) (nt-fact :callback :args))))
(defun t-field (at) (mem-read 32 (+ (t-args) at) :le))
(defun t-msg () (t-field (nt-at :win-proc :msg)))
(defun t-lparam () (nt-ptr (+ (t-args) (nt-at :win-proc :lparam))))

(defun t-expect (what answers)
  "the callbacks run with the messages of ANSWERS, ((MSG . RESULT) ...), then the system call has returned"
  (dolist (a answers)
    (t-check (format nil "~A: at the dispatcher for ~X" what (car a)) (cpu-pc) +t-dispatcher+)
    (t-check (format nil "~A: the stack's alignment" what) (logand (cpu-sp) 15) 0)
    (t-check (format nil "~A: the function" what) (mem-read 32 (+ (cpu-sp) (nt-fact :callback :id)) :le) 4)
    (t-check (format nil "~A: the message" what) (t-msg) (car a))
    (t-check (format nil "~A: the procedure" what) (nt-ptr (t-args)) +t-proc+)
    (t-answer (cdr a)))
  (t-check (format nil "~A: back in the stub" what) (cpu-pc) +t-stub+)
  (t-check (format nil "~A: the stack" what) (cpu-sp) +t-sp+)
  (t-check (format nil "~A: a kept register" what) (cpu-reg 3) #x3333)
  (dotimes (f +ucb-max+) (t-check (format nil "~A: frame ~D is free" what f) (aref *uf-used* f) 0)))

(defun t-create (parent style)
  (t-syscall
    (ucb-create-args #xABCDEF #x1400 0 parent 240 320 20 10 style #x9100 #x9200 0)
    (wnd-create 0 style #x9010 #x9000 10 20 320 240 parent 0 #x1400 #x1400 0)))

(obj-reset) (thread-reset) (vm-reset) (ucb-reset) (wnd-reset) (msg-reset) (disp-reset)
(setf (isa.x86:x86-gsbase *cpu*) +teb-base+)

;; the class "Tc", its name the UNICODE_STRING at 9010h, the title "W" at 9000h
(mem-write 16 #x9100 87 :le) (mem-write 16 #x9102 0 :le)
(mem-write 16 #x9000 2 :le) (mem-write 16 #x9002 4 :le) (mem-write 64 #x9008 #x9100 :le)
(mem-write 16 #x9200 84 :le) (mem-write 16 #x9202 99 :le) (mem-write 16 #x9204 0 :le)
(mem-write 16 #x9010 4 :le) (mem-write 16 #x9012 6 :le) (mem-write 64 #x9018 #x9200 :le)
(dotimes (i 10) (mem-write 64 (+ #x9300 (* 8 i)) 0 :le))
(mem-write 32 #x9300 80 :le) (mem-write 64 #x9308 +t-proc+ :le) (mem-write 64 #x9318 #x1400 :le)
(mem-write 64 #x9340 #x9200 :le)
(t-check "the class" (if (= (wnd-register #x9300 #x9010 0 0 0 0) 0) 0 1) 1)

;;; ---- a popup: made, its CREATESTRUCT, its rectangle ----
(t-create 0 +wnd-ws-popup+)
(t-check "CREATESTRUCT lpCreateParams" (nt-ptr (t-lparam)) #xABCDEF)
(t-check "CREATESTRUCT cx" (mem-read 32 (+ (t-lparam) 36) :le) 320)
(t-check "CREATESTRUCT lpszClass" (nt-ptr (+ (t-lparam) 64)) #x9200)
(t-check "the blob is above the arguments" (if (>= (t-lparam) (+ (t-args) (nt-at :win-proc :end))) 1 0) 1)
(t-check "the message's window" (nt-ptr (+ (t-args) 8)) #x22)
(t-expect "create" '((#x81 . 1) (#x83 . 0) (1 . 0) (5 . 0) (3 . 0)))
(t-check "create's result" (cpu-ret) #x22)

;;; ---- refused by WM_NCCREATE, and by WM_CREATE ----
(t-create 0 +wnd-ws-popup+)
(t-expect "refused at NCCREATE" '((#x81 . 0)))
(t-check "no window" (cpu-ret) 0)
(t-check "its slot is free" (wnd-slot #x24) +wnd-max+)
(t-create 0 +wnd-ws-popup+)
(t-expect "refused at CREATE" '((#x81 . 1) (#x83 . 0) (1 . #xFFFFFFFFFFFFFFFF)))
(t-check "no window" (cpu-ret) 0)

;;; ---- a message-only window is made, and never shown ----
(t-create +wnd-message+ 0)
(t-expect "message-only" '((#x81 . 1) (#x83 . 0) (1 . 0)))
(t-check "message-only: its handle" (cpu-ret) #x24)
(t-syscall (wnd-show #x24 +wnd-sw-show+))
(t-check "message-only: shown: no callback" (cpu-pc) 0)
(t-check "message-only: not visible" (wnd-visible (wnd-slot #x24)) 0)

;;; ---- DispatchMessage's result is the procedure's; a call inside a callback has callbacks of its own ----
(t-syscall (wnd-send #x22 #x400 7 9))
(t-check "the message's wParam" (nt-ptr (+ (t-args) (nt-at :win-proc :wparam))) 7)
(let ((pc (cpu-pc)) (sp (cpu-sp)))
  (cpu-set-sp (- sp #x208))
  (mem-write 64 (- (cpu-sp) 8) #x7777 :le)
  (setq *cpu-rip-set* 0 *sys-in* 1)
  (cpu-set-ret (wnd-send #x24 #x401 0 0))
  (setq *sys-in* 0)
  (ucb-begin)
  (t-check "the inner message" (t-msg) #x401)
  (t-answer 5)
  (t-check "the inner call's result" (cpu-ret) 5)
  (t-check "the inner call returns to its stub" (cpu-pc) #x7777)
  (cpu-set-pc pc) (cpu-set-sp sp))
(t-expect "the outer message" '((#x400 . #x123456789A)))
(t-check "the message's result" (cpu-ret) #x123456789A)

;;; ---- a callback left by an exception: the next system call above it drops its frame ----
(t-syscall (wnd-send #x22 #x402 0 0))
(cpu-set-sp (+ +t-sp+ #x100))
(mem-write 64 (- (cpu-sp) 8) +t-stub+ :le)
(setq *cpu-rip-set* 0 *sys-in* 1)
(cpu-set-ret (wnd-send #x22 #x403 0 0))
(setq *sys-in* 0)
(ucb-begin)
(t-check "after an unwind: the message" (t-msg) #x403)
(t-answer 1)
(dotimes (f +ucb-max+) (t-check "after an unwind: no frame is left" (aref *uf-used* f) 0))

;;; ---- a place that does not fit 32 bits is kept within them ----
(t-syscall (wnd-set-pos #x22 0 -2147483648 0 2147483647 10 +wnd-swp-nozorder+))
(t-expect "a far place" '((#x83 . 0) (#x47 . 0)))
(t-check "its width" (wnd-width (wnd-slot #x22)) 2147483647)
(t-syscall (wnd-set-pos #x22 0 0 0 64 32 0))
(t-expect "back" '((#x83 . 0) (#x47 . 0)))

;;; ---- DefWindowProc of WM_WINDOWPOSCHANGED tells the size and the place ----
(t-syscall (wnd-set-pos #x22 0 5 6 100 50 0))
(t-answer 0)
(let ((lp (t-lparam)))
  (t-check "WINDOWPOS cx" (mem-read 32 (+ lp 24) :le) 100)
  (t-check "WINDOWPOS's flags: both" (logand (mem-read 32 (+ lp 32) :le) #x1800) 0)
  (t-answer 0)
  (t-syscall (u32-def-wnd-proc #x22 #x47 0 lp 0)))
(t-expect "DefWindowProc" '((3 . 0) (5 . 0)))

;;; ---- destroyed: told while it is there, then gone ----
(t-syscall (wnd-destroy #x22))
(t-check "still a window" (if (= (wnd-slot #x22) +wnd-max+) 0 1) 1)
(t-expect "destroy" '((2 . 0) (#x82 . 0)))
(t-check "destroy's result" (cpu-ret) 1)
(t-check "gone" (wnd-slot #x22) +wnd-max+)

;;; ---- EnumDisplayMonitors ----
(t-syscall (disp-enum-monitors 0 0 #x6100 #x55))
(t-check "the monitor: the function" (mem-read 32 (+ (cpu-sp) (nt-fact :callback :id)) :le) 1)
(t-check "the monitor: the procedure" (nt-ptr (t-args)) #x6100)
(t-check "the monitor: its width" (t-field (+ (nt-at :enum-monitor :rect) 8)) 1024)
(t-check "the monitor: the lParam" (nt-ptr (+ (t-args) (nt-at :enum-monitor :lparam))) #x55)
(mem-write 32 #x8000 1 :le)
(setq *cpu-rip-set* 0)
(ucb-return #x8000 4 0)
(t-expect "the monitors" nil)
(t-check "EnumDisplayMonitors" (cpu-ret) 1)

;;; ---- outside a system call nothing is sent, and no callback ends ----
(t-check "no callback" (ucb-return 0 0 0) #xC0000258)
(t-check "no frame" (ucb-send #x24 #x400 0 0 0 0) 0)

(if (= *t-fail* 0)
    (format t "PASS: user callbacks~%")
    (format t "FAIL: ~D checks~%" *t-fail*))
