;;;; ucb.lisp - the user callbacks: a system call that calls the program's window procedure on its way
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Wine's win32u calls user32.dll in the middle of a system call (KeUserModeCallback, [WINESRC]
;;;; dlls/ntdll/unix/signal_x86_64.c, signal_i386.c, signal_arm64.c): the thread goes on at ntdll's
;;;; KiUserCallbackDispatcher, whose stack holds the arguments, their length, the function's number in the PEB's
;;;; KernelCallbackTable and the interrupted context (the target's :callback, model/). The function ends with
;;;; NtCallbackReturn, and the system call goes on.
;;;;
;;;; Nothing runs under a callback here: a system call does its work, and puts what the program has to hear of in a
;;;; frame (UCB-SEND: a message for a window's procedure; UCB-MONITOR: a monitor for EnumDisplayMonitors). When the
;;;; body has returned (UCB-BEGIN, from SYSCALL-CALL), the registers of the call's return go to the frame and the
;;;; frame's entries are called one after the other, each from the NtCallbackReturn of the one before. After the last,
;;;; the thread returns from the system call with the frame's result. So a callback may block, be switched away from,
;;;; and make system calls with callbacks of their own.
;;;;
;;;; An entry's AFTER says what its result does: nothing, the call's result, or one of window creation's steps
;;;; ([WINESRC] dlls/win32u/window.c, NtUserCreateWindowEx).
;;;;
;;;; A virtual user32.dll (dll/user32.lisp) calls the procedures itself: there is no frame outside a system call
;;;; (*SYS-IN*), and UCB-SEND does nothing there.
;;;;
;;;; Not made, each said once: a message to a window of another thread runs on the thread that sends it; the hooks.

(in-package :os.win32)

(defconstant +ucb-max+ 256 "frames, of every thread together")
(defconstant +ucb-entries+ 64 "the callbacks of one system call")
(defconstant +ucb-none+ +ucb-max+)

;; KernelCallbackTable's numbers ([WINESRC] include/ntuser.h, ALL_USER32_CALLBACKS, in order)
(defconstant +ucb-id-monitor+ 1)         ; NtUserCallEnumDisplayMonitor
(defconstant +ucb-id-winproc+ 4)         ; NtUserCallWinProc

;; an entry's kind: what its message's lParam is
(defconstant +ucb-plain+ 0)              ; the lParam as it is given
(defconstant +ucb-create+ 1)             ; a CREATESTRUCT of the call's arguments (UCB-CREATE-ARGS)
(defconstant +ucb-rect+ 2)               ; the window's rectangle, on the screen (WM_NCCALCSIZE with wParam 0)
(defconstant +ucb-pos+ 3)                ; a WINDOWPOS of the window's rectangle, the lParam its flags
(defconstant +ucb-enum+ 4)               ; no message: EnumDisplayMonitors' procedure
(defconstant +ucb-free+ 5)               ; no callback: the window is freed

;; what an entry's result does
(defconstant +ucb-ignore+ 0)
(defconstant +ucb-result+ 1)             ; it is the system call's
(defconstant +ucb-nccreate+ 2)           ; 0: no window is made
(defconstant +ucb-oncreate+ 3)           ; -1: no window is made

(defconstant +ucb-cs+ 12)                ; words of a creation's arguments

(declaim (type u8 *sys-in*) (type u32 *ucb-open* *ucb-said*)
         (type (simple-array u32 (#.+max-threads+)) *ucb-top*)
         (type (simple-array u8 (#.+ucb-max+)) *uf-used*)
         (type (simple-array u32 (#.+ucb-max+)) *uf-prev* *uf-n* *uf-i*)
         (type (simple-array u64 (#.+ucb-max+)) *uf-pc* *uf-sp* *uf-result*)
         (type (simple-array u64 (#.(* +cpu-gprs+ +ucb-max+))) *uf-gpr*)
         (type (simple-array u64 (#.(* +ucb-cs+ +ucb-max+))) *uf-cs*)
         (type (simple-array u32 (#.(* +ucb-entries+ +ucb-max+))) *ue-kind* *ue-after* *ue-msg*)
         (type (simple-array u64 (#.(* +ucb-entries+ +ucb-max+))) *ue-hwnd* *ue-wp* *ue-lp*))
(defparameter *sys-in* 0 "1 while a system call's body runs (SYSCALL-CALL)")
(defparameter *ucb-open* +ucb-none+ "the frame that the running body fills")
(defparameter *ucb-said* 0)
(defparameter *ucb-top* (make-array +max-threads+ :element-type 'u32 :initial-element +ucb-none+))  ; a thread's last frame
(defparameter *uf-used* (make-array +ucb-max+ :element-type 'u8 :initial-element 0))
(defparameter *uf-prev* (make-array +ucb-max+ :element-type 'u32 :initial-element +ucb-none+))
(defparameter *uf-n* (make-array +ucb-max+ :element-type 'u32 :initial-element 0))          ; the entries
(defparameter *uf-i* (make-array +ucb-max+ :element-type 'u32 :initial-element 0))          ; the entry that runs
(defparameter *uf-pc* (make-array +ucb-max+ :element-type 'u64 :initial-element 0))
(defparameter *uf-sp* (make-array +ucb-max+ :element-type 'u64 :initial-element 0))
(defparameter *uf-result* (make-array +ucb-max+ :element-type 'u64 :initial-element 0))
(defparameter *uf-gpr* (make-array (* +cpu-gprs+ +ucb-max+) :element-type 'u64 :initial-element 0))
(defparameter *uf-cs* (make-array (* +ucb-cs+ +ucb-max+) :element-type 'u64 :initial-element 0))
(defparameter *ue-kind* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u32 :initial-element 0))
(defparameter *ue-after* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u32 :initial-element 0))
(defparameter *ue-msg* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u32 :initial-element 0))
(defparameter *ue-hwnd* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u64 :initial-element 0))
(defparameter *ue-wp* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u64 :initial-element 0))
(defparameter *ue-lp* (make-array (* +ucb-entries+ +ucb-max+) :element-type 'u64 :initial-element 0))

(defmacro ucb-say-once (bit &rest items)
  `(when (= (logand *ucb-said* ,bit) 0)
     (setq *ucb-said* (logior *ucb-said* ,bit))
     (say 1 ,@items)))

(defun ucb-reset ()
  (dotimes (i +max-threads+) (setf (aref *ucb-top* i) +ucb-none+))
  (dotimes (f +ucb-max+) (setf (aref *uf-used* f) 0))
  (setq *sys-in* 0 *ucb-open* +ucb-none+ *ucb-said* 0)
  nil)

;;; ---- the frame that a system call's body fills --------------------------------------------------------------

(defun ucb-open ()
  "the running system call's frame, made when it has none; +UCB-NONE+ outside a system call, or with no frame left"
  (when (and (= *sys-in* 1) (= *ucb-open* +ucb-none+))
    (let ((f +ucb-none+))
      (declare (type u32 f))
      (dotimes (k +ucb-max+) (when (and (= f +ucb-none+) (= (aref *uf-used* k) 0)) (setq f k)))
      (if (= f +ucb-none+)
          (ucb-say-once 1 "win32: the user callbacks are " (udec +ucb-max+) " deep: one more is not called")
          (setf (aref *uf-used* f) 1 (aref *uf-n* f) 0 (aref *uf-i* f) 0 *ucb-open* f))))
  *ucb-open*)

(defun ucb-add (kind after hwnd msg wp lp)
  "one more entry in the running system call's frame -> 1, 0 when there is no frame or no room"
  (declare (type u32 kind after msg) (type u64 hwnd wp lp))
  (let ((f (ucb-open)))
    (declare (type u32 f))
    (cond ((= f +ucb-none+) 0)
          ((= (aref *uf-n* f) +ucb-entries+)
           (ucb-say-once 2 "win32: a system call has more than " (udec +ucb-entries+) " callbacks: message "
                         (hex msg 4) " is not sent")
           0)
          (t (let ((e (+ (* f +ucb-entries+) (aref *uf-n* f))))
               (declare (type u32 e))
               (setf (aref *ue-kind* e) kind (aref *ue-after* e) after (aref *ue-msg* e) msg
                     (aref *ue-hwnd* e) hwnd (aref *ue-wp* e) wp (aref *ue-lp* e) lp
                     (aref *uf-n* f) (+ (aref *uf-n* f) 1))
               1)))))

(defun ucb-send (hwnd msg wp lp kind after)
  "the message MSG for the procedure of the window HWND, called when the system call's body has returned -> 1, 0 when
   it is not (UCB-ADD)"
  (declare (type u64 hwnd wp lp) (type u32 msg kind after))
  (ucb-add kind after hwnd msg wp lp))

(defun ucb-free-window (hwnd)
  "the window HWND freed after the messages before this entry ([WINESRC] dlls/win32u/window.c, NtUserDestroyWindow)"
  (declare (type u64 hwnd))
  (ucb-add +ucb-free+ +ucb-ignore+ hwnd 0 0 0))

(defun ucb-monitor (proc lparam)
  "the monitor for the MONITORENUMPROC PROC, whose BOOL is the system call's result"
  (declare (type u64 proc lparam))
  (ucb-add +ucb-enum+ +ucb-result+ 0 0 proc lparam))

(defmacro ucb-cs (f i) "word I of the creation's arguments of frame F" `(aref *uf-cs* (+ (* ,f +ucb-cs+) ,i)))

(defun ucb-create-args (params instance menu parent cy cx y x style name class ex-style)
  "the CREATESTRUCT of the running NtUserCreateWindowEx, its fields in their order"
  (declare (type u64 params instance menu parent name class) (type s32 cy cx y x) (type u32 style ex-style))
  (let ((f (ucb-open)))
    (declare (type u32 f))
    (when (/= f +ucb-none+)
      (setf (ucb-cs f 0) params (ucb-cs f 1) instance (ucb-cs f 2) menu (ucb-cs f 3) parent
            (ucb-cs f 4) (wrap 32 cy) (ucb-cs f 5) (wrap 32 cx) (ucb-cs f 6) (wrap 32 y) (ucb-cs f 7) (wrap 32 x)
            (ucb-cs f 8) style (ucb-cs f 9) name (ucb-cs f 10) class (ucb-cs f 11) ex-style))
    nil))

;;; ---- an entry called ----------------------------------------------------------------------------------------

(defun ucb-proc-params (at proc hwnd msg wp lp ansi mapping)
  "the struct win_proc_params at AT ([WINESRC] include/ntuser.h; dlls/win32u/class.c, get_winproc_params: no handle of
   a procedure is given out, so both procedures are the one): ANSI the message's, and the procedure takes the same"
  (declare (type u64 at proc hwnd wp lp) (type u32 msg ansi mapping))
  (nt-set-ptr (+ at (nt-at :win-proc :func)) proc)
  (nt-set-ptr (+ at (nt-at :win-proc :hwnd)) hwnd)
  (mem-write 32 (+ at (nt-at :win-proc :msg)) msg :le)
  (nt-set-ptr (+ at (nt-at :win-proc :wparam)) wp)
  (nt-set-ptr (+ at (nt-at :win-proc :lparam)) lp)
  (let ((s (wnd-slot hwnd)))
    (declare (type u32 s))
    (mem-write 32 (+ at (nt-at :win-proc :ansi)) ansi :le)
    (mem-write 32 (+ at (nt-at :win-proc :ansi-dst)) (if (= s +wnd-max+) ansi (aref *wn-ansi* s)) :le))
  (mem-write 32 (+ at (nt-at :win-proc :mapping)) mapping :le)
  (mem-write 32 (+ at (nt-at :win-proc :dpi-context)) (wrap 32 (wnd-process-dpi-value)) :le)
  (nt-set-ptr (+ at (nt-at :win-proc :proc-a)) proc)
  (nt-set-ptr (+ at (nt-at :win-proc :proc-w)) proc)
  nil)

(defconstant +ucb-blob+ 96 "the bytes below the interrupted stack for a CREATESTRUCT, a RECT or a WINDOWPOS")

(defun ucb-blob-put (f e at)
  "what entry E's lParam points at, written at AT -> the lParam"
  (declare (type u32 f e) (type u64 at))
  (let* ((kind (aref *ue-kind* e)) (hwnd (aref *ue-hwnd* e)) (s (wnd-slot hwnd)))
    (declare (type u32 kind s) (type u64 hwnd))
    (cond
      ((= kind +ucb-create+)
       ;; four words, four ints, the style, two pointers, the extended style
       (let ((w (nt-fact-word-bytes)))
         (declare (type u32 w))
         (dotimes (i 4) (nt-set-ptr (+ at (* w i)) (ucb-cs f i)))
         (dotimes (i 5) (mem-write 32 (+ at (* 4 w) (* 4 i)) (wrap 32 (ucb-cs f (+ 4 i))) :le))
         (let ((p (+ at (nt-case (:word64 56) (t 36)))))
           (declare (type u64 p))
           (nt-set-ptr p (ucb-cs f 9))
           (nt-set-ptr (+ p w) (ucb-cs f 10))
           (mem-write 32 (+ p (* 2 w)) (wrap 32 (ucb-cs f 11)) :le)))
       at)
      ((= s +wnd-max+) (aref *ue-lp* e))
      ((= kind +ucb-rect+)
       (wnd-put-rect at (aref *wn-left* s) (aref *wn-top* s) (aref *wn-right* s) (aref *wn-bottom* s))
       at)
      ((= kind +ucb-pos+)
       (let ((p (+ at (* 2 (nt-fact-word-bytes)))))
         (declare (type u64 p))
         (nt-set-ptr at hwnd)
         (nt-set-ptr (+ at (nt-fact-word-bytes)) 0)
         (mem-write 32 p (wrap 32 (aref *wn-left* s)) :le)
         (mem-write 32 (+ p 4) (wrap 32 (aref *wn-top* s)) :le)
         (mem-write 32 (+ p 8) (wrap 32 (wnd-width s)) :le)
         (mem-write 32 (+ p 12) (wrap 32 (wnd-height s)) :le)
         (mem-write 32 (+ p 16) (wrap 32 (aref *ue-lp* e)) :le))
       at)
      (t (aref *ue-lp* e)))))

;; a test with no ntdll.dll defines it again (tests/os/win32/ucb.lisp)
(declaim (notinline ucb-dispatcher))
(defun ucb-dispatcher ()
  "where the thread goes on for a callback: ntdll's KiUserCallbackDispatcher"
  (wine-export "KiUserCallbackDispatcher"))

(defun ucb-enter (f e)
  "the thread goes on at KiUserCallbackDispatcher for entry E of frame F (KeUserModeCallback)"
  (declare (type u32 f e))
  (let* ((sp (aref *uf-sp* f))
         (enum (if (= (aref *ue-kind* e) +ucb-enum+) 1 0))
         (len (if (= enum 1) (nt-at :enum-monitor :end) (nt-at :win-proc :end)))
         (blob (logand (- sp +ucb-blob+) (lognot 15)))
         (st (logand (- blob len (nt-fact :callback :size) (nt-fact :callback :below))
                     (lognot (- (nt-fact :callback :align) 1))))
         (at (+ st (nt-fact :callback :size))))
    (declare (type u64 sp blob st at) (type u32 enum len))
    (if (= enum 1)
        (progn (nt-set-ptr at (aref *ue-wp* e))
               (nt-set-ptr (+ at (nt-at :enum-monitor :monitor)) +disp-monitor+)
               (nt-set-ptr (+ at (nt-at :enum-monitor :hdc)) 0)
               (disp-mon-rect-put (+ at (nt-at :enum-monitor :rect)))
               (nt-set-ptr (+ at (nt-at :enum-monitor :lparam)) (aref *ue-lp* e)))
        (let ((s (wnd-slot (aref *ue-hwnd* e))))
          (declare (type u32 s))
          (ucb-proc-params at (if (= s +wnd-max+) 0 (aref *wn-proc* s)) (aref *ue-hwnd* e) (aref *ue-msg* e)
                           (aref *ue-wp* e) (ucb-blob-put f e blob) (if (= s +wnd-max+) 0 (aref *wn-ansi* s)) 1)))
    (nt-set-ptr (+ st (nt-fact :callback :args)) at)
    (mem-write 32 (+ st (nt-fact :callback :len)) len :le)
    (mem-write 32 (+ st (nt-fact :callback :id)) (if (= enum 1) +ucb-id-monitor+ +ucb-id-winproc+) :le)
    (nt-set-ptr (+ st (nt-fact :callback :pc)) (aref *uf-pc* f))
    (nt-set-ptr (+ st (nt-fact :callback :sp)) sp)
    (nt-case (:arm64 (nt-set-ptr (+ st (nt-fact :callback :lr)) (aref *uf-pc* f))) (t nil))
    (cpu-set-sp st)
    (cpu-set-pc (ucb-dispatcher))
    (setq *cpu-rip-set* 1)
    nil))

(defun ucb-finish (f)
  "the thread returns from the system call of frame F with its result"
  (declare (type u32 f))
  (dotimes (r +cpu-gprs+) (cpu-set-reg r (aref *uf-gpr* (+ (* f +cpu-gprs+) r))))
  (cpu-set-sp (aref *uf-sp* f))
  (cpu-set-pc (aref *uf-pc* f))
  (cpu-set-ret (aref *uf-result* f))
  (setf (aref *uf-used* f) 0 (aref *ucb-top* *thr-cur*) (aref *uf-prev* f))
  (setq *cpu-rip-set* 1)
  nil)

(defun ucb-go (f)
  "frame F's next callback, or the end of its system call"
  (declare (type u32 f))
  (let ((go 1))
    (declare (type u8 go))
    (loop while (= go 1)
          do (if (>= (aref *uf-i* f) (aref *uf-n* f))
                 (progn (setq go 0) (ucb-finish f))
                 (let* ((e (+ (* f +ucb-entries+) (aref *uf-i* f))) (s (wnd-slot (aref *ue-hwnd* e))))
                   (declare (type u32 e s))
                   (cond ((= (aref *ue-kind* e) +ucb-free+)
                          (when (/= s +wnd-max+) (wnd-destroy-tree s))
                          (setf (aref *uf-i* f) (+ (aref *uf-i* f) 1)))
                         ;; a callback before this one destroyed the window
                         ((and (/= (aref *ue-kind* e) +ucb-enum+) (or (= s +wnd-max+) (= (aref *wn-proc* s) 0)))
                          (setf (aref *uf-i* f) (+ (aref *uf-i* f) 1)))
                         (t (setq go 0) (ucb-enter f e))))))
    nil))

(defun ucb-drop (i sp)
  "thread I's frames whose system calls it has left without NtCallbackReturn (an exception unwound the stack past them):
   those below SP"
  (declare (type u32 i) (type u64 sp))
  (loop while (and (/= (aref *ucb-top* i) +ucb-none+) (< (aref *uf-sp* (aref *ucb-top* i)) sp))
        do (let ((f (aref *ucb-top* i)))
             (declare (type u32 f))
             (setf (aref *uf-used* f) 0 (aref *ucb-top* i) (aref *uf-prev* f))))
  nil)

(defun ucb-begin ()
  "a system call's body has returned: its frame, when it made one, begins. A call that blocked is made again, and one
   that set the registers itself (NtContinue) does not return: their frames are dropped"
  (let ((f *ucb-open*))
    (declare (type u32 f))
    (when (/= f +ucb-none+)
      (setq *ucb-open* +ucb-none+)
      (if (or (= *cpu-rip-set* 1) (= *cpu-stopped* 1))
          (setf (aref *uf-used* f) 0)
          (let ((i *thr-cur*))
            (declare (type u32 i))
            (ucb-drop i (cpu-sp))
            (dotimes (r +cpu-gprs+) (setf (aref *uf-gpr* (+ (* f +cpu-gprs+) r)) (cpu-reg r)))
            ;; the thunk's return: into the stub, whose own return address is above it; arm64's returns to the caller
            (setf (aref *uf-pc* f) (nt-case ((:x64 :x86) (nt-ptr (- (cpu-sp) (nt-fact-word-bytes)))) (t (cpu-reg 30)))
                  (aref *uf-sp* f) (cpu-sp)
                  (aref *uf-result* f) (cpu-ret)
                  (aref *uf-prev* f) (aref *ucb-top* i)
                  (aref *ucb-top* i) f)
            (ucb-go f))))
    nil))

(defun ucb-return (ret len status)
  "NtCallbackReturn: the callback's result, LEN bytes at RET, when STATUS is a success -> STATUS_NO_CALLBACK_ACTIVE
   outside a callback; else it does not return"
  (declare (type u64 ret) (type u32 len status))
  (let ((f (aref *ucb-top* *thr-cur*)))
    (declare (type u32 f))
    (if (= f +ucb-none+)
        #xC0000258
        (let* ((e (+ (* f +ucb-entries+) (aref *uf-i* f))) (after (aref *ue-after* e))
               (enum (= (aref *ue-kind* e) +ucb-enum+))
               (v (cond ((/= status 0) 0)
                        (enum (if (and (= len 4) (/= ret 0)) (mem-read 32 ret :le) 0))        ; its BOOL
                        ((or (= ret 0) (< len (nt-fact-word-bytes))) 0)
                        (t (nt-ptr ret)))))
          (declare (type u32 e after) (type u64 v))
          (setf (aref *uf-i* f) (+ (aref *uf-i* f) 1))
          (cond ((= after +ucb-result+) (setf (aref *uf-result* f) v))
                ((or (and (= after +ucb-nccreate+) (= v 0))
                     (and (= after +ucb-oncreate+) (= (wrap 32 v) #xFFFFFFFF)))
                 (let ((s (wnd-slot (aref *ue-hwnd* e))))
                   (declare (type u32 s))
                   (say 2 "win32: the window's procedure refuses message " (hex (aref *ue-msg* e) 4) ": no window is made")
                   (when (/= s +wnd-max+) (wnd-destroy-tree s))
                   (setf (aref *uf-result* f) 0 (aref *uf-i* f) (aref *uf-n* f)))))
          (ucb-go f)
          0))))

(defun ucb-thread-end (i)
  "thread I has ended: its frames are free"
  (declare (type u32 i))
  (ucb-drop i #xFFFFFFFFFFFFFFFF)
  nil)
