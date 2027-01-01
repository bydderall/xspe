;;;; tests/os/clr/sys.lisp - what needs a system: the console, the clock, time, tasks, locks; and its refusals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

;;; with no system each is refused
(chk= "no-clock" (call "System.DateTime" "get_UtcNow" ()) '(:exc "PlatformNotSupportedException"))
(chk= "no-console" (call "System.Console" "WriteLine" '(:string) (str "x")) '(:exc "IOException"))
(chk= "no-thread" (call "System.Threading.Thread" "Start" () (new "System.Threading.Thread" '("System.Threading.ThreadStart")
                                                                  (a-delegate "System.Threading.ThreadStart" "System.GC" "Collect" ())))
      '(:exc "PlatformNotSupportedException"))
(chk= "no-file" (call "System.IO.File" "ReadAllText" '(:string) (str "a.txt")) '(:exc "IOException"))

;;; a console whose output is kept, and a clock that a pause moves
(defvar *out* nil)
(defvar *usec* 1000)
(defun clr-os-write (stream ea n)
  (push (list stream (coerce (loop for i below n collect (code-char (rd8 (+ ea i)))) 'string)) *out*)
  1)
(defun clr-os-tick-usec () *usec*)
(defun clr-os-pause (usec) (setq *usec* (+ *usec* (max usec 1))) 0)
(defun lines (r) (prog1 (if (consp r) r (reverse *out*)) (setq *out* nil)))
(defparameter *end* (coerce (list (code-char 13) (code-char 10)) 'string))
(chk= "write-line" (lines (call "System.Console" "WriteLine" '(:string) (str "hi"))) (list (list 1 (concatenate 'string "hi" *end*))))
(chk= "write-int" (lines (call "System.Console" "Write" '(:i4) -3)) '((1 "-3")))
(chk= "write-error" (lines (call "System.IO.TextWriter" "Write" '(:string) (call "System.Console" "get_Error" ()) (str "e"))) '((2 "e")))

;;; time: 2024-02-29 is day 738944 from 0001-01-01
(defun a-date (&rest ymd) (let ((o (new-obj *cpu* (rec "System.DateTime")))) (apply #'call "System.DateTime" ".ctor" '(:i4 :i4 :i4 :i4 :i4 :i4) (+ o 8) ymd) o))
(let ((d (a-date 2024 2 29 13 4 5)))
  (chk= "ticks" (truncate (rd64 (+ d 8)) 864000000000) 738944)
  (chk= "week-day" (int (call "System.DateTime" "get_DayOfWeek" () (+ d 8))) 4)
  (chk= "date-text" (txt (call "System.DateTime" "ToString" '(:string) (+ d 8) (str "yyyy-MM-dd HH:mm:ss ddd"))) "2024-02-29 13:04:05 Thu")
  (chk= "date-general" (txt (call "System.DateTime" "ToString" () (+ d 8))) "02/29/2024 13:04:05")
  (chk= "add-year" (txt (call "System.DateTime" "ToString" '(:string) (+ 8 (call "System.DateTime" "AddYears" '(:i4) (+ d 8) 1)) (str "d"))) "02/28/2025"))
(chk= "date-bad" (let ((o (new-obj *cpu* (rec "System.DateTime")))) (call "System.DateTime" ".ctor" '(:i4 :i4 :i4) (+ o 8) 2023 2 29))
      '(:exc "ArgumentOutOfRangeException"))
(chk= "span" (txt (call "System.TimeSpan" "ToString" () (+ 8 (call "System.TimeSpan" "FromSeconds" '(:r8) #x40F5180800000000)))) "1.00:00:00.5000000")

;;; locks: one thread takes its own again, and waits for no other (there is none)
(let ((o (new :object ())))
  (chk= "enter" (int (call "System.Threading.Monitor" "TryEnter" '(:object) o)) 1)
  (chk= "enter-again" (int (call "System.Threading.Monitor" "TryEnter" '(:object) o)) 1)
  (call "System.Threading.Monitor" "Exit" '(:object) o)
  (call "System.Threading.Monitor" "Exit" '(:object) o)
  (chk= "exit-more" (call "System.Threading.Monitor" "Exit" '(:object) o) '(:exc "SynchronizationLockException")))

;;; tasks: with no second thread one runs where it starts
(let* ((gc (a-delegate "System.Action" "System.GC" "Collect" ()))
       (bad (a-delegate "System.Action" "System.DateTime" "get_UtcNow" ()))
       (task (call "System.Threading.Tasks.Task" "Run" '("System.Action") gc)))
  (chk= "task" (int (call "System.Threading.Tasks.Task" "get_IsCompletedSuccessfully" () task)) 1)
  (setq task (call "System.Threading.Tasks.Task" "Run" '("System.Action") bad))
  (chk= "task-failed" (call "System.Threading.Tasks.Task" "Wait" () task) '(:exc "AggregateException"))
  (chk= "await-failed" (call "System.Runtime.CompilerServices.TaskAwaiter" "GetResult" ()
                             (+ 8 (call "System.Threading.Tasks.Task" "GetAwaiter" () task)))
        '(:exc "PlatformNotSupportedException")))
(let ((delay (call "System.Threading.Tasks.Task" "Delay" '(:i4) 5)))
  (chk= "delay-runs" (int (call "System.Threading.Tasks.Task" "get_IsCompleted" () delay)) 0)
  (call "System.Threading.Tasks.Task" "Wait" () delay)
  (chk= "delay-ends" (int (call "System.Threading.Tasks.Task" "get_IsCompleted" () delay)) 1))
;; a promise that nobody can keep is an error, not a hang
(let ((promise (new '(:inst "System.Threading.Tasks.TaskCompletionSource`1" :i4) ())))
  (chk= "promise" (call "System.Threading.Tasks.Task" "Wait" () (call '(:inst "System.Threading.Tasks.TaskCompletionSource`1" :i4) "get_Task" () promise))
        '(:exc "SynchronizationLockException")))

(chk-done "clr_sys")
