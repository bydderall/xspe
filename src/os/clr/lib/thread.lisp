;;;; thread.lisp - Thread, Monitor, Interlocked, events, cancellation, Task and what compiles async methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One thread at a time is in the library: another one runs only between two instructions, and in CLR-OS-PAUSE
;;;; (README.md, "What a system defines"). So a body is atomic with no lock.
;;;;
;;;; A task runs on a thread of its own, or at once in the one that starts it where the system starts no thread. An
;;;; async method runs to its end in the call that starts it: an await waits for its task there. That is the
;;;; behaviour that the C# standard allows to a caller that awaits at once (ECMA-334 15.15); a program that would
;;;; finish the awaited task only after the call gets an exception, not a hang (README.md, "Gaps").

(in-package :os.clr)

(defmacro clr-wait-until (usec test)
  "1 when TEST comes true within USEC microseconds, -1 for any time, else 0; -1 for ever when nothing can make it true"
  (let ((end (gensym "END")) (limit (gensym "LIMIT")))
    `(let* ((,limit ,usec) (,end (wrap 64 (+ (clr-os-tick-usec) (max ,limit 0)))))
       (declare (type s64 ,limit) (type u64 ,end))
       (loop
         (when ,test (return 1))
         (when (and (>= ,limit 0) (>= (clr-os-tick-usec) ,end)) (return 0))
         (when (and (= (clr-os-pause 50) 0) (< ,limit 0))
           (throw-new :sync "The program waits for what no other thread can bring."))))))
(defhelper msec-usec ((ms s64)) s64
  "a time-out in milliseconds, -1 for none, in microseconds"
  (when (< ms -1) (throw-new :range))
  (if (< ms 0) -1 (* ms 1000)))
(defhelper span-usec ((ticks s64)) s64
  "the same of a TimeSpan's ticks"
  (when (and (< ticks 0) (/= ticks -10000)) (throw-new :range))
  (if (< ticks 0) -1 (truncate ticks 10)))

;;; ---- Thread -----------------------------------------------------------------------------------------------------
;;; _state: 0 not started, 1 starting, 2 running, 3 ended

(defmacro th-ref (o f) `(get-ref ,o "System.Threading.Thread" ,f))
(defmacro th-i4 (o f) `(get-i4 ,o "System.Threading.Thread" ,f))
(defmacro set-th (o f v) `(set-i4 ,o "System.Threading.Thread" ,f ,v))

(defhelper current-thread () u32
  (when (= (tables-ready cpu) 0) (throw-new :memory))
  (let* ((me (logand (clr-os-self) 255)) (o (nth32 (thread-table) me)))
    (declare (type u32 me o))
    (when (= o 0)
      (setq o (chk (new-obj cpu (type-rec "System.Threading.Thread"))))
      (set-th o "_number" me)
      (set-th o "_id" (+ me 1))
      (set-th o "_state" 2)
      (set-nth32 (thread-table) me o))
    o))
(defhelper thread-start ((th u32)) u32
  "start the Thread object TH -> 1, or 0 when the system starts none"
  (let ((n 0))
    (declare (type s32 n))
    (set-th th "_state" 1)
    (setq n (clr-os-thread-start th))
    (when (< n 0) (set-th th "_state" 0) (ret 0))
    ;; until it is in the table of threads nothing else holds TH
    (loop while (and (= (th-i4 th "_state") 1) (= (clr-os-pause 10) 1)) do (setq n 0))
    1))
(defun clr-os-thread-main (cpu th)
  "the whole work of the new thread of the Thread object TH, called by it with its own state -> 1, or 0 when an
exception that the program did not catch is pending"
  (declare (type cil cpu) (type u32 th))
  (let ((me (logand (clr-os-self) 255)))
    (declare (type u32 me))
    (when (= (tables-ready cpu) 1) (set-nth32 (thread-table) me th))
    (set-th th "_number" me)
    (set-th th "_id" (+ me 1))
    (set-th th "_state" 2)
    (with-pins (thread-body cpu th))
    (set-th th "_state" 3)
    (thread-statics-drop me)
    (when (/= *tables* 0) (set-nth32 (thread-table) me 0)))
  (if (pending-p) 0 1))
(defhelper thread-body ((th u32)) u32
  (let ((d (th-ref th "_start")) (x (th-ref th "_parameter")))
    (declare (type u32 d x))
    (gc-pin th)
    (cond ((= d 0) (chk (task-run cpu x)))
          ((= (type-of d) (type-rec "System.Threading.ParameterizedThreadStart")) (call-fn d (x +k-ref+)))
          (t (call-fn d)))
    0))
(defmacro defclr-thread-ctors (&rest types)
  `(progn
     ,@(loop for type in types
             append (loop for more in '(nil ((max-stack :i4)))
                          collect `(defclr-method "System.Threading.Thread" ".ctor" ((start ,type) ,@more) :void ()
                                     (when (= start 0) (throw-new :argument-null))
                                     (set-ref this "System.Threading.Thread" "_start" start))))))
(defclr-thread-ctors "System.Threading.ThreadStart" "System.Threading.ParameterizedThreadStart")
(defhelper thread-begin ((th u32) (x u32)) u32
  (when (/= (th-i4 th "_state") 0) (throw-new :thread-state "Thread is running or terminated; it cannot restart."))
  (set-ref th "System.Threading.Thread" "_parameter" x)
  (when (= (chk (thread-start cpu th)) 0) (throw-new :platform "The system starts no threads."))
  0)
(defclr-method "System.Threading.Thread" "Start" () :void () (chk (thread-begin cpu this 0)))
(defclr-method "System.Threading.Thread" "Start" ((parameter :object)) :void () (chk (thread-begin cpu this parameter)))
(defhelper thread-join ((th u32) (usec s64)) u32
  (when (= (th-i4 th "_state") 0) (throw-new :thread-state "Thread has not been started."))
  (clr-wait-until usec (or (= (th-i4 th "_state") 3) (= (clr-os-thread-ended-p (wrap 32 (th-i4 th "_number"))) 1))))
(defclr-method "System.Threading.Thread" "Join" () :void () (chk (thread-join cpu this -1)))
(defclr-method "System.Threading.Thread" "Join" ((ms :i4)) :bool () (thread-join cpu this (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.Thread" "Join" ((time "System.TimeSpan")) :bool () (thread-join cpu this (chk (span-usec cpu (ticks-of time)))))
(defhelper sleep-for ((usec s64)) u32
  (if (= usec 0)
      (clr-os-pause 0)
      ;; with no clock there is no time to wait for
      (if (and (> usec 0) (= (clr-os-tick-usec) 0)) 0 (clr-wait-until usec nil)))
  0)
(defclr-method "System.Threading.Thread" "Sleep" ((ms :i4)) :void (:static) (chk (sleep-for cpu (chk (msec-usec cpu ms)))))
(defclr-method "System.Threading.Thread" "Sleep" ((time "System.TimeSpan")) :void (:static) (chk (sleep-for cpu (chk (span-usec cpu (ticks-of time))))))
(defclr-method "System.Threading.Thread" "Yield" () :bool (:static) (if (= (clr-os-pause 0) 0) 0 1))
(defclr-method "System.Threading.Thread" "SpinWait" ((n :i4)) :void (:static) (clr-os-pause 0))
(defclr-method "System.Threading.Thread" "MemoryBarrier" () :void (:static) 0)
(defclr-method "System.Threading.Thread" "get_CurrentThread" () "System.Threading.Thread" (:static) (current-thread cpu))
(defclr-method "System.Threading.Thread" "get_ManagedThreadId" () :i4 () (th-i4 this "_id"))
(defclr-method "System.Threading.Thread" "get_IsAlive" () :bool () (if (or (= (th-i4 this "_state") 1) (= (th-i4 this "_state") 2)) 1 0))
(defclr-method "System.Threading.Thread" "get_Name" () :string () (th-ref this "_name"))
(defclr-method "System.Threading.Thread" "set_Name" ((value :string)) :void () (set-ref this "System.Threading.Thread" "_name" value))
(defclr-method "System.Threading.Thread" "get_IsBackground" () :bool () (rd8 (fat this "System.Threading.Thread" "_background")))
(defclr-method "System.Threading.Thread" "set_IsBackground" ((value :bool)) :void () (wr8 (fat this "System.Threading.Thread" "_background") value))

;;; ---- Monitor, Interlocked, Volatile -----------------------------------------------------------------------------

(defclr-method "System.Threading.Monitor" "Enter" ((obj :object)) :void (:static) (chk (monitor-enter cpu obj -1)))
(defclr-method "System.Threading.Monitor" "Enter" ((obj :object) (taken (:ref :bool))) :void (:static)
  (when (= (rd8 taken) 1) (throw-new :argument "Argument must be initialized to false"))
  (chk (monitor-enter cpu obj -1))
  (wr8 taken 1))
(defclr-method "System.Threading.Monitor" "TryEnter" ((obj :object)) :bool (:static) (monitor-enter cpu obj 0))
(defclr-method "System.Threading.Monitor" "TryEnter" ((obj :object) (ms :i4)) :bool (:static) (monitor-enter cpu obj (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.Monitor" "TryEnter" ((obj :object) (taken (:ref :bool))) :void (:static) (wr8 taken (chk (monitor-enter cpu obj 0))))
(defclr-method "System.Threading.Monitor" "TryEnter" ((obj :object) (ms :i4) (taken (:ref :bool))) :void (:static)
  (wr8 taken (chk (monitor-enter cpu obj (chk (msec-usec cpu ms))))))
(defclr-method "System.Threading.Monitor" "Exit" ((obj :object)) :void (:static) (chk (monitor-exit cpu obj)))
(defclr-method "System.Threading.Monitor" "Wait" ((obj :object)) :bool (:static) (monitor-wait cpu obj -1))
(defclr-method "System.Threading.Monitor" "Wait" ((obj :object) (ms :i4)) :bool (:static) (monitor-wait cpu obj (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.Monitor" "Pulse" ((obj :object)) :void (:static) (chk (monitor-pulse cpu obj)))
(defclr-method "System.Threading.Monitor" "PulseAll" ((obj :object)) :void (:static) (chk (monitor-pulse cpu obj)))
(defclr-method "System.Threading.Monitor" "IsEntered" ((obj :object)) :bool (:static)
  (let ((e (if (or (= obj 0) (= *tables* 0)) 0 (sync-of obj 0))))
    (declare (type u32 e))
    (if (and (/= e 0) (= (rd32 (+ e 4)) (+ 1 (clr-os-self)))) 1 0)))

(defmacro defclr-interlocked ()
  `(progn
     ,@(loop for (shape bits) in '((:i4 32) (:i8 64))
             append
             `(,@(loop for (name d) in '(("Increment" 1) ("Decrement" -1))
                       collect `(defclr-method "System.Threading.Interlocked" ,name ((at (:ref ,shape))) ,shape (:static)
                                  ;; they wrap round, with no OverflowException
                                  (let ((v (sext ,bits (wrap ,bits (+ (mem-get ,shape at) ,d))))) (mem-set ,shape at v) v)))
               (defclr-method "System.Threading.Interlocked" "Add" ((at (:ref ,shape)) (value ,shape)) ,shape (:static)
                 (let ((v (sext ,bits (wrap ,bits (+ (mem-get ,shape at) value))))) (mem-set ,shape at v) v))
               ,@(loop for (name op) in '(("And" logand) ("Or" logior))
                       collect `(defclr-method "System.Threading.Interlocked" ,name ((at (:ref ,shape)) (value ,shape)) ,shape (:static)
                                  (let ((v (mem-get ,shape at))) (mem-set ,shape at (,op v value)) v)))))
     ,@(loop for shape in '(:i4 :i8 :u4 :u8 :r4 :r8)
             collect `(defclr-method "System.Threading.Interlocked" "Exchange" ((at (:ref ,shape)) (value ,shape)) ,shape (:static)
                        (let ((v (mem-get ,shape at))) (mem-set ,shape at value) v))
             collect `(defclr-method "System.Threading.Interlocked" "CompareExchange" ((at (:ref ,shape)) (value ,shape) (comparand ,shape)) ,shape (:static)
                        (let ((v (mem-get ,shape at))) (when (= v comparand) (mem-set ,shape at value)) v)))))
(defclr-interlocked)
(defclr-method "System.Threading.Interlocked" "Exchange" ((at (:ref :object)) (value :object)) :object (:static)
  (let ((v (rd-ref at))) (wr-ref at value) v))
(defclr-method "System.Threading.Interlocked" "CompareExchange" ((at (:ref :object)) (value :object) (comparand :object)) :object (:static)
  (let ((v (rd-ref at))) (when (= v comparand) (wr-ref at value)) v))
(defclr-method "System.Threading.Interlocked" "Exchange" ((at (:ref :i)) (value :i)) :i (:static)
  (let ((v (chk (load-value cpu at (type-rec "System.IntPtr"))))) (mem-set :i at value) (sext 64 v)))
(defclr-method "System.Threading.Interlocked" "CompareExchange" ((at (:ref :i)) (value :i) (comparand :i)) :i (:static)
  (let ((v (sext 64 (chk (load-value cpu at (type-rec "System.IntPtr")))))) (when (= v comparand) (mem-set :i at value)) v))
(defclr-method "System.Threading.Interlocked" "Exchange" ((at (:ref (:mvar 0))) (value (:mvar 0))) (:mvar 0) (:static (:gen 1))
  (let ((v (chk (load-value cpu at (marg 0))))) (store-value at (marg 0) value) v))
(defclr-method "System.Threading.Interlocked" "CompareExchange" ((at (:ref (:mvar 0))) (value (:mvar 0)) (comparand (:mvar 0))) (:mvar 0) (:static (:gen 1))
  (let ((v (chk (load-value cpu at (marg 0))))) (declare (type u64 v)) (when (= v comparand) (store-value at (marg 0) value)) v))
(defclr-method "System.Threading.Interlocked" "MemoryBarrier" () :void (:static) 0)
(defmacro defclr-volatiles (&rest shapes)
  `(progn
     ,@(loop for shape in shapes
             collect `(defclr-method "System.Threading.Volatile" "Read" ((at (:ref ,shape))) ,shape (:static) (mem-get ,shape at))
             collect `(defclr-method "System.Threading.Volatile" "Write" ((at (:ref ,shape)) (value ,shape)) :void (:static) (mem-set ,shape at value)))))
(defclr-volatiles :bool :i1 :u1 :i2 :u2 :i4 :u4 :i8 :u8 :r4 :r8)
(defclr-method "System.Threading.Volatile" "Read" ((at (:ref (:mvar 0)))) (:mvar 0) (:static (:gen 1)) (load-value cpu at (marg 0)))
(defclr-method "System.Threading.Volatile" "Write" ((at (:ref (:mvar 0))) (value (:mvar 0))) :void (:static (:gen 1)) (store-value at (marg 0) value))

;;; ---- events and cancellation ------------------------------------------------------------------------------------

(defmacro wh-set (o) `(get-u4 ,o "System.Threading.WaitHandle" "_set"))
(defun wh-take (o)
  "1 when the event O is set; one that resets itself is then not"
  (declare (type u32 o))
  (if (= (wh-set o) 0)
      0
      (progn (when (= (rd8 (fat o "System.Threading.WaitHandle" "_auto")) 1) (set-i4 o "System.Threading.WaitHandle" "_set" 0)) 1)))
(defclr-method "System.Threading.WaitHandle" ".ctor" () :void () 0)
(defclr-method "System.Threading.ManualResetEvent" ".ctor" ((initial :bool)) :void () (set-i4 this "System.Threading.WaitHandle" "_set" initial))
(defclr-method "System.Threading.AutoResetEvent" ".ctor" ((initial :bool)) :void ()
  (set-i4 this "System.Threading.WaitHandle" "_set" initial)
  (wr8 (fat this "System.Threading.WaitHandle" "_auto") 1))
(defclr-method "System.Threading.EventWaitHandle" "Set" () :bool () (set-i4 this "System.Threading.WaitHandle" "_set" 1) 1)
(defclr-method "System.Threading.EventWaitHandle" "Reset" () :bool () (set-i4 this "System.Threading.WaitHandle" "_set" 0) 1)
(defhelper wh-wait ((o u32) (usec s64)) u32 (clr-wait-until usec (= (wh-take o) 1)))
(defclr-method "System.Threading.WaitHandle" "WaitOne" () :bool (:virtual) (wh-wait cpu this -1))
(defclr-method "System.Threading.WaitHandle" "WaitOne" ((ms :i4)) :bool (:virtual) (wh-wait cpu this (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.WaitHandle" "WaitOne" ((time "System.TimeSpan")) :bool (:virtual) (wh-wait cpu this (chk (span-usec cpu (ticks-of time)))))
(defclr-method "System.Threading.WaitHandle" "Close" () :void (:virtual) 0)
(defclr-method "System.Threading.WaitHandle" "Dispose" () :void (:virtual) 0)
(defun wh-first (row n)
  "the first event set of the N at ROW, taken -> its place, or N"
  (declare (type u32 row n))
  (dotimes (i n) (let ((o (rd-ref (+ row (* i (ptr-bytes)))))) (when (and (/= o 0) (= (wh-take o) 1)) (return-from wh-first i))))
  n)
(defun wh-all-p (row n)
  "T when all N are set, which are then taken together"
  (declare (type u32 row n))
  (dotimes (i n) (let ((o (rd-ref (+ row (* i (ptr-bytes)))))) (when (or (= o 0) (= (wh-set o) 0)) (return-from wh-all-p nil))))
  (dotimes (i n) (wh-take (rd-ref (+ row (* i (ptr-bytes))))))
  t)
(defhelper wh-wait-any ((handles u32) (usec s64)) s32
  (let ((n (chk (text-units cpu handles))) (found 0))
    (declare (type u32 n found))
    (if (= (chk (clr-wait-until usec (progn (setq found (wh-first (row-of handles) n)) (< found n)))) 1) found 258)))
(defclr-method "System.Threading.WaitHandle" "WaitAny" ((handles (:array "System.Threading.WaitHandle"))) :i4 (:static) (wh-wait-any cpu handles -1))
(defclr-method "System.Threading.WaitHandle" "WaitAny" ((handles (:array "System.Threading.WaitHandle")) (ms :i4)) :i4 (:static)
  (wh-wait-any cpu handles (chk (msec-usec cpu ms))))
(defhelper wh-wait-all ((handles u32) (usec s64)) u32
  (let ((n (chk (text-units cpu handles)))) (clr-wait-until usec (wh-all-p (row-of handles) n))))
(defclr-method "System.Threading.WaitHandle" "WaitAll" ((handles (:array "System.Threading.WaitHandle"))) :bool (:static) (wh-wait-all cpu handles -1))
(defclr-method "System.Threading.WaitHandle" "WaitAll" ((handles (:array "System.Threading.WaitHandle")) (ms :i4)) :bool (:static)
  (wh-wait-all cpu handles (chk (msec-usec cpu ms))))

(defmacro canceled-at (source) `(rd8 (fat ,source "System.Threading.CancellationTokenSource" "_canceled")))
(defun token-canceled (source) (declare (type u32 source)) (if (= source 0) 0 (canceled-at source)))
(defhelper token-new ((source u32)) u32 (let ((o (chk (new-obj cpu (type-rec "System.Threading.CancellationToken"))))) (wr-ref (+ o 8) source) o))
(defclr-method "System.Threading.CancellationTokenSource" ".ctor" () :void () 0)
(defclr-method "System.Threading.CancellationTokenSource" "Cancel" () :void () (wr8 (fat this "System.Threading.CancellationTokenSource" "_canceled") 1))
(defclr-method "System.Threading.CancellationTokenSource" "Dispose" () :void (:virtual) 0)
(defclr-method "System.Threading.CancellationTokenSource" "get_IsCancellationRequested" () :bool () (canceled-at this))
(defclr-method "System.Threading.CancellationTokenSource" "get_Token" () "System.Threading.CancellationToken" () (token-new cpu this))
(defclr-method "System.Threading.CancellationToken" "get_None" () "System.Threading.CancellationToken" (:static) (token-new cpu 0))
(defclr-method "System.Threading.CancellationToken" "get_CanBeCanceled" () :bool () (if (= (rd-ref this) 0) 0 1))
(defclr-method "System.Threading.CancellationToken" "get_IsCancellationRequested" () :bool () (token-canceled (rd-ref this)))
(defclr-method "System.Threading.CancellationToken" "ThrowIfCancellationRequested" () :void ()
  (when (= (token-canceled (rd-ref this)) 1) (throw-type cpu (type-rec "System.OperationCanceledException") 0)))

;;; ---- Task -------------------------------------------------------------------------------------------------------
;;; _kind: 0 an action or a promise, 1 a delay until _until, 2 all of the tasks in the array _state, 3 any of them, 4 a
;;; continuation of the task _state, 5 a work item of the pool. The kinds 1 to 3 run nowhere: who asks for their status
;;; brings it up to date (TASK-POLL)

(defconstant +task-ran+ 5)
(defconstant +task-canceled+ 6)
(defconstant +task-faulted+ 7)
(defmacro tk-i4 (o f) `(get-i4 ,o "System.Threading.Tasks.Task" ,f))
(defmacro tk-ref (o f) `(get-ref ,o "System.Threading.Tasks.Task" ,f))
(defmacro set-tk (o f v) `(set-i4 ,o "System.Threading.Tasks.Task" ,f ,v))
(defmacro set-tk-ref (o f v) `(set-ref ,o "System.Threading.Tasks.Task" ,f ,v))

(defun task-result-type (type)
  "the type of the result of a Task`1 of TYPE, 0 for a plain Task"
  (declare (type u32 type))
  (if (= (open-of type) (type-rec "System.Threading.Tasks.Task`1")) (nth32 (fld type +typ-inst+) 1) 0))
(defhelper task-new ((type u32) (kind u32) (status u32)) u32
  (let ((o (chk (new-obj cpu type))) (ids (static-at "System.Threading.Tasks.Task" "_ids")))
    (declare (type u32 o ids))
    (wr32 ids (+ 1 (rd32 ids)))
    (set-tk o "_id" (rd32 ids))
    (set-tk o "_kind" kind)
    (set-tk o "_status" status)
    o))
(defun task-give (task x)
  "the result X of TASK, a slot, if it has one"
  (declare (type u32 task) (type u64 x))
  (let ((type (task-result-type (type-of task))))
    (declare (type u32 type))
    (when (/= type 0) (store-value (+ task (foff-of (type-of task) 0)) type x))
    (set-tk task "_status" +task-ran+))
  nil)
(defun task-fail (task x)
  "TASK ended with the exception X"
  (declare (type u32 task x))
  (set-tk-ref task "_exception" x)
  (set-tk task "_status" (if (= (type-fits (type-of x) (type-rec "System.OperationCanceledException")) 1) +task-canceled+ +task-faulted+))
  nil)
(defhelper task-take ((task u32)) u64
  "the result of TASK, which ran, as a slot; 0 for one without"
  (let ((type (task-result-type (type-of task))))
    (declare (type u32 type))
    (if (= type 0) 0 (load-value cpu (+ task (foff-of (type-of task) 0)) type))))
(defhelper task-copy ((to u32) (from u32)) u32
  "TO ends as FROM did"
  (set-tk-ref to "_exception" (tk-ref from "_exception"))
  (if (= (tk-i4 from "_status") +task-ran+) (task-give to (chk (task-take cpu from))) (set-tk to "_status" (tk-i4 from "_status")))
  0)

(defhelper task-poll ((task u32)) u32
  "1 when TASK has ended, after a look at what it waits for"
  (when (>= (tk-i4 task "_status") +task-ran+) (ret 1))
  (let ((kind (tk-i4 task "_kind")) (list (tk-ref task "_state")))
    (declare (type s32 kind) (type u32 list))
    (when (= kind 1)
      ;; with no clock a delay is over at once
      (when (or (= (clr-os-tick-usec) 0) (>= (clr-os-tick-usec) (get-u8 task "System.Threading.Tasks.Task" "_until")))
        (set-tk task "_status" +task-ran+)
        (ret 1))
      (ret 0))
    (when (or (= kind 2) (= kind 3))
      (let ((n (len-of list)) (done 0) (bad 0))
        (declare (type u32 n done bad))
        (dotimes (i n)
          (let ((o (rd-ref (elem-at list i (ptr-bytes)))))
            (declare (type u32 o))
            (when (= (chk (task-poll cpu o)) 1)
              (inc done)
              (when (= kind 3) (task-give task o) (ret 1))
              ;; the first that failed, before one that was cancelled
              (when (and (/= (tk-i4 o "_status") +task-ran+) (or (= bad 0) (and (= (tk-i4 o "_status") +task-faulted+) (/= (tk-i4 bad "_status") +task-faulted+))))
                (setq bad o)))))
        (when (or (< done n) (= kind 3)) (ret 0))
        (if (/= bad 0)
            (progn (set-tk-ref task "_exception" (tk-ref bad "_exception")) (set-tk task "_status" (tk-i4 bad "_status")))
            (let ((type (task-result-type (type-of task))) (a 0))
              (declare (type u32 type a))
              ;; the results in an array
              (when (/= type 0)
                (setq a (chk (new-array cpu (fld type +typ-elem+) n)))
                (dotimes (i n)
                  (with-pins (store-value (elem-at a i (value-bytes (fld type +typ-elem+))) (fld type +typ-elem+)
                                          (chk (task-take cpu (rd-ref (elem-at list i (ptr-bytes)))))))))
              (task-give task a)))
        (ret 1)))
    0))
(defun task-timed-p (task)
  "T when time alone may end TASK"
  (declare (type u32 task))
  (let ((kind (tk-i4 task "_kind")) (list (tk-ref task "_state")))
    (declare (type s32 kind) (type u32 list))
    (when (>= (tk-i4 task "_status") +task-ran+) (return-from task-timed-p nil))
    (when (= kind 1) (return-from task-timed-p t))
    (when (or (= kind 2) (= kind 3))
      (dotimes (i (len-of list)) (when (task-timed-p (rd-ref (elem-at list i (ptr-bytes)))) (return-from task-timed-p t))))
    nil))
(defhelper task-wait ((task u32) (usec s64)) u32
  "wait for the end of TASK -> 1, or 0 when USEC microseconds passed"
  (when (= task 0) (throw-new :null))
  (let ((end (wrap 64 (+ (clr-os-tick-usec) (max usec 0)))))
    (declare (type u64 end))
    (loop
      (when (= (chk (task-poll cpu task)) 1) (ret 1))
      (when (and (>= usec 0) (>= (clr-os-tick-usec) end)) (ret 0))
      (when (and (= (clr-os-pause 50) 0) (< usec 0) (not (task-timed-p task)))
        (throw-new :sync "The program waits for a task that no other thread can end.")))))

(defun takes-state-p (type)
  "T when the delegate TYPE has an argument"
  (declare (type u32 type))
  (or (= type (type-rec "System.Threading.WaitCallback")) (= (open-of type) (type-rec "System.Action`1")) (= (open-of type) (type-rec "System.Func`2"))))
(defun func-result-type (type)
  "the type that the delegate TYPE gives: the last argument of a Func, 0 for any other"
  (declare (type u32 type))
  (let ((open (open-of type)) (inst (fld type +typ-inst+)))
    (declare (type u32 open inst))
    (if (or (= open (type-rec "System.Func`1")) (= open (type-rec "System.Func`2"))) (nth32 inst (rd32 inst)) 0)))
(defhelper task-run ((task u32)) u32
  "run TASK in this thread to its end"
  (let* ((d (tk-ref task "_action")) (state (tk-ref task "_state")) (sp (cil-sp cpu)) (x 0) (of (func-result-type (type-of d)))
         (own (task-result-type (type-of task))))
    (declare (type u32 d state of own) (type u16 sp) (type u64 x))
    (gc-pin task)
    (when (= (tk-i4 task "_kind") 4) (chk (task-wait cpu state -1)))
    (set-tk task "_status" 3)
    (push-ref d)
    (when (takes-state-p (type-of d)) (push-ref state))
    (setq x (delegate-run cpu (if (takes-state-p (type-of d)) 2 1)))
    (setf (cil-sp cpu) sp)
    (if (pending-p)
        (let ((e (catch-pending)))
          (gc-pin e)
          (task-fail task e)
          ;; nobody can see what a work item of the pool threw: it goes to the thread's end
          (when (= (tk-i4 task "_kind") 5) (clr-throw-ref cpu e)))
        ;; a function that gives a task, where its result is not that task: this one ends as that one does
        (if (and (/= of 0) (/= of own) (= (type-fits of (type-rec "System.Threading.Tasks.Task")) 1))
            (let ((inner (wrap 32 x)))
              (declare (type u32 inner))
              (gc-pin inner)
              (if (= inner 0)
                  (progn (throw-type cpu (type-rec "System.OperationCanceledException") 0) (task-fail task (catch-pending)))
                  (progn (chk (task-wait cpu inner -1)) (chk (task-copy cpu task inner)))))
            (progn (when (or (and (/= own 0) (ref-type-p own)) (and (/= own 0) (struct-type-p own))) (gc-pin (wrap 32 x)))
                   (task-give task x))))
    0))
(defhelper task-start ((task u32)) u32
  (let ((th (chk (new-obj cpu (type-rec "System.Threading.Thread")))))
    (set-tk task "_status" 2)
    (set-ref th "System.Threading.Thread" "_parameter" task)
    (wr8 (fat th "System.Threading.Thread" "_background") 1)
    (when (= (chk (thread-start cpu th)) 0) (chk (task-run cpu task)))
    task))
(defhelper task-of ((type u32) (action u32) (state u32) (kind u32)) u32
  (when (= action 0) (throw-new :argument-null))
  (let ((o (chk (task-new cpu type kind 0)))) (set-tk-ref o "_action" action) (set-tk-ref o "_state" state) o))
(defmacro plain-task () '(type-rec "System.Threading.Tasks.Task"))
(defmacro task-type (arg) `(chk (instance "System.Threading.Tasks.Task`1" ,arg)))

(defhelper task-throw ((task u32) (wrapped u32)) u32
  "the exception of TASK again if it has one: itself, or for WRAPPED 1 in an AggregateException"
  (let ((status (tk-i4 task "_status")) (x (tk-ref task "_exception")))
    (declare (type s32 status) (type u32 x))
    (when (= status +task-ran+) (ret 0))
    (when (= x 0)
      (setq x (chk (new-obj cpu (type-rec "System.Threading.Tasks.TaskCanceledException"))))
      (set-tk-ref task "_exception" x))
    (if (= wrapped 1)
        (clr-throw-ref cpu (chk (aggregate-of cpu x)))
        (clr-throw-ref cpu x))
    0))
(defhelper aggregate-of ((x u32)) u32
  (let ((g (chk (new-obj cpu (type-rec "System.AggregateException")))) (a (chk (new-array cpu (type-rec "System.Exception") 1))))
    (wr-ref (+ a 8) x)
    (set-ref g "System.AggregateException" "_inner" a)
    (set-ref g "System.Exception" "_innerException" x)
    (note-throw cpu g)
    g))

(defmacro defclr-task-makers ()
  "the constructors, and Task.Run's forms"
  `(progn
     (defclr-method "System.Threading.Tasks.Task" ".ctor" ((action "System.Action")) :void () (chk (task-init cpu this action 0)))
     (defclr-method "System.Threading.Tasks.Task" ".ctor" ((action (:inst "System.Action`1" :object)) (state :object)) :void () (chk (task-init cpu this action state)))
     (defclr-method "System.Threading.Tasks.Task`1" ".ctor" ((function (:inst "System.Func`1" (:var 0)))) :void () (chk (task-init cpu this function 0)))
     (defclr-method "System.Threading.Tasks.Task`1" ".ctor" ((function (:inst "System.Func`2" :object (:var 0))) (state :object)) :void ()
       (chk (task-init cpu this function state)))
     ,@(loop for more in '(nil ((token "System.Threading.CancellationToken")))
             append
             (loop for (arg ret gen type) in
                   '(("System.Action" "System.Threading.Tasks.Task" 0 (plain-task))
                     ((:inst "System.Func`1" "System.Threading.Tasks.Task") "System.Threading.Tasks.Task" 0 (plain-task))
                     ((:inst "System.Func`1" (:mvar 0)) (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) 1 (task-type (marg 0)))
                     ((:inst "System.Func`1" (:inst "System.Threading.Tasks.Task`1" (:mvar 0))) (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) 1
                      (task-type (marg 0))))
                   collect `(defclr-method "System.Threading.Tasks.Task" "Run" ((function ,arg) ,@more) ,ret (:static ,@(when (> gen 0) `((:gen ,gen))))
                              (let ((task (chk (task-of cpu ,type function 0 0))))
                                ,@(when more '((when (= (token-canceled (rd-ref (+ token 8))) 1) (set-tk task "_status" +task-canceled+) (ret task))))
                                (task-start cpu task)))))))
(defhelper task-init ((task u32) (action u32) (state u32)) u32
  (when (= action 0) (throw-new :argument-null))
  (let ((ids (static-at "System.Threading.Tasks.Task" "_ids"))) (wr32 ids (+ 1 (rd32 ids))) (set-tk task "_id" (rd32 ids)))
  (set-tk-ref task "_action" action)
  (set-tk-ref task "_state" state)
  0)
(defclr-task-makers)
(defclr-method "System.Threading.Tasks.Task" "Start" () :void ()
  (when (or (/= (tk-i4 this "_status") 0) (= (tk-ref this "_action") 0)) (throw-new :invalid-op "Start may not be called on a task that was already started."))
  (chk (task-start cpu this)))
(defclr-method "System.Threading.Tasks.Task" "RunSynchronously" () :void ()
  (when (or (/= (tk-i4 this "_status") 0) (= (tk-ref this "_action") 0)) (throw-new :invalid-op))
  (chk (task-run cpu this)))
(defhelper task-finish ((task u32) (usec s64)) u32
  (when (= (chk (task-wait cpu task usec)) 0) (ret 0))
  (chk (task-throw cpu task 1))
  1)
(defclr-method "System.Threading.Tasks.Task" "Wait" () :void () (chk (task-finish cpu this -1)))
(defclr-method "System.Threading.Tasks.Task" "Wait" ((ms :i4)) :bool () (task-finish cpu this (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.Tasks.Task" "Wait" ((time "System.TimeSpan")) :bool () (task-finish cpu this (chk (span-usec cpu (ticks-of time)))))
(defclr-method "System.Threading.Tasks.Task`1" "get_Result" () (:var 0) () (chk (task-finish cpu this -1)) (task-take cpu this))
(defclr-method "System.Threading.Tasks.Task" "get_Status" () "System.Threading.Tasks.TaskStatus" () (chk (task-poll cpu this)) (tk-i4 this "_status"))
(defclr-method "System.Threading.Tasks.Task" "get_IsCompleted" () :bool () (task-poll cpu this))
(defmacro defclr-task-states (&rest rows)
  `(progn ,@(loop for (name status) in rows
                  collect `(defclr-method "System.Threading.Tasks.Task" ,name () :bool () (chk (task-poll cpu this)) (if (= (tk-i4 this "_status") ,status) 1 0)))))
(defclr-task-states ("get_IsCompletedSuccessfully" +task-ran+) ("get_IsCanceled" +task-canceled+) ("get_IsFaulted" +task-faulted+))
(defclr-method "System.Threading.Tasks.Task" "get_Id" () :i4 () (tk-i4 this "_id"))
(defclr-method "System.Threading.Tasks.Task" "get_AsyncState" () :object (:virtual) (if (= (tk-i4 this "_kind") 0) (tk-ref this "_state") 0))
(defclr-method "System.Threading.Tasks.Task" "get_Exception" () "System.AggregateException" ()
  (chk (task-poll cpu this))
  (if (= (tk-i4 this "_status") +task-faulted+) (aggregate-of cpu (tk-ref this "_exception")) 0))
(defclr-method "System.Threading.Tasks.Task" "Dispose" () :void (:virtual) 0)

(defclr-method "System.Threading.Tasks.Task" "get_CompletedTask" () "System.Threading.Tasks.Task" (:static) (task-new cpu (plain-task) 0 +task-ran+))
(defclr-method "System.Threading.Tasks.Task" "FromResult" ((result (:mvar 0))) (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) (:static (:gen 1))
  (let ((o (chk (task-new cpu (task-type (marg 0)) 0 0)))) (task-give o result) o))
(defclr-method "System.Threading.Tasks.Task" "FromException" ((e "System.Exception")) "System.Threading.Tasks.Task" (:static)
  (when (= e 0) (throw-new :argument-null))
  (let ((o (chk (task-new cpu (plain-task) 0 +task-faulted+)))) (set-tk-ref o "_exception" e) o))
(defclr-method "System.Threading.Tasks.Task" "FromException" ((e "System.Exception")) (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) (:static (:gen 1))
  (when (= e 0) (throw-new :argument-null))
  (let ((o (chk (task-new cpu (task-type (marg 0)) 0 +task-faulted+)))) (set-tk-ref o "_exception" e) o))
(defclr-method "System.Threading.Tasks.Task" "FromCanceled" ((token "System.Threading.CancellationToken")) "System.Threading.Tasks.Task" (:static)
  (task-new cpu (plain-task) 0 +task-canceled+))
(defhelper delay-new ((usec s64)) u32
  (let ((o (chk (task-new cpu (plain-task) 1 1))))
    (set-u8 o "System.Threading.Tasks.Task" "_until" (if (< usec 0) #xFFFFFFFFFFFFFFFF (+ (clr-os-tick-usec) usec)))
    o))
(defclr-method "System.Threading.Tasks.Task" "Delay" ((ms :i4)) "System.Threading.Tasks.Task" (:static) (delay-new cpu (chk (msec-usec cpu ms))))
(defclr-method "System.Threading.Tasks.Task" "Delay" ((time "System.TimeSpan")) "System.Threading.Tasks.Task" (:static)
  (delay-new cpu (chk (span-usec cpu (ticks-of time)))))

(defhelper tasks-new ((type u32) (kind u32) (list u32)) u32
  "the task of all or any of those in the array LIST, which is copied"
  (let* ((n (chk (text-units cpu list))) (a (chk (new-array cpu (plain-task) n))))
    (declare (type u32 n a))
    (when (and (= n 0) (= kind 3)) (throw-new :argument "The tasks argument contains no tasks."))
    (dotimes (i n) (when (= (rd-ref (elem-at list i (ptr-bytes))) 0) (throw-new :argument "The tasks argument included a null value.")))
    (copy-bytes (+ a 8) (+ list 8) (* n (ptr-bytes)))
    (let ((o (chk (task-new cpu type kind 1)))) (set-tk-ref o "_state" a) o)))
(defclr-method "System.Threading.Tasks.Task" "WhenAll" ((tasks (:array "System.Threading.Tasks.Task"))) "System.Threading.Tasks.Task" (:static)
  (tasks-new cpu (plain-task) 2 tasks))
(defclr-method "System.Threading.Tasks.Task" "WhenAll" ((tasks (:array (:inst "System.Threading.Tasks.Task`1" (:mvar 0)))))
    (:inst "System.Threading.Tasks.Task`1" (:array (:mvar 0))) (:static (:gen 1))
  (let ((row (clr-array-of cpu (marg 0))))
    (when (= row 0) (throw-new :memory))
    (tasks-new cpu (task-type row) 2 tasks)))
(defclr-method "System.Threading.Tasks.Task" "WhenAny" ((tasks (:array "System.Threading.Tasks.Task")))
    (:inst "System.Threading.Tasks.Task`1" "System.Threading.Tasks.Task") (:static)
  (tasks-new cpu (task-type (plain-task)) 3 tasks))
(defclr-method "System.Threading.Tasks.Task" "WaitAll" ((tasks (:array "System.Threading.Tasks.Task"))) :void (:static)
  (let ((all (chk (tasks-new cpu (plain-task) 2 tasks)))) (chk (task-finish cpu all -1))))
(defclr-method "System.Threading.Tasks.Task" "WaitAny" ((tasks (:array "System.Threading.Tasks.Task"))) :i4 (:static)
  (let ((any (chk (tasks-new cpu (task-type (plain-task)) 3 tasks))))
    (chk (task-finish cpu any -1))
    (let ((o (wrap 32 (chk (task-take cpu any)))))
      (dotimes (i (len-of tasks)) (when (= (rd-ref (elem-at tasks i (ptr-bytes))) o) (ret i)))
      -1)))
(defclr-method "System.Threading.Tasks.Task" "ContinueWith" ((action (:inst "System.Action`1" "System.Threading.Tasks.Task"))) "System.Threading.Tasks.Task" ()
  (task-start cpu (chk (task-of cpu (plain-task) action this 4))))
(defclr-method "System.Threading.Tasks.Task" "ContinueWith" ((function (:inst "System.Func`2" "System.Threading.Tasks.Task" (:mvar 0))))
    (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) ((:gen 1))
  (task-start cpu (chk (task-of cpu (task-type (marg 0)) function this 4))))
(defclr-method "System.Threading.Tasks.Task`1" "ContinueWith" ((action (:inst "System.Action`1" (:inst "System.Threading.Tasks.Task`1" (:var 0)))))
    "System.Threading.Tasks.Task" ()
  (task-start cpu (chk (task-of cpu (plain-task) action this 4))))
(defclr-method "System.Threading.Tasks.Task`1" "ContinueWith" ((function (:inst "System.Func`2" (:inst "System.Threading.Tasks.Task`1" (:var 0)) (:mvar 0))))
    (:inst "System.Threading.Tasks.Task`1" (:mvar 0)) ((:gen 1))
  (task-start cpu (chk (task-of cpu (task-type (marg 0)) function this 4))))

(defhelper pool-start ((work u32) (state u32)) u32 (task-start cpu (chk (task-of cpu (plain-task) work state 5))))
(defclr-method "System.Threading.ThreadPool" "QueueUserWorkItem" ((work "System.Threading.WaitCallback")) :bool (:static) (chk (pool-start cpu work 0)) 1)
(defclr-method "System.Threading.ThreadPool" "QueueUserWorkItem" ((work "System.Threading.WaitCallback") (state :object)) :bool (:static)
  (chk (pool-start cpu work state))
  1)

(defmacro tcs-task () '(rd-ref (+ this (foff-of (owner) 0))))
(defclr-method "System.Threading.Tasks.TaskCompletionSource`1" ".ctor" () :void ()
  (wr-ref (+ this (foff-of (owner) 0)) (chk (task-new cpu (task-type (targ 0)) 0 1))))
(defclr-method "System.Threading.Tasks.TaskCompletionSource`1" "get_Task" () (:inst "System.Threading.Tasks.Task`1" (:var 0)) () (tcs-task))
(defmacro defclr-promises ()
  "SetX, which throws on a task that has ended, and TrySetX, which says so"
  `(progn
     ,@(loop for (name args form) in '(("Result" ((result (:var 0))) (task-give task result))
                                       ("Exception" ((e "System.Exception")) (progn (when (= e 0) (throw-new :argument-null)) (set-tk-ref task "_exception" e) (set-tk task "_status" +task-faulted+)))
                                       ("Canceled" () (set-tk task "_status" +task-canceled+)))
             collect `(defclr-method "System.Threading.Tasks.TaskCompletionSource`1" ,(format nil "Set~A" name) ,args :void ()
                        (let ((task (tcs-task)))
                          (declare (type u32 task))
                          (when (>= (tk-i4 task "_status") +task-ran+)
                            (throw-new :invalid-op "An attempt was made to transition a task to a final state when it had already completed."))
                          ,form))
             collect `(defclr-method "System.Threading.Tasks.TaskCompletionSource`1" ,(format nil "TrySet~A" name) ,args :bool ()
                        (let ((task (tcs-task)))
                          (declare (type u32 task))
                          (when (>= (tk-i4 task "_status") +task-ran+) (ret 0))
                          ,form
                          1)))))
(defclr-promises)

;;; ---- what a compiler makes of await (ECMA-334 12.9.8, 15.15) ----------------------------------------------------
;;; an awaiter is one reference, its task

(defhelper box-of-ref ((type u32) (o u32)) u32 (let ((b (chk (new-obj cpu type)))) (wr-ref (+ b 8) o) b))
(defmacro defclr-awaiters ()
  `(progn
     ,@(loop for (await conf inner task result arg) in
             '(("System.Runtime.CompilerServices.TaskAwaiter" "System.Runtime.CompilerServices.ConfiguredTaskAwaitable"
                "System.Runtime.CompilerServices.ConfiguredTaskAwaitable+ConfiguredTaskAwaiter" "System.Threading.Tasks.Task" :void nil)
               ("System.Runtime.CompilerServices.TaskAwaiter`1" "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1"
                "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1+ConfiguredTaskAwaiter" "System.Threading.Tasks.Task`1" (:var 0) t))
             append
             (flet ((of (name) (if arg (list :inst name '(:var 0)) name))
                    (rec (name) (if arg `(chk (instance ,name (targ 0))) `(type-rec ,name))))
               `((defclr-method ,task "GetAwaiter" () ,(of await) () (box-of-ref cpu ,(rec await) this))
                 (defclr-method ,task "ConfigureAwait" ((continue :bool)) ,(of conf) () (box-of-ref cpu ,(rec conf) this))
                 (defclr-method ,conf "GetAwaiter" () ,(of inner) () (box-of-ref cpu ,(rec inner) (rd-ref this)))
                 ,@(loop for a in (list await inner)
                         append
                         `((defclr-method ,a "get_IsCompleted" () :bool () (task-poll cpu (rd-ref this)))
                           (defclr-method ,a "GetResult" () ,result ()
                             (chk (task-wait cpu (rd-ref this) -1))
                             (chk (task-throw cpu (rd-ref this) 0))
                             (task-take cpu (rd-ref this)))
                           (defclr-method ,a "OnCompleted" ((continuation "System.Action")) :void (:virtual)
                             (chk (task-wait cpu (rd-ref this) -1))
                             (call-fn continuation))
                           (defclr-method ,a "UnsafeOnCompleted" ((continuation "System.Action")) :void (:virtual)
                             (chk (task-wait cpu (rd-ref this) -1))
                             (call-fn continuation)))))))))
(defclr-awaiters)
(defclr-method "System.Runtime.CompilerServices.INotifyCompletion" "OnCompleted" ((continuation "System.Action")) :void (:abstract))
(defclr-method "System.Runtime.CompilerServices.ICriticalNotifyCompletion" "UnsafeOnCompleted" ((continuation "System.Action")) :void (:abstract))
(defclr-method "System.Runtime.CompilerServices.IAsyncStateMachine" "MoveNext" () :void (:abstract))
(defclr-method "System.Runtime.CompilerServices.IAsyncStateMachine" "SetStateMachine"
    ((machine "System.Runtime.CompilerServices.IAsyncStateMachine")) :void (:abstract))

(defun awaits-task-p (type)
  "T for one of the awaiters above"
  (declare (type u32 type))
  (let ((open (if (= (open-of type) 0) type (open-of type))))
    (declare (type u32 open))
    (or (= open (type-rec "System.Runtime.CompilerServices.TaskAwaiter")) (= open (type-rec "System.Runtime.CompilerServices.TaskAwaiter`1"))
        (= open (type-rec "System.Runtime.CompilerServices.ConfiguredTaskAwaitable+ConfiguredTaskAwaiter"))
        (= open (type-rec "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1+ConfiguredTaskAwaiter")))))
(defhelper machine-step ((type u32) (at u32)) u32
  "MoveNext of the state machine of TYPE in the variable at AT"
  (if (ref-type-p type)
      (call-iface cpu (rd-ref at) (type-rec "System.Runtime.CompilerServices.IAsyncStateMachine") 0)
      (let* ((e (iface-entry type (type-rec "System.Runtime.CompilerServices.IAsyncStateMachine"))) (m (if (= e 0) 0 (nth32 (rd32 (+ e 4)) 0))))
        (declare (type u32 e m))
        (push-slot at +k-byref+)
        (invoke-mth cpu m)))
  0)
(defhelper builder-task ((at u32) (type u32)) u32
  "the task of the builder at AT, made at its first use"
  (let ((o (rd-ref at)))
    (declare (type u32 o))
    (when (= o 0) (setq o (chk (task-new cpu type 0 1))) (wr-ref at o))
    o))
(defhelper machine-run ((type u32) (at u32) (task u32)) u32
  "step the state machine until it has given TASK its end: each step that ends before that awaited a task that is done"
  (loop
    (with-pins (chk (machine-step cpu type at)))
    (when (>= (tk-i4 task "_status") +task-ran+) (ret 0))))
(defmacro defclr-builders ()
  `(progn
     ,@(loop for (name type task value) in
             '(("System.Runtime.CompilerServices.AsyncTaskMethodBuilder" (plain-task) "System.Threading.Tasks.Task" nil)
               ("System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1" (task-type (targ 0)) (:inst "System.Threading.Tasks.Task`1" (:var 0)) (:var 0))
               ("System.Runtime.CompilerServices.AsyncVoidMethodBuilder" (plain-task) nil nil))
             append
             `((defclr-method ,name "Create" () ,(if value (list :inst name '(:var 0)) name) (:static) (new-obj cpu (owner)))
               (defclr-method ,name "Start" ((machine (:ref (:mvar 0)))) :void ((:gen 1))
                 (let ((task (chk (builder-task cpu this ,type))))
                   (chk (machine-run cpu (marg 0) machine task))
                   ;; nobody has the task of an async void method: its exception goes to who called it
                   ,@(unless task '((when (/= (tk-i4 task "_status") +task-ran+) (chk (task-throw cpu task 0)))))))
               (defclr-method ,name "SetStateMachine" ((machine "System.Runtime.CompilerServices.IAsyncStateMachine")) :void () 0)
               (defclr-method ,name "SetException" ((e "System.Exception")) :void () (task-fail (chk (builder-task cpu this ,type)) e))
               ,(if value
                    `(defclr-method ,name "SetResult" ((result ,value)) :void () (task-give (chk (builder-task cpu this ,type)) result))
                    `(defclr-method ,name "SetResult" () :void () (task-give (chk (builder-task cpu this ,type)) 0)))
               ,@(when task `((defclr-method ,name "get_Task" () ,task () (builder-task cpu this ,type))))
               ,@(loop for await in '("AwaitOnCompleted" "AwaitUnsafeOnCompleted")
                       collect `(defclr-method ,name ,await ((awaiter (:ref (:mvar 0))) (machine (:ref (:mvar 1)))) :void ((:gen 2))
                                  (unless (awaits-task-p (marg 0)) (throw-new :not-supported "An await of what is not a Task."))
                                  (chk (task-wait cpu (rd-ref awaiter) -1))))))))
(defclr-builders)
