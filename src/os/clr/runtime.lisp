;;;; runtime.lisp - interned strings, Type objects, stack traces, delegates, locks and finalizers at work.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

(declaim (type u32 *tables* *sync-n* *in-trace* *ts-table* *ts-n*))
(defparameter *tables* 0 "a block: the interned strings, the Type objects, the thread objects, the locks")
(defparameter *sync-n* 0 "locks in use")
(defparameter *in-trace* 0 "1 while an exception's stack trace is made")
(defparameter *ts-table* 0 "the blocks of thread statics (below)")
(defparameter *ts-n* 0)
(defconstant +intern-max+ 16384)
(defconstant +tobj-max+ 8192)
(defconstant +sync-max+ 1024)
(defmacro intern-table () '*tables*)
(defmacro tobj-table () `(w+ *tables* ,(* 4 +intern-max+)))
(defmacro thread-table () `(w+ *tables* ,(+ (* 4 +intern-max+) (* 8 +tobj-max+))))
(defmacro sync-table () `(w+ *tables* ,(+ (* 4 +intern-max+) (* 8 +tobj-max+) 1024)))
(defconstant +sync-bytes+ 16 "a lock: the object, its owner's thread + 1, how often it took it, pulses")

(defun runtime-reset ()
  "the runtime's own tables, at the library's start"
  (setq *tables* 0 *sync-n* 0 *oom* 0 *ts-table* 0 *ts-n* 0)
  nil)

(defun tables-ready (cpu)
  "1 when the tables are there; they are made at their first use"
  (declare (type cil cpu))
  (when (= *tables* 0)
    (setq *tables* (gc-block cpu (+ (* 4 +intern-max+) (* 8 +tobj-max+) 1024 (* +sync-bytes+ +sync-max+))))
    (when (/= *tables* 0)
      (let ((type (type-rec "System.OutOfMemoryException")))
        (setq *oom* (gc-new cpu type (fld type +typ-size+) 0)))))
  (if (= *tables* 0) 0 1))

(defun gc-mark-runtime ()
  (gc-mark *oom*)
  (dotimes (i *ts-n*)
    (let ((e (w+ *ts-table* (* 16 i)))) (gc-mark-static-block (rd32 e) (rd32 (+ e 8)))))
  (when (/= *tables* 0)
    (dotimes (i +intern-max+) (gc-mark (nth32 (intern-table) i)))
    (dotimes (i +tobj-max+) (gc-mark (nth32 (tobj-table) (+ 1 (* 2 i)))))
    (dotimes (i 256) (gc-mark (nth32 (thread-table) i)))
    ;; an object whose lock somebody holds
    (dotimes (i *sync-n*)
      (let ((e (w+ (sync-table) (* i +sync-bytes+))))
        (when (/= (rd32 (+ e 4)) 0) (gc-mark (rd32 e))))))
  nil)

(defun gc-forget-runtime ()
  "drop the locks of objects that are gone"
  (lets ((i u32 0))
    (loop while (< i *sync-n*) do
      (lets ((e u32 (w+ (sync-table) (* i +sync-bytes+))) (o u32 (rd32 e)))
        (if (or (< o *gc-base*) (>= o *gc-end*) (marked-p o))
            (inc i)
            (let ((last (w+ (sync-table) (* (- *sync-n* 1) +sync-bytes+))))
              (copy-bytes e last +sync-bytes+)
              (setq *sync-n* (- *sync-n* 1)))))))
  nil)

;;; ---- interned strings (III.4.16) --------------------------------------------------------------------------------

(defhelper intern-units ((ea u32) (n u32) (s u32) (add u32)) u32
  "the interned String of N units at EA; without one, S (0: a new one) becomes it if ADD is 1, else 0"
  (when (= (tables-ready cpu) 0) (throw-new :memory))
  (lets ((h u32 (units-hash ea n)) (i u32 0))
    (dotimes (k +intern-max+)
      (setq i (logand (+ h k) (- +intern-max+ 1)))
      (let ((at (nth32 (intern-table) i)))
        (declare (type u32 at))
        (when (= at 0)
          (when (= add 0) (ret 0))
          (when (= s 0) (setq s (chk (clr-string-new cpu ea n))))
          (set-nth32 (intern-table) i s)
          (ret s))
        (when (and (= (len-of at) n) (= (units-hash (w+ at 8) n) h))
          (let ((same 1))
            (declare (type u32 same))
            (dotimes (j n) (when (/= (char-at at j) (rd16 (+ ea (* 2 j)))) (setq same 0)))
            (when (= same 1) (ret at))))))
    (throw-new :memory "The table of interned strings is full.")))

(defun clr-intern (cpu ea units)
  "ldstr's String of the UTF-16 units at EA"
  (declare (type cil cpu) (type u32 ea units))
  (let ((s 0))
    (declare (type u32 s))
    (with-pins (setq s (intern-units cpu ea units 0 1)))
    s))

(defun isa.cil::cil-load-string (cpu us)
  "the String of the #US entry at US: a compressed length of bytes, the UTF-16 units and a flag byte (II.24.2.4)"
  (declare (type cil cpu) (type u32 us))
  (setq *sig-b* us)
  (let ((n (sig-number)))
    (declare (type u32 n))
    (clr-intern cpu *sig-b* (ash n -1))))

;;; ---- Type objects -----------------------------------------------------------------------------------------------

(defhelper type-object ((type u32)) u32
  "the one System.Type of the record TYPE"
  (when (= (tables-ready cpu) 0) (throw-new :memory))
  (dotimes (k +tobj-max+)
    (let ((i (logand (+ (ash type -4) k) (- +tobj-max+ 1))))
      (declare (type u32 i))
      (let ((rec (nth32 (tobj-table) (* 2 i))))
        (declare (type u32 rec))
        (when (= rec type) (ret (nth32 (tobj-table) (+ 1 (* 2 i)))))
        (when (= rec 0)
          (let ((o (chk (new-obj cpu (type-rec "System.RuntimeType")))))
            (set-i4 o "System.RuntimeType" "_record" type)
            (set-nth32 (tobj-table) (* 2 i) type)
            (set-nth32 (tobj-table) (+ 1 (* 2 i)) o)
            (ret o))))))
  (throw-new :memory))

(defmacro type-record (type-object) `(get-u4 ,type-object "System.RuntimeType" "_record"))

(defhelper isa.cil::cil-load-handle ((record u32) (table u8)) u64
  "ldtoken's value (III.4.17): the box of a RuntimeTypeHandle, RuntimeFieldHandle or RuntimeMethodHandle"
  (let* ((type (case table
                 (1 (type-rec "System.RuntimeTypeHandle"))
                 (4 (type-rec "System.RuntimeFieldHandle"))
                 (t (type-rec "System.RuntimeMethodHandle"))))
         (o (gc-new cpu type (fld type +typ-size+) 0)))
    (declare (type u32 type o))
    (when (= o 0) (throw-new :memory))
    (wr-ref (+ o +obj-header+) record)
    o))

(defun isa.cil::cil-typedref-type (cpu)
  (declare (type cil cpu) (ignore cpu))
  (type-rec "System.TypedReference"))

(defhelper sb-type-name ((sb u32) (type u32) (full u32)) u32
  "append TYPE's name, as Type.Name gives it, or as Type.ToString does when FULL is 1: with its namespace and its
arguments in brackets"
  (when (= type 0) (ret 0))
  (let ((kind (fld type +typ-kind+)) (elem (fld type +typ-elem+)))
    (declare (type u32 kind elem))
    (when (or (flagp (fld type +typ-flags+) +typf-array+) (= kind +et-byref+) (= kind +et-ptr+))
      (chk (sb-type-name cpu sb elem full))
      (cond ((= kind +et-byref+) (chk (sb-char cpu sb 38)))
            ((= kind +et-ptr+) (chk (sb-char cpu sb 42)))
            (t (chk (sb-char cpu sb 91))
               (when (= kind +et-array+)
                 (dotimes (k (- (ash (fld type +typh-arity+) -24) 1)) (chk (sb-char cpu sb 44))))
               (chk (sb-char cpu sb 93))))
      (ret 0))
    (when (= full 1)
      (let ((ns (fld type +typ-namespace+)))
        (declare (type u32 ns))
        (when (and (/= ns 0) (/= (rd8 ns) 0))
          (chk (sb-utf8 cpu sb ns))
          (chk (sb-char cpu sb 46)))))
    (chk (sb-utf8 cpu sb (fld type +typ-name+)))
    (let ((inst (fld type +typ-inst+)))
      (declare (type u32 inst))
      (when (and (= full 1) (/= inst 0))
        (chk (sb-char cpu sb 91))
        (dotimes (k (rd32 inst))
          (when (> k 0) (chk (sb-char cpu sb 44)))
          (chk (sb-type-name cpu sb (nth32 inst (+ k 1)) 1)))
        (chk (sb-char cpu sb 93))))
    0))

(defhelper type-full-name ((type u32)) u32
  "a String"
  (let ((sb (chk (sb-new cpu))))
    (chk (sb-type-name cpu sb type 1))
    (sb-string cpu sb)))

;;; ---- stack traces -----------------------------------------------------------------------------------------------

(defconstant +trace-max+ 64 "the frames that a trace names")

(defhelper sb-frame ((sb u32) (mth u32)) u32
  (when (= mth 0) (ret 0))
  (when (> (get-u4 sb "System.Text.StringBuilder" "_length") 0) (chk (sb-char cpu sb 10)))
  (chk (sb-lit sb "   at "))
  (when (/= (fld mth +mth-owner+) 0)
    (chk (sb-type-name cpu sb (fld mth +mth-owner+) 1))
    (chk (sb-char cpu sb 46)))
  (when (> (fld mth +member-name+) 0) (chk (sb-utf8 cpu sb (fld mth +member-name+))))
  (sb-lit sb "()"))

(defhelper stack-trace () u32
  "a String: the managed frames of the thread, the newest first"
  (lets ((sb u32 (chk (sb-new cpu))) (fp u16 (cil-fp cpu)) (depth u32 (cil-depth cpu)) (n u32 0))
    (chk (sb-frame cpu sb (cil-mth cpu)))
    (loop while (and (> depth 0) (< n +trace-max+)) do
      (let ((mth (wrap 32 (aref (cil-slots cpu) (wrap 16 (+ fp +frame-mth+))))))
        (chk (sb-frame cpu sb mth))
        (setq fp (wrap 16 (aref (cil-slots cpu) (wrap 16 (+ fp +frame-fp+)))) depth (- depth 1))
        (inc n)))
    (sb-string cpu sb)))

(defun note-throw (cpu o)
  "the exception O is thrown from here: its stack trace. What goes wrong in making it is not to hide O"
  (declare (type cil cpu) (type u32 o))
  (when (and (/= o 0) (/= o *oom*) (< (* 64 *gc-live*) (* 63 (- *gc-end* *gc-base*))) (= *in-trace* 0))
    (setq *in-trace* 1)
    (let ((s (stack-trace cpu)))
      (declare (type u32 s))
      (if (pending-p) (catch-pending) (set-ref o "System.Exception" "_stackTrace" s)))
    (setq *in-trace* 0))
  nil)

;;; ---- delegates (II.14.6) ----------------------------------------------------------------------------------------
;;; _target: the receiver, null for a static method; _method: the record, or _native: a native function; _next: the
;;; delegate called before this one in a list (an invocation list is a chain, its last member first)

(defhelper delegate-new () u64
  ".ctor(object, native int): the second is ldftn's or ldvirtftn's method record"
  (lets ((base u16 (wrap 16 (- (cil-sp cpu) 3))) (d u32 (wrap 32 (arg-slot 0))) (target u32 (wrap 32 (arg-slot 1)))
         (ptr u64 (arg-slot 2)))
    (when (= d 0) (throw-new :null))
    (when (= ptr 0) (throw-new :argument "The method pointer is null."))
    (set-ref d "System.Delegate" "_target" target)
    (set-u8 d "System.Delegate" "_method" ptr)
    0))

(defun push-given (cpu base given)
  "push the GIVEN arguments that follow the delegate at BASE again"
  (declare (type cil cpu) (type u16 base) (type u32 given))
  (dotimes (k given)
    (let* ((i (wrap 16 (+ base 1 k))) (kind (aref (cil-kinds cpu) i)))
      (declare (type u16 i) (type u8 kind))
      (push-slot (aref (cil-slots cpu) i) (logand kind #x7F))))
  nil)
(defhelper native-delegate-call ((invoke u32) (ptr u64)) u64
  (let ((ok (clr-os-native-delegate cpu invoke ptr)))
    (declare (type s32 ok))
    (when (pending-p) (ret 0))
    (when (<= ok 0) (throw-new :platform "The system calls no native function through a delegate."))
    (when (= (fld invoke +mth-ret-kind+) +ret-void+) (ret 0))
    (let ((sp (wrap 16 (- (cil-sp cpu) 1))))
      (declare (type u16 sp))
      (setf (cil-sp cpu) sp)
      (aref (cil-slots cpu) sp))))

(defhelper delegate-call ((d u32) (nargs u32) (base u16)) u64
  "call the one method of D on the NARGS arguments at BASE -> the result's slot"
  (lets ((target u32 (get-ref d "System.Delegate" "_target")) (m u32 (wrap 32 (get-u8 d "System.Delegate" "_method")))
         (given u32 (- nargs 1)))
    (when (/= (get-u8 d "System.Delegate" "_native") 0)
      (setq m (find-named (type-of d) "Invoke"))
      (push-given cpu base given)
      (ret (native-delegate-call cpu m (get-u8 d "System.Delegate" "_native"))))
    (when (= m 0) (throw-new :null))
    (cond ((flagp (fld m +mth-flags+) +mthf-static+)
           ;; closed over its first argument, when it takes one more (II.14.6.1)
           (when (= (fld m +mth-nargs+) (+ given 1)) (push-ref target)))
          ((= (fld m +mth-nargs+) (+ given 1))
           (when (= target 0) (throw-new :null))
           (push-this target m)))
    ;; else an open instance method: its receiver is the first argument given
    (push-given cpu base given)
    (invoke-mth cpu m)))

(defhelper delegate-invoke ((mth u32)) u64 (delegate-run cpu (fld mth +mth-nargs+)))

(defhelper delegate-run ((nargs u32)) u64
  "Invoke: the methods of the list in order, the last one's result (II.14.6.2). The delegate and its arguments, NARGS
slots, are pushed, and stay"
  (lets ((base u16 (wrap 16 (- (cil-sp cpu) nargs))) (d u32 (wrap 32 (arg-slot 0)))
         (n u32 0) (at u32 d) (r u64 0))
    (when (= d 0) (throw-new :null))
    (loop while (/= at 0) do (inc n) (setq at (get-ref at "System.Delegate" "_next")))
    (loop while (> n 0) do
      (setq n (- n 1) at d)
      (dotimes (k n) (setq at (get-ref at "System.Delegate" "_next")))
      (setq r (chk (delegate-call cpu at nargs base))))
    r))

;;; ---- locks (System.Threading.Monitor, +mthf-synchronized+) ------------------------------------------------------

(defun sync-of (o add)
  "the entry of the object O, made when ADD is 1 -> its address, or 0"
  (declare (type u32 o add))
  (dotimes (i *sync-n*)
    (let ((e (w+ (sync-table) (* i +sync-bytes+))))
      (when (= (rd32 e) o) (return-from sync-of e))))
  (when (or (= add 0) (>= *sync-n* +sync-max+)) (return-from sync-of 0))
  (let ((e (w+ (sync-table) (* *sync-n* +sync-bytes+))))
    (setq *sync-n* (+ *sync-n* 1))
    (wr32 e o) (wr32 (+ e 4) 0) (wr32 (+ e 8) 0) (wr32 (+ e 12) 0)
    e))

(defhelper monitor-enter ((o u32) (usec s64)) u32
  "take O's lock, within USEC microseconds, -1 for any time -> 1, or 0 when that time passed"
  (when (= o 0) (throw-new :argument-null))
  (when (= (tables-ready cpu) 0) (throw-new :memory))
  (lets ((me u32 (+ 1 (clr-os-self))) (end u64 (wrap 64 (+ (clr-os-tick-usec) (max usec 0)))))
    (loop
      (let ((e (sync-of o 1)))
        (declare (type u32 e))
        (when (= e 0) (throw-new :memory "Too many locks."))
        (when (or (= (rd32 (+ e 4)) 0) (= (rd32 (+ e 4)) me))
          (wr32 (+ e 4) me)
          (wr32 (+ e 8) (+ 1 (rd32 (+ e 8))))
          (ret 1)))
      (when (and (>= usec 0) (>= (clr-os-tick-usec) end)) (ret 0))
      (when (= (clr-os-pause 50) 0)
        (if (>= usec 0) (ret 0) (throw-new :sync "The lock's owner cannot run: the program waits for itself."))))))

(defhelper monitor-exit ((o u32)) u32
  (when (= o 0) (throw-new :argument-null))
  (let ((e (if (= *tables* 0) 0 (sync-of o 0))))
    (declare (type u32 e))
    (when (or (= e 0) (/= (rd32 (+ e 4)) (+ 1 (clr-os-self))))
      (throw-new :sync "Object synchronization method was called from an unsynchronized block of code."))
    (wr32 (+ e 8) (- (rd32 (+ e 8)) 1))
    (when (= (rd32 (+ e 8)) 0) (wr32 (+ e 4) 0))
    1))

(defhelper monitor-wait ((o u32) (usec s64)) u32
  "leave O's lock until a pulse, or for USEC microseconds, and take it again -> 1, or 0 when the time passed"
  (let ((e (if (or (= o 0) (= *tables* 0)) 0 (sync-of o 0))))
    (declare (type u32 e))
    (when (or (= e 0) (/= (rd32 (+ e 4)) (+ 1 (clr-os-self))))
      (throw-new :sync "Object synchronization method was called from an unsynchronized block of code."))
    (lets ((count u32 (rd32 (+ e 8))) (pulses u32 (rd32 (+ e 12))) (me u32 (+ 1 (clr-os-self))) (woken u32 0)
           (end u64 (wrap 64 (+ (clr-os-tick-usec) (max usec 0)))))
      (wr32 (+ e 4) 0) (wr32 (+ e 8) 0)
      (loop
        (setq e (sync-of o 1))
        ;; a pulse wakes every waiter here, which III and the library allow: a wait is in a loop that checks
        (when (/= (rd32 (+ e 12)) pulses) (setq woken 1) (return))
        (when (and (>= usec 0) (>= (clr-os-tick-usec) end)) (return))
        (when (= (clr-os-pause 50) 0)
          (when (< usec 0) (throw-new :sync "No other thread can pulse the object."))
          (return)))
      (loop
        (setq e (sync-of o 1))
        (when (= (rd32 (+ e 4)) 0) (return))
        (when (= (clr-os-pause 50) 0) (throw-new :sync)))
      (wr32 (+ e 4) me) (wr32 (+ e 8) count)
      woken)))

(defhelper monitor-pulse ((o u32)) u32
  (let ((e (if (or (= o 0) (= *tables* 0)) 0 (sync-of o 0))))
    (declare (type u32 e))
    (when (or (= e 0) (/= (rd32 (+ e 4)) (+ 1 (clr-os-self))))
      (throw-new :sync "Object synchronization method was called from an unsynchronized block of code."))
    (wr32 (+ e 12) (+ 1 (rd32 (+ e 12))))
    1))

(defun isa.cil::cil-synchronize (cpu mth obj enter)
  "a synchronized method begins (ENTER 1) or ends: the lock of its receiver, or of its type (II.15.4.3.3)"
  (declare (type cil cpu) (type u32 mth) (type u64 obj) (type u32 enter))
  (with-pins
    (let ((o (if (flagp (fld mth +mth-flags+) +mthf-static+) (type-object cpu (fld mth +mth-owner+)) (wrap 32 obj))))
      (declare (type u32 o))
      (unless (pending-p)
        (if (= enter 1) (monitor-enter cpu o -1) (monitor-exit cpu o)))))
  nil)

;;; ---- finalizers -------------------------------------------------------------------------------------------------

(defun run-finalizers (cpu)
  "the finalizers of what the collector found unreachable. An exception that leaves one is dropped"
  (declare (type cil cpu))
  (loop while (> *fin-ready* 0) do
    (with-pins
      (let* ((o (nth32 *fin-list* (- +fin-max+ *fin-ready*))) (m (nth32 (fld (type-of o) +typ-vtable+) +vs-finalize+)))
        (declare (type u32 o m))
        (gc-pin o)
        (setq *fin-ready* (- *fin-ready* 1))
        (push-ref o)
        (invoke-mth cpu m)
        (when (pending-p) (catch-pending)))))
  nil)

(defun clr-exit-finalizers (cpu)
  "the process ends: what waits for its finalizer gets it"
  (declare (type cil cpu))
  (run-finalizers cpu))

;; (call-fn d (slot kind)...) call the delegate D from a body -> its result's slot; an exception leaves the body
(defmacro call-fn (d &rest args)
  `(progn (push-ref ,d)
          ,@(loop for (x kind) in args collect `(push-slot ,x ,kind))
          (let ((fn-result (chk (delegate-run cpu ,(+ 1 (length args))))))
            (setf (cil-sp cpu) (wrap 16 (- (cil-sp cpu) ,(+ 1 (length args)))))
            fn-result)))

;; a static field of the library's own, in its type's block
(defmacro static-at (type field) `(w+ (fld (type-rec ,type) +typ-statics+) (foff ,type ,field)))
(defmacro ref-at (data type field) "a reference in a value type whose data is at DATA" `(rd-ref (fat-v ,data ,type ,field)))

;;; ---- thread statics (+fldf-thread+, II.22.10's System.ThreadStaticAttribute) ------------------------------------
;;; an entry: the type, the thread, its block of the type's statics, 0. The fields lie in it as in +TYP-STATICS+; a
;;; thread finds them 0, whatever the class constructor wrote for its own

(defconstant +ts-max+ 2048)

(defun statics-bytes (type)
  "the room that TYPE's static fields take"
  (declare (type u32 type))
  (lets ((n u32 0))
    (dotimes (i (fld type +typ-n-fields+))
      (let ((f (nth32 (fld type +typ-fields+) i)))
        (declare (type u32 f))
        (when (and (flagp (fld f +fld-flags+) +fldf-static+) (not (flagp (fld f +fld-flags+) +fldf-literal+)))
          (setq n (max n (w+ (fld f +fld-off+) (if (= (fld f +fld-type+) 0) 8 (value-bytes (fld f +fld-type+)))))))))
    n))

(defhelper isa.cil::cil-thread-static ((fld u32)) u32
  "the address of the thread static field FLD for the thread at work"
  (lets ((type u32 (fld fld +fld-owner+)) (me u32 (clr-os-self)) (block-at u32 0) (spare u32 0))
    (when (= *ts-table* 0) (setq *ts-table* (gc-block cpu (* 16 +ts-max+))) (when (= *ts-table* 0) (throw-new :memory)))
    (dotimes (i *ts-n*)
      (let ((e (w+ *ts-table* (* 16 i))))
        (declare (type u32 e))
        (when (and (= (rd32 e) type) (= (rd32 (+ e 4)) me)) (ret (w+ (rd32 (+ e 8)) (fld fld +fld-off+))))
        ;; a block that an ended thread left
        (when (and (= (rd32 e) type) (= (rd32 (+ e 4)) #xFFFFFFFF)) (setq spare e))))
    (when (/= spare 0)
      (wr32 (+ spare 4) me)
      (ret (w+ (rd32 (+ spare 8)) (fld fld +fld-off+))))
    (when (>= *ts-n* +ts-max+) (throw-new :memory "Too many blocks of thread statics."))
    (setq block-at (meta-new cpu (statics-bytes type)))
    (when (= block-at 0) (throw-new :memory))
    (let ((e (w+ *ts-table* (* 16 *ts-n*))))
      (wr32 e type) (wr32 (+ e 4) me) (wr32 (+ e 8) block-at)
      (setq *ts-n* (+ *ts-n* 1))
      (w+ block-at (fld fld +fld-off+)))))

(defun thread-statics-drop (thread)
  "THREAD has ended: its blocks are zero and free for another"
  (declare (type u32 thread))
  (dotimes (i *ts-n*)
    (let ((e (w+ *ts-table* (* 16 i))))
      (declare (type u32 e))
      (when (= (rd32 (+ e 4)) thread)
        (wr32 (+ e 4) #xFFFFFFFF)
        (dotimes (k (statics-bytes (rd32 e))) (wr8 (+ (rd32 (+ e 8)) k) 0)))))
  nil)
