;;;; hooks.lisp - what the runtime needs of a system: its threads, console, files and clock, each refused until defined.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A system defines these again over its own calls (src/os/win32/cil does over the NT process). Addresses are in
;;;; low guest memory. README.md, "What a system defines".

(in-package :os.clr)

(declaim (notinline clr-module-type clr-module-method-instance clr-module-method-ready clr-os-write clr-os-read clr-os-utc-ticks clr-os-tick-usec clr-os-exit
                    clr-os-self clr-os-thread-start clr-os-thread-ended-p clr-os-pause clr-os-slots clr-os-slot
                    clr-os-stop-world clr-os-resume-world clr-os-file-open clr-os-file-size clr-os-file-read
                    clr-os-file-write clr-os-file-close clr-os-arg clr-os-env clr-os-native-thunk
                    clr-os-native-delegate))

(defun clr-module-type (module token)
  "the record of the type that the TypeDefOrRef or TypeSpec TOKEN of MODULE names, 0 for none"
  (declare (type u32 module token) (ignore module token))
  0)

(defun clr-module-method-instance (cpu mth inst)
  "the instance of the generic method MTH of a module with the arguments of the table INST (a count, type records), or 0"
  (declare (type cil cpu) (type u32 mth inst) (ignore cpu mth inst))
  0)
(defun clr-module-method-ready (cpu mth)
  "1 once the types of the slots of a module's method MTH are in its record (+MTH-LOCALS-SIG+), which reflection reads"
  (declare (type cil cpu) (type u32 mth) (ignore cpu))
  (if (= (rd32 (+ mth +mth-locals-sig+)) 0) 0 1))

;;; the console: STREAM 1 is the output, 2 the errors
(defun clr-os-write (stream ea n)
  "write N bytes -> 1, or 0 when it cannot"
  (declare (type u32 stream ea n) (ignore stream ea n))
  0)
(defun clr-os-read (ea n)
  "up to N bytes of the console's input -> how many, 0 at its end, or -1 for no input"
  (declare (type u32 ea n) (ignore ea n))
  -1)

;;; the clock
(defun clr-os-utc-ticks ()
  "the time in units of 100 ns since 0001-01-01 UTC, 0 for no clock"
  0)
(defun clr-os-tick-usec ()
  "microseconds since some start, which never go back; 0 for no clock"
  0)

;;; the process
(defun clr-os-exit (code)
  "end the process -> 1 when it ends (the body returns, and no managed code goes on), else 0"
  (declare (type s32 code) (ignore code))
  0)
(defun clr-os-arg (i ea n)
  "the UTF-16 units of command line argument I (0: the program) at EA, at most N -> how many, -1 for no such one"
  (declare (type u32 i ea n) (ignore i ea n))
  -1)
(defun clr-os-env (name units ea n)
  "the value of the environment variable of UNITS UTF-16 units at NAME, as CLR-OS-ARG"
  (declare (type u32 name units ea n) (ignore name units ea n))
  -1)

;;; threads. A thread has a number below 256
(defun clr-os-self () "the number of the thread at work" 0)
(defun clr-os-thread-start (thread-object)
  "start a thread that calls (CLR-OS-THREAD-MAIN cpu THREAD-OBJECT) with a CIL state of its own, whose CIL-LMEM and
CIL-LEND bound the memory of its localloc -> its number, or -1"
  (declare (type u32 thread-object) (ignore thread-object))
  -1)
(defun clr-os-thread-ended-p (thread)
  "1 when THREAD has ended"
  (declare (type u32 thread) (ignore thread))
  1)
(defun clr-os-pause (usec)
  "let other threads run, for at least USEC microseconds -> 1, or 0 when there is no other thread to wait for"
  (declare (type u64 usec) (ignore usec))
  0)
(defun clr-os-slots (thread)
  "how many slots of THREAD are roots: those below its CIL-SP and, as one more, its CIL-EXO; 0 for the thread at work and
for a number with no thread"
  (declare (type u32 thread) (ignore thread))
  0)
(defun clr-os-slot (thread k)
  "slot K of THREAD"
  (declare (type u32 thread k) (ignore thread k))
  0)
(defun clr-os-stop-world ()
  "return once every other thread stands at a safe point (between two instructions)"
  nil)
(defun clr-os-resume-world () "let them go on" nil)

;;; files: the path is UTF-16 units. MODE 0 reads, 1 makes or empties and writes, 2 appends
(defun clr-os-file-open (path units mode)
  "-> a handle, or -1 for no such file, -2 for a refusal"
  (declare (type u32 path units mode) (ignore path units mode))
  -2)
(defun clr-os-file-size (h) (declare (type s32 h) (ignore h)) -1)
(defun clr-os-file-read (h off ea n)
  "-> the bytes read, or -1"
  (declare (type s32 h) (type u64 off) (type u32 ea n) (ignore h off ea n))
  -1)
(defun clr-os-file-write (h ea n)
  "-> the bytes written, or -1"
  (declare (type s32 h) (type u32 ea n) (ignore h ea n))
  -1)
(defun clr-os-file-close (h) (declare (type s32 h) (ignore h)) nil)

;;; interop: the native code that calls the delegate, for Marshal.GetFunctionPointerForDelegate
(defun clr-os-native-thunk (delegate)
  "-> its address, or 0"
  (declare (type u32 delegate) (ignore delegate))
  0)
(defun clr-os-native-delegate (cpu invoke ptr)
  "call the native function at PTR with the arguments on top of the stack, one fewer than INVOKE has, and the types and
the marshalling of INVOKE, the record of a delegate type's Invoke. They are taken off and the result, if INVOKE gives
one, is pushed, as a call does -> 1, 0 with an exception pending, or -1 for a system that calls none"
  (declare (type cil cpu) (type u32 invoke) (type u64 ptr) (ignore cpu invoke ptr))
  -1)
