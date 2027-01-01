;;;; hooks.lisp - what CIL instructions ask of the loader and of the class library.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each function is declared notinline and has a default; the area named on it defines it again in a file
;;;; loaded later. A hook that fails raises (CIL-EXC is then not 0) and the instruction writes nothing more.
;;;; Records are addresses in low guest memory (state.lisp).

(in-package :isa.cil)

(declaim (notinline cil-resolve-token cil-slot-type cil-array-type cil-native-call cil-internal-call
                    cil-load-string cil-alloc-object cil-run-cctor cil-cast-p cil-find-virtual cil-throw-kind cil-unhandled
                    cil-native-calli cil-thread-static cil-load-handle cil-typedref-type cil-synchronize))

;;; ---- the loader (src/os/win32/cil) --------------------------------------------------------------

(defun cil-resolve-token (cpu mth token)
  "What TOKEN names in the module of method MTH, 0 after a raise. By its table (ECMA-335 III.1.9, II.22): 01, 02,
1B a type record; 04 a field; 06, 2B a method; 0A a method or a field; 11 (calli) the signature's first byte; 70
(ldstr) the compressed length that starts the #US entry. Default: TOKEN is the address itself."
  (declare (type cil cpu) (type (unsigned-byte 32) mth token) (ignore mth))
  (when (= token 0)
    (with-isa (cil) (raise :unresolved :address token)))
  token)

(defun cil-slot-type (cpu mth index)
  "Type record of slot INDEX of MTH, 0 when unknown. The slots are the locals, then the arguments (the receiver
first), then the result. Default: entry INDEX of the table of 32-bit type records at +MTH-LOCALS-SIG+."
  (declare (type cil cpu) (type (unsigned-byte 32) mth index) (ignorable cpu))
  (with-isa (cil)
    (let ((table (mem 32 (+ mth +mth-locals-sig+))))
      (declare (type (unsigned-byte 32) table))
      (if (= table 0) 0 (mem 32 (+ table (* 4 index)))))))

(defun cil-array-type (cpu elem)
  "Type record of the vector (ECMA-335 I.8.9.1) whose elements are of type ELEM; 0 after a raise. Default: ELEM,
which then stands for the array as well."
  (declare (type cil cpu) (type (unsigned-byte 32) elem) (ignore cpu))
  elem)

(defun cil-native-call (cpu mth)
  "Call the native code of MTH (P/Invoke). Its arguments are the top of the evaluation stack; the hook takes them
off and pushes the result in its slot form (state.lisp, +K-*+), if MTH has one; the caller then marks its kind."
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil) (raise :refused :address mth))
  nil)

(defun cil-native-calli (cpu mth sig ptr)
  "calli in MTH with the unmanaged signature at SIG (II.23.2.3) of the native code at PTR, which is off the stack;
arguments and result as of CIL-NATIVE-CALL, the result with its kind (CIL-KINDS, +K-*+)."
  (declare (type cil cpu) (type (unsigned-byte 32) mth sig) (type (unsigned-byte 64) ptr) (ignore mth ptr))
  (with-isa (cil) (raise :refused :address sig))
  nil)

(defun cil-unhandled (cpu obj)
  "No managed frame handles the exception OBJ, and none is unwound yet. A hook that returns with neither CIL-HALT nor
CIL-EXC set lets the frames up to the CIL-INVOKE that began them unwind, and that returns 0 with OBJ pending.
Default: the machine halts with it."
  (declare (type cil cpu) (type (unsigned-byte 64) obj))
  (with-isa (cil)
    (setf (cil-halt cpu) +halt-uncaught+)
    (raise :refused :address (wrap 32 obj)))
  nil)

;;; ---- the class library (src/os/clr) -------------------------------------------------------------

(defun cil-internal-call (cpu mth)
  "Run the internal call of MTH (number at +MTH-NATIVE+); arguments and result as of CIL-NATIVE-CALL."
  (declare (type cil cpu) (type (unsigned-byte 32) mth))
  (with-isa (cil) (raise :refused :address mth))
  nil)

(defun cil-load-string (cpu us)
  "Reference to the interned string of the #US entry at US, which starts with its compressed length (ECMA-335
II.24.2.4, III.4.16); 0 after a raise."
  (declare (type cil cpu) (type (unsigned-byte 32) us))
  (with-isa (cil) (raise :refused :address us))
  0)

(defun cil-alloc-object (cpu type bytes len)
  "Reference to a new zeroed object of TYPE, BYTES long with its header, LEN in the header's second word; 0 after
a raise. May collect: the caller holds no other reference outside the evaluation stack and CIL-EXO. An object never
moves, since a byref may point into it. Default: from CIL-HEAP up to CIL-HEND, never freed."
  (declare (type cil cpu) (type (unsigned-byte 32) type len) (type (unsigned-byte 64) bytes))
  (with-isa (cil)
    (let ((a (cil-heap cpu))
          (room (if (< (cil-hend cpu) (cil-heap cpu)) 0 (- (cil-hend cpu) (cil-heap cpu))))
          (n 0))
      (declare (type (unsigned-byte 32) a room n))
      (cond ((or (> bytes room) (> (logand (+ bytes 7) #x1FFFFFFF8) room))
             (raise :refused :address type)
             0)
            (t
             (setq n (wrap 32 (logand (+ bytes 7) #x1FFFFFFF8)))
             (setf (cil-heap cpu) (wrap 32 (+ a n)))
             (let ((i 0))
               (declare (type (unsigned-byte 32) i))
               (loop (when (>= i n) (return))
                     (set-mem 64 (+ a i) 0)
                     (setq i (wrap 32 (+ i 8)))))
             (set-mem 32 (+ a +obj-type+) type)
             (set-mem 32 (+ a +obj-len+) len)
             a)))))

(defun cil-run-cctor (cpu type)
  "1 when the class constructor of TYPE has run or TYPE has none. 0 when the instruction is not to go on: the
hook raised, or it entered the constructor's frame and the instruction runs again after it. Default: refuses a
type with a constructor that has not run."
  (declare (type cil cpu) (type (unsigned-byte 32) type))
  (with-isa (cil)
    (cond ((or (= type 0)
               (= (mem 32 (+ type +typ-cctor+)) 0)
               (/= (mem 32 (+ type +typ-cctor-state+)) 0))
           1)
          (t (raise :refused :address type) 0))))

(defun cil-cast-p (cpu obj type)
  "1 when the object OBJ (not null) is an instance of TYPE (ECMA-335 III.4.6), else 0. Default: along the parents."
  (declare (type cil cpu) (type (unsigned-byte 64) obj) (type (unsigned-byte 32) type) (ignorable cpu))
  (with-isa (cil)
    (let ((at (mem 32 (+ obj +obj-type+))))
      (declare (type (unsigned-byte 32) at))
      (loop
        (when (= at type) (return 1))
        (when (= at 0) (return 0))
        (setq at (mem 32 (+ at +typ-parent+)))))))

(defun cil-find-virtual (cpu obj mth)
  "Method record that a virtual call of MTH on OBJ (not null) runs; 0 after a raise. Default: the vtable of the
object's type; the methods of an interface are refused."
  (declare (type cil cpu) (type (unsigned-byte 64) obj) (type (unsigned-byte 32) mth))
  (with-isa (cil)
    (let ((slot (mem 32 (+ mth +mth-vslot+)))
          (owner (mem 32 (+ mth +mth-owner+)))
          (type (mem 32 (+ obj +obj-type+)))
          (found 0))
      (declare (type (unsigned-byte 32) slot owner type found))
      (cond ((= (logand (mem 32 (+ mth +mth-flags+)) +mthf-virtual+) 0) mth)
            ((and (/= owner 0) (/= (logand (mem 32 (+ owner +typ-flags+)) +typf-interface+) 0))
             (raise :refused :address mth)
             0)
            ((>= slot (mem 32 (+ type +typ-n-vtable+)))
             (raise :unresolved :address mth)
             0)
            (t
             (setq found (mem 32 (+ (mem 32 (+ type +typ-vtable+)) (* 4 slot))))
             (when (= found 0) (raise :unresolved :address mth))
             found)))))

(defun cil-thread-static (cpu fld)
  "address of the thread static field FLD for the thread of CPU; 0 after a raise."
  (declare (type cil cpu) (type (unsigned-byte 32) fld))
  (with-isa (cil) (raise :refused :address fld))
  0)

(defun cil-load-handle (cpu record table)
  "reference to a new box of the handle of RECORD: a RuntimeTypeHandle (TABLE 1), RuntimeFieldHandle (4) or
RuntimeMethodHandle (6) (III.4.17, III.4.22); 0 after a raise."
  (declare (type cil cpu) (type (unsigned-byte 32) record) (type (unsigned-byte 8) table) (ignore table))
  (with-isa (cil) (raise :refused :address record))
  0)

(defun cil-typedref-type (cpu)
  "type record of System.TypedReference, its data two pointers: the address, the type record; 0 after a raise."
  (declare (type cil cpu))
  (with-isa (cil) (raise :refused))
  0)

(defun cil-synchronize (cpu mth obj enter)
  "take (ENTER 1) or give back (0) the lock of OBJ, or for OBJ 0 that of the type of the static method MTH, which has
+MTHF-SYNCHRONIZED+."
  (declare (type cil cpu) (type (unsigned-byte 32) mth) (type (unsigned-byte 64) obj) (type (unsigned-byte 8) enter)
           (ignore obj enter))
  (with-isa (cil) (raise :refused :address mth))
  nil)

(defun cil-throw-kind (cpu kind)
  "Managed exception object of the trap KIND (a +EXC-*+ code), 0 when there is none: the trap then stays in
CIL-EXC and the machine stops. Default: 0."
  (declare (type cil cpu) (type (unsigned-byte 8) kind) (ignore cpu kind))
  0)
