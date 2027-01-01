;;;; bus-i386.lisp - IA-32's loads and stores through the rights of the process's pages (vmpage.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The bus of src/isa/x86/ia32/bus.lisp (XSPE_I386_BUS, src/sys/win32/machine.cmake), its functions of 8 to 64 bits
;;;; defined again; those of 128 are two of 64. The step's own reads of an instruction come here as loads: whether code
;;;; may run there is fetch.lisp's. A REP string instruction counts the repetition that faults as done *(a gap of the
;;;; step: ECX is one less than the processor's)*.

(in-package :isa.i386)

(defun i386-bus-read8 (a) (declare (type u32 a)) (if (= (os.win32::vm-load-ok a 1) 1) (mem-read 8 a :le) 0))
(defun i386-bus-read16 (a) (declare (type u32 a)) (if (= (os.win32::vm-load-ok a 2) 1) (mem-read 16 a :le) 0))
(defun i386-bus-read32 (a) (declare (type u32 a)) (if (= (os.win32::vm-load-ok a 4) 1) (mem-read 32 a :le) 0))
(defun i386-bus-read64 (a) (declare (type u32 a)) (if (= (os.win32::vm-load-ok a 8) 1) (mem-read 64 a :le) 0))
(defun i386-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (when (= (os.win32::vm-store-ok a 1) 1) (mem-write 8 a v :le))
  nil)
(defun i386-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (when (= (os.win32::vm-store-ok a 2) 1) (mem-write 16 a v :le))
  nil)
(defun i386-bus-write32 (a v)
  (declare (type u32 a) (type u32 v))
  (when (= (os.win32::vm-store-ok a 4) 1) (mem-write 32 a v :le))
  nil)
(defun i386-bus-write64 (a v)
  (declare (type u32 a) (type u64 v))
  (when (= (os.win32::vm-store-ok a 8) 1) (mem-write 64 a v :le))
  nil)
