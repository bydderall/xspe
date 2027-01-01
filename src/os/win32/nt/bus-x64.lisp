;;;; bus-x64.lisp - x86-64's loads, stores and fetches through the rights of the process's pages (vmpage.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The bus of src/isa/x86/bus.lisp (XSPE_X86_BUS, src/sys/win32/machine.cmake), its functions defined again.

(in-package :isa.x86)

(defun x86-bus-read8 (a) (declare (type u64 a)) (if (= (os.win32::vm-load-ok a 1) 1) (mem-read 8 a :le) 0))
(defun x86-bus-read16 (a) (declare (type u64 a)) (if (= (os.win32::vm-load-ok a 2) 1) (mem-read 16 a :le) 0))
(defun x86-bus-read32 (a) (declare (type u64 a)) (if (= (os.win32::vm-load-ok a 4) 1) (mem-read 32 a :le) 0))
(defun x86-bus-read64 (a) (declare (type u64 a)) (if (= (os.win32::vm-load-ok a 8) 1) (mem-read 64 a :le) 0))
(defun x86-bus-write8 (a v)
  (declare (type u64 a) (type u8 v))
  (when (= (os.win32::vm-store-ok a 1) 1) (mem-write 8 a v :le))
  nil)
(defun x86-bus-write16 (a v)
  (declare (type u64 a) (type u16 v))
  (when (= (os.win32::vm-store-ok a 2) 1) (mem-write 16 a v :le))
  nil)
(defun x86-bus-write32 (a v)
  (declare (type u64 a) (type u32 v))
  (when (= (os.win32::vm-store-ok a 4) 1) (mem-write 32 a v :le))
  nil)
(defun x86-bus-write64 (a v)
  (declare (type u64 a) (type u64 v))
  (when (= (os.win32::vm-store-ok a 8) 1) (mem-write 64 a v :le))
  nil)
;; the instruction's N bytes at A may run: execute on their pages, else the #PF of an execute
(defun x86-bus-fetch-ok (a n)
  (declare (type u64 a n))
  (let ((ok (os.win32::vm-access-ok a n os.win32::+vm-x+ os.win32::+pf-exec+)))
    (declare (type u32 ok))
    ;; what the decoder read there is not kept: the page may hold code once it is mapped
    (when (= ok 0) (x86-cache-flush))
    ok))
