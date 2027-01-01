;;;; r3kps1stub.lisp - minimal sys.ps1 stub for tests/rec/r3kppc.lisp (modeled on vrn64.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ps1
  (:use :cl :core :isa.mips))

(in-package :sys.ps1)

(declaim (type u64 *insns* *now* *next-event* *dma-busy-until*)
         (type u32 *cpi* *fetch-cycles* *data-cycles* *fetch-word*))
(defparameter *insns* 0)
(defparameter *now* 0)
(defparameter *next-event* 1000000)
(defparameter *dma-busy-until* 0)
(defparameter *cpi* 1)
(defparameter *fetch-cycles* 1)
(defparameter *data-cycles* 0)
(defparameter *fetch-word* 0)

(define-code-watch :base 0 :bytes #x200000 :views (#x00000000 #x80000000 #xA0000000))

(defmacro ram-read32 (p) `(bswap 32 (mem-read 32 ,p)))

(defun fetch-cycles (addr phys)
  (declare (type u32 addr phys) (ignore addr phys))
  1)

(defun fetch-run-cycles (addr phys n)
  (declare (type u32 addr phys n) (ignore addr phys))
  n)

(defun fetch-line-cycles (addr phys n)
  (declare (type u32 addr phys n) (ignore addr phys))
  (logior (ash n 9) 256 1))

(define-access-costs :pipeline :key :sys.ps1
  :clock *now*
  :each *cpi*
  :record (*fetch-cycles* *data-cycles* *fetch-word*)
  :fetch (:one fetch-cycles :run fetch-run-cycles :most 7 :line fetch-line-cycles)
  :load 6
  :charge (ps1-cpu-charge (cpu mips)))

(defun ps1-cpu-step (cpu)
  (declare (type mips cpu))
  (isa.mips::r3000a-step cpu)
  (setq *insns* (+ *insns* 1))
  nil)

;; the lines of the PS1's map (src/sys/ps1/bus.lisp) that the recompiler reads, without the map's functions
(eval-when (:compile-toplevel :load-toplevel :execute)
  (core::busmap-declare 'bus '(:bits 32 :order :le :sizes (8 16 32) :aligned t)
    '((kseg2         #xC0000000 #x40000000 :read 0 :write :ignored)
      (isolated      #x00000000 #xA0000000 :access :wo :when (logbitp 16 (aref (isa.mips::mips-cop0 cpu) 12)) :write :ignored)
      (ram           (:decode #x1F800000 #x00000000) :ram 0 :mirror #x200000 :before-read (load-wait 6))
      (no-scratchpad #xBF800000 #x400 :read 0 :write :ignored)
      (scratchpad    (:decode #x1FFFFC00 #x1F800000) :ram #x1F800000 :mirror #x400))))
(define-cpu-slice mips ps1-cpu-run :isa isa.mips::r3000a :costs ps1-cpu-step :insns *insns* :map bus
  :takes isa.mips::r3000a-take-exception
  :pending ((> *dma-busy-until* *now*) (isa.mips::r3000a-interrupt-pending-p cpu)))

;; Map KUSEG/KSEG0 scratchpad (1F800000h/9F800000h) to test guest memory #x2000..#x23FF, else RAM [0..2 MiB)
(defun stub-addr-off (a)
  (declare (type u32 a))
  (let ((sp (wrap 32 (- (logand a #x7FFFFFFF) #x1F800000))))
    (declare (type u32 sp))
    (if (< sp #x400) (+ #x2000 sp) (logand a #x1FFFFF))))

(defun isa.mips:mips-bus-read8 (a)
  (declare (type u32 a))
  (mem-read 8 (stub-addr-off a)))

(defun isa.mips:mips-bus-read16 (a)
  (declare (type u32 a))
  (bswap 16 (mem-read 16 (logand (stub-addr-off a) #xFFFFFFFE))))

(defun isa.mips:mips-bus-read32 (a)
  (declare (type u32 a))
  (bswap 32 (mem-read 32 (logand (stub-addr-off a) #xFFFFFFFC))))

(defun isa.mips:mips-bus-write8 (a v)
  (declare (type u32 a v))
  (mem-write 8 (stub-addr-off a) (logand (ash v (- (* 8 (logand a 3)))) #xFF))
  nil)

(defun isa.mips:mips-bus-write16 (a v)
  (declare (type u32 a v))
  (mem-write 16 (logand (stub-addr-off a) #xFFFFFFFE)
             (bswap 16 (logand (ash v (- (* 8 (logand a 2)))) #xFFFF)))
  nil)

(defun isa.mips:mips-bus-write32 (a v)
  (declare (type u32 a v))
  (mem-write 32 (logand (stub-addr-off a) #xFFFFFFFC) (bswap 32 v))
  nil)

(defun isa.mips:mips-bus-fetch32 (a)
  (declare (type u32 a))
  (setq *fetch-word* (bswap 32 (mem-read 32 (logand a #x1FFFFC))))
  *fetch-word*)
