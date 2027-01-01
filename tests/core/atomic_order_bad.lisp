;;;; atomic_order_bad.lisp - isa-memory-keeps must refuse an ISA that omits :keeps on DEFISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors

(in-package :core)

(defisa test-no-keeps :width 32 :endian :little :doc "test ISA omitting :keeps")
(isa-memory-keeps 'test-no-keeps)
