;;;; cpuid.lisp - the processor of a 64-bit PC program: the features of the forms, in the states that cpu.lisp saves.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.x86)

;; XCR0 (X86-XCR) is the x87's and SSE's states: AVX is not offered
(define-x86-cpuid :states (:x87 :sse))
