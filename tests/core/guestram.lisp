;;;; guestram.lisp - where a toy machine needs memory (src/core/guestram.lisp): each way that a bus map, the machine's own word,
;;;; its staging and its unit's pages say it, in what order the parts come, and what they leave for the recompiler's code.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)

(defconstant +toy-chip+ #x05080000)
(defconstant +toy-chip-size+ #x20000)
(declaim (type u32 *toy-bank* *toy-size*))
(defvar *toy-bank* 0)
(defvar *toy-size* 0)

(defbusmap toy (:bits 28 :sizes (8 16 32) :order :le :open 0)
  (work   #x02000000 #x01000000 :ram #x02000000 :mirror #x40000)              ; 256 KiB, seen again up to 03000000h
  (chip   #x05000000 #x00100000 :ram +toy-chip+ :limit +toy-chip-size+)       ; at a place of its own, in 05000000h's MiB
  (across #x060F0000 #x00020000 :ram #x060F0000)                              ; two MiB for 128 KiB
  (later  #x06200000 #x00100000 :rom #x06200000)                              ; the one after: joined
  (never  #x07000000 #x00100000 :ram #x07000000 :when (= +toy-chip-size+ 0))  ; not in this build
  (cart   #x08000000 #x02000000 :rom #x08000000 :limit *toy-size*)            ; in what the machine says of its own
  (bank   #x0A000000 #x00010000 :ram #x05080000 :from *toy-bank* :limit #x00080000))

(defun show-ram (what)
  (format t "~A:~{ ~{~8,'0Xh+~D~}~}; ~D MiB for the recompiler, ~D more for its kept blocks~%" what
          (mapcar (lambda (p) (list (first p) (/ (second p) #x100000))) (guest-ram)) (/ (host-code-room) #x100000) (/ (host-room-left) #x100000)))

(guest-area "the cartridge" #x08000000 #x04000000 #x00400000)
(guest-area "staging" #x0F000000 #x01000000 #x00180000)
(dolist (l (bus-memory)) (format t "~(~A ~A~): ~8,'0Xh ~D~%" (first l) (second l) (third l) (fourth l)))
(setq *units* nil)
(show-ram "a toy machine")
(guest-area "a buffer" #x03000000 #x00A00000)
(show-ram "with 10 MiB of its own beside the bus")
(setq *units* (list (list 'toy-unit :pages '(#x04010000 #x04180000))))
(show-ram "with a unit's pages")

(build-code-room)
(format t "the build model's :code-size: ~D, :room-left: ~D~%" (build-value :code-size) (build-value :room-left))
(kept-guest-ram)
;; then src/hostisa/lv2parts.lisp prints the header
