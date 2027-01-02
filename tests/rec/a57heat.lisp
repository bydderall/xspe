;;;; a57heat.lisp - the heatmap of an A57 program (block.lisp) against the interpreter's count, on x86-64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loop of 1000 rounds with a call in it, one instruction of the loop left to the interpreter (NOP has no plan).
;;;; Its blocks go on into each other through links, so a count that only the run loop made would miss nearly all of
;;;; it. Counted: each instruction, as the interpreter runs the program word by word, natively run and interpreted
;;;; ones apart; the chains, by hand from the listing below; the same after every block was dropped. Then one entry
;;;; too many, which the comparison must see, and more chains than the table holds.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +org+ #x40000000 "the code's address")
  (defconstant +rounds+ 1000 "the loop's rounds"))
(defconstant +end+ (+ +org+ #x1000) "in the next page, so in no block of the program")
(defconstant +path+ #x1000 "where the file's name stands")

(defmacro define-heat-words ()
  (flet ((w (name &rest fields) (apply #'isa-encode 'isa.a64::a64 name fields))
         (add (r) (isa-encode 'isa.a64::a64 'isa.a64::add-addsub-imm-64 :rd r :rn r :imm12 1 :sh 0))
         (sub (r) (isa-encode 'isa.a64::a64 'isa.a64::sub-addsub-imm-64 :rd r :rn r :imm12 1 :sh 0)))
    (let ((words (list (w 'isa.a64::movz-64 :rd 19 :imm16 +rounds+ :hw 0) ; 0
                       (add 1)                                            ; 1 loop
                       (sub 2)                                            ; 2
                       (w 'isa.a64::hint :crm 0 :op2 0)                   ; 3 nop
                       (add 3)                                            ; 4
                       (w 'isa.a64::bl :imm26 4)                          ; 5 g
                       (sub 19)                                           ; 6
                       (w 'isa.a64::cbnz-64 :rt 19 :imm19 (ldb (byte 19 0) -6)) ; 7 loop
                       (w 'isa.a64::b-uncond :imm26 1016)                 ; 8 the end
                       (add 4)                                            ; 9 g
                       (w 'isa.a64::ret :rn 30))))                        ; 10
      `(progn
         (declaim (type (simple-array u32 (,(length words))) *heat-words*))
         (defparameter *heat-words*
           (make-array ,(length words) :element-type '(unsigned-byte 32) :initial-contents ',words))))))
(define-heat-words)

(defmacro put-name (name)
  "NAME's bytes at +PATH+"
  `(progn ,@(loop for c across name for i from 0 collect `(mem-write 8 (+ +path+ ,i) ,(char-code c)))))
(defmacro number-of (name) (insn-index (find-insn 'isa.a64::a64 name)))

(declaim (type isa.a64::a64 *a* *b*))
(defvar *a* (isa.a64::make-a64))
(defvar *b* (isa.a64::make-a64))
(declaim (type (simple-array u64 (8192)) *stepped*))
(defparameter *stepped* (make-array 8192 :element-type 'u64 :initial-element 0) "what the interpreter ran, by number")

(defun init (cpu)
  "CPU at the program's start, at EL1 with its MMU off"
  (declare (type isa.a64::a64 cpu))
  (dotimes (i 32) (setf (aref (isa.a64::a64-x cpu) i) 0))
  (setf (isa.a64::a64-mpidr cpu) #x80000000 (isa.a64::a64-rvbar cpu) +org+)
  (isa.a64::a64-reset cpu)
  (setf (aref (isa.a64::a64-sr cpu) isa.a64::+sr-scr-el3+) #x401
        (aref (isa.a64::a64-sr cpu) isa.a64::+sr-hcr-el2+) (ash 1 31)
        (isa.a64::a64-pc cpu) +org+ (isa.a64::a64-npc cpu) +org+)
  (isa.a64::a64-set-pstate cpu #x3C5)   ; EL1h, interrupts masked
  (isa.a64::a64-tlb-flush cpu)
  nil)

(defun step-all ()
  "the program word by word, each counted -> how many"
  (let ((n 0))
    (declare (type u32 n))
    (init *a*)
    (loop
      (when (or (= (isa.a64::a64-pc *a*) +end+) (>= n 100000)) (return))
      (let ((k (logand (isa.a64::a64-decode (wmem-read 32 (isa.a64::a64-pc *a*) :le)) 8191)))
        (declare (type u32 k))
        (setf (aref *stepped* k) (+ (aref *stepped* k) 1)))
      (isa.a64::a64-step *a*)
      (setq n (+ n 1)))
    n))

(declaim (type u32 *alone*))
(defparameter *alone* 0 "instructions that no block took")
(defun run-all (most)
  "the program's MOST instructions recompiled -> how many"
  (declare (type u32 most))
  (let ((n 0))
    (declare (type u32 n))
    (init *b*)
    (loop
      (when (>= n most) (return))
      (let ((did (isa.a64::a64-rec-burst *b* (- most n))))
        (declare (type u32 did))
        (when (= did 0) (isa.a64::a64-step *b*) (setq did 1 *alone* (+ *alone* 1)))
        (setq n (+ n did))))
    n))

(defun compare (label)
  "the blocks' counts so far against the interpreter's -> 0 when alike"
  (let ((bad 0) (kinds 0) (all 0))
    (declare (type u32 bad kinds) (type u64 all))
    (rec-heat-fold)
    (dotimes (i 8192)
      (let ((v (rec-heat-value 0 0 i)))
        (declare (type u64 v))
        (when (> v 0) (setq kinds (+ kinds 1) all (+ all v)))
        (when (/= v (aref *stepped* i)) (setq bad (+ bad 1)))))
    (host-write-string label) (host-write-string ": ") (host-write-udec all) (host-write-string " of ")
    (host-write-udec kinds) (host-write-string " instructions, interpreted ")
    (host-write-udec (aref *rec-heat-interp* (number-of isa.a64::hint))) (host-write-string " NOP and ")
    (host-write-udec (aref *rec-heat-interp* (number-of isa.a64::add-addsub-imm-64))) (host-write-string " ADD, ")
    (host-write-udec bad) (host-write-string (if (= bad 0) " differ: same" " differ: DIFFER"))
    (host-newline)
    bad))

(defun full-table ()
  "more chains than the table has places, each once: those kept and those said to have no place are all of them"
  (let ((kept 0) (lost0 (aref *rec-heat-lost* 3)))
    (declare (type u64 kept lost0))
    (dotimes (i +rec-heat-chains+)
      (setf (aref *rec-heat-chain* i) 0 (aref *rec-heat-chain-runs* i) 0))
    (dotimes (i 100000) (rec-heat-chain-add (logior i (ash 3 42)) 1 0))
    (dotimes (i +rec-heat-chains+) (setq kept (+ kept (aref *rec-heat-chain-runs* i))))
    (host-write-string "100000 chains: ")
    (host-write-string (if (and (<= kept +rec-heat-chains+) (> kept (floor +rec-heat-chains+ 2))
                                (= (+ kept (- (aref *rec-heat-lost* 3) lost0)) 100000))
                           "kept or said" "NOT ALL SAID"))
    (host-newline))
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (dotimes (i 11) (wmem-write 32 (+ +org+ (* 4 i)) (aref *heat-words* i) :le))
  (let* ((na (step-all)) (nb (run-all na)) (entered (rec-entered)) (add (number-of isa.a64::add-addsub-imm-64)))
    (declare (type u32 na nb add) (type u64 entered))
    (host-write-udec na) (host-write-string " run, ") (host-write-udec nb) (host-write-string " recompiled, ")
    (host-write-udec entered) (host-write-string " times from the run loop, ")
    (host-write-udec *alone*) (host-write-string " by no block, ")
    (host-write-string (if (= (isa.a64::a64-pc *b*) +end+) "at the end" "NOT AT THE END")) (host-newline)
    (compare "through links")
    (host-write-string "entries counted ") (host-write-udec (aref *rec-heat-entries* 0)) (host-newline)
    ;; every plan of ADD has one price here, as each of its runs has the same fields but the register
    (let ((cost (aref *rec-heat-cost* add)) (runs (aref *rec-heat-native* add)))
      (declare (type u64 cost runs))
      (host-write-string "the price of ADD: ")
      (host-write-string (if (and (> cost 0) (= (* (floor cost runs) runs) cost)) "one for each run" "WRONG"))
      (host-newline))
    (rec-reset)
    ;; a block that is begun and never kept, in the place of one that ran before the drop: it has no row
    (rec-heat-begin 1 #x1234)
    (step-all)
    (run-all na)
    (compare "and again after a drop of every block")
    ;; the file (--heatmap): the name through guest memory, as the options are not here
    (put-name "rec_a57_heat.jsonl")
    (host-setting-set "HEATMAP" +path+ 18)
    (rec-say-heat)
    (let ((made (host-console-file "HEATMAP" 1)))
      (declare (type u8 made))
      (host-console-file "HEATMAP" 0)
      (host-write-string (if (= made 1) "the file is made" "NO FILE")) (host-newline))
    ;; the same rows here, their prices left out: a better plan is no change of the counts
    (dotimes (i +rec-heat-keys+) (setf (aref *rec-heat-cost* i) 0))
    (dotimes (i +rec-heat-chains+) (setf (aref *rec-heat-chain-cost* i) 0))
    (rec-heat-rows)
    (rec-heat-entered 2)
    (compare "one entry too many")
    (full-table))
  0)
