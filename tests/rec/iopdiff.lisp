;; The PS2's IOP, an R3000A, recompiled (src/rec/mips.lisp, "A second CPU of the machine", and cpuloop.lisp) against its
;; interpreter, on the PS2 machine itself (src/sys/ps2) in a build that recompiles the EE's R5900 too: the same
;; programs run by the machine's IOP-RUN with the IOP's blocks off and on, from the same state, must end in the same
;; state at the same time: the CPU (its registers, the load in flight, the delay slot's marks, COP0's BadVAddr, SR,
;; Cause and EPC), the IOP's clock, the interrupt controller, the interrupts taken, a counter, and the data written.
;;
;; The programs are the PS1's (r3kprog.lisp, whose test says what they are), with r27 so that their register is
;; counter 1's COUNT: a load of it in a block reads the clock at that instruction. The counter counts to 331 and
;; starts again, each time a thing due that no run of blocks passes. IOP-RUN runs slices of many lengths, as the
;; EE's slices give them. A loop of its own moves the counter's target to a few cycles ahead and reads I_STAT in the
;; instructions after that: the block may not go on past the new time. Another goes on into one block now with a load in
;; flight and now with none: only the second exit may link. Then, with the kernel's own exception handler, a
;; loop that the counter's interrupt breaks into every 331 cycles, its handler a function of the program's: a stretch
;; of it has interrupts off, so that one is taken after the MTC0 that turns them on, inside a block.
;;
;; At last both CPUs, a slice each in turn, with code at one address, 80010000h, in RAMs of their own: neither may run
;; the other's block, nor go on into it. The EE's loop counts and writes the count into an instruction of the IOP's
;; loop, through the IOP's RAM as the EE sees it: the IOP's block of the old word may not run again. Before that the
;; sound chip's DMA writes that word, from its own RAM.

(in-package :rec)

(defmacro define-iop-parts (&rest parts)
  "STATE-PARTS and SAY-PART from PARTS, (NAME FORM) each after the 32 GPRs, FORM's CPU the IOP"
  (let ((n (+ 32 (length parts))))
    `(progn
       (defconstant +parts+ ,n)
       (declaim (type (simple-array u64 (,n)) *got* *was*))
       (defparameter *got* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))
       (defparameter *was* (make-array ,n :element-type '(unsigned-byte 64) :initial-element 0))
       (defun state-parts ()
         "*GOT* = the state, a part a value"
         (let ((cpu sys.ps2::*iop*))
           (dotimes (i 32) (setf (aref *got* i) (aref (isa.mips::mips-gpr cpu) i)))
           ,@(loop for (nil form) in parts for i from 32 collect `(setf (aref *got* ,i) ,form)))
         nil)
       (defun say-part (i)
         (declare (type u32 i))
         (if (< i 32)
             (progn (host-write-string "r") (host-write-udec i))
             (case i ,@(loop for (name) in parts for i from 32 collect `(,i (host-write-string ,name)))
               (t (host-write-string "?"))))
         nil))))

(defun mix (h x)
  (declare (type u64 h x))
  (wrap 64 (+ (* h 31) (logxor x (ash h -17)))))

(defun iop-memory-hash (at)
  "of the 256 words of the IOP's memory at AT"
  (declare (type u32 at))
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i 256) (setq h (mix h (sys.ps2::iop-bus-read 32 (+ at (* 4 i))))))
    h))

(define-iop-parts
  ("hi" (isa.mips::mips-hi cpu)) ("lo" (isa.mips::mips-lo cpu)) ("pc" (isa.mips::mips-pc cpu))
  ("npc" (isa.mips::mips-npc cpu)) ("nnpc" (isa.mips::mips-nnpc cpu)) ("ldr" (isa.mips::mips-ldr cpu))
  ("ldv" (isa.mips::mips-ldv cpu)) ("lfr" (isa.mips::mips-lfr cpu)) ("lfv" (isa.mips::mips-lfv cpu))
  ("bd" (isa.mips::mips-bd cpu)) ("bt" (isa.mips::mips-bt cpu)) ("jmp" (isa.mips::mips-jmp cpu))
  ("exc" (isa.mips::mips-exc cpu)) ("badvaddr" (aref (isa.mips::mips-cop0 cpu) 8))
  ("sr" (aref (isa.mips::mips-cop0 cpu) 12)) ("cause" (aref (isa.mips::mips-cop0 cpu) 13))
  ("epc" (aref (isa.mips::mips-cop0 cpu) 14))
  ("clock" sys.ps2::*iop-cycles*) ("steps" sys.ps2::*iop-insns*) ("due" sys.ps2::*icnt-next*)
  ("istat" sys.ps2::*iop-istat*) ("imask" sys.ps2::*iop-imask*) ("interrupts" sys.ps2::*iop-intrs*)
  ("halt" sys.ps2::*iop-halt*) ("count" (sys.ps2::iop-bus-read 32 #x1F801110))
  ("data" (iop-memory-hash (+ #x80000000 +data+))) ("scratchpad" (iop-memory-hash #x1F800000))
  ("ee-pc" (isa.mips::mips-pc sys.ps2::*ee*)) ("ee-r3" (aref (isa.mips::mips-gpr sys.ps2::*ee*) 3))
  ("ee-r6" (aref (isa.mips::mips-gpr sys.ps2::*ee*) 6)))

;;; ---- the machine's start -----------------------------------------------------------------------------

(defun iop-word (at w)
  (declare (type u32 at w))
  (sys.ps2::iop-bus-write 32 at w)
  nil)

(defun iop-start (pc k)
  "the IOP reset at PC with program K's registers (K below 0: zero), no thread, its counter 1 counting to 331 over and
   over with an interrupt line that is masked, the data and the scratchpad written, every block dropped"
  (declare (type u32 pc) (type s32 k))
  (let ((cpu sys.ps2::*iop*))
    (setq sys.ps2::*iop-cycles* 0)
    (sys.ps2::iop-cpu-reset)
    (rec-reset)
    (setq sys.ps2::*iop-idle* 0 sys.ps2::*iop-cur* 0)
    (iop-word #x1F801118 331)
    (iop-word #x1F801114 #x58)          ; from 0 at the target, a line then, each time
    (dotimes (i 256)
      (iop-word (+ #x80000000 +data+ (* 4 i)) (wrap 32 (* (+ i 1) #x9E3779B9)))
      (iop-word (+ #x1F800000 (* 4 i)) (wrap 32 (* (+ i 7) #x7F4A7C15))))
    (isa.mips::mips-reset cpu pc)
    (setf (aref (isa.mips::mips-cop0 cpu) 12) (if (< k 0) 0 #x40000000)
          (aref (isa.mips::mips-cop0 cpu) 8) 0 (aref (isa.mips::mips-cop0 cpu) 13) 0 (aref (isa.mips::mips-cop0 cpu) 14) 0
          (isa.mips::mips-hi cpu) 0 (isa.mips::mips-lo cpu) 0 (isa.mips::mips-ldv cpu) 0 (isa.mips::mips-lfv cpu) 0)
    (dotimes (i 32)
      (setf (aref (isa.mips::mips-cop2d cpu) i) 0 (aref (isa.mips::mips-cop2c cpu) i) 0
            (aref (isa.mips::mips-gpr cpu) i) (if (< k 0) 0 (aref *init* (+ (* 32 k) i)))))
    (setf (aref (isa.mips::mips-gpr cpu) 0) 0
          (aref (isa.mips::mips-gpr cpu) 26) 0
          (aref (isa.mips::mips-gpr cpu) 27) #x1F8010A0 ; +70h: counter 1's COUNT
          (aref (isa.mips::mips-gpr cpu) 28) #x1F800000
          (aref (isa.mips::mips-gpr cpu) 29) (+ #x80000000 +data+))
    nil))

(defun iop-slices (n)
  "IOP-RUN in slices of 1 to 500 cycles until N have gone"
  (declare (type u64 n))
  (let ((len 1))
    (declare (type u32 len))
    (loop
      (when (>= sys.ps2::*iop-cycles* n) (return))
      (sys.ps2::iop-run len)
      (setq len (+ 1 (mod (+ (* len 37) 11) 500)))))
  nil)

;;; ---- the kernel's handler and an interrupt ---------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; r1, a word of the data and the counter's COUNT, round after round; the handler counts in another word, clears
  ;; r1 (the kernel puts it back), and returns 1: its line on again
  (defparameter *broken-into*
    (isa.mips::mips-assemble
     :r3000a
     '(start (lui 9 #x8004) (lui 10 #x1F80) (ori 10 10 #x1110)
       (addiu 11 0 #x401)
       loop (lw 2 0 9) (addiu 1 1 1) (addu 2 2 1) (sw 2 0 9) (lw 3 0 10) (addu 4 4 3) (andi 5 1 3)
       (bne 5 0 loop) (lw 6 0 9) (addu 7 7 6) (mtc0 0 12)
       (addiu 5 0 40) wait (addiu 5 5 -1) (bne 5 0 wait) (addu 7 7 5)
       (mtc0 11 12) (addiu 12 12 1) (addu 13 13 12) (sw 13 12 9) (j loop) (sw 7 8 9))
     #x80012000))
  ;; LOOP is reached by a jump with a load in its slot (r5 is 0 again) and, a round of steps later, by one with none:
  ;; between the two no block may start, as a load is in flight or the pc is a slot at each instruction. The first
  ;; jump's exit is still the last one then, and must not take LOOP's block for the one it goes on into
  (defparameter *load-in-slot*
    (isa.mips::mips-assemble
     :r3000a
     '(start (lui 9 #x8004) (sw 0 12 9) (addu 5 0 0)
       loop (lw 2 0 9) (bne 5 0 other) (lw 3 4 9)
       (j loop) (xori 5 5 1)
       other (sll 0 0 0) (j loop) (lw 5 12 9))
     #x80010000))
  ;; r10 the counter's registers, r11 I_STAT: each round the count is 0 again, its target 3 to 10
  (defparameter *due-moved*
    (isa.mips::mips-assemble
     :r3000a
     '(start (lui 10 #x1F80) (ori 10 10 #x1110) (lui 11 #x1F80) (ori 11 11 #x1070)
       loop (addiu 1 1 1) (andi 2 1 7) (addiu 2 2 3) (sw 0 0 11) (sw 0 0 10) (sw 2 8 10)
       (lw 3 0 11) (lw 4 0 11) (addu 5 5 3) (lw 3 0 11) (addu 5 5 4) (lw 4 0 11) (addu 6 6 3) (lw 3 0 11) (addu 6 6 4)
       (lw 4 0 11) (addu 7 7 3) (addu 8 8 4) (addu 12 12 1) (addu 13 13 12) (j loop) (addu 14 14 13))
     #x80010000))
  (defparameter *broken-handler*
    (isa.mips::mips-assemble
     :r3000a
     '((lui 8 #x8004) (lw 9 16 8) (addiu 1 0 0) (addiu 9 9 1) (sw 9 16 8) (jr 31) (addiu 2 0 1))
     #x80013000))
  ;; the IOP's loop of the last part: the word at WORD is written by the EE, ADDIU r1, r0, its round
  (defparameter *iop-half*
    (isa.mips::mips-assemble
     :r3000a
     '(start (addu 3 0 0)
       loop (addiu 3 3 1) (lw 5 0 29) (addu 6 6 3)
       word (addiu 1 0 0) (addu 6 6 1) (j loop) (addu 6 6 5))
     #x80010000))
  ;; and the EE's, at the same address
  (defparameter *ee-half*
    (isa.mips::mips-assemble
     :r5900
     '(start (addu 3 0 0) (lui 4 #x2401) (lui 8 #xBC01)
       loop (addiu 3 3 1) (addu 6 6 3) (andi 5 3 63) (bne 5 0 loop) (daddu 6 6 6)
       (srl 7 3 6) (addu 5 4 7) (sw 5 #x10 8) (j loop) (addu 6 6 7))
     #x80010000)))

(defmacro define-iop-words ()
  (let ((all (list *broken-into* *broken-handler* *load-in-slot* *due-moved* *iop-half* *ee-half*)) (at 0))
    `(progn
       ,@(loop for words in all
               for name in '("BROKEN-INTO" "BROKEN-HANDLER" "LOAD-IN-SLOT" "DUE-MOVED" "IOP-HALF" "EE-HALF")
               collect `(defconstant ,(intern (format nil "+~A-AT+" name)) ,at)
               collect `(defconstant ,(intern (format nil "+~A-LEN+" name)) ,(length words))
               do (incf at (length words)))
       (declaim (type (simple-array u32 (,at)) *iop-words*))
       (defparameter *iop-words* (make-array ,at :element-type '(unsigned-byte 32)
                                                 :initial-contents ',(apply #'append all))))))

(define-iop-words)

(defun put-iop-words (at from n)
  (declare (type u32 at from n))
  (dotimes (i n) (iop-word (+ at (* 4 i)) (aref *iop-words* (+ from i))))
  nil)

;;; ---- the two arms --------------------------------------------------------------------------------------

(defun arm (kind pc from n k on)
  "a program run with the IOP's blocks ON or off, its state in *GOT*. KIND 0: the N words of *WORDS* from FROM at PC,
   with program K's registers and the programs' own exception handler; 1: the loop that an interrupt breaks into;
   2: the one that moves the time due; 3: the load in a jump's slot; 4: the sound chip's DMA into code; 5: both CPUs"
  (declare (type u8 kind) (type u32 pc from n on) (type s32 k))
  (setq sys.ps2::*iop-blocks* on *rec-enabled* on)
  (iop-start pc k)
  (case kind
    (0 (dotimes (i 5) (iop-word (+ #x80000080 (* 4 i)) (aref *handler-words* i)))
       (dotimes (i n) (iop-word (+ pc (* 4 i)) (aref *words* (+ from i))))
       (iop-slices +steps+))
    (1 (put-iop-words pc +broken-into-at+ +broken-into-len+)
       (put-iop-words #x80013000 +broken-handler-at+ +broken-handler-len+)
       (setf (aref sys.ps2::*iop-intr-func* 5) #x80013000)
       (sys.ps2::iop-io-write32 #x1F801074 #x20)
       (sys.ps2::iop-io-write32 #x1F801078 1)
       (setf (aref (isa.mips::mips-cop0 sys.ps2::*iop*) 12) #x401
             (aref (isa.mips::mips-gpr sys.ps2::*iop*) 29) #x80050000)
       (iop-slices +steps+))
    (2 (put-iop-words pc +due-moved-at+ +due-moved-len+)
       (iop-slices +steps+))
    (3 (put-iop-words pc +load-in-slot-at+ +load-in-slot-len+)
       (iop-slices +steps+))
    (4 (put-iop-words pc +iop-half-at+ +iop-half-len+)
       (dotimes (i 20)
         (sys.ps2::iop-run 97)
         ;; the word at WORD, ADDIU r1, r0, i: two halfwords of the chip's RAM, read back over channel 4
         (setf (aref (dev.audio.spu2::spu2-ram sys.ps2::*spu2*) #x4000) i
               (aref (dev.audio.spu2::spu2-ram sys.ps2::*spu2*) #x4001) #x2401
               (aref (dev.audio.spu2::spu2-tsa sys.ps2::*spu2*) 0) #x4000)
         (sys.ps2::iop-io-write32 #x1F8010C0 (+ +org+ #x10))
         (sys.ps2::iop-io-write32 #x1F8010C4 #x10001)
         (sys.ps2::iop-io-write32 #x1F8010C8 #x01000200)))
    (t (let ((ee sys.ps2::*ee*))
         (put-iop-words pc +iop-half-at+ +iop-half-len+)
         (isa.mips::mips-reset ee pc)
         (dotimes (i 32) (setf (aref (isa.mips::mips-gpr ee) i) 0))
         (dotimes (i +ee-half-len+)
           (sys.ps2::ram-write32 (+ +org+ (* 4 i)) (aref *iop-words* (+ +ee-half-at+ i))))
         (dotimes (i 200)
           (sys.ps2::cpu-steps ee 97)
           (sys.ps2::iop-run 61)))))
  (setq *rec-enabled* 1)
  (state-parts))

(defun parts-hash (a)
  (declare (type (simple-array u64 (#.+parts+)) a))
  (let ((h 0))
    (declare (type u64 h))
    (dotimes (i +parts+) (setq h (mix h (aref a i))))
    h))

(defun compare (kind pc from n k)
  "ARM interpreted, then in blocks: the state's hash and whether they agree, else each part that differs, interpreted
   then in blocks"
  (declare (type u8 kind) (type u32 pc from n) (type s32 k))
  (arm kind pc from n k 0)
  (dotimes (i +parts+) (setf (aref *was* i) (aref *got* i)))
  (let ((e0 *iop-rec-entered*) (l0 *iop-rec-linked*) (r0 *iop-rec-ran*) (c0 *iop-rec-calls*) (d0 *iop-dropped*) (same t))
    (declare (type u64 e0 l0 r0 c0 d0))
    (arm kind pc from n k 1)
    (dotimes (i +parts+) (unless (= (aref *was* i) (aref *got* i)) (setq same nil)))
    (host-write-string ": state ") (host-write-hex (parts-hash *was*) 16)
    (host-write-string ", clock ") (host-write-udec sys.ps2::*iop-cycles*)
    (host-write-string ", interrupts ") (host-write-udec sys.ps2::*iop-intrs*)
    (if same
        (progn (host-write-string ": same, in blocks ") (host-write-udec (- *iop-rec-ran* r0))
               (host-write-string " (entered ") (host-write-udec (- *iop-rec-entered* e0))
               (host-write-string " times, ") (host-write-udec (- *iop-rec-linked* l0))
               (host-write-string " through links; interpreter calls ") (host-write-udec (- *iop-rec-calls* c0))
               (host-write-string "; lines dropped ") (host-write-udec (- *iop-dropped* d0)) (host-write-string ")"))
        (progn
          (host-write-string ": DIFFER")
          (dotimes (i +parts+)
            (unless (= (aref *was* i) (aref *got* i))
              (host-write-string " ") (say-part i) (host-write-string " ")
              (host-write-hex (aref *was* i) 8) (host-write-string "/") (host-write-hex (aref *got* i) 8)))))
    (host-newline))
  nil)

(define-entry main "main" ()
  (setq *rec-stack-check* 1)
  (dotimes (k +nprogs+)
    (host-write-string "prog ") (host-write-dec k)
    (compare 0 (if (= (mod k 3) 2) (+ #xA0000000 +org+) (+ #x80000000 +org+)) (* k +rlen+) +rlen+ k))
  (host-write-string "self-modifying loop")
  (compare 0 #x80012000 +selfmod-at+ +selfmod-len+ -1)
  (host-write-string "a loop rewritten from another line")
  (compare 0 #x80014000 +selfmod-far-at+ +selfmod-far-len+ -1)
  (host-write-string "the stack")
  (compare 0 #x80016000 +stack-at+ +stack-len+ -1)
  (host-write-string "both sides of a branch")
  (compare 0 #x80018000 +two-ways-at+ +two-ways-len+ -1)
  (host-write-string "a loop that an interrupt breaks into")
  (compare 1 #x80012000 0 0 -1)
  (host-write-string "a loop that moves the time due")
  (compare 2 #x80010000 0 0 -1)
  (host-write-string "a load in a jump's slot")
  (compare 3 #x80010000 0 0 -1)
  (host-write-string "code that the sound chip's DMA writes")
  (compare 4 #x80010000 0 0 -1)
  (host-write-string "both CPUs at one address")
  (compare 5 #x80010000 0 0 -1)
  (host-write-string "blocks ") (host-write-udec *rec-blocks*)
  (host-write-string ", instructions native ") (host-write-udec *rec-native*)
  (host-write-string ", fallback ") (host-write-udec *rec-fallback*)
  (host-newline)
  (iop-rec-summary)
  0)

#-ctil (main)
