;;;; euenc.lisp - whole EU instructions of the Pre_Xe encoding (gen 9) written at run time: operands, the ALU forms, send.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/eu.lisp gives each field of an encoding and the sub-fields, whose bits are relative to the field
;;;; they are a part of. Which part is not data in Mesa: its encoder (gen_encoding_pre_xe.cpp,
;;;; [MESAINTEL] 26.3.1) names the path, (CONTROLS CONTROLS_A EXEC_SIZE), (SOURCES SRC0_OPERAND SRC_NR).
;;;; EU-FIELD takes such a path and finds the bits at compile time: the first name a field, each next a
;;;; sub-field from the low bit of the one before. The facts below are that encoder's; the test
;;;; i915_euenc compares the words with the words of Mesa's own tests (src/intel/compiler/gen/tests,
;;;; basic.txt and send.txt, the lines of "skl").
;;;;
;;;; An operand is a u64 made by EU-OPND:
;;;;   bits 0-7 the register, 8-12 the subregister (bytes), 13-14 the file (EU-ARF 0, EU-GRF 1, EU-IMM 3),
;;;;   15-18 the type (the encoding's number: EU-TYPE), 19-22 the vertical stride, 23-25 the width,
;;;;   26-27 the horizontal stride (each as encoded: EU-STRIDE, EU-WIDTH), 28 negate, 29 abs,
;;;;   32-63 an immediate's value.
;;;; A control word (u32), made by EU-CTL: bits 0-3 the predicate control, 4 the predicate inverted, 5 no
;;;; mask (WE_all), 6-9 the condition modifier, 10 the flag register, 11 the flag subregister, 12
;;;; saturate, 13 end of thread (send), 14-15 the quarter control.
;;;;
;;;;   (eu-alu k op exec ctl dst s0 s1)   an instruction of one or two sources (S1 0 for one) in word pair K
;;;;                                      of *EU-CODE*; OP the opcode's number (EU-OP), EXEC log2 of the
;;;;                                      execution size
;;;;   (eu-send k exec ctl sfid dst s0 desc)  a send (not split): SFID the shared function, DESC the
;;;;                                      message descriptor (immediate)
;;;;   (eu-desc message :field v ...)     that descriptor, by the message's name ("untyped-read" ...)
;;;;   (eu-branch k op exec ctl jip uip)  if, else, endif, while, break, continue: JIP and UIP in bytes from K
;;;;   (eu-code-lo k) (eu-code-hi k)      the halves of instruction K

(in-package :isa.i915)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun eu-field (path &optional (encoding (i915-encoding)))
    "(hi lo): the absolute bits of PATH, a field and its sub-fields (each one range)"
    (let* ((r (i915-eu-field-spec (first path) :fields encoding)))
      (when (cdr r) (error "the EU field ~A has more than one range" (first path)))
      (let ((hi (first (first r))) (lo (second (first r))))
        (dolist (s (rest path) (list hi lo))
          (let ((sr (i915-eu-field-spec s :sub-fields encoding)))
            (when (cdr sr) (error "the EU sub-field ~A has more than one range" s))
            (setq hi (+ lo (first (first sr))) lo (+ lo (second (first sr)))))))))

  (defparameter *eu-type-codes*
    ;; gen_encoding_pre_xe.cpp's encode_type for ver 9 (not 11): a register's and an immediate's
    '(("ud" 0 0) ("d" 1 1) ("uw" 2 2) ("w" 3 3) ("ub" 4 nil) ("b" 5 nil) ("df" 6 10) ("f" 7 7) ("uq" 8 8)
      ("q" 9 9) ("hf" 10 11) ("uv" nil 4) ("vf" nil 5) ("v" nil 6))
    "(name register immediate): the type's number in a register operand and in an immediate"))

(defmacro eu-op (name) "the opcode's number in the model's encoding" (i915-op-hw name))

(defmacro eu-type (name &optional imm)
  "the number of type NAME (\"ud\" ...), of an immediate when IMM"
  (let ((e (assoc name *eu-type-codes* :test #'string=)))
    (or (and e (if imm (third e) (second e))) (error "no EU type ~A~:[~; for an immediate~]" name imm))))

(defconstant +eu-arf+ 0)
(defconstant +eu-grf+ 1)
(defconstant +eu-imm+ 3)
;;; A send's message descriptor, by its message: the fields every one has, then the message's type and the fields of
;;; its control, each (name low high). [MESAINTEL] brw_eu.h's brw_message_desc and its brw_dp_*_desc, gen_enums.h's
;;; GEN_DATAPORT_DC_PORT1_* and GEN_AOP_*; the end of a thread executor_macros.c's word, 0x02000010, which sets bit 4.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *eu-desc-fields* '((:bti 0 7) (:type 14 18) (:header 19 19) (:rlen 20 24) (:mlen 25 28)))

  (defparameter *eu-messages*
    ;; :mask the channels R G B A (bits 0-3) NOT taken; :simd 1 SIMD16, 2 SIMD8; :slots the slot group, 1 or 2;
    ;; :simd8 0 SIMD16; :return 1 the old values back; :commit 1 a reply when the fence is done
    '(("untyped-read" 1 (:mask 8 11) (:simd 12 13))
      ("untyped-atomic" 2 (:aop 8 11) (:simd8 12 12) (:return 13 13))
      ("typed-read" 5 (:mask 8 11) (:slots 12 13))
      ("untyped-write" 9 (:mask 8 11) (:simd 12 13))
      ("typed-write" 13 (:mask 8 11) (:slots 12 13))
      ("fence" 7 (:commit 13 13)) ; data port 0's
      ("end-of-thread" 0 (:bit4 4 4))) ; the thread spawner's
    "(name type control-field ...)")

  (defparameter *eu-aops* '(("and" . 1) ("or" . 2) ("add" . 7)) "the untyped atomics' operations (GEN_AOP_*)")

  (defparameter *eu-cr0-bits* '(("denorm-f" . 7) ("denorm-hf" . 10) ("ieee-min-max" . 11))
    "cr0.0's control bits by name ([KBLPRM7] cr0, pages 773-774): F's and HF's denormals kept; an sNaN operand of a
     minimum or maximum gives a NaN"))

(defmacro eu-desc (message &rest fields)
  "the descriptor of MESSAGE, :field value ... its fields (a form, or an integer); one not given is 0; :aop's value
   may be an operation's name"
  (let* ((m (or (assoc message *eu-messages* :test #'string=) (error "no EU message ~A" message)))
         (word (ash (second m) 14)) (forms nil))
    (loop for (k v) on fields by #'cddr
          do (let* ((f (or (assoc k (cddr m)) (assoc k *eu-desc-fields*)
                           (error "the EU message ~A has no field ~S" message k)))
                    (low (second f)) (w (1+ (- (third f) low)))
                    (v (if (stringp v)
                           (or (cdr (assoc v *eu-aops* :test #'string=)) (error "no EU atomic operation ~A" v))
                           v)))
               (if (integerp v)
                   (if (<= (integer-length v) w)
                       (setq word (logior word (ash v low)))
                       (error "~S of the EU message ~A has ~D bits, not ~D's" k message w v))
                   (push `(ash (ldb (byte ,w 0) ,v) ,low) forms))))
    (if forms `(logior ,word ,@(nreverse forms)) word)))

(defmacro eu-cr0-bits (&rest names)
  "cr0.0's bits NAMES"
  (loop for n in names
        sum (ash 1 (or (cdr (assoc n *eu-cr0-bits* :test #'string=)) (error "no bit ~A of cr0.0 described" n)))))

(defconstant +eu-sfid-ts+ 7 "the thread spawner (end of thread)")
(defconstant +eu-sfid-dc0+ 10 "the data cache, data port 0 (its memory fence)")
(defconstant +eu-sfid-dc1+ 12 "the data cache, data port 1 (untyped surface and A64 messages)")
(defconstant +eu-code-words+ 8192 "a kernel's 128-bit instructions at most")

(declaim (type (simple-array (unsigned-byte 64) (16384)) *eu-code*))
(defvar *eu-code* (make-array 16384 :element-type '(unsigned-byte 64) :initial-element 0)
  "the kernel being written: instruction K in words 2K (bits 0-63) and 2K+1 (bits 64-127)")

(defun eu-stride (n)
  "a stride's code: 0 0, 1 1, 2 2, 4 3, 8 4, 16 5, 32 6"
  (declare (type u32 n))
  (if (= n 0) 0 (+ 1 (integer-length (ash n -1)))))

(defun eu-width (n)
  "a width's code: 1 0, 2 1, 4 2, 8 3, 16 4"
  (declare (type u32 n))
  (integer-length (ash n -1)))

(defun eu-opnd (file nr sub type vs w hs)
  "an operand: FILE, register NR, subregister SUB (bytes), TYPE (EU-TYPE), the region's codes VS W HS"
  (declare (type u32 file nr sub type vs w hs))
  (logior (logand nr #xFF) (ash (logand sub 31) 8) (ash (logand file 3) 13) (ash (logand type 15) 15)
          (ash (logand vs 15) 19) (ash (logand w 7) 23) (ash (logand hs 3) 26)))

(defun eu-imm (type value)
  "an immediate operand of TYPE (EU-TYPE ... t) and VALUE's 32 bits"
  (declare (type u32 type value))
  (logior (ash +eu-imm+ 13) (ash (logand type 15) 15) (ash value 32)))

(defun eu-neg (o) "operand O negated" (declare (type u64 o)) (logior o (ash 1 28)))
(defun eu-abs (o) "the absolute value of operand O" (declare (type u64 o)) (logior o (ash 1 29)))

(defun eu-cmod-swapped (cmod)
  "the condition of a comparison whose sources change places: g (3) and l (5), ge (4) and le (6); z, nz and none (below 3) stay"
  (declare (type u32 cmod))
  (cond ((< cmod 3) cmod) ((< cmod 5) (+ cmod 2)) (t (- cmod 2))))

(defun eu-ctl (pred inv nomask cmod flag sat eot)
  "a control word: predicate control PRED (0 none, 1 normal), INV, NOMASK, the condition modifier CMOD,
   the flag register FLAG (0 f0.0, 1 f1.0 ...: register 1 bit, subregister 1 bit), SAT, EOT"
  (declare (type u32 pred inv nomask cmod flag sat eot))
  (logior (logand pred 15) (ash (logand inv 1) 4) (ash (logand nomask 1) 5) (ash (logand cmod 15) 6)
          (ash (logand (ash flag -1) 1) 10) (ash (logand flag 1) 11) (ash (logand sat 1) 12)
          (ash (logand eot 1) 13)))

(defmacro eu-put (path value)
  "VALUE into the bits of PATH (EU-FIELD) of the locals W0 (bits 0-63) and W1 (64-127)"
  (destructuring-bind (hi lo) (eu-field path)
    (unless (= (floor hi 64) (floor lo 64)) (error "the EU field ~S crosses bit 64" path))
    (let ((var (if (< hi 64) 'w0 'w1)) (n (1+ (- hi lo))) (at (mod lo 64)))
      `(setq ,var (logior (logandc2 ,var ,(ash (1- (ash 1 n)) at)) (ash (ldb (byte ,n 0) ,value) ,at))))))

(defmacro eu-put-src (path o)
  "operand O (a register, align1, direct) into the sub-fields of the source operand at PATH"
  `(progn (eu-put (,@path "SRC_A1_SUBNR") (ldb (byte 5 8) ,o))
          (eu-put (,@path "SRC_NR") (ldb (byte 8 0) ,o))
          (eu-put (,@path "SRC_A1_HSTRIDE") (ldb (byte 2 26) ,o))
          (eu-put (,@path "SRC_A1_WIDTH") (ldb (byte 3 23) ,o))
          (eu-put (,@path "SRC_VSTRIDE") (ldb (byte 4 19) ,o))))

(defmacro eu-put-controls-a (path)
  "the control word CTL and the execution size EXEC into CONTROLS_A at PATH"
  `(progn (eu-put (,@path "QTR_CONTROL") (ldb (byte 2 14) ctl))
          (eu-put (,@path "PRED_CONTROL") (ldb (byte 4 0) ctl))
          (eu-put (,@path "PRED_INV") (ldb (byte 1 4) ctl))
          (eu-put (,@path "EXEC_SIZE") exec)))

(defmacro eu-put-operand-controls (dst-p)
  "the flag, the mask, the destination DST (when DST-P) and source 0's file and type"
  `(progn (eu-put ("OPERAND_CONTROLS" "FLAG_SUBNR") (ldb (byte 1 11) ctl))
          (eu-put ("OPERAND_CONTROLS" "FLAG_NR") (ldb (byte 1 10) ctl))
          (eu-put ("OPERAND_CONTROLS" "NO_MASK") (ldb (byte 1 5) ctl))
          ,@(when dst-p
              '((eu-put ("OPERAND_CONTROLS" "DST_FILE") (ldb (byte 2 13) dst))
                (eu-put ("OPERAND_CONTROLS" "DST_TYPE") (ldb (byte 4 15) dst))
                (eu-put ("OPERAND_CONTROLS" "DST_OPERAND" "DST_A1_SUBNR") (ldb (byte 5 8) dst))
                (eu-put ("OPERAND_CONTROLS" "DST_OPERAND" "DST_NR") (ldb (byte 8 0) dst))
                (eu-put ("OPERAND_CONTROLS" "DST_OPERAND" "DST_A1_HSTRIDE") (ldb (byte 2 26) dst))))
          (eu-put ("OPERAND_CONTROLS" "SRC0_FILE") (ldb (byte 2 13) s0))
          (eu-put ("OPERAND_CONTROLS" "SRC0_TYPE") (ldb (byte 4 15) s0))))

(defun eu-alu (k op exec ctl dst s0 s1)
  "instruction K: opcode OP of one source (S1 0) or two, execution size 2^EXEC, control CTL, destination DST"
  (declare (type u32 k op exec ctl) (type u64 dst s0 s1))
  (let ((w0 (logand op #x7F)) (w1 0))
    (declare (type u64 w0 w1))
    (eu-put-controls-a ("CONTROLS" "CONTROLS_A"))
    (eu-put ("CONTROLS" "COND_MODIFIER") (ldb (byte 4 6) ctl))
    (eu-put ("CONTROLS" "CONTROLS_B" "SATURATE") (ldb (byte 1 12) ctl))
    (eu-put-operand-controls t)
    (if (= (ldb (byte 2 13) s0) +eu-imm+)
        ;; an immediate source 0 takes the dword of source 1, which is then the ARF of the same type
        (progn (eu-put ("SOURCES" "IMM_32") (ldb (byte 32 32) s0))
               (eu-put ("SOURCES" "SRC1_FILE") +eu-arf+)
               (eu-put ("SOURCES" "SRC1_TYPE") (ldb (byte 4 15) s0)))
        (progn (eu-put-src ("SOURCES" "SRC0_OPERAND") s0)
               (eu-put ("SOURCES" "SRC0_OPERAND" "SRC_NEGATE") (ldb (byte 1 28) s0))
               (eu-put ("SOURCES" "SRC0_OPERAND" "SRC_ABS") (ldb (byte 1 29) s0))))
    (unless (= s1 0)
      (eu-put ("SOURCES" "SRC1_FILE") (ldb (byte 2 13) s1))
      (eu-put ("SOURCES" "SRC1_TYPE") (ldb (byte 4 15) s1))
      (if (= (ldb (byte 2 13) s1) +eu-imm+)
          (eu-put ("SOURCES" "IMM_32") (ldb (byte 32 32) s1))
          (progn (eu-put-src ("SOURCES" "SRC1_OPERAND") s1)
                 (eu-put ("SOURCES" "SRC1_OPERAND" "SRC_NEGATE") (ldb (byte 1 28) s1))
                 (eu-put ("SOURCES" "SRC1_OPERAND" "SRC_ABS") (ldb (byte 1 29) s1)))))
    (setf (aref *eu-code* (* 2 k)) w0 (aref *eu-code* (+ 1 (* 2 k))) w1)
    nil))

(defun eu-3src-type (ty)
  "a register type's number in an Align16 three-source instruction (encode_type_3src: F 0, D 1, UD 2)"
  (declare (type u32 ty))
  (cond ((= ty (eu-type "f")) 0) ((= ty (eu-type "d")) 1) (t 2)))

(defmacro eu-put-3src (n o)
  "source N's operand O (a GRF, Align16): <0;1,0> (vertical stride 0) a dword replicated, else the
   region's dwords in order (swizzle xyzw)"
  (let ((at (format nil "THREE_SRC~D_OPERAND" n)))
    `(progn (if (= (ldb (byte 4 19) ,o) 0)
                (eu-put (,at "THREE_SRC_REP_CTRL") 1)
                (eu-put (,at "THREE_SRC_SWIZZLE") #xE4))
            (eu-put (,at "THREE_SRC_SUBNR") (ldb (byte 3 10) ,o))
            (eu-put (,at "THREE_SRC_NR") (ldb (byte 8 0) ,o))
            (eu-put (,(format nil "THREE_SRC~D_NEGATE" n)) (ldb (byte 1 28) ,o))
            (eu-put (,(format nil "THREE_SRC~D_ABS" n)) (ldb (byte 1 29) ,o)))))

(defun eu-alu3 (k op exec ctl dst s0 s1 s2)
  "instruction K: a three-source instruction (mad: DST = S0 + S1 * S2) in Align16, the sources GRFs of one
   type ([MESAINTEL] gen/pre_xe.json's THREE_* fields; gen_encoding_pre_xe.cpp: the destination's
   writemask xyzw, a subregister in dwords)"
  (declare (type u32 k op exec ctl) (type u64 dst s0 s1 s2))
  (let ((w0 (logand op #x7F)) (w1 0))
    (declare (type u64 w0 w1))
    (eu-put ("CONTROLS" "CONTROLS_A" "ACCESS_MODE") 1)
    (eu-put-controls-a ("CONTROLS" "CONTROLS_A"))
    (eu-put ("CONTROLS" "COND_MODIFIER") (ldb (byte 4 6) ctl))
    (eu-put ("CONTROLS" "CONTROLS_B" "SATURATE") (ldb (byte 1 12) ctl))
    (eu-put ("THREE_FLAG_NR") (ldb (byte 1 10) ctl))
    (eu-put ("THREE_FLAG_SUBNR") (ldb (byte 1 11) ctl))
    (eu-put ("THREE_NO_MASK") (ldb (byte 1 5) ctl))
    (eu-put ("THREE_SRC_TYPE") (eu-3src-type (ldb (byte 4 15) s0)))
    (eu-put ("THREE_DST_TYPE") (eu-3src-type (ldb (byte 4 15) dst)))
    (eu-put ("THREE_DST_WRITEMASK") #xF)
    (eu-put ("THREE_DST_SUBNR") (ldb (byte 3 10) dst))
    (eu-put ("THREE_DST_NR") (ldb (byte 8 0) dst))
    (eu-put-3src 0 s0)
    (eu-put-3src 1 s1)
    (eu-put-3src 2 s2)
    (setf (aref *eu-code* (* 2 k)) w0 (aref *eu-code* (+ 1 (* 2 k))) w1)
    nil))

(defconstant +eu-cr0+ #x80 "cr0's number in the ARF")

(defun eu-cr0-or (k bits nomask)
  "instruction K: or (1) cr0 cr0<0> BITS {Switch} (NOMASK 1: (W)): the control register's bits set
   ([MESAINTEL] brw_from_nir.cpp's SHADER_OPCODE_FLOAT_CONTROL_MODE; basic.txt's lines of cr0 carry
   {Switch}, thread control 2)"
  (declare (type u32 k bits nomask))
  (eu-alu k (eu-op "or") 0 (eu-ctl 0 0 nomask 0 0 0 0) (eu-opnd +eu-arf+ +eu-cr0+ 0 (eu-type "ud") 0 0 1)
          (eu-opnd +eu-arf+ +eu-cr0+ 0 (eu-type "ud") 0 0 0) (eu-imm (eu-type "ud" t) bits))
  (setf (aref *eu-code* (* 2 k)) (logior (aref *eu-code* (* 2 k)) (ash 2 14)))
  nil)

(defun eu-send (k exec ctl sfid dst s0 desc)
  "instruction K: a send (not split) to shared function SFID of payload S0 (its registers in a row),
   reply to DST, the message descriptor DESC (an immediate; its EOT from CTL)"
  (declare (type u32 k exec ctl sfid desc) (type u64 dst s0))
  (let ((w0 (eu-op "send")) (w1 0))
    (declare (type u64 w0 w1))
    (eu-put-controls-a ("SEND_CONTROLS_A"))
    (eu-put ("SEND_SFID") sfid)
    (eu-put-operand-controls t)
    (eu-put-src ("SOURCES" "SRC0_OPERAND") s0)
    (eu-put ("SOURCES" "SRC1_FILE") +eu-imm+)
    (eu-put ("SEND_MSG" "SEND_DESC_IMM") (ldb (byte 31 0) desc))
    (eu-put ("SEND_MSG" "SEND_EOT") (ldb (byte 1 13) ctl))
    (setf (aref *eu-code* (* 2 k)) w0 (aref *eu-code* (+ 1 (* 2 k))) w1)
    nil))

(defun eu-branch (k op exec ctl jip uip)
  "instruction K: a branch of opcode OP (if, else, endif, while, break, continue), JIP and UIP its byte offsets
   from K (16 an instruction); UIP only for the forms of two (if, else, break, continue), else the unused
   source 1 is the ARF of type D, as gen_encoding_pre_xe.cpp fills it ('Non-present Operands')"
  (declare (type u32 k op exec ctl) (type s32 jip uip))
  (let ((w0 (logand op #x7F)) (w1 0))
    (declare (type u64 w0 w1))
    (eu-put-controls-a ("CONTROLS" "CONTROLS_A"))
    (eu-put ("OPERAND_CONTROLS" "FLAG_SUBNR") (ldb (byte 1 11) ctl))
    (eu-put ("OPERAND_CONTROLS" "FLAG_NR") (ldb (byte 1 10) ctl))
    (eu-put ("OPERAND_CONTROLS" "NO_MASK") (ldb (byte 1 5) ctl))
    (eu-put ("OPERAND_CONTROLS" "SRC0_FILE") +eu-imm+)
    (eu-put ("OPERAND_CONTROLS" "SRC0_TYPE") (eu-type "d" t))
    (eu-put ("BRANCH_JIP") (wrap 32 jip))
    (if (or (= op (eu-op "if")) (= op (eu-op "else")) (= op (eu-op "break")) (= op (eu-op "continue")))
        (eu-put ("BRANCH_UIP") (wrap 32 uip))
        (eu-put ("BRANCH_SRC1_TYPE") (eu-type "d")))
    (setf (aref *eu-code* (* 2 k)) w0 (aref *eu-code* (+ 1 (* 2 k))) w1)
    nil))

(defun eu-code-lo (k) (declare (type u32 k)) (aref *eu-code* (* 2 k)))
(defun eu-code-hi (k) (declare (type u32 k)) (aref *eu-code* (+ 1 (* 2 k))))
