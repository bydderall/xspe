;;;; onevocab.lisp - a short form in an instruction's body or a rule gives what its long form gives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest of pairs: each row writes one value or one choice twice, as tools/idiomize-lisp.py and a hand write it and in the
;;;; few operations that the search knows. Both bodies give the same writes, each proved, of the same width and range, and the
;;;; same plans at the same price on x86-64; a rule whose pattern is the short form takes what the long one takes. A row that
;;;; fails is named with its two forms.

(defpackage :isa.ovy (:use :cl :core) (:export #:ovy #:*ovy-rows*))
(in-package :isa.ovy)

(defstruct (ovy (:conc-name ovy-))
  (gpr (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (8)))
  (pc 0 :type (unsigned-byte 32))
  (npc 4 :type (unsigned-byte 32)))
(defisa ovy :width 32 :endian :little :state ovy)
(defregs ovy (gpr :count 8 :width 32 :role :gpr))
(defcontrol ovy :pc (ovy-pc cpu) :npc (ovy-npc cpu) :addr-width 32 :insn-bytes 4 :rel-base :npc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ovy-rows* nil "((name short long value-p) ...), in the file's order"))

(defmacro ovy-rows (kind rows)
  "each of ROWS, a quoted list ((name short long) ...) (so that the style tool leaves the long forms long), as two instructions,
   NAME and NAME-LONG: KIND :value, a form of X and Y (two registers) and of the fields N and K that RD takes; :body, a body that
   writes RD itself"
  `(progn
     ,@(loop for (name short long) in (second rows)
             collect `(eval-when (:compile-toplevel :load-toplevel :execute)
                        (setq *ovy-rows* (append *ovy-rows* '((,name ,short ,long ,(eq kind :value))))))
             append (loop for form in (list short long)
                          for insn in (list name (intern (format nil "~A-LONG" name) :isa.ovy))
                          for i = (length *ovy-rows*)
                          collect `(ovy-insn ,insn ,(if (eq kind :value) `(set-reg gpr rd ,form) form))))))

(defvar *ovy-next* 0)
(defmacro ovy-insn (name body)
  `(definsn ovy ,name ,(format nil "~6,'0B rd:3 ra:3 rb:3 n:5 k:2 .........." (prog1 *ovy-next* (setq *ovy-next* (1+ *ovy-next*))))
     ,(subst '(reg gpr ra) 'x (subst '(reg gpr rb) 'y body))))

(ovy-rows :value
  '((inc (wrap 32 (1+ x)) (wrap 32 (+ x 1)))
    (dec (wrap 32 (1- x)) (wrap 32 (- x 1)))
    (even (b2i (evenp x)) (b2i (= (logand x 1) 0)))
    (odd (b2i (oddp x)) (b2i (/= (logand x 1) 0)))
    (zero (b2i (zerop x)) (b2i (= x 0)))
    (plus (b2i (plusp (sext 32 x))) (b2i (> (sext 32 x) 0)))
    (minus (b2i (minusp (sext 32 x))) (b2i (< (sext 32 x) 0)))
    (differ (b2i (/= x y)) (b2i (not (= x y))))
    (no (b2i (null (= x y))) (b2i (not (= x y))))
    ;; the signed bit-field whose width is a field of the word
    (field (wrap 32 (- (logxor (logand x (1- (ash 1 (1+ n)))) (ash 1 n)) (ash 1 n)))
           (wrap 32 (- (logxor (logand x (- (ash 1 (+ n 1)) 1)) (ash 1 n)) (ash 1 n))))
    (lanes (vmap 16 (lambda (a b) (wrap 16 (1+ (+ a b)))) x y) (vmap 16 (lambda (a b) (wrap 16 (+ (+ a b) 1))) x y))
    (pick (if (oddp n) (wrap 32 (1+ x)) y) (if (/= (logand n 1) 0) (wrap 32 (+ x 1)) y))
    (key (case k (0 x) ((1 2) y) (otherwise (logand x y))) (if (= k 0) x (if (or (= k 1) (= k 2)) y (logand x y))))
    (key-form (case (logand n 3) (0 x) ((1 2) y) (otherwise (logxor x y)))
              (if (= (logand n 3) 0) x (if (or (= (logand n 3) 1) (= (logand n 3) 2)) y (logxor x y))))
    (key-run (case (logand x 3) (0 y) (1 (wrap 32 (+ x y))) (otherwise x))
             (if (= (logand x 3) 0) y (if (= (logand x 3) 1) (wrap 32 (+ x y)) x)))
    (every-key (ecase k (0 x) (1 y) (2 (logior x y)) (3 (logand x y)))
               (if (= k 0) x (if (= k 1) y (if (= k 2) (logior x y) (if (= k 3) (logand x y) (error "ecase"))))))
    (chain (cond ((< x y) x) ((= (logand x 1) 0) y) (t (logxor x y))) (if (< x y) x (if (= (logand x 1) 0) y (logxor x y))))))

(ovy-rows :body
  '((on (when (oddp x) (set-reg gpr rd y)) (if (/= (logand x 1) 0) (set-reg gpr rd y) nil))
    (off (unless (zerop x) (set-reg gpr rd (wrap 32 (1- y)))) (if (= x 0) nil (set-reg gpr rd (wrap 32 (- y 1)))))
    (way (cond ((evenp x) (set-reg gpr rd x)) ((minusp (sext 32 y)) (set-reg gpr rd y)))
         (if (= (logand x 1) 0) (set-reg gpr rd x) (if (< (sext 32 y) 0) (set-reg gpr rd y) nil)))))

(in-package :isel)

(let* ((isa 'isa.ovy::ovy) (bad 0) (*print-pretty* nil) (fields '((isa.ovy::n . 5) (isa.ovy::k . 2)))
       (*field-widths* (append fields *field-widths*)) (*prove-isa* isa)
       (*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :reg) 32))))
  (flet ((bad (row what a b)
           (incf bad)
           (format t "~(~A~): ~A~%  ~(~S~)~%    ~(~S~)~%  ~(~S~)~%    ~(~S~)~%" (first row) what (second row) a (third row) b))
         (writes (name) (symexec (insn-canon (find-insn isa name)))))
    (multiple-value-bind (plans refusals) (guest-plans isa (isel-host :x86))
      (dolist (row isa.ovy::*ovy-rows*)
        (let* ((name (first row)) (long (intern (format nil "~A-LONG" name) :isa.ovy)) (a (writes name)) (b (writes long)))
          (if (and a b (equal (mapcar #'car a) (mapcar #'car b)))
              (loop for (nil . v) in a for (nil . u) in b for p = (prove-same v u :fields fields :reg-width 32)
                    do (unless (or (equal v u) (eq (car p) :proved)) (bad row (format nil "not proved equal: ~(~S~)" p) v u))
                       (unless (and (eql (uwidth v) (uwidth u))
                                    (equal (multiple-value-list (const-range v)) (multiple-value-list (const-range u))))
                         (bad row "another width or range" (list (uwidth v) (multiple-value-list (const-range v)))
                              (list (uwidth u) (multiple-value-list (const-range u))))))
              (bad row "other writes" a b))
          (let ((body (insn-body (find-insn isa name))))
            (unless (eq (core:desugar-1-step body) body) (bad row "the body that readers get is not plain" body nil)))
          (let ((p (cdr (assoc name plans))) (q (cdr (assoc long plans))))
            (format t "~(~A~): ~[no plan~:;~:*~D plan~:P~]~%" name (length q))
            (unless (equal p q)
              (bad row "other plans" (or p (assoc name refusals)) (or q (assoc long refusals)))))
          (when (fourth row)
            (flet ((taken (form)
                     (let* ((vars (sublis '((isa.ovy::x . (:reg isa.ovy::ra)) (isa.ovy::y . (:reg isa.ovy::rb))) form))
                            (*rewrites* (list (list 'onevocab '(isa.ovy::x isa.ovy::y) form '(logxor isa.ovy::x isa.ovy::y)))))
                       (rewrites-of (canon vars)))))
              (let ((s (taken (second row))) (l (taken (third row))))
                (unless (and l (equal s l)) (bad row "a rule of this pattern takes" s l))))))))
    ;; every rule that is loaded here, as its reader takes it: none in a short form but a short word's own definition
    (loop for (table rules) in (list (list "the identities" core:*identities*) (list "the rewrites" (core:plain-rules *rewrites*))
                                     (list "the hosts' own rewrites" (core:plain-rules (mapcar #'cdr core:*own-rewrites*))))
          do (dolist (r rules)
               (let ((plain (core:desugar-1-step r)))
                 (unless (or (eq plain r) (equal (third plain) (fourth plain)))
                   (bad (list (first r) (third r) (third plain)) (format nil "~A hold a short form" table) nil nil)))))
    (format t "~D rows, ~D bad~%" (length isa.ovy::*ovy-rows*) bad)
    (unless (= bad 0) (error "onevocab: ~D of the rows differ" bad))))
