;;;; namefit.lisp - the names' weights fitted to made-up functions, whose names depend on roles and on neighbours.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each function is about one of four things, and only one of its variables shows which: the result of a library call.
;;;; What is read through it, what that is compared with and what is added to that are named after the thing, one, two
;;;; and three steps away, so a model without the pairwise factors can only guess them. One name of ten is another one.
(in-package :core.dec)

(defconstant +ft-train+ 64) (defconstant +ft-calibrate+ 32) (defconstant +ft-test+ 48) (defconstant +ft-steps+ 25)

(declaim (type (unsigned-byte 32) *ft-seed*))
(defparameter *ft-seed* 1)
(defun ft-random (n)
  (declare (type (unsigned-byte 32) n))
  (setq *ft-seed* (wrap 32 (+ (* *ft-seed* 1103515245) 12345)))
  (mod (ash *ft-seed* -16) n))

(defmacro ft-names (k &rest texts)
  `(case ,k ,@(loop for x in texts for i from 0 collect `(,i (dec-text ,x))) (otherwise 0)))
(defun ft-name (what thing)
  "the name of a variable of a function about THING"
  (declare (type (unsigned-byte 32) what thing))
  (case what
    (0 (ft-names thing "player" "enemy" "item" "door"))
    (1 (ft-names thing "score" "damage" "price" "angle"))
    (2 (ft-names thing "best_score" "max_damage" "wallet_money" "open_angle"))
    (3 (ft-names thing "bonus" "armour" "tax" "hinge"))
    (4 (ft-names (ft-random 2) "i" "index"))
    (otherwise (ft-names (ft-random 2) "count" "num"))))

(defun ft-var (kind index what thing)
  (declare (type (unsigned-byte 32) kind index what thing))
  (let ((x (dx-alloc)))
    (declare (type (unsigned-byte 32) x))
    (setf (dx-kind x) kind (dx-index x) index (dx-type x) 0 (dx-size x) 4 (dx-role x) 0 (dx-score x) 0
          (dx-name x) (ft-name what (if (= (ft-random 10) 0) (ft-random 4) thing)))
    x))
(defmacro ft-put (block var op width a b)
  `(let ((v (dec-append ,block (dec-new-value (dop ,op) ,width ,a ,b 0 0))))
     (declare (type (unsigned-byte 32) v))
     (setf (dv-var v) ,var)
     v))

(defun ft-func (addr name flags)
  (declare (type (unsigned-byte 32) addr name flags))
  (let ((f (df-alloc)))
    (declare (type (unsigned-byte 32) f))
    (setf (df-addr f) addr (df-size f) 64 (df-flags f) flags (df-name f) name (df-score f) 0 (df-why f) 0 (df-type f) 0
          (df-unit f) 0 (df-class f) 0 (df-slot f) 0)
    f))

(defun ft-program ()
  "the library: functions 1 to 4; 5 is the one at hand"
  (dec-begin-program)
  (ft-func #x1000 (dec-text "find_player") +dec-func-library+)
  (ft-func #x1100 (dec-text "find_enemy") +dec-func-library+)
  (ft-func #x1200 (dec-text "find_item") +dec-func-library+) (ft-func #x1300 (dec-text "find_door") +dec-func-library+)
  (ft-func #x2000 0 0)
  nil)

(defun ft-make ()
  "void f(int top, int more, int n) { T *a = find_T(); int b = a->at8; if (b < top) b2 = top + more; for (i < n) ... }"
  (dec-begin-func)
  (let* ((thing (ft-random 4)) (b (dec-new-block 0)) (l (dec-new-block 4)) (e (dec-new-block 8))
         (top (ft-var +dec-var-param+ 0 2 thing)) (more (ft-var +dec-var-param+ 1 3 thing))
         (n (ft-var +dec-var-param+ 2 5 thing))
         (a (ft-var +dec-var-local+ 0 0 thing)) (x (ft-var +dec-var-local+ 1 1 thing))
         (i (ft-var +dec-var-local+ 2 4 thing))
         (vt (ft-put b top arg 32 0 0)) (vm (ft-put b more arg 32 0 0)) (vn (ft-put b n arg 32 0 0))
         (target (dec-new-value (dop addr) 32 0 0 0 (+ #x1000 (* 256 thing))))
         (call (dec-append b (dec-new-list (dop call) 32 target 0 0)))
         (vx (ft-put b x load 32 (ft-put b 0 add 32 call (dec-const 32 8)) 0))
         (c (ft-put b 0 slt 32 vx vt)) (sum (ft-put b 0 mul 32 vt vm))
         (pi1 (dec-append l (dec-new-list (dop phi) 32 0 2 0))) (c2 (ft-put l 0 slt 32 pi1 vn))
         (i2 (ft-put l i add 32 pi1 (dec-const 32 1))))
    (declare (type (unsigned-byte 32) thing b l e top more n a x i vt vm vn target call vx c sum pi1 c2 i2))
    (setf (dv-var call) a (dv-var pi1) i)
    (dec-set-arg pi1 0 (dec-const 32 0)) (dec-set-arg pi1 1 i2)
    (setf (db-end b) +dec-end-if+ (db-cond b) c (db-s0 b) l (db-s1 b) e (db-depth l) 1
          (db-end l) +dec-end-if+ (db-cond l) c2 (db-s0 l) l (db-s1 l) e (db-end e) +dec-end-return+ (db-cond e) sum))
  nil)

(defun ft-print (x)
  (declare (type (unsigned-byte 32) x))
  (when (= x 0) (format t "-"))
  (loop (when (= (aref *dec-text* x) 0) (return)) (format t "~C" (code-char (aref *dec-text* x))) (incf x)))

(defun ft-examples (pairs)
  (setq *ft-seed* 1)
  (ft-program)
  (dec-namefit-begin 1 pairs)
  (dotimes (k (+ +ft-train+ +ft-calibrate+ +ft-test+))
    (ft-make)
    (dec-namefit-func 5 (cond ((< k +ft-train+) 1) ((< k (+ +ft-train+ +ft-calibrate+)) 2) (t 3))))
  nil)

(defun ft-measure (what)
  (dec-namefit-measure 3)
  (format t "~A: of ~D names right ~D, token F1 ~D, calibration error ~D (of 1000)~%" what *dec-nf-names* *dec-nf-exact*
          *dec-nf-f1* *dec-nf-ece*))

(defun ft-fit (what pairs)
  (ft-examples pairs)
  (when (= pairs 0) (ft-measure "no weights"))
  (let* ((before (dec-namefit-fit 1 0d0 0d0)) (after (dec-namefit-fit +ft-steps+ 0.3d0 0.01d0)) (n (dec-namefit-store)))
    (format t "~A: loss ~,3F -> ~,3F, ~D weights~%" what before after n)
    (ft-measure "  as fitted")
    (let ((temperature (dec-namefit-calibrate)))
      (format t "  temperature ~D/256~%" temperature))
    (ft-measure "  calibrated")
    *dec-nf-exact*))

(defun ft-name-one ()
  "a function without names, named by the tool"
  (setq *ft-seed* 77)
  (ft-program)
  (ft-make)
  (loop for x from 1 to (dx-count) do (setf (dx-name x) 0))
  (dec-names 5)
  (loop for x from 1 to (dx-count) do (ft-print (dx-name x)) (format t " (~D) " (dx-score x)))
  (terpri))

(defun ft-type (kind size elem name)
  (declare (type (unsigned-byte 32) kind size elem name))
  (let ((y (dt-alloc)))
    (declare (type (unsigned-byte 32) y))
    (setf (dt-kind y) kind (dt-size y) size (dt-elem y) elem (dt-len y) 0 (dt-fields y) 0 (dt-base y) 0 (dt-name y) name
          (dt-flags y) 0)
    y))

(defun ft-callers (named)
  "functions 5 to 28: every other one calls the library and is named after that, the one after it calls it and is its
   user; and structs whose second field is named after the first's type"
  (ft-program)
  (setq *df-count* 4)
  (dotimes (k 24)
    (let* ((half (ash k -1)) (thing (mod half 4)) (first (evenp k))
           (f (ft-func (+ #x2000 (* k 64))
                       (cond ((= named 0) 0)
                             (first (ft-names thing "player_init" "enemy_init" "item_init" "door_init"))
                             (t (ft-names thing "playerUse" "enemyUse" "itemUse" "doorUse")))
                       0))
           (c (dc-alloc)))
      (setf (dc-from c) f (dc-to c) (if first (1+ thing) (1- f)) (dc-pc c) 0)))
  (dotimes (k 2)
    (let ((ty (ft-type +dec-ty-struct+ 8 0 0)) (before 0))
      (dotimes (i 2)
        (let ((m (dm-alloc)) (kind (if (= i k) +dec-ty-float+ +dec-ty-int+)))
          (setf (dm-offset m) (* 4 i) (dm-type m) (ft-type kind 4 0 0) (dm-next m) 0 (dm-score m) 0
                (dm-name m) (cond ((= named 0) 0) ((= i k) (dec-text "speed")) (t (dec-text "lives"))))
          (if (= i 0) (setf (dt-fields ty) m) (setf (dm-next before) m))
          (setq before m)))))
  nil)

(defun ft-program-names ()
  (ft-callers 1)
  (dec-namefit-begin 1 1)
  (dec-namefit-program 1)
  (dec-namefit-fit 20 0.3d0 0.01d0)
  (dec-namefit-store)
  (ft-callers 0)
  (dec-names-program)
  (loop for f from 5 to 14 do (ft-print (df-name f)) (format t " "))
  (terpri)
  (loop for m from 1 to (dm-count) do (ft-print (dm-name m)) (format t " "))
  (terpri))

(let* ((unary (ft-fit "unary" 0)) (pairwise (ft-fit "pairwise" 1)) (size (dec-namefit-save)))
  (format t "the pairwise factors help: ~A~%" (> pairwise (+ unary 100)))
  (ft-name-one)
  (dec-nm-no-weights)
  (ft-name-one)
  (format t "~D bytes, loaded: ~A~%" size (dec-names-load size))
  (ft-name-one)
  (format t "cut short: ~A~%" (dec-names-load (1- size))))
(ft-program-names)
