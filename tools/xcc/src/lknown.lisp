;;;; lknown.lisp - xcc's lowering: the objects that nobody writes
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A static object of an integer type that no function of the program writes and whose address nobody takes has its
;;;; initialiser's value for good, 0 without one. So has an object of a block with an initialiser, and one without whose
;;;; only write is an assignment of a number: what it holds before that is no value. Their reads become that number in the
;;;; tree, a condition that is known then has one arm, and what only the other one reached is not in the program: no code, no
;;;; data. It is done on the tree, before anything is lowered, since the lowering places an object at its first use.
;;;;
;;;; A function that is not reached writes nothing (REACH-WHOLE, lstmt.lisp), and an arm that goes leaves others unreached, so
;;;; the two take turns until no arm goes (KNOWN-OBJECTS). Nothing is known of an object that is volatile or thread-local,
;;;; of one with external linkage (another file, or a part of the same kit, may write it), of one that is
;;;; __attribute__((used)) (an asm may write it by its name), nor of one whose address is in an initialiser, as a table of
;;;; saved state has it. An arm with a label that is gone to from outside stays, and so does
;;;; one with a case of a switch around it.

(in-package :xcc)

(defstore-grown kn *kn*
  (arms) (body)                                ; the arms that went in this turn; the function whose gotos are counted, 0 none
  (written +syms-cap+ (unsigned-byte 8))       ; how often, by plain assignments; 255: more, or in any other way
  (from +syms-cap+)                            ; 0: nothing is known of it; 1: it is 0; a constant node + 1: it is that
  (gotos +names-cap+))                         ; by a label's name: what goes there in BODY
(defaccess kn *kn*)
(defconstant +kn-any+ 255)
(defconstant +kn-bare+ #xFFFFFFFF "FROM of a block's object that has no initialiser, before its first write in the text")

(defmacro each-child ((c n) form)
  "FORM for each child C of the node N, 0 (none) too, in the order of the text; what SIZEOF asks is no child"
  (flet ((on (x) `(let ((,c ,x)) (declare (type (unsigned-byte 32) ,c)) ,form))
         (kinds (names) `(or ,@(mapcar (lambda (name) `(= %k ,(intern (format nil "+CA-~A+" name) :xcc))) names))))
    `(let ((%k (ca kind ,n)))
       (declare (type (unsigned-byte 32) %k))
       (cond
         (,(kinds '(num fnum charlit str rawinit id sizeof-e sizeof-t break continue empty typedef labaddr desig)))
         (,(kinds '(block init)) (dotimes (%i (ca b ,n)) ,(on `(ca lst (+ (ca a ,n) %i)))))
         (,(kinds '(asm)) (when (= (ca iv ,n) 1) (dotimes (%i (ca b ,n)) ,(on `(ca lst (+ (ca a ,n) %i))))))
         (,(kinds '(call)) ,(on `(ca a ,n)) (dotimes (%i (ca c ,n)) ,(on `(ca lst (+ (ca b ,n) %i)))))
         (,(kinds '(decl gdecl))
          (let ((%s (ca iv ,n)))
            (declare (type (unsigned-byte 32) %s))
            (when (and (/= %s 0) (= (sy kind %s) +cs-local+) (/= (sy val %s) 0)) ,(on `(ldb (byte 32 0) (sy val %s))))
            ,(on `(ca a ,n))
            (when (and (/= %s 0) (/= (sy cleanup %s) 0) (/= (sy cleanup %s) #xFFFFFFFF)) ,(on `(sy cleanup %s)))))
         (t ,(on `(ca a ,n))
            (when ,(kinds '(while do index bin land lor assign comma switch if cond for)) ,(on `(ca b ,n)))
            (when ,(kinds '(if cond for)) ,(on `(ca c ,n)))
            (when ,(kinds '(for)) ,(on `(ca d ,n)))))
       0)))

;;; ---- who is written --------------------------------------------------------------------------------------
(defun kn-write (n by)
  "the object that the node N names, if it names one, is written BY times more (1; #xFFFFFFFF: once less), or in a way that
   is not followed (+KN-ANY+)"
  (declare (type (unsigned-byte 32) n by))
  (when (and (/= n 0) (= (ca kind n) +ca-id+))
    (let ((times (kn written (ca iv n))))
      (declare (type (unsigned-byte 32) times))
      (when (and (/= times +kn-any+) (or (/= times 0) (<= by +kn-any+)))
        (setf (kn written (ca iv n)) (if (= by +kn-any+) +kn-any+ (ldb (byte 8 0) (+ times by)))))))
  0)

(defun kn-writes (n by)
  "what the tree N writes or takes the address of: each plain assignment BY more (KN-WRITE)"
  (declare (type (unsigned-byte 32) n by))
  (when (= n 0) (return-from kn-writes 0))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond ((and (= k +ca-assign+) (= (ca iv n) 61)) (kn-write (ca a n) by)) ; =
          ((or (= k +ca-assign+) (= k +ca-addr+) (= k +ca-postinc+) (= k +ca-postdec+) (= k +ca-preinc+) (= k +ca-predec+))
           (kn-write (ca a n) +kn-any+))
          ((and (= k +ca-asm+) (= (ca iv n) 1)) (dotimes (i (ca b n)) (kn-write (ca lst (+ (ca a n) i)) +kn-any+))))
    (each-child (c n) (kn-writes c by))))

;;; ---- what is known --------------------------------------------------------------------------------------
(defun kn-declared (n)
  "the object of the declaration N has its initialiser's value, folded already, wherever it is read: noted"
  (declare (type (unsigned-byte 32) n))
  (let* ((s (ca iv n)) (ty (sy ty s)) (init (ca a n)) (local (= (sy kind s) +cs-local+)))
    (declare (type (unsigned-byte 32) s ty init))
    (when (and (<= (kn written s) (if (and local (= init 0)) 1 0)) (ct-is-int (ct-unqual ty)) (<= (ct size (ct-unqual ty)) 8)
               (= (logand (ct qual ty) +cq-volatile+) 0) (= (sy tls s) 0)
               (if local
                   (= (sy val s) 0)
                   (and (= (sy kind s) +cs-global+) (= (sy stclass s) +st-static+) (= (logand (sy attr s) +cs-attr-used+) 0))))
      (when (and (/= init 0) (= (ca kind init) +ca-init+) (= (ca b init) 1)) (setq init (ca lst (ca a init))))
      (cond ((= init 0) (setf (kn from s) (if local +kn-bare+ (max (kn from s) 1))))
            ((= (const-int init) 1) (setf (kn from s) (+ init 1)))
            (t (setf (kn from s) 0 (kn written s) +kn-any+)))))
  0)

(defun kn-truth (n)
  "what the condition N, its children folded, comes to: 1 false, 2 true, 0 not known"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= (const-int n) 1) (if (= *cv* 0) 1 2))
      ((= k +ca-lnot+) (case (kn-truth (ca a n)) (1 2) (2 1) (t 0)))
      ((or (= k +ca-land+) (= k +ca-lor+))
       (let ((a (kn-truth (ca a n))) (b (kn-truth (ca b n))) (ends (if (= k +ca-land+) 1 2)))
         (declare (type (unsigned-byte 32) a b ends))
         (cond ((or (= a ends) (= b ends)) ends)
               ((and (/= a 0) (/= b 0)) (- 3 ends))
               (t 0))))
      (t 0))))

;;; ---- the arms that go ------------------------------------------------------------------------------------
(defun kn-count-gotos (n by)
  "what the tree N goes to, each label BY more: 1, #xFFFFFFFF one less, 0 none of them from here on"
  (declare (type (unsigned-byte 32) n by))
  (when (= n 0) (return-from kn-count-gotos 0))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (when (or (= k +ca-label+) (= k +ca-labaddr+) (and (= k +ca-goto+) (= (ca a n) 0)))
      (let ((name (ldb (byte 32 0) (ca iv n))))
        (declare (type (unsigned-byte 32) name))
        (cond ((= by 0) (setf (kn gotos name) 0))
              ((/= k +ca-label+) (setf (kn gotos name) (ldb (byte 32 0) (+ (kn gotos name) by)))))))
    (each-child (c n) (kn-count-gotos c by))))

(defun kn-entered-p (n in-switch)
  "can the tree N, whose own gotos are not counted any more, be entered past its start: by a label that is gone to, by a
   case of a switch around it"
  (declare (type (unsigned-byte 32) n in-switch))
  (when (= n 0) (return-from kn-entered-p nil))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (when (or (and (= k +ca-label+) (/= (kn gotos (ldb (byte 32 0) (ca iv n))) 0))
              (and (= in-switch 0) (or (= k +ca-case+) (= k +ca-default+))))
      (return-from kn-entered-p t))
    (each-child (c n) (when (kn-entered-p c (if (= k +ca-switch+) 1 in-switch)) (return-from kn-entered-p t)))
    nil))

(defun kn-empty (n)
  "the statement or expression N is never run: nothing, or the number 0, in its place"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (unless (or (= k +ca-empty+) (= k +ca-num+))
      (kn-writes n #xFFFFFFFF)
      (setf (ca a n) 0 (ca b n) 0 (ca c n) 0 (ca d n) 0 (ca iv n) 0 (kn arms) (+ (kn arms) 1))
      (if (and (>= k +ca-block+) (/= k +ca-rawinit+))
          (setf (ca kind n) +ca-empty+)
          (progn (setf (ca kind n) +ca-num+ (ca ty n) (ct-basic +ct-int+)) (ca-invalidate-cst n)))))
  0)

(defmacro kn-drop-all ((c) each)
  "the nodes that EACH, a form with a place for a form of C, goes through are never run: they go together, or, where one can
   be entered, none"
  (flet ((each (form) (subst form '%form each)))
    `(let ((in nil))
       (when (and (/= (kn body) 0) (= (kn gotos 0) 0)) ; no name is 0: 1 there once they are counted
         (kn-count-gotos (kn body) 0)
         (kn-count-gotos (kn body) 1)
         (setf (kn gotos 0) 1))
       ,(each `(kn-count-gotos ,c #xFFFFFFFF))
       ,(each `(when (kn-entered-p ,c 0) (setq in t)))
       ,(each `(if in (kn-count-gotos ,c 1) (kn-empty ,c)))
       0)))

(defun kn-drop (n)
  "the arm N is never run"
  (declare (type (unsigned-byte 32) n))
  (if (= n 0) 0 (kn-drop-all (n) (progn %form))))

(defun kn-drop-rest (n from)
  "the statements of the block N from its FROMth on are behind one that leaves"
  (declare (type (unsigned-byte 32) n from))
  (if (>= from (ca b n))
      0
      (kn-drop-all (c) (loop for i from from below (ca b n)
                             do (let ((c (ca lst (+ (ca a n) i)))) (declare (type (unsigned-byte 32) c)) %form)))))

(defun kn-leaves-p (n)
  "does the statement N, folded, never go on to the one after it. An arm that is never taken goes on all the same where it
   stayed, since a label in it is gone to"
  (declare (type (unsigned-byte 32) n))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond ((or (= k +ca-return+) (= k +ca-goto+) (= k +ca-break+) (= k +ca-continue+)) t)
          ((= k +ca-block+) (and (> (ca b n) 0) (kn-leaves-p (ca lst (+ (ca a n) (- (ca b n) 1))))))
          ((= k +ca-if+)
           (let ((known (kn-truth (ca a n))))
             (declare (type (unsigned-byte 32) known))
             (and (or (and (= known 1) (= (ca kind (ca b n)) +ca-empty+)) (kn-leaves-p (ca b n)))
                  (if (= (ca c n) 0)
                      (= known 2)
                      (or (and (= known 2) (= (ca kind (ca c n)) +ca-empty+)) (kn-leaves-p (ca c n)))))))
          (t nil))))

(defun kn-fold (n)
  "the tree N with what is known in it, its children first"
  (declare (type (unsigned-byte 32) n))
  (when (= n 0) (return-from kn-fold 0))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= k +ca-id+)
       (let ((s (ca iv n)))
         (declare (type (unsigned-byte 32) s))
         (when (and (/= (kn from s) 0) (/= (kn from s) +kn-bare+))
           (if (= (kn from s) 1) (setq *cv* 0) (const-int (- (kn from s) 1)))
           (setf (ca kind n) +ca-num+ (ca iv n) (int-norm (ct-scalar (ct-unqual (sy ty s))) *cv*) (ca ty n) (ct-unqual (sy ty s)))
           (ca-invalidate-cst n))))
      ((= k +ca-assign+)
       (kn-fold (ca b n))
       (let* ((to (ca a n)) (s (if (= (ca kind to) +ca-id+) (ca iv to) 0)))
         (declare (type (unsigned-byte 32) to s))
         (cond ((= s 0) (kn-fold to))
               ;; the only write of an object that had no value: from here on in the text its reads are this number
               ((and (= (kn from s) +kn-bare+) (= (kn written s) 1) (= (ca iv n) 61) (= (const-int (ca b n)) 1))
                (setf (kn from s) (+ (ca b n) 1))))))
      ((or (= k +ca-if+) (= k +ca-cond+))
       (kn-fold (ca a n))
       (case (if (or (= k +ca-if+) (/= (ct-scalar (ca ty n)) 0) (= (ct kind (ct-unqual (ca ty n))) +ct-void+)) (kn-truth (ca a n)) 0)
         (1 (kn-drop (ca b n)))
         (2 (kn-drop (ca c n))))
       (kn-fold (ca b n))
       (kn-fold (ca c n)))
      ((or (= k +ca-land+) (= k +ca-lor+))
       (kn-fold (ca a n))
       (when (= (kn-truth (ca a n)) (if (= k +ca-land+) 1 2)) (kn-drop (ca b n)))
       (kn-fold (ca b n)))
      ((or (= k +ca-while+) (= k +ca-for+))
       (when (= k +ca-for+) (kn-fold (ca a n)))
       (let ((test (if (= k +ca-for+) (ca b n) (ca a n))) (body (if (= k +ca-for+) (ca d n) (ca b n))))
         (declare (type (unsigned-byte 32) test body))
         (kn-fold test)
         (when (and (/= test 0) (= (kn-truth test) 1))
           (kn-drop body)
           (when (and (= k +ca-for+) (= (ca kind body) +ca-empty+)) (kn-drop (ca c n))))
         (kn-fold body)
         (when (= k +ca-for+) (kn-fold (ca c n)))))
      ((or (= k +ca-decl+) (= k +ca-gdecl+))
       (each-child (c n) (kn-fold c))
       (when (= (sy kind (ca iv n)) +cs-local+) (kn-declared n)))
      ((= k +ca-stmtexpr+) (let ((blk (ca a n))) (declare (type (unsigned-byte 32) blk)) (each-child (c blk) (kn-fold c)))) ; its last is its value
      ((= k +ca-block+)
       (dotimes (i (ca b n))
         (let ((c (ca lst (+ (ca a n) i))))
           (declare (type (unsigned-byte 32) c))
           (kn-fold c)
           (when (kn-leaves-p c) (kn-drop-rest n (+ i 1))))))
      (t (each-child (c n) (kn-fold c)))))
  0)

(defun kn-top (n turn)
  "the top-level item N: what it writes (TURN 0), what its initialiser says (1), what is known in it (2)"
  (declare (type (unsigned-byte 32) n turn))
  (let ((k (ca kind n)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((= k +ca-block+) (dotimes (i (ca b n)) (kn-top (ca lst (+ (ca a n) i)) turn)))
      ((= k +ca-func+)
       (when (= (lw live (ca iv n)) 1)
         (setf (kn body) (ca a n) (kn gotos 0) 0)
         (case turn
           (0 (kn-writes (ca a n) 1))
           (2 (kn-fold (ca a n))))))
      ((or (= k +ca-decl+) (= k +ca-gdecl+))
       (case turn
         (0 (when (or (= (lw gc-whole) 0) (= (lw live (ca iv n)) 1)) (kn-writes n 1)))
         (1 (kn-declared n))))))
  0)

(defun known-objects ()
  "what is known in every function that is reached -> did an arm go, so that less may be reached now"
  (setf (kn arms) 0)
  (dotimes (s (sy n)) (setf (kn written s) 0 (kn from s) 0))
  (dotimes (i +cst-cap+) (setf (ca ckey i) 0))  ; an answer for the tree as it was
  (dotimes (turn 3)
    (dotimes (k (un n))
      (enter k)
      (dotimes (j (un ntop k)) (kn-top (ca lst (+ (un top k) j)) turn))))
  (> (kn arms) 0))
