;;;; prove.lisp - proofs, not samples: a host plan equals the guest's semantics, by SAT.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Method: bit-blasting to an and-inverter graph and CDCL [GRASP99] [CHAFF01],
;;;; after ucas 7677671a src/sat.c and src/nodesat.c (docs/refs.md, docs/meta.md).
;;;;
;;;; A covering (tile.lisp) is a tree of host operations meant to compute what
;;;; a guest instruction writes. Both sides are expressions in the core
;;;; vocabulary, over exact integers (docs/lisp.md). PROVE-SAME asks whether
;;;; two such expressions differ for some value of their inputs:
;;;;
;;;;  - every integer is a vector of AIG literals, least significant first, in
;;;;    two's complement with its last bit repeated forever (a sign-extended
;;;;    vector): (- x), (lognot x), comparisons and right shifts are exact on
;;;;    negative values too;
;;;;  - an operation computes only the low bits its consumer needs: under
;;;;    (wrap 64 ...) a product is 64 bits wide, not 128 (NEED);
;;;;  - a sum's or a product's operands, nested sums or products flattened,
;;;;    are added or multiplied in one order whatever grouping and order the
;;;;    expression writes, so (a + b) + c and c + (b + a), or a * b and b * a,
;;;;    are one circuit: two adder or multiplier structures would otherwise
;;;;    have to be proved equal, which is hard for CDCL. A product is as wide
;;;;    as its operands' widths summed (32-bit signed operands: 64 bits, the
;;;;    bits above copies of its sign), as a host's 64-bit product read as
;;;;    signed is;
;;;;  - inputs: a guest register (:reg r) is an unsigned value of the pair's
;;;;    register width, an instruction field an unsigned value of its width;
;;;;    with an ISA in scope (*PROVE-ISA*), a register of another file (:rf F
;;;;    n) or (:rf F) is an input of the file's declared width (0 for its
;;;;    :zero-reads register), (:fpr n) the PowerPC pair's name for (:rf fpr
;;;;    n), and a flags field (:flag F f [i]) the declared bits of its
;;;;    register (docs/norm.md), so a field and its register agree;
;;;;    LET-bound variables hold vectors, so a plan's shared operands are
;;;;    blasted once;
;;;;  - memory is a function from addresses to bytes. Each byte read gets
;;;;    fresh inputs, and Ackermann's constraints (equal addresses, equal
;;;;    bytes) make every counterexample a real memory. A store is the list
;;;;    of its bytes and their addresses: two stores are the same effect when
;;;;    their bytes and addresses are equal, whatever their byte order;
;;;;  - the miter "the two sides differ, and the memory is a function" goes to
;;;;    the solver: UNSAT is a proof for every input, SAT a counterexample.
;;;;
;;;; The graph and the solver are satcore.lisp's: an engine, which ctil runs
;;;; as C and ECL (the oracle) as Lisp, with the same answers and models.
;;;;
;;;; What is proved is the expression symexec.lisp extracts from the guest's
;;;; semantics body against the composition of the host tiles' bodies (each
;;;; also found by symexec); symexec itself is trusted. An operation outside
;;;; the vocabulary below makes the question :UNSUPPORTED, never a proof.
;;;; IEEE 754 bit/class ops, comparisons, min/max, conversions (FCVT, FCVT-TO-INT,
;;;; INT-TO-F, FROUND-INT, and their FFLAGS), power-of-two scaling, and :f16/:bf16
;;;; arithmetic are bit-blasted via core/floatprove.lisp; general :f32/:f64
;;;; arithmetic stays uninterpreted with IEEE 754 axioms: see docs/meta.md, "Floats".

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(prove-same prove-store-same plan-expr prove-report prove-proof-kind *prove-budget*
            *prove-poly-enabled* *prove-poly-hits* bv-udivrem bv-divrem))

  (fp-sat-init #'aig-and #'aig-or #'aig-xor #'aig-mux)

  ;; ---- the graph ---------------------------------------------------------------
  ;; A literal is 2 * node + negated; 0 is false, 1 is true.

  ;; The graph and the solver are satcore.lisp's, an engine: ctil runs them as the C it lowers them
  ;; to, ECL as Lisp. Here, what their integers mean.

  (defvar *sat-memo-last* nil
    "the memo's entry, #(answer conflicts decisions), that answered the last question, nil when the solver
     did: AIG-STATS gives its counts")

  (defun aig-sat (l budget &optional fraig-p)
    "can literal L be true? -> :SAT (AIG-VALUE then reads the model), :UNSAT, or :UNKNOWN when
     BUDGET conflicts are spent (a BUDGET that is not a positive integer: no limit) or when the
     graph or the clauses fill one of satcore.lisp's capacities"
    (setq *sat-memo-last* nil)
    (let* ((lim (if (and (integerp budget) (> budget 0)) budget 0))
           (r (if fraig-p (aig-solve-fraig l lim) (aig-solve l lim))))
      (cond ((= r +sat-sat+) :sat)
            ((= r +sat-unsat+) :unsat)
            ((= r +sat-unknown+) :unknown)
            ((= (aig-failed) +sat-bad-literal+) (error "AIG: a literal of no node of the graph"))
            ((= (aig-failed) +sat-bad-model+) (error "AIG-SAT: the model does not make the goal true"))
            (t (warn "prove: the AIG is full (satcore.lisp, cause ~D): unknown" (aig-failed))
               :unknown))))

  (defun aig-stats ()
    "(nodes conflicts decisions): of the graph, and of the last AIG-SAT (or AIG-SAT-MEMO's, the solve it
     kept when the memo answered)"
    (if *sat-memo-last*
        (list (aig-nodes) (svref *sat-memo-last* 1) (svref *sat-memo-last* 2))
        (list (aig-nodes) (aig-conflicts) (aig-decisions))))

  ;; ---- the memo of SAT questions, and the answers kept on disk --------------------------
  ;; The prover asks one question again, in a graph of its own: a search proves a plan more than once, and so
  ;; does a check of the variants it found; the next build asks nearly all the questions of the one before,
  ;; whatever changed in between. An answer that is no model (UNSAT, and UNKNOWN at a budget) is kept under the
  ;; question's name (SAT-QUESTION): all that the solver's answer and counts depend on. The solver starts
  ;; empty for each question, and compares no node numbers (its choices follow activities, levels, LBDs and
  ;; the places of clauses, all from the cone's shape): the memo on or off, or from disk, the same results
  ;; (isel_satmemo, isel_satkept).

  (defvar *prove-sat-memo* t
    "nil: AIG-SAT-MEMO asks the solver every time (isel_satmemo compares both ways)")
  (defvar *sat-memo* (make-hash-table :test 'equal)
    "a question's name -> #(answer conflicts decisions); emptied at 65536 entries")
  (defvar *sat-memo-hits* 0 "the questions the memo answered (in this process: a worker counts its own)")
  (defvar *sat-keep-conflicts* 1000
    "the fewest conflicts of an answer worth a file in the build's search cache")
  (defvar *sat-answers* (make-hash-table)
    "how many answers came from the search cache, :UNSAT and :UNKNOWN; of those the solver gave again and
     found the same, :CHECKED; and how many it gave and kept there, :KEPT")
  (pushnew '*sat-answers* *worker-counts*)

  (defun sat-question (goal budget)
    "the name of GOAL's question under BUDGET: ctil's digest of every number of it (AIG-CONE-WORD) and of the
     solver's C (with serial loops: one name on every machine), and the budget; nil where the solver runs as
     Lisp in ctil. And AIG-CONE-HASH's hash of it"
    (let* ((hash (aig-cone-hash goal))
           (n (+ 3 (* 2 (aig-cone-size))))
           (d #+ctil (%engine-digest 'aig-cone-word n) #-ctil (loop for i below n collect (aig-cone-word i))))
      (values (and d (format nil "~A-~D" d budget)) hash)))

  (defun sat-answer-line (name answer hash)
    "ANSWER, #(answer conflicts decisions), to question NAME as its file holds it: with the cone's nodes and
     HASH (AIG-CONE-HASH's, apart from the name's digest), and at the end a hash of all that"
    (let ((s (format nil "sat-answer 1 ~A ~D ~D ~(~A~) ~D ~D" name (aig-cone-size) hash (svref answer 0)
                     (svref answer 1) (svref answer 2))))
      (format nil "~A ~D~%" s (fnv1a-64 s))))

  (defun sat-answer-kept (file name hash)
    "the answer to NAME that FILE holds, or nil: none, or one that is not whole or not this question's, which
     is said on stderr and not believed"
    (let ((text #+ctil (%cache-read file t) #-ctil nil))
      (when text
        (let* ((words (let ((at 0))
                        (loop for e = (position #\Space text :start at) while e
                              collect (subseq text at e) do (setq at (1+ e)))))
               (number (lambda (i) (let ((w (nth i words)))
                                     (and w (string/= w "") (every #'digit-char-p w) (parse-integer w)))))
               (answer (vector (cdr (assoc (nth 5 words) '(("unsat" . :unsat) ("unknown" . :unknown)) :test #'equal))
                               (funcall number 6) (funcall number 7))))
          (if (and (every #'identity answer) (string= text (sat-answer-line name answer hash)))
              answer
              (progn #+ctil (%say (format nil "isel: refused: ~A is not a whole answer to its question: solved again" file))
                     nil))))))

  (defun aig-sat-memo (l budget)
    "AIG-SAT's answer to L: from the memo, or from the build's search cache, when this question was answered
     before with no model. One in 64 of the search cache's answers, by its name, is asked of the solver
     again, and every one under ctil --cache-verify: another answer or count is an error that names the file.
     An error of the search cache ends the run in a search's worker too (WITH-RUN-ERRORS): it is no refusal"
    (let ((b (if (and (integerp budget) (> budget 0)) budget 0)) (name nil) (hash 0) (hit nil))
      (when (and *prove-sat-memo* (>= l 2) (= (aig-failed) 0))
        (multiple-value-setq (name hash) (sat-question l b))
        ;; a literal of no node: nothing was walked, and the name is the question's before
        (when (/= (aig-failed) 0) (setq name nil))
        (setq hit (and name (gethash name *sat-memo*))))
      (if hit
          (progn (setq *sat-memo-last* hit) (incf *sat-memo-hits*) (svref hit 0))
          (let* ((dir #+ctil (%setting "search-cache") #-ctil nil)
                 (file (and name dir (string/= dir "") (format nil "~A/sat-~A" dir name)))
                 (kept (and file (with-run-errors (sat-answer-kept file name hash))))
                 (check (and kept (or #+ctil (%cache-verify-p)
                                      (= (mod (parse-integer name :end 2 :radix 16) 64) 0))))
                 (r (if (and kept (not check)) (svref kept 0) (let ((t0 (get-internal-real-time))) (core::note-unknown-time (aig-sat l b t) t0))))
                 (new (if (and kept (not check)) kept (vector r (aig-conflicts) (aig-decisions)))))
            (when (and check (not (equalp new kept)))
              (with-run-errors
                (error "prove: ~A holds ~S, and the solver gives ~S: remove it, and find what its name does not say"
                       file kept new)))
            (when kept
              (incf (gethash r *sat-answers* 0))
              (if check (incf (gethash :checked *sat-answers* 0)) (setq *sat-memo-last* kept)))
            (when (and name (member r '(:unsat :unknown)) (= (aig-failed) 0))
              (when (and file (not kept) (>= (svref new 1) *sat-keep-conflicts*))
                #+ctil (with-run-errors (%cache-write file (sat-answer-line name new hash)))
                (incf (gethash :kept *sat-answers* 0)))
              (when (>= (hash-table-count *sat-memo*) 65536) (clrhash *sat-memo*))
              (setf (gethash name *sat-memo*) new))
            r))))

  (defun say-sat-answers (what)
    "on stderr, how many of the solver's answers in WHAT's search the build's search cache gave and got"
    (flet ((n (k) (gethash k *sat-answers* 0)))
      (when (> (hash-table-count *sat-answers*) 0)
        #+ctil (%say (format nil "isel: ~A: the search cache gave ~D solver answers proved and ~D out of budget ~
                                  (~D solved again: the same), and keeps ~D more"
                             what (n :unsat) (n :unknown) (n :checked) (n :kept)))))
    (clrhash *sat-answers*))

  ;; ---- bit vectors ------------------------------------------------------------
  ;; A vector of literals, least significant first, sign-extended: bit i of a
  ;; vector shorter than i is its last bit.

  (defun bv-bit (v i) (svref v (min i (1- (length v)))))

  (defun bv-make (n fn)
    "a vector of N bits, bit i being (FN i)"
    (let ((v (make-array (max n 1) :initial-element 0)))
      (dotimes (i n v) (setf (svref v i) (funcall fn i)))))

  (defun bv-const (k)
    "the integer K"
    (let ((n (1+ (integer-length k))))
      (bv-make n (lambda (i) (if (logbitp i k) 1 0)))))

  (defun bv-trim (v)
    "V without the top bits that repeat the one below them: the same value,
     its shortest vector"
    (let ((n (length v)))
      (loop while (and (> n 1) (eql (svref v (1- n)) (svref v (- n 2)))) do (decf n))
      (if (= n (length v)) v (bv-make n (lambda (i) (svref v i))))))

  (defun bv-before (a b)
    "a total order on vectors (shorter first, then by literals from bit 0)"
    (cond ((/= (length a) (length b)) (< (length a) (length b)))
          (t (dotimes (i (length a) nil)
               (unless (eql (svref a i) (svref b i)) (return (< (svref a i) (svref b i))))))))

  (defun bv-minmax (op a b need)
    "(OP a b), OP MIN or MAX of the vectors A and B: the two in BV-BEFORE's order, so that (max a b),
     (max b a) and a choice spelled as either (IF-MINMAX-OP) are the same literals"
    (multiple-value-bind (lo hi) (if (bv-before b a) (values b a) (values a b))
      (bv-mux (bv-lt lo hi) (if (eq op 'min) lo hi) (if (eq op 'min) hi lo) need)))

  (defun if-minmax-op (test then else)
    "MAX or MIN when (if TEST THEN ELSE) is the greater or the lesser of the two TEST compares
     ((> a b), (< a b), (>= a b), (<= a b)), THEN and ELSE those two: equal, either is the other; else nil"
    (when (and (consp test) (member (car test) '(< <= > >=)) (= (length test) 3)
               (not (equal (second test) (third test))))
      (let ((a (second test)) (b (third test)))
        (cond ((and (equal then a) (equal else b)) (if (member (car test) '(> >=)) 'max 'min))
              ((and (equal then b) (equal else a)) (if (member (car test) '(> >=)) 'min 'max))
              (t nil)))))

  (defun if-minmax-signed (test then else)
    "MAX or MIN when (if TEST THEN ELSE) compares (sext w THEN) and (sext w ELSE) (either order) and takes
     the greater or the lesser: its value the low w bits of that of the two sign-extended, where THEN and
     ELSE are of w bits (the caller's to know); else nil"
    (when (and (consp test) (member (car test) '(< <= > >=)) (= (length test) 3))
      (flet ((sx (x) (and (consp x) (eq (car x) 'sext) (= (length x) 3) (integerp (second x)) x)))
        (let ((a (sx (second test))) (b (sx (third test))))
          (when (and a b (eql (second a) (second b)) (not (equal a b)))
            (cond ((and (equal then (third a)) (equal else (third b))) (if (member (car test) '(> >=)) 'max 'min))
                  ((and (equal then (third b)) (equal else (third a))) (if (member (car test) '(> >=)) 'min 'max))
                  (t nil)))))))

  (defun bv-unsigned (bits)
    "BITS (a vector of literals) as an unsigned value: a 0 sign bit appended"
    (bv-make (1+ (length bits)) (lambda (i) (if (< i (length bits)) (svref bits i) 0))))

  (defun bv-input (n)
    "a fresh unsigned N-bit input"
    (bv-make (1+ n) (lambda (i) (if (< i n) (aig-input) 0))))

  (defun bv-width (len need) (if need (max 1 (min need len)) len))

  (defvar *prove-modular* t
    "true: blast sums and slices with the modular tables (*PROVE-BV-SUMS*, *PROVE-BV-SLICES*)")
  (defvar *prove-bv-sums* nil
    "EQ table while blasting: bit-vector -> (width . sorted-trimmed-summands),
     so wrapped or nested sums flatten across LET/VMAP/LDB boundaries.")
  (defvar *prove-bv-slices* nil
    "EQ table while blasting: bit-vector -> list of (pos size src-bv) verified slices.")
  (defvar *prove-xor-forms* nil
    "EQL table while blasting: AIG literal -> (const . sorted-even-lits).")
  (defvar *prove-xor-rev* nil
    "EQUAL table while blasting: sorted-even-lits -> AIG literal for (0 . sorted-even-lits).")
  (defvar *prove-table-outputs* nil
    "EQUAL table while blasting: output bit-list -> (table . input-bv) for exact inverse-table cancellation.")
  (defvar *prove-mul-memo* nil
    "Non-nil in congruence-abstraction mode: EQUAL table keyed by (tag fa-list fb-list) -> abstracted bv.")
  (defvar *prove-mul-entries* nil
    "List of ((tag fa fb exact n) . abstracted-bv) entries for semantic operand congruence.")
  (defvar *prove-mul-hits* 0
    "Count of bv-mul calls reused via congruence abstraction.")
  (defvar *prove-mul-pre* 1
    "Path precondition literal available to semantic operand congruence checks.")

  (defun bv-low (v n)
    "the low N bits of V, as an unsigned value"
    (let ((res (bv-make (1+ n) (lambda (i) (if (< i n) (bv-bit v i) 0)))))
      (when *prove-bv-sums*
        (let ((s (gethash v *prove-bv-sums*)))
          (when s
            (setf (gethash res *prove-bv-sums*) (cons (if (car s) (min (car s) n) n) (cdr s))))))
      (when *prove-bv-slices*
        (dolist (e (gethash v *prove-bv-slices*))
          (when (<= (+ (first e) (second e)) n)
            (push e (gethash res *prove-bv-slices*)))))
      res))

  (defun bv-sext (v n)
    "the low N bits of V read as an N-bit two's complement value"
    (bv-make n (lambda (i) (bv-bit v i))))

  (defun bv-not (v) (bv-make (length v) (lambda (i) (logxor 1 (svref v i)))))

  (defun lit-xor-form (l)
    "Return (const . sorted-even-lits) for AIG literal L."
    (cond ((= l 0) (cons 0 nil))
          ((= l 1) (cons 1 nil))
          (t (let ((e (gethash l *prove-xor-forms*)))
               (if e
                   e
                   (let ((ne (gethash (logxor l 1) *prove-xor-forms*)))
                     (if ne
                         (cons (logxor (car ne) 1) (cdr ne))
                         (if (= (logand l 1) 1)
                             (list 1 (logxor l 1))
                             (list 0 l)))))))))

  (defun merge-xor-lits (xs ys)
    "Symmetric difference (XOR) of two strictly ascending literal lists."
    (let ((out nil))
      (loop while (and xs ys)
            do (let ((x (car xs)) (y (car ys)))
                 (cond ((< x y) (push x out) (setq xs (cdr xs)))
                       ((< y x) (push y out) (setq ys (cdr ys)))
                       (t (setq xs (cdr xs) ys (cdr ys))))))
      (let ((res (or xs ys)))
        (dolist (x out res) (push x res)))))

  (defun lit-aig-xor (a b)
    "Canonical AIG XOR of literals A and B using *PROVE-XOR-FORMS* / *PROVE-XOR-REV*."
    (cond ((not *prove-xor-forms*) (aig-xor a b))
          ((= a 0) b)
          ((= b 0) a)
          ((= a 1) (logxor b 1))
          ((= b 1) (logxor a 1))
          ((= a b) 0)
          ((= a (logxor b 1)) 1)
          (t (let* ((fa (lit-xor-form a))
                    (fb (lit-xor-form b))
                    (c (logxor (car fa) (car fb)))
                    (lits (merge-xor-lits (cdr fa) (cdr fb))))
               (cond ((null lits) c)
                     ((null (cdr lits)) (logxor (car lits) c))
                     (t (let ((cached (gethash lits *prove-xor-rev*)))
                          (if cached
                              (logxor cached c)
                              (let ((r (car lits)))
                                (dolist (x (cdr lits)) (setq r (aig-xor r x)))
                                (setf (gethash lits *prove-xor-rev*) r)
                                (when (and (> r 1)
                                           (not (gethash r *prove-xor-forms*))
                                           (not (gethash (logxor r 1) *prove-xor-forms*)))
                                  (setf (gethash r *prove-xor-forms*) (cons 0 lits)))
                                (logxor r c))))))))))

  (defun bv-logic (fn a b need)
    (bv-make (bv-width (max (length a) (length b)) need)
             (lambda (i) (funcall fn (bv-bit a i) (bv-bit b i)))))

  (defun bv-add (a b cin need)
    "A + B + CIN (a literal)"
    (let* ((n (bv-width (1+ (max (length a) (length b))) need))
           (v (make-array n :initial-element 0)) (c cin))
      (dotimes (i n v)
        (let* ((x (bv-bit a i)) (y (bv-bit b i)) (xy (aig-xor x y)))
          (setf (svref v i) (aig-xor xy c))
          (setq c (aig-or (aig-and x y) (aig-and xy c)))))))

  (defun bv-neg (a need) (bv-add (bv-not a) (bv-const 0) 1 need))
  (defun bv-sub (a b need) (bv-add a (bv-not b) 1 need))

  (defun bv-const-p (v)
    (dotimes (i (length v) t)
      (let ((l (svref v i)))
        (unless (or (eql l 0) (eql l 1)) (return nil)))))

  (defun bv-slice-differ (a b lo width)
    "Literal that is true iff A and B differ in any bit of [LO, LO + WIDTH)."
    (let ((d 0))
      (dotimes (i width d)
        (let ((bit (+ lo i)))
          (setq d (aig-or d (aig-xor (bv-bit a bit) (bv-bit b bit))))))))

  (defun bv-mul-find-congruent (exact n fa fb)
    (mul-find-congruent exact n fa fb *prove-mul-memo* *prove-mul-entries* (or *prove-mul-pre* 1)
                        #'bv-eq #'bv-slice-differ #'bv-sext #'aig-and #'aig-sat))

  (defun bv-mul (a b need)
    "A * B: modulo 2^w, two's complement products are those of the w-bit
     truncations, so a w-bit shift-and-add array is exact for w >= the sum of
     the widths"
    (when (and *prove-mul-memo* (not (bv-const-p a)) (not (bv-const-p b)))
      ;; a factor read without its sign is the same bits read with it and, where their top bit is set, the other
      ;; factor that many bits up: so the signed, the unsigned and the mixed product of two halves share one
      (dolist (ab (list (cons a b) (cons b a)))
        (let* ((x (car ab)) (u (bv-trim (cdr ab))) (n (1- (length u))) (y (and (> n 1) (eql (svref u n) 0) (bv-sext u n))))
          (when y
            (let* ((p (bv-mul x y need))
                   (c (bv-make (+ (length x) n) (lambda (i) (if (< i n) 0 (aig-and (bv-bit u (1- n)) (bv-bit x (- i n)))))))
                   (terms (sort (mapcar (lambda (v) (bv-norm-sum-term v need))
                                        (cons c (let ((s (and *prove-bv-sums* (gethash p *prove-bv-sums*)))) (if s (copy-list (cdr s)) (list p)))))
                                #'bv-before))
                   (r (reduce (lambda (v w) (bv-add v w 0 need)) terms)))
              (when *prove-bv-sums* (setf (gethash r *prove-bv-sums*) (cons need terms)))
              (return-from bv-mul r)))))
      (let* ((ta (bv-trim a)) (tb (bv-trim b))
             (full (+ (length ta) (length tb)))
             (n (bv-width (+ (length a) (length b)) need))
             (exact (>= n full))
             (fa (if exact ta (bv-trim (if (< n (length a)) (bv-sext a n) a))))
             (fb (if exact tb (bv-trim (if (< n (length b)) (bv-sext b n) b)))))
        (when (bv-before fb fa) (rotatef fa fb))
        (let ((hit (bv-mul-find-congruent exact n fa fb)))
          (when hit
            (incf *prove-mul-hits*)
            (return-from bv-mul (if exact (bv-sext hit n) hit)))
          (let* ((exact (<= (max (length ta) (length tb)) n)) (w (if exact full n)) ; whole factors: one exact product
                 (raw (bv-make w (lambda (i) (declare (ignore i)) (aig-input))))
                 ;; Exact product of wa-bit and wb-bit signed operands is +2^(w-2) iff both are min-neg,
                 ;; else strictly within [-2^(w-2)+2^(min-1), +2^(w-2)-2^(min-1)].
                 (v (if (and exact (>= (length ta) 2) (>= (length tb) 2))
                        (let* ((wa (length ta)) (wb (length tb))
                               (top (ash 1 (- w 2)))
                               (m (ash 1 (1- (min wa wb))))
                               (vlo (bv-const (+ (- top) m)))
                               (vhi (bv-const (- top m)))
                               (both-min (aig-and (bv-eq ta (bv-const (- (ash 1 (1- wa)))))
                                                  (bv-eq tb (bv-const (- (ash 1 (1- wb)))))) )
                               (clamped (bv-mux (bv-lt raw vlo) vlo
                                                (bv-mux (bv-lt vhi raw) vhi raw w) w)))
                          (bv-mux both-min (bv-const top) clamped w))
                        raw))
                 (tag (if exact :exact n))
                 (la (coerce fa 'list))
                 (lb (coerce fb 'list)))
            (setf (gethash (list tag la lb) *prove-mul-memo*) v)
            (push (cons (list tag fa fb) v) *prove-mul-entries*)
            (return-from bv-mul (if exact (bv-sext v n) v))))))
    (let* ((n (bv-width (+ (length a) (length b)) need))
           (acc (bv-make n (lambda (i) (declare (ignore i)) 0))))
      (dotimes (j n acc)
        (let ((bj (bv-bit b j)))
          (unless (eql bj 0)
            (let ((pp (bv-make n (lambda (i) (if (< i j) 0 (aig-and bj (bv-bit a (- i j))))))))
              (setq acc (bv-add acc pp 0 n))))))))

  (defun bv-product (args need)
    "Order factors by the bits that affect the product, so equal low products share gates.
     In multiplier-abstraction mode, multiply non-constant factors first so (* c a b) shares (bv-mul a b)."
    (flet ((factor (v)
             (let ((n (bv-width (length v) need)))
               (bv-trim (if (< n (length v)) (bv-sext v n) v)))))
      (let* ((vs (sort (mapcar #'factor args) #'bv-before))
             (vs (if *prove-mul-memo*
                     (append (remove-if #'bv-const-p vs) (remove-if-not #'bv-const-p vs))
                     vs)))
        (if vs
            (let ((r (car vs))) (dolist (v (cdr vs) r) (setq r (bv-mul r v need))))
            (bv-const 1)))))

  (defun bv-udivrem (a b)
    "Unsigned restoring division bit-blaster (as ucas/src/sat.c:w_udivrem). A, B
     are unsigned LSB-first literal vectors -> (q . rem). Division by 0 yields
     (0 . 0), as in ucas."
    (let* ((wa (length a)) (wb (length b))
           (w (max 1 wa wb))
           (av (bv-make w (lambda (i) (if (< i wa) (svref a i) 0))))
           (bv (bv-make w (lambda (i) (if (< i wb) (svref b i) 0))))
           (r (make-array (1+ w) :initial-element 0))
           (bb (bv-make (1+ w) (lambda (i) (if (< i w) (svref bv i) 0))))
           (d (make-array (1+ w) :initial-element 0))
           (qq (make-array w :initial-element 0)))
      (loop for i from (1- w) downto 0 do
        (loop for j from w downto 1 do (setf (svref r j) (svref r (1- j))))
        (setf (svref r 0) (svref av i))
        (let ((lt 0))
          (dotimes (j (1+ w))
            (let* ((rj (svref r j)) (bj (svref bb j))
                   (eq (logxor 1 (aig-xor rj bj)))
                   (here (aig-and (logxor 1 rj) bj)))
              (setq lt (aig-or here (aig-and eq lt)))))
          (let ((ge (logxor 1 lt)) (c 1))
            (dotimes (j (1+ w))
              (let* ((rj (svref r j)) (nb (logxor 1 (svref bb j)))
                     (x (aig-xor rj nb)))
                (setf (svref d j) (aig-xor x c))
                (setq c (aig-or (aig-and rj nb) (aig-and x c)))))
            (dotimes (j (1+ w))
              (setf (svref r j) (aig-mux ge (svref d j) (svref r j))))
            (setf (svref qq i) ge))))
      (let ((bz 1))
        (dotimes (i w) (setq bz (aig-and bz (logxor 1 (svref bv i)))))
        (cons (bv-make w (lambda (i) (aig-mux bz 0 (svref qq i))))
              (bv-make w (lambda (i) (aig-mux bz 0 (svref r i))))))))

  (defun bv-mag-u (v)
    "Magnitude |V| as an unsigned literal vector and V's sign literal -> (values mag sign)."
    (let* ((tv (bv-trim v))
           (n (length tv))
           (sign (svref tv (1- n))))
      (if (eql sign 0)
          (values (bv-make (max 1 (1- n)) (lambda (i) (if (< i (1- n)) (svref tv i) 0))) 0)
          (let ((neg (bv-neg tv nil)))
            (values (bv-make n (lambda (i) (aig-mux sign (bv-bit neg i) (bv-bit tv i))))
                    sign)))))

  (defvar *prove-div-abstract* nil
    "nil, or in the division congruence attempt (PROVE-SAME) a cell whose car is the divisions blasted,
     ((kind a b . result) ...), each result a fresh vector (BV-DIVREM); its cdr (:rems) a REM too, not A - Q*B")

  (defun bv-mul-ackermann ()
    (mul-ackermann-lit *prove-mul-entries* #'bv-eq #'bv-slice-differ #'bv-neg #'bv-const #'aig-and #'aig-or))

  (defun bv-div-ackermann ()
    (div-ackermann-lit (car *prove-div-abstract*) #'bv-eq #'bv-neg #'bv-const #'aig-and #'aig-or))

  (defun bv-divrem (a b kind)
    "Exact signed/unsigned Common Lisp TRUNCATE, REM, FLOOR, or MOD of two's-complement
     bitvectors A and B via restoring unsigned division (BV-UDIVREM). In the division congruence
     attempt (*PROVE-DIV-ABSTRACT*) a fresh value instead, one per operands (the same vectors give the
     same value), wide enough for any result (its magnitude at most the larger operand's): BV-DIV-ACKERMANN
     ties those of equal operands, so two divisions of one value by divisors that differ only where the
     other's choice does not read them (a guarded divisor, front.lisp's GUARD-DIVISORS) are one value
     where they are read, which two divider circuits are not to CDCL"
    (when *prove-div-abstract*
      (let* ((ta (bv-trim a)) (tb (bv-trim b))
             (hit (find-if (lambda (e) (and (eq (first e) kind) (lits-equal (second e) ta) (lits-equal (third e) tb)))
                           (car *prove-div-abstract*))))
        (return-from bv-divrem
          (if hit
              (cdddr hit)
              (let ((v (bv-make (1+ (max (length ta) (length tb))) (lambda (i) (declare (ignore i)) (aig-input)))))
                (push (list* kind ta tb v) (car *prove-div-abstract*))
                v)))))
    (multiple-value-bind (ma sa) (bv-mag-u a)
      (multiple-value-bind (mb sb) (bv-mag-u b)
        (let* ((qr (bv-udivrem ma mb))
               (uq (bv-unsigned (car qr)))
               (ur (bv-unsigned (cdr qr)))
               (q-neg (aig-xor sa sb))
               (q-trunc (bv-mux q-neg (bv-neg uq nil) uq nil))
               (r-rem (bv-mux sa (bv-neg ur nil) ur nil)))
          (bv-trim
           (case kind
             (truncate q-trunc)
             (rem r-rem)
             (floor
              (let ((adj (aig-and q-neg (logxor 1 (bv-zerop ur)))))
                (bv-mux adj (bv-sub q-trunc (bv-const 1) nil) q-trunc nil)))
             (mod
              (let ((adj (aig-and q-neg (logxor 1 (bv-zerop ur)))))
                (bv-mux adj (bv-add r-rem b 0 nil) r-rem nil)))))))))

  (defun bv-mux (s a b need)
    (bv-make (bv-width (max (length a) (length b)) need)
             (lambda (i) (aig-mux s (bv-bit a i) (bv-bit b i)))))

  (defun guest-word-array-width (sym)
    "N when SYM names a known mutable guest word array (8 or 32), else nil"
    (and (symbolp sym)
         (cond ((member (symbol-name sym)
                        '("*SM53-CB*" "*SM53-SHARED*" "*SM53-TH*"
                          "*SM86-CB*" "*SM86-SHARED*" "*SM86-UR*"
                          "*SM89-CB*" "*SM89-SHARED*" "*SM89-UR*")
                        :test #'string=)
                32)
               ((string= (symbol-name sym) "*SGX-DEV*") 8)
               (t nil))))

  (defun table-constant (x)
    "X's vector of integers when X is a literal vector or a special bound to one (and not a guest word array); nil otherwise"
    (when (guest-word-array-width x) (return-from table-constant nil))
    (let ((v (cond ((vectorp x) x)
                   ((and (symbolp x) (boundp x) (vectorp (symbol-value x))) (symbol-value x))
                   ((and (consp x) (eq (car x) 'quote) (vectorp (second x))) (second x)))))
      (and v (not (stringp v)) (plusp (length v)) (every #'integerp v) v)))

  (defun gf2-affine-table-info (table)
    "If TABLE is a 2^k-entry integer table (2 <= n <= 256) that is GF(2)-affine in its index bits,
     return (values k base basis-vec max-bits); otherwise NIL."
    (let* ((n (length table))
           (k (max 1 (integer-length (1- n)))))
      (when (and (>= n 2) (<= n 256) (= n (ash 1 k)))
        (dotimes (i n)
          (unless (integerp (aref table i)) (return-from gf2-affine-table-info nil)))
        (let ((base (aref table 0))
              (basis (make-array k :initial-element 0)))
          (dotimes (j k)
            (setf (svref basis j) (logxor (aref table (ash 1 j)) base)))
          (dotimes (i n)
            (let ((exp base))
              (dotimes (j k)
                (when (logbitp j i) (setq exp (logxor exp (svref basis j)))))
              (unless (= (aref table i) exp)
                (return-from gf2-affine-table-info nil))))
          (let ((max-bits (integer-length base)))
            (dotimes (j k)
              (setq max-bits (max max-bits (integer-length (svref basis j)))))
            (values k base basis max-bits))))))

  (defun table-inverse-p (t1 t2)
    "T iff 2^k-entry integer tables T1 and T2 satisfy T2[T1[i]] = i for all i."
    (let ((n (length t1)))
      (and (= n (length t2))
           (>= n 2)
           (<= n 256)
           (= n (logand n (- n)))
           (dotimes (i n t)
             (let ((y (aref t1 i)))
               (unless (and (integerp y) (<= 0 y (1- n)) (eql (aref t2 y) i))
                 (return nil)))))))

  (defun blast-table (table iv need form)
    "TABLE's entry at the index vector IV: a mux tree on IV's low bits, the entries past the table's end 0;
     an index that may pass 2^k (k the bits that span the table) is not proved"
    (let* ((n (length table)) (k (max 1 (integer-length (1- n)))))
      (loop for i from k below (length iv)
            unless (eql (bv-bit iv i) 0) do (unprovable "a table index that may pass the table" form))
      (when (and *prove-table-outputs* (= n (ash 1 k)) (<= n 256))
        (let* ((key (loop for b below k collect (bv-bit iv b)))
               (hit (gethash key *prove-table-outputs*)))
          (when (and hit (table-inverse-p (car hit) table))
            (let ((in-bv (cdr hit)))
              (return-from blast-table (if need (bv-low in-bv (min k need)) (bv-low in-bv k)))))))
      (multiple-value-bind (ak base basis max-bits) (gf2-affine-table-info table)
        (if ak
            (let ((w (bv-width (1+ max-bits) need)))
              (bv-make w (lambda (p)
                           (let ((lit (if (logbitp p base) 1 0)))
                             (dotimes (j ak lit)
                               (when (logbitp p (svref basis j))
                                 (setq lit (lit-aig-xor lit (bv-bit iv j)))))))))
            (labels ((tree (lo bit)
                       ;; entries LO .. LO + 2^(bit+1) - 1, selected by the index's bits BIT .. 0
                       (if (< bit 0)
                           (bv-const (if (< lo n) (aref table lo) 0))
                           (let ((half (ash 1 bit)))
                             (if (>= (+ lo half) n)
                                 (if (>= lo n) (bv-const 0)
                                     (bv-mux (bv-bit iv bit) (bv-const 0) (tree lo (1- bit)) need))
                                 (bv-mux (bv-bit iv bit) (tree (+ lo half) (1- bit)) (tree lo (1- bit)) need))))))
              (let ((res (tree 0 (1- k))))
                (when (and *prove-table-outputs* (= n (ash 1 k)) (<= n 256)
                           (or (null need) (>= need k)))
                  (let ((out-k (loop for b below k collect (bv-bit res b))))
                    (setf (gethash out-k *prove-table-outputs*) (cons table iv))))
                res))))))

  (defun bv-eq (a b)
    "the literal a = b: 0, and no node for the bits above, from the first bit in which they cannot agree"
    (loop with r = 1 for i below (max (length a) (length b)) until (eql r 0)
          do (setq r (aig-and r (logxor 1 (aig-xor (bv-bit a i) (bv-bit b i)))))
          finally (return r)))

  (defun bv-lt (a b)
    "the literal a < b (signed, exact vectors)"
    (bv-bit (bv-sub a b nil) (max (length a) (length b))))

  (defun bv-zerop (a)
    (let ((r 1))
      (dotimes (i (length a) r) (setq r (aig-and r (logxor 1 (svref a i)))))))

  (defun bv-shl-const (v k need)
    (if (and need (>= k need))
        (bv-const 0)
        (let ((res (bv-make (bv-width (+ (length v) k) need)
                            (lambda (i) (if (< i k) 0 (bv-bit v (- i k)))))))
          (when (and *prove-bv-slices* (gethash v *prove-bv-sums*))
            (let ((s (car (gethash v *prove-bv-sums*))))
              (when (and (integerp s) (or (null need) (<= (+ k s) need)))
                (push (list k s v) (gethash res *prove-bv-slices*)))))
          ;; V's own slices of sums, K bits up (a lane of sums moved with its register)
          (when *prove-bv-slices*
            (dolist (e (gethash v *prove-bv-slices*))
              (when (or (null need) (<= (+ k (first e) (second e)) need))
                (push (list (+ k (first e)) (second e) (third e)) (gethash res *prove-bv-slices*)))))
          res)))

  (defun bv-shr-const (v k)
    (if (= k 0)
        v
        (let ((res (bv-make (max 1 (- (length v) k)) (lambda (i) (bv-bit v (+ i k))))))
          ;; V's slices of sums at or above bit K, K bits down: a sum that a shift of its register down
          ;; (a byte shift, x86's PSRLDQ or PALIGNR) brings to a lower lane stays a sum there, so that a
          ;; tree of lane maps flattens to the summands of its lanes as a chain of them does
          (when *prove-bv-slices*
            (dolist (e (gethash v *prove-bv-slices*))
              (when (>= (first e) k)
                (push (list (- (first e) k) (second e) (third e)) (gethash res *prove-bv-slices*)))))
          res)))

  (defvar *prove-count-budget* 1000
    "conflicts each question of BV-COUNT-BOUND may take (one per high bit of a count)")

  (defun bv-count-bound (c used)
    "C, an unsigned shift count (sign 0) of more than 8 bits, without its high bits that are 0 wherever
     the question's assumption (*PROVE-PRE*) holds and the shift's result is used (the literal USED): each
     such bit, from the top, is 0 there by a SAT question that is UNSAT, so the count has the bits of its
     values, not of its vector. A value of a few field bits (DecodeBitMasks' element size, (ash 1 len),
     a vector of 65 bits whose values are 2 to 64) is shifted by it in an exact context. A bit the solver
     does not decide within *PROVE-COUNT-BUDGET* conflicts is kept"
    (let* ((c (bv-trim c)) (n (1- (length c))) (where (aig-and *prove-pre* used)))
      (if (or (<= n 8) *prove-run*)
          c
          (progn
            (loop while (and (> n 0)
                             (let ((b (svref c (1- n))))
                               (or (eql b 0) (eq (aig-sat (aig-and where b) *prove-count-budget*) :unsat))))
                  do (decf n))
            (bv-make (1+ n) (lambda (i) (if (< i n) (svref c i) 0)))))))

  (defun bv-shl-var (v c need &optional (used 1))
    "V shifted left by the unsigned value C (an exact vector, sign 0); in an exact context (NEED nil) the
     count bounded first (BV-COUNT-BOUND: USED the literal where the result is used), past 8 bits not proved"
    (when (and (null need) (> (1- (length c)) 8))
      (setq c (bv-count-bound c used)))
    (when (and (null need) (> (1- (length c)) 8))
      (throw 'unprovable '(:unsupported "a left shift by a count of more than 8 bits, in an exact context")))
    (let* ((cbits (1- (length c)))
           (w (or need (+ (length v) (1- (ash 1 cbits)))))
           (x (bv-make w (lambda (i) (bv-bit v i))))
           (big 0))
      (dotimes (j cbits)
        (if (< (ash 1 j) w)
            (let ((s (svref c j)) (k (ash 1 j)) (y x))
              (setq x (bv-make w (lambda (i) (aig-mux s (if (< i k) 0 (svref y (- i k))) (svref y i))))))
            (setq big (aig-or big (svref c j)))))
      (bv-make w (lambda (i) (aig-and (logxor big 1) (svref x i))))))

  (defun bv-shr-var (v c)
    "V shifted right (arithmetically) by the unsigned value C"
    (let* ((cbits (1- (length c))) (w (length v)) (x v) (big 0) (sign (svref v (1- w))))
      (dotimes (j cbits)
        (if (< (ash 1 j) w)
            (let ((s (svref c j)) (k (ash 1 j)) (y x))
              (setq x (bv-make w (lambda (i) (aig-mux s (bv-bit y (+ i k)) (svref y i))))))
            (setq big (aig-or big (svref c j)))))
      (bv-make w (lambda (i) (aig-mux big sign (svref x i))))))

  (defun bv-integer-length (v)
    "(integer-length v): the position after the highest bit unlike the sign"
    (let* ((n (length v)) (sign (svref v (1- n))) (r (bv-const 0)))
      (dotimes (i (1- n) r)
        (setq r (bv-mux (aig-xor (svref v i) sign) (bv-const (1+ i)) r nil)))))

  (defun bv-logcount (v)
    "(logcount v): the bits unlike the sign, summed by an adder chain"
    (let* ((n (length v)) (sign (svref v (1- n))) (r (bv-const 0)))
      (dotimes (i (1- n) r)
        (setq r (bv-add r (bv-unsigned (vector (aig-xor (svref v i) sign))) 0 nil)))))

  (defun lits-equal (a b)
    (and (= (length a) (length b))
         (dotimes (i (length a) t) (unless (eql (svref a i) (svref b i)) (return nil)))))

  ;; ---- blasting expressions ---------------------------------------------------

  (defvar *prove-fields* nil "alist: field symbol -> width (an unsigned input)")
  (defvar *prove-reg-width* 64 "the width of a guest register (:reg r)")
  (defvar *prove-slots* nil "alist: state slot name -> width ((:slot s) leaves, unsigned inputs)")
  (defvar *prove-inputs* nil "alist: leaf -> vector, made on first use")
  (defvar *prove-bytes* nil "((address-vector . byte-vector) ...): flat memory reads, for Ackermann's constraints")
  (defvar *prove-space-bytes* nil "((space . ((address-vector . byte-vector) ...)) ...): secondary memory space reads")
  (defvar *prove-budget* 200000 "conflicts before a question is :unknown")
  (defvar *prove-floats* nil "((op fmt rm) operand-vectors . result): the float applications, for FLOAT-ACKERMANN")
  (defvar *prove-exact* nil "the exact cases (fexact.lisp) the question's guest spelling used")
  (defvar *prove-node-memo* (make-hash-table :test 'equal) "plan node (id . need) -> its vector (PLAN-EXPR's %PLAN-NODE)")
  (defvar *prove-host* nil "t while the host's side is blasted: its float forms are the core primitive where their result is no NaN")
  (defvar *prove-undef-target* nil "host bit-vector target for guest (undefined w) refinement")
  (defvar *prove-undef-shift* 0 "bit offset of current guest subexpression in *PROVE-UNDEF-TARGET*")
  (defvar *prove-host-ieee-nan* nil
    "t: the host keeps IEEE 754's NaN rules (a SPIR-V host with a float
     environment, SignedZeroInfNanPreserve: PROVE-WRITES binds it from the
     host's :fenv). Its ordered comparison of a NaN is false, as the core's,
     and its arithmetic operation whose IEEE result is a NaN gives a NaN,
     any payload; with nil a host's NaN result is any value")
  (defvar *prove-float-facts* nil "literals: float results DOUBLE-FACTS shows finite are")
  (defvar *prove-fround-nans* nil "((fmt rm-code a-bits any) ...): deterministic host NaN outputs for BLAST-FROUND-INT")
  (defvar *prove-run* nil "t while a counterexample is run (RUN-COUNTEREXAMPLE): every input is its value there")
  (defvar *prove-pre* 1
    "AIG assumption active during PROVE-SAME so unreachable static branches
     contradicting ASSUME are skipped without blasting dead unsupported forms")
  (defvar *blast-path* 1
    "AIG path condition (*PROVE-PRE* conjoined with enclosing IF tests) used
     to prune unreachable (undefined-behavior) branches in guarded plans")
  (defvar *prove-run-inputs* nil "alist: leaf -> its value in the counterexample being run")
  (defvar *prove-run-bytes* nil "((space . ((address . byte) ...)) ...): the memory of the counterexample being run")
  (defvar *prove-run-fed* nil "the host float forms the run fed operands whose IEEE result is a NaN: ((form . operands) ...)")
  (defvar *prove-run-other* nil "t: a host float form fed such a value gives the complement of the primitive's (its result is any value)")

  (defun unprovable (why x)
    (throw 'unprovable (list :unsupported (format nil "~A: ~S" why x))))

  (defun leaf-input (key width)
    (if *prove-run*
        ;; a leaf the model never read (the run took another branch) is 0: any value is an input
        (bv-const (ldb (byte width 0) (or (cdr (assoc key *prove-run-inputs* :test #'equal)) 0)))
        (or (cdr (assoc key *prove-inputs* :test #'equal))
            (let ((v (bv-input width)))
              (push (cons key v) *prove-inputs*)
              v))))

  (defun prove-file (x)
    "the register file X ((:rf F ...) or (:flag F ...)) names, of *PROVE-ISA*"
    (unless *prove-isa* (unprovable "a register file with no ISA in scope (*PROVE-ISA*)" x))
    (let ((f (or (core::regs-file *prove-isa* (second x) nil)
                 (unprovable (format nil "a register file ~S does not declare" *prove-isa*) x))))
      ;; CANON reads a view as the bits of its files: one named here would be a second place for them
      (when (core::rf-view-p f)
        (unprovable "a view of other files' bits (DEFREGS :alias, :join), not read through CANON" x))
      f))

  (defun rf-input (x)
    "(:rf F n) or (:rf F): an input of F's width; its :zero-reads register 0"
    (let* ((f (prove-file x)) (w (core::rf-width f)) (n (third x)))
      (unless (integerp w) (unprovable "a register file whose width is a model's value" x))
      (cond ((and (cddr x) (not (core::rf-count f))) (unprovable "a number for a single register" x))
            ((and (null (cddr x)) (core::rf-count f)) (unprovable "a file's register without its number" x)))
      (let ((v (leaf-input (if (cddr x) (list :rf (core::rf-name f) n) (list :rf (core::rf-name f))) w))
            (z (core::rf-zero-reads f)))
        (if z
            (bv-mux (bv-eq (blast n nil nil) (bv-const z)) (bv-const 0) v nil)
            v))))

  (defun flag-bits (x)
    "(:flag F f [i]) as the bits of its register: (ldb (byte width pos) (:rf F))"
    (let* ((f (prove-file x))
           (field (prove-field f (third x) x)))
      (when (core::rf-count f) (unprovable "a field of a file of several registers" x))
      `(ldb (byte ,(third field) ,(core::field-pos field (fourth x))) (:rf ,(second x)))))

  (defun prove-field (f name x)
    "field NAME of register file F, (name lsb width count stride); X names it"
    (or (find name (core::rf-fields f) :key #'first :test #'core::same-name-p)
        (unprovable "a field its register does not declare" x)))

  (defun const-int (x env)
    "X as a constant integer when it is one (a number or a constant
     expression without leaves), else nil"
    (cond ((integerp x) x)
          ((and (consp x) (member (car x) '(+ - * ash)) (null env))
           (let ((args (mapcar (lambda (a) (const-int a nil)) (cdr x))))
             (and (every #'integerp args) (apply (symbol-function (car x)) args))))
          (t nil)))

  (defun field-const (x env)
    "a field's size or place X as a constant integer: a constant expression,
     or a value whose vector is constant (a tile's operand bound in ENV to a
     constant, as OpBitFieldInsert's count 1), else nil"
    (or (const-int x nil)
        (and (or (symbolp x) (consp x))
             ;; a value the prover cannot blast is no constant here: the caller says why
             (let ((v (catch 'unprovable (blast x env nil))))
               (and (vectorp v) (bv-constant v))))))

  (defun mem-byte (addr &optional (space :flat))
    "the byte at ADDR in memory SPACE (:flat, :wide, or an integer bit-width):
     fresh inputs per address"
    (when *prove-run*
      (let ((a (bv-constant addr)))
        (unless a (throw 'prove-run "an address that is no constant"))
        ;; a byte the model never read is 0
        (return-from mem-byte
          (bv-const (or (cdr (assoc a (cdr (assoc space *prove-run-bytes* :test #'equal)))) 0)))))
    (if (eq space :flat)
        (let ((hit (find-if (lambda (b) (lits-equal (car b) addr)) *prove-bytes*)))
          (if hit
              (cdr hit)
              (let ((v (bv-input 8)))
                (push (cons addr v) *prove-bytes*)
                v)))
        (let* ((cell (or (assoc space *prove-space-bytes* :test #'equal)
                         (car (push (list space) *prove-space-bytes*))))
               (hit (find-if (lambda (b) (lits-equal (car b) addr)) (cdr cell))))
          (if hit
              (cdr hit)
              (let ((v (bv-input 8)))
                (push (cons addr v) (cdr cell))
                v)))))

  (defun byte-address (a j &optional (addr-bits 32))
    "the address of byte J of an access at A: (wrap ADDR-BITS (+ a j))"
    (bv-low (bv-add a (bv-const j) 0 (1+ addr-bits)) addr-bits))

  (defun space-address (a)
    "a byte address of a declared space of 2^bits bytes, as the 64 bits the
     host's addresses of it have"
    (bv-low a 64))

  (defun mem-value (n addr big-endian &key (addr-bits 32) (space :flat))
    "the N-bit value at ADDR in memory SPACE: byte J at ADDR + J wrapped to
     ADDR-BITS. In a space of 2^bits bytes (SPACE an integer) the guest's
     accesses wrap there (ADDR-BITS its bits) and the host's do not (ADDR-BITS
     64): a host access is the guest's only where it provably stays inside"
    (let* ((k (floor n 8)) (v (make-array (1+ n) :initial-element 0)))
      (dotimes (j k v)
        (let ((b (mem-byte (if (integerp space)
                               (space-address (byte-address addr j addr-bits))
                               (byte-address addr j addr-bits))
                           space))
              (pos (if big-endian (- k 1 j) j)))
          (dotimes (i 8) (setf (svref v (+ (* 8 pos) i)) (bv-bit b i)))))))

  (defun word-array-width (sym)
    "N when SYM is a global array of N-bit words (8, 16, 32 or 64), else nil"
    (and (symbolp sym) (boundp sym)
         (or (guest-word-array-width sym)
             #-ctil
             (let ((a (symbol-value sym)))
               (cond ((typep a '(simple-array (unsigned-byte 8) (*))) 8)
                     ((typep a '(simple-array (unsigned-byte 16) (*))) 16)
                     ((typep a '(simple-array (unsigned-byte 32) (*))) 32)
                     ((typep a '(simple-array (unsigned-byte 64) (*))) 64)
                     (t nil))))))

  (defun blast (x env need)
    "the vector of integer expression X; only its low NEED bits (all when
     nil) are wanted. ENV: alist symbol -> vector (LET variables)"
    (cond
      ((integerp x) (bv-const x))
      ((symbolp x)
       (let ((b (assoc x env)))
         ;; a variable left for its first reader (BLAST-BINDINGS) is blasted now
         (cond (b (if (functionp (cdr b)) (setf (cdr b) (funcall (cdr b))) (cdr b)))
               ((assoc x *prove-fields*) (leaf-input x (cdr (assoc x *prove-fields*))))
               ((and (constantp x) (boundp x) (integerp (symbol-value x))) (bv-const (symbol-value x)))
               (t (unprovable "a free variable" x)))))
      ((atom x) (unprovable "not an integer" x))
      ;; a quoted integer (CASE's keys) is the integer
      ((and (eq (car x) 'quote) (integerp (second x))) (bv-const (second x)))
      ((eq (car x) :reg) (leaf-input x *prove-reg-width*))
      ((eq (car x) :fpr) (rf-input (list :rf :fpr (second x))))
      ((eq (car x) :rf) (rf-input x))
      ((eq (car x) :flag) (blast (flag-bits x) env need))
      ((eq (car x) :slot)
       (let ((w (cdr (assoc (second x) *prove-slots*))))
         (unless w (unprovable "a state slot of unknown width" x))
         (leaf-input x w)))
      ((eq (car x) :call-result)
       (unless (and (integerp (third x)) (<= 1 (third x) 64))
         (unprovable "a call result of unknown width" x))
       (leaf-input x (third x)))
      ((eq (car x) :abs-common-u)
       (leaf-input x (third x)))
      ((eq (car x) :abs-common-s)
       (or (cdr (assoc x *prove-inputs* :test #'equal))
           (let ((v (bv-make (third x) (lambda (i) (declare (ignore i)) (aig-input)))))
             (push (cons x v) *prove-inputs*)
             v)))
      ((not (symbolp (car x))) (unprovable "not a form" x))
      (t (flet ((new () (let ((read (single-read-spelling x))) (if read (blast read env need) (blast-form x env need)))))
           (if (or env *prove-undef-target*) (new) (blast-once x (list need *prove-host*) #'new))))))

  (defun blast-once (x key new)
    "NEW's vector or literal of closed form X, a shared form's once and not once for each way to it (KEPT-ON-PATH)"
    (core::kept-on-path (or (gethash :forms *prove-node-memo*) (setf (gethash :forms *prove-node-memo*) (make-hash-table :test 'eq)))
                        x key *blast-path* new))

  (defun single-read-spelling (x)
    "X, a reader of single precision of a quotient toward zero, as the reader
     of the quotient to nearest even (fexact.lisp's FEXACT-SINGLE-READ: the
     quotient with no LET's variable, so it is blasted where the reader
     stands), the case noted in *PROVE-EXACT*; nil for anything else, and in
     a counterexample's run, which takes the guest as its description writes it"
    (unless (or *prove-run* *prove-no-single-read*)
      (let ((read (fexact-single-read x)))
        (when read (pushnew *fexact-single-read-case* *prove-exact* :test #'string=))
        read)))

  (defun blast-args (args env need)
    (mapcar (lambda (a) (blast a env need)) args))

  (defun bv-norm-sum-term (v need)
    (let ((tv (bv-trim v)))
      (if (and need (> (length tv) need))
          (bv-trim (bv-sext tv need))
          tv)))

  (defun bv-record-slice-if-valid (parent p s src)
    (when (and *prove-bv-slices* (gethash src *prove-bv-sums*)
               (dotimes (i s t)
                 (unless (eql (bv-bit parent (+ p i)) (bv-bit src i))
                   (return nil))))
      (push (list p s src) (gethash parent *prove-bv-slices*))))

  (defun blast-form (x env need)
    (let* ((op (car x)) (name (head-name x)) (args (cdr x))
           (*prove-undef-target* (and *prove-undef-target* (undef-transparent-op-p op name) *prove-undef-target*)))
      (cond
        ((eq op 'core:host-tsc) (leaf-input '(core:host-tsc) 64))
        ((eq op '+)
         (if *prove-bv-sums*
             (let ((terms nil))
               (dolist (a (flatten-args '+ args))
                 (let* ((v (blast a env need))
                        (s (gethash v *prove-bv-sums*)))
                   (if (and s (or (null (car s)) (and need (<= need (car s)))))
                       (dolist (t1 (cdr s)) (push (bv-norm-sum-term t1 need) terms))
                       (let ((tv (bv-norm-sum-term v need)))
                         (unless (equalp tv #(0)) (push tv terms))))))
               (let ((vs (sort terms #'bv-before)))
                 (if vs
                     (let ((r (car vs)))
                       (dolist (v (cdr vs)) (setq r (bv-add r v 0 need)))
                       (setf (gethash r *prove-bv-sums*) (cons need vs))
                       r)
                     (bv-const 0))))
             (let ((vs (sort (mapcar #'bv-trim (blast-args (flatten-args '+ args) env need)) #'bv-before)))
               (if vs
                   (let ((r (car vs))) (dolist (v (cdr vs) r) (setq r (bv-add r v 0 need))))
                   (bv-const 0)))))
        ((eq op '-)
         (let ((vs (blast-args args env need)))
           (if (null (cdr vs))
               (bv-neg (car vs) need)
               (let ((r (car vs))) (dolist (v (cdr vs) r) (setq r (bv-sub r v need)))))))
        ((eq op '*)
         (bv-product (blast-args (flatten-args '* args) env need) need))
        ((eq op '1+) (bv-add (blast (car args) env need) (bv-const 1) 0 need))
        ((eq op '1-) (bv-sub (blast (car args) env need) (bv-const 1) need))
        ((member op '(logand logior logxor))
         (let* ((fn (cond ((eq op 'logand) #'aig-and) ((eq op 'logior) #'aig-or) (t #'lit-aig-xor)))
                (vs (blast-args args env need))
                (r (bv-const (if (eq op 'logand) -1 0))))
           (dolist (v vs) (setq r (bv-logic fn r v need)))
           (when (and *prove-bv-slices* (eq op 'logior))
             (dolist (v vs)
               (dolist (e (gethash v *prove-bv-slices*))
                 (bv-record-slice-if-valid r (first e) (second e) (third e)))
               (let ((sum (gethash v *prove-bv-sums*)))
                 (when (and sum (integerp (car sum)))
                   (bv-record-slice-if-valid r 0 (car sum) v)))))
           r))
        ((eq op 'lognot) (bv-not (blast (car args) env need)))
        ((member op '(logandc1 logandc2 logorc1 logorc2 lognand lognor logeqv))
         (let ((a (blast (first args) env need)) (b (blast (second args) env need)))
           (case op
             (logandc1 (bv-logic #'aig-and (bv-not a) b need))
             (logandc2 (bv-logic #'aig-and a (bv-not b) need))
             (logorc1 (bv-logic #'aig-or (bv-not a) b need))
             (logorc2 (bv-logic #'aig-or a (bv-not b) need))
             (lognand (bv-not (bv-logic #'aig-and a b need)))
             (lognor (bv-not (bv-logic #'aig-or a b need)))
             (t (bv-not (bv-logic #'lit-aig-xor a b need))))))
        ((eq op 'ash) (blast-ash (first args) (second args) env need))
        ((eq op 'ldb)
         (let ((spec (first args)))
           (unless (and (consp spec) (eq (car spec) 'byte))
             (unprovable "a byte specifier" spec))
           (let* ((s (field-const (second spec) env)) (p (field-const (third spec) env))
                  (*prove-undef-target* (and s (eql p 0) *prove-undef-target*)))
             (if s
                 (if p
                     (let* ((vx (blast (second args) env (+ s p)))
                            (res (bv-low (bv-shr-const vx p) s)))
                       (when *prove-bv-slices*
                         ;; a slice at P of S bits or more: these S bits are the sum's low ones
                         (let ((hit (find-if (lambda (e) (and (= (first e) p) (>= (second e) s)))
                                             (gethash vx *prove-bv-slices*))))
                           (when hit
                             (let ((sum (gethash (third hit) *prove-bv-sums*)))
                               (when (and sum (or (null (car sum)) (>= (car sum) s)))
                                 (setf (gethash res *prove-bv-sums*) (cons s (cdr sum))))))))
                       res)
                     (bv-low (blast-ash (second args) `(- ,(third spec)) env s) s))
                 (let* ((shifted (if p
                                     (bv-shr-const (blast (second args) env (and need (+ need p))) p)
                                     (blast-ash (second args) `(- ,(third spec)) env need)))
                        (w (or need
                               (and (eql (svref shifted (1- (length shifted))) 0)
                                    (max 0 (1- (length shifted)))))))
                   (unless w (unprovable "a variable field size" spec))
                   (let ((sv (blast (second spec) env nil)))
                     (bv-make (1+ w)
                              (lambda (i)
                                (if (< i w)
                                    (aig-and (bv-lt (bv-const i) sv) (bv-bit shifted i))
                                    0)))))))))
        ((eq op 'dpb)
         (let ((spec (second args)))
           (unless (and (consp spec) (eq (car spec) 'byte))
             (unprovable "a byte specifier" spec))
           (let* ((s (field-const (second spec) env))
                  (p (field-const (third spec) env))
                  (*prove-undef-target* (and s p *prove-undef-target*)))
             (cond
               ((and s p)
                (let* ((v (let ((*prove-undef-shift* (+ *prove-undef-shift* p))) (blast (first args) env s)))
                       (old (blast (third args) env need))
                       (res (bv-make (bv-width (max (length old) (+ s p 1)) need)
                                     (lambda (i) (if (and (>= i p) (< i (+ s p))) (bv-bit v (- i p)) (bv-bit old i))))))
                  (when *prove-bv-slices*
                    (dolist (e (gethash old *prove-bv-slices*))
                      (when (or (<= (+ (first e) (second e)) p) (>= (first e) (+ p s)))
                        (bv-record-slice-if-valid res (first e) (second e) (third e))))
                    ;; V's own slices of sums, at P up (a register of sums deposited whole: x86's
                    ;; PALIGNR writes its shifted pair so)
                    (dolist (e (gethash v *prove-bv-slices*))
                      (when (<= (+ (first e) (second e)) s)
                        (bv-record-slice-if-valid res (+ p (first e)) (second e) (third e))))
                    (bv-record-slice-if-valid res p s v))
                  res))
               (s
                ;; at a variable place: mask, shift and or
                (let ((m (1- (ash 1 s))))
                  (blast `(logior (logand ,(third args) (lognot (ash ,m ,(third spec))))
                                  (ash (logand ,(first args) ,m) ,(third spec)))
                         env need)))
               (need
                (let ((pv (unless p (blast (third spec) env nil))))
                  (unless (or p (eql (svref pv (1- (length pv))) 0))
                    (unprovable "a field place that may be negative" spec))
                  (let* ((sv (blast (second spec) env nil))
                         (mask0 (bv-make (1+ need) (lambda (i) (if (< i need) (bv-lt (bv-const i) sv) 0))))
                         (vlow (bv-logic #'aig-and (blast (first args) env need) mask0 need))
                         (old (blast (third args) env need))
                         (smask (if p (bv-shl-const mask0 p need) (bv-shl-var mask0 pv need)))
                         (svval (if p (bv-shl-const vlow p need) (bv-shl-var vlow pv need))))
                    (bv-logic #'aig-or (bv-logic #'aig-and old (bv-not smask) need) svval need))))
               (t (unprovable "a variable field size" spec))))))
        ;; a choice of the greater or the lesser of what it compares is MAX or MIN (a host's PMAXUB lane,
        ;; (if (> a b) a b)), blasted as they are (BV-MINMAX), so that its spelling is not the proof's work
        ((and (eq op 'if) (if-minmax-op (first args) (second args) (third args)))
         (bv-minmax (if-minmax-op (first args) (second args) (third args))
                    (blast (second (first args)) env nil) (blast (third (first args)) env nil) need))
        ;; ... and of two w-bit values compared signed, (if (> (sext w a) (sext w b)) a b) (PMAXSB's lane): the
        ;; low w bits of the MAX or MIN of the two, where A and B are of w bits
        ((and (eq op 'if) (if-minmax-signed (first args) (second args) (third args))
              (let ((w (second (second (first args)))))
                (flet ((fits (x) (let ((v (bv-trim (blast x env nil))))
                                   (and (<= (length v) (1+ w)) (eql (svref v (1- (length v))) 0)))))
                  (and (fits (second args)) (fits (third args))))))
         (let ((w (second (second (first args)))))
           (bv-low (bv-minmax (if-minmax-signed (first args) (second args) (third args))
                              (blast (second (first args)) env nil) (blast (third (first args)) env nil) nil)
                   w)))
        ((eq op 'if)
         (let ((c (blast-bool (first args) env)))
           (flet ((dead-p (arm lit)
                    (and (or (undef-form-p arm) (and (consp arm) (eq (car arm) 'error))
                             (and (null env) (fboundp 'static-p) (static-p (first args))))
                         (setq core::*path-asked* (or core::*path-asked* :path))
                         (or (undef-form-p arm) (and (consp arm) (eq (car arm) 'error)) (not (eql *blast-path* 1)))
                         (eq (aig-sat (aig-and *blast-path* lit) 10000) :unsat)))
                  (arm (x lit) (let ((*blast-path* (aig-and *blast-path* lit))) (blast (or x 0) env need))))
             (cond ((eql c 1) (blast (second args) env need))
                   ((or (eql c 0) (dead-p (second args) c)) (blast (or (third args) 0) env need))
                   ((dead-p (third args) (logxor 1 c)) (blast (second args) env need))
                   (t (bv-mux c (arm (second args) c) (arm (third args) (logxor 1 c)) need))))))
        ((member op '(let let*))
         (multiple-value-bind (new names) (blast-bindings op (first args) env)
           (let ((*fexact-bindings* names)) (blast-body (cdr args) new need))))
        ;; a read of a constant table (a literal vector, or a special whose value is a vector of integers, as
        ;; the build solved it: src/lib/hidpath.lisp's composed tables): a mux tree over the index's bits
        ((and (eq op 'aref) (= (length args) 2) (table-constant (first args)))
         (blast-table (table-constant (first args)) (blast (second args) env nil) need x))
        ((and (member op '(fadd fsub fmul fdiv ffma fsqrt fneg fabs fcopysign fsign fquiet fdefault-nan fcanon
                           flt fle feq funord fcmp-signals fmin fmax fminnum fmaxnum fround-int int-to-f fcvt-to-int
                           fdaz fftz finfinity))
              (keywordp (first args)))
         (blast-float x env))
        ((and (eq op 'fcvt) (keywordp (first args)) (keywordp (second args)))
         (blast-fcvt x env))
        ;; exact IEEE flags for conversions, comparisons, and min/max (BLAST-CONVERSION-FLAGS)
        ((and (eq op 'fflags)
              (member (first args) '(fcvt-to-int int-to-f fcvt feq flt fle funord fmin fmax fminnum fmaxnum))
              (blast-conversion-flags x env)))
        ;; an operation's flags word: a function of its operands, tininess deciding underflow alone (fpflags.lisp)
        ((and (eq op 'fflags) (fboundp 'fflags-parts) (fflags-parts x))
         (blast-fflags x env))
        ;; FSAT of singles: the comparisons that define it (tile.lisp's FLOAT-BODY)
        ((and (eq op 'fsat) (fboundp 'float-body) (float-body x))
         (blast (float-body x) env need))
        ;; a plan node: closed, the same vector wherever the plan uses it at width NEED
        ((and (eq op '%plan-node) (null env))
         (if (mentions-p (second args) '(undefined undefined-behavior))
             (blast (second args) nil need)
             (let ((key (cons (first args) need)))
               (or (gethash key *prove-node-memo*)
                   (setf (gethash key *prove-node-memo*)
                         (let ((*blast-path* *prove-pre*))
                           (blast (second args) nil need)))))))
        ((eq op 'progn) (blast-body args env need))
        ((eq op 'the) (blast (second args) env need))
        ((eq op 'integer-length) (bv-integer-length (blast (car args) env nil)))
        ((eq op 'logcount) (bv-logcount (blast (car args) env nil)))
        ;; For low bits use the definition of REM. Share the quotient and
        ;; product gates with arithmetic on the same operands. The quotient
        ;; needs both full inputs. Only the product may discard high bits.
        ((and (eq op 'rem) need (not (cdr *prove-div-abstract*)))
         (let* ((a (blast (first args) env nil)) (b (blast (second args) env nil))
                (q (bv-divrem a b 'truncate))
                (prod (bv-product (list q b) need)))
           (bv-mux (bv-zerop b) (bv-const 0) (bv-sub a prod need) need)))
        ((member op '(mod floor truncate rem))
         (let ((m (const-int (second args) nil)))
           (if (and m (> m 0) (= (logcount m) 1) (member op '(mod floor)))
               (let ((k (1- (integer-length m))))
                 (if (eq op 'mod)
                     (bv-low (blast (first args) env k) k)
                     (bv-shr-const (blast (first args) env nil) k)))
               (bv-divrem (blast (first args) env nil) (blast (second args) env nil) op))))
        ((member op '(min max))
         (bv-minmax op (blast (first args) env nil) (blast (second args) env nil) need))
        ((eq op 'abs)
         (let ((a (blast (first args) env nil)))
           (bv-mux (svref a (1- (length a))) (bv-neg a nil) a need)))
        ((and (eq op 'clmul) (= (length args) 3))
         (let ((w (field-const (first args) env)))
           (unless (and w (> w 0) (<= w 128))
             (unprovable "a carryless multiply of unknown width" x))
           (let* ((va (blast (second args) env w))
                  (vb (blast (third args) env w))
                  (out-w (if need (min (* 2 w) need) (* 2 w)))
                  (acc (make-array out-w :initial-element 0)))
             (dotimes (j (min w out-w))
               (let ((bj (bv-bit vb j)))
                 (unless (eql bj 0)
                   (dotimes (i (min w (- out-w j)))
                     (let* ((ai (bv-bit va i))
                            (term (cond ((eql ai 0) 0)
                                        ((eql bj 1) ai)
                                        ((eql ai 1) bj)
                                        (t (aig-and ai bj)))))
                       (unless (eql term 0)
                         (setf (svref acc (+ i j)) (lit-aig-xor (svref acc (+ i j)) term))))))))
             (if need (bv-make out-w (lambda (k) (svref acc k))) (bv-unsigned acc)))))
        ((and (eq op 'crc32-le) (= (length args) 4))
         (let ((bits (field-const (third args) env)))
           (unless (and bits (>= bits 0) (<= bits 256))
             (unprovable "a CRC step count that is not constant" x))
           (let* ((vc (blast (first args) env 32))
                  (vv (blast (second args) env (max 1 bits)))
                  (vp (blast (fourth args) env 32))
                  (c (make-array 32 :initial-element 0)))
             (dotimes (i 32) (setf (svref c i) (bv-bit vc i)))
             (dotimes (k bits)
               (let ((fb (lit-aig-xor (svref c 0) (bv-bit vv k))))
                 (dotimes (i 31)
                   (let ((shifted (svref c (1+ i)))
                         (pbit (bv-bit vp i)))
                     (setf (svref c i)
                           (cond ((eql pbit 0) shifted)
                                 ((eql pbit 1) (lit-aig-xor shifted fb))
                                 (t (lit-aig-xor shifted (aig-and fb pbit)))))))
                 (let ((p31 (bv-bit vp 31)))
                   (setf (svref c 31)
                         (cond ((eql p31 0) 0)
                               ((eql p31 1) fb)
                               (t (aig-and fb p31)))))))
             (let ((res (bv-unsigned c)))
               (if need (bv-low res need) res)))))
        ;; a word of a guest's global array of N-bit words (SM53's constant banks): a space of its own,
        ;; named by the array, that the front infers from the array's type (Maty's answer 2 to PR 9b, no
        ;; declaration); word I is the N bits at byte I * N / 8 of that space
        ((and (eq op 'aref) (= (length args) 2) (word-array-width (first args)))
         (let ((n (word-array-width (first args))))
           (mem-value n (bv-low (blast `(* ,(second args) ,(floor n 8)) env 32) 32) nil :space (first args))))
        ;; memory: a function from addresses to bytes (flat, wide, or declared local space)
        ((and name (or (string= name "MEM-READ") (string= name "LE-MEM")))
         (let ((n (const-int (first args) nil)))
           (unless n (unprovable "a variable access width" x))
           (mem-value n (bv-low (blast (second args) env 32) 32)
                      (and (string= name "MEM-READ") (not (member (third args) '(:le :little)))))))
        ((and name (string= name "WORD-MEM"))
         (let ((w (const-int (first args) nil))
               (k (const-int (second args) nil))
               (be (member (third args) '(:be :big))))
           (unless (and w k (> k 0) (<= (* 8 k) w))
             (unprovable "a variable word-memory shape" x))
           (let* ((wa (bv-low (blast (fourth args) env 32) 32))
                  (base (if (= (logand k (1- k)) 0)
                            (bv-low (bv-shl-const wa (1- (integer-length k)) 32) 32)
                            (bv-low (bv-mul wa (bv-const k) 32) 32)))
                  (lo (mem-value (* 8 k) base be))
                  (v (make-array (1+ w) :initial-element 0)))
             (dotimes (i (* 8 k)) (setf (svref v i) (bv-bit lo i)))
             ;; upper padding bits above 8*K are symbolic so no plan may assume they are zero
             (when (> w (* 8 k))
               (let* ((pbits (- w (* 8 k)))
                      (pbytes (ceiling pbits 8))
                      (pad (mem-value (* 8 pbytes) base nil :space :word-pad)))
                 (dotimes (i pbits) (setf (svref v (+ (* 8 k) i)) (bv-bit pad i)))))
             v)))
        ((and name (string= name "WMEM-READ"))
         (let ((n (const-int (first args) nil)))
           (unless n (unprovable "a variable access width" x))
           (mem-value n (bv-low (blast (second args) env 64) 64)
                      (member (third args) '(:be :big))
                      :addr-bits 64 :space :wide)))
        ((and name (string= name "SMEM-READ") (const-int (first args) nil))
         (let ((n (const-int (first args) nil)) (bits (const-int (third args) nil)))
           (unless (and n bits) (unprovable "a variable access width or space" x))
           (mem-value n (bv-low (blast (second args) env bits) bits)
                      (member (fourth args) '(:be :big))
                      :addr-bits bits :space bits)))
        ((and name (fboundp 'host-space-read-bits) (host-space-read-bits name))
         (let* ((hbits (host-space-read-bits name))
                (n (const-int (first args) nil))
                (sp (third args))
                (valid-sp (or (eq sp :wide) (integerp sp))))
           (unless (and n valid-sp) (unprovable "a variable access width or space" x))
           ;; the host's access is linear: [base + addr], no wrap at the space's end
           (mem-value n (bv-low (blast (second args) env hbits) hbits)
                      nil :addr-bits hbits :space sp)))
        ((and name (> (length name) 13) (string= (subseq name 0 13) "HOST-MEM-READ"))
         (mem-value (parse-integer (subseq name 13)) (bv-low (blast (first args) env 32) 32) t))
        ;; an undefined result is any W-bit value; on the guest side, match the host's bits (docs/norm.md, topic 6)
        ((and name (string= name "UNDEFINED"))
         (when *prove-run* (throw 'prove-run "an undefined value"))
         (setq core::*path-asked* :new)
         (let ((w (or (const-int (first args) nil) 64)))
           (if (and (not *prove-host*) *prove-undef-target*)
               (bv-low (if (> *prove-undef-shift* 0) (bv-shr-const *prove-undef-target* *prove-undef-shift*) *prove-undef-target*) w)
               (bv-input w))))
        ((and (macro-function op)
              (not (member name '("MEM-WRITE" "LE-STORE" "WORD-STORE" "WMEM-WRITE" "SMEM-WRITE") :test #'string=))
              (not (and (fboundp 'host-space-write-bits) (host-space-write-bits name))))
         (blast (if (eq op 'vmap) (lanes-one-by-one (second x) (third x) (cdddr x)) (macroexpand-1 x)) env need))
        (t (unprovable "an operation the prover does not know" op)))))

  (defun blast-bindings (op bindings env)
    "-> ENV with the variables of BINDINGS, an OP's (LET or LET*), and
     *FEXACT-BINDINGS* with what each names: its form and the names that form
     was written under (the ones outside a LET, the ones before it in a LET*),
     so a fact of a variable is the fact of its form where it stands. A
     quotient that readers of single precision read otherwise
     (FEXACT-RNE-QUOTIENT) is left for the first that reads it as it is: one
     no reader does is no part of the question, and the row names no exact
     case for it"
    (let ((new env) (names *fexact-bindings*) (*prove-undef-target* nil))
      (dolist (b bindings (values new names))
        (let* ((var (if (consp b) (car b) b)) (init (if (consp b) (second b) nil))
               (*fexact-bindings* (if (eq op 'let*) names *fexact-bindings*))
               (scope *fexact-bindings*) (inner (if (eq op 'let*) new env)))
          (push (cons var (if (and (not *prove-run*) (fexact-rne-quotient init))
                              (lambda () (let ((*fexact-bindings* scope)) (blast init inner nil)))
                              (blast init inner nil)))
                new)
          (push (list* var init *fexact-bindings*) names)))))

  (defun blast-body (forms env need)
    (let ((v (bv-const 0)))
      ;; a declaration says nothing of the value (VMAP's lane types)
      (dolist (f forms v)
        (unless (and (consp f) (eq (car f) 'declare)) (setq v (blast f env need))))))

  (defun field-immediate-count (c env cv)
    "CV, the vector of the shift count C, at the width of C's values where C is a field immediate of
     *PROVE-FIELDS* with no division (FIELD-IMMEDIATE-RANGE, tile.lisp) none of whose fields ENV binds
     (A64's DecodeBitMasks, (ash -1 (ash 1 len))): computed at each value of its fields, C takes no value
     past that width, so the bits of CV past it only repeat its sign, 0 when C is never negative. CV as it
     is otherwise"
    (let* ((*field-widths* *prove-fields*)
           (reads (field-immediate-reads c :divisions nil)))
      (if (or (not (consp c)) (not (listp reads)) (some (lambda (f) (assoc (car f) env)) reads))
          cv
          (multiple-value-bind (lo hi) (field-immediate-range c :divisions nil)
            (cond ((null lo) cv)
                  ((>= lo 0) (if (< (integer-length hi) (1- (length cv))) (bv-low cv (integer-length hi)) cv))
                  (t (let ((n (1+ (max (integer-length lo) (integer-length hi)))))
                       (if (< n (length cv)) (bv-make n (lambda (i) (bv-bit cv i))) cv))))))))

  (defun blast-ash (x c env need)
    ;; a count that is a constant once its operands are (a tile's immediate bound in ENV: x86's PSRLDQ
    ;; and PALIGNR shift by (* imm 8)) is shifted as a constant, which keeps the slices of sums it moves
    (let* ((k (or (const-int c nil)
                  (and c (or (consp c) (symbolp c))
                       (let ((f (field-const c env))) (and f (<= (abs f) 1024) f)))))
           (*prove-undef-target* (and k (>= k 0) *prove-undef-target*))
           (*prove-undef-shift* (if (and k (>= k 0)) (+ *prove-undef-shift* k) *prove-undef-shift*)))
      (cond ((and k (>= k 0)) (bv-shl-const (blast x env (and need (max 0 (- need k)))) k need))
            (k (bv-shr-const (blast x env (and need (+ need (- k)))) (- k)))
            (t
             ;; a count that is the negation of a value never negative (a host's shift down writes
             ;; (- (logand count 31))) shifts down only: no shift up to build, which an exact
             ;; context could not bound
             (let* ((down (and (consp c) (eq (car c) '-) (= (length c) 2) (blast (second c) env nil)))
                    (cv (if down (bv-neg down nil) (blast c env nil)))
                    ;; a count past 8 bits that is a field immediate: at the width of its values
                    (cv (if (and (not down) (> (length cv) 9)) (field-immediate-count c env cv) cv))
                    (sign (svref cv (1- (length cv)))))
               (cond ((and down (eql (svref down (1- (length down))) 0)) (bv-shr-var (blast x env nil) down))
                     ((eql sign 0) (bv-shl-var (blast x env need) cv need))
                     ((eql sign 1) (bv-shr-var (blast x env nil) (bv-neg cv nil)))
                     (t (let ((v (blast x env nil)))
                          (bv-mux sign (bv-shr-var v (bv-low (bv-neg cv nil) (length cv)))
                                  ;; used where the count is not negative
                                  (bv-shl-var v (bv-low cv (length cv)) need (logxor 1 sign))
                                  need)))))))))

  (defun blast-bool (x env &optional anew)
    "the literal of test X; a closed one's is kept (BLAST-ONCE) but for ANEW"
    (let ((*prove-undef-target* nil))
      (cond
      ((eq x t) 1)
      ((null x) 0)
      ((integerp x) 1)
      ((symbolp x)
       (unprovable "a variable as a test" x))
      ((atom x) (unprovable "a test" x))
      ((not (or env anew)) (blast-once x (list :test *prove-host*) (lambda () (blast-bool x nil t))))
      (t
       (let ((op (car x)) (args (cdr x)))
         (cond
           ((member op '(not null)) (logxor 1 (blast-bool (car args) env)))
           ((eq op 'and) (let ((r 1)) (dolist (a args r) (setq r (aig-and r (blast-bool a env))))))
           ((eq op 'or) (let ((r 0)) (dolist (a args r) (setq r (aig-or r (blast-bool a env))))))
           ((eq op 'if)
            (aig-mux (blast-bool (first args) env) (blast-bool (second args) env) (blast-bool (third args) env)))
           ;; a guest's flag made of others (an operation's and its narrowing's): of each; a plan's is a flag tile's
           ((and (member op '(= /=)) (not *prove-host*) (fp-flag-composed x)) (blast-bool (fp-flag-composed x) env))
           ;; invalid flag: exact bit-blasting by operand IEEE classes (zero sampling)
           ((and (member op '(= /=)) (fexact-flag-parts x) (eql (first (fexact-flag-parts x)) 1)
                 (let* ((parts (fexact-flag-parts x)) (fop (second parts))
                        (fmt (second fop)) (w (float-width fmt))
                        (at (fexact-mode-position fop)))
                   (and w (not (eq (car fop) 'fcvt))
                        (member (car fop) '(fadd fsub fmul fdiv fsqrt ffma fmin fmax fminnum fmaxnum feq flt fle funord))
                        (let* ((fargs (if at (nthcdr (1+ at) fop) (cddr fop)))
                               (ops (mapcar (lambda (a) (bv-low (blast a env w) w)) fargs))
                               (inv (fp-bv-invalid-flag (car fop) fmt ops)))
                          (when inv
                            (let ((lit (if (fourth parts) (logxor 1 inv) inv)))
                              (when (fboundp 'fflags-note-flag) (fflags-note-flag x lit env))
                              lit)))))))
           ;; an inexact, overflow or underflow flag: its operands' classes and its results (fexact.lisp; fcvt blasted
           ;; directly), tied to a flags word's flag of the same operation, and an underflow to its other spelling
           ;; once the plan is blasted (fpflags.lisp)
           ((and (member op '(= /=)) (not (and (fexact-flag-parts x) (eq (car (second (fexact-flag-parts x))) 'fcvt)))
                 (or (fexact-inexact-test x) (fexact-flag-test x)))
            (let* ((inexact (fexact-inexact-test x))
                   (spelled (if inexact (list inexact *fexact-inexact-case*) (fexact-flag-test x)))
                   (lit (progn (pushnew (second spelled) *prove-exact* :test #'string=)
                               (blast-bool (first spelled) env))))
              (when (fboundp 'fflags-note-flag) (fflags-note-flag x lit env))
              lit))
           ((member op '(= /= < > <= >=))
            (let ((vs (blast-args args env nil)) (r 1))
              (loop for (a b) on vs while b
                    do (setq r (aig-and r (case op
                                            (= (bv-eq a b))
                                            (/= (logxor 1 (bv-eq a b)))
                                            (< (bv-lt a b))
                                            (> (bv-lt b a))
                                            (<= (logxor 1 (bv-lt b a)))
                                            (t (logxor 1 (bv-lt a b)))))))
              (if (and (eq op '/=) (cddr vs)) (unprovable "/= of more than two" x) r)))
           ;; EQL of two integers (CASE's test) is =: the prover's values are integers, a
           ;; CASE key quoted
           ((and (eq op 'eql) (= (length args) 2))
            (flet ((key (a) (if (and (consp a) (eq (car a) 'quote) (integerp (second a))) (second a) a)))
              (let ((vs (blast-args (mapcar #'key args) env nil))) (bv-eq (first vs) (second vs)))))
           ((eq op 'zerop) (bv-zerop (blast (car args) env nil)))
           ((eq op 'plusp) (let ((v (blast (car args) env nil)))
                             (aig-and (logxor 1 (svref v (1- (length v)))) (logxor 1 (bv-zerop v)))))
           ((eq op 'minusp) (let ((v (blast (car args) env nil))) (svref v (1- (length v)))))
           ((eq op 'oddp) (bv-bit (blast (car args) env 1) 0))
           ((eq op 'evenp) (logxor 1 (bv-bit (blast (car args) env 1) 0)))
           ((eq op 'logbitp)
            (let ((i (const-int (first args) nil)))
              (if i
                  (bv-bit (blast (second args) env (1+ i)) i)
                  (bv-bit (blast-ash (second args) `(- ,(first args)) env 1) 0))))
           ((eq op 'logtest)
            (logxor 1 (bv-zerop (bv-logic #'aig-and (blast (first args) env nil) (blast (second args) env nil) nil))))
           ((member op '(let let*))
            (multiple-value-bind (new names) (blast-bindings op (first args) env)
              (let ((*fexact-bindings* names) (r 1)) (dolist (f (cdr args) r) (setq r (blast-bool f new))))))
           ((and (eq op 'fzero-p) (single-read-spelling x)) (blast-bool (single-read-spelling x) env))
           ((and (member op '(fzero-p fnan-p finf-p fsnan-p fsubnormal-p)) (float-width (first args)))
            (let* ((fmt (first args)) (v (blast (second args) env (float-width fmt))))
              (ecase op
                (fzero-p (fp-bv-fzero v fmt))
                (fnan-p (fp-bv-fnan v fmt))
                (finf-p (fp-bv-finf v fmt))
                (fsnan-p (fp-bv-fsnan v fmt))
                (fsubnormal-p (fp-bv-fsubnormal v fmt)))))
           ((eq op 'progn) (let ((r 1)) (dolist (f args r) (setq r (blast-bool f env)))))
           ((and (symbolp op) (macro-function op)) (blast-bool (macroexpand-1 x) env))
           (t (unprovable "a test the prover does not know" op))))))))

  ;; ---- stores: lists of (address . byte) ----------------------------------------

  (defun blast-store (x env)
    "-> the bytes a store expression writes, in address order ((addr . byte) ...),
     the memory space (:flat, :wide, or an integer bit-width), and the store's guard AIG literal (1: unconditional)"
    (when (member x '(:none nil))
      (return-from blast-store (values nil :none 0)))
    (let ((name (head-name x)))
      (cond
        ((null name) (unprovable "not a store" x))
        ;; a plan node marked shared (PLAN-EXPR): its store
        ((eq (car x) '%plan-node) (blast-store (third x) env))
        ;; stores one after another (a wide store as host words, frontwide.lisp): their bytes in order, one
        ;; space
        ((eq (car x) 'progn)
         (let ((bytes nil) (space nil) (guard 1))
           (dolist (s (cdr x) (values bytes space guard))
             (multiple-value-bind (b sp g) (blast-store s env)
               (when (and space (not (equal sp space))) (unprovable "stores to two spaces" x))
               (setq bytes (append bytes b) space sp guard (aig-and guard (or g 1)))))))
        ((member (car x) '(let let*))
         (multiple-value-bind (new names) (blast-bindings (car x) (second x) env)
           (let ((*fexact-bindings* names)) (blast-store (car (last (cddr x))) new))))
        ;; a choice of stores (static (:static test a b), or dynamic guarded store (if cond store :none))
        ((eq (car x) 'if)
         (let ((c (blast-bool (second x) env)))
           (flet ((dead-p (lit)
                    (and (not (eql *blast-path* 1)) (null env)
                         (eq (aig-sat (aig-and *blast-path* lit) 10000) :unsat))))
             (cond ((eql c 1) (blast-store (third x) env))
                   ((eql c 0) (blast-store (fourth x) env))
                   ((dead-p (logxor 1 c)) (blast-store (third x) env))
                   ((dead-p c) (blast-store (fourth x) env))
                   ((member (fourth x) '(:none nil))
                    (multiple-value-bind (ba spa ga) (let ((*blast-path* (aig-and *blast-path* c)))
                                                       (blast-store (third x) env))
                      (values ba spa (aig-and c (or ga 1)))))
                   ((member (third x) '(:none nil))
                    (multiple-value-bind (bb spb gb) (let ((*blast-path* (aig-and *blast-path* (logxor 1 c))))
                                                       (blast-store (fourth x) env))
                      (values bb spb (aig-and (logxor 1 c) (or gb 1)))))
                   (t (multiple-value-bind (ba spa ga) (let ((*blast-path* (aig-and *blast-path* c)))
                                                         (blast-store (third x) env))
                        (multiple-value-bind (bb spb gb) (let ((*blast-path* (aig-and *blast-path* (logxor 1 c))))
                                                           (blast-store (fourth x) env))
                          (unless (and (equal spa spb) (= (length ba) (length bb)))
                            (unprovable (format nil "a choice of stores of ~D and ~D bytes, in spaces ~S and ~S"
                                                (length ba) (length bb) spa spb)
                                        x))
                          (values (loop for (aa . ab) in ba for (ca . cb) in bb
                                        collect (cons (bv-mux c aa ca nil) (bv-mux c ab cb nil)))
                                  spa
                                  (aig-mux c (or ga 1) (or gb 1))))))))))
        ((or (string= name "MEM-WRITE") (string= name "LE-STORE"))
         (let* ((n (const-int (second x) nil)) (k (floor n 8))
                (be (and (string= name "MEM-WRITE") (not (member (fifth x) '(:le :little)))))
                (a (bv-low (blast (third x) env 32) 32)) (v (blast (fourth x) env n)))
           (values
            (loop for j below k
                  collect (cons (byte-address a j 32)
                                (let ((pos (if be (- k 1 j) j)))
                                  (bv-make 9 (lambda (i) (if (< i 8) (bv-bit v (+ (* 8 pos) i)) 0))))))
            :flat)))
        ((string= name "WORD-STORE")
         (let* ((w (const-int (second x) nil))
                (k (const-int (third x) nil))
                (be (member (fourth x) '(:be :big))))
           (unless (and w k (> k 0) (<= (* 8 k) w))
             (unprovable "a variable word-store shape" x))
           (let* ((wa (bv-low (blast (fifth x) env 32) 32))
                  (base (if (= (logand k (1- k)) 0)
                            (bv-low (bv-shl-const wa (1- (integer-length k)) 32) 32)
                            (bv-low (bv-mul wa (bv-const k) 32) 32)))
                  (v (blast (sixth x) env (* 8 k))))
             (values
              (loop for j below k
                    collect (cons (byte-address base j 32)
                                  (let ((pos (if be (- k 1 j) j)))
                                    (bv-make 9 (lambda (i) (if (< i 8) (bv-bit v (+ (* 8 pos) i)) 0))))))
              :flat))))
        ((string= name "WMEM-WRITE")
         (let* ((n (const-int (second x) nil)) (k (floor n 8)) (be (member (fifth x) '(:be :big)))
                (a (bv-low (blast (third x) env 64) 64)) (v (blast (fourth x) env n)))
           (values
            (loop for j below k
                  collect (cons (byte-address a j 64)
                                (let ((pos (if be (- k 1 j) j)))
                                  (bv-make 9 (lambda (i) (if (< i 8) (bv-bit v (+ (* 8 pos) i)) 0))))))
            :wide)))
        ((and (string= name "SMEM-WRITE") (const-int (second x) nil))
         (let* ((n (const-int (second x) nil)) (bits (const-int (fifth x) nil))
                (k (floor n 8)) (be (member (sixth x) '(:be :big)))
                (a (bv-low (blast (third x) env bits) bits)) (v (blast (fourth x) env n)))
           (unless (and n bits) (unprovable "a variable store width or space" x))
           (values
            (loop for j below k
                  collect (cons (space-address (byte-address a j bits))
                                (let ((pos (if be (- k 1 j) j)))
                                  (bv-make 9 (lambda (i) (if (< i 8) (bv-bit v (+ (* 8 pos) i)) 0))))))
            bits)))
        ((and (fboundp 'host-space-write-bits) (host-space-write-bits name))
         (let* ((hbits (host-space-write-bits name))
                (n (const-int (second x) nil)) (sp (fifth x))
                (valid-sp (or (eq sp :wide) (integerp sp)))
                (k (and n (floor n 8))))
           (unless (and n valid-sp) (unprovable "a variable store width or space" x))
           (let ((a (bv-low (blast (third x) env hbits) hbits)) (v (blast (fourth x) env n)))
             (values
              (loop for j below k
                    collect (cons (byte-address a j hbits)
                                  (bv-make 9 (lambda (i) (if (< i 8) (bv-bit v (+ (* 8 j) i)) 0)))))
              sp))))
        (t (unprovable "not a store" x)))))

  ;; ---- floats: bit-blasted IEEE 754 & uninterpreted :f32/:f64 arithmetic ---------
  ;; core/floatprove.lisp bit-blasts IEEE 754 bit/sign/class/flush/canonicalization
  ;; primitives, ordered/unordered comparisons & min/max, conversions (FCVT,
  ;; FCVT-TO-INT, INT-TO-F, FROUND-INT, and their FFLAGS), power-of-two scaling,
  ;; and :f16/:bf16 arithmetic directly across :f16/:bf16/:f32/:f64. General
  ;; :f32/:f64 arithmetic stays uninterpreted (a binary64 multiplier is tens of
  ;; thousands of nodes, past what the SAT budget proves): each application is a
  ;; fresh input with FLOAT-ACKERMANN, IEEE 754-2019 axioms (FP-BV-ARITH-FACTS,
  ;; FP-BV-PAIR-AXIOMS, FLOAT-DIRECTED-FACTS), and optional FEXACT spellings
  ;; (*PROVE-EXACT*, reported as :sampled). A host float form matches the core
  ;; primitive where its IEEE result is no NaN; where it is one (BV-FNAN-RESULT),
  ;; its result is any value (or any NaN when *PROVE-HOST-IEEE-NAN*), so a plan
  ;; that feeds a host form NaN/invalid inputs where the guest does not is refuted.

  (defun float-width (fmt) (fp-format-width fmt))

  (defun bv-fnonfinite (v w) (fp-bv-fnonfinite v w))
  (defun bv-fzero (v w) (fp-bv-fzero v w))
  (defun bv-fnan (v w) (fp-bv-fnan v w))
  (defun bv-finf (v w) (fp-bv-finf v w))
  (defun bv-fnan-result (op operands w) (fp-bv-fnan-result op w operands))

  (defvar *prove-fdir32* nil
    "t: a sum of singles in a directed rounding is spelled as FDIR-SUM32
     (fexact.lisp), the Fast2Sum case. SPIR-V's plans of one are made from
     that spelling (tile.lisp, FLOAT-ALTERNATIVES); a host with the directed
     sum as one operation (x86's static roundings) needs no spelling")

  (defvar *prove-no-twosum* nil
    "t: host computes directed :f64 fadd directly, so do not expand guest :f64 fadd via TwoSum; :every: nor any other
     of the guest's truncated :f64 operations by what is exact of it, where the host computes them in :f32")
  (defvar *prove-no-single-read* nil
    "t: host computes raw (fdiv :f64 :rtz ...) or truncated :f32 directly, so keep single-precision readers on :rtz")
  (defvar *prove-magic-int-to-f* nil
    "t: either side uses the #x4330000000000000 magic-number int-to-f spelling")
  (defvar *prove-magic-truncate* nil
    "t: either side uses the #x4338000000000000 magic-number fcvt-to-int spelling")

  (defun float-exact-spelling (x)
    "-> X spelled by an exact case (FEXACT-ALTERNATIVES' first) and the case's
     name (or nil when the spelling is an exact tautology), or nil. Bit-level
     float primitives, comparisons, min/max, conversions, and small-format
     arithmetic are bit-blasted directly with zero sampling."
    (let ((op (car x)) (fmt (second x)))
      (cond ((and (not (fp-small-arith-p fmt))
                  (member op '(fadd fsub fmul fdiv ffma fsqrt))
                  (fexact-mode-choice x))
             ;; Exhaustive 0..4 mode split over <=4 bits is a formal tautology (no sampling).
             (values (fexact-mode-choice x) nil))
            ((and *prove-fdir32* (eq op 'fadd) (eq fmt :f32) (= (length x) 5)
                  (member (third x) '(:rtz :rup :rdn)))
             (values (fdir-sum32 (fourth x) (fifth x) (third x)) *fexact-fdir32-case*))
            ((and (eq op 'fsub) (not (fp-small-arith-p fmt)) (= (length x) 5))
             (values `(fadd ,fmt ,(third x) ,(fourth x) (fneg ,fmt ,(fifth x))) nil))
            ((eq op 'fcvt-to-int)
             (when (and *prove-magic-truncate* (= (length x) 6) (not (integerp (fourth x)))
                        (integerp (fifth x)) (integerp (sixth x)) (<= (fifth x) (sixth x)))
               (let ((alt (first (fexact-truncate x))))
                 (and alt (values alt "truncation by the magic number")))))
            ((eq op 'int-to-f)
             (when *prove-magic-int-to-f*
               (let ((alt (first (fexact-int-to-f x))))
                 (and alt (values alt "exact integer conversion")))))
            ((and *prove-no-twosum* (eq fmt :f64)
                  (or (and (eq op 'fadd) (member (third x) '(:rup :rtz)))
                      (and (eq *prove-no-twosum* :every) (eq (third x) :rtz) (member op '(fmul fadd ffma fdiv)))))
             nil)
            ((member op '(fmul fadd ffma fdiv))
             (when (not (fp-small-arith-p fmt))
               (let ((alt (first (fexact-alternatives x))))
                 (and alt (values alt (case op
                                        (fmul "exact product") (fadd "TwoSum step")
                                        (ffma "exact product of a fused multiply-add")
                                        (fdiv "RTZ quotient by the FMA residual")))))))
            (t nil))))

  (defun prove-rounding-mode (rm env)
    "RM as a rounding mode code 0..4 (:rne :rna :rtz :rup :rdn), or a 3-bit BV proved in 0..4, or nil."
    (cond ((integerp rm) (and (<= 0 rm 4) rm))
          ((keywordp rm) (position rm '(:rne :rna :rtz :rup :rdn)))
          (t (let ((k (const-int rm nil)))
               (if k
                   (and (<= 0 k 4) k)
                   (let* ((v (blast rm env nil))
                          (c (bv-constant v)))
                     (cond (c (and (<= 0 c 4) c))
                           (*prove-run* nil)
                           ((eq (aig-sat (aig-and (progn (setq core::*path-asked* (or core::*path-asked* :path)) *blast-path*)
                                                  (aig-or (bv-lt v (bv-const 0))
                                                          (bv-lt (bv-const 4) v)))
                                         10000)
                                :unsat)
                            (bv-low v 3))
                           (t nil))))))))

  (defun bv-ieee-inc (rm sign lsb rbit sticky) (fp-bv-ieee-inc rm sign lsb rbit sticky))
  (defun bv-rshift-sticky (m s sbits) (fp-bv-rshift-sticky m s sbits))

  (defun prove-host-nan-val (key is-nan operands fmt)
    "Deterministic host NaN output for bit-blasted float ops (fround-int, fcvt, scale, small-fmt arith)."
    (let* ((w (float-width fmt))
           (hit (find-if (lambda (e)
                           (and (= (length (first e)) (length key))
                                (every (lambda (x y)
                                         (if (and (vectorp x) (vectorp y)) (lits-equal x y) (equal x y)))
                                       (first e) key)
                                (= (length (second e)) (length operands))
                                (every #'lits-equal (second e) operands)))
                         *prove-fround-nans*)))
      (if hit
          (third hit)
          (let ((any (bv-input w)))
            (when (or *prove-host-ieee-nan* (eq (car key) 'fround-int))
              (push (aig-or (logxor 1 is-nan) (fp-bv-fnan any fmt)) *prove-float-facts*))
            (push (list key operands any) *prove-fround-nans*)
            any))))

  (defun blast-fcvt-to-int (x env w &optional flags)
    (declare (ignore w))
    (unless (= (length x) 6) (unprovable "a malformed fcvt-to-int" x))
    (let* ((fmt (second x))
           (rm (prove-rounding-mode (third x) env))
           (lo (field-const (fifth x) env))
           (hi (field-const (sixth x) env)))
      (unless (and (float-width fmt) rm lo hi (< (abs lo) (ash 1 126)) (< (abs hi) (ash 1 126)))
        (unprovable "a conversion with unsupported mode or bounds" x))
      (fp-bv-fcvt-to-int fmt rm (blast (fourth x) env (float-width fmt)) lo hi flags)))

  (defun blast-int-to-f-flags (x env)
    (let* ((fmt (third x))
           (rm (prove-rounding-mode (fourth x) env)))
      (unless (and (float-width fmt) rm)
        (unprovable "an integer conversion's flags of that format" x))
      (fp-bv-int-to-f-flags fmt rm (blast (fifth x) env 65))))

  (defun blast-conversion-flags (x env)
    "Exact bit-blasting of (fflags OP ...) for fcvt-to-int, int-to-f, fcvt, comparisons, and min/max."
    (let* ((tail (member :tiny (cdr x)))
           (tiny (if tail (second tail) :after))
           (args (subseq (cdr x) 0 (- (length (cdr x)) (length tail))))
           (op (first args)) (fmt (second args)) (w (float-width fmt)))
      (cond
        ((and (member op '(feq flt fle funord fmin fmax fminnum fmaxnum)) w (= (length args) 4))
         (if *prove-run*
             (let ((va (bv-constant (blast (third args) env nil)))
                   (vb (bv-constant (blast (fourth args) env nil))))
               (unless (and va vb) (throw 'prove-run "a float operand that is no constant"))
               (bv-const (eval `(fflags ,op ,fmt ,(ldb (byte w 0) va) ,(ldb (byte w 0) vb)))))
             (fp-bv-cmp-minmax-flags (blast (third args) env w) (blast (fourth args) env w) fmt)))
        ((and (eq op 'fcvt) (= (length args) 5) w (float-width (third args)) (member tiny '(:before :after)))
         (let ((from (third args)) (rm (prove-rounding-mode (fourth args) env)))
           (unless rm (unprovable "a conversion's flags with unsupported rounding mode" x))
           (if *prove-run*
               (let* ((k (bv-constant (blast (fifth args) env nil)))
                      (rc (if (integerp rm) rm (bv-constant rm))))
                 (unless (and k rc (<= 0 rc 4)) (throw 'prove-run "a conversion operand that is no constant"))
                 (bv-const (eval `(fflags fcvt ,fmt ,from ,(nth rc '(:rne :rna :rtz :rup :rdn))
                                          ,(ldb (byte (float-width from) 0) k) :tiny ,tiny))))
               (fp-bv-fcvt fmt from rm (blast (fifth args) env (float-width from)) :flags t :tiny tiny))))
        ((and w (or (and (eq op 'fcvt-to-int) (= (length args) 6)) (and (eq op 'int-to-f) (= (length args) 4))))
         (if *prove-run*
             (let* ((rm (prove-rounding-mode (third args) env))
                    (rc (if (integerp rm) rm (and rm (bv-constant rm))))
                    (vals (mapcar (lambda (a)
                                    (let ((k (bv-constant (blast a env nil))))
                                      (unless k (throw 'prove-run "a conversion operand that is no constant"))
                                      k))
                                  (cddr (cdr args))))
                    (kw (and rc (<= 0 rc 4) (nth rc '(:rne :rna :rtz :rup :rdn)))))
               (unless kw (throw 'prove-run "a conversion rounding mode that is no constant"))
               (bv-const (if (eq op 'fcvt-to-int)
                             (eval `(fflags fcvt-to-int ,fmt ,kw ,(ldb (byte w 0) (first vals)) ,(second vals) ,(third vals)))
                             (eval `(fflags int-to-f ,fmt ,kw ,(first vals))))))
             (if (eq op 'fcvt-to-int)
                 (blast-fcvt-to-int args env w t)
                 (blast-int-to-f-flags x env))))
        (t nil))))

  (defun blast-fround-int (x env w)
    (unless (= (length x) 4) (unprovable "a malformed fround-int" x))
    (let ((fmt (second x)) (rm (prove-rounding-mode (third x) env)))
      (unless (and (float-width fmt) rm) (unprovable "a fround-int with unsupported rounding mode" x))
      (fp-bv-fround-int fmt rm (blast (fourth x) env w)
                        :host-p *prove-host*
                        :host-nan-fn (lambda (is-nan av)
                                       (prove-host-nan-val (list 'fround-int fmt rm) is-nan (list av) fmt)))))

  (defun blast-float (x env)
    (let* ((op (car x)) (fmt (second x)) (w (float-width fmt)))
      (unless w (unprovable "a float format the prover does not know" x))
      (when *prove-run* (return-from blast-float (run-float x env w)))
      (multiple-value-bind (alt case) (float-exact-spelling x)
        (when alt
          (when case (pushnew case *prove-exact* :test #'string=))
          (return-from blast-float (blast alt env nil))))
      (case op
        (int-to-f (or (blast-int-to-f-exact x env w) (blast-int-to-f x env w)))
        (fcvt-to-int (blast-fcvt-to-int x env w))
        (fround-int (blast-fround-int x env w))
        (fneg (fp-bv-fneg (blast (third x) env w) fmt))
        (fabs (fp-bv-fabs (blast (third x) env w) fmt))
        (fcopysign (fp-bv-fcopysign (blast (third x) env w) (blast (fourth x) env w) fmt))
        (fsign (fp-bv-fsign (blast (third x) env w) fmt))
        (fquiet (fp-bv-fquiet (blast (third x) env w) fmt))
        (fdefault-nan (fp-bv-fdefault-nan fmt))
        (fcanon (fp-bv-fcanon (blast (third x) env w) fmt))
        ((fdaz fftz) (fp-bv-flush-subnormal (blast (third x) env w) fmt))
        (finfinity (fp-bv-finfinity (blast (third x) env 1) fmt))
        ((feq flt fle funord)
         (let* ((av (bv-low (blast (third x) env w) w))
                (bv (bv-low (blast (fourth x) env w) w))
                (res (fp-bv-fcmp op av bv fmt)))
           (if (and *prove-host* (not *prove-host-ieee-nan*) (member op '(feq flt fle))
                    (not (and (eq op 'feq) (lits-equal av bv))))
               (let* ((key (list op fmt))
                      (ops (list av bv))
                      (hit (find-if (lambda (e)
                                      (and (equal (first e) key)
                                           (= (length (second e)) 2)
                                           (every #'lits-equal (second e) ops)))
                                    *prove-fround-nans*))
                      (any (if hit (third hit)
                               (let ((v (bv-input 1)))
                                 (push (list key ops v) *prove-fround-nans*)
                                 v))))
                 (bv-mux (aig-or (fp-bv-fnan av fmt) (fp-bv-fnan bv fmt)) any res nil))
               res)))
        (fcmp-signals
         (unless (and (= (length x) 5) (member (third x) '(:eq :lt :le :unord)))
           (unprovable "a signaling comparison predicate the prover does not know" x))
         (fp-bv-fcmp op (blast (fourth x) env w) (blast (fifth x) env w) fmt))
        ((fmin fmax fminnum fmaxnum)
         (let ((av (bv-low (blast (third x) env w) w))
               (bv (bv-low (blast (fourth x) env w) w)))
           (fp-bv-fminmax op av bv fmt
                          :host-p *prove-host*
                          :host-nan-fn (lambda (is-nan args)
                                         (prove-host-nan-val (list op fmt) is-nan args fmt)))))
        (t
         (when (and (keywordp (third x)) (not (member (third x) '(:rne :rna :rtz :rup :rdn))))
           (unprovable "a float rounding mode the prover does not know" x))
         ;; Full exact bit-blasting for :f16 / :bf16 arithmetic
         (when (and (fp-small-arith-p fmt) (member op '(fadd fsub fmul fdiv fsqrt ffma)))
           (let ((rm (prove-rounding-mode (third x) env)))
             (unless rm (unprovable "a float rounding mode the prover does not know" x))
             (let* ((ops (mapcar (lambda (a) (bv-low (blast a env w) w)) (cdddr x)))
                    (nan-fn (lambda (is-nan args) (prove-host-nan-val (list op fmt rm) is-nan args fmt))))
               (return-from blast-float
                 (ecase op
                   (fadd (fp-bv-add fmt rm (first ops) (second ops) :host-p *prove-host* :host-nan-fn nan-fn))
                   (fsub (fp-bv-sub fmt rm (first ops) (second ops) :host-p *prove-host* :host-nan-fn nan-fn))
                   (fmul (fp-bv-mul fmt rm (first ops) (second ops) :host-p *prove-host* :host-nan-fn nan-fn))
                   (fdiv (fp-bv-div fmt rm (first ops) (second ops) :host-p *prove-host* :host-nan-fn nan-fn))
                   (fsqrt (fp-bv-sqrt fmt rm (first ops) :host-p *prove-host* :host-nan-fn nan-fn))
                   (ffma (fp-bv-fma fmt rm (first ops) (second ops) (third ops) :host-p *prove-host* :host-nan-fn nan-fn)))))))
         (let* ((rm-code (and (member op '(fmul fdiv)) (prove-rounding-mode (third x) env)))
                (rm (cond ((keywordp (third x)) (third x))
                          ((and (integerp rm-code) (<= 0 rm-code 4))
                           (nth rm-code '(:rne :rna :rtz :rup :rdn)))
                          ((member op '(fadd fsub ffma fsqrt))
                           (let ((k (field-const (third x) env)))
                             (and k (<= 0 k 4) (nth k '(:rne :rna :rtz :rup :rdn)))))
                          (t nil)))
                (scale-ops (when (and rm-code (= (length (cdddr x)) 2))
                             (mapcar (lambda (a) (bv-low (blast a env w) w)) (cdddr x)))))
           ;; Exact bit-blasted power-of-two scaling (fmul/fdiv by 0, inf, or ±2^k, zero sampling)
           (when scale-ops
             (let ((nan-fn (lambda (is-nan args) (prove-host-nan-val (list op fmt rm-code) is-nan args fmt))))
               (cond ((and (eq op 'fmul) (fp-bv-pow2-candidate-p (second scale-ops) fmt))
                      (return-from blast-float
                        (fp-bv-scale fmt rm-code (first scale-ops) (second scale-ops) :host-p *prove-host* :host-nan-fn nan-fn)))
                     ((and (eq op 'fmul) (fp-bv-pow2-candidate-p (first scale-ops) fmt))
                      (return-from blast-float
                        (fp-bv-scale fmt rm-code (second scale-ops) (first scale-ops) :host-p *prove-host* :host-nan-fn nan-fn)))
                     ((and (eq op 'fdiv) (fp-bv-pow2-candidate-p (second scale-ops) fmt))
                      (return-from blast-float
                        (fp-bv-scale fmt rm-code (first scale-ops) (second scale-ops)
                                     :divide-p t :host-p *prove-host* :host-nan-fn nan-fn))))))
           (let* ((fops (or scale-ops (mapcar (lambda (a) (bv-low (blast a env w) w)) (cdddr x))))
                  (operands (if rm fops (cons (blast (third x) env nil) fops)))
                  (other (fp-bv-fnan-result op fmt operands))
                  (key (list op fmt rm))
                  (same (find-if (lambda (a) (and (equal (first a) key) (eq (fourth a) *prove-host*)
                                                  (= (length (second a)) (length operands))
                                                  (every #'lits-equal (second a) operands)))
                                 *prove-floats*)))
             (when same (return-from blast-float (fifth same)))
             (let ((result (bv-input w)))
               (cond ((and (= w 64) (multiple-value-bind (z lo hi) (double-facts x)
                                      (declare (ignore lo))
                                      (and z (or (null hi) (< hi 2047)))))
                      (pushnew "finite results by the operands' facts" *prove-exact* :test #'string=)
                      (push (logxor 1 (bv-fnonfinite result 64)) *prove-float-facts*))
                     ((and (= w 64) (fnonnan-p x))
                      (pushnew "results no NaN by the operands' facts" *prove-exact* :test #'string=)
                      (push (logxor 1 (bv-fnan result 64)) *prove-float-facts*)))
               (when rm
                 (dolist (f (fp-bv-arith-facts op fmt rm operands result))
                   (push f *prove-float-facts*)))
               (let ((out (cond ((not *prove-host*) result)
                                ((not *prove-host-ieee-nan*) (bv-mux other (bv-input w) result nil))
                                ((member op '(fadd fsub fmul fdiv fsqrt ffma fround-int))
                                 (let ((any (bv-input w)))
                                   (push (aig-or (logxor 1 other) (fp-bv-fnan any fmt)) *prove-float-facts*)
                                   (bv-mux other any result nil)))
                                (t (bv-mux other (bv-input w) result nil)))))
                 (push (list key operands result *prove-host* out other) *prove-floats*)
                 (when (and (not *prove-host*) (fboundp 'fflags-residual-facts) (or (fp-directed-op-p x) (equal key '(ffma :f64 :rtz))))
                   (push (list key x env result w) *prove-directed*))
                 out))))))))

  (defun blast-int-to-f-exact (x env w)
    (declare (ignore w))
    (let ((fmt (second x)) (rm (prove-rounding-mode (third x) env)))
      (when (and rm (float-width fmt))
        (fp-bv-int-to-f fmt rm (blast (fourth x) env 65)))))

  (defun blast-int-to-f (x env w)
    (when (keywordp (third x))
      (unprovable "an integer conversion rounding mode the prover does not know" x))
    (let* ((rm-v (blast (third x) env nil))
           (operand (bv-low (blast (fourth x) env 65) 65))
           (operands (list rm-v operand))
           (key (list 'int-to-f (second x) nil))
           (same (find-if (lambda (e) (and (equal (first e) key) (eq (fourth e) *prove-host*)
                                           (= (length (second e)) 2)
                                           (every #'lits-equal (second e) operands)))
                          *prove-floats*)))
      (when same (return-from blast-int-to-f (fifth same)))
      (let ((result (bv-input w)))
        (push (logxor 1 (fp-bv-fnan result (second x))) *prove-float-facts*)
        (push (list key operands result *prove-host* result 0) *prove-floats*)
        result)))

  (defun blast-fcvt (x env)
    "Exact IEEE 754 bit-blasting of (fcvt TO FROM RM A) across :f16/:bf16/:f32/:f64."
    (destructuring-bind (to from rm a) (cdr x)
      (let ((wt (float-width to)) (wf (float-width from)))
        (unless (and wt wf) (unprovable "a float format the prover does not know" x))
        (when *prove-run* (return-from blast-fcvt (run-fcvt x env)))
        (let ((rm-val (prove-rounding-mode rm env)))
          (unless rm-val (unprovable "a conversion with unsupported rounding mode" x))
          (let* ((av (bv-low (blast a env wf) wf))
                 (out (fp-bv-fcvt to from rm-val av
                                  :host-p *prove-host*
                                  :host-nan-fn (lambda (is-nan v)
                                                 (prove-host-nan-val (list 'fcvt to from rm-val) is-nan (list v) to)))))
            ;; a guest's fused result rounded to odd (FFLAGS-RESIDUAL-FACTS)
            (when (and (not *prove-host*) (eq to :f32) (eq from :f64) (eq rm :rne) (tree-has 'ffma a))
              (push (list '(ffma :f64 :rtz) x env out wt) *prove-directed*))
            out)))))

  (defun run-fcvt (x env)
    "(fcvt TO FROM MODE A) of a constant A (a counterexample run): the core's primitive"
    (destructuring-bind (to from rm a) (cdr x)
      (let* ((k (bv-constant (blast a env nil)))
             (rm-val (cond ((keywordp rm) (and (member rm '(:rne :rna :rtz :rup :rdn)) rm))
                           ((integerp rm) (and (<= 0 rm 4) (nth rm '(:rne :rna :rtz :rup :rdn))))
                           (t (let ((c (bv-constant (blast rm env nil))))
                                (and c (<= 0 c 4) (nth c '(:rne :rna :rtz :rup :rdn))))))))
        (unless (and k rm-val) (throw 'prove-run "a float operand that is no constant"))
        (let* ((wt (float-width to))
               (val (ldb (byte (float-width from) 0) k))
               (res (eval `(fcvt ,to ,from ,rm-val ,val))))
          (when *prove-host*
            (multiple-value-bind (ww we wm bias maxe) (fp-format-spec to)
              (declare (ignore ww bias))
              (when (and (= (ldb (byte we wm) res) maxe) (/= (ldb (byte wm 0) res) 0))
                (push (list (list 'fcvt to from rm-val) val) *prove-run-fed*)
                (when *prove-run-other*
                  (return-from run-fcvt
                    (bv-const (logxor res (if *prove-host-ieee-nan* (ash 1 (1- wt)) (1- (ash 1 wt))))))))))
          (bv-const res)))))

  ;; ---- a counterexample run ----------------------------------------------------------
  ;; A float operation is a free function in the question the solver gets, so
  ;; a model may give one a value IEEE 754 does not. RUN-COUNTEREXAMPLE blasts
  ;; both sides again with every input the constant the model gave it: the
  ;; graph folds constants, each float operation is then the core's primitive
  ;; of constants (the guest's as its description writes it, no exact case;
  ;; the host's form as its tile's body), and each side comes out a constant.
  ;; Equal constants: the counterexample was the model's, no refutation
  ;; (REFUTE). The same run takes any inputs, sampled ones too.

  (defun bv-constant (v)
    "the value of V when every bit of it is a constant, else nil"
    (let ((n 0) (len (length v)))
      (dotimes (i len)
        (let ((l (svref v i)))
          (cond ((eql l 1) (setq n (logior n (ash 1 i))))
                ((eql l 0))
                (t (return-from bv-constant nil)))))
      (if (eql (svref v (1- len)) 1) (- n (ash 1 len)) n)))

  (defun run-float (x env w)
    "float form X of constants (a counterexample run): the core's primitive"
    (let* ((op (car x)) (fmt (second x))
           (has-rm (member op '(fadd fsub fmul fdiv ffma fsqrt fround-int int-to-f fcvt-to-int)))
           (rm (when has-rm
                 (cond ((keywordp (third x))
                        (unless (member (third x) '(:rne :rna :rtz :rup :rdn))
                          (throw 'prove-run "a rounding mode that is not known"))
                        (third x))
                       ((integerp (third x))
                        (unless (<= 0 (third x) 4) (throw 'prove-run "a rounding mode that is out of range"))
                        (nth (third x) '(:rne :rna :rtz :rup :rdn)))
                       (t (let ((c (bv-constant (blast (third x) env nil))))
                            (unless (and c (<= 0 c 4)) (throw 'prove-run "a rounding mode that is no constant"))
                            (nth c '(:rne :rna :rtz :rup :rdn)))))))
           (pred (and (eq op 'fcmp-signals)
                      (progn (unless (member (third x) '(:eq :lt :le :unord))
                               (throw 'prove-run "a comparison predicate that is not known"))
                             (third x))))
           (raw-args (cond ((eq op 'fdefault-nan) nil)
                           ((or has-rm pred) (cdddr x))
                           (t (cddr x))))
           (vals (loop for a in raw-args for i from 0
                       collect (let ((k (bv-constant (blast a env nil))))
                                 (unless k (throw 'prove-run "a float operand that is no constant"))
                                 (cond ((or (and (eq op 'int-to-f) (= i 0)) (and (eq op 'fcvt-to-int) (> i 0))) k)
                                       ((eq op 'finfinity) (ldb (byte 1 0) k))
                                       (t (ldb (byte w 0) k)))))))
      (when (and *prove-host*
                 (member op (if *prove-host-ieee-nan*
                                '(fadd fsub fmul fdiv ffma fsqrt fround-int fmin fmax fminnum fmaxnum)
                                '(fadd fsub fmul fdiv ffma fsqrt fround-int fmin fmax fminnum fmaxnum flt fle feq))))
        (multiple-value-bind (ww we wm bias maxe) (fp-format-spec fmt)
          (declare (ignore ww bias))
          (flet ((nan (k) (and (= (ldb (byte we wm) k) maxe) (/= (ldb (byte wm 0) k) 0))))
            (when (and (if (member op '(flt fle feq))
                           (some #'nan vals)
                           (nan (ldb (byte w 0) (eval `(,op ,fmt ,@(and rm (list rm)) ,@vals)))))
                       (not (and (eq op 'feq) (equal (third x) (fourth x)))))
              (push (cons (list op fmt rm) vals) *prove-run-fed*)
              (when *prove-run-other*
                (return-from run-float
                  (bv-const (logxor (eval `(,op ,fmt ,@(and rm (list rm)) ,@vals))
                                    (cond ((member op '(flt fle feq)) 1)
                                          ((or *prove-host-ieee-nan* (eq op 'fround-int)) (ash 1 (1- w)))
                                          (t (1- (ash 1 w))))))))))))
      (bv-const (eval `(,op ,fmt ,@(and rm (list rm)) ,@(and pred (list pred)) ,@vals)))))

  (defun run-once (inputs bytes sides assume other)
    "both sides blasted with INPUTS (alist leaf -> value) and BYTES ((space .
     ((address . byte) ...)) ...) as constants. SIDES: a function that blasts
     them and returns their two values (integers, or lists of them), nil for
     one that is no constant; ASSUME: the question's assumption (a test) or
     nil; OTHER: *PROVE-RUN-OTHER*. -> (:values a b fed), FED the host float
     forms fed operands whose IEEE result is a NaN; (:assumption) when the inputs do
     not hold ASSUME; (:not-run why) when a side cannot be run"
    (let* ((*prove-run-inputs* inputs) (*prove-run-bytes* bytes) (*prove-run-other* other)
           (*prove-run-fed* nil) (*prove-node-memo* (make-hash-table :test 'equal)) (*prove-host* nil)
           (*fexact-bindings* nil) (*prove-run* t)
           (r (catch 'prove-run
                (catch 'unprovable
                  (let ((holds (if assume (blast-bool assume nil) 1)))
                    (cond ((eql holds 0) (list :assumption))
                          ((not (eql holds 1)) (list :not-run "an assumption that is no constant"))
                          (t (let ((v (funcall sides)))
                               (if (and (first v) (second v))
                                   (list :values (first v) (second v) (reverse *prove-run-fed*))
                                   (list :not-run "a side that is no constant"))))))))))
      (cond ((stringp r) (list :not-run r))
            ((and (consp r) (eq (car r) :unsupported)) (list :not-run (second r)))
            (t r))))

  (defun run-verdict (inputs bytes sides assume)
    "-> (:differ a b fed other) when the sides differ at INPUTS: as they run
     (OTHER nil), or, where they agree, once a host float form fed operands
     whose IEEE result is a NaN gives another value than the primitive's (OTHER t:
     its result there is any value, so the plan is not the guest's);
     (:same a) when they agree whatever such a form gives; else RUN-ONCE's
     (:assumption) or (:not-run why)"
    (let ((r (run-once inputs bytes sides assume nil)))
      (cond ((not (eq (car r) :values)) r)
            ((not (equal (second r) (third r))) (list :differ (second r) (third r) (fourth r) nil))
            ((null (fourth r)) (list :same (second r)))
            (t (let ((o (run-once inputs bytes sides assume t)))
                 (if (and (eq (car o) :values) (not (equal (second o) (third o))))
                     (list :differ (second o) (third o) (fourth o) t)
                     (list :same (second r))))))))

  (defun run-value-text (v)
    (if (integerp v) (format nil "#x~X" v) (format nil "~S" v)))

  (defun float-facts ()
    (let ((r 1)) (dolist (l *prove-float-facts* r) (setq r (aig-and r l)))))

  (defun float-cross-facts ()
    "the literal: what the float applications say of each other in two rounding modes and in two formats"
    (aig-and (fp-bv-mode-axioms *prove-floats*) (fp-bv-format-axioms *prove-floats*)))

  (defun float-operands-equal (xs ys)
    (let ((s 1)) (loop for u in xs for v in ys do (setq s (aig-and s (bv-eq u v)))) s))

  (defun float-ackermann (&optional (swapped t))
    "the literal: float applications of one operation on equal operands
     (SWAPPED: or swapped ones, for a sum, a product, an equality or a fused
     multiply-add's factors) are equal, plus pairwise IEEE 754 sign symmetries"
    (let ((r 1))
      (loop for (a . rest) on *prove-floats*
            do (dolist (b rest)
                 (when (equal (first a) (first b))
                   (let* ((xs (second a)) (ys (second b)) (same (float-operands-equal xs ys)))
                     (when (and swapped (member (car (first a)) '(fadd fmul ffma feq)))
                       (let ((sw (cond ((or (third (first a)) (eq (car (first a)) 'feq))
                                        (list* (second xs) (first xs) (cddr xs)))
                                       ((>= (length xs) 3)
                                        (list* (first xs) (third xs) (second xs) (cdddr xs)))
                                       (t nil))))
                         (when sw (setq same (aig-or same (float-operands-equal sw ys))))))
                     (setq r (aig-and r (aig-or (logxor 1 same) (bv-eq (third a) (third b)))))))))
      (if swapped (aig-and r (fp-bv-pair-axioms *prove-floats*)) r)))

  ;; ---- the questions -------------------------------------------------------------

  (defun register-number (x)
    "the vector of a register's number X: a constant, a field's value or an
     expression of fields ((wrap 2 ra)); nil for anything else"
    (cond ((integerp x) (bv-const x))
          ((and (symbolp x) (assoc x *prove-fields*)) (leaf-input x (cdr (assoc x *prove-fields*))))
          ((and (consp x) (fboundp 'static-p) (static-p x) (not (eq (car x) 'quote)))
           (let ((v (catch 'unprovable (blast x nil nil))))
             (and (vectorp v) v)))
          (t nil)))

  (defun ackermann ()
    "the literal: equal addresses read equal bytes (memory is a function),
     and registers whose numbers are equal hold equal values (each register
     file is one too: (:reg ra) and (:reg rb) are one register when ra = rb,
     (:rf F a) and (:rf F b) likewise, a register of one file never one of
     another)"
    (let ((r 1))
      (flet ((file (kind)
               (loop for (k . v) in *prove-inputs*
                     for n = (and (consp k) (eq (car k) kind) (register-number (second k)))
                     when n collect (cons n v)))
             (rf-files ()
               ;; (:rf F n) inputs, one group per file F
               (let ((groups nil))
                 (loop for (k . v) in *prove-inputs*
                       for n = (and (consp k) (eq (car k) :rf) (cddr k) (register-number (third k)))
                       when n do (let ((g (assoc (second k) groups)))
                                   (unless g (push (setq g (list (second k))) groups))
                                   (push (cons n v) (cdr g))))
                 (mapcar #'cdr groups))))
        (dolist (bytes (append (list *prove-bytes* (file :reg)) (mapcar #'cdr *prove-space-bytes*) (rf-files)) r)
          (loop for (b1 . rest) on bytes
                do (dolist (b2 rest)
                     (let ((same (bv-eq (car b1) (car b2))))
                       (unless (eql same 0)
                         (setq r (aig-and r (aig-or (logxor 1 same) (bv-eq (cdr b1) (cdr b2)))))))))))))

  (defun bv-value (v)
    "V's value in the last model"
    (let ((n 0))
      (dotimes (i (length v))
        (when (= (aig-value (svref v i)) 1) (setq n (logior n (ash 1 i)))))
      (if (= (aig-value (svref v (1- (length v)))) 1) (- n (ash 1 (length v))) n)))

  (defun counterexample ()
    (append (mapcar (lambda (i) (cons (car i) (bv-value (cdr i)))) (reverse *prove-inputs*))
            (and *prove-bytes*
                 (list (cons :memory (mapcar (lambda (b) (cons (bv-value (car b)) (bv-value (cdr b))))
                                             (reverse *prove-bytes*)))))
            (loop for (sp . bs) in (reverse *prove-space-bytes*)
                  when bs
                    collect (cons (list :memory sp)
                                  (mapcar (lambda (b) (cons (bv-value (car b)) (bv-value (cdr b))))
                                          (reverse bs))))))

  (defun float-unpaired ()
    "-> nil, or (guest-unpaired guest-all guest-other host-unpaired host-all
     host-other) read off the last model: of each side's float applications,
     how many the other side does not apply to the same operands (swapped
     ones too where FLOAT-ACKERMANN swaps them), and of those how many hold a
     value the IEEE primitive does not give there. Such a value is free: no
     constraint ties it to the other side or to IEEE 754, so a counterexample
     that reads one is the model's, and the machine may not have it. nil when
     every application has its pair"
    (let* ((rows (mapcar (lambda (a) (list (first a) (fourth a) (mapcar #'bv-value (second a)) (bv-value (fifth a))))
                         *prove-floats*))
           (counts (list 0 0 0 0 0 0)))
      (dolist (r rows)
        (destructuring-bind (key host ops out) r
          (let* ((at (if host 3 0))
                 (dyn-rm (and (null (third key))
                              (member (car key) '(fadd fsub fmul fdiv ffma fsqrt fround-int int-to-f fcvt-to-int))))
                 (swapped (and (member (car key) '(fadd fmul ffma feq))
                               (if dyn-rm
                                   (list* (first ops) (third ops) (second ops) (cdddr ops))
                                   (list* (second ops) (first ops) (cddr ops))))))
            (incf (nth (1+ at) counts))
            (unless (find-if (lambda (q) (and (not (eq (second q) host)) (equal (first q) key)
                                              (or (equal (third q) ops) (and swapped (equal (third q) swapped)))))
                             rows)
              (incf (nth at counts))
              ;; a key is (op format mode), a conversion's (fcvt to from mode): the call it names, then the operands
              (unless (and (or (not dyn-rm) (and (integerp (first ops)) (<= 0 (first ops) 4)))
                           (eql out (eval `(,@(remove nil key) ,@ops))))
                (incf (nth (+ at 2) counts)))))))
      (and (> (+ (first counts) (fourth counts)) 0) counts)))

  (defun float-unpaired-text (counts)
    "COUNTS (FLOAT-UNPAIRED's) as the words a refutation carries"
    (flet ((side (name n all other)
             (format nil "~D of the ~A's ~D~@[ (~D not the IEEE value)~]" n name all (and (> other 0) other))))
      (format nil "it reads float applications the other side has no pair for, free values in the prover's model: ~A, ~A"
              (side "guest" (first counts) (second counts) (third counts))
              (side "host" (fourth counts) (fifth counts) (sixth counts)))))

  (defun refuted-values-text (more)
    "MORE (a refutation's :values, :fed, :other and :sampled) as the words its row carries"
    (format nil "~A the guest gives ~A and the plan ~A~A"
            (if (getf more :sampled)
                "a sampled input of an hle build (the model's own counterexample was not the machine's):"
                "run there")
            (run-value-text (first (getf more :values))) (run-value-text (second (getf more :values)))
            (cond ((null (getf more :fed)) "")
                  ((getf more :other)
                   (format nil "; ~D of the plan's host float forms are fed operands whose IEEE result is a NaN: their results there are any value, here the complement of the primitive's (with the primitive's the sides agree)"
                           (length (getf more :fed))))
                  (t (format nil "; ~D of the plan's host float forms are fed operands whose IEEE result is a NaN (their results taken as the primitive's)"
                             (length (getf more :fed)))))))

  (defun host-float-lemma (context)
    "-> \"host float results no NaN\" when no input, under CONTEXT (the
     question's assumptions and constraints), makes a host float form's IEEE
     result a NaN (BV-FNAN-RESULT; the SAT proves it), so its tile is the
     primitive there; \"a host float result may be a NaN\" when one can (the
     proof then holds without that form's value), or the budget ran out; nil
     with no host float form"
    (let ((others nil))
      (dolist (a *prove-floats*)
        (when (fourth a) (push (sixth a) others)))
      (when others
        (let ((any 0))
          (dolist (o others) (setq any (aig-or any o)))
          (case (aig-sat-memo (aig-and context any) *prove-budget*)
            (:unsat "host float results no NaN")
            (:sat "a host float result may be a NaN")
            (t "host float results' NaN unknown (past the SAT budget)"))))))

  (defun miter (differ assume &key sides assume-test quick)
    "solve DIFFER (a literal) under ASSUME and memory as a function; a proof
     with float forms says which exact cases it used (:exact) and whether
     every host float form's operands are finite (:lemma, HOST-FLOAT-LEMMA). A
     counterexample is REFUTE's to judge (SIDES and ASSUME-TEST: RUN-ONCE's). QUICK: one question of 2000
     conflicts, no more"
    ;; the underflow flags' residual spelling, where the plan reads them so (fpflags.lisp)
    (when (fboundp 'fflags-residual-facts) (fflags-residual-facts))
    (let* ((facts (aig-and assume (aig-and (ackermann) (aig-and (float-cross-facts) (float-facts)))))
           (context (aig-and facts (float-ackermann)))
           ;; first with each sum's and product's operands in their order alone, a fact less (its proof is one):
           ;; where both sides keep the order, two orders a pair are what the search loses itself in
           (r (or (and *prove-floats*
                       (eq (aig-sat-memo (aig-and differ (aig-and facts (float-ackermann nil))) (min *prove-budget* 2000)) :unsat)
                       :unsat)
                  (cond ((not quick) (aig-sat-memo (aig-and differ context) *prove-budget*))
                        (*prove-floats* :unknown)
                        (t (aig-sat-memo (aig-and differ context) (min *prove-budget* 2000)))))))
      (case r
        (:unsat (let ((lemma (host-float-lemma context))
                      ;; each exact case the proof trusted, sampled in this run (fexact.lisp)
                      (failed (and *prove-exact*
                                   (let ((checked (fexact-check)))
                                     (remove-if (lambda (c) (let ((e (cdr (assoc c checked :test #'string=))))
                                                              (and e (= (car e) 0))))
                                                *prove-exact*)))))
                  (if failed
                      (list :unknown (format nil "it trusts exact cases whose samples differ or were not taken: ~{~A~^, ~}"
                                             (mapcar (lambda (c) (let ((e (cdr (assoc c (fexact-check) :test #'string=))))
                                                                   (if e (format nil "~A (~D of ~D differ)" c (car e) (cdr e))
                                                                       (format nil "~A (not sampled)" c))))
                                                     (reverse failed))))
                      (append (list :proved)
                              (and *prove-exact* (list :exact (reverse *prove-exact*)))
                              (and lemma (list :lemma lemma))))))
        (:sat (refute sides assume-test))
        (t (list :unknown)))))

  (defun one-register-one-value (inputs)
    "INPUTS (alist leaf -> value, sampled) with the registers of one file
     whose numbers are equal there given one value, as a state has them
     (ACKERMANN's constraint on a model); nil when a register's number is no
     constant or field, so equal numbers cannot be told"
    (let ((seen nil) (out nil))
      (dolist (i inputs (nreverse out))
        (let ((k (car i)))
          (if (and (consp k) (or (eq (car k) :reg) (and (eq (car k) :rf) (cddr k))))
              (let* ((n (if (eq (car k) :reg) (second k) (third k)))
                     (file (if (eq (car k) :reg) :reg (second k)))
                     (number (cond ((integerp n) n)
                                   ((and (symbolp n) (assoc n inputs)) (cdr (assoc n inputs)))
                                   (t (return-from one-register-one-value nil))))
                     (same (assoc (cons file number) seen :test #'equal)))
                (if same
                    (push (cons k (cdr same)) out)
                    (progn (push (cons (cons file number) (cdr i)) seen) (push i out))))
              (push i out))))))

  (defvar *prove-run-samples* 32
    "the sampled inputs REFUTE runs after a counterexample that was the model's, in an hle build")

  (defvar *prove-build-mode* nil
    ":hle or :lle to answer as that build does; nil: as the build this is (PROVE-BUILD-MODE)")

  (defun prove-build-mode ()
    ":hle in an hle build (its build model has the switch, docs/design.md
     \"Build switches\"), else :lle: an lle build, or a load with no build
     model. The maintainer's rule: a sampled input may refute for HLE; on LLE
     a counterexample that was the model's is unknown, sampled or not"
    (or *prove-build-mode* (if (member :hle (core::build-features)) :hle :lle)))

  (defun refute (sides assume)
    "the answer to a question that has a counterexample (the last model).
     With no float form the model is exact: (:refuted counterexample). With
     some, a float operation was a free function and the model may have given
     one a value IEEE 754 does not, so the counterexample is run
     (RUN-VERDICT): the sides differ there and it is a refutation with both
     values (:values; :fed the host float forms fed operands whose IEEE
     result is a NaN, and :other when the sides differ only once such a form gives
     another value than the primitive's). The sides agree there: the
     counterexample was the model's.
     In an hle build (PROVE-BUILD-MODE) the question is then put to
     *PROVE-RUN-SAMPLES* sampled inputs (every leaf of the model a random
     value of its width; the fields as the model had them where the
     assumption asks it), and one where the sides differ is a refutation as
     well (:sampled). None, or an lle build, which runs no sample: :unknown
     with the reason and which of the two applied, never a proof. A counterexample that cannot be run keeps its refutation
     and says which float applications it reads that have no pair on the
     other side (:unpaired, FLOAT-UNPAIRED) and why (:not-run)"
    (let* ((cex (counterexample))
           (unpaired (float-unpaired))
           (inputs (mapcar (lambda (i) (cons (car i) (bv-value (cdr i)))) *prove-inputs*))
           (widths (mapcar (lambda (i) (cons (car i) (1- (length (cdr i))))) *prove-inputs*))
           (bytes (flet ((values-of (bs) (mapcar (lambda (b) (cons (bv-value (car b)) (bv-value (cdr b)))) bs)))
                    (cons (cons :flat (values-of *prove-bytes*))
                          (mapcar (lambda (c) (cons (car c) (values-of (cdr c)))) *prove-space-bytes*))))
           (run (and sides (or *prove-floats* *prove-fround-nans*) (run-verdict inputs bytes sides assume))))
      (flet ((refuted (at r &optional sampled)
               (append (list :refuted at :values (list (second r) (third r)))
                       (and (fourth r) (list :fed (fourth r)))
                       (and (fifth r) (list :other t))
                       (and sampled (list :sampled t)))))
        (case (car run)
          (:differ (refuted cex run))
          ((:same :assumption)
           ;; the model's: sampled inputs, the generator's seed kept (a caller's samples do not move)
           (let ((*seed* 20261204) (ran 0) (hle (eq (prove-build-mode) :hle)))
             (dotimes (k (if hle *prove-run-samples* 0))
               (let* ((all (mapcar (lambda (w) (cons (car w) (ldb (byte (cdr w) 12) (rnd (+ (cdr w) 12))))) widths))
                      (r (let ((one (one-register-one-value all)))
                           (if one (run-verdict (setq all one) bytes sides assume) (list :assumption)))))
                 ;; the assumption not held: the fields as the model had them
                 (when (eq (car r) :assumption)
                   (let ((one (one-register-one-value (mapcar (lambda (v i) (if (symbolp (car i)) i v)) all inputs))))
                     (when one (setq all one r (run-verdict all bytes sides assume)))))
                 (unless (eq (car r) :assumption) (incf ran))
                 (when (eq (car r) :differ)
                   (return-from refute (refuted (reverse all) r t)))))
             (list :unknown
                   (format nil "the counterexample is the model's: ~A when run at ~S~@[; ~A~]; ~A"
                           (if (eq (car run) :same)
                               (format nil "both sides give ~A" (run-value-text (second run)))
                               "its inputs do not hold the question's assumption")
                           cex (and unpaired (float-unpaired-text unpaired))
                           (if hle
                               (format nil "an hle build: ~D sampled input~A that hold~A the assumption run the same on both sides"
                                       ran (if (= ran 1) "" "s") (if (= ran 1) "s" ""))
                               "an lle build: no sampled input is run")))))
          (t (append (list :refuted cex)
                     (and unpaired (list :unpaired unpaired))
                     (and run (list :not-run (second run)))))))))

  (defmacro with-prover ((fields reg-width slots isa) &body body)
    `(let ((*prove-fields* ,fields) (*prove-reg-width* ,reg-width) (*prove-slots* ,slots)
           (*prove-isa* ,isa) (*prove-inputs* nil) (*prove-bytes* nil) (*prove-space-bytes* nil)
           (*prove-floats* nil) (*prove-fflags* nil) (*prove-uf-before* nil) (*prove-flag-spellings* nil) (*prove-directed* nil) (*fexact-bindings* nil) (*prove-exact* nil) (*prove-float-facts* nil)
           (*prove-fround-nans* nil) (*prove-host* nil) (*prove-node-memo* (make-hash-table :test 'equal))
           (*prove-bv-sums* (and *prove-modular* (make-hash-table :test 'eq)))
           (*prove-bv-slices* (and *prove-modular* (make-hash-table :test 'eq)))
           (*prove-xor-forms* (make-hash-table :test 'eql))
           (*prove-xor-rev* (make-hash-table :test 'equal))
           (*prove-table-outputs* (make-hash-table :test 'equal)))
       (aig-reset)
       (catch 'unprovable ,@body)))

  (defvar *prove-poly-enabled* t
    "When non-nil, PROVE-SAME tries exact modular polynomial identity testing
     (POLY-IDENTITY-P) before bit-blasting modular (wrap W ...) goals.")

  (defvar *prove-poly-hits* 0
    "Count of PROVE-SAME goals discharged algebraically by POLY-IDENTITY-P.")

  (defun prove-poly-fast (a b)
    "When A and B are explicitly compared modulo 2^W (1 <= W <= 64), try exact
     modular polynomial identity testing (POLY-IDENTITY-P), which reads them as trees. Returns T iff proved."
    (flet ((wrap-p (x)
             (and (consp x) (eq (car x) 'wrap) (= (length x) 3)
                  (integerp (second x)) (<= 1 (second x) 64))))
      (cond
        ((or (dag-larger-p a) (dag-larger-p b)) nil)
        ((and (wrap-p a) (wrap-p b) (= (second a) (second b)))
         (poly-identity-p (third a) (third b) (second a)))
        ((and (wrap-p a) (integerp b) (>= b 0) (< b (ash 1 (second a))))
         (poly-identity-p (third a) b (second a)))
        ((and (wrap-p b) (integerp a) (>= a 0) (< a (ash 1 (second b))))
         (poly-identity-p a (third b) (second b)))
        (t nil))))

  (defun pure-call-term-p (x)
    "is X a call of a function the prover does not blast but whose definition is a function of values
     (symexec.lisp's PURE-DEFINITION-P: the CDC 6600's floating point, of its package)?"
    (and (consp x) (symbolp (car x)) (not (keywordp (car x)))
         (let ((p (symbol-package (car x))))
           (and p (not (member (package-name p) '("COMMON-LISP" "CORE" "ISEL") :test #'string=))))
         (pure-definition-p (car x))))

  (defvar *prove-abstract-common* t)

  (defvar *prove-part-budget* 20000
    "the conflicts that PROVE-SAME spends on each 32 bits of a wider result before it asks for the whole with *PROVE-BUDGET*:
     a vector's lanes are questions apart, and together they are what the solver loses itself in. A part past it proves
     nothing and refuses nothing: the whole is asked then as if there were no parts")

  (defun prove-same (a b &key fields (reg-width 64) slots assume (isa *prove-isa*))
    "-> (:proved), (:refuted counterexample [:values (a b)] [:fed forms]
     [:other t] [:sampled t] [:unpaired counts] [:not-run why]), (:unknown [why]) or
     (:unsupported why) (MITER, REFUTE): is integer expression A equal to B for every value of the guest
     registers (:reg r) (REG-WIDTH bits), of FIELDS ((symbol . width) ...),
     of the state SLOTS ((name . width) ...: (:slot name) leaves), of ISA's
     other registers (:rf F n) and of memory, where ASSUME (a test, or nil)
     holds? A is the guest's side, B the host's (its float forms hold where
     their result is no NaN)"
    (when (and *prove-poly-enabled* (prove-poly-fast a b)) (incf *prove-poly-hits*) (return-from prove-same '(:proved)))
    (when (core::expr-trivial-same-p a b #'simp) (return-from prove-same '(:proved)))
    (let ((mrp (lambda (s) (when (symbolp s) (let ((n (symbol-name s))) (or (host-space-read-bits n) (member n '("MEM-READ" "LE-MEM" "WMEM-READ" "SMEM-READ") :test #'string=)))))))
      (setq a (core::hoist-mem-read-if a mrp) b (core::hoist-mem-read-if b mrp)))
    (when (and *prove-abstract-common* fields)
      (multiple-value-bind (a2 b2 assume2 n) (core::abstract-common-field-exprs a b assume fields #'simp (and (fboundp 'field-immediate-range) (lambda (e fs) (let ((*field-widths* fs)) (field-immediate-range e)))))
        (when (> n 0) (let* ((*prove-abstract-common* nil) (r (prove-same a2 b2 :fields fields :reg-width reg-width :slots slots :assume assume2 :isa isa))) (when (eq (car r) :proved) (return-from prove-same r))))))
    (let ((sr (core::prove-small-field-split a b fields assume #'simp (lambda (as2 rf) (static-pre-unsat-p as2 rf reg-width slots isa)) (lambda (a2 b2 rf as2) (prove-same a2 b2 :fields rf :reg-width reg-width :slots slots :assume as2 :isa isa)) #'static-sides-proved))) (when sr (return-from prove-same sr)))
    (labels ((miter-result (context)
             (let ((lemma (host-float-lemma context))
                   (failed (and *prove-exact*
                                (let ((checked (fexact-check)))
                                  (remove-if (lambda (c) (let ((e (cdr (assoc c checked :test #'string=))))
                                                           (and e (= (car e) 0))))
                                             *prove-exact*)))))
               (if failed
                   (list :unknown (format nil "it trusts exact cases whose samples differ or were not taken: ~{~A~^, ~}"
                                          (mapcar (lambda (c) (let ((e (cdr (assoc c (fexact-check) :test #'string=))))
                                                                (if e (format nil "~A (~D of ~D differ)" c (car e) (cdr e))
                                                                    (format nil "~A (not sampled)" c))))
                                                  (reverse failed))))
                   (append (list :proved)
                           (and *prove-exact* (list :exact (reverse *prove-exact*)))
                           (and lemma (list :lemma lemma))))))
           (prove-slices (va vb context slice-w sides assume-test &optional (refute-p t))
             (labels ((solve-range (lo width sw)
                        (let* ((diff (bv-slice-differ va vb lo width))
                               (r (aig-sat-memo (aig-and diff context) *prove-budget*)))
                          (case r
                            (:unsat :unsat)
                            (:sat (if refute-p (refute sides assume-test) :sat))
                            (t (if (<= sw 16)
                                   (list :unknown)
                                   (let ((half (floor sw 2)) (pos 0))
                                     (loop while (< pos width)
                                           do (let ((sub (solve-range (+ lo pos) (min half (- width pos)) half)))
                                                (unless (eq sub :unsat) (return-from solve-range sub)))
                                              (incf pos half))
                                     :unsat)))))))
               (let ((total (max (length va) (length vb)))
                     (lo 0))
                 (loop while (< lo total)
                       do (let ((sub (solve-range lo (min slice-w (- total lo)) slice-w)))
                            (unless (eq sub :unsat) (return-from prove-slices sub)))
                          (incf lo slice-w))
                 :unsat)))
           (parts-proved-p (va vb context)
             ;; is every 32 bits of the two sides equal, each a question of its own (*PROVE-PART-BUDGET*)? The bit past a
             ;; word's 32 is its sign: such a result has no parts
             (let ((width (max (length va) (length vb))))
               (and (> width 33) (> *prove-budget* *prove-part-budget*)
                    (loop for lo from 0 below width by 32
                          always (eq (aig-sat-memo (aig-and (bv-slice-differ va vb lo (min 32 (- width lo))) context)
                                                   *prove-part-budget*)
                                     :unsat)))))
           (attempt (a b fields assume &optional abstract)
             ;; ABSTRACT: nil, :muls (products by congruence), :divs (divisions by congruence),
             ;; :divmuls (both divisions and products by congruence), or :rems (and REMs)
             (with-prover (fields reg-width slots isa)
               (let ((*prove-mul-memo* (and (member abstract '(:muls :divmuls)) (make-hash-table :test 'equal)))
                     (*prove-mul-entries* nil)
                     (*prove-mul-hits* 0)
                     ;; the guest's truncated operations as they are where the host's side sums doubles so too, or
                     ;; does them on singles (FP-BV-FORMAT-AXIOMS joins the two)
                     (*prove-no-twosum* (cond ((fp-truncated-single-p (list b assume)) :every)
                                              ((fp-directed-fadd64-p b) (not (and (consp a) (eq (car a) 'ffma))))))
                     (*prove-no-single-read* (or (fp-truncated-single-p (list b assume)) (fexact-raw-rtz-fdiv-p b)))
                     (*prove-magic-int-to-f* (or (fp-tree-has-const-p a #x4330000000000000)
                                                 (fp-tree-has-const-p b #x4330000000000000)))
                     (*prove-magic-truncate* (or (fp-tree-has-const-p a #x4338000000000000)
                                                 (fp-tree-has-const-p b #x4338000000000000)))
                     (*prove-div-abstract* (case abstract ((:divs :divmuls) (list nil)) (:rems (list nil :rems)))))
                 (let ((pre 1) (pre-exact nil))
                   (when assume
                     (let ((*prove-exact* nil))
                       (setq pre (blast-bool assume nil) pre-exact *prove-exact*)))
                   (let* ((*prove-pre* pre)
                          (*prove-mul-pre* pre)
                          (*blast-path* pre)
                          (vb0 (and (expr-undefined-p a) (let ((*prove-host* t)) (blast b nil nil))))
                          (va (let ((*prove-undef-target* vb0) (*prove-undef-shift* 0)) (blast a nil nil)))
                          (vb (or vb0 (let ((*prove-host* t)) (blast b nil nil)))))
                     (dolist (e (nreverse pre-exact)) (pushnew e *prove-exact* :test #'string=))
                     (when (and abstract
                                (if (member abstract '(:divs :rems :divmuls))
                                    (null (car *prove-div-abstract*))
                                    (and (zerop *prove-mul-hits*) (< (length *prove-mul-entries*) 2))))
                       (return-from attempt (list :unknown)))
                     (let* ((sides (lambda () (list (bv-constant (blast a nil nil))
                                                    (let ((*prove-host* t)) (bv-constant (blast b nil nil))))))
                            (differ (logxor 1 (bv-eq va vb)))
                            (facts (lambda () (aig-and pre (aig-and (ackermann) (aig-and (float-ackermann) (aig-and (float-cross-facts) (float-facts)))))))
                            (r (if abstract
                                   (progn
                                     (when (fboundp 'fflags-residual-facts) (fflags-residual-facts))
                                     (let* ((context (aig-and pre (aig-and (ackermann) (aig-and (float-ackermann) (aig-and (float-cross-facts) (aig-and (float-facts) (aig-and (bv-div-ackermann) (bv-mul-ackermann))))))))
                                            (goal (aig-and (logxor 1 (bv-eq va vb)) context))
                                            (sat (aig-sat-memo goal *prove-budget*)))
                                       (if (or (eq sat :unsat)
                                               (and (> (max (length va) (length vb)) 32)
                                                    (eq (prove-slices va vb context 32 sides assume nil) :unsat)))
                                           (miter-result context)
                                           (list :unknown))))
                                   (let ((quick (miter differ pre :assume-test assume :sides sides :quick t)))
                                     (cond ((not (eq (car quick) :unknown)) quick)
                                           ((parts-proved-p va vb (funcall facts)) (miter-result (funcall facts)))
                                           (t (miter differ pre :assume-test assume :sides sides)))))))
                       (if (and (not abstract) (eq (car r) :unknown)
                                (> (max (length va) (length vb)) 32))
                           (let ((context (funcall facts))
                                 (sr nil))
                             (setq sr (prove-slices va vb context 32 sides assume))
                             (if (eq sr :unsat) (miter-result context) sr))
                           r))))))))
      (let ((r (or
                ;; a division on each side (a guest's, a host's under a guarded divisor): as uninterpreted functions
                ;; (BV-DIVREM), a REM one too first (:rems: as A - Q*B, two divisors are two multipliers to CDCL),
                ;; kept when that proves; two divider circuits are a question past CDCL's budget
                (and (division-form-p a) (division-form-p b)
                     (some (lambda (k) (let ((dr (attempt a b fields assume k))) (and (eq (car dr) :proved) dr)))
                           '(:rems :divmuls :divs)))
                (and (mentions-p a '(*)) (mentions-p b '(*))
                     (let* ((*prove-budget* (min *prove-budget* 40000)) ; 2000 lose A64's SQDMLSL on VPTERNLOGD
                            (mr (attempt a b fields assume :muls)))
                       (and (eq (car mr) :proved) mr)))
                (attempt a b fields assume nil))))
        ;; unsupported, and a pure function the prover does not know is called: again, one variable per
        ;; distinct call (ABSTRACT-PURE-CALLS) where there is one; a proof with the calls stays as it was
        (when (and (eq (car r) :unsupported) (core:dag-some #'pure-call-term-p (list a b)))
          (multiple-value-bind (a2 b2 vars same) (core::abstract-pure-calls a b #'pure-call-term-p)
            (when vars
              (setq a a2 b b2 fields (append fields vars)
                    assume (if assume (if same `(and ,assume ,same) assume) same)
                    r (attempt a b fields assume nil)))))
        ;; multi-multiply plans that still exhaust SAT budget: try modular bv-mul congruence abstraction
        (when (eq (car r) :unknown)
          (let ((ar (attempt a b fields assume :muls)))
            (when (eq (car ar) :proved) (setq r ar))))
        ;; still unknown: again without the modular tables (*PROVE-MODULAR*). They flatten and sort a sum's
        ;; terms, so a side that reads its partial sums (a carry out of IADD3's (+ ra rb rc 1)) shares no
        ;; adder with the other side's sorted one, and the SAT question is one of reassociated adders over
        ;; its budget; blasted as written, both sides share the adders (isel_sm86spv's iadd3 /3)
        (if (and (eq (car r) :unknown) *prove-modular*)
            (let ((plain (let ((*prove-modular* nil)) (attempt a b fields assume nil))))
              (if (member (car plain) '(:proved :refuted)) plain r))
            r))))

  (defun store-static-test (x fields)
    "the static test (STATIC-P) at X's top, or a nested (= f k) choice by one of FIELDS, else nil"
    (let ((*field-widths* (or fields *field-widths*)))
      (or (and (consp x) (if (eq (car x) '%plan-node) (store-static-test (third x) fields)
                             (and (eq (car x) 'if) (= (length x) 4) (fboundp 'static-p) (static-p (second x)) (second x))))
          (core::nested-static-if-test x (lambda (tst) (static-field-value-test-p tst fields))
                                       (and (fboundp 'static-p) #'static-p)))))

  (defun store-static-take (x test value)
    "X with every choice (if TEST a b) made as TEST's VALUE (t or nil) says, preserving DAG sharing"
    (dag-rewrite (lambda (y walk)
                   (cond ((and (eq (car y) 'if) (= (length y) 4) (equal (second y) test)) (values (funcall walk (if value (third y) (fourth y))) t))
                         ((member (car y) '(let let*)) (values (list* (car y) (mapcar (lambda (b) (if (consp b) (list (first b) (funcall walk (second b))) b)) (second y)) (mapcar walk (cddr y))) t))
                         (t (values nil nil)))) x))

  (defun static-test-pre (assume test value)
    "ASSUME (a test, or nil) with TEST holding (VALUE t) or not"
    (let ((c (if value test `(not ,test)))) (if assume `(and ,assume ,c) c)))

  (defun static-pre-unsat-p (pre fields reg-width slots isa)
    "can no values of FIELDS and the state make the test PRE hold (a way of a static choice the guards do not
     take: a lane its field's value cannot name)?"
    (eq (with-prover (fields reg-width slots isa) (aig-sat (blast-bool pre nil) 100000)) :unsat))

  (defun static-field-value-test-p (test fields)
    "is TEST (= e k) or (eql e 'k), E one of FIELDS or a small (<= 4-bit) static expression over FIELDS
     and K an integer: a choice by a field's or small static index's value?"
    (and (consp test) (member (car test) '(= eql)) (= (length test) 3)
         (let ((k (third test))) (or (integerp k) (and (consp k) (eq (car k) 'quote) (integerp (second k)))))
         (let ((e (second test)))
           (or (and (symbolp e) (assoc e fields))
               (and (consp e) (fboundp 'static-p) (fboundp 'uwidth)
                    (let ((*field-widths* fields)
                          (*uwidth-leaf* (or *uwidth-leaf* (lambda (s) (and (symbolp s) (cdr (assoc s fields)))))))
                      (and (static-p e) (let ((uw (uwidth e))) (and uw (<= uw 4))))))))))

  (defun static-field-take (x test value fields &optional pre (reg-width 64) slots (isa *prove-isa*))
    "X with the field or small static index TEST, (= e k), gives a value written in: k where it holds;
     for a field of one bit (FIELDS' width), the other bit where it does not; for a small static index
     whose negated PRE leaves only k + 1, k + 1; else X"
    (if (static-field-value-test-p test fields)
        (let ((e (second test)) (k (let ((k (third test))) (if (consp k) (second k) k))))
          (cond ((not (symbolp e))
                 (let ((v (cond (value k)
                                ((and pre (static-pre-unsat-p `(and ,pre (/= ,e ,(1+ k))) fields reg-width slots isa))
                                 (1+ k)))))
                   (if v
                       (dag-rewrite (lambda (y walk)
                                      (cond ((equal y e) (values v t))
                                            ((member (car y) '(let let*))
                                             (values (list* (car y)
                                                            (mapcar (lambda (b) (if (consp b) (list (first b) (funcall walk (second b))) b)) (second y))
                                                            (mapcar walk (cddr y)))
                                                     t))
                                            (t (values nil nil))))
                                    x)
                       x)))
                (value (field-value-in x e k))
                ((eql (cdr (assoc e fields)) 1) (field-value-in x e (- 1 k)))
                (t x)))
        x))

  (defun prove-store-same (a b &key fields (reg-width 64) slots assume (isa *prove-isa*))
    "as PROVE-SAME for two stores: the same bytes at the same addresses in the same space. A store that a
     test of the fields chooses (STORE-STATIC-TEST: one of a size its size field gives) is proved for each
     of the test's values, under it"
    (let ((test (or (store-static-test a fields) (store-static-test b fields))))
      (when test
        (return-from prove-store-same
          (flet ((side (value)
                   (let ((pre (static-test-pre assume test value)))
                     ;; a way the guards do not take (a lane the field's value cannot name): nothing to prove
                     (if (static-pre-unsat-p pre fields reg-width slots isa)
                         (list :proved)
                         (prove-store-same (static-field-take (store-static-take a test value) test value fields)
                                           (store-static-take b test value)
                                           :fields fields :reg-width reg-width :slots slots :isa isa :assume pre)))))
            (let ((r (side t)))
              (if (eq (car r) :proved) (static-sides-proved r (side nil)) r))))))
    (with-prover (fields reg-width slots isa)
      ;; the assumption first: a static choice of stores keeps the branch it leaves (BLAST-STORE)
      (let* ((pre (if assume (blast-bool assume nil) 1)) (*prove-pre* pre) (*blast-path* pre))
        (multiple-value-bind (sa spa ga) (blast-store a nil)
          (multiple-value-bind (sb spb gb) (let ((*prove-host* t)) (blast-store b nil))
            (let ((ga (or ga 1)) (gb (or gb 1)))
              (flet ((run (store host)
                       (multiple-value-bind (bs sp g) (let ((*prove-host* host)) (blast-store store nil))
                         (declare (ignore sp))
                         (cond ((eql (or g 1) 0) nil)
                               (t (let ((bytes (mapcar (lambda (ab) (cons (bv-constant (car ab)) (bv-constant (cdr ab)))) bs)))
                                    (and (every (lambda (ab) (and (car ab) (cdr ab))) bytes) bytes)))))))
                (cond ((and (eql ga 0) (eql gb 0)) (list :proved))
                      ((not (equal spa spb))
                       (list :refuted (list (cons :space (list spa spb)))))
                      ((= (length sa) (length sb))
                       (let ((body 1))
                         (loop for (aa . ab) in sa for (ba . bb) in sb
                               do (setq body (aig-and body (aig-and (bv-eq aa ba) (bv-eq ab bb)))))
                         (let ((same (aig-and (logxor 1 (aig-xor ga gb)) (aig-or (logxor 1 ga) body))))
                           (miter (logxor 1 same) pre
                                  :assume-test assume
                                  :sides (lambda () (list (run a nil) (run b t)))))))
                      (t
                       (let* ((addr-bits (cond ((eq spa :flat) 32) ((eq spa :wide) 64) ((integerp spa) spa) (t 32)))
                              (same (logxor 1 (aig-xor ga gb)))
                              (addrs (append (mapcar #'car sa) (mapcar #'car sb))))
                         (flet ((final-byte (writes g addr)
                                  (let ((cur (mem-value 8 addr nil :addr-bits addr-bits :space spa)))
                                    (dolist (wb writes cur)
                                      (setq cur (bv-mux (aig-and g (bv-eq (car wb) addr)) (cdr wb) cur 9))))))
                           (dolist (p addrs)
                             (setq same (aig-and same (bv-eq (final-byte sa ga p) (final-byte sb gb p)))))
                           (miter (logxor 1 same) pre
                                  :assume-test assume
                                  :sides (lambda () (list (run a nil) (run b t)))))))))))))))

  ;; ---- plans as expressions --------------------------------------------------------

  (defvar *host-trapped* nil
    "set when a tile of a plan run (PLAN-EXPR's :traps) met its trap conditions")

  (defvar *plan-node-count* 0 "the last number PLAN-EXPR gave a plan node")

  (defmacro %plan-node (id form)
    "FORM, plan node number ID's expression (PLAN-EXPR): closed, so the
     prover blasts it once however often the plan uses it"
    (declare (ignore id))
    form)

  (defun plan-expr (plan tiles operand &key (uncovered 0) traps)
    "the expression a PLAN (tile.lisp) computes: each tile's body with its
     operands LET-bound to what its children compute, as the machine sees
     them: (OPERAND kind expr) (a register holds (wrap 64 x), an immediate
     its encoded bits...). TILES: the tile set the plan was made from. A
     static choice (:static test a b) is (if test a b); a branch with no
     cover (nil) is UNCOVERED, 0 for a proof (the guards exclude it). With
     TRAPS, a tile whose trap conditions (its :traps, each 1 when it traps)
     hold sets *HOST-TRAPPED* when the expression runs, and gives 0."
    (let ((memo (make-hash-table :test 'eq)) (uses (make-hash-table :test 'eq)))
    (labels ((count-uses (p)
               (cond ((or (null p) (member (car p) '(:leaf :call))) nil)
                     ((= (incf (gethash p uses 0)) 1)
                      (if (eq (car p) :static)
                          (progn (count-uses (third p)) (count-uses (fourth p)))
                          (mapc #'count-uses (cddddr p))))))
             (expr (plan)
               (cond
                 ((null plan) uncovered)
                 ((eq (car plan) :leaf) (second plan))
                 ((eq (car plan) :call) plan)
                 ;; a node the plan uses twice (the same list: a cover's memo
                 ;; gives one plan to equal values) is one expression, marked
                 ;; so the prover blasts it once
                 ((< (gethash plan uses 0) 2)
                  (if (eq (car plan) :static)
                      `(if ,(second plan) ,(expr (third plan)) ,(expr (fourth plan)))
                      (tile-expr plan)))
                 ((gethash plan memo))
                 (t
                  (setf (gethash plan memo)
                        `(%plan-node ,(incf *plan-node-count*)
                                     ,(if (eq (car plan) :static)
                                          `(if ,(second plan) ,(expr (third plan)) ,(expr (fourth plan)))
                                          (tile-expr plan)))))))
             (tile-expr (plan)
                  (when (eq (second plan) :when)
                    (return-from tile-expr
                      `(if (/= (wrap 32 ,(funcall operand :i64 (expr (fifth plan)))) 0)
                           ,(expr (sixth plan))
                           nil)))
                  (let ((tile (find (second plan) tiles :key (lambda (x) (getf x :op)) :test #'equal)))
                    (unless tile (throw 'unprovable (list :unsupported (format nil "no tile ~S" (second plan)))))
                    ;; a space operand names a memory, it is no value: written into the body
                    (let ((body (sublis (loop for p in (getf tile :params)
                                              for k in (fourth plan)
                                              for c in (cddddr plan)
                                              when (eq k :space)
                                                collect (cons p (expr c)))
                                        (getf tile :body))))
                      `(let ,(loop for p in (getf tile :params)
                                   for k in (fourth plan)
                                   for c in (cddddr plan)
                                   unless (eq k :space)
                                     collect (list p (funcall operand k (expr c))))
                         ;; where the tile traps it gives no value (a division by zero has none): 0
                         ,(if (and traps (getf tile :traps))
                              `(if (or ,@(mapcar (lambda (tr) `(= ,tr 1)) (getf tile :traps)))
                                   (progn (setq *host-trapped* t) 0)
                                   ,body)
                              body))))))
      (count-uses plan)
      (expr plan))))


  ;; ---- reports ---------------------------------------------------------------------

  (defun print-no-trap-report (title rows)
    "of ROWS ((name status microseconds no-trap) ...: PROVE-INSN-PAIR's), those whose plan holds a tile that can trap
     itself: each not proved to trap only where the guest does, then the counts; nothing when there is none"
    (let ((rows (remove nil rows :key #'fourth)) (*print-pretty* nil))
      (dolist (r rows)
        (unless (eq (car (fourth r)) :proved)
          (format t "~(~A~): that its tiles trap only where the guest does: ~(~A~) ~S~%" (first r) (car (fourth r))
                  (find-if-not #'keywordp (cdr (fourth r))))))
      (when rows
        (format t "~A: ~D plans with a tile that can trap, ~D proved to trap only where the guest does~%"
                title (length rows) (count :proved rows :key (lambda (r) (car (fourth r))))))))

  (defun prove-report (title rows)
    "ROWS: ((name status microseconds) ...); prints formal SAT (:proved) vs
     sample-checked (:sampled) rows and counts (times only with --set prove-times=1)"
    (let ((times (%setting-safe "prove-times")) (*print-pretty* nil))
      (dolist (r rows)
        (let* ((st (second r))
               (kind (prove-proof-kind st))
               (sampled-p (eq kind :sampled)))
          (format t "~(~A~): ~(~A~)~@[~A~]~@[ ~A~]~@[, :assume ~(~S~)~]~@[, ~A~]~@[, by the exact cases: ~{~A~^, ~}~]~@[ ~Dus~]~%"
                  (first r) (car st) (and sampled-p " [sampled]")
                  (and (member (car st) '(:refuted :unsupported :unknown)) (second st)
                       (format nil "~S" (second st)))
                  (and (eq (car st) :proved) (getf (cdr st) :assume))
                  (cond ((eq (car st) :proved) (getf (cdr st) :lemma))
                        ((and (eq (car st) :refuted) (getf (cddr st) :values))
                         (refuted-values-text (cddr st)))
                        ((and (eq (car st) :refuted) (getf (cddr st) :unpaired))
                         (format nil "~A~@[; not run there: ~A~]" (float-unpaired-text (getf (cddr st) :unpaired))
                                 (getf (cddr st) :not-run))))
                  ;; each with its samples of this run (FEXACT-CHECK)
                  (and (eq (car st) :proved)
                       (mapcar (lambda (c) (let ((e (cdr (assoc c *fexact-checked* :test #'string=))))
                                             (if e (format nil "~A (0 of ~D sampled differ)" c (cdr e)) c)))
                               (getf (cdr st) :exact)))
                  (and times (third r)))))
      (let* ((n-proved (count :proved rows :key #'caadr))
             (n-sampled (count :sampled rows :key (lambda (r) (prove-proof-kind (second r)))))
             (n-sat (- n-proved n-sampled)))
        (format t "~A: ~D coverings, ~D proved~@[~A~], ~D refuted, ~D unknown, ~D unsupported~@[, ~D ms~]~%"
                title (length rows) n-proved
                (and (> n-sampled 0) (format nil " (~D SAT, ~D sampled)" n-sat n-sampled))
                (count :refuted rows :key #'caadr)
                (count :unknown rows :key #'caadr) (count :unsupported rows :key #'caadr)
                (and times (round (reduce #'+ (mapcar #'third rows)) 1000))))
      (print-no-trap-report title rows)))

  (defun %setting-safe (name)
    "ctil's --set NAME=VALUE, or nil (ECL has no settings)"
    #+ctil (%setting name)
    #-ctil (declare (ignore name))
    #-ctil nil)

  (defmacro timed (&body body)
    "-> BODY's value and the microseconds it took"
    (let ((t0 (gensym "T")))
      `(let ((,t0 (get-internal-real-time)))
         (values (progn ,@body)
                 (round (* (- (get-internal-real-time) ,t0) 1000000) internal-time-units-per-second))))))

;;; ---- a configuration searched and proved ---------------------------------------------------------
;;;
;;; A fixed-function unit of a host (a blend unit: its equation, factors, constants) is a family of
;;; expressions, one for each configuration. CONFIG-MATCH finds the configuration whose expression is the
;;; guest's, over the finite domain of the guest's inputs (fields of a few bits each):
;;;
;;;   1. samples: 16 points of the domain (its corners, then a 32-bit LCG's picks), then every point
;;;   2. proof: PROVE-SAME of the guest's expression and the configuration's (by SAT). Where the prover
;;;      cannot take a form (a float's conversion) and the domain is every value of the inputs
;;;      (EXHAUSTIVE), step 1 has compared the two on every input: that is the proof (by exhaustion)
;;;
;;; The host's code gives the configurations in its order of preference, and may prune them with the
;;; check it is given (OK: a configuration's values against the guest's on some points). Used by the
;;; PICA's blend (pica.lisp) and the SGX's (src/isa/gxm/blend.lisp); nothing here knows a unit.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(config-match config-samples))

  (defun config-samples (domain)
    "16 points of DOMAIN: its corners, then a 32-bit LCG's picks"
    (let ((n (length domain)) (x 12345) (out nil))
      (push (first domain) out)
      (push (car (last domain)) out)
      (dotimes (i 14 (nreverse out))
        (setq x (logand (+ (* x 1103515245) 12345) #xFFFFFFFF))
        (push (nth (mod (ash x -8) n) domain) out))))

  (defun config-match (guest host vars configs &key fields domain assume exhaustive (prove t))
    "the first configuration CONFIGS gives whose expression equals GUEST: GUEST an expression of FIELDS
     ((name . width) ...), HOST a function of a configuration (one value, or symbol, for each of VARS) ->
     its expression of the same fields, DOMAIN the points (lists of FIELDS' values) the two must agree on,
     ASSUME what holds there (a test, or nil), EXHAUSTIVE: DOMAIN is every value of the fields. CONFIGS is
     a function of OK (points configuration -> does the configuration give the guest's values on the
     points) and TRY: it calls TRY on each configuration (a list of VARS' values) in order. -> (:exact
     configuration :by :sat or :exhaustion :tried n) or (:none :tried n): TRIED the configurations given
     to the proof. PROVE nil: no SAT (forms the prover does not take), EXHAUSTIVE's comparison the proof"
    (let* ((names (mapcar #'car fields))
           (samples (config-samples domain))
           (gfn (eval `(function (lambda ,names (declare (ignorable ,@names)) ,guest))))
           (hfn (eval `(function (lambda (,@names ,@vars) (declare (ignorable ,@names ,@vars))
                                   ,(apply host vars)))))
           (want (make-hash-table :test #'equal))
           (tried 0))
      (dolist (p domain) (setf (gethash p want) (apply gfn p)))
      (labels ((ok (points config)
                 (dolist (p points t)
                   (unless (eql (apply hfn (append p config)) (gethash p want))
                     (return nil))))
               (try (config)
                 (when (and (ok samples config) (ok domain config))
                   (incf tried)
                   (let ((r (if prove (prove-same guest (apply host config) :fields fields :assume assume) '(:unsupported))))
                     (cond ((eq (car r) :proved)
                            (throw 'config-match (list :exact config :by :sat :tried tried)))
                           ((and exhaustive (member (car r) '(:unsupported :unknown)))
                            (throw 'config-match (list :exact config :by :exhaustion :tried tried))))))))
        (catch 'config-match
          (funcall configs #'ok #'try)
          (list :none :tried tried))))))
