;;;; host.lisp - an ISA written with definsn as a host: its instructions as tiles, one normal form by register width.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host whose instructions are DEFINSNs (MIPS, RV64 ...) needs no table of
;;;; its own: an instruction that writes one register field, or memory and
;;;; nothing else (INSN-RESULT, from the guest front's writes), is a tile
;;;; whose operands are its register fields (:i64) and its other fields
;;;; (immediates, (:field w)), and whose body is that write's value in the
;;;; normal form below. Its trap conditions come with it (a tile that can trap
;;;; costs 2, the others 1, until the host has a cost model).
;;;;
;;;; A second register class: an ISA's file declared :role :fpr (DEFREGS; the
;;;; Alpha's F0-F31) is read and written as (:rf F n). Its registers are
;;;; operands too: a field read or written as (:rf F f) is a register field
;;;; (guest.lisp), a tile's operand or result of kind :fpr, a leaf (:rf F f)
;;;; of the guest. An ISA without such a file sees no change.
;;;;
;;;; The normal form: a register value is (wrap W x), W the width of the GPR
;;;; file's slot (guest-uwidth-leaf); wraps and sign extensions that cannot
;;;; change what is read are dropped (WIDTH-TIDY), as SIMP does, until neither
;;;; changes it. Guest values compared with these tiles are put in the same
;;;; form.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-gpr-width host-gpr-storage fpr-file-name fpr-place-p operand-file operand-files file-place-p file-kind insn-results insn-projection-tiles insn-projections tree-has reads-other-state-p width-normal width-tidy insn-result insn-tile insn-tiles
            insn-leaf-p insn-tile-cost insn-operand-value insn-host le-mem le-store
            word-mem word-store word-mem-bytes word-memory-tiles word-host-alternatives narrow-masks cc-candidates))

  ;; ---- an x86 host's accesses to guest memory ------------------------------------
  ;; x86-64 (x86.lisp) and IA-32 (i386.lisp) read and write guest memory the
  ;; same way: little-endian, at membase + the 32-bit offset the core's host
  ;; map gives (src/core/mem.lisp, HOST-EA). (le-mem w a) is the w-bit
  ;; little-endian value at offset A, (le-store w a v) writes one; the
  ;; prover, the e-graph and the synthesis know them by these names. The
  ;; host's memory read is an N-bit value (UWIDTH).

  (pushnew 'le-mem *sized-forms*)

  (defun le-mem (w a)
    "the W-bit little-endian value at guest address A (verification)"
    (let ((v 0))
      (dotimes (i (floor w 8) v)
        (setq v (logior v (ash (mem-read 8 (+ a i)) (* 8 i)))))))

  (defun le-store (w a v)
    "write V's low W bits little-endian at guest address A (verification)"
    (dotimes (i (floor w 8) nil)
      (mem-write 8 (+ a i) (ldb (byte 8 (* 8 i)) v))))

  ;; ---- a word-addressed host's accesses to guest memory ----------------------------
  ;; A word-addressed host (CDC 6600 60-bit words, CDC 1604 48-bit words, PDP-10 36-bit
  ;; words ...) packs K guest bytes into the low 8*K bits of each W-bit host word in byte
  ;; order ORDER (:le or :be). (word-mem w k order wa) reads the W-bit word at word index
  ;; WA and (word-store w k order wa v) writes its low 8*K bits back. Sub-word guest loads
  ;; and stores lower to shift/mask reads and read-modify-write stores in HOST-MEMORY-MODEL
  ;; (tile.lisp), covered by the host's own DEFINSN tiles and proved against guest byte
  ;; memory in prove.lisp.

  (pushnew 'word-mem *sized-forms*)

  (defun word-mem-bytes (w)
    "default guest bytes packed per W-bit host word: the largest power of 2 at most floor(W / 8)"
    (let ((b (floor w 8)))
      (if (<= b 1) 1 (ash 1 (1- (integer-length b))))))

  (defun word-mem (w k order wa)
    "read the W-bit host word at word index WA, packing K guest bytes in ORDER (:le or :be) (verification)"
    (declare (ignore w))
    (let ((v 0) (base (* wa k)))
      (dotimes (j k v)
        (let ((pos (if (eq order :be) (- k 1 j) j)))
          (setq v (logior v (ash (mem-read 8 (ldb (byte 32 0) (+ base j))) (* 8 pos))))))))

  (defun word-store (w k order wa val)
    "write the low 8*K bits of W-bit host word VAL to word index WA in ORDER (verification)"
    (declare (ignore w))
    (let ((base (* wa k)))
      (dotimes (j k nil)
        (let ((pos (if (eq order :be) (- k 1 j) j)))
          (mem-write 8 (ldb (byte 32 0) (+ base j)) (ldb (byte 8 (* 8 pos)) val))))))

  (defun word-memory-tiles (memory load-op store-op)
    "word-load and word-store tiles for a host table whose :memory plist MEMORY declares :word-bits,
     backed by host instructions LOAD-OP and STORE-OP"
    (destructuring-bind (&key ((:order horder) :le) (read 'word-mem) (write 'word-store)
                              word-bits word-bytes &allow-other-keys)
        memory
      (let ((k (or word-bytes (word-mem-bytes word-bits))))
        (list (list :op (list :word-load load-op) :rkind :i64
                    :params '(addr) :okinds '(:i64)
                    :body `(,read ,word-bits ,k ,horder addr))
              (list :op (list :word-store store-op) :rkind :effect
                    :params '(addr val) :okinds '(:i64 :i64)
                    :body `(,write ,word-bits ,k ,horder addr val))))))

  (defun word-host-alternatives (w)
    "host-neutral algebraic alternatives connecting core byte/halfword/word shifts, masks and sign
     extensions to a W-bit host's circular shifts, arithmetic right shifts, top-bit masks and ANDN"
    (let ((all-ones (1- (ash 1 w))))
      (lambda (expr kind)
        (let ((out nil))
          ;; Secondary register file move (e.g. X -> B on CDC 6600): wrap to the file's width
          (when (and (consp kind) (eq (car kind) :rf) (integerp (third kind))
                     (not (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) (third kind)))))
            (let ((u (uwidth expr)))
              (when (and u (<= u (third kind)))
                (push `(wrap ,(third kind) ,expr) out))))
          (when (integerp expr)
            ;; Low-n-bit constant mask (2^n - 1, 0 < n < W) as complement of a top-(W-n)-bit mask
            (when (and (> expr 0) (< expr all-ones) (= (logand expr (1+ expr)) 0))
              (let* ((n (integer-length expr))
                     (top (wrap w (ash (1- (ash 1 (- w n))) n))))
                (when (< n w)
                  (push `(wrap ,w (logxor ,top ,all-ones)) out)))))
          (when (consp expr)
            (case (car expr)
              ;; one bit as 0 or 1 (bit-at x n): shifted down and masked; shifted down alone when it is
              ;; the top bit of x (UWIDTH n + 1)
              (bit-at
               (let ((x (second expr)) (n (third expr)))
                 (when (and (integerp n) (>= n 0) (< n w))
                   (push (if (eql n 0) `(wrap ,w (logand ,x 1)) `(wrap ,w (logand (ash ,x ,(- n)) 1))) out)
                   (when (and (> n 0) (eql (uwidth x) (1+ n)))
                     (push `(ash ,x ,(- n)) out)))))
              (wrap
               (let ((n (second expr)) (x (third expr)))
                 ;; not for a result of a file of n bits (the 6600's B registers): the move above wraps it
                 ;; already, and its mask's move would be masked again, a form that grows without end
                 (when (and (integerp n) (> n 0) (< n w)
                            (not (and (consp kind) (eq (car kind) :rf) (eql (third kind) n))))
                   ;; Low-n-bit wrap via ANDN with a top-(W-n)-bit mask, or via AND with (2^n - 1)
                   (let ((top (wrap w (ash (1- (ash 1 (- w n))) n))))
                     (push `(wrap ,w (logand ,x (logxor ,top ,all-ones))) out))
                   (push `(wrap ,w (logand ,x ,(1- (ash 1 n)))) out)
                   ;; Masked right shift (wrap n (ash y (- s))): arithmetic right shift of W-bit y
                   ;; gives the same low n bits whenever 0 <= s and s + n <= W
                   (when (and (consp x) (eq (car x) 'ash) (= (length x) 3))
                     (let* ((y (second x)) (c (third x))
                            (s (cond ((and (integerp c) (< c 0)) (- c))
                                     ((and (consp c) (eq (car c) '-) (= (length c) 2)) (second c))
                                     (t nil))))
                       (when s
                         (multiple-value-bind (lo hi) (const-range s)
                           (when (and lo (>= lo 0) hi (<= (+ n hi) w))
                             (push `(wrap ,n (wrap ,w (ash (sext ,w ,y) (- ,s)))) out)))))))
                 ;; (wrap W (lognot x)) -> (wrap W (logxor x all-ones))
                 (when (and (eql n w) (consp x) (eq (car x) 'lognot) (= (length x) 2))
                   (push `(wrap ,w (logxor ,(second x) ,all-ones)) out))
                 ;; (wrap W (ash y c)) -> (rotl W y c) when 0 <= c and uwidth(y) + hi(c) <= W
                 (when (and (eql n w) (consp x) (eq (car x) 'ash) (= (length x) 3))
                   (let ((y (second x)) (c (third x)))
                     (multiple-value-bind (lo hi) (const-range c)
                       (let ((uy (uwidth y)))
                         (when (and uy lo (>= lo 0) hi (<= (+ uy hi) w))
                           (push `(rotl ,w ,y ,c) out))))))
                 ;; (wrap W (sext m y)) -> rotate-left (W - m) then arithmetic right shift (W - m)
                 (when (and (eql n w) (consp x) (eq (car x) 'sext) (= (length x) 3)
                            (integerp (second x)) (> (second x) 0) (< (second x) w))
                   (let* ((m (second x)) (y (third x)) (sh (- w m)))
                     (when (and (consp y) (eq (car y) 'wrap) (eql (second y) m))
                       (push `(wrap ,w (sext ,m ,(third y))) out))
                     (when (and (consp y) (eq (car y) 'ash) (= (length y) 3))
                       (let* ((ay (second y)) (ac (third y))
                              (s (cond ((and (integerp ac) (< ac 0)) (- ac))
                                       ((and (consp ac) (eq (car ac) '-) (= (length ac) 2)) (second ac))
                                       (t nil))))
                         (when s
                           (multiple-value-bind (lo hi) (const-range s)
                             (when (and lo (>= lo 0) hi (<= (+ m hi) w))
                               (push `(wrap ,w (sext ,m (wrap ,w (ash (sext ,w ,ay) (- ,s))))) out))))))
                     (push `(wrap ,w (ash (sext ,w (rotl ,w ,y ,sh)) (- ,sh))) out)))
                 ;; (wrap W (logand a (wrap W (lognot b)))) -> (wrap W (logand a (logxor b all-ones)))
                 (when (and (eql n w) (consp x) (eq (car x) 'logand) (= (length x) 3))
                   (let ((a (second x)) (b (third x)))
                     (when (and (consp b) (eq (car b) 'wrap) (eql (second b) w)
                                (consp (third b)) (eq (car (third b)) 'lognot) (= (length (third b)) 2))
                       (push `(wrap ,w (logand ,a (logxor ,(second (third b)) ,all-ones))) out))
                     (when (and (consp a) (eq (car a) 'wrap) (eql (second a) w)
                                (consp (third a)) (eq (car (third a)) 'lognot) (= (length (third a)) 2))
                       (push `(wrap ,w (logand ,b (logxor ,(second (third a)) ,all-ones))) out))))))
              (logand
               (when (= (length expr) 3)
                 (let ((a (second expr)) (b (third expr)))
                   (when (and (consp b) (eq (car b) 'wrap) (eql (second b) w)
                              (consp (third b)) (eq (car (third b)) 'lognot) (= (length (third b)) 2))
                     (push `(wrap ,w (logand ,a (logxor ,(second (third b)) ,all-ones))) out))
                   (when (and (consp a) (eq (car a) 'wrap) (eql (second a) w)
                              (consp (third a)) (eq (car (third a)) 'lognot) (= (length (third a)) 2))
                     (push `(wrap ,w (logand ,b (logxor ,(second (third a)) ,all-ones))) out)))))
              (ash
               (when (= (length expr) 3)
                 (let ((x (second expr)) (c (third expr)))
                   ;; Left shift without overflow past W bits -> circular left shift (rotl W x c)
                   (multiple-value-bind (lo hi) (const-range c)
                     (let ((ux (uwidth x)))
                       (when (and ux lo (>= lo 0) hi (<= (+ ux hi) w))
                         (push `(rotl ,w ,x ,c) out))))
                   ;; Logical right shift of an unsigned (< W)-bit value -> W-bit arithmetic right shift
                   (let ((s (cond ((and (integerp c) (< c 0)) (- c))
                                  ((and (consp c) (eq (car c) '-) (= (length c) 2)) (second c))
                                  (t nil))))
                     (when s
                       (let ((ux (uwidth x)))
                         (multiple-value-bind (lo hi) (const-range s)
                           (when (and ux (< ux w) lo (>= lo 0) hi (< hi w))
                             (push `(wrap ,w (ash (sext ,w ,x) (- ,s))) out)))))))))
              (sext
               (let ((n (second expr)) (x (third expr)))
                 (when (and (integerp n) (> n 0) (< n w))
                   ;; Drop redundant inner (wrap n ...) before sign extension
                   (when (and (consp x) (eq (car x) 'wrap) (eql (second x) n))
                     (push `(sext ,n ,(third x)) out))
                   ;; Sign-extended right shift (sext n (ash y (- s))) where 0 <= s and s + n <= W:
                   ;; arithmetic right shift of W-bit y gives the same low n bits
                   (when (and (consp x) (eq (car x) 'ash) (= (length x) 3))
                     (let* ((y (second x)) (c (third x))
                            (s (cond ((and (integerp c) (< c 0)) (- c))
                                     ((and (consp c) (eq (car c) '-) (= (length c) 2)) (second c))
                                     (t nil))))
                       (when s
                         (multiple-value-bind (lo hi) (const-range s)
                           (when (and lo (>= lo 0) hi (<= (+ n hi) w))
                             (push `(sext ,n (wrap ,w (ash (sext ,w ,y) (- ,s)))) out))))))
                   ;; Sign-extend n bits via rotate-left (W - n) then arithmetic right shift (W - n)
                   (let ((sh (- w n)))
                     (push `(wrap ,w (ash (sext ,w (rotl ,w ,x ,sh)) (- ,sh))) out)))))))
          (nreverse out)))))


  ;; what every host layer reads of a tile's body: the operand wraps it may leave out, the widths an operand
  ;; is read at, and the canonical comparisons of two operands (host-x86.lisp's flag pairs, a64.lisp's)

  (defun strip-operand-wraps (e ops)
    "drop (wrap w o) of an operand O where only its low w bits are used
     anyway (under a (wrap v ...), v <= w, through modular operations)"
    (labels ((walk (x m)
               (cond ((atom x) x)
                     ((and (eq (car x) 'wrap) (integerp (second x)) (symbolp (third x))
                           (member (third x) ops) m (<= m (second x)))
                      (third x))
                     ((and (eq (car x) 'wrap) (integerp (second x)))
                      (list 'wrap (second x) (walk (third x) (if m (min m (second x)) (second x)))))
                     ((member (car x) '(+ - * logand logior logxor lognot))
                      (cons (car x) (mapcar (lambda (y) (walk y m)) (cdr x))))
                     ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                      (list 'ash (walk (second x) m) (third x)))
                     (t (cons (car x) (mapcar (lambda (y) (walk y nil)) (cdr x)))))))
      (walk e nil)))

  (defun cc-candidates (x y w)
    "canonical comparisons of operands X and Y read at width W"
    (let* ((a `(wrap ,w ,x)) (b `(wrap ,w ,y)) (sa `(sext ,w ,a)) (sb `(sext ,w ,b)) (ab `(logand ,a ,b)))
      (list `(< ,sa ,sb) `(<= ,sa ,sb) `(> ,sa ,sb) `(>= ,sa ,sb)
            `(< ,a ,b) `(<= ,a ,b) `(> ,a ,b) `(>= ,a ,b) `(= ,a ,b) `(/= ,a ,b)
            `(= ,ab 0) `(/= ,ab 0) `(< (sext ,w ,ab) 0) `(>= (sext ,w ,ab) 0)
            `(= (bit-at ,a (logand ,y ,(1- w))) 1) `(= (bit-at ,a (logand ,y ,(1- w))) 0))))

  (defun x86-cc-candidates (x y w)
    "compatibility alias for CC-CANDIDATES"
    (cc-candidates x y w))

  (defun modular-only-p (var form &optional (max-width 64))
    "is every use of VAR in FORM under (wrap w ...) or (sext w ...) (w <=
     MAX-WIDTH) through + - *, the logic operations and left shifts only?
     A sign extension from bit w reads the low w bits alone, as a wrap
     does (MOVSXD's (sext 32 v))"
    (labels ((walk (x modular)
               (cond ((eq x var) modular)
                     ((atom x) t)
                     ((and (member (car x) '(wrap sext)) (integerp (second x)) (<= (second x) max-width))
                      (walk (third x) t))
                     ((member (car x) '(+ - * logand logior logxor lognot))
                      (every (lambda (y) (walk y modular)) (cdr x)))
                     ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                      (walk (second x) modular))
                     (t (every (lambda (y) (walk y nil)) (cdr x))))))
      (walk form nil)))

  (defun modular-width (var form)
    "w when every use of VAR in FORM is under a (wrap v ...), v <= w, through
     + - *, the logic operations and left shifts only (the largest such v);
     else nil"
    (let ((most 0))
      (labels ((walk (x m)
                 (cond ((eq x var) (if m (progn (setq most (max most m)) t) nil))
                       ((atom x) t)
                       ((and (eq (car x) 'wrap) (integerp (second x)))
                        (walk (third x) (if m (min m (second x)) (second x))))
                       ((member (car x) '(+ - * logand logior logxor lognot))
                        (every (lambda (y) (walk y m)) (cdr x)))
                       ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                        (walk (second x) m))
                       (t (every (lambda (y) (walk y nil)) (cdr x))))))
        (and (walk form nil) (> most 0) most))))

  (defun signed-only-p (var w form)
    "is every use of VAR in FORM as (sext W VAR)?"
    (cond ((eq form var) nil)
          ((atom form) t)
          ((and (eq (car form) 'sext) (eql (second form) w) (eq (third form) var)) t)
          (t (every (lambda (y) (signed-only-p var w y)) (cdr form)))))

  (defun tree-has (x tree)
    "does TREE contain X (EQUAL)?"
    (or (equal x tree) (and (consp tree) (some (lambda (y) (tree-has x y)) tree))))

  (defun fpr-file-name (isa)
    "the name of ISA's second register class, its DEFREGS file :role :fpr, or nil"
    (let ((f (and isa (find :fpr (core::find-regs isa) :key #'core::rf-role))))
      (and f (core::rf-name f))))

  (defun fpr-place-p (x isa)
    "is X a register of ISA's :fpr file numbered by a field, (:rf F f)?"
    (let ((name (fpr-file-name isa)))
      (and name (consp x) (eq (car x) :rf) (eq (second x) name) (consp (cddr x))
           (symbolp (third x)) (third x) (null (cdddr x)))))

  (defun operand-file (name isa)
    "ISA's register file NAME when it is a class of operands besides the GPRs: a file with storage of its own,
     not the :gpr file (the :fpr file; under *SX-STATE-VIEW* also one of no role: the CDC 6600's A and B),
     else nil"
    (let ((f (and isa (core::find-regs isa nil)
                  (find name (core::find-regs isa nil) :key #'core::rf-name))))
      (and f (not (eq (core::rf-role f) :gpr)) (not (core::rf-view-p f))
           (or *sx-state-view* (eq (core::rf-role f) :fpr))
           f)))

  (defun operand-files (isa)
    "the names of ISA's operand files besides the GPRs (OPERAND-FILE), in DEFREGS order"
    (loop for f in (core::find-regs isa nil)
          when (operand-file (core::rf-name f) isa) collect (core::rf-name f)))

  (defun file-place-p (x isa)
    "is X a register of one of ISA's operand files (OPERAND-FILE) numbered by a field, (:rf F f)?"
    (and (consp x) (eq (car x) :rf) (consp (cdr x)) (symbolp (second x)) (consp (cddr x))
         (symbolp (third x)) (third x) (null (cdddr x)) (operand-file (second x) isa) t))

  (defun file-kind (name isa)
    "the operand kind of a register of ISA's operand file NAME: :fpr for its :fpr file (64 bits, as before),
     (:rf NAME width) for another, its registers WIDTH bits wide"
    (let ((f (operand-file name isa)))
      (if (eq (core::rf-role f) :fpr)
          :fpr
          (list :rf name (let ((core::*isa-context* isa)) (core::static-value (core::rf-width f) nil))))))

  (defun reads-other-state-p (x &optional isa)
    "does X read a register other than a GPR ((:rf F ...), (:flag F ...)),
     which tiles do not carry as operands? With ISA, a register of one of its
     operand files numbered by a field (FILE-PLACE-P) is an operand, not other state"
    (and (consp x) (not (eq (car x) 'quote))
         (not (file-place-p x isa))
         (or (member (car x) '(:rf :flag)) (some (lambda (y) (reads-other-state-p y isa)) x))))

  (defun strip-low (x n)
    "X with the wraps and sign extensions of width >= N removed where only
     X's low N bits are read: through + - * and the logic operations and
     left shifts by a count that is never negative (a constant, or one whose
     range CONST-RANGE knows: MIPS's SWR shifts by 8 times a byte lane)"
    (cond ((atom x) x)
          ((and (member (car x) '(wrap sext)) (integerp (second x)) (>= (second x) n))
           (strip-low (third x) n))
          ((member (car x) '(+ - * logand logior logxor lognot))
           (cons (car x) (mapcar (lambda (y) (strip-low y n)) (cdr x))))
          ((and (eq (car x) 'ash) (let ((lo (const-range (third x)))) (and lo (>= lo 0))))
           (list 'ash (strip-low (second x) n) (third x)))
          (t x)))

  (defun width-tidy (x)
    "X with the wraps and sign extensions that cannot change their value
     dropped, bottom up (under *UWIDTH-LEAF*)"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'width-tidy (cdr x)))))
               (cond ((and (member (car x) '(wrap sext)) (integerp (second x)))
                      (let* ((n (second x)) (y (strip-low (third x) n)) (w (uwidth y)))
                        (cond ((and (eq (car x) 'sext) w (< w n)) y)
                              ((and (eq (car x) 'wrap) w (<= w n)) y)
                              (t (list (car x) n y)))))
                     (t x))))))

  (defun narrow-masks (x)
    "X with every (logand (wrap w v) m), m = 2^k - 1, written (wrap (min w k)
     v): the same value (the vocabulary's identity), in the spelling a
     guest's field of k bits has ((wrap 5 rs), a MIPS shift count), so that
     a tile reading a count as x86's SHL r/m32, CL does ((logand (wrap 8
     cl) 31)) matches it"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'narrow-masks (cdr x)))))
               (if (and (eq (car x) 'logand) (= (length x) 3) (integerp (third x)) (> (third x) 0)
                        (= (logand (third x) (1+ (third x))) 0)
                        (consp (second x)) (eq (car (second x)) 'wrap) (integerp (second (second x))))
                   (list 'wrap (min (second (second x)) (integer-length (third x))) (third (second x)))
                   x)))))

  (defun gpr-slot-width (insn)
    (funcall (guest-uwidth-leaf insn) '(:reg 0)))

  (defun result-key (w isa)
    "the key of the write W as a result reads it: (:rf F f) for a write of
     one of ISA's operand files ((:place (:rf F f)), FILE-PLACE-P), else W's own key"
    (let ((k (car w)))
      (if (and (consp k) (eq (car k) :place)
               (or (file-place-p (second k) isa)
                   ;; a slot (a scalar field of the state, the next pc: symexec's (:slot s))
                   (and (consp (second k)) (eq (car (second k)) :slot))))
          (second k)
          k)))

  (defun result-key-p (key e)
    "is KEY, with value E, a result a tile can be: a GPR, a register of
     another operand file (RESULT-KEY), a slot (the next pc, a scalar field), or a store"
    (or (and (eq (car key) :reg) (symbolp (second key)))
        (eq (car key) :rf)
        (eq (car key) :slot)
        (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))

  (defun width-normal (e insn &optional key)
    "E, a register value or a store (mem-write n a v) of INSN, in normal form:
     a GPR is its slot's width (and so the :fpr file's), a register of another operand file KEY ((:rf F f))
     its file's width, a field of INSN as wide as it is"
    (let ((*uwidth-leaf* (guest-uwidth-leaf insn)))
      (flet ((norm (x) (let ((y (simp (width-tidy (simp x)))))
                         (loop for z = (simp (width-tidy y)) until (equal z y) do (setq y z))
                         y)))
        (let ((k (and (consp key) (eq (car key) :rf) (file-kind (second key) (insn-isa insn))))
              (sw (and (consp key) (eq (car key) :slot) (cdr (assoc (second key) (guest-slots (insn-isa insn)))))))
          (cond ((and (consp e) (eq (car e) 'mem-write))
                 (list (first e) (second e) (norm (third e)) (norm `(wrap ,(second e) ,(fourth e)))))
                ((consp k) (norm `(wrap ,(third k) ,e)))
                (sw (norm `(wrap ,sw ,e)))
                (t (norm `(wrap ,(gpr-slot-width insn) ,e))))))))

  (defun latest-writes (w)
    "W (symexec's writes, latest first) with each place's latest write only: what the place holds after the
     instruction (a later write's value already reads an earlier one's)"
    (let ((seen nil))
      (loop for x in w
            unless (member (car x) seen :test #'equal)
              collect (progn (push (car x) seen) x))))

  (defun insn-result (insn)
    "-> the key of INSN's one write ((:reg f), (:rf F f) of the :fpr file, or
     (:effect mem-write)), its value, and the trap conditions (GUEST-WRITES
     with the traps apart); nil when it writes anything else, or reads a
     register other than a GPR or the :fpr file's"
    (multiple-value-bind (w0 traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let* ((w (latest-writes w0))
             (isa (insn-isa insn)) (key (and w (result-key (first w) isa))) (e (cdr (first w))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (reads-other-state-p e isa)) (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                   (result-key-p key e))
          (values key e traps)))))

  (defun insn-tile (insn &optional (result #'insn-result))
    "the tile of INSN (a DEFINSN instruction of a host), or nil; RESULT
     gives its one write (INSN-RESULT, or a host layer's own)"
    (multiple-value-bind (key e traps) (funcall result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (isa (insn-isa insn))
               (files (operand-files isa))
               (body (width-normal e insn key))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (regs (loop for f in (insn-fields insn)
                           when (or (tree-has (list :reg (first f)) body) (tree-has (list :reg (first f)) tr))
                             collect (first f)))
               ;; the registers of the other operand files it reads, (field . file), each field once
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) regs))
                                            (find-if (lambda (fl) (or (tree-has (list :rf fl (first f)) body)
                                                                      (tree-has (list :rf fl (first f)) tr)))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs)) (not (assoc (first f) fregs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs))))
          (list :op (insn-name insn)
                :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                :params (append regs (mapcar #'car fregs) (mapcar #'first imms))
                :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis vars body :test #'equal)
                :traps (sublis vars tr :test #'equal))))))

  (defun insn-results (insn)
    "-> ((key . value) ...) of INSN's writes when it has two or more and each is a result (RESULT-KEY-P: a
     register of an operand class, or a store), in the order it makes them, each value in normal form, and its
     trap conditions; nil otherwise (one write is INSN-RESULT's)"
    (multiple-value-bind (w0 traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let ((isa (insn-isa insn)) (w (latest-writes w0)))
        (when (and (>= (length w) 2) (not (member :unknown traps))
                   (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                   (every (lambda (x)
                            (let ((key (result-key x isa)) (e (cdr x)))
                              (and (consp key) (not (eq e :unknown)) (not (reads-other-state-p e isa))
                                   (result-key-p key e))))
                          w))
          (values (mapcar (lambda (x) (let ((key (result-key x isa))) (cons key (width-normal (cdr x) insn key))))
                          (reverse w))
                  traps)))))

  (defun insn-projection-tiles (insn)
    "the tiles of INSN, a host instruction of two or more results (INSN-RESULTS): one per result, its :op
     (name . k), all of them with the same parameters (what any result reads), :projection the results'
     count. A plan takes them together or not at all (PAIR.LISP's JOINT-COVER): the instruction writes
     every one"
    (multiple-value-bind (ws traps) (insn-results insn)
      (when ws
        (let* ((isa (insn-isa insn)) (files (operand-files isa))
               (bodies (mapcar #'cdr ws))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (all (append bodies tr))
               (regs (loop for f in (insn-fields insn)
                           when (some (lambda (b) (tree-has (list :reg (first f)) b)) all) collect (first f)))
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) regs))
                                            (find-if (lambda (fl) (some (lambda (b) (tree-has (list :rf fl (first f)) b)) all))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs)) (not (assoc (first f) fregs))
                                     (some (lambda (b) (tree-has (first f) b)) all))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
               (params (append regs (mapcar #'car fregs) (mapcar #'first imms)))
               (okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                               (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                               (mapcar (lambda (f) (list :field (third f))) imms))))
          (loop for (key . body) in ws for k from 0
                collect (list :op (cons (insn-name insn) k)
                              :rkind (cond ((eq (car key) :effect) :effect)
                                           ((eq (car key) :rf) (file-kind (second key) isa))
                                           (t :i64))
                              :key key :projection (length ws)
                              :params params :okinds okinds
                              :body (sublis vars body :test #'equal)
                              :traps (sublis vars tr :test #'equal)))))))

  (defvar *insn-tiles* (make-hash-table :test 'eq) "an ISA -> its tiles")

  (defun insn-tiles (isa &optional (result #'insn-result))
    "the tiles of the DEFINSN ISA ISA (a MIPS model, RV64 ...), each
     instruction's write as RESULT gives it (INSN-TILE)"
    (or (gethash isa *insn-tiles*)
        (setf (gethash isa *insn-tiles*)
              (remove nil (mapcar (lambda (i) (insn-tile i result)) (isa-insn-list isa))))))

  (defvar *insn-projections* (make-hash-table :test 'eq) "an ISA -> its INSN-PROJECTION-TILES, all instructions'")

  (defun insn-projections (isa)
    "the projection tiles of every instruction of ISA with two or more results (INSN-PROJECTION-TILES), apart
     from its tiles: no cover takes one alone"
    (or (gethash isa *insn-projections*)
        (setf (gethash isa *insn-projections*)
              (loop for i in (isa-insn-list isa) append (insn-projection-tiles i)))))

  (defun insn-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: a register for :i64; for (:field w) a
     guest field of at most w bits (FIELDS: ((name . width) ...)) or a
     constant in [0, 2^w)"
    (cond ((eq kind :i64) (and (consp expr) (or (eq (car expr) :reg)
                                                ;; a register of the guest's own (a slot: the 6502's S, a flag
                                                ;; as a register, front.lisp), held in a host register as a
                                                ;; GPR is (the bind target keeps it to the host's width)
                                                (and (eq (car expr) :slot) (uwidth expr) t))))
          ;; the :fpr file's register numbered by a field (header)
          ((eq kind :fpr) (and (consp expr) (eq (car expr) :rf) (consp (cddr expr)) (symbolp (third expr))))
          ;; another operand file's register numbered by a field (FILE-KIND: (:rf F width))
          ((and (consp kind) (eq (car kind) :rf))
           (and (consp expr) (eq (car expr) :rf) (eq (second expr) (second kind)) (consp (cddr expr))
                (symbolp (third expr))))
          ((and (consp kind) (eq (car kind) :field))
           (or (and (integerp expr) (<= 0 expr) (< expr (ash 1 (second kind))))
               (and (symbolp expr) (let ((w (cdr (assoc expr fields)))) (and w (<= w (second kind)))))))
          (t nil)))

  (defun insn-operand-value (kind x)
    "operand X as a DEFINSN host's tile sees it, for an operand of KIND
     (PLAN-EXPR's OPERAND): a register its 64 bits, a field of w bits its
     low w bits"
    (cond ((member kind '(:i64 :fpr)) `(wrap 64 ,x))
          ((and (consp kind) (eq (car kind) :rf)) `(wrap ,(third kind) ,x))
          ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
          (t x)))

  (defun insn-tile-cost (isa)
    "the cost of a tile of ISA while it has no cost model: 1, 2 for one that
     can trap"
    (lambda (op kind)
      (declare (ignore kind))
      (let ((tl (find op (insn-tiles isa) :key (lambda (x) (getf x :op)))))
        (if (and tl (getf tl :traps)) 2 1))))

  ;; ---- a DEFINSN host's width facts -------------------------------------------------
  ;; What a host table states about its registers' width (x86.lisp and a64.lisp by hand, for 64 bits) comes
  ;; here from the ISA's own DEFREGS: an operand of kind :i64 is a register of the :gpr file, which holds W bits
  ;; (FILE-VALUE-WIDTH: 64 on RV64, 60 on the CDC 6600, 16 on the PDP-11). Its tiles' bodies are already in
  ;; those terms (WIDTH-NORMAL reads the same width). A guest value bound to such an operand must fit in W bits,
  ;; or the tile must read it only modulo 2^m, m <= W, or only as a signed W-bit value: the register then holds
  ;; (wrap W value). Anything wider is refused.

  (defun host-gpr-width (isa)
    "the bits a :gpr register of the DEFINSN ISA ISA holds, nil when it has no such file"
    (let ((f (find :gpr (core::find-regs isa) :key #'core::rf-role)))
      (and f (file-value-width isa f))))

  (defun host-gpr-storage (isa)
    "the storage bits of ISA's :gpr file, nil when it has no such file"
    (let ((f (find :gpr (core::find-regs isa) :key #'core::rf-role)))
      (and f (or (core::rf-storage f) (file-value-width isa f)))))

  (defun width-bind-target (w &optional (storage w))
    "the bind target (tile.lisp) of a host whose :i64 registers hold W bits (storage STORAGE when
     *GUEST-VALUE-WIDTHS* is nil)"
    (lambda (tile var kind sub)
      (let ((hw (if *guest-value-widths* w storage)))
        (cond ((not (eq kind :i64)) sub)
              ;; a register whose width the pair does not give (or a non-value-width pair whose guest
              ;; GPR value width fits HW, e.g. CDC 6600's 60-bit X registers in 64-bit storage): as it is
              ((and (consp sub) (eq (car sub) :reg)
                    (or (null (uwidth sub))
                        (and (not *guest-value-widths*) *prove-isa*
                             (let ((gw (host-gpr-width *prove-isa*))) (and gw (<= gw hw))))))
               sub)
              ((let ((u (uwidth sub))) (and u (<= u hw))) sub)
              ((let ((m (modular-width var (getf tile :body)))) (and m (<= m hw))) (simp `(wrap ,hw ,sub)))
              ((and (signed-only-p var hw (getf tile :body))
                    (or (not (static-p sub))
                        (multiple-value-bind (lo hi) (const-range sub)
                          (and lo (>= lo (- (ash 1 (1- hw)))) (< hi (ash 1 (1- hw)))))))
               (simp `(wrap ,hw ,sub)))
              (t :reject)))))

  (defun insn-unify-hook (w)
    "unify hook for a DEFINSN host whose :i64 registers hold W bits: matches
     negated immediate fields ((- imm) vs -n), sign-extended immediate fields
     ((sext k imm) and (wrap vw (sext k imm)) vs integer constants), and narrow
     wraps/masks ((wrap k v) and (logand v (2^k - 1)))"
    (labels ((bind-val (var val bindings)
               (let ((b (assoc var bindings)))
                 (cond ((null b) (acons var val bindings))
                       ((equal (cdr b) val) bindings)
                       (t :none))))
             (hook (pattern subject vars bindings)
               (cond
                 ;; (- pat) against a negative integer constant (e.g. SRLI/SRAI's (- shamt) vs -32)
                 ((and (consp pattern) (eq (car pattern) '-) (= (length pattern) 2)
                       (integerp subject) (< subject 0))
                  (let ((pos (- subject)))
                    (if (member (second pattern) vars)
                        (bind-val (second pattern) pos bindings)
                        (hook (second pattern) pos vars bindings))))
                 ;; (sext k var) against a signed k-bit integer constant -> unsigned k-bit field value
                 ((and (consp pattern) (eq (car pattern) 'sext) (= (length pattern) 3)
                       (integerp (second pattern)) (member (third pattern) vars)
                       (integerp subject)
                       (let* ((k (second pattern)) (lim (ash 1 (1- k))))
                         (and (>= subject (- lim)) (< subject lim))))
                  (bind-val (third pattern) (ldb (byte (second pattern) 0) subject) bindings))
                 ;; (wrap vw (sext k var)) against an integer constant representable as a k-bit signed immediate
                 ((and (consp pattern) (eq (car pattern) 'wrap) (= (length pattern) 3)
                       (integerp (second pattern)) (consp (third pattern))
                       (eq (car (third pattern)) 'sext) (= (length (third pattern)) 3)
                       (integerp (second (third pattern))) (member (third (third pattern)) vars)
                       (integerp subject))
                  (let* ((vw (second pattern)) (k (second (third pattern)))
                         (imm (ldb (byte k 0) subject))
                         (sv (if (logbitp (1- k) imm) (- imm (ash 1 k)) imm)))
                    (if (eql (ldb (byte vw 0) sv) subject)
                        (bind-val (third (third pattern)) imm bindings)
                        :none)))
                 ;; (wrap k var) against a value known <= k bits, or (logand sub (2^k - 1))
                 ((and (consp pattern) (eq (car pattern) 'wrap) (= (length pattern) 3)
                       (integerp (second pattern)) (member (third pattern) vars))
                  (let ((k (second pattern)) (var (third pattern)))
                    (cond ((and (integerp subject) (<= 0 subject) (< subject (ash 1 k)))
                           (bind-val var subject bindings))
                          ((and (consp subject) (eq (car subject) 'logand) (= (length subject) 3)
                                (eql (third subject) (1- (ash 1 k)))
                                (let ((u (uwidth (second subject)))) (and u (<= u w))))
                           (bind-val var (second subject) bindings))
                          ((and (not (integerp subject)) (let ((u (uwidth subject))) (and u (<= u k))))
                           (bind-val var subject bindings))
                          (t :none))))
                 ;; (logand var (2^k - 1)) against (wrap k sub), an integer in [0, 2^k), or a value <= k bits
                 ((and (consp pattern) (eq (car pattern) 'logand) (= (length pattern) 3)
                       (member (second pattern) vars)
                       (integerp (third pattern)) (> (third pattern) 0)
                       (= (logand (third pattern) (1+ (third pattern))) 0))
                  (let ((var (second pattern)) (m (third pattern)) (k (integer-length (third pattern))))
                    (cond ((and (integerp subject) (<= 0 subject) (<= subject m))
                           (bind-val var subject bindings))
                          ((and (consp subject) (eq (car subject) 'wrap) (= (length subject) 3)
                                (eql (second subject) k)
                                (let ((u (uwidth (third subject)))) (and u (<= u w))))
                           (bind-val var (third subject) bindings))
                          ((and (not (integerp subject)) (let ((u (uwidth subject))) (and u (<= u k))))
                           (bind-val var subject bindings))
                          (t :none))))
                 (t :none))))
      #'hook))

  (defun insn-alternatives (w)
    "host-width-parameterized alternatives for a DEFINSN host whose :i64
     registers hold W bits, extending VOCABULARY-ALTERNATIVES with terminating
     width narrowing/sign-extension, bitwise complement and comparison identities"
    (let ((all-ones (1- (ash 1 w))))
      (lambda (expr kind)
        (let ((out (vocabulary-alternatives expr kind)))
          (when (and (eq kind :i64) (consp expr))
            ;; (wrap k x) on a wider W-bit host: logical shift-left then shift-right,
            ;; or via W-bit sign-extended k-bit op (matches RV64/LoongArch *W tiles);
            ;; skip when X already fits in k bits, is a nested wrap/logand, or is already a shift-truncate
            (when (and (eq (car expr) 'wrap) (= (length expr) 3)
                       (integerp (second expr)) (< 0 (second expr) w)
                       (not (static-p (third expr)))
                       (let ((x (third expr)))
                         (and (not (and (uwidth x) (<= (uwidth x) (second expr))))
                              (not (and (consp x) (member (car x) '(wrap logand))))
                              (not (and (consp x) (eq (car x) 'ash) (integerp (third x)) (< (third x) 0)
                                        (consp (second x)) (eq (car (second x)) 'wrap))))))
              (let* ((k (second expr)) (x (third expr)) (s (- w k))
                     (xw (if (let ((u (uwidth x))) (and u (<= u w))) x `(wrap ,w ,x))))
                (push `(ash (wrap ,w (ash ,xw ,s)) ,(- s)) out)
                (unless (and (consp x) (member (car x) '(sext wrap lognot)))
                  (push `(ash (wrap ,w (ash (wrap ,w (sext ,k ,x)) ,s)) ,(- s)) out))
                ;; narrow arithmetic right shift on a W-bit host without k-bit SRA:
                ;; sign-extend to W, shift right at W, then truncate back to k via shifts
                (when (and (consp x) (eq (car x) 'ash) (= (length x) 3)
                           (consp (second x)) (eq (car (second x)) 'sext) (eql (second (second x)) k))
                  (push `(ash (wrap ,w (ash (wrap ,w (ash (sext ,w (wrap ,w (sext ,k ,(third (second x)))))
                                                          ,(third x)))
                                            ,s))
                              ,(- s))
                        out))
                ;; narrow complement: XOR with all-ones, or NOR(y, y) once
                (when (and (consp x) (eq (car x) 'lognot) (= (length x) 2))
                  (let ((y (second x)))
                    (push `(wrap ,k (logxor ,y ,(1- (ash 1 k)))) out)
                    (push `(ash (wrap ,w (ash (logxor ,(if (let ((u (uwidth y))) (and u (<= u w))) y `(wrap ,w ,y))
                                                      ,all-ones)
                                              ,s))
                                ,(- s))
                          out)
                    (unless (and (consp y) (eq (car y) 'logior))
                      (push `(wrap ,k (lognot (logior ,y ,y))) out))))))
            ;; full-width complement: XOR with all-ones, or NOR(y, y) once
            (when (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) w)
                       (consp (third expr)) (eq (car (third expr)) 'lognot) (= (length (third expr)) 2))
              (let ((y (second (third expr))))
                (push `(logxor ,y ,all-ones) out)
                (unless (and (consp y) (eq (car y) 'logior))
                  (push `(wrap ,w (lognot (logior ,y ,y))) out))))
            ;; (wrap w (sext k x)) for 0 < k < w: shift-left then arithmetic shift-right, or (+ x 0) once
            (when (and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) w)
                       (consp (third expr)) (eq (car (third expr)) 'sext) (= (length (third expr)) 3)
                       (integerp (second (third expr))) (< 0 (second (third expr)) w)
                       (not (static-p (third (third expr)))))
              (let* ((k (second (third expr))) (x (third (third expr))) (s (- w k)))
                (unless (and (consp x) (eq (car x) 'ash))
                  (push `(wrap ,w (ash (sext ,w (wrap ,w (ash ,x ,s))) ,(- s))) out))
                (unless (and (consp x) (eq (car x) '+))
                  (push `(wrap ,w (sext ,k (+ ,x 0))) out))))
            ;; (logand a (lognot b)) where a fits W bits -> (logand a (wrap W (lognot b)))
            (when (and (eq (car expr) 'logand) (= (length expr) 3)
                       (consp (third expr)) (eq (car (third expr)) 'lognot) (= (length (third expr)) 2)
                       (let ((u (uwidth (second expr)))) (and u (<= u w))))
              (push `(logand ,(second expr) (wrap ,w ,(third expr))) out))
            ;; (wrap k (logandc2 a b)) / (wrap k (logandc1 a b)) where the un-inverted operand fits k <= w bits
            (when (and (eq (car expr) 'wrap) (= (length expr) 3)
                       (integerp (second expr)) (<= (second expr) w)
                       (consp (third expr)) (= (length (third expr)) 3))
              (let ((k (second expr)) (op (car (third expr))) (a (second (third expr))) (b (third (third expr))))
                (cond ((and (eq op 'logandc2) (let ((ua (uwidth a))) (and ua (<= ua k))))
                       (push `(logand ,a (wrap ,w (lognot ,b))) out)
                       (push `(logand ,a (lognot ,b)) out))
                      ((and (eq op 'logandc1) (let ((ub (uwidth b))) (and ub (<= ub k))))
                       (push `(logand (wrap ,w (lognot ,a)) ,b) out)
                       (push `(logand (lognot ,a) ,b) out)))))
            ;; (logandc2 a b) == (logand a (lognot b)), (logandc1 a b) == (logand (lognot a) b)
            (when (and (eq (car expr) 'logandc2) (= (length expr) 3))
              (push `(logand ,(second expr) (wrap ,w (lognot ,(third expr)))) out))
            (when (and (eq (car expr) 'logandc1) (= (length expr) 3))
              (push `(logand (wrap ,w (lognot ,(second expr))) ,(third expr)) out))
            ;; constant-amount rotate: rotr <-> rotl, and shift-or-shift expansion
            (when (and (member (car expr) '(rotr rotl)) (= (length expr) 4)
                       (integerp (second expr)) (<= (second expr) w)
                       (integerp (fourth expr)) (< 0 (fourth expr) (second expr)))
              (let* ((n (second expr)) (x (third expr)) (c (fourth expr))
                     (v (if (let ((u (uwidth x))) (and u (<= u n))) x `(wrap ,n ,x))))
                (if (eq (car expr) 'rotr)
                    (progn
                      (push `(rotl ,n ,x ,(- n c)) out)
                      (push `(logior (ash ,v ,(- c)) (wrap ,n (ash ,v ,(- n c)))) out))
                    (progn
                      (push `(rotr ,n ,x ,(- n c)) out)
                      (push `(logior (wrap ,n (ash ,v ,c)) (ash ,v ,(- (- n c)))) out)))))
            ;; comparisons: lift narrower signed operands to W-bit signed; normalize > / <= / >= / = / /=
            (when (and (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr))
                       (= (length (second expr)) 3))
              (let ((cmp (car (second expr))) (a (second (second expr))) (b (third (second expr))))
                (when (member cmp '(< <= > >=))
                  (let ((a-s (and (consp a) (eq (car a) 'sext) (integerp (second a)) (< (second a) w)))
                        (b-s (and (consp b) (eq (car b) 'sext) (integerp (second b)) (< (second b) w))))
                    (when (or a-s b-s)
                      (push `(b2i (,cmp ,(if a-s `(sext ,w (wrap ,w ,a)) a)
                                        ,(if b-s `(sext ,w (wrap ,w ,b)) b)))
                            out))))
                (case cmp
                  (>  (push `(b2i (< ,b ,a)) out))
                  (<= (push `(logxor (b2i (< ,b ,a)) 1) out))
                  (>= (push `(logxor (b2i (< ,a ,b)) 1) out))
                  (=  (when (and (let ((ua (uwidth a))) (and ua (<= ua w)))
                                 (let ((ub (uwidth b))) (and ub (<= ub w))))
                        (push `(b2i (< (logxor ,a ,b) 1)) out)))
                  (/= (when (and (let ((ua (uwidth a))) (and ua (<= ua w)))
                                 (let ((ub (uwidth b))) (and ub (<= ub w))))
                        (push `(logxor (b2i (< (logxor ,a ,b) 1)) 1) out)))))))
          out))))

  (defun insn-host (isa &rest entries)
    "the host table (tile.lisp) of the DEFINSN ISA ISA: its tiles, leaf
     kinds, cost, and its width facts from its :gpr file (HOST-GPR-WIDTH: the
     bind target, unify hook, and width alternatives) and operand view; ENTRIES,
     a table's keys, add to them or replace them (an ISA's own layer: MIPS's
     bind target). Its memory is the guest's unless ENTRIES declares :memory"
    (let ((w (or (host-gpr-width isa) 64))
          (s (or (host-gpr-storage isa) 64)))
      (append entries
              (list :tiles (lambda () (insn-tiles isa)) :projections (lambda () (insn-projections isa))
                    :gpr-width w
                    :leaf-p #'insn-leaf-p :cost (insn-tile-cost isa)
                    :bind-target (width-bind-target w s)
                    :unify-hook (insn-unify-hook w)
                    :alternatives (insn-alternatives w)
                    :operand #'insn-operand-value)))))
