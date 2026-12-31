;;;; veccover.lisp - host-neutral vector tile discovery (from DEFINSN + SAT) and vector lane covers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Replaces hand-written per-host vector cover helpers (splat, bit-gather, bit-expand, nibble/table
;;;; lookup, widened lanes, and lane-cover orchestration) with host-neutral passes parameterized only
;;;; by the host's tile table, cost model, and selector callbacks. Each special tile class is recognized
;;;; directly from its DEFINSN-derived semantics and verified by SAT (via PROVE-FN when supplied), with
;;;; zero hardcoded mnemonics or architecture tables.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- pure lane-width and tree helpers --------------------------------------------------------------

  (defun lane-fits-p (x w uwidth-fn)
    "Does X statically fit in W unsigned bits via leaf/constant/bitwise/if structure
     (preserving (wrap W (ash ...)) for shift templates)?"
    (cond ((integerp x) (<= 0 x (1- (ash 1 w))))
          ((symbolp x) (let ((u (and uwidth-fn (funcall uwidth-fn x)))) (and u (<= u w))))
          ((atom x) nil)
          ((member (car x) '(logand logior logxor))
           (every (lambda (a) (lane-fits-p a w uwidth-fn)) (cdr x)))
          ((and (eq (car x) 'if) (= (length x) 4))
           (and (lane-fits-p (third x) w uwidth-fn) (lane-fits-p (fourth x) w uwidth-fn)))
          ((and (eq (car x) 'wrap) (eql (second x) w) (= (length x) 3)) t)
          (t nil)))

  (defun vec-tree-has-sym-p (form syms)
    "Pure DAG-safe check: does FORM mention any symbol in SYMS outside a quote?"
    (let ((seen nil) (n 0))
      (labels ((walk (x)
                 (cond ((symbolp x) (member x syms))
                       ((consp x)
                        (cond ((eq (car x) 'quote) nil)
                              ((and seen (gethash x seen)) nil)
                              ((and (atom (cdr x)) (cdr x)) (or (walk (car x)) (walk (cdr x))))
                              (t (when (and (null seen) (> (setq n (1+ n)) 64))
                                   (setq seen (make-hash-table :test 'eq)))
                                 (when seen (setf (gethash x seen) t))
                                 (some #'walk x)))))))
        (walk form))))

  (defun vec-pick-tile (cands cost-fn &optional prefer-p)
    "Pick the best matching tile from CANDS: prefer tiles satisfying PREFER-P (when given), then
     the cheapest under COST-FN (op rkind -> integer price)."
    (let ((best nil) (best-pref nil) (best-cost nil))
      (dolist (tl cands best)
        (let ((pref (and prefer-p (funcall prefer-p tl) t))
              (cost (or (and cost-fn (funcall cost-fn (getf tl :op) (getf tl :rkind))) 1000000)))
          (when (or (null best)
                    (and pref (not best-pref))
                    (and (eq pref best-pref) (< cost best-cost)))
            (setq best tl best-pref pref best-cost cost))))))

  (defun vec-tile-pure-p (tl)
    "T when tile TL has a non-nil atomic op and no side effects (:finite, :mem, :traps, :clobbers)."
    (and (getf tl :op)
         (atom (getf tl :op))
         (not (getf tl :finite))
         (not (getf tl :mem))
         (not (getf tl :traps))
         (not (getf tl :clobbers))))

  (defun vec-body-closed-p (form params)
    "T when FORM is pure and mentions only PARAMS as free value symbols (safe to EVAL as a lambda)."
    (let ((allowed '(if and or not progn
                     + - * floor mod rem 1+ 1- ash
                     logand logior logxor lognot logbitp logtest logcount integer-length
                     ldb dpb byte = /= < <= > >= zerop plusp minusp evenp oddp
                     wrap sext zext bit-at bit-field lane-le vmap vsplat
                     saturate min max popcnt clz cls bitrev b2i)))
      (labels ((walk (x bound)
                 (cond ((integerp x) t)
                       ((symbolp x) (or (member x bound) (member x '(t nil))))
                       ((atom x) nil)
                       ((eq (car x) 'quote) (= (length x) 2))
                       ((eq (car x) 'lambda)
                        (and (>= (length x) 3) (listp (second x)) (every #'symbolp (second x))
                             (every (lambda (b) (walk b (append (second x) bound))) (cddr x))))
                       ((member (car x) '(let let*))
                        (and (>= (length x) 3) (listp (second x))
                             (let ((cur bound))
                               (and (every (lambda (b)
                                             (and (consp b) (symbolp (first b)) (= (length b) 2)
                                                  (walk (second b) (if (eq (car x) 'let*) cur bound))
                                                  (progn (push (first b) cur) t)))
                                           (second x))
                                    (every (lambda (f) (walk f cur)) (cddr x))))))
                       ((eq (car x) 'cond)
                        (every (lambda (cl) (and (consp cl) (every (lambda (f) (walk f bound)) cl))) (cdr x)))
                       ((and (symbolp (car x)) (member (car x) allowed))
                        (every (lambda (a) (walk a bound)) (cdr x)))
                       (t nil))))
        (walk form params))))

  (defun vec-word-shl-imm-okinds-p (ok)
    "T when OK is (:v128 (:imm W :zext)) with W >= 3 (covers x86 imm8 and A64 NEON imm4)."
    (and (consp ok) (eq (first ok) :v128) (consp (cdr ok)) (null (cddr ok))
         (consp (second ok)) (eq (first (second ok)) :imm)
         (integerp (second (second ok))) (>= (second (second ok)) 3)
         (eq (third (second ok)) :zext)))

  ;; ---- DEFINSN-derived semantic discovery + SAT verification -----------------------------------------

  (defun vec-splat-width-from-bytes (bytes src lane-widths)
    "Lane width W in LANE-WIDTHS if BYTES (16 simplified result bytes) replicates lane 0 of SRC
     at width W across all 16 bytes; nil otherwise."
    (and bytes
         (= (length bytes) 16)
         (loop for w in lane-widths
               for wb = (floor w 8)
               when (and (> wb 0) (zerop (mod 16 wb))
                         (loop for k below 16 for b in bytes
                               always (equal b `(bit-field ,src ,(* 8 (mod k wb)) 8))))
                 return w)))

  (defun vec-splat-tiles (tiles tile-bytes-fn lane-widths &optional prove-fn)
    "((tile w) ...): the :v128 tiles of one :v128 operand in TILES each of whose W-bit lanes is
     that operand's lane 0, discovered from DEFINSN-derived tile bodies (direct VSPLAT forms or
     via TILE-BYTES-FN) and verified by SAT when PROVE-FN is given."
    (loop for tl in tiles
          when (and (vec-tile-pure-p tl) (eq (getf tl :rkind) :v128)
                    (equal (getf tl :okinds) '(:v128)) (null (getf tl :lanes))
                    (= (length (getf tl :params)) 1))
            append (let* ((src (first (getf tl :params)))
                          (body (getf tl :body))
                          (direct-w (and (consp body) (eq (car body) 'vsplat)
                                         (member (second body) lane-widths)
                                         (equal (third body) `(wrap ,(second body) ,src))
                                         (second body)))
                          (w (or direct-w
                                 (vec-splat-width-from-bytes (funcall tile-bytes-fn tl) src lane-widths))))
                     (when (and w
                                (or (null prove-fn)
                                    (funcall prove-fn
                                             `(wrap 128 ,body)
                                             `(vsplat ,w (wrap ,w ,src))
                                             (list (cons src 128))
                                             128)))
                       (list (list tl w))))))

  (defun vec-bitgather-spec (p)
    "Canonical 16-bit byte-MSB gather specification over 128-bit vector P."
    `(logior ,@(loop for k below 16 collect `(ash (bit-at ,p ,(+ 7 (* 8 k))) ,k))))

  (defun vec-bitexpand-spec (p)
    "Canonical 16-byte mask expansion specification over 16-bit mask P."
    `(logior ,@(loop for k below 16 collect `(ash (if (logbitp ,k ,p) 255 0) ,(* 8 k)))))

  (defun vec-bitgather-tile-p (tl &optional prove-fn)
    "T when tile TL (:v128 -> :k64 or :i64) gathers bit 7 of all 16 bytes into bits 0..15,
     verified by SAT when PROVE-FN is supplied."
    (and (vec-tile-pure-p tl)
         (member (getf tl :rkind) '(:k64 :i64))
         (equal (getf tl :okinds) '(:v128))
         (= (length (getf tl :params)) 1)
         (let* ((p (first (getf tl :params)))
                (body (getf tl :body))
                (non-msb (logxor (1- (ash 1 128)) (loop for k below 16 sum (ash 1 (+ 7 (* 8 k)))))))
           (and (vec-tree-has-sym-p body '(bit-at bit-field ash))
                (vec-body-closed-p body (list p))
                (let ((fn (eval `(function (lambda (,p) ,body)))))
                  (and (eql (funcall fn 0) 0)
                       (eql (funcall fn non-msb) 0)
                       (loop for k below 16
                             always (eql (funcall fn (ash 1 (+ 7 (* 8 k)))) (ash 1 k)))))
                (or (null prove-fn)
                    (funcall prove-fn `(wrap 64 ,body) (vec-bitgather-spec p)
                             (list (cons p 128)) 64))))))

  (defun vec-word-shl-imm-tile-p (tl &optional prove-fn)
    "T when tile TL (:v128 x (:imm W :zext) -> :v128, W >= 3) shifts each 16-bit lane left by
     imm in 0..7, verified by SAT when PROVE-FN is supplied."
    (and (vec-tile-pure-p tl)
         (eq (getf tl :rkind) :v128)
         (vec-word-shl-imm-okinds-p (getf tl :okinds))
         (let ((l16 (assoc 16 (getf tl :lanes))))
           (and l16 (= (length (second l16)) 2)
                (equal (second l16) (getf tl :params))
                (equal (fourth l16) (list :lane16 (second (getf tl :okinds))))
                (let* ((ps (second l16))
                       (x (first ps))
                       (imm (second ps))
                       (body (third l16)))
                  (and (vec-body-closed-p body ps)
                       (let ((fn (eval `(function (lambda ,ps ,body)))))
                         (and (eql (funcall fn #x00FF 1) #x01FE)
                              (eql (funcall fn #x00FF 7) #x7F80)
                              (eql (funcall fn #xFFFF 7) #xFF80)
                              (eql (funcall fn #x1234 4) #x2340)))
                       (or (null prove-fn)
                           (funcall prove-fn `(wrap 16 ,body) `(wrap 16 (ash ,x ,imm))
                                    (list (cons x 16) (cons imm 3)) 16))))))))

  (defun vec-bitexpand-tile-p (tl &optional prove-fn)
    "T when tile TL (:k64 -> :v128) expands bits 0..15 into 16 bytes of 0xFF or 0,
     verified by SAT when PROVE-FN is supplied."
    (and (vec-tile-pure-p tl)
         (eq (getf tl :rkind) :v128)
         (equal (getf tl :okinds) '(:k64))
         (= (length (getf tl :params)) 1)
         (let* ((p (first (getf tl :params)))
                (body (getf tl :body)))
           (and (vec-body-closed-p body (list p))
                (let ((fn (eval `(function (lambda (,p) ,body)))))
                  (and (eql (funcall fn 0) 0)
                       (eql (funcall fn #xFFFF) (1- (ash 1 128)))
                       (loop for k below 16
                             always (eql (funcall fn (ash 1 k)) (ash #xFF (* 8 k))))))
                (or (null prove-fn)
                    (funcall prove-fn `(wrap 128 ,body) (vec-bitexpand-spec p)
                             (list (cons p 16)) 128))))))

  (defun vec-mask-to-gpr-tile-p (tl &optional prove-fn)
    "T when tile TL (:k64 -> :i64) zero-extends a 16-bit predicate mask to a 64-bit general
     register, verified by SAT at width 64 when PROVE-FN is supplied."
    (and (vec-tile-pure-p tl)
         (eq (getf tl :rkind) :i64)
         (equal (getf tl :okinds) '(:k64))
         (= (length (getf tl :params)) 1)
         (let ((p (first (getf tl :params)))
               (b (getf tl :body)))
           (and (vec-body-closed-p b (list p))
                (let ((fn (eval `(function (lambda (,p) (wrap 64 ,b))))))
                  (and (eql (funcall fn 0) 0)
                       (eql (funcall fn 1) 1)
                       (eql (funcall fn #x8000) #x8000)
                       (eql (funcall fn #xFFFF) #xFFFF)))
                (or (null prove-fn)
                    (funcall prove-fn `(wrap 64 ,b) `(wrap 16 ,p)
                             (list (cons p 16)) 64))))))

  (defun vec-byte-lookup-lane (tl)
    "Return (values tbl-param idx-param lane-body) for an 8-bit lane byte-table lookup tile TL,
     checking :lanes/:params order and (:v128 :lane8) kinds first, then a top-level 8-bit VMAP."
    (let ((l8 (assoc 8 (getf tl :lanes)))
          (ps (getf tl :params)))
      (cond ((and l8 (= (length (second l8)) 2)
                  (equal (second l8) ps)
                  (equal (fourth l8) '(:v128 :lane8))
                  (vec-tree-has-sym-p (third l8) '(lane-le)))
             (values (first (second l8)) (second (second l8)) (third l8)))
            (t
             (let ((b (getf tl :body)))
               (when (and (consp b) (eq (car b) 'vmap) (eql (second b) 8)
                          (consp (third b)) (eq (car (third b)) 'lambda)
                          (= (length (third b)) 3)
                          (listp (second (third b)))
                          (= (length (second (third b))) 1)
                          (symbolp (first (second (third b))))
                          (= (length (cdddr b)) 1)
                          (= (length ps) 2)
                          (eq (fourth b) (second ps)))
                 (let ((ltbl (first ps))
                       (lidx (first (second (third b))))
                       (lbody (third (third b))))
                   (when (and (not (eq lidx ltbl))
                              (or (eq lidx (second ps))
                                  (not (vec-tree-has-sym-p lbody (list (second ps)))))
                              (vec-tree-has-sym-p lbody '(lane-le)))
                     (values ltbl lidx lbody)))))))))

  (defun vec-byte-lookup-tile-p (tl &optional prove-fn)
    "T when tile TL (:v128 x :v128 -> :v128) reads, for each byte of its second operand below 16,
     the byte of its first operand at that index, verified by SAT when PROVE-FN is supplied."
    (and (vec-tile-pure-p tl)
         (eq (getf tl :rkind) :v128)
         (equal (getf tl :okinds) '(:v128 :v128))
         (= (length (getf tl :params)) 2)
         (multiple-value-bind (ltbl lidx lbody) (vec-byte-lookup-lane tl)
           (and ltbl
                (vec-body-closed-p lbody (list ltbl lidx))
                (let ((fn (eval `(function (lambda (,ltbl ,lidx) ,lbody))))
                      (table #x8F7E6D5C4B3A29180716253443526170))
                  (loop for idx below 16
                        always (eql (funcall fn table idx) (ldb (byte 8 (* 8 idx)) table))))
                (or (null prove-fn)
                    (funcall prove-fn `(wrap 8 ,lbody) `(lane-le 8 ,ltbl (bit-field ,lidx 0 4))
                             (list (cons ltbl 128) (cons lidx 4)) 8))))))

  (defun vec-byte-lookup-oob-kind (tl &optional prove-fn)
    "Classify out-of-range index zeroing semantics of byte-lookup tile TL directly from DEFINSN:
     :bit7 when bit 7 >= 128 zeroes the lane (requires +112 saturating bias for 16-byte chunking),
     :oob16 when index >= 16 zeroes the lane (direct chunk indexing), or nil if neither."
    (when (and tl (vec-tile-pure-p tl))
      (multiple-value-bind (ltbl lidx lbody) (vec-byte-lookup-lane tl)
        (when (and ltbl (vec-body-closed-p lbody (list ltbl lidx)))
          (let ((fields (list (cons ltbl 128) (cons lidx 8))))
            (cond ((if prove-fn
                       (funcall prove-fn `(wrap 8 ,lbody)
                                `(if (logbitp 7 ,lidx) 0 (lane-le 8 ,ltbl (bit-field ,lidx 0 4)))
                                fields 8)
                       (let ((fn (eval `(function (lambda (,ltbl ,lidx) ,lbody)))))
                         (and (eql (funcall fn #x01010101010101010101010101010101 #x80) 0)
                              (eql (funcall fn #x01010101010101010101010101010101 #x10) 1))))
                   :bit7)
                  ((if prove-fn
                       (funcall prove-fn `(wrap 8 ,lbody)
                                `(if (>= ,lidx 16) 0 (lane-le 8 ,ltbl (bit-field ,lidx 0 4)))
                                fields 8)
                       (let ((fn (eval `(function (lambda (,ltbl ,lidx) ,lbody)))))
                         (and (eql (funcall fn #x01010101010101010101010101010101 #x10) 0)
                              (eql (funcall fn #x01010101010101010101010101010101 #x80) 0))))
                   :oob16)
                  (t nil)))))))

  (defun vec-special-tiles (tiles cost-fn &key prefer-p prove-fn)
    "Discover word-shift, byte-bitgather (:k64/:i64), mask-to-GPR, byte-bitexpand, and byte-lookup
     tiles semantically from TILES (with optional SAT verification via PROVE-FN)."
    (let ((shl16 nil) (b2m nil) (mskb nil) (k2r nil) (m2b nil) (blook nil))
      (dolist (tl tiles)
        (let ((rk (getf tl :rkind)) (ok (getf tl :okinds)))
          (cond ((and (eq rk :v128) (vec-word-shl-imm-okinds-p ok)
                      (vec-word-shl-imm-tile-p tl prove-fn))
                 (push tl shl16))
                ((and (eq rk :k64) (equal ok '(:v128))
                      (vec-bitgather-tile-p tl prove-fn))
                 (push tl b2m))
                ((and (eq rk :i64) (equal ok '(:v128))
                      (vec-bitgather-tile-p tl prove-fn))
                 (push tl mskb))
                ((and (eq rk :i64) (equal ok '(:k64))
                      (vec-mask-to-gpr-tile-p tl prove-fn))
                 (push tl k2r))
                ((and (eq rk :v128) (equal ok '(:k64))
                      (vec-bitexpand-tile-p tl prove-fn))
                 (push tl m2b))
                ((and (eq rk :v128) (equal ok '(:v128 :v128))
                      (vec-byte-lookup-tile-p tl prove-fn))
                 (push tl blook)))))
      (let ((look (vec-pick-tile (nreverse blook) cost-fn prefer-p)))
        (list :shl16 (vec-pick-tile (nreverse shl16) cost-fn prefer-p)
              :b2m (vec-pick-tile (nreverse b2m) cost-fn prefer-p)
              :mskb (vec-pick-tile (nreverse mskb) cost-fn prefer-p)
              :k2r (vec-pick-tile (nreverse k2r) cost-fn prefer-p)
              :m2b (vec-pick-tile (nreverse m2b) cost-fn prefer-p)
              :byte-lookup look
              :byte-lookup-oob (and look (vec-byte-lookup-oob-kind look prove-fn))))))

  ;; ---- host-neutral vector cover passes --------------------------------------------------------------

  (defun vec-splat-cover (ops splats expr kind leaves memo)
    "-> cost and plan of EXPR, (vsplat w X) with X not known at translation, as a discovered
     splat tile of width W on X held in a vector register's low lane."
    (when (and (eq kind :v128) (consp expr) (eq (car expr) 'vsplat) (integerp (second expr))
               (not (funcall (getf ops :static-p) (third expr))))
      (let ((w (second expr)) (best nil) (best-plan nil)
            (plan-cost (getf ops :plan-cost))
            (tile-cost (getf ops :tile-cost)))
        (multiple-value-bind (xc xplan)
            (funcall (getf ops :cover) (funcall (getf ops :simp) `(wrap ,w ,(third expr))) :v128 leaves memo)
          (when xc
            (dolist (st splats (values best best-plan))
              (when (= (second st) w)
                (let* ((cand (list :op (getf (first st) :op) :v128 '(:v128) xplan))
                       (c (if plan-cost
                              (funcall plan-cost cand :v128)
                              (+ xc (funcall tile-cost (getf (first st) :op) :v128)))))
                  (when (or (null best) (< c best))
                    (setq best c best-plan cand))))))))))

  (defun vec-widened-cover (ops tiles w params body arg-plans width-tiles-fn leaf-cost-fn alts-fn wide-tiles
                            &key tile-filter bind-target (require-written t) simp-body-p)
    "-> cost and plan of BODY, a W-bit lane (W in 8, 16, 32) over PARAMS (with operand plans
     ARG-PLANS), computed in 2*W-bit lanes: each half, even/odd lanes, or wide (256-bit) lanes,
     returning the cheapest under shared-subplan pricing."
    (let* ((w2 (* 2 w)) (wb (floor w 8)) (parts 2)
           (raw-wtiles (funcall width-tiles-fn w2))
           (wtiles (if tile-filter (remove-if-not tile-filter raw-wtiles) raw-wtiles))
           (tile-cost (getf ops :tile-cost))
           (por (cheapest-tile (lambda (tl)
                                 (equal (getf tl :body)
                                        (list 'logior (first (getf tl :params)) (second (getf tl :params)))))
                               (funcall width-tiles-fn 64) tile-cost))
           (lane-body (if simp-body-p (funcall (getf ops :simp) body) body))
           (lane (and por
                      (nth-value 1 (funcall (getf ops :cover-lane-body)
                                            lane-body w2 params wtiles leaf-cost-fn alts-fn
                                            :leaf-width w :bind-target bind-target)))))
      ;; a host with no form at 2*W bits (no 16-bit variable shift before AVX-512) may have one at 4*W
      (when (and por (not lane) (<= (* 4 w) 32))
        (setq w2 (* 4 w) parts 4)
        (let ((wt (funcall width-tiles-fn w2)))
          (setq wtiles (if tile-filter (remove-if-not tile-filter wt) wt)
                lane (nth-value 1 (funcall (getf ops :cover-lane-body)
                                           lane-body w2 params wtiles leaf-cost-fn alts-fn
                                           :leaf-width w :bind-target bind-target)))))
      (labels ((moved (plan to from)
                 (let ((m (make-list 16)))
                   (dotimes (j (floor 8 wb))
                     (dotimes (b wb)
                       (setf (nth (+ (first to) (* (second to) j) b) m) (+ (first from) (* (second from) j) b))))
                   (funcall (getf ops :perm-plan) tiles plan m)))
               (half (at)
                 (let ((args (mapcar (lambda (ap) (cons (car ap) (moved (cdr ap) (list 0 (* 2 wb)) (list at wb)))) arg-plans))
                       (*v128-plan-memo* (make-hash-table :test 'eq)))
                   (and (every #'cdr args)
                        (moved (lane-plan-v128 lane (lane-kind w2) w2 args) (list at wb) (list 0 (* 2 wb))))))
               (halves () (let* ((lo (half 0)) (hi (and lo (half 8))))
                            (and hi (list :op (getf por :op) :v128 '(:v128 :v128) lo hi)))))
        (when lane
          (let ((eo (funcall (getf ops :even-odd-plan) w params body lane arg-plans
                             :require-written require-written :parts parts))
                (wide (and wide-tiles (= parts 2) (vec-wide-plan w lane arg-plans wtiles wide-tiles tile-cost)))
                (best nil) (bc nil))
            (dolist (plan (list (and (= parts 2) (not (and eo (< w 32))) (halves)) eo wide)
                          (values bc best))
              (when plan
                (let ((c (funcall (getf ops :shared-cost)
                                  (list (cons '(:v128) plan))
                                  (lambda (target) (declare (ignore target)) :v128))))
                  (when (or (null bc) (< c bc)) (setq best plan bc c))))))))))

  (defun vec-bitgather-cover (ops sp expr kind leaves memo)
    "-> cost and plan of EXPR gathering the same bit (0..7) of 16 LE bytes (in identity or
     permuted byte order) of one 128-bit value into bits 0..15 of KIND (:k64 or :i64)."
    (when (member kind '(:k64 :i64))
      (multiple-value-bind (src bit bytes) (bitgather-match expr)
        (when src
          (let* ((tile-cost (getf ops :tile-cost))
                 (perm-tiles (unless (loop for j in bytes for i from 0 always (eql j i))
                               (funcall (getf ops :tile-source)))))
            (multiple-value-bind (vcost vplan)
                (funcall (getf ops :perm-gather-bytes) perm-tiles src bytes leaves memo)
              (when vcost
                (when (< bit 7)
                  (let ((sh (getf sp :shl16)))
                    (unless sh (return-from vec-bitgather-cover (values nil nil)))
                    (incf vcost (funcall tile-cost (getf sh :op) :v128))
                    (setq vplan (list :op (getf sh :op) :v128 (getf sh :okinds)
                                      vplan (list :leaf (- 7 bit))))))
                (cond ((eq kind :k64)
                       (let ((bm (getf sp :b2m)))
                         (when bm
                           (values (+ vcost (funcall tile-cost (getf bm :op) :k64))
                                   (list :op (getf bm :op) :k64 '(:v128) vplan)))))
                      (t
                       (let ((best nil) (best-plan nil)
                             (msk (getf sp :mskb))
                             (bm (getf sp :b2m))
                             (km (getf sp :k2r)))
                         (when msk
                           (let ((c (+ vcost (funcall tile-cost (getf msk :op) :i64))))
                             (setq best c best-plan (list :op (getf msk :op) :i64 '(:v128) vplan))))
                         (when (and bm km)
                           (let ((c (+ vcost (funcall tile-cost (getf bm :op) :k64)
                                       (funcall tile-cost (getf km :op) :i64))))
                             (when (or (null best) (< c best))
                               (setq best c best-plan (list :op (getf km :op) :i64 '(:k64)
                                                            (list :op (getf bm :op) :k64 '(:v128) vplan))))))
                         (values best best-plan)))))))))))

  (defun vec-bitexpand-cover (ops sp parts leaves memo)
    "-> cost and plan covering an 8-bit lane map whose byte k (0..15) is bit k of a 16-bit mask
     as 0xFF or 0 via a semantically discovered :k64 -> :v128 expand tile."
    (destructuring-bind (w params body args) parts
      (let ((m2b (and (= w 8) (getf sp :m2b)))
            (mentions (getf ops :mentions-p)))
        (when m2b
          (let ((b (funcall (getf ops :lane-normal) body)))
            (when (and (consp b) (eq (car b) 'if) (= (length b) 4) (eql (third b) 255) (eql (fourth b) 0))
              (let ((test (second b)) (idx nil) (mask nil))
                (cond ((and (consp test) (eq (car test) 'logbitp) (= (length test) 3))
                       (setq idx (second test) mask (third test)))
                      ((and (consp test) (eq (car test) '=) (= (length test) 3) (eql (third test) 1)
                            (consp (second test)) (eq (car (second test)) 'bit-at))
                       (setq idx (third (second test)) mask (second (second test)))))
                (when (and idx mask (not (funcall mentions mask params))
                           (equal (funcall (getf ops :lane-values) idx 8 params args)
                                  '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))
                  (multiple-value-bind (mc mplan)
                      (funcall (getf ops :cover) (funcall (getf ops :simp) `(wrap 16 ,mask)) :k64 leaves memo)
                    (when mc
                      (values (+ mc (funcall (getf ops :tile-cost) (getf m2b :op) :v128))
                              (list :op (getf m2b :op) :v128 '(:k64) mplan))))))))))))

  (defun vec-nibble-cover (ops look oob-kind parts leaves memo)
    "-> cost and plan of a unary map of byte lanes PARTS (w params body args) as two nibble
     lookups and a lane op, or as 16-byte chunked table lookups for constant-array AREF maps,
     using the host's discovered 16-byte lookup tile LOOK."
    (let ((mentions (getf ops :mentions-p)))
      (multiple-value-bind (parts whole) (funcall (getf ops :lane-registers) parts)
        (destructuring-bind (w params body args) parts
          (let* ((used (remove-if-not (lambda (p) (funcall mentions body (list p))) params))
                 (p (first used))
                 (arg (and p (nth (position p params) args)))
                 (table (and (= w 8) (null whole) (= (length used) 1) arg (not (integerp arg))
                             look (funcall (getf ops :byte-table) body p))))
            (when table
              (let* ((fold nil)
                     (split (or (funcall (getf ops :nibble-split) table)
                                (and (funcall (getf ops :nibble-sign-sym) table)
                                     (setq fold t)
                                     (funcall (getf ops :nibble-split) table :highs 8)))))
                (cond
                  (split
                   (multiple-value-bind (ac aplan) (funcall (getf ops :cover) arg :v128 leaves memo)
                     (when ac
                       (destructuring-bind (op lt ht) split
                         (flet ((bytes (l) (loop for b in l for k from 0 sum (ash b (* 8 k))))
                                (cov (e holes) (funcall (getf ops :whole-plan) e holes)))
                           (let* ((x '(:reg %nib-x)) (y '(:reg %nib-y)) (a '(:reg %nib-a)) (b '(:reg %nib-b))
                                  (yplan (if fold
                                             (cov `(vmap 8 (lambda (q) (logxor q (if (> 0 (sext 8 q)) 255 0))) ,x)
                                                  (list (cons x aplan)))
                                             aplan))
                                  (lo (and yplan (cov `(vmap 16 (lambda (q) (logand q 3855)) ,y) (list (cons y yplan)))))
                                  (hi (and yplan (cov `(vmap 16 (lambda (q) (logand (ash q -4) 3855)) ,y) (list (cons y yplan)))))
                                  (okinds (getf look :okinds))
                                  (low (and lo (list :op (getf look :op) :v128 okinds (list :leaf (bytes lt)) lo)))
                                  (high (and hi (list :op (getf look :op) :v128 okinds (list :leaf (bytes ht)) hi)))
                                  (none (and (member op '(:add :or :xor)) (cond ((every #'zerop lt) :low) ((every #'zerop ht) :high))))
                                  (plan (case none
                                          ;; the byte's other nibble says all of it: one lookup
                                          (:low high)
                                          (:high low)
                                          (t (and lo hi
                                                  (cov `(vmap 8 (lambda (u v)
                                                                  ,(ecase op
                                                                     (:add '(wrap 8 (+ u v)))
                                                                     (:or '(logior u v))
                                                                     (:xor '(logxor u v))
                                                                     (:min '(min u v))
                                                                     (:max '(max u v))))
                                                              ,a ,b)
                                                       (list (cons a low) (cons b high))))))))
                             (if plan
                                 (values (funcall (getf ops :shared-cost)
                                                  (list (cons '(:v128) plan))
                                                  (lambda (target) (declare (ignore target)) :v128))
                                         plan)
                                 (values nil nil))))))))
                  ((and (member oob-kind '(:bit7 :oob16)) (funcall mentions body '(aref)))
                   (multiple-value-bind (ac aplan) (funcall (getf ops :cover) arg :v128 leaves memo)
                     (when ac
                       (let* ((x '(:reg %lut-x)) (okinds (getf look :okinds))
                              (chunks (funcall (getf ops :byte-chunks) table))
                              (cplans (loop for (j . packed) in chunks
                                            for d = (if (= j 0) 'q `(wrap 8 (- q ,(* 16 j))))
                                            for ctrl = (if (eq oob-kind :oob16)
                                                           (if (= j 0)
                                                               aplan
                                                               (funcall (getf ops :whole-plan)
                                                                        `(vmap 8 (lambda (q) ,d) ,x)
                                                                        (list (cons x aplan))))
                                                           (funcall (getf ops :whole-plan)
                                                                    `(vmap 8 (lambda (q) (wrap 8 (saturate 0 255 (+ ,d 112)))) ,x)
                                                                    (list (cons x aplan))))
                                            collect (and ctrl (list :op (getf look :op) :v128 okinds (list :leaf packed) ctrl)))))
                         (when (and cplans (every #'identity cplans))
                           (labels ((bal-or (ps)
                                      (if (null (cdr ps)) (first ps)
                                          (let* ((m (floor (length ps) 2)) (a '(:reg %la)) (b '(:reg %lb)))
                                            (funcall (getf ops :whole-plan)
                                                     `(logior ,a ,b)
                                                     (list (cons a (bal-or (subseq ps 0 m)))
                                                           (cons b (bal-or (subseq ps m)))))))))
                             (let ((plan (bal-or cplans)))
                               (when plan
                                 (values (funcall (getf ops :shared-cost)
                                                  (list (cons '(:v128) plan))
                                                  (lambda (target) (declare (ignore target)) :v128))
                                         plan)))))))))))))))))

  (defun vec-lane-insert (expr)
    "a register with one lane replaced at a place known at run time alone, (wrap 128 (set-lane-le w x at v)), as
     the map of its lanes: V where the lane's place is AT, X's lane elsewhere; nil for any other"
    (let ((inner (and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 128) (third expr))))
      (when (and (consp inner) (eq (car inner) 'set-lane-le) (member (second inner) '(8 16 32))
                 (not (integerp (fourth inner))))
        (destructuring-bind (w x at v) (cdr inner)
          (list 'vmap w (list 'lambda '(%a %k) (list 'if (list '= '%k (list 'wrap w at)) (list 'wrap w v) '%a)) x
                (loop for k below (floor 128 w) sum (ash k (* k w))))))))

  (defun vec-narrow-split (expr)
    "a map of W-bit lanes, each F of one lane of 2W bits picked by the lane's place (a saturating pack, its flags), as
     -> (values PICK MAPS): the same map with each source register a hole and F gone, a byte gather, and ((hole . F
     mapped over that register's 2W-bit lanes) ...); nil for any other"
    (when (and (consp expr) (eq (car expr) 'vmap) (member (second expr) '(8 16)) (= (length expr) 4)
               (consp (third expr)) (eq (car (third expr)) 'lambda) (= (length (second (third expr))) 1)
               (integerp (fourth expr)))
      (let* ((w (second expr)) (w2 (* 2 w)) (i (first (second (third expr)))) (body (third (third expr)))
             (picks nil))
        (labels ((lane-p (x) (and (consp x) (eq (car x) 'lane-le) (eql (second x) w2)))
                 (pick-p (x) (or (lane-p x) (and (consp x) (eq (car x) 'if) (= (length x) 4)
                                                 (lane-p (third x)) (lane-p (fourth x)))))
                 (walk (x)
                   (cond ((pick-p x) (pushnew x picks :test #'equal) '%v)
                         ((atom x) (when (eq x i) (return-from vec-narrow-split nil)) x)
                         (t (mapcar #'walk x)))))
          (let ((f (walk body)))
            (when (and (= (length picks) 1) (not (eq f '%v)) (not (equal f (list 'wrap w '%v))))
              (let* ((pick (first picks))
                     (lanes (if (lane-p pick) (list pick) (cddr pick)))
                     (sources (remove-duplicates (mapcar #'third lanes) :test #'equal))
                     (holes (loop for k below (length sources)
                                  collect (nth k '((:reg %narrow-x) (:reg %narrow-y))))))
                (flet ((held (l) (list 'lane-le w2 (nth (position (third l) sources :test #'equal) holes) (fourth l))))
                  (values (list 'vmap w (list 'lambda (list i)
                                              (list 'wrap w (if (lane-p pick)
                                                                (held pick)
                                                                (list 'if (second pick) (held (third pick)) (held (fourth pick))))))
                                (fourth expr))
                          (loop for h in holes for s in sources
                                collect (cons h (list 'vmap w2 (list 'lambda '(%v) (list 'wrap w2 f)) s))))))))))))

  (defun vec-product-split (expr)
    "a map of 32-bit lanes that adds products of halves, as -> (values SUM MAPS): the same map reading each product
     from a register of its own (a hole), and ((hole . the map of that product) ...). A product of two 16-bit values,
     both signed or both not, is exact in its 32-bit lane; nil for any other map"
    (when (and (consp expr) (eq (car expr) 'vmap) (eql (second expr) 32) (= (length expr) 4)
               (consp (third expr)) (eq (car (third expr)) 'lambda) (= (length (second (third expr))) 1)
               (integerp (fourth expr)))
      ;; the holes are maps over the same lane numbers, so the sum reads each at the lane's own place: the number
      ;; itself, or 3 less it where the numbers run downward
      (let* ((i (first (second (third expr)))) (products nil)
             (place (cond ((= (fourth expr) #x00000003000000020000000100000000) i)
                          ((= (fourth expr) #x00000000000000010000000200000003) (list '- 3 i)))))
        (unless place (return-from vec-product-split nil))
        (labels ((half (x) (and (consp x) (= (length x) 3) (eql (second x) 16)
                                (cond ((eq (car x) 'sext) :signed) ((member (car x) '(lane-le wrap)) :unsigned))))
                 (exact (x) (and (consp x) (eq (car x) '*) (= (length x) 3) (half (second x))
                                 (eq (half (second x)) (half (third x)))))
                 (walk (x)
                   (cond ((exact x)
                          (let* ((at (or (position x products :test #'equal)
                                         (prog1 (length products) (setq products (append products (list x))))))
                                 (read (list 'lane-le 32 (nth at '((:reg %product-x) (:reg %product-y))) place)))
                            (when (> at 1) (return-from vec-product-split nil))
                            (if (eq (half (second x)) :signed) (list 'sext 32 read) read)))
                         ((atom x) x)
                         (t (mapcar #'walk x)))))
          (let ((body (walk (third (third expr)))))
            (when products
              (values (list 'vmap 32 (list 'lambda (list i) body) (fourth expr))
                      (loop for x in products for h in '((:reg %product-x) (:reg %product-y))
                            collect (cons h (list 'vmap 32 (list 'lambda (list i) (list 'wrap 32 x)) (fourth expr)))))))))))

  (defvar *vec-doubleword-split* t "nil within a half of such a map, whose own forms may be a map again")

  (defun vec-doubleword-split (expr)
    "a map of two 64-bit lanes as the register whose halves are its body's two values, each a scalar's (a conversion from
     or to a 64-bit integer, which a host may have for one alone); nil for any other"
    (when (and *vec-doubleword-split* (consp expr) (eq (car expr) 'vmap) (eql (second expr) 64) (consp (third expr)) (eq (car (third expr)) 'lambda))
      (flet ((half (k)
               (list 'wrap 64 (sublis (loop for p in (second (third expr)) for a in (cdddr expr)
                                            collect (cons p (if (integerp a) (ldb (byte 64 (* 64 k)) a) (list 'lane-le 64 a k))))
                                      (third (third expr))))))
        (list 'logior (half 0) (list 'ash (half 1) 64)))))

  (defun vec-held-cover (ops whole maps leaves memo)
    "-> cost and plan of WHOLE over the holes of MAPS ((hole . expr) ...), each map covered by itself and put where
     WHOLE's plan reads its hole; nil when one has no cover"
    (let ((held (loop with total = 0
                      for (h . e) in maps
                      do (multiple-value-bind (c p) (funcall (getf ops :cover) e :v128 leaves memo)
                           (unless c (return nil))
                           (incf total c)
                           (setf e p))
                      collect (cons h e) into plans
                      finally (return (cons total plans)))))
      (when held
        (multiple-value-bind (plan c) (funcall (getf ops :whole-plan) (funcall (getf ops :simp) whole) (cdr held))
          (when plan (values (+ c (car held)) plan))))))

  (defun vec-lane-cover-1 (ops tiles lane-widths splat-tiles-fn special-tiles-fn byte-lookup-fn
                           width-tiles-fn leaf-cost-fn alts-fn wide-tiles-fn expr kind leaves memo
                           &key static-vmap-leaf widened-tile-filter widened-bind-target
                                (widened-require-written t) widened-simp-body-p)
    "Host-neutral vector lane cover orchestrator: tries DEFINSN-derived splat, permute, split-permute,
     bit-gather, static VMAP leaf, bit-expand, lane-by-lane + widened cover, and nibble/chunked LUT lookup."
    (multiple-value-bind (sc splan)
        (vec-splat-cover ops (funcall splat-tiles-fn) expr kind leaves memo)
      (when sc (return-from vec-lane-cover-1 (values sc splan))))
    (multiple-value-bind (gc gplan) (funcall (getf ops :perm-cover) tiles expr kind leaves memo)
      (when gc (return-from vec-lane-cover-1 (values gc gplan))))
    (let ((insert (and (eq kind :v128) (vec-lane-insert expr))))
      (when insert
        (multiple-value-bind (c plan) (funcall (getf ops :cover) (funcall (getf ops :simp) insert) kind leaves memo)
          (when c (return-from vec-lane-cover-1 (values c plan))))))
    (when (eq kind :v128)
      (multiple-value-bind (gather maps) (vec-narrow-split expr)
        (when gather
          (multiple-value-bind (c plan) (vec-held-cover ops gather maps leaves memo)
            (when c (return-from vec-lane-cover-1 (values c plan)))))))
    (when (and (eq kind :v128) (consp expr) (member (car expr) '(dpb logior ash ldb bit-field wrap)))
      (multiple-value-bind (gc gplan) (funcall (getf ops :perm-split-cover) tiles expr leaves memo)
        (when gc (return-from vec-lane-cover-1 (values gc gplan)))))
    (let ((sp (funcall special-tiles-fn)))
      (multiple-value-bind (bgc bgplan) (vec-bitgather-cover ops sp expr kind leaves memo)
        (when bgc (return-from vec-lane-cover-1 (values bgc bgplan t))))
      ;; a bit gather is a general register's where the host has a tile for it; a host with none
      ;; (A64 has no byte-mask move) covers it as any other form, a term per lane
      (when (and (eq kind :v128) (or (getf sp :mskb) (and (getf sp :b2m) (getf sp :k2r))) (bitgather-match expr))
        (return-from vec-lane-cover-1 (values nil nil t))))
    (let ((parts (and (eq kind :v128)
                      (not (and (consp expr) (eq (car expr) 'vmap)
                                (or (funcall (getf ops :perm-lane-hoist) expr)
                                    (funcall (getf ops :perm-lane-bytes) expr))))
                      (funcall (getf ops :vmap-parts)
                               (if (eq (car expr) 'vmap) expr (funcall (getf ops :bitwise-as-lanes) expr))))))
      (when (and parts (member (first parts) lane-widths))
        (when static-vmap-leaf
          (destructuring-bind (w0 p0 b0 a0) parts
            (declare (ignore w0))
            (let ((sp-fn (getf ops :static-p)))
              (when (and (every sp-fn a0)
                         (funcall sp-fn (sublis (mapcar (lambda (p) (cons p 0)) p0) b0)))
                (let* ((leaf (list :leaf expr))
                       (plan-cost (getf ops :plan-cost))
                       (leaf-cost (getf ops :leaf-cost)))
                  (return-from vec-lane-cover-1
                    (values (cond (plan-cost (funcall plan-cost leaf :v128))
                                  (leaf-cost (funcall leaf-cost expr :v128))
                                  (t 0))
                            leaf)))))))
        (let ((widen (lambda (w p b a)
                       (vec-widened-cover ops tiles w p b a width-tiles-fn leaf-cost-fn alts-fn
                                          (and wide-tiles-fn (funcall wide-tiles-fn))
                                          :tile-filter widened-tile-filter
                                          :bind-target widened-bind-target
                                          :require-written widened-require-written
                                          :simp-body-p widened-simp-body-p))))
          (multiple-value-bind (bc bplan)
              (vec-bitexpand-cover ops (funcall special-tiles-fn) parts leaves memo)
            (multiple-value-bind (c p)
                (funcall (getf ops :lane-cover-body)
                         parts leaves memo width-tiles-fn leaf-cost-fn alts-fn
                         (lambda (p b a) (funcall widen 32 p b a))
                         widen)
              (let ((best-c c) (best-p p))
                (when (and bc (or (null best-c) (< bc best-c)))
                  (setq best-c bc best-p bplan))
                ;; a lookup, where the lanes' own forms cost more than the look alone
                (multiple-value-bind (look oob) (and (= (first parts) 8) (funcall byte-lookup-fn))
                  (when (and look (or (null best-c) (> best-c (funcall (getf ops :tile-cost) (getf look :op) :v128))))
                    (multiple-value-bind (lc lp) (vec-nibble-cover ops look oob parts leaves memo)
                      (when (and lc (or (null best-c) (< lc best-c))) (setq best-c lc best-p lp)))))
                (unless best-c
                  ;; last: the lane sums what only a map of its own computes, or each of two is a scalar's
                  (multiple-value-bind (sum maps) (vec-product-split expr)
                    (when sum
                      (multiple-value-setq (best-c best-p) (vec-held-cover ops sum maps leaves memo))))
                  (let ((halves (and (null best-c) (vec-doubleword-split expr))))
                    (when halves
                      (let ((*vec-doubleword-split* nil))
                        (multiple-value-setq (best-c best-p)
                          (funcall (getf ops :cover) (funcall (getf ops :simp) halves) :v128 leaves memo))))))
                (if best-c (values best-c best-p) (values nil nil))))))))))
