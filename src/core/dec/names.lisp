;;;; names.lisp - the decompiler's names: variables, fields and functions named by a conditional random field.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A name is one or two tokens, MODIFIER_HEAD (player_count), each a label of the vocabulary, 0 none. An unknown is a
;;;; node (NN-) for its head and, when the weights were fitted with modifiers, the node after it for its modifier. The
;;;; score of an assignment is a sum of weights, as in [HE18] and [RAYCHEV15]:
;;;;
;;;;   unary     (feature, label): what the values say of it (its role, its type, the operations it is in), and the
;;;;             tokens of names already known beside it (a library function it is passed to, a field it is read from,
;;;;             the word before its conversion in a format string)
;;;;   hint      (relation): the label is the very token that is known there, whatever token that is
;;;;   pairwise  (relation, label, label) between two unknowns, and (relation) when their labels are equal
;;;;
;;;; A weight is found by the hash of its key, never by a label's number, so a file of weights holds for any program.
;;;; Inference is max-product belief propagation [PEARL88] over each node's best labels, with a bound on its sweeps, in
;;;; integers: the same names on every host. With no weights, which is how the tool starts, a name is its role's.
;;;;
;;;; (DEC-NAMES-NOTE f)     after types, in the first walk: what f's values say of fields and of f. It may be left out
;;;; (DEC-NAMES-PROGRAM)    between the walks: DF-NAME, DM-NAME
;;;; (DEC-NAMES f)          after types, in the second walk: DX-NAME, DX-ROLE, DX-SCORE
;;;; (DEC-NAMES-LOAD n)     the N bytes of *DEC-NM-FILE* are the weights from now on
;;;;
;;;; [HE18] is in README.md.
;;;; * [RAYCHEV15] V. Raychev, M. Vechev, A. Krause, "Predicting Program Properties from 'Big Code'", POPL 2015,
;;;;   https://doi.org/10.1145/2676726.2677009
;;;; * [PEARL88] J. Pearl, "Probabilistic Reasoning in Intelligent Systems", Morgan Kaufmann 1988
;;;;
;;;; A name that is there already is a fact when its score is 1000 (a function's: +DEC-FUNC-NAMED+), and it stays.

(in-package :core.dec)

;;; ---- what is known of a variable --------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dec-nm-facts*
    '(counter                   ; a phi that a constant is added to
      bound                     ; what a counter is compared with
      end                       ; what a walked pointer is compared with
      index byte-index          ; the scaled and the unscaled part of an address beside its base
      base read written         ; an address's base, of a load, of a store
      accum                     ; a phi that something not constant is added to
      returned bool negative    ; given back; 0 or 1; a negative constant comes into it
      flags mask                ; one bit of it is tested; what another is masked with
      param call-result loaded call-arg stored
      str divisor shift stride null float pointer)
    "the facts of a variable, a bit each")
  (defparameter *dec-nm-roles*
    '((none nil 0) (hint nil 600) (counter "i" 800) (walk "ptr" 500) (src "src" 500) (dst "dst" 550) (size "size" 550)
      (count "count" 600) (end "end" 650) (index "index" 600) (flags "flags" 600) (mask "mask" 500) (sum "sum" 450)
      (error "err" 500) (flag "flag" 400) (result "result" 600) (str "str" 550) (stride "stride" 500)
      (shift "shift" 500) (divisor "divisor" 400) (ret "ret" 400) (ptr "ptr" 300) (next "next" 500) (prev "prev" 400)
      (param nil 0))
    "DX-ROLE: a role, its name, how sure that name is of 1000 (a prior, not a measure). HINT: a format string's word")
  (defparameter *dec-nm-relations*
    '(none modifier             ; a name's head and its modifier
      format                    ; the word before the conversion in a format string that prints it
      pass                      ; passed as that parameter
      result                    ; the result of that function
      argument                  ; an argument of that function
      own                       ; a parameter or the result of this function
      load store                ; from or to that field
      next                      ; the parameter, field or function after it
      call                      ; a caller and its callee
      string                    ; a word of a string that a function refers to
      owner                     ; the struct or the class that has it
      copy)
    "the relations beside an operation's own: two operands, or a result and an operand")
  (defun dec-nm-place (name list)
    (or (position name list :key (lambda (x) (if (consp x) (first x) x)) :test #'string=)
        (error "names: no ~A" name))))

(defmacro dec-nm-fact (&rest names)
  "the bits of the facts NAMES, a constant"
  (let ((m 0)) (dolist (n names m) (setq m (logior m (ash 1 (dec-nm-place n *dec-nm-facts*)))))))
(defmacro dec-role (name)
  "the number of the role NAME in DX-ROLE, a constant"
  (dec-nm-place name *dec-nm-roles*))
(defmacro dec-nm-rel (name) (dec-nm-place name *dec-nm-relations*))
;; the relation of two operands of operation OP, and of a variable and an operand of the operation that gives it
(defmacro dec-nm-rel-sides (op) `(+ 32 ,op))
(defmacro dec-nm-rel-def (op) `(+ 160 ,op))
(defconstant +dec-nm-rel-mod+ 512)   ; added: between the two modifiers

;;; ---- tables ------------------------------------------------------------------------------------------------------

(defconstant +dec-nm-feats+ 32)      ; a node's features
(defconstant +dec-nm-hints+ 8)
(defconstant +dec-nm-cands+ 8)       ; the labels kept for a node
(defconstant +dec-nm-degree+ 48)     ; a node's edges
(defconstant +dec-nm-sweeps+ 8)
(defconstant +dec-nm-window+ 4096)   ; functions named together

(defconstant +dec-nm-var+ 1) (defconstant +dec-nm-field+ 2) (defconstant +dec-nm-func+ 3)

;; an unknown's head or modifier. SPLIT: 0 to be named, else an example's (namefit.lisp). HASH: the token that is known
;; (KNOWN 1) or true (an example's), 0 none; EDGES the first of its edges. LABEL and PROB are what the inference finds
(define-soa (dec-nm-node :conc-name nn-) 32767
  (kind (unsigned-byte 8)) (ref (unsigned-byte 32)) (split (unsigned-byte 8)) (known (unsigned-byte 8))
  (mod (unsigned-byte 8)) (named (unsigned-byte 8)) (hash (unsigned-byte 32))
  (nfeats (unsigned-byte 8)) (nhints (unsigned-byte 8)) (ncands (unsigned-byte 8)) (degree (unsigned-byte 8))
  (edges (unsigned-byte 32)) (label (unsigned-byte 16)) (prob (unsigned-byte 16)))
;; an edge: NEXT-A the next of A's edges, NEXT-B of B's; SYM 1: its two sides are alike
(define-soa (dec-nm-edge :conc-name nx-) 65535
  (rel (unsigned-byte 16)) (sym (unsigned-byte 8)) (a (unsigned-byte 32)) (b (unsigned-byte 32))
  (next-a (unsigned-byte 32)) (next-b (unsigned-byte 32)))

(declaim (type (simple-array (unsigned-byte 32) (1048576)) *dec-nm-feat*)
         (type (simple-array (unsigned-byte 32) (262144)) *dec-nm-hint* *dec-nm-hint-rel*)
         (type (simple-array (unsigned-byte 16) (262144)) *dec-nm-cand*)
         (type (simple-array (signed-byte 32) (262144)) *dec-nm-belief*)
         (type (simple-array (signed-byte 32) (1048576)) *dec-nm-message*)
         (type (simple-array (signed-byte 16) (4194304)) *dec-nm-pair*))
(defparameter *dec-nm-feat* (make-array 1048576 :element-type '(unsigned-byte 32) :initial-element 0) "32 a node")
(defparameter *dec-nm-hint* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
  "8 a node: a token")
(defparameter *dec-nm-hint-rel* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
  "and the key of its weight")
(defparameter *dec-nm-cand* (make-array 262144 :element-type '(unsigned-byte 16) :initial-element 0) "8 a node: labels")
(defparameter *dec-nm-belief* (make-array 262144 :element-type '(signed-byte 32) :initial-element 0) "and their scores")
(defparameter *dec-nm-message* (make-array 1048576 :element-type '(signed-byte 32) :initial-element 0)
  "16 an edge: to A's labels, to B's")
(defparameter *dec-nm-pair* (make-array 4194304 :element-type '(signed-byte 16) :initial-element 0)
  "64 an edge: the weight of A's label I and B's label K at 8 I + K")

;; the weights: open addressing, a cell the key's high byte above a signed byte of 1/16; 0 is free
(defconstant +dec-nm-cells+ 262144)
(defconstant +dec-nm-probes+ 8)
(declaim (type (simple-array (unsigned-byte 16) (262144)) *dec-nm-weights*)
         (type (unsigned-byte 32) *dec-nm-nweights* *dec-nm-temperature* *dec-nm-threshold*)
         (type (unsigned-byte 8) *dec-nm-two*))
(defparameter *dec-nm-weights* (make-array 262144 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *dec-nm-nweights* 0 "the cells in use, 0: roles only")
(defparameter *dec-nm-temperature* 256 "what a difference of scores is divided by for a probability, of 256")
(defparameter *dec-nm-threshold* 400 "a name less sure than this, of 1000, is not given")
(defparameter *dec-nm-two* 0 "1: names have modifiers")

;; the vocabulary: lower-case tokens. Label 0 is none. A token is known by its hash
(defconstant +dec-nm-labels+ 1024)
(defconstant +dec-nm-vocab-cap+ 32768)
(declaim (type (simple-array (unsigned-byte 8) (32768)) *dec-nm-vocab*)
         (type (simple-array (unsigned-byte 32) (1024)) *dec-nm-label-at* *dec-nm-label-hash*)
         (type (simple-array (unsigned-byte 16) (4096)) *dec-nm-label-find*)
         (type (unsigned-byte 32) *dec-nm-vocab-end* *dec-nm-nlabels*))
(defparameter *dec-nm-vocab* (make-array 32768 :element-type '(unsigned-byte 8) :initial-element 0) "NUL after each")
(defparameter *dec-nm-label-at* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-label-hash* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-label-find* (make-array 4096 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *dec-nm-vocab-end* 0)
(defparameter *dec-nm-nlabels* 1)

;; of the function at hand, by variable: its facts, the word a format string has for it, the counter it bounds, the
;; depth of its loop, its node (and the nodes of a window of functions, of a struct's fields)
(declaim (type (simple-array (unsigned-byte 32) (8192))
               *dec-nm-bits* *dec-nm-word* *dec-nm-of* *dec-nm-nest* *dec-nm-at*)
         (type (simple-array (unsigned-byte 32) (16384)) *dec-nm-taken*) (type (unsigned-byte 32) *dec-nm-ntaken*)
         (type (simple-array (unsigned-byte 32) (262144)) *dec-nm-field-bits*)
         (type (simple-array (unsigned-byte 32) (65536)) *dec-nm-func-bits*)
         (type (simple-array (unsigned-byte 32) (131072)) *dec-nm-func-names*))
(defparameter *dec-nm-bits* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-word* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-of* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-nest* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-at* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *dec-nm-taken* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element 0)
  "the names that a new one in the same scope may not have")
(defparameter *dec-nm-ntaken* 0)
(defparameter *dec-nm-field-bits* (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
  "DEC-NAMES-NOTE: the facts of the variables that a field goes to or comes from")
(defparameter *dec-nm-func-bits* (make-array 65536 :element-type '(unsigned-byte 32) :initial-element 0)
  "DEC-NAMES-NOTE: the facts of what a function gives back, and +DEC-NM-LOOPS+")
(defparameter *dec-nm-func-names* (make-array 131072 :element-type '(unsigned-byte 32) :initial-element 0)
  "the functions' names, open addressing")
(defconstant +dec-nm-loops+ 2147483648)

;;; ---- hashes, weights, tokens -------------------------------------------------------------------------------------

(defun dec-nm-mix (a b)
  "a hash of the two words, in their order"
  (declare (type (unsigned-byte 32) a b))
  (let ((h (wrap 32 (* (logxor a (wrap 32 (+ (wrap 32 (* b 2654435761)) 1640531527))) 2246822519))))
    (declare (type (unsigned-byte 32) h))
    (setq h (wrap 32 (* (logxor h (ash h -15)) 3266489917)))
    (logxor h (ash h -13))))

(defmacro dec-nm-key-same (rel) "the key of the weight of two equal tokens" `(dec-nm-mix 7 ,rel))
(defun dec-nm-key-pair (rel sym a b)
  "the key of the weight of the tokens A and B (hashes) in relation REL"
  (declare (type (unsigned-byte 32) rel sym a b))
  (if (and (= sym 1) (> a b)) (dec-nm-mix (dec-nm-mix rel b) a) (dec-nm-mix (dec-nm-mix rel a) b)))

(defun dec-nm-weight (key)
  "the weight of KEY, in 1/16; 0: it has none"
  (declare (type (unsigned-byte 32) key))
  (let ((slot (logand key (1- +dec-nm-cells+))) (check (ash key -24)))
    (declare (type (unsigned-byte 32) slot check))
    (dotimes (k +dec-nm-probes+ 0)
      (let ((c (aref *dec-nm-weights* slot)))
        (declare (type (unsigned-byte 16) c))
        (when (= c 0) (return 0))
        (when (= (ash c -8) check) (return (sext 8 (logand c 255))))
        (setq slot (logand (1+ slot) (1- +dec-nm-cells+)))))))

(defun dec-nm-set-weight (key w)
  "KEY's weight is W, not 0. -> 1, 0: no room near its place"
  (declare (type (unsigned-byte 32) key) (type (signed-byte 32) w))
  (let ((slot (logand key (1- +dec-nm-cells+))) (check (ash key -24)))
    (declare (type (unsigned-byte 32) slot check))
    (dotimes (k +dec-nm-probes+ 0)
      (let ((c (aref *dec-nm-weights* slot)))
        (declare (type (unsigned-byte 16) c))
        (when (or (= c 0) (= (ash c -8) check))
          (when (= c 0) (incf *dec-nm-nweights*))
          (setf (aref *dec-nm-weights* slot) (logior (ash check 8) (wrap 8 w)))
          (return 1))
        (setq slot (logand (1+ slot) (1- +dec-nm-cells+)))))))

(defun dec-nm-no-weights ()
  (dotimes (i +dec-nm-cells+) (setf (aref *dec-nm-weights* i) 0))
  (setq *dec-nm-nweights* 0)
  nil)

(defun dec-nm-no-labels ()
  (dotimes (i 4096) (setf (aref *dec-nm-label-find* i) 0))
  (setq *dec-nm-nlabels* 1 *dec-nm-vocab-end* 0)
  nil)

(defun dec-nm-label-of (hash)
  "the label of the token with HASH, 0: it is not in the vocabulary"
  (declare (type (unsigned-byte 32) hash))
  (let ((slot (logand hash 4095)))
    (declare (type (unsigned-byte 32) slot))
    (loop
      (let ((l (aref *dec-nm-label-find* slot)))
        (declare (type (unsigned-byte 32) l))
        (when (or (= l 0) (= (aref *dec-nm-label-hash* l) hash)) (return l))
        (setq slot (logand (1+ slot) 4095))))))

(defmacro dec-nm-letter-p (c) `(or (<= 97 ,c 122) (<= 65 ,c 90)))
(defmacro dec-nm-lower (c) `(if (<= 65 ,c 90) (+ ,c 32) ,c))

(defun dec-nm-label-add (hash from end)
  "a label for the letters FROM..END-1 of *DEC-TEXT*, whose hash is HASH -> the label, 0: no room"
  (declare (type (unsigned-byte 32) hash from end))
  (let ((l (dec-nm-label-of hash)))
    (declare (type (unsigned-byte 32) l))
    (when (and (= l 0) (/= hash 0) (< *dec-nm-nlabels* +dec-nm-labels+)
               (< (+ *dec-nm-vocab-end* (- end from) 1) +dec-nm-vocab-cap+))
      (let ((slot (logand hash 4095)))
        (declare (type (unsigned-byte 32) slot))
        (loop (when (= (aref *dec-nm-label-find* slot) 0) (return)) (setq slot (logand (1+ slot) 4095)))
        (setq l *dec-nm-nlabels*)
        (setf (aref *dec-nm-label-find* slot) l (aref *dec-nm-label-at* l) *dec-nm-vocab-end*
              (aref *dec-nm-label-hash* l) hash)
        (setq *dec-nm-nlabels* (1+ l))
        (loop for i of-type (unsigned-byte 32) from from below end
              do (setf (aref *dec-nm-vocab* *dec-nm-vocab-end*) (dec-nm-lower (aref *dec-text* i)))
                 (setq *dec-nm-vocab-end* (1+ *dec-nm-vocab-end*)))
        (setf (aref *dec-nm-vocab* *dec-nm-vocab-end*) 0)
        (setq *dec-nm-vocab-end* (1+ *dec-nm-vocab-end*))))
    l))

(defun dec-nm-put-label (l)
  "the letters of label L more, as DEC-TEXT-PUT"
  (declare (type (unsigned-byte 32) l))
  (let ((i (aref *dec-nm-label-at* l)))
    (declare (type (unsigned-byte 32) i))
    (loop (when (= (aref *dec-nm-vocab* i) 0) (return))
          (dec-text-put (aref *dec-nm-vocab* i))
          (setq i (1+ i))))
  nil)

;; the tokens of a text (DEC-NM-SPLIT): the last one is the head, the first of several the modifier
(declaim (type (unsigned-byte 32) *dec-nm-head* *dec-nm-mod* *dec-nm-head-at*
               *dec-nm-head-end* *dec-nm-mod-at* *dec-nm-mod-end*))
(defparameter *dec-nm-head* 0) (defparameter *dec-nm-mod* 0)
(defparameter *dec-nm-head-at* 0) (defparameter *dec-nm-head-end* 0)
(defparameter *dec-nm-mod-at* 0) (defparameter *dec-nm-mod-end* 0)

(defun dec-nm-split (text)
  "the head's and the modifier's hashes (0 none) and places in TEXT. A token is a run of letters in one case, or a
   capital and the small letters after it; digits and what follows no letter are no part of one"
  (declare (type (unsigned-byte 32) text))
  (setq *dec-nm-head* 0 *dec-nm-mod* 0 *dec-nm-head-at* 0 *dec-nm-head-end* 0 *dec-nm-mod-at* 0 *dec-nm-mod-end* 0)
  (let ((i text) (h 0) (at 0) (before 0))  ; H 0: in no token
    (declare (type (unsigned-byte 32) i h at before))
    (loop
      (let* ((c (aref *dec-text* i)) (in (dec-nm-letter-p c)) (capital (<= 65 c 90)))
        (declare (type (unsigned-byte 32) c))
        (when (and (/= h 0)
                   (or (not in)
                       (and capital (or (<= 97 before 122) (<= 97 (aref *dec-text* (1+ i)) 122)))))
          (when (= *dec-nm-head* 0) (setq *dec-nm-mod* h *dec-nm-mod-at* at *dec-nm-mod-end* i))
          (setq *dec-nm-head* h *dec-nm-head-at* at *dec-nm-head-end* i h 0))
        (when (= c 0) (return))
        (when in
          (when (= h 0) (setq h 2166136261 at i))
          (setq h (wrap 32 (* (logxor h (dec-nm-lower c)) 16777619))) ; FNV-1a
          (when (= h 0) (setq h 1)))
        (setq before c i (1+ i)))))
  (when (= *dec-nm-mod-at* *dec-nm-head-at*) (setq *dec-nm-mod* 0))
  nil)

;;; ---- the graph ---------------------------------------------------------------------------------------------------

(defun dec-nm-reset () (nn-reset) (nx-reset) nil)

(defun dec-nm-feature (n key)
  "node N has the feature KEY"
  (declare (type (unsigned-byte 32) n key))
  (let ((c (nn-nfeats n)) (at (* n +dec-nm-feats+)))
    (declare (type (unsigned-byte 32) c at))
    (when (and (/= n 0) (= (nn-known n) 0) (< c +dec-nm-feats+)
               (dotimes (i c t) (when (= (aref *dec-nm-feat* (+ at i)) key) (return nil))))
      (setf (aref *dec-nm-feat* (+ at c)) key (nn-nfeats n) (1+ c))))
  nil)

(defun dec-nm-feature-both (n tag x)
  "the feature (TAG X) of the unknown with head N, and of its modifier"
  (declare (type (unsigned-byte 32) n tag x))
  (when (/= n 0)
    (let ((key (dec-nm-mix (+ 1024 tag) x)))
      (declare (type (unsigned-byte 32) key))
      (dec-nm-feature n key)
      (when (= (nn-mod (1+ n)) 1) (dec-nm-feature (1+ n) (dec-nm-mix key 1)))))
  nil)

(defun dec-nm-known-token (n rel side hash)
  "a token that is known stands in relation REL to node N, on side SIDE of it"
  (declare (type (unsigned-byte 32) n rel side hash))
  (when (and (/= hash 0) (/= n 0) (= (nn-known n) 0))
    (setq side (+ side (* 32 (nn-mod n)))) ; what it means to a modifier is another thing
    (dec-nm-feature n (dec-nm-mix (dec-nm-mix (+ 2048 rel) side) hash))
    (let ((c (nn-nhints n)) (at (* n +dec-nm-hints+)))
      (declare (type (unsigned-byte 32) c at))
      (when (< c +dec-nm-hints+)
        (setf (aref *dec-nm-hint* (+ at c)) hash (aref *dec-nm-hint-rel* (+ at c)) (dec-nm-mix (+ 4096 rel) side)
              (nn-nhints n) (1+ c)))))
  nil)

(defun dec-nm-known-tokens (n rel side head mod)
  "a known name with the tokens HEAD and MOD (hashes) stands in relation REL to the unknown with head N"
  (declare (type (unsigned-byte 32) n rel side head mod))
  (when (/= n 0)
    (dec-nm-known-token n rel side head)
    (dec-nm-known-token n (+ rel +dec-nm-rel-mod+) side mod)
    (when (= (nn-mod (1+ n)) 1)
      (dec-nm-known-token (1+ n) rel side head)
      (dec-nm-known-token (1+ n) (+ rel +dec-nm-rel-mod+) side mod)))
  nil)

(defun dec-nm-known (n rel side text)
  "the name TEXT, a fact or a guess made before, stands in relation REL to the unknown with head N"
  (declare (type (unsigned-byte 32) n rel side text))
  (when (/= text 0)
    (dec-nm-split text)
    (dec-nm-known-tokens n rel side *dec-nm-head* *dec-nm-mod*))
  nil)

(defun dec-nm-node-one (kind ref split known mod named hash)
  (declare (type (unsigned-byte 32) kind ref split known mod named hash))
  (let ((n (nn-alloc)))
    (declare (type (unsigned-byte 32) n))
    (when (/= n 0)
      (setf (nn-kind n) kind (nn-ref n) ref (nn-split n) split (nn-known n) known (nn-mod n) mod (nn-named n) named
            (nn-hash n) hash (nn-nfeats n) 0 (nn-nhints n) 0 (nn-ncands n) 0 (nn-degree n) 0 (nn-edges n) 0
            (nn-label n) 0 (nn-prob n) 0)
      (when (< n +dec-nm-node-cap+) (setf (nn-mod (1+ n)) 0)))
    n))

(defun dec-nm-node (kind ref split known text)
  "the unknown REF of KIND; TEXT its name when it is KNOWN or an example's -> its head's node, 0: no room"
  (declare (type (unsigned-byte 32) kind ref split known text))
  (dec-nm-split text)
  (let ((named (if (= text 0) 0 1)) (head *dec-nm-head*) (mod *dec-nm-mod*))
    (declare (type (unsigned-byte 32) named head mod))
    (when (and (= split 1) (= known 0) (/= text 0))
      (dec-nm-label-add head *dec-nm-head-at* *dec-nm-head-end*)
      (when (= *dec-nm-two* 1) (dec-nm-label-add mod *dec-nm-mod-at* *dec-nm-mod-end*)))
    (if (>= (+ (nn-count) 2) +dec-nm-node-cap+)
        0
        (let ((n (dec-nm-node-one kind ref split known 0 named head)))
          (declare (type (unsigned-byte 32) n))
          (when (= *dec-nm-two* 1)
            (let ((m (dec-nm-node-one kind ref split known 1 named mod)))
              (declare (type (unsigned-byte 32) m))
              (dec-nm-link-one (dec-nm-rel modifier) 0 n m)))
          (dec-nm-feature-both n 0 kind) ; how often a label is the name of one
          n))))

(defun dec-nm-link-one (rel sym a b)
  "the nodes A and B, neither of them known, in relation REL"
  (declare (type (unsigned-byte 32) rel sym a b))
  (when (and (/= a b) (= (nn-known a) 0) (= (nn-known b) 0)
             (< (nn-degree a) +dec-nm-degree+) (< (nn-degree b) +dec-nm-degree+))
    (let ((e (nn-edges a)) (new t))
      (declare (type (unsigned-byte 32) e))
      (loop
        (when (= e 0) (return))
        (when (and (= (nx-rel e) rel)
                   (or (and (= (nx-a e) a) (= (nx-b e) b)) (and (= sym 1) (= (nx-a e) b) (= (nx-b e) a))))
          (setq new nil)
          (return))
        (setq e (if (= (nx-a e) a) (nx-next-a e) (nx-next-b e))))
      (when new
        (setq e (nx-alloc))
        (when (/= e 0)
          (setf (nx-rel e) rel (nx-sym e) sym (nx-a e) a (nx-b e) b
                (nx-next-a e) (nn-edges a) (nx-next-b e) (nn-edges b)
                (nn-edges a) e (nn-edges b) e)
          (incf (nn-degree a))
          (incf (nn-degree b))))))
  nil)

(defun dec-nm-known-node (n rel side k)
  "the tokens of the known node K stand in relation REL to the unknown with head N"
  (declare (type (unsigned-byte 32) n rel side k))
  (let ((mod (if (= (nn-mod (1+ k)) 1) (nn-hash (1+ k)) 0)))
    (declare (type (unsigned-byte 32) mod))
    (dec-nm-known-tokens n rel side (nn-hash k) mod))
  nil)

(defun dec-nm-link (rel sym a b)
  "the unknowns with heads A and B in relation REL: a pairwise factor, or what is known of one is a feature of
   the other"
  (declare (type (unsigned-byte 32) rel sym a b))
  (when (and (/= a 0) (/= b 0) (/= a b))
    (cond ((= (nn-known a) 1) (dec-nm-known-node b rel (if (= sym 1) 0 1) a))
          ((= (nn-known b) 1) (dec-nm-known-node a rel 0 b))
          (t (dec-nm-link-one rel sym a b)
             (when (and (= (nn-mod (1+ a)) 1) (= (nn-mod (1+ b)) 1))
               (dec-nm-link-one (+ rel +dec-nm-rel-mod+) sym (1+ a) (1+ b))))))
  nil)

;;; ---- inference ---------------------------------------------------------------------------------------------------

(defun dec-nm-unary (n hash)
  "the score of the label with HASH at node N, without its neighbours"
  (declare (type (unsigned-byte 32) n hash))
  (let ((s 0) (at (* n +dec-nm-feats+)) (ht (* n +dec-nm-hints+)))
    (declare (type (signed-byte 32) s) (type (unsigned-byte 32) at ht))
    (dotimes (i (nn-nfeats n))
      (incf s (dec-nm-weight (dec-nm-mix (aref *dec-nm-feat* (+ at i)) hash))))
    (dotimes (i (nn-nhints n))
      (when (= (aref *dec-nm-hint* (+ ht i)) hash)
        (incf s (dec-nm-weight (aref *dec-nm-hint-rel* (+ ht i))))))
    s))

(defun dec-nm-candidates (n)
  "the best labels of node N by their own scores, the best first and the lower of two alike first"
  (declare (type (unsigned-byte 32) n))
  (let ((at (* n +dec-nm-cands+)) (c 0))
    (declare (type (unsigned-byte 32) at c))
    (dotimes (l *dec-nm-nlabels*)
      (let ((s (dec-nm-unary n (if (= l 0) 0 (aref *dec-nm-label-hash* l)))) (k c))
        (declare (type (signed-byte 32) s) (type (unsigned-byte 32) k))
        (when (or (< c +dec-nm-cands+) (> s (aref *dec-nm-belief* (+ at (1- c)))))
          (if (< c +dec-nm-cands+) (incf c) (decf k))
          (loop
            (when (or (= k 0) (<= s (aref *dec-nm-belief* (+ at (1- k))))) (return))
            (setf (aref *dec-nm-belief* (+ at k)) (aref *dec-nm-belief* (+ at (1- k)))
                  (aref *dec-nm-cand* (+ at k)) (aref *dec-nm-cand* (+ at (1- k))))
            (decf k))
          (setf (aref *dec-nm-belief* (+ at k)) s (aref *dec-nm-cand* (+ at k)) l))))
    (setf (nn-ncands n) c))
  nil)

(defmacro dec-nm-cand-hash (n k)
  `(let ((l (aref *dec-nm-cand* (+ (* ,n +dec-nm-cands+) ,k))))
     (declare (type (unsigned-byte 32) l))
     (if (= l 0) 0 (aref *dec-nm-label-hash* l))))

(defun dec-nm-pairs (e)
  "the weights of edge E for the labels kept at its ends; no messages yet"
  (declare (type (unsigned-byte 32) e))
  (let ((a (nx-a e)) (b (nx-b e)) (at (* e 64)) (same (dec-nm-weight (dec-nm-key-same (nx-rel e)))))
    (declare (type (unsigned-byte 32) a b at) (type (signed-byte 32) same))
    (dotimes (i (nn-ncands a))
      (let ((x (dec-nm-cand-hash a i)))
        (declare (type (unsigned-byte 32) x))
        (dotimes (k (nn-ncands b))
          (let* ((y (dec-nm-cand-hash b k)) (w (dec-nm-weight (dec-nm-key-pair (nx-rel e) (nx-sym e) x y))))
            (declare (type (unsigned-byte 32) y) (type (signed-byte 32) w))
            (setf (aref *dec-nm-pair* (+ at (* i 8) k)) (if (and (= x y) (/= x 0)) (+ w same) w))))))
    (dotimes (i 16) (setf (aref *dec-nm-message* (+ (* e 16) i)) 0)))
  nil)

(defun dec-nm-send (e to-b)
  "the message over edge E, to B (TO-B 1) or to A: for each label there the best its sender can do with it. -> changed?"
  (declare (type (unsigned-byte 32) e to-b))
  (let* ((from (if (= to-b 1) (nx-a e) (nx-b e))) (to (if (= to-b 1) (nx-b e) (nx-a e)))
         (fb (* from +dec-nm-cands+)) (tb (* to +dec-nm-cands+))
         (in (+ (* e 16) (if (= to-b 1) 0 8))) (out (+ (* e 16) (if (= to-b 1) 8 0)))
         (new (make-array 8 :element-type '(signed-byte 32) :initial-element 0)) (top -1000000000) (changed nil))
    (declare (type (unsigned-byte 32) from to fb tb in out) (type (signed-byte 32) top)
             (type (simple-array (signed-byte 32) (8)) new))
    (dotimes (k (nn-ncands to))
      (let ((best -1000000000))
        (declare (type (signed-byte 32) best))
        (dotimes (i (nn-ncands from))
          (let ((s (+ (- (aref *dec-nm-belief* (+ fb i)) (aref *dec-nm-message* (+ in i)))
                      (aref *dec-nm-pair* (+ (* e 64) (if (= to-b 1) (+ (* i 8) k) (+ (* k 8) i)))))))
            (declare (type (signed-byte 32) s))
            (when (> s best) (setq best s))))
        (setf (aref new k) best)
        (when (> best top) (setq top best))))
    (dotimes (k (nn-ncands to))
      (let ((m (- (aref new k) top)))
        (declare (type (signed-byte 32) m))
        (when (/= m (aref *dec-nm-message* (+ out k)))
          (setq changed t)
          (incf (aref *dec-nm-belief* (+ tb k)) (- m (aref *dec-nm-message* (+ out k))))
          (setf (aref *dec-nm-message* (+ out k)) m))))
    changed))

(defmacro define-dec-nm-exp ()
  "65536 e^(-i/64)"
  `(progn
     (declaim (type (simple-array (unsigned-byte 32) (1024)) *dec-nm-exp*))
     (defparameter *dec-nm-exp*
       (make-array 1024 :element-type '(unsigned-byte 32)
                        :initial-contents ',(loop for i below 1024 collect (round (* 65536 (exp (- (/ i 64d0))))))))))
(define-dec-nm-exp)

(defun dec-nm-share (n label temperature)
  "the probability of LABEL at node N, of 1000, from the scores after the inference"
  (declare (type (unsigned-byte 32) n label temperature))
  (let ((at (* n +dec-nm-cands+)) (top -1000000000) (sum 0) (own 0))
    (declare (type (unsigned-byte 32) at) (type (signed-byte 32) top) (type (unsigned-byte 64) sum own))
    (dotimes (k (nn-ncands n))
      (when (> (aref *dec-nm-belief* (+ at k)) top) (setq top (aref *dec-nm-belief* (+ at k)))))
    (dotimes (k (nn-ncands n))
      (let* ((d (- top (aref *dec-nm-belief* (+ at k)))) ; in 1/16: 64 x 256 / 16 = 1024
             (i (floor (* d 1024) temperature)) (p (if (< i 1024) (aref *dec-nm-exp* i) 0)))
        (declare (type (unsigned-byte 32) d p) (type (unsigned-byte 64) i))
        (incf sum p)
        (when (= (aref *dec-nm-cand* (+ at k)) label) (setq own p))))
    (if (= sum 0) 0 (floor (* own 1000) sum))))

(defun dec-nm-infer (split)
  "the labels (NN-LABEL) of the unknown nodes of SPLIT, and how sure each is (NN-PROB)"
  (declare (type (unsigned-byte 32) split))
  (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
        do (when (and (= (nn-split n) split) (= (nn-known n) 0)) (dec-nm-candidates n)))
  (loop for e of-type (unsigned-byte 32) from 1 to (nx-count)
        do (when (= (nn-split (nx-a e)) split) (dec-nm-pairs e)))
  (dotimes (sweep +dec-nm-sweeps+)
    (let ((changed nil))
      (loop for e of-type (unsigned-byte 32) from 1 to (nx-count)
            do (when (= (nn-split (nx-a e)) split)
                 (when (dec-nm-send e 1) (setq changed t))
                 (when (dec-nm-send e 0) (setq changed t))))
      (unless changed (return))))
  (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
        do (when (and (= (nn-split n) split) (= (nn-known n) 0))
             (let ((at (* n +dec-nm-cands+)) (best 0))
               (declare (type (unsigned-byte 32) at best))
               (dotimes (k (nn-ncands n))
                 (when (> (aref *dec-nm-belief* (+ at k)) (aref *dec-nm-belief* (+ at best))) (setq best k)))
               (setf (nn-label n) (aref *dec-nm-cand* (+ at best))
                     (nn-prob n) (dec-nm-share n (nn-label n) *dec-nm-temperature*)))))
  nil)

(defun dec-nm-sure (n)
  "how sure the whole name of the unknown with head N is, of 1000"
  (declare (type (unsigned-byte 32) n))
  (if (= (nn-mod (1+ n)) 1) (floor (* (nn-prob n) (nn-prob (1+ n))) 1000) (nn-prob n)))

;;; ---- what the values say -----------------------------------------------------------------------------------------

(defmacro dec-nm-each-value ((v b) &body body)
  "BODY for each value V of each block B, in order"
  `(loop for ,b of-type (unsigned-byte 32) from 1 to (db-count)
         do (let ((,v (db-first ,b)))
              (declare (type (unsigned-byte 32) ,v))
              (loop (when (= ,v 0) (return))
                    ,@body
                    (setq ,v (dv-next ,v))))))

(defmacro dec-nm-resize-p (op)
  "does the operation OP give its operand, resized?"
  `(or (= ,op (dop copy)) (= ,op (dop trunc)) (= ,op (dop zext)) (= ,op (dop sext))))

(defun dec-nm-leaf (v)
  "the variable that V is, resized or with a constant added; 0: none"
  (declare (type (unsigned-byte 32) v))
  (let ((x v))
    (declare (type (unsigned-byte 32) x))
    (dotimes (k 8 0)
      (let ((op (dv-op x)))
        (declare (type (unsigned-byte 8) op))
        (cond ((= x 0) (return 0))
              ((/= (dv-var x) 0) (return (dv-var x)))
              ((dec-nm-resize-p op) (setq x (dv-a x)))
              ((and (or (= op (dop add)) (= op (dop sub))) (dec-const-p (dv-b x))) (setq x (dv-a x)))
              (t (return 0)))))))

(defmacro dec-nm-say (x &rest facts)
  "the variable X, if it is one, has FACTS"
  `(setf (aref *dec-nm-bits* ,x) (logior (aref *dec-nm-bits* ,x) (dec-nm-fact ,@facts))))
(defmacro dec-nm-is (x &rest facts) `(logtest (aref *dec-nm-bits* ,x) (dec-nm-fact ,@facts)))

(defun dec-nm-pointer-p (x)
  (declare (type (unsigned-byte 32) x))
  (= (dt-kind (dx-type x)) +dec-ty-ptr+))

(defun dec-nm-address (v write)
  "the variables in the address V of a load (WRITE 0) or a store: its base, and what is added to it"
  (declare (type (unsigned-byte 32) v write))
  (let ((stack (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
        (scaled (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (n 1) (base 0) (first 0) (steps 0))
    (declare (type (simple-array (unsigned-byte 32) (16)) stack) (type (simple-array (unsigned-byte 8) (16)) scaled)
             (type (unsigned-byte 32) n base first steps))
    (setf (aref stack 0) v)
    (loop
      (when (or (= n 0) (= steps 64)) (return))
      (decf n)
      (incf steps)
      (let* ((u (aref stack n)) (s (aref scaled n)) (op (dv-op u)) (x (dv-var u)))
        (declare (type (unsigned-byte 32) u x) (type (unsigned-byte 8) s op))
        (cond ((/= x 0)
               (cond ((= s 1) (dec-nm-say x index))
                     ((and (= base 0) (dec-nm-pointer-p x)) (setq base x))
                     ((= first 0) (setq first x))
                     (t (dec-nm-say x index byte-index))))
              ((and (= op (dop add)) (< n 14))
               (setf (aref stack n) (dv-b u) (aref scaled n) s (aref stack (1+ n)) (dv-a u) (aref scaled (1+ n)) s)
               (incf n 2))
              ((or (dec-nm-resize-p op) (= op (dop sub)))
               (setf (aref stack n) (dv-a u) (aref scaled n) s)
               (incf n))
              ((and (or (= op (dop shl)) (= op (dop mul))) (dec-const-p (dv-b u)))
               (setf (aref stack n) (dv-a u) (aref scaled n) 1)
               (incf n)))))
    (when (= base 0) (setq base first first 0))
    (when (/= first 0) (dec-nm-say first index byte-index))
    (when (/= base 0) (if (= write 1) (dec-nm-say base base written) (dec-nm-say base base read))))
  nil)

(defun dec-nm-phi (v b)
  "what the phi V of block B says of its variable"
  (declare (type (unsigned-byte 32) v b))
  (let ((x (dv-var v)) (flag t))
    (declare (type (unsigned-byte 32) x))
    (dotimes (k (dec-nargs v))
      (let ((y (dec-arg v k)))
        (declare (type (unsigned-byte 32) y))
        (dotimes (i 4)
          (if (dec-nm-resize-p (dv-op y)) (setq y (dv-a y)) (return)))
        (let* ((op (dv-op y)) (n (aref *dec-op-args* op)) (l (dv-a y)) (r (dv-b y)))
          (declare (type (unsigned-byte 8) op n) (type (unsigned-byte 32) l r))
          (unless (and (dec-const-p y) (<= (dv-imm y) 1)) (setq flag nil))
          (when (and (dec-const-p y) (> (dv-width y) 1) (< (dec-signed y) 0)) (dec-nm-say x negative))
          (when (= n 2)
            (let ((left (or (= l v) (= (dv-var l) x))) (right (or (= r v) (= (dv-var r) x))))
              (cond ((and left (or (= op (dop add)) (= op (dop sub))) (dec-const-p r))
                     (dec-nm-say x counter)
                     (setf (aref *dec-nm-nest* x) (db-depth b)))
                    ((and (or left right) (not (and left right))
                          (or (= op (dop add)) (= op (dop or)) (= op (dop xor)) (= op (dop mul)) (= op (dop fadd))
                              (= op (dop fmul))))
                     (dec-nm-say x accum))))))))
    (when flag (dec-nm-say x bool)))
  nil)

(defun dec-nm-string-p (v)
  "is V the address of a text that nothing writes?"
  (declare (type (unsigned-byte 32) v))
  (and (= (dv-op v) (dop addr)) (dec-constant-p (dv-imm v))
       (let ((c (dec-image-byte (dv-imm v)))) (declare (type (unsigned-byte 8) c)) (<= 9 c 126))))

(defmacro dec-nm-word-p (c) `(or (dec-nm-letter-p ,c) (<= 48 ,c 57) (= ,c 95)))

(defun dec-nm-format (v k)
  "argument K of the call V is a text: a format's word before a conversion names the argument that it prints"
  (declare (type (unsigned-byte 32) v k))
  (let ((p (dv-imm (dec-arg v k))) (arg (1+ k)) (from 0) (end 0) (in nil))
    (declare (type (unsigned-byte 64) p from end) (type (unsigned-byte 32) arg))
    (dotimes (i 256)
      (let ((c (dec-image-byte p)))
        (declare (type (unsigned-byte 8) c))
        (setq p (wrap 64 (1+ p)))
        (cond ((or (= c 0) (>= arg (dec-nargs v))) (return))
              ((= c 37)                 ; %
               (setq in nil)
               (setq c (dec-image-byte p))
               (cond ((= c 0) (return))
                     ((= c 37) (setq p (wrap 64 (1+ p)) from 0))
                     (t
                      (let ((x 0))
                        (declare (type (unsigned-byte 32) x))
                        ;; its flags, width and length; a `*` takes an argument of its own
                        (dotimes (j 16)
                          (when (= c 0) (return))
                          (when (= c 42) (incf arg))
                          (setq p (wrap 64 (1+ p)))
                          (unless (or (<= 32 c 57) (= c 104) (= c 108) (= c 122) (= c 76)) (return))
                          (setq c (dec-image-byte p)))
                        (when (< arg (dec-nargs v)) (setq x (dec-nm-leaf (dec-arg v arg))))
                        (when (and (/= x 0) (/= from 0) (<= 2 (- end from) 31) (= (aref *dec-nm-word* x) 0))
                          (dotimes (j (- end from))
                            (let ((l (dec-image-byte (+ from j))))
                              (declare (type (unsigned-byte 8) l))
                              (dec-text-put (dec-nm-lower l))))
                          (setf (aref *dec-nm-word* x) (dec-text-done)))
                        (incf arg)
                        (setq from 0)))))
              ((and in (dec-nm-word-p c)) (setq end p))
              ((dec-nm-letter-p c) (setq from (- p 1) end p in t))
              (t (setq in nil))))))
  nil)

(defun dec-nm-facts ()
  "the facts of the variables of the function at hand: *DEC-NM-BITS*, -WORD*, -OF*, -NEST*"
  (loop for x of-type (unsigned-byte 32) from 0 to (dx-count)
        do (setf (aref *dec-nm-bits* x) 0 (aref *dec-nm-word* x) 0 (aref *dec-nm-of* x) 0 (aref *dec-nm-nest* x) 0
                 (aref *dec-nm-at* x) 0))
  (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
        do (when (= (dx-kind x) +dec-var-param+) (dec-nm-say x param))
           (when (/= (dx-type x) 0)
             (let ((kind (dt-kind (dx-type x))))
               (declare (type (unsigned-byte 8) kind))
               (when (= kind +dec-ty-float+) (dec-nm-say x float))
               (when (= kind +dec-ty-ptr+)
                 (dec-nm-say x pointer)
                 (when (and (/= (dt-elem (dx-type x)) 0) (= (dt-kind (dt-elem (dx-type x))) +dec-ty-char+))
                   (dec-nm-say x str))))))
  (dec-nm-each-value (v b)
    (let ((op (dv-op v)) (x (dv-var v)))
      (declare (type (unsigned-byte 8) op) (type (unsigned-byte 32) x))
      (when (/= x 0)
        (cond ((= op (dop phi)) (dec-nm-phi v b))
              ((or (= op (dop call)) (= op (dop result))) (dec-nm-say x call-result))
              ((= op (dop load)) (dec-nm-say x loaded))
              ((dec-op-bool-p op) (dec-nm-say x bool))))
      (cond ((= op (dop load)) (dec-nm-address (dv-a v) 0))
            ((= op (dop store))
             (dec-nm-address (dv-a v) 1)
             (dec-nm-say (dec-nm-leaf (dv-b v)) stored))
            ((= op (dop and))
             (if (dec-const-p (dv-b v))
                 (let ((c (dv-imm (dv-b v))))
                   (declare (type (unsigned-byte 64) c))
                   (when (and (> c 1) (= (logand c (1- c)) 0)) (dec-nm-say (dec-nm-leaf (dv-a v)) flags)))
                 (dec-nm-say (dec-nm-leaf (dv-b v)) mask)))
            ((or (= op (dop shl)) (= op (dop shr)) (= op (dop sar))) (dec-nm-say (dec-nm-leaf (dv-b v)) shift))
            ((or (= op (dop sdiv)) (= op (dop udiv)) (= op (dop srem)) (= op (dop urem)))
             (dec-nm-say (dec-nm-leaf (dv-b v)) divisor))
            ((and (or (= op (dop eq)) (= op (dop ne))) (dec-const-p (dv-b v)) (= (dv-imm (dv-b v)) 0))
             (dec-nm-say (dec-nm-leaf (dv-a v)) null))
            ((= op (dop call))
             (dotimes (k (dec-nargs v))
               (dec-nm-say (dec-nm-leaf (dec-arg v k)) call-arg)
               (when (dec-nm-string-p (dec-arg v k)) (dec-nm-format v k)))))))
  (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
        do (when (and (= (db-end b) +dec-end-return+) (/= (db-cond b) 0))
             (dec-nm-say (dec-nm-leaf (db-cond b)) returned)))
  ;; what a counter is compared with or multiplied by, now that the counters are known
  (setf (aref *dec-nm-bits* 0) 0)
  (dec-nm-each-value (v b)
    (let ((op (dv-op v)))
      (declare (type (unsigned-byte 8) op))
      (when (and (= (aref *dec-op-args* op) 2) (or (dec-op-bool-p op) (= op (dop mul))))
        (let ((x (dec-nm-leaf (dv-a v))) (y (dec-nm-leaf (dv-b v))))
          (declare (type (unsigned-byte 32) x y))
          (when (and (/= x 0) (/= y 0))
            (when (dec-nm-is y counter) (let ((z x)) (declare (type (unsigned-byte 32) z)) (setq x y y z)))
            (when (and (dec-nm-is x counter) (not (dec-nm-is y counter)))
              (cond ((= op (dop mul)) (dec-nm-say y stride))
                    ((dec-nm-is x base) (dec-nm-say y end))
                    (t (dec-nm-say y bound) (setf (aref *dec-nm-of* y) x)))))))))
  nil)

(defun dec-nm-role (x)
  "the role of the variable X, by its facts"
  (declare (type (unsigned-byte 32) x))
  (cond ((/= (aref *dec-nm-word* x) 0) (dec-role hint))
        ((dec-nm-is x base)
         (cond ((and (dec-nm-is x str) (not (dec-nm-is x written))) (dec-role str))
               ((not (dec-nm-is x counter index)) (dec-role ptr))
               ((not (dec-nm-is x read)) (dec-role dst))
               ((not (dec-nm-is x written)) (dec-role src))
               (t (dec-role walk))))
        ((dec-nm-is x counter) (dec-role counter))
        ((dec-nm-is x end) (dec-role end))
        ((dec-nm-is x bound) (if (dec-nm-is (aref *dec-nm-of* x) byte-index) (dec-role size) (dec-role count)))
        ((dec-nm-is x index byte-index) (dec-role index))
        ((dec-nm-is x flags) (dec-role flags))
        ((dec-nm-is x mask) (dec-role mask))
        ((dec-nm-is x accum) (dec-role sum))
        ((dec-nm-is x returned)
         (cond ((dec-nm-is x negative) (dec-role error))
               ((dec-nm-is x param) (dec-role param))
               (t (dec-role result))))
        ((dec-nm-is x bool) (dec-role flag))
        ((dec-nm-is x stride) (dec-role stride))
        ((dec-nm-is x divisor) (dec-role divisor))
        ((dec-nm-is x shift) (dec-role shift))
        ((dec-nm-is x str) (dec-role str))
        ((dec-nm-is x pointer) (dec-role ptr))
        ((dec-nm-is x call-result) (dec-role ret))
        ((dec-nm-is x param) (dec-role param))
        (t (dec-role none))))

;;; ---- the graph of one function -----------------------------------------------------------------------------------

(defun dec-nm-func-at (addr)
  "the function that starts at ADDR, 0: none. The functions are in order of address (DF-)"
  (declare (type (unsigned-byte 64) addr))
  (let ((lo 1) (hi (df-count)))
    (declare (type (unsigned-byte 32) lo hi))
    (loop
      (when (> lo hi) (return 0))
      (let ((m (ash (+ lo hi) -1)))
        (declare (type (unsigned-byte 32) m))
        (cond ((= (df-addr m) addr) (return m))
              ((< (df-addr m) addr) (setq lo (1+ m)))
              (t (setq hi (1- m))))))))

(defun dec-nm-callee (v)
  "the function that the call V calls, 0: not known"
  (declare (type (unsigned-byte 32) v))
  (if (and (/= (dv-a v) 0) (= (dv-op (dv-a v)) (dop addr))) (dec-nm-func-at (dv-imm (dv-a v))) 0))

(defun dec-nm-param (f k)
  "parameter K of the function F's type (DM-), 0: none"
  (declare (type (unsigned-byte 32) f k))
  (let ((m (if (= (df-type f) 0) 0 (dt-fields (df-type f)))))
    (declare (type (unsigned-byte 32) m))
    (dotimes (i k m)
      (when (= m 0) (return 0))
      (setq m (dm-next m)))))

(defun dec-nm-member (addr)
  "the field (DM-) at the address ADDR, by its base's type; 0: none"
  (declare (type (unsigned-byte 32) addr))
  (let ((a addr) (off 0))
    (declare (type (unsigned-byte 32) a off))
    (when (and (= (dv-var a) 0) (= (dv-op a) (dop add)) (dec-const-p (dv-b a)))
      (setq off (wrap 32 (dv-imm (dv-b a))) a (dv-a a)))
    (let ((ty (if (/= (dv-var a) 0) (dx-type (dv-var a)) (dv-type a))))
      (declare (type (unsigned-byte 32) ty))
      (when (or (= ty 0) (/= (dt-kind ty) +dec-ty-ptr+)) (return-from dec-nm-member 0))
      (setq ty (dt-elem ty))
      (when (or (= ty 0) (not (or (= (dt-kind ty) +dec-ty-struct+) (= (dt-kind ty) +dec-ty-class+))))
        (return-from dec-nm-member 0))
      (let ((m (dt-fields ty)))
        (declare (type (unsigned-byte 32) m))
        (dotimes (i 4096 0)
          (when (= m 0) (return 0))
          (when (= (dm-offset m) off) (return m))
          (setq m (dm-next m)))))))

(defun dec-nm-type-features (n ty)
  "the features of the unknown N that its type TY gives"
  (declare (type (unsigned-byte 32) n ty))
  (when (/= ty 0)
    (let ((e (dt-elem ty)))
      (declare (type (unsigned-byte 32) e))
      (dec-nm-feature-both n 1 (+ (* 256 (logand (dt-size ty) 65535)) (dt-kind ty)))
      (when (/= e 0)
        (dec-nm-feature-both n 2 (+ (* 256 (logand (dt-size e) 65535)) (dt-kind e)))
        (dec-nm-known n (dec-nm-rel owner) 1 (dt-name e)))))
  nil)

(defun dec-nm-build-func (f split)
  "the nodes and the edges of the variables of F, the function at hand, whose facts are found (DEC-NM-FACTS)"
  (declare (type (unsigned-byte 32) f split))
  (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
        do (let* ((known (if (and (= split 0) (/= (dx-name x) 0) (= (dx-score x) 1000)) 1 0))
                  (n (dec-nm-node +dec-nm-var+ x split known (if (or (= known 1) (/= split 0)) (dx-name x) 0))))
             (declare (type (unsigned-byte 32) known n))
             (setf (aref *dec-nm-at* x) n)
             (dec-nm-feature-both n 3 (dec-nm-role x))
             (when (= (dx-kind x) +dec-var-param+) (dec-nm-feature-both n 4 (dx-index x)))
             (dec-nm-type-features n (dx-type x))
             (let ((bits (aref *dec-nm-bits* x)))
               (declare (type (unsigned-byte 32) bits))
               (dotimes (i 32) (when (logbitp i bits) (dec-nm-feature-both n 5 i))))
             (dec-nm-known n (dec-nm-rel format) 0 (aref *dec-nm-word* x))
             (when (dec-nm-is x param returned) (dec-nm-known n (dec-nm-rel own) 0 (df-name f)))
             (when (and (> x 1) (= (dx-kind x) +dec-var-param+) (= (dx-kind (1- x)) +dec-var-param+))
               (dec-nm-link (dec-nm-rel next) 0 (aref *dec-nm-at* (1- x)) n))))
  (setf (aref *dec-nm-at* 0) 0)
  (dec-nm-each-value (v b)
    (let* ((op (dv-op v)) (args (aref *dec-op-args* op)) (d (aref *dec-nm-at* (dv-var v)))
           (ax (if (and (> args 0) (/= args 255)) (dec-nm-leaf (dv-a v)) 0))
           (bx (if (= args 2) (dec-nm-leaf (dv-b v)) 0))
           (an (aref *dec-nm-at* ax)) (bn (aref *dec-nm-at* bx)))
      (declare (type (unsigned-byte 8) op args) (type (unsigned-byte 32) d ax bx an bn))
      (unless (= op (dop phi)) (dec-nm-feature-both d 6 op))
      (cond ((= op (dop phi)) nil)
            ((= op (dop call))
             (let* ((g (dec-nm-callee v)) (name (if (= g 0) 0 (df-name g))))
               (declare (type (unsigned-byte 32) g name))
               (dec-nm-known d (dec-nm-rel result) 0 name)
               (dotimes (k (dec-nargs v))
                 (let ((n (aref *dec-nm-at* (dec-nm-leaf (dec-arg v k)))))
                   (declare (type (unsigned-byte 32) n))
                   (when (and (/= n 0) (/= g 0))
                     (dec-nm-known n (dec-nm-rel argument) (min k 15) name)
                     (let ((m (dec-nm-param g k)))
                       (declare (type (unsigned-byte 32) m))
                       (when (/= m 0) (dec-nm-known n (dec-nm-rel pass) 0 (dm-name m)))))))))
            ((= op (dop result))
             (let ((g (dec-nm-callee (dv-a v))))
               (declare (type (unsigned-byte 32) g))
               (when (/= g 0) (dec-nm-known d (dec-nm-rel result) 1 (df-name g)))))
            ((or (= op (dop load)) (= op (dop store)))
             (let ((m (dec-nm-member (dv-a v))) (n (if (= op (dop load)) d bn)))
               (declare (type (unsigned-byte 32) m n))
               (when (/= m 0)
                 (dec-nm-known n (if (= op (dop load)) (dec-nm-rel load) (dec-nm-rel store)) 0 (dm-name m)))
               (dec-nm-link (dec-nm-rel-def op) 0 n an)))
            (t
             (dec-nm-feature-both an 7 (* 2 op))
             (dec-nm-feature-both bn 7 (if (dec-op-comm-p op) (* 2 op) (1+ (* 2 op))))
             (when (and (= args 2) (dec-const-p (dv-b v)) (< (dv-imm (dv-b v)) 65536))
               (dec-nm-feature-both an 8 (+ (* 65536 op) (dv-imm (dv-b v)))))
             (dec-nm-link (dec-nm-rel-sides op) (if (dec-op-comm-p op) 1 0) an bn)
             (when (/= (dv-var v) ax)
               (dec-nm-link (if (dec-nm-resize-p op) (dec-nm-rel copy) (dec-nm-rel-def op)) 0 d an))
             (when (/= (dv-var v) bx) (dec-nm-link (dec-nm-rel-def op) 0 d bn))))))
  nil)

;;; ---- names as text -----------------------------------------------------------------------------------------------

(defun dec-nm-hash-text (x)
  (declare (type (unsigned-byte 32) x))
  (let ((h 2166136261) (i x))
    (declare (type (unsigned-byte 32) h i))
    (loop (when (= (aref *dec-text* i) 0) (return h))
          (setq h (wrap 32 (* (logxor h (aref *dec-text* i)) 16777619)) i (1+ i)))))

(defmacro dec-nm-reserved-case (hash &rest words)
  "is HASH that of one of WORDS?"
  `(case ,hash
     (,(mapcar (lambda (w)
                 (let ((h 2166136261))
                   (loop for c across w do (setq h (mod (* (logxor h (char-code c)) 16777619) 4294967296)))
                   h))
               words)
      t)
     (otherwise nil)))

(defun dec-nm-reserved-p (x)
  "is the text X a word of C or C++?"
  (declare (type (unsigned-byte 32) x))
  (dec-nm-reserved-case (dec-nm-hash-text x)
    "alignas" "alignof" "and" "asm" "auto" "bool" "break" "case" "catch" "char" "class" "compl" "concept" "const"
    "constexpr" "continue" "decltype" "default" "delete" "do" "double" "else" "enum" "explicit" "export" "extern"
    "false" "float" "for" "friend" "goto" "if" "inline" "int" "long" "mutable" "namespace" "new" "noexcept" "not"
    "nullptr" "operator" "or" "private" "protected" "public" "register" "requires" "restrict" "return" "short" "signed"
    "sizeof" "static" "struct" "switch" "template" "this" "throw" "true" "try" "typedef" "typeid" "typename" "union"
    "unsigned" "using" "virtual" "void" "volatile" "while" "xor"))

(defmacro dec-nm-role-text (role)
  "the text of ROLE's name, 0: it has none"
  `(case ,role
     ,@(loop for (nil name nil) in *dec-nm-roles* for i from 0 when name collect `(,i (dec-text ,name)))
     (otherwise 0)))
(defmacro dec-nm-role-score (role)
  `(case ,role ,@(loop for (nil nil score) in *dec-nm-roles* for i from 0 collect `(,i ,score)) (otherwise 0)))

(defun dec-nm-label-text (n)
  "the name that the inference gives the unknown with head N, 0: none"
  (declare (type (unsigned-byte 32) n))
  (let ((l (nn-label n)) (m (if (= (nn-mod (1+ n)) 1) (nn-label (1+ n)) 0)))
    (declare (type (unsigned-byte 32) l m))
    (if (= l 0)
        0
        (progn
          (when (and (/= m 0) (/= m l)) (dec-nm-put-label m) (dec-text-put 95))
          (dec-nm-put-label l)
          (dec-text-done)))))

(defun dec-nm-take (x)
  "the name X is used in the scope at hand"
  (declare (type (unsigned-byte 32) x))
  (when (and (/= x 0) (< *dec-nm-ntaken* 16384))
    (setf (aref *dec-nm-taken* *dec-nm-ntaken*) x)
    (incf *dec-nm-ntaken*))
  nil)

(defun dec-nm-taken-p (x)
  (declare (type (unsigned-byte 32) x))
  (dotimes (i *dec-nm-ntaken* nil) (when (= (aref *dec-nm-taken* i) x) (return t))))

(defun dec-nm-free-name (x)
  "the text X, or X and a number from 2, as is not used in the scope yet; now it is. 0: X is 0 or a word of C"
  (declare (type (unsigned-byte 32) x))
  (if (or (= x 0) (dec-nm-reserved-p x))
      0
      (let ((y x) (k 2))
        (declare (type (unsigned-byte 32) y k))
        (loop (when (or (= y 0) (not (dec-nm-taken-p y))) (return))
              (dec-text-put-text x)
              (dec-text-put-number k 10)
              (setq y (dec-text-done))
              (incf k))
        (dec-nm-take y)
        y)))

(defun dec-nm-counter-name (x)
  "i, j, k ... from the letter of the depth of the counter X's loop, the first that is free"
  (declare (type (unsigned-byte 32) x))
  (let ((k (min 5 (max 1 (aref *dec-nm-nest* x)))))
    (declare (type (unsigned-byte 32) k))
    (loop
      (when (> k 6) (return (dec-nm-free-name (dec-text "i"))))
      (dec-text-put (+ 104 k))
      (let ((y (dec-text-done)))
        (declare (type (unsigned-byte 32) y))
        (unless (dec-nm-taken-p y) (return (dec-nm-free-name y))))
      (incf k))))

;;; ---- the entries -------------------------------------------------------------------------------------------------

(defun dec-names (f)
  "DX-NAME, DX-ROLE and DX-SCORE of the variables of F, the function at hand"
  (declare (type (unsigned-byte 32) f))
  (dec-nm-reset)
  (dec-nm-facts)
  (when (> *dec-nm-nweights* 0)
    (dec-nm-build-func f 0)
    (dec-nm-infer 0))
  ;; what is named already, and the functions that F calls by name
  (setq *dec-nm-ntaken* 0)
  (dec-nm-take (df-name f))
  (dec-nm-each-value (v b)
    (when (= (dv-op v) (dop call))
      (let ((g (dec-nm-callee v)))
        (declare (type (unsigned-byte 32) g))
        (when (and (/= g 0) (not (dec-nm-taken-p (df-name g)))) (dec-nm-take (df-name g))))))
  (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
        do (when (and (/= (dx-name x) 0) (= (dx-score x) 1000)) (dec-nm-take (dx-name x))))
  (loop for x of-type (unsigned-byte 32) from 1 to (dx-count)
        do (setf (dx-role x) (dec-nm-role x))
           (unless (and (/= (dx-name x) 0) (= (dx-score x) 1000))
             (let* ((n (aref *dec-nm-at* x)) (role (dx-role x)) (name 0) (score (if (= n 0) 0 (dec-nm-sure n))))
               (declare (type (unsigned-byte 32) n role name score))
               (when (and (>= score *dec-nm-threshold*) (> score 0))
                 (setq name (dec-nm-free-name (dec-nm-label-text n))))
               (when (= name 0)
                 (setq score (dec-nm-role-score role)
                       name (cond ((= role (dec-role counter)) (dec-nm-counter-name x))
                                  ((= role (dec-role hint)) (dec-nm-free-name (aref *dec-nm-word* x)))
                                  (t (dec-nm-free-name (dec-nm-role-text role))))))
               (setf (dx-name x) name (dx-score x) (if (= name 0) 0 (min score 999))))))
  nil)

(defun dec-names-note (f)
  "what the values of F, the function at hand, say of the fields it uses and of F, for DEC-NAMES-PROGRAM"
  (declare (type (unsigned-byte 32) f))
  (dec-nm-facts)
  (let ((bits 0))
    (declare (type (unsigned-byte 32) bits))
    (dec-nm-each-value (v b)
      (let ((op (dv-op v)))
        (declare (type (unsigned-byte 8) op))
        (when (or (= op (dop load)) (= op (dop store)))
          (let ((m (dec-nm-member (dv-a v))) (x (if (= op (dop load)) (dv-var v) (dec-nm-leaf (dv-b v)))))
            (declare (type (unsigned-byte 32) m x))
            (when (and (/= m 0) (/= x 0))
              (setf (aref *dec-nm-field-bits* m)
                    (logior (aref *dec-nm-field-bits* m)
                            (logand (aref *dec-nm-bits* x)
                                    (dec-nm-fact counter bound end index byte-index
                                                 base accum bool flags mask str divisor
                                                 shift stride null float pointer)))))))))
    (loop for b of-type (unsigned-byte 32) from 1 to (db-count)
          do (when (> (db-depth b) 0) (setq bits (logior bits +dec-nm-loops+)))
             (when (and (= (db-end b) +dec-end-return+) (/= (db-cond b) 0))
               (let ((c (db-cond b)))
                 (declare (type (unsigned-byte 32) c))
                 (setq bits (logior bits (dec-nm-fact returned) (aref *dec-nm-bits* (dec-nm-leaf c))))
                 (when (dec-op-bool-p (dv-op c)) (setq bits (logior bits (dec-nm-fact bool))))
                 (when (and (dec-const-p c) (> (dv-width c) 1) (< (dec-signed c) 0))
                   (setq bits (logior bits (dec-nm-fact negative)))))))
    (setf (aref *dec-nm-func-bits* f) bits))
  nil)

(defun dec-nm-strings (lo hi)
  "the words of the texts that the functions LO..HI refer to"
  (declare (type (unsigned-byte 32) lo hi))
  (loop for r of-type (unsigned-byte 32) from 1 to (dr-count)
        do (let ((f (dr-from r)) (p (dr-addr r)))
             (declare (type (unsigned-byte 32) f) (type (unsigned-byte 64) p))
             (when (and (<= lo f hi) (= (dr-write r) 0) (/= (aref *dec-nm-at* (- f lo)) 0) (dec-constant-p p))
               (let ((words 0) (h 0) (letters 0))
                 (declare (type (unsigned-byte 32) words h letters))
                 (dotimes (i 64)
                   (let ((c (dec-image-byte p)))
                     (declare (type (unsigned-byte 8) c))
                     (cond ((dec-nm-letter-p c)
                            (when (= letters 0) (setq h 2166136261))
                            (setq h (wrap 32 (* (logxor h (dec-nm-lower c)) 16777619)))
                            (incf letters))
                           (t (when (> letters 2)
                                (dec-nm-known-token (aref *dec-nm-at* (- f lo)) (dec-nm-rel string) 0 h)
                                (incf words))
                              (setq letters 0)))
                     (when (or (= words 4) (and (/= c 9) (/= c 10) (not (<= 32 c 126)))) (return))
                     (setq p (wrap 64 (1+ p)))))))))
  nil)

(defun dec-nm-build-funcs (lo hi split)
  "the nodes and the edges of the functions LO..HI, a window at most"
  (declare (type (unsigned-byte 32) lo hi split))
  (loop for f of-type (unsigned-byte 32) from lo to hi
        do (let* ((known (if (= split 0)
                             (if (and (/= (df-name f) 0)
                                      (or (logtest (df-flags f) (logior +dec-func-named+ +dec-func-library+))
                                          (= (df-score f) 1000)))
                                 1
                                 0)
                             (if (logtest (df-flags f) +dec-func-library+) 1 0)))
                  (n (dec-nm-node +dec-nm-func+ f split known (if (or (= known 1) (/= split 0)) (df-name f) 0)))
                  (bits (aref *dec-nm-func-bits* f)) (size (df-size f)) (big 0) (ty (df-type f)))
             (declare (type (unsigned-byte 32) known n bits size big ty))
             (setf (aref *dec-nm-at* (- f lo)) n)
             (loop (when (= size 0) (return)) (setq size (ash size -1)) (incf big))
             (dec-nm-feature-both n 9 big)
             (dec-nm-feature-both n 10 (logand (df-flags f) (logior +dec-func-virtual+ +dec-func-thunk+ +dec-func-leaf+
                                                                    +dec-func-variadic+)))
             (when (/= (df-class f) 0) (dec-nm-known n (dec-nm-rel owner) 0 (dt-name (df-class f))))
             (when (/= ty 0)
               (when (/= (dt-elem ty) 0) (dec-nm-feature-both n 11 (dt-kind (dt-elem ty))))
               (let ((m (dt-fields ty)) (k 0))
                 (declare (type (unsigned-byte 32) m k))
                 (loop (when (or (= m 0) (= k 8)) (return))
                       (when (/= (dm-type m) 0) (dec-nm-feature-both n 12 (+ (* 16 k) (dt-kind (dm-type m)))))
                       (setq m (dm-next m))
                       (incf k))
                 (dec-nm-feature-both n 13 k)))
             (dotimes (i 32) (when (logbitp i bits) (dec-nm-feature-both n 14 i)))
             (when (and (> f lo) (= (df-unit f) (df-unit (1- f))))
               (dec-nm-link (dec-nm-rel next) 0 (aref *dec-nm-at* (- f lo 1)) n))))
  (loop for c of-type (unsigned-byte 32) from 1 to (dc-count)
        do (let* ((f (dc-from c)) (g (dc-to c)) (fin (<= lo f hi)) (gin (and (/= g 0) (<= lo g hi))))
             (declare (type (unsigned-byte 32) f g))
             (cond ((and fin gin)
                    (dec-nm-link (dec-nm-rel call) 0 (aref *dec-nm-at* (- f lo)) (aref *dec-nm-at* (- g lo))))
                   ((and fin (/= g 0)) (dec-nm-known (aref *dec-nm-at* (- f lo)) (dec-nm-rel call) 0 (df-name g)))
                   ((and gin (/= f 0)) (dec-nm-known (aref *dec-nm-at* (- g lo)) (dec-nm-rel call) 1 (df-name f))))))
  (dec-nm-strings lo hi)
  nil)

(defmacro dec-nm-record-p (ty) `(or (= (dt-kind ,ty) +dec-ty-struct+) (= (dt-kind ,ty) +dec-ty-class+)))

(defun dec-nm-build-struct (ty split)
  "the nodes and the edges of the fields of the struct TY"
  (declare (type (unsigned-byte 32) ty split))
  (let ((m (dt-fields ty)) (before 0) (k 0))
    (declare (type (unsigned-byte 32) m before k))
    (loop
      (when (or (= m 0) (= k 4096)) (return))
      (let* ((known (if (and (= split 0) (/= (dm-name m) 0) (= (dm-score m) 1000)) 1 0))
             (n (dec-nm-node +dec-nm-field+ m split known (if (or (= known 1) (/= split 0)) (dm-name m) 0)))
             (bits (aref *dec-nm-field-bits* m)))
        (declare (type (unsigned-byte 32) known n bits))
        (dec-nm-type-features n (dm-type m))
        (dec-nm-feature-both n 15 (min 64 (dm-offset m)))
        (when (= (dm-next m) 0) (dec-nm-feature-both n 16 0))
        (dotimes (i 32) (when (logbitp i bits) (dec-nm-feature-both n 17 i)))
        (dec-nm-known n (dec-nm-rel owner) 0 (dt-name ty))
        (when (/= before 0) (dec-nm-link (dec-nm-rel next) 0 before n))
        (setq before n m (dm-next m))
        (incf k))))
  nil)

(defun dec-nm-func-name-taken-p (x)
  "has a function the name X already? Now one has"
  (declare (type (unsigned-byte 32) x))
  (let ((slot (logand (wrap 32 (* x 2654435761)) 131071)))
    (declare (type (unsigned-byte 32) slot))
    (loop
      (let ((y (aref *dec-nm-func-names* slot)))
        (declare (type (unsigned-byte 32) y))
        (when (= y x) (return t))
        (when (= y 0) (setf (aref *dec-nm-func-names* slot) x) (return nil))
        (setq slot (logand (1+ slot) 131071))))))

(defun dec-nm-write-funcs ()
  "the names that the inference gave functions. One that another has already ends in the function's address"
  (loop for n of-type (unsigned-byte 32) from 1 to (nn-count)
        do (when (and (= (nn-kind n) +dec-nm-func+) (= (nn-mod n) 0) (= (nn-known n) 0))
             (let ((f (nn-ref n)) (score (min 999 (dec-nm-sure n))) (x 0))
               (declare (type (unsigned-byte 32) f score x))
               (when (and (>= score *dec-nm-threshold*) (or (= (df-name f) 0) (> score (df-score f))))
                 (setq x (dec-nm-label-text n))
                 (when (and (/= x 0) (or (dec-nm-reserved-p x) (dec-nm-func-name-taken-p x)))
                   (dec-text-put-text x)
                   (dec-text-put 95)
                   (dec-text-put-number (df-addr f) 16)
                   (setq x (dec-text-done)))
                 (when (/= x 0) (setf (df-name f) x (df-score f) score))))))
  nil)

(defun dec-nm-field-role (ty m)
  "the role of the field M of the struct TY: a pointer to another TY, or what its readers do with it"
  (declare (type (unsigned-byte 32) ty m))
  (let ((bits (aref *dec-nm-field-bits* m)) (e (if (= (dm-type m) 0) 0 (dt-elem (dm-type m)))))
    (declare (type (unsigned-byte 32) bits e))
    (cond ((and (= e ty) (= (dt-kind (dm-type m)) +dec-ty-ptr+))
           (if (dec-nm-taken-p (dec-text "next")) (dec-role prev) (dec-role next)))
          ((logtest bits (dec-nm-fact bound)) (dec-role count))
          ((logtest bits (dec-nm-fact flags)) (dec-role flags))
          ((logtest bits (dec-nm-fact index byte-index)) (dec-role index))
          (t (dec-role none)))))

(defun dec-nm-write-struct (ty)
  "the names of the fields of the struct TY, whose nodes' numbers begin at *DEC-NM-OF* 0 (0: none were made)"
  (declare (type (unsigned-byte 32) ty))
  (let ((n (aref *dec-nm-of* 0)) (m (dt-fields ty)) (k 0))
    (declare (type (unsigned-byte 32) n m k))
    (setq *dec-nm-ntaken* 0)
    (loop
      (when (or (= m 0) (= k 4096)) (return))
      (when (and (/= (dm-name m) 0) (= (dm-score m) 1000)) (dec-nm-take (dm-name m)))
      (setq m (dm-next m))
      (incf k))
    (setq m (dt-fields ty) k 0)
    (loop
      (when (or (= m 0) (= k 4096)) (return))
      ;; a struct that was too long for the nodes has them for its first fields
      (let ((own (and (/= n 0) (<= n (nn-count)) (= (nn-ref n) m))))
        (unless (and (/= (dm-name m) 0) (= (dm-score m) 1000))
          (let ((score (if own (min 999 (dec-nm-sure n)) 0)) (x 0) (old (if (= (dm-name m) 0) 0 (dm-score m))))
            (declare (type (unsigned-byte 32) score x old))
            (when (and (> score old) (>= score *dec-nm-threshold*)) (setq x (dec-nm-free-name (dec-nm-label-text n))))
            (when (= x 0)
              (let ((role (dec-nm-field-role ty m)))
                (declare (type (unsigned-byte 32) role))
                (setq score (dec-nm-role-score role))
                (when (> score old) (setq x (dec-nm-free-name (dec-nm-role-text role))))))
            (if (/= x 0) (setf (dm-name m) x (dm-score m) score) (dec-nm-take (dm-name m)))))
        (when own (setq n (+ n (if (= *dec-nm-two* 1) 2 1)))))
      (setq m (dm-next m))
      (incf k)))
  nil)

(defun dec-names-program ()
  "DM-NAME and DF-NAME of the program, each with its score. What DEC-NAMES-NOTE noted is used up"
  ;; the fields first: a struct at a time
  (loop for ty of-type (unsigned-byte 32) from 1 to (dt-count)
        do (when (dec-nm-record-p ty)
             (dec-nm-reset)
             (setf (aref *dec-nm-of* 0) 0)
             (when (> *dec-nm-nweights* 0)
               (dec-nm-build-struct ty 0)
               (dec-nm-infer 0)
               (setf (aref *dec-nm-of* 0) (if (= (nn-count) 0) 0 1)))
             (dec-nm-write-struct ty)))
  (when (> *dec-nm-nweights* 0)
    (dotimes (i 131072) (setf (aref *dec-nm-func-names* i) 0))
    (loop for f of-type (unsigned-byte 32) from 1 to (df-count)
          do (when (/= (df-name f) 0) (dec-nm-func-name-taken-p (df-name f))))
    (let ((lo 1))
      (declare (type (unsigned-byte 32) lo))
      (loop
        (when (> lo (df-count)) (return))
        (dec-nm-reset)
        (dec-nm-build-funcs lo (min (df-count) (+ lo (1- +dec-nm-window+))) 0)
        (dec-nm-infer 0)
        (dec-nm-write-funcs)
        (setq lo (+ lo +dec-nm-window+)))))
  (loop for m of-type (unsigned-byte 32) from 0 to (dm-count) do (setf (aref *dec-nm-field-bits* m) 0))
  (loop for f of-type (unsigned-byte 32) from 0 to (df-count) do (setf (aref *dec-nm-func-bits* f) 0))
  nil)

;;; ---- the file of weights -----------------------------------------------------------------------------------------

;; Bytes, the low one of a number first:
;;   4  "XDNW"   1  the version, 1   1  modifiers, 0 or 1   2  the temperature, of 256   2  the threshold, of 1000
;;   2  labels     4  weights
;;   the labels:   each its letters a-z and a 0
;;   the weights:  each its cell's place (3) and the cell (2): the key's high byte above the signed weight of 1/16
;; The program that reads the file puts it in *DEC-NM-FILE*.
(defconstant +dec-nm-file-cap+ 1572864)
(defconstant +dec-nm-file-version+ 1)
(declaim (type (simple-array (unsigned-byte 8) (1572864)) *dec-nm-file*))
(defparameter *dec-nm-file* (make-array 1572864 :element-type '(unsigned-byte 8) :initial-element 0))

(defun dec-nm-file-number (at n)
  "the N bytes at AT"
  (declare (type (unsigned-byte 32) at n))
  (let ((x 0))
    (declare (type (unsigned-byte 32) x))
    (dotimes (k n x) (setq x (logior x (wrap 32 (ash (aref *dec-nm-file* (+ at k)) (* 8 k))))))))

(defun dec-names-load (n)
  "the weights and the labels are those of the N bytes of *DEC-NM-FILE* -> T; NIL: they are no such file, and there
   are none"
  (declare (type (unsigned-byte 32) n))
  (dec-nm-no-weights)
  (dec-nm-no-labels)
  (setq *dec-nm-two* 0 *dec-nm-temperature* 256 *dec-nm-threshold* 400)
  (when (or (< n 16) (> n +dec-nm-file-cap+) (/= (dec-nm-file-number 0 4) #x574E4458)
            (/= (aref *dec-nm-file* 4) +dec-nm-file-version+) (> (aref *dec-nm-file* 5) 1)
            (= (dec-nm-file-number 6 2) 0))
    (return-from dec-names-load nil))
  (let ((labels (dec-nm-file-number 10 2)) (weights (dec-nm-file-number 12 4)) (at 16) (good t))
    (declare (type (unsigned-byte 32) labels weights at))
    (when (or (>= labels +dec-nm-labels+) (> weights +dec-nm-cells+)) (return-from dec-names-load nil))
    (dotimes (i labels)
      ;; a token is added from the text's end, where the bytes put last are
      (let ((from *dec-text-top*) (h 2166136261))
        (declare (type (unsigned-byte 32) from h))
        (loop
          (when (or (>= at n) (= (aref *dec-nm-file* at) 0)) (return))
          (let ((c (aref *dec-nm-file* at)))
            (declare (type (unsigned-byte 8) c))
            (unless (<= 97 c 122) (setq good nil))
            (dec-text-put c)
            (setq h (wrap 32 (* (logxor h c) 16777619)) at (1+ at))))
        (when (or (>= at n) (= from *dec-text-top*)) (setq good nil))
        (setq at (1+ at))
        (when good (when (= (dec-nm-label-add (if (= h 0) 1 h) from *dec-text-top*) 0) (setq good nil)))
        (setq *dec-text-top* from)
        (unless good (return))))
    (when (or (not good) (> at n) (/= (- n at) (* 5 weights)))
      (dec-nm-no-labels)
      (return-from dec-names-load nil))
    (dotimes (i weights)
      (let ((slot (dec-nm-file-number at 3)))
        (declare (type (unsigned-byte 32) slot))
        (when (< slot +dec-nm-cells+) (setf (aref *dec-nm-weights* slot) (dec-nm-file-number (+ at 3) 2)))
        (setq at (+ at 5))))
    (setq *dec-nm-nweights* weights *dec-nm-two* (aref *dec-nm-file* 5)
          *dec-nm-temperature* (dec-nm-file-number 6 2) *dec-nm-threshold* (dec-nm-file-number 8 2)))
  t)
