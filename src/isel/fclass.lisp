;;;; fclass.lisp - a float's class (NaN, signalling NaN, infinity, zero) and a NaN made quiet as tests and ors of its bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Core's class predicates (src/core/float.lisp: FNAN-P, FSNAN-P, FINF-P, FZERO-P) and FQUIET read the fields of
;;;; an IEEE 754 binary32 or binary64 encoding (3.4): the biased exponent all ones with a fraction not 0 is a NaN,
;;;; its fraction's top bit 0 a signalling one (6.2.1), with the fraction 0 an infinity; exponent and fraction both
;;;; 0 a zero; FQUIET sets the fraction's top bit. With M the magnitude (the bits below the sign, LOGAND with
;;;; #x7FFFFFFF or #x7FFF...F) and I the infinity's M, each is an integer test: a NaN is M > I, a signalling NaN
;;;; I < M < I + the quiet bit (an AND as tile.lisp's IF-FORMS writes it), an infinity M = I, a zero M = 0, and
;;;; FQUIET an or of the quiet bit. A guest's NaN rules (A64's FPProcessNaNs, src/isa/a64/fp.lisp) read the
;;;; class so; a host with no float class test (x86-64 has none: UCOMISS's parity flag tells an unordered pair,
;;;; not which operand, nor a signalling NaN) covers them with its integer tiles, a lane's with its lane compares.
;;;; A predicate is rewritten where a choice reads it, (if P A B), as those rules read it. Each DEFREWRITE is an
;;;; identity of the core vocabulary for every operand: tests/isel/egraph.lisp proves it as an axiom (72-bit
;;;; operands: the predicates and the or read the format's bits alone, as the tests do).

(in-package :isel)

;; binary32
(defrewrite fnan-p-32-is-magnitude-above-inf (x a b)
  (if (fnan-p :f32 x) a b)
  (if (> (logand x #x7FFFFFFF) #x7F800000) a b))

(defrewrite fsnan-p-32-is-magnitude-below-quiet (x a b)
  (if (fsnan-p :f32 x) a b)
  (if (if (> (logand x #x7FFFFFFF) #x7F800000) (< (logand x #x7FFFFFFF) #x7FC00000) nil) a b))

(defrewrite finf-p-32-is-magnitude-inf (x a b)
  (if (finf-p :f32 x) a b)
  (if (= (logand x #x7FFFFFFF) #x7F800000) a b))

(defrewrite fzero-p-32-is-magnitude-zero (x a b)
  (if (fzero-p :f32 x) a b)
  (if (= (logand x #x7FFFFFFF) 0) a b))

(defrewrite fquiet-32-is-quiet-bit (x)
  (fquiet :f32 x)
  (logior x #x00400000))

;; binary64
(defrewrite fnan-p-64-is-magnitude-above-inf (x a b)
  (if (fnan-p :f64 x) a b)
  (if (> (logand x #x7FFFFFFFFFFFFFFF) #x7FF0000000000000) a b))

(defrewrite fsnan-p-64-is-magnitude-below-quiet (x a b)
  (if (fsnan-p :f64 x) a b)
  (if (if (> (logand x #x7FFFFFFFFFFFFFFF) #x7FF0000000000000) (< (logand x #x7FFFFFFFFFFFFFFF) #x7FF8000000000000) nil) a b))

(defrewrite finf-p-64-is-magnitude-inf (x a b)
  (if (finf-p :f64 x) a b)
  (if (= (logand x #x7FFFFFFFFFFFFFFF) #x7FF0000000000000) a b))

(defrewrite fzero-p-64-is-magnitude-zero (x a b)
  (if (fzero-p :f64 x) a b)
  (if (= (logand x #x7FFFFFFFFFFFFFFF) 0) a b))

(defrewrite fquiet-64-is-quiet-bit (x)
  (fquiet :f64 x)
  (logior x #x0008000000000000))

;; IEEE 754-2019's minimum and maximum (core's FMIN, FMAX: src/core/float.lisp's IEEE-MINMAX) are the default
;; NaN (sign 0, the quiet bit alone) where an operand is a NaN, else the operand their order takes, -0 below
;; +0: as compares and choices, which a host with an ordered compare and no NaN-propagating minimum covers
;; (x86's MINSS gives its second operand for a NaN or two zeros). Two operands that compare equal are one
;; value but for two zeros of different signs: the maximum's +0 is the and of their bits, the minimum's -0
;; the or. For operands of the format's width (:widths): a wider one's bits past it would stay in the or.
(defrewrite fmax-32-is-compare-select (a b)
  (fmax :f32 a b)
  (if (fnan-p :f32 a)
      #x7FC00000
      (if (fnan-p :f32 b)
          #x7FC00000
          (if (flt :f32 a b) b (if (flt :f32 b a) a (logand a b)))))
  :widths ((a 32) (b 32)))

(defrewrite fmin-32-is-compare-select (a b)
  (fmin :f32 a b)
  (if (fnan-p :f32 a)
      #x7FC00000
      (if (fnan-p :f32 b)
          #x7FC00000
          (if (flt :f32 a b) a (if (flt :f32 b a) b (logior a b)))))
  :widths ((a 32) (b 32)))

(defrewrite fmax-64-is-compare-select (a b)
  (fmax :f64 a b)
  (if (fnan-p :f64 a)
      #x7FF8000000000000
      (if (fnan-p :f64 b)
          #x7FF8000000000000
          (if (flt :f64 a b) b (if (flt :f64 b a) a (logand a b)))))
  :widths ((a 64) (b 64)))

(defrewrite fmin-64-is-compare-select (a b)
  (fmin :f64 a b)
  (if (fnan-p :f64 a)
      #x7FF8000000000000
      (if (fnan-p :f64 b)
          #x7FF8000000000000
          (if (flt :f64 a b) a (if (flt :f64 b a) b (logior a b)))))
  :widths ((a 64) (b 64)))
