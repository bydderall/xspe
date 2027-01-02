;;;; image.lisp - the program that is read back: its segments in memory, their bytes and what each may do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The bytes are in one array (*DEC-BYTES*), where the program that reads the file puts them; a segment gives the
;;;; address of a range of them. An address in none of them reads as nothing: DEC-IMAGE-READ's second value is 0.

(in-package :core.dec)

(defconstant +dec-seg-exec+ 1)
(defconstant +dec-seg-write+ 2)
(defconstant +dec-seg-zero+ 4)     ; no bytes in the file: reads as 0
(defconstant +dec-image-cap+ 268435456)

(define-soa (dec-segment :conc-name dg-) 4095
  (addr (unsigned-byte 64)) (size (unsigned-byte 64)) (at (unsigned-byte 32)) (flags (unsigned-byte 8))
  (name (unsigned-byte 32)))

(declaim (type (simple-array (unsigned-byte 8) (268435456)) *dec-bytes*) (type (unsigned-byte 8) *dec-big-endian* *dec-address-bits*)
         (type (unsigned-byte 32) *dec-bytes-end*))
(defparameter *dec-bytes* (make-array 268435456 :element-type '(unsigned-byte 8) :initial-element 0) "the segments' bytes")
(defparameter *dec-bytes-end* 0 "how many there are")
(defparameter *dec-big-endian* 0 "1: the program's words have their high byte first")
(defparameter *dec-address-bits* 64 "the bits of an address that the machine uses")

(defun dec-image-add (addr size at flags name)
  "the SIZE bytes at AT of *DEC-BYTES* are at ADDR -> the segment, 0: no room"
  (declare (type (unsigned-byte 64) addr size) (type (unsigned-byte 32) at name) (type (unsigned-byte 8) flags))
  (when (and (not (logtest flags +dec-seg-zero+))
             (or (> at +dec-image-cap+) (> size (- +dec-image-cap+ at))))
    (return-from dec-image-add 0))
  (let ((g (dg-alloc)))
    (declare (type (unsigned-byte 32) g))
    (when (/= g 0)
      (setf (dg-addr g) addr (dg-size g) size (dg-at g) at (dg-flags g) flags (dg-name g) name))
    g))

(declaim (type (unsigned-byte 32) *dec-segment-last*))
(defparameter *dec-segment-last* 0 "the segment of the address asked for last: the next one is often there")

(defun dec-segment-of (addr)
  "the segment that has ADDR, 0: none"
  (declare (type (unsigned-byte 64) addr))
  (let ((r *dec-segment-last*))
    (declare (type (unsigned-byte 32) r))
    (when (and (/= r 0) (<= r (dg-count)) (>= addr (dg-addr r)) (< (- addr (dg-addr r)) (dg-size r))) (return-from dec-segment-of r))
    (setq r 0)
    (loop for g of-type (unsigned-byte 32) from 1 to (dg-count)
          do (when (and (>= addr (dg-addr g)) (< (- addr (dg-addr g)) (dg-size g))) (setq r g *dec-segment-last* g) (return)))
    r))

(defun dec-image-has-p (addr n)
  "are the N bytes at ADDR in one segment?"
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) n))
  (let ((g (dec-segment-of addr)))
    (declare (type (unsigned-byte 32) g))
    (and (/= g 0) (<= n (- (dg-size g) (- addr (dg-addr g)))))))

(defun dec-image-byte (addr)
  "the byte at ADDR, 0 where there is none"
  (declare (type (unsigned-byte 64) addr))
  (let ((g (dec-segment-of addr)))
    (declare (type (unsigned-byte 32) g))
    (if (or (= g 0) (logtest (dg-flags g) +dec-seg-zero+))
        0
        (aref *dec-bytes* (+ (dg-at g) (- addr (dg-addr g)))))))

(defun dec-image-read (width addr)
  "WIDTH (8, 16, 32, 64) bits at ADDR in the program's byte order; 0 where there are none (DEC-IMAGE-HAS-P tells)"
  (declare (type (unsigned-byte 8) width) (type (unsigned-byte 64) addr))
  (let ((x 0) (n (ash width -3)))
    (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) n))
    (when (dec-image-has-p addr n)
      (dotimes (k n)
        (let ((b (dec-image-byte (+ addr (if (= *dec-big-endian* 1) k (- n 1 k))))))
          (declare (type (unsigned-byte 8) b))
          (setq x (logior (wrap 64 (ash x 8)) b)))))
    x))

(defun dec-code-p (addr)
  "is ADDR in a segment of code?"
  (declare (type (unsigned-byte 64) addr))
  (let ((g (dec-segment-of addr)))
    (declare (type (unsigned-byte 32) g))
    (and (/= g 0) (logtest (dg-flags g) +dec-seg-exec+))))

(defun dec-constant-p (addr)
  "is ADDR in a segment that nothing writes?"
  (declare (type (unsigned-byte 64) addr))
  (let ((g (dec-segment-of addr)))
    (declare (type (unsigned-byte 32) g))
    (and (/= g 0) (not (logtest (dg-flags g) +dec-seg-write+)))))
