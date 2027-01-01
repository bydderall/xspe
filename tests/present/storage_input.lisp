;;;; Reuse completed compute bytes without rewriting an in-flight table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :present)

(defstruct si-walk (count 1) (addr (vector #x2004)) (bytes (vector 16))
  (slot (vector 0)) (table (vector 0)) (tn 1))
(defparameter *si-copies* 0)
(defparameter *si-bind* 0)
(defparameter *si-match* 1)
(setf (symbol-function 'host-vkp-upload-matches-guest)
      (lambda (ea at n) (declare (ignore n)) (if (= (- ea #x2000) (- at #x140)) *si-match* 0)))
(setf (symbol-function 'present-gcn-data-bytes) (lambda () 4096))
(setf (symbol-function 'host-vkp-put-guest)
      (lambda (at ea n swap) (declare (ignore at ea n swap)) (incf *si-copies*)))
(setf (symbol-function 'host-vkp-put32) (lambda (at val) (declare (ignore at val)) nil))
(setf (symbol-function 'host-vkp-bind-gcn) (lambda (at) (setq *si-bind* at)))
(setf (symbol-function 'vk-emit-index-buffer)
      (lambda (a cb buf at ty) (declare (ignore a cb ty)) (when (= buf 123) (setq *si-bind* at))))
(setf (symbol-function 'vk-emit-draw-indexed)
      (lambda (a cb n inst first v i) (declare (ignore a cb n inst first v i)) nil))

(defun si-stage (p vs ps)
  (present-vkgfx-stage-draw-data
   (p 16 8 vs ps si-walk-count si-walk-addr si-walk-bytes si-walk-slot si-walk-table si-walk-tn)))

(let ((p *present*) (c *vkgfx*) (g (make-gfx)) (vs (make-si-walk)) (ps (make-si-walk)))
  (setf (pr-upload p) #x180 (pr-upload-size p) 4096 (pr-upload-chunk p) 4096
        (pr-upload-buffer p) 123 (aref (pr-upload-buffers p) 0) 123
        (aref (pc-cs-buf-off (vgx-pc c)) 0) #x40 (aref (si-walk-addr ps) 0) #x3000)
  (present-completed-buffers c p #x100 1
                             (make-array 32 :element-type 'u64 :initial-element #x2000)
                             (make-array 32 :element-type 'u32 :initial-element 64)
                             (make-array 32 :element-type 'u8 :initial-element 1))
  (format t "first ~D ~D ~D ~D ~D~%" (si-stage p vs ps) *si-bind* *si-copies*
          (aref (si-walk-table vs) 0) (aref (si-walk-table ps) 0))
  (format t "second ~D ~D ~D~%" (si-stage p vs ps) *si-bind* *si-copies*)
  (setf (gfx-ref g index address) #x2000 (gfx-ref g draw first) 3)
  (dolist (ty (list (gfx-code index-type uint16) (gfx-code index-type uint32)))
    (setf (gfx-ref g index type) ty)
    (format t "index ~D ~D~%" (present-completed-indices c g p *present-arena* 1 4 1) *si-bind*))
  (format t "miss ~D ~D" (present-completed-input c p #x203c 8 4) (present-completed-input c p #x2001 4 4))
  (setq *si-match* 0)
  (format t " ~D" (present-completed-input c p #x2000 4 4))
  (setq *si-match* 1)
  (incf (vgx-cs-epoch c))
  (format t " ~D~%" (present-completed-input c p #x2000 4 4)))
