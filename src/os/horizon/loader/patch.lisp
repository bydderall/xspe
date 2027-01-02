;;;; patch.lisp - Horizon ExeFS code patcher bindings and multi-mod root table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The format-generic IPS, IPS32 and PCHTXT readers live in src/lib/patch.lisp.
;;;; Horizon binds them to its wide module space and a 0x100-byte NSO header:
;;;; PATCH-WRITE8 writes through ww8, and IPS-APPLY / PCHTXT-APPLY pass
;;;; +PATCH-HEADER+ as the header skip.

(in-package :os.horizon)

(defconstant +patch-header+ #x100)
(defconstant +max-mod-dirs+ 4096)
(defconstant +mod-path-max+ 512)
(defconstant +mod-arena-bytes+ 524288)

;; Packed variable-length path arena (up to 4,096 active mod roots / 512 KiB packed bytes, zero wasted padding).
(declaim (type (simple-array u8 (524288)) *mod-dirs*)
         (type (simple-array u32 (4096)) *mod-dir-offs* *mod-dir-lens*)
         (type u32 *mod-dir-count* *mod-dir-used*))
(defvar *mod-dirs* (make-array 524288 :element-type 'u8 :initial-element 0))
(defvar *mod-dir-offs* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *mod-dir-lens* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *mod-dir-count* 0)
(defparameter *mod-dir-used* 0)

;; Scratch module build-ID buffer (avoids runtime allocation)
(declaim (type (simple-array u8 (32)) *patch-mod-bid*))
(defvar *patch-mod-bid* (make-array 32 :element-type 'u8 :initial-element 0))

;; Horizon's read/write hooks: patch bytes go to the wide module space.
(defun lib:patch-read8 (addr)
  "read byte from Horizon's wide module space at ADDR"
  (declare (type u64 addr))
  (wr8 addr))

(defun lib:patch-write8 (addr val)
  "write byte VAL to Horizon's wide module space at ADDR"
  (declare (type u64 addr) (type u8 val))
  (ww8 addr val)
  nil)

(defun ips-apply (patch patch-size base size)
  "validate then apply IPS/IPS32 staged at PATCH (PATCH-SIZE bytes) to NSO module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 patch patch-size) (type u64 base size))
  (patch-ips-apply patch patch-size base size +patch-header+))

(defun pchtxt-apply (text text-size base size)
  "validate then apply PCHTXT staged at TEXT (TEXT-SIZE bytes) to NSO module BASE (SIZE bytes) -> 0 or -1"
  (declare (type u32 text text-size) (type u64 base size))
  (patch-pchtxt-apply text text-size base size +patch-header+))

(defun patch-ips-named-p (name len bid)
  "1 when .ips filename NAME (LEN bytes) matches 32-byte build ID BID (case-insensitive, trailing zeros optional)"
  (declare (type u32 name len) (type (simple-array u8 (32)) bid))
  (let ((stem (if (> len 4) (- len 4) 0)))
    (declare (type u32 stem))
    (if (or (= stem 0) (> stem 64))
        0
        (progn
          (dotimes (i 64)
            (let* ((b (aref bid (ash i -1)))
                   (want (if (= (logand i 1) 1) (logand b #xF) (ash b -4)))
                   (got (if (< i stem) (patch-hex-val (mem-read 8 (+ name i))) 0)))
              (declare (type u8 b) (type (signed-byte 32) want got))
              (when (/= got want)
                (return-from patch-ips-named-p 0))))
          1))))

(defun patch-load-mod-bid (m out)
  "copy module M's 32-byte build ID from *MOD-BUILD-ID-0..3* into OUT"
  (declare (type u32 m) (type (simple-array u8 (32)) out))
  (let ((w0 (aref *mod-build-id-0* m)) (w1 (aref *mod-build-id-1* m))
        (w2 (aref *mod-build-id-2* m)) (w3 (aref *mod-build-id-3* m)))
    (declare (type u64 w0 w1 w2 w3))
    (dotimes (k 8)
      (setf (aref out k) (ldb (byte 8 (* 8 k)) w0)
            (aref out (+ 8 k)) (ldb (byte 8 (* 8 k)) w1)
            (aref out (+ 16 k)) (ldb (byte 8 (* 8 k)) w2)
            (aref out (+ 24 k)) (ldb (byte 8 (* 8 k)) w3))))
  nil)

(defun mod-apply-patches (m)
  "scan <mod>/exefs/*.ips and *.pchtxt across all active mods in order and apply matches to module M -> count"
  (declare (type u32 m))
  (when (= *mod-dir-count* 0) (return-from mod-apply-patches 0))
  (patch-load-mod-bid m *patch-mod-bid*)
  (let ((base (aref *mod-base* m)) (size (aref *mod-size* m)) (applied 0))
    (declare (type u64 base size) (type u32 applied))
    (dotimes (mi *mod-dir-count*)
      (let* ((top *stage-top*)
             (mbase (aref *mod-dir-offs* mi))
             (mlen (aref *mod-dir-lens* mi)))
        (declare (type u32 top mbase mlen))
        (loop while (and (> mlen 1) (patch-sep-p (aref *mod-dirs* (+ mbase (1- mlen)))))
              do (setq mlen (1- mlen)))
        (when (> mlen 0)
          (let* ((sep (if (patch-sep-p (aref *mod-dirs* (+ mbase (1- mlen)))) 0 1))
                 (dlen (+ mlen sep 5))
                 (dir (stage-alloc dlen))
                 (ent (stage-alloc 256)))
            (declare (type u32 sep dlen dir ent))
            (when (and (/= dir 0) (/= ent 0))
              (dotimes (i mlen) (mem-write 8 (+ dir i) (aref *mod-dirs* (+ mbase i))))
              (when (= sep 1) (mem-write 8 (+ dir mlen) 47))
              (put-literal (+ dir mlen sep) "exefs")
              (let ((idx 0))
                (declare (type u32 idx))
                (loop
                  (let ((e (host-file-dirent dir dlen idx ent 256)))
                    (declare (type (signed-byte 32) e))
                    (when (< e 0) (return))
                    (let ((is-dir (if (/= (logand e #x10000) 0) 1 0))
                          (elen (logand (wrap 32 e) #xFFFF)))
                      (declare (type u32 is-dir elen))
                      (when (and (= is-dir 0) (> elen 0) (/= (mem-read 8 ent) 46))
                        (let ((is-ips (and (patch-ends-with-ips-p ent elen)
                                           (= (patch-ips-named-p ent elen *patch-mod-bid*) 1)))
                              (is-pch (patch-ends-with-pchtxt-p ent elen)))
                          (when (or is-ips is-pch)
                            (let* ((top2 *stage-top*)
                                   (plen (+ dlen 1 elen))
                                   (fp (stage-alloc plen)))
                              (declare (type u32 top2 plen fp))
                              (when (/= fp 0)
                                (guest-move fp dir dlen)
                                (mem-write 8 (+ fp dlen) 47)
                                (guest-move (+ fp dlen 1) ent elen)
                                (let ((f (patch-stage-file fp plen)))
                                  (declare (type u32 f))
                                  (when (/= f 0)
                                    (if is-ips
                                        (progn
                                          (setf (aref *mod-text-hashed* m) 0)
                                          (when (= (ips-apply f *patch-staged-size* base size) 0)
                                            (setq applied (1+ applied))))
                                        (when (and (= (pchtxt-build-id f *patch-staged-size* *patch-file-bid*) 1)
                                                   (= (patch-bid-eq-p *patch-file-bid* *patch-mod-bid*) 1))
                                          (setf (aref *mod-text-hashed* m) 0)
                                          (when (= (pchtxt-apply f *patch-staged-size* base size) 0)
                                            (setq applied (1+ applied))))))))
                              (setq *stage-top* top2)))))))
                  (setq idx (1+ idx)))))))
        (setq *stage-top* top)))
    applied))
