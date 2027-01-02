;;;; target.lisp - the targets: what the C standard leaves to an implementation (util.c's struct cc_target)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; *TARGETS* is generated into gen/targets.lisp by tools/xcc/targets.cmake from src/core/abi.lisp,
;;;; src/isa/*/abi.lisp, src/isa/*/(defisa ...), src/isa/*/cpuhost.cmake and src/isa/*/cabi.cmake
;;;; (same entries and order as gen/targets.h for the C xcc). A target is its index here.

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun target-index-by-name (name)
    (or (position name *targets* :key #'first :test #'string=) 0)))

(defconstant +ntargets+ #.(length *targets*))
(defconstant +host-target+
  (let ((nm (build-setting "xcc-host-target-name")))
    (if (and nm (> (length nm) 0))
        (or (position nm *targets* :key #'first :test #'string=)
            (error "xcc-host-target-name: unknown target ~S" nm))
        (cap "host-target" 0)))
  "the host's default target index in *TARGETS*, derived by tools/xcc/targets.cmake from src/isa/*/cpuhost.cmake")
(defconstant +tg-x86-64+ #.(target-index-by-name "x86_64-sysv"))
(defconstant +tg-x86-64-win64+ #.(target-index-by-name "x86_64-win64"))
(defconstant +tg-x86-64-darwin+ #.(target-index-by-name "x86_64-darwin"))
(defconstant +tg-aarch64+ #.(target-index-by-name "aarch64-aapcs"))
(defconstant +tg-aarch64-win64+ #.(target-index-by-name "aarch64-win64"))
(defconstant +tg-arm+ #.(target-index-by-name "arm-aapcs"))
(defconstant +tg-aarch64-darwin+ #.(target-index-by-name "aarch64-darwin"))
(defconstant +tg-i386+ #.(target-index-by-name "i386-sysv"))

(defun tg-aarch64-p (tg)
  "1-bit predicate: T when TG is an AArch64 target (AAPCS64, Win64 or Darwin)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-aarch64+) (= tg +tg-aarch64-win64+) (= tg +tg-aarch64-darwin+)))

(defun tg-darwin-p (tg)
  "T when TG is a macOS/Darwin Mach-O target (x86_64-darwin or aarch64-darwin)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-x86-64-darwin+) (= tg +tg-aarch64-darwin+)))

(defun tg-win-p (tg)
  "Windows ABIs declare _WIN32 in the target's own predefined macros."
  (declare (type (unsigned-byte 32) tg))
  #.(cons 'or (loop for e in *targets* for i from 0
                    when (member "_WIN32" (nth 11 e) :test #'equal) collect (list '= 'tg i))))

(defun tg-varying-in-memory-p (tg)
  "T where a host function looks for its variable arguments in the caller's frame, so that a call says where they start:
   Apple's AArch64 [APPLE-ARM64-ABI], and 64-bit PowerPC, whose caller leaves them (and the named ones) a place there"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-aarch64-darwin+)
      #.(cons 'or (loop for e in *targets* for i from 0
                        when (member "__powerpc64__" (nth 11 e) :test #'equal) collect (list '= 'tg i)))))

(defun tg-aapcs-p (tg)
  "T when TG uses ARM AAPCS/AAPCS64 bit-field alignment (aarch64-aapcs, arm-aapcs)"
  (declare (type (unsigned-byte 32) tg))
  (or (= tg +tg-aarch64+) (= tg +tg-arm+)))

(defvar *wchar-bytes* 0 "the bytes of wchar_t where the system says them (src/os/<os>/cc.lisp), 0: the target's")
(declaim (type (unsigned-byte 32) *wchar-bytes*))

(defun tg-size-wchar (tg)
  "bytes of wchar_t (2 on Windows, 4 elsewhere, or as the system says)"
  (declare (type (unsigned-byte 32) tg))
  (cond ((/= *wchar-bytes* 0) *wchar-bytes*) ((tg-win-p tg) 2) (t 4)))

(defun tg-wchar-unsigned-p (tg)
  "T when wchar_t is unsigned (Windows unsigned short, ARM/AArch64 AAPCS Linux unsigned int, a system's own)"
  (declare (type (unsigned-byte 32) tg))
  (or (/= *wchar-bytes* 0) (= tg +tg-x86-64-win64+) (= tg +tg-aarch64+) (= tg +tg-arm+)))

(macrolet ((field (fn k doc)
             (let ((tab (intern (format nil "*~A-TAB*" fn) :xcc)))
               `(progn
                  (defparameter ,tab
                    (make-array +ntargets+ :element-type '(unsigned-byte 8)
                                :initial-contents ',(loop for e in *targets* collect (nth k e))))
                  (declaim (type (simple-array (unsigned-byte 8) (,+ntargets+)) ,tab))
                  (defun ,fn (tg)
                    ,doc
                    (declare (type (unsigned-byte 32) tg))
                    (if (< tg +ntargets+) (aref ,tab tg) 0))))))
  (field tg-size-short 1 "bytes of short")
  (field tg-size-int 2 "bytes of int")
  (field tg-size-long 3 "bytes of long")
  (field tg-size-llong 4 "bytes of long long")
  (field tg-size-ptr 5 "bytes of a pointer")
  (field tg-size-ldouble 6 "bytes of long double")
  (field tg-max-align 7 "the greatest alignment: each type's is its size, up to this")
  (field tg-char-signed 8 "1: plain char is signed")
  (field tg-big-endian 9 "1: big-endian")
  (field tg-x86 10 "an x86 target's width, 64 or 32; 0 for another")
  (field tg-elf 13 "1: Unix/ELF target")
  (field tg-char-bits 14 "bits of a char (CHAR_BIT)")
  (field tg-unwind 15 "how the ABI unwinds: 0 not said, 1 tables, 2 a flag"))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tg-name-blob*
    (let ((bytes nil) (offs nil) (lens nil) (pos 0))
      (dolist (e *targets*)
        (let ((s (first e)))
          (push pos offs)
          (push (length s) lens)
          (loop for c across s do (push (char-code c) bytes))
          (incf pos (length s))))
      (list (nreverse bytes) (nreverse offs) (nreverse lens)))))

(defconstant +tg-name-bytes-len+ #.(length (first *tg-name-blob*)))
(defparameter *tg-name-bytes*
  (make-array +tg-name-bytes-len+ :element-type '(unsigned-byte 8)
              :initial-contents '#.(first *tg-name-blob*)))
(defparameter *tg-name-off*
  (make-array +ntargets+ :element-type '(unsigned-byte 32)
              :initial-contents '#.(second *tg-name-blob*)))
(defparameter *tg-name-len*
  (make-array +ntargets+ :element-type '(unsigned-byte 8)
              :initial-contents '#.(third *tg-name-blob*)))
(declaim (type (simple-array (unsigned-byte 8) (#.+tg-name-bytes-len+)) *tg-name-bytes*)
         (type (simple-array (unsigned-byte 32) (#.+ntargets+)) *tg-name-off*)
         (type (simple-array (unsigned-byte 8) (#.+ntargets+)) *tg-name-len*))

(defmacro tg-name-to (tg emit)
  "the target's name, a byte at a time, each by (EMIT byte)"
  `(when (< ,tg +ntargets+)
     (let ((o (aref *tg-name-off* ,tg)) (l (aref *tg-name-len* ,tg)))
       (declare (type (unsigned-byte 32) o l))
       (dotimes (i l) (,emit (aref *tg-name-bytes* (+ o i)))))))

(defun scr-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg scr-byte))
(defun out-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg out-byte))
(defun msg-target-name (tg) (declare (type (unsigned-byte 32) tg)) (tg-name-to tg msg-byte))

(defun target-find-scr (off len)
  "the target named by the scratch's LEN bytes at OFF, or #xFFFFFFFF"
  (declare (type (unsigned-byte 32) off len))
  (dotimes (i +ntargets+)
    (when (= len (aref *tg-name-len* i))
      (let ((o (aref *tg-name-off* i)) (eq 1))
        (declare (type (unsigned-byte 32) o eq))
        (dotimes (j len)
          (when (/= (tx scr (+ off j)) (aref *tg-name-bytes* (+ o j)))
            (setq eq 0)
            (return)))
        (when (= eq 1) (return-from target-find-scr i)))))
  #xFFFFFFFF)

(defvar *plain-char* 0 "the sign of the unit's plain char: 0 the target's, 1 signed (-fsigned-char), 2 unsigned")
(declaim (type (unsigned-byte 32) *plain-char*))

(defun tg-plain-char-signed (tg)
  "1: plain char is signed, by the unit's option, else by the target TG"
  (declare (type (unsigned-byte 32) tg))
  (case *plain-char* (0 (if (= (tg-char-signed tg) 0) 0 1)) (1 1) (t 0)))
