;;;; sm89-enc64.lisp - Static-subset u64-pair runtime encoders for the selected 128-bit SASS model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Generates (sm89-enc-lo/<NAME> fields...) -> u64 (bits 0..63) and
;;;; (sm89-enc-hi/<NAME> fields...) -> u64 (bits 64..127) plus SM89-SET-CTRL-HI
;;;; for ctil --emit static runtime compatibility (no 128-bit integers).

(in-package :isa.nvsass)

(defun sm89-set-ctrl-hi (hi stall yield wr-bar rd-bar wait-mask reuse)
  "Return high 64 bits of SM89 word with scheduling control bits 105..125 (hi 41..61) set."
  (declare (type u64 hi) (type u32 stall yield wr-bar rd-bar wait-mask reuse))
  (the u64
       (logior (logand hi #xC00001FFFFFFFFFF)
               (ash (the u64 (logand stall #xF)) 41)
               (ash (the u64 (logand yield 1)) 45)
               (ash (the u64 (logand wr-bar 7)) 46)
               (ash (the u64 (logand rd-bar 7)) 49)
               (ash (the u64 (logand wait-mask #x3F)) 52)
               (ash (the u64 (logand reuse #xF)) 58))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %sm89-enc64-name (prefix name)
    (intern (concatenate 'string prefix (symbol-name name)) :isa.nvsass)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %sm89-enc64-place (match mask fields)
    "Where this build's encoding MATCH/MASK with FIELDS goes: (values base segments widened), the segments runs
(name value-bit width word-bit). SM89's own places, or another SM's where the build's model is one (retarget.lisp);
NIL when that SM does not have the instruction."
    (let ((arch (and (fboundp 'nvsass-retarget) (nvsass-sidl-arch))))
      (if (and arch (not (eq arch :sm89)))
          (nvsass-retarget match mask fields arch)
          (values match (mapcar (lambda (f) (list (first f) 0 (third f) (second f))) fields) nil)))))

(defmacro define-sm89-encoders-64 ()
  `(progn
     ,@(loop for e in (sm89-encodings)
             for name = (first e)
             for encoding = (second e)
             for form = (fourth e)
             for fn-lo = (%sm89-enc64-name "SM89-ENC-LO/" name)
             for fn-hi = (%sm89-enc64-name "SM89-ENC-HI/" name)
             append
             (multiple-value-bind (mask match fields excludes) (core::parse-encoding encoding 128)
               (declare (ignore excludes))
               ;; a uniform ALU form sets bit 91
               (when (or (assoc 'ub fields) (assoc 'uc fields)
                         (and (eql form 1)
                              (char= (char (symbol-name name) 0) #\U)
                              (not (member name '(umov-ir umov-ur)))))
                 (setq match (logior match (ash 1 91)) mask (logior mask (ash 1 91))))
               (multiple-value-bind (base segments widened) (%sm89-enc64-place match mask fields)
                 (when base
                   (let* ((params (mapcar #'first fields))
                          (decls `((declare ,@(mapcar (lambda (f)
                                                        `(type ,(if (> (third f) 32) 'u64 'u32) ,(first f)))
                                                      fields)
                                            (ignorable ,@params))))
                          (wide (loop for (n from to table-name) in widened
                                      collect `(,n (the ,(if (> to 32) 'u64 'u32)
                                                        ,(nvsass-widen n from to table-name)))))
                          (lo-terms nil)
                          (hi-terms nil))
                     (loop for (n from width pos) in segments
                           do (let ((v (if (= from 0) `(the u64 ,n) `(ash (the u64 ,n) ,(- from)))))
                                (when (< pos 64)
                                  (push `(ash (the u64 (logand ,v ,(1- (ash 1 (min width (- 64 pos)))))) ,pos)
                                        lo-terms))
                                (cond ((>= pos 64)
                                       (push `(ash (the u64 (logand ,v ,(1- (ash 1 width)))) ,(- pos 64)) hi-terms))
                                      ((> (+ pos width) 64)
                                       (push `(logand (ash ,v ,(- pos 64)) ,(1- (ash 1 (- (+ pos width) 64))))
                                             hi-terms)))))
                     (flet ((body (const terms)
                              (let ((x `(the u64 (logior ,const ,@(reverse terms)))))
                                (if wide `(let ,wide ,x) x))))
                       `((defun ,fn-lo ,params ,@decls ,(body (logand base #xFFFFFFFFFFFFFFFF) lo-terms))
                         (defun ,fn-hi ,params ,@decls ,(body (logand (ash base -64) #xFFFFFFFFFFFFFFFF) hi-terms))
                         (export '(,fn-lo ,fn-hi) :isa.nvsass))))))))))

(define-sm89-encoders-64)
