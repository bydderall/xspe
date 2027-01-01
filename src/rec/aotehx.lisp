;;;; aotehx.lisp - the unwind tables of the x86-64 stubs: the frame stub's call and a thunk (aoteh.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Their frames are the x86-64 recompiler's (emitx86.lisp): only its translator has this file.

(in-package :rec)

(defun aot-eh-stubs (at)
  "the FDE of the frame stub's call (.text's AT the stubs' start): above it the pc pushed, the enter stub's room
   and the host's callee-saved registers"
  (declare (type u32 at))
  (let* ((cfa (+ 8 (rec-stack-pad) 32 (* 8 *rec-npush*) 8))
         (fde (eh-fde-begin (+ at *rec-aot-stub-frame*) (- *rec-aot-stub-frame-end* *rec-aot-stub-frame*) 0)))
    (declare (type u32 cfa fde))
    (eh-cfa-rsp cfa)
    (eh-ra-saved)
    (dotimes (i *rec-npush*)
      (let* ((r (aref *rec-push* i))
             ;; the DWARF number of x86 register R [X86PSABI]
             (d (case r
                  (1 2)
                  (2 1)
                  (5 6)
                  (6 4)
                  (7 5)
                  (t r))))
        (declare (type u8 r d))
        (eh-byte (logior #x80 d))
        ;; pushed i-th, below the return address: CFA - 16 - 8i
        (eh-uleb (+ 2 i))))
    (eh-close fde))
  nil)

(defun aot-eh-thunk (at len)
  "the FDE of the thunk of LEN bytes at .text's AT"
  (declare (type u32 at len))
  (let ((fde (eh-fde-begin at len 0)))
    (declare (type u32 fde))
    (eh-ra-saved)
    (eh-advance 0 *rec-aot-thunk-sub*)
    (eh-byte #x0E) (eh-uleb 128)                ; DW_CFA_def_cfa_offset
    (eh-advance *rec-aot-thunk-sub* *rec-aot-thunk-add*)
    (eh-byte #x0E) (eh-uleb 8)
    (eh-close fde))
  nil)

(defun aot-eh-direct-thunk (at len total-bytes)
  "the FDE of a direct host-ABI entry thunk of LEN bytes at .text's AT with stack allocation TOTAL-BYTES"
  (declare (type u32 at len total-bytes))
  (let* ((n (length *rec-saved*))
         (adj (if (= (logand n 1) 0)
                  (+ (logand (+ total-bytes 15) #xFFFFFFF0) 8)
                  (logand (+ total-bytes 15) #xFFFFFFF0)))
         (cfa (+ 8 (* 8 n) adj))
         (fde (eh-fde-begin at len 0)))
    (declare (type u32 n adj cfa fde))
    (eh-ra-saved)
    (eh-advance 0 *rec-aot-thunk-sub*)
    (eh-byte #x0E) (eh-uleb cfa)                ; DW_CFA_def_cfa_offset
    (dotimes (i n)
      (let* ((r (aref *rec-saved* i))
             (d (case r
                  (1 2)
                  (2 1)
                  (5 6)
                  (6 4)
                  (7 5)
                  (t r))))
        (declare (type u8 r d))
        (eh-byte (logior #x80 d))
        (eh-uleb (+ 2 i))))
    (eh-advance *rec-aot-thunk-sub* *rec-aot-thunk-add*)
    (eh-byte #x0E) (eh-uleb 8)
    (eh-close fde))
  nil)

(defun aot-eh-fresh (at len bytes)
  "the FDE of a fresh entry (aot-fresh-entry) of LEN bytes at .text's AT: r255's register pushed, then BYTES of stack"
  (declare (type u32 at len bytes))
  (let* ((fde (eh-fde-begin at len 0)) (r (rec-aot-sp-reg)))
    (declare (type u32 fde) (type u8 r))
    (eh-ra-saved)
    (eh-advance 0 *rec-aot-thunk-sub*)
    (eh-byte #x0E) (eh-uleb (+ 16 bytes))       ; DW_CFA_def_cfa_offset
    (eh-byte (logior #x80 (case r
                            (1 2)
                            (2 1)
                            (5 6)
                            (6 4)
                            (7 5)
                            (t r))))
    (eh-uleb 2)
    (eh-advance *rec-aot-thunk-sub* *rec-aot-thunk-add*)
    (eh-byte #x0E) (eh-uleb 8)
    (eh-close fde))
  nil)
