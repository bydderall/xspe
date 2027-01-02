;;;; soc64.lisp - the T210 bus's 64-bit access (SOC-READ64, SOC-WRITE64): the bytes and the traces of two of 32 bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.soc)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(host-wmem-reserve 39)                                  ; DRAM ends over 4 GiB
(setq *fmt-verbose* 0)                                  ; not each place that holds nothing

(defconstant +all+ #xFFFFFFFF)
(defun w32 (pa v) (soc-write32 pa v +all+))

(defun halves (pa)
  "what two reads of 32 bits make of the 8 bytes at PA"
  (let* ((lo (soc-read32 pa)) (hi (soc-read32 (+ pa 4)))) (logior lo (ash hi 32))))

(defun test-bytes ()
  "aligned and not, over a page's end, at each memory's ends, over them, and two registers"
  (soc-reset)
  (let ((pas '(#x80001000 #x80001004 #x80001FFC #x80000000 #x17FFFFFF8 #x40000000 #x4003FFF8 #x40010004
               #x7C010000 #x7C01FFF8 #x7C010014 #x7000E450)))
    (check "written at once, read by halves"
           (loop for pa in pas for v from #x0123456789ABCDEF by #x1111111100000001
                 unless (progn (soc-write64 pa (wrap 64 v))
                               (and (= (soc-read32 pa) (ldb (byte 32 0) v)) (= (soc-read32 (+ pa 4)) (ldb (byte 32 32) v))))
                   collect pa)
           nil)
    (check "written by halves, read at once"
           (loop for pa in pas for i from 1
                 unless (progn (w32 pa (+ #xF0E0D0C0 i)) (w32 (+ pa 4) (+ #x8090A0B0 i))
                               (= (soc-read64 pa) (logior (+ #xF0E0D0C0 i) (ash (+ #x8090A0B0 i) 32))))
                   collect pa)
           nil))
  (check "over a memory's end: the word inside is written, and both words read as two reads give them"
         (loop for pa in '(#x7FFFFFFC #x17FFFFFFC #x3FFFFFFC #x4003FFFC #x7C00FFFC #x7C01FFFC)
               for word in '(#x80000000 #x17FFFFFFC #x40000000 #x4003FFFC #x7C010000 #x7C01FFFC)
               collect (progn (w32 word 0)
                              (soc-write64 pa #x1122334455667788)
                              (list (soc-read32 word) (= (soc-read64 pa) (halves pa)))))
         '((#x11223344 t) (#x55667788 t) (#x11223344 t) (#x55667788 t) (#x11223344 t) (#x55667788 t)))
  (w32 #x80001020 #xCAFEBABE)
  (check "DRAM, 32 bits: the lanes of a mask, then the whole word"
         (list (progn (soc-write32 #x80001020 #x00001234 #x0000FFFF) (soc-read32 #x80001020))
               (progn (w32 #x80001020 #x0BADF00D) (soc-read32 #x80001020)))
         '(#xCAFE1234 #x0BADF00D)))

(defun test-refused ()
  "what the non-secure world may not reach reads 0, keeps what it has, and is counted once an access"
  (soc-reset)
  (w32 #x70019070 #x80100000)                           ; TZDRAM: MC_SECURITY_CFG0, the base,
  (w32 #x70019074 1)                                    ; and CFG1, 1 MiB
  (dolist (pa '(#x7C010000 #x800FFFF8 #x80100000 #x801FFFF8 #x80200000)) (soc-write64 pa #xAABBCCDDEEFF0011))
  (setq *soc-ns* 1)
  (check "non-secure reads: TZRAM, before TZDRAM, its first and last 8 bytes, after it"
         (mapcar #'soc-read64 '(#x7C010000 #x800FFFF8 #x80100000 #x801FFFF8 #x80200000))
         '(0 #xAABBCCDDEEFF0011 0 0 #xAABBCCDDEEFF0011))
  (dolist (pa '(#x7C010000 #x800FFFF8 #x80100000 #x801FFFF8 #x80200000)) (soc-write64 pa 5))
  (setq *soc-ns* 0)
  (check "non-secure writes: the refused ones dropped"
         (mapcar #'soc-read64 '(#x7C010000 #x800FFFF8 #x80100000 #x801FFFF8 #x80200000))
         '(#xAABBCCDDEEFF0011 5 #xAABBCCDDEEFF0011 #xAABBCCDDEEFF0011 5))
  (check "the refusals counted: TZRAM, DRAM" (list *soc-tzram-denied* *soc-tzdram-denied*) '(2 4)))

(defun proof-broken (pa write)
  "does an access at PA end a proof that a loop only waits?"
  (setq *wait-proving* 1 *wait-broken* 0)
  (if write (soc-write64 pa 1) (soc-read64 pa))
  (setq *wait-proving* 0)
  *wait-broken*)

(defparameter *told* 0)
(defun soc-watch-added ()
  "the hook of who keeps pages that it stores to: here a count"
  (setq *told* (+ *told* 1))
  nil)

(defun test-traces ()
  "what an access leaves beside the bytes"
  (soc-reset)
  (check "a store to a watched page drops the marks: DRAM, IRAM, TZRAM; one beside it does not"
         (loop for (page pa) in '((#x80002000 #x80002FF8) (#x40002000 #x40002000) (#x7C012000 #x7C012008)
                                  (#x80002000 #x80003000))
               collect (progn (soc-watch-drop) (soc-watch page)
                              (let ((gen *soc-watch-gen*))
                                (soc-write64 pa 1)
                                (list (- *soc-watch-gen* gen) (soc-watch-at page)))))
         '((1 2) (1 2) (1 2) (0 3)))
  (soc-watch-drop)
  (check "no page of 4 GiB shares its mark with another, and a drop takes more marks than its list has"
         (progn
           (soc-watch #x80005000)
           (let ((shared (loop for k from 12 to 31 count (= (soc-marked-p (logxor #x80005000 (ash 1 k))) 1))))
             (dotimes (i 1030) (soc-watch (+ #x90000000 (* i 4096))))
             (soc-watch-drop)
             (list shared (loop for i below 1030 count (= (soc-marked-p (+ #x90000000 (* i 4096))) 1)))))
         '(0 0))
  (check "the first mark of a page is told, the next ones are not, and a store without a mark drops nothing"
         (progn
           (setq *told* 0)
           (dotimes (i 3) (soc-watch #x80009000) (soc-write64 #x80009000 1))
           (let ((gen *soc-watch-gen*))
             (soc-write64 #x80009000 1)
             (list *told* (soc-watched-p #x80009000) (- *soc-watch-gen* gen))))
         '(1 1 0))
  (check "a proof that a loop only waits: any store ends it, a read of memory does not"
         (loop for pa in '(#x80002000 #x40002000 #x7C012000) collect (list (proof-broken pa t) (proof-broken pa nil)))
         '((1 0) (1 0) (1 0)))
  (w32 #x70019070 #x80100000)
  (w32 #x70019074 1)
  (setq *soc-ns* 1)
  (check "a read that is refused ends it: DRAM, TZRAM" (list (proof-broken #x80100000 nil) (proof-broken #x7C010000 nil))
         '(1 1))
  (setq *soc-ns* 0)
  (check "the touch number: a store to memory leaves it, one to a device changes it"
         (loop for pa in '(#x80002000 #x40002000 #x7C012000 #x7000E450)
               collect (let ((touch *soc-touch-gen*)) (soc-write64 pa 1) (/= *soc-touch-gen* touch)))
         '(nil nil nil t))
  (check "the last read: DRAM and IRAM are none, TZRAM and a device are, the second word"
         (loop for pa in '(#x80002000 #x40002000 #x7C012000 #x7000E450)
               collect (progn (setq *soc-last-read* 0) (soc-read64 pa) *soc-last-read*))
         '(0 0 #x7C012004 #x7000E454)))

(test-bytes)
(test-refused)
(test-traces)
(format t "nx_soc64: all passed~%")
