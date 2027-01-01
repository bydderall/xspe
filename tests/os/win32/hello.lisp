;;;; hello.lisp - win32_hello_x86, win32_hello_arm64: a program of the NT target run on its CPU through kernel32.dll.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The image is made here ([PECOFF]): one section at RVA 1000h with the imports of GetStdHandle, WriteFile and
;;;; ExitProcess, the text and the code at 1100h. The program writes the text on its standard output and exits with
;;;; the bytes written + WriteFile's result (1). IA-32's adds what the first two calls left wrong of ESP as well: a stdcall
;;;; function takes its arguments off the stack.

(in-package :os.win32)

(defvar *h-bad* 0)
(defun h-want (what got want)
  (unless (eql got want)
    (incf *h-bad*)
    (format t "FAIL: ~A: ~S, not ~S~%" what got want)))

;; what the area's reset (dispatch.lisp) asks of the files that are not loaded: system calls, windows, messages, fonts, Direct3D
(defun syscall-reset () nil)
(defun wine-ntdll-p () nil)
(defun wnd-reset () nil)
(defun msg-reset () nil)
(defun disp-reset () nil)
(defun d3-reset () nil)
(defun font-reset () nil)
(defun surf-reset () nil)
(defun dw-reset () nil)
(defvar *crt-stub-said* 0)
(defvar *sh32-stub-said* 0)
(defvar *wgl-stub-said* 0)

(defvar *h-img* (make-array #x400 :element-type '(unsigned-byte 8) :initial-element 0))
(defun h-put (bytes at v) (dotimes (i bytes) (setf (aref *h-img* (+ at i)) (ldb (byte 8 (* 8 i)) v))))
(defun h-text (at s) (dotimes (i (length s)) (setf (aref *h-img* (+ at i)) (char-code (char s i)))))
(defun h-at (rva) (+ #x200 (- rva #x1000)))
(defconstant +h-base+ #x400000)
(defconstant +h-lookup+ #x1030)
(defconstant +h-iat+ #x1050)
(defconstant +h-written+ #x1070)
(defconstant +h-msg+ #x1078)
(defconstant +h-code+ #x1100)
(defvar *h-msg* (format nil "hello ~(~A~)" (nt-target-name)))
(defun h-slot (k) (+ +h-iat+ (* k (nt-fact-word-bytes))))

;; the program: a list of (BYTES VALUE)
(defun h-code-x86 ()
  (flet ((va (rva) (+ +h-base+ rva)))
    `((2 #xE689)                                                        ; mov esi, esp
      (2 #xF56A) (2 #x15FF) (4 ,(va (h-slot 0)))                        ; push -11; call [GetStdHandle]
      (2 #x006A) (1 #x68) (4 ,(va +h-written+))                         ; push 0; push &written
      (1 #x6A) (1 ,(length *h-msg*)) (1 #x68) (4 ,(va +h-msg+)) (1 #x50) ; push the length; push the text; push eax
      (2 #x15FF) (4 ,(va (h-slot 1)))                                   ; call [WriteFile]
      (2 #xE629) (2 #xF001)                                             ; sub esi, esp; add eax, esi
      (2 #x0503) (4 ,(va +h-written+))                                  ; add eax, [written]
      (1 #x50) (2 #x15FF) (4 ,(va (h-slot 2))) (1 #xF4))))              ; push eax; call [ExitProcess]; hlt

;; AArch64 ([ARMARM]: LDR (literal) 58000000h and 18000000h, ADR 10000000h, MOVN, MOVZ, BLR, ADD)
(defun h-code-arm64 ()
  (let ((pc +h-code+) (out nil))
    (flet ((w (v) (push (list 4 v) out) (incf pc 4))
           (lit (op rt rva) (logior op (ash (ldb (byte 19 0) (ash (- rva pc) -2)) 5) rt))
           (adr (rd rva) (let ((d (- rva pc))) (logior #x10000000 (ash (ldb (byte 2 0) d) 29) (ash (ldb (byte 19 2) d) 5) rd))))
      (w #x12800140)                                    ; mov w0, #-11
      (w (lit #x58000000 9 (h-slot 0))) (w #xD63F0120)  ; ldr x9, GetStdHandle; blr x9
      (w (adr 1 +h-msg+))
      (w (logior #x52800002 (ash (length *h-msg*) 5)))  ; mov w2, #the length
      (w (adr 3 +h-written+))
      (w #xD2800004)                                    ; mov x4, #0
      (w (lit #x58000000 9 (h-slot 1))) (w #xD63F0120)
      (w (lit #x18000000 1 +h-written+))                ; ldr w1, written
      (w #x0B010000)                                    ; add w0, w0, w1
      (w (lit #x58000000 9 (h-slot 2))) (w #xD63F0120))
    (nreverse out)))

(defun h-make ()
  (let* ((wide (= (nt-word) 64)) (w (nt-fact-word-bytes)) (opt #x58) (dirs (+ opt (if wide #x70 #x60)))
         (osize (if wide #xF0 #xE0)) (s (+ opt osize)) (names #x10A0) (at (h-at +h-code+)))
    (h-put 2 0 #x5A4D) (h-put 4 #x3C #x40) (h-put 4 #x40 #x4550)
    (h-put 2 #x44 (if wide #xAA64 #x14C)) (h-put 2 #x46 1) (h-put 2 #x54 osize) (h-put 2 #x56 #x102)
    (h-put 2 opt (if wide #x20B #x10B)) (h-put 4 (+ opt #x10) +h-code+)
    (if wide (h-put 8 (+ opt #x18) +h-base+) (h-put 4 (+ opt #x1C) +h-base+))
    (h-put 4 (+ opt #x20) #x1000) (h-put 4 (+ opt #x24) #x200) (h-put 4 (+ opt #x38) #x2000) (h-put 4 (+ opt #x3C) #x200)
    (h-put 4 (- dirs 4) 16)
    (h-put 4 (+ dirs 8) #x1000) (h-put 4 (+ dirs 12) 40)
    (h-text s ".text") (h-put 4 (+ s 8) #x200) (h-put 4 (+ s 12) #x1000) (h-put 4 (+ s 16) #x200) (h-put 4 (+ s 20) #x200)
    (h-put 4 (+ s 36) #xE0000020)                       ; code; execute, read, write
    (h-put 4 (h-at #x1000) +h-lookup+) (h-put 4 (h-at #x100C) #x1090) (h-put 4 (h-at #x1010) +h-iat+)
    (h-text (h-at #x1090) "kernel32.dll")
    (loop for n in '("GetStdHandle" "WriteFile" "ExitProcess") for k from 0
          do (h-text (h-at (+ names 2)) n)
             (h-put w (h-at (+ +h-lookup+ (* k w))) names) (h-put w (h-at (h-slot k)) names)
             (incf names 16))
    (h-text (h-at +h-msg+) *h-msg*)
    (loop for (n v) in (if wide (h-code-arm64) (h-code-x86)) do (h-put n at v) (incf at n))
    (lib:ref-host-file-put "/t/hello.exe" (copy-seq *h-img*))))

(h-make)
(pe-reset)
(hle-boot)
(let ((p "/t/hello.exe"))
  (dotimes (i (length p)) (mem-write 8 (+ +buf-base+ i) (char-code (char p i))))
  (setq *prog-path* +buf-base+ *prog-len* (length p) *prog-dir-len* 2)
  (h-want "the image loads" (load-image +buf-base+ (length p)) 0))
(pe-link 0)
(vm-note-image (aref *mod-base* 0) (aref *mod-size* 0))
(h-want "imports from virtual DLLs" *link-hle* 3)
(w32-start)
(h-want "the PEB's image base" (nt-ptr (+ +peb-base+ (nt-at :peb :image-base))) +h-base+)
(h-want "the thread's block" (cpu-teb) +teb-base+)
(let ((said (with-output-to-string (*standard-output*) (h-want "the run ends" (cpu-run 1000) +cpu-stop+))))
  (h-want "the text on the standard output" (and (search *h-msg* said) t) t))
(h-want "the exit code" *exit-code* (+ 1 (length *h-msg*)))

;; what a 32-bit target binds, and what it takes off the stack
(flet ((fn (name) (win32-find-export "kernel32.dll" name)))
  (h-want "WriteFile is bound" (and (w32-bound-p (fn "WriteFile")) t) t)
  (when (= (nt-word) 32)
    (h-want "WriteFile's five words" (w32-pop-bytes (fn "WriteFile")) 20)
    (h-want "VirtualAlloc, whose body is 64-bit, is not" (w32-bound-p (fn "VirtualAlloc")) nil)
    (h-want "its four words" (w32-pop-bytes (fn "VirtualAlloc")) 16)
    (h-want "a 64-bit argument whose width nothing says" (w32-pop-bytes '(:conv :stdcall :proto (:args ((x :i64))))) +w32-pop-unknown+)
    (h-want "one of 64 bits" (w32-pop-bytes '(:conv :stdcall :proto (:args ((x :i64))) :win-args (win-longlong))) 8)
    (h-want "one of a pointer's width" (w32-pop-bytes '(:conv :stdcall :proto (:args ((x :i64))) :win-args (win-lparam))) 4)
    (h-want "a cdecl function" (w32-pop-bytes '(:conv :cdecl :proto (:args ((x :u32))))) 0)))

(if (= *h-bad* 0) (format t "PASS: a program of ~(~A~)~%" (nt-target-name)) (format t "~D failed~%" *h-bad*))
