;;;; volume.lisp - win32_volume: the user's volume (nt/file.lisp) and the environment of a process (nt/process.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.win32)

(defvar *v-bad* 0)
(defun v-want (what got want)
  (unless (equalp got want)
    (incf *v-bad*)
    (format t "FAIL: ~A: ~S, not ~S~%" what got want)))

(defconstant +v-name+ #x240000)
(defconstant +v-out+ #x242000)

(defun host-of (path)
  "the host path of the NT path PATH, or the negative code"
  (loop for c across path for i from 0 do (mem-write 16 (+ +v-name+ (* 2 i)) (char-code c) :le))
  (let ((n (nt-path-to-host +v-name+ (* 2 (length path)) +v-out+)))
    (if (< n 0) n (coerce (loop for i below n collect (code-char (mem-read 8 (+ +v-out+ i)))) 'string))))

(v-want "no volume before the process has one" (host-of "\\??\\C:\\users") -2)
(volume-open)
(v-want "ProgramData" (host-of "\\??\\C:\\ProgramData") "kit-fs/c/ProgramData")
(v-want "case ignored" (host-of "\\??\\c:\\USERS") "kit-fs/c/USERS")
(v-want "a name that only starts so has no program's directory here" (host-of "\\??\\C:\\usersx") -2)

(let* ((at +v-out+) (e at) (vars nil) (from 0))
  (put-environment e)
  (let ((text (coerce (loop for i from at below e collect (code-char (mem-read 8 i))) 'string)))
    (dotimes (i (length text))
      (when (= (char-code (char text i)) 0) (push (subseq text from i) vars) (setq from (+ i 1)))))
  (setq vars (nreverse vars))
  (v-want "every variable has a name and a value" (every (lambda (v) (> (or (position #\= v) 0) 0)) vars) t)
  (v-want "in the order of their names"
          (loop for (a b) on vars while b always (and (string< (string-upcase (subseq a 0 (position #\= a)))
                                                     (string-upcase (subseq b 0 (position #\= b)))) t)) t)
  (v-want "the profile" (find "USERPROFILE=C:\\users\\user" vars :test #'string=) "USERPROFILE=C:\\users\\user"))

(if (= *v-bad* 0) (format t "PASS: the user's volume~%") (format t "~D failed~%" *v-bad*))
