;;;; sections.lisp - win32_sections: views of one section share their bytes, and placeholders are cut, filled and joined.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The calls that a console emulator's memory arena makes (VirtualAlloc2, MapViewOfFile3, UnmapViewOfFile2), on the wide
;;;; guest memory (widebuild.lisp).

(in-package :os.win32)

(defvar *s-fail* 0)
(defun want (what got want)
  (unless (eql got want) (incf *s-fail*) (format t "FAIL: ~A: ~X, not ~X~%" what got want)))

(obj-reset)
(vm-reset)
(defconstant +at+ #x240000) (defconstant +sz+ #x240008) (defconstant +h+ #x240010) (defconstant +off+ #x240018)
(defun put (ea v) (mem-write 64 ea v :le))
(defun get64 (ea) (mem-read 64 ea :le))

;; a section of 16 MiB, all of it in one view
(put +sz+ #x1000000)
(want "a section of 16 MiB" (vm-section-create +h+ #xF001F 0 +sz+ 4 #x8000000 0) 0)
(defvar *h* (get64 +h+))
(defun view (at off n type)
  (put +at+ at) (put +off+ off) (put +sz+ n)
  (vm-section-map *h* +at+ +off+ +sz+ type 4))
(want "the whole view" (view 0 0 0 0) 0)
(defvar *all* (get64 +at+))

;; an arena of 2^39 bytes, a placeholder
(defun reserve (type prot) (put +at+ 0) (put +sz+ #x8000000000) (vm-allocate-ex +at+ +sz+ type prot))
(want "a placeholder with a protection" (reserve #x42000 4) +status-invalid-page-protection+)
(want "a placeholder" (reserve #x42000 1) 0)
(defvar *a* (get64 +at+))
(defun free (at n type) (put +at+ at) (put +sz+ n) (vm-release +at+ +sz+ type))
(defun ph-p (at n) (>= (vm-placeholder-at at n) 0))
(want "no commit in a placeholder" (progn (put +at+ *a*) (put +sz+ #x1000) (vm-allocate +at+ +sz+ 0 #x1000 4))
      +status-conflicting-addresses+)
(want "a view must be as large as the placeholder" (view *a* 0 #x3000 #x4000) +status-conflicting-addresses+)
(want "the whole is a placeholder already" (free *a* #x8000000000 #x8002) +status-conflicting-addresses+)
(defvar *v* (+ *a* #x5000))                       ; on a page, not on 64 KiB
(want "the cut" (free *v* #x3000 #x8002) 0)
(want "three of them" (and (ph-p *a* #x5000) (ph-p *v* #x3000) (ph-p (+ *v* #x3000) (- #x8000000000 #x8000))) t)
(want "the view in its place" (view *v* #x7000 #x3000 #x4000) 0)

;; the bytes are the section's
(put (+ *v* #x10) #x1122334455667788)
(want "a write in the small view is in the large one" (get64 (+ *all* #x7010)) #x1122334455667788)
(put (+ *all* #x9FF8) 99)
(want "and the other way" (get64 (+ *v* #x2FF8)) 99)

(want "an unmap in the view's middle keeps the place" (vm-unmap (+ *v* #x1000) 2) 0)
(want "a placeholder again" (ph-p *v* #x3000) t)
(want "the section keeps its bytes" (get64 (+ *all* #x7010)) #x1122334455667788)
(want "a join past the last" (free *a* #x8000001000 #x8001) +status-conflicting-addresses+)
(want "the join" (free *a* #x8000000000 #x8001) 0)
(want "one again" (ph-p *a* #x8000000000) t)
(want "a join of one" (free *a* #x8000000000 #x8001) +status-conflicting-addresses+)

;; memory in the place of one
(free *v* #x3000 #x8002)
(put +at+ *v*) (put +sz+ #x3000)
(want "memory in a placeholder" (vm-allocate-ex +at+ +sz+ #x7000 4) 0)
(want "it is zeros" (get64 (+ *v* #x10)) 0)
(want "and goes back" (free *v* #x3000 #x8002) 0)
(want "to a placeholder" (ph-p *v* #x3000) t)

;; a view outlives its section's handle, and a new section does not see it
(obj-close *h*)
(want "the view has its bytes" (get64 (+ *all* #x7010)) #x1122334455667788)
(put +sz+ #x10000)
(want "a second section" (vm-section-create +h+ #xF001F 0 +sz+ 4 #x8000000 0) 0)
(setq *h* (get64 +h+))
(want "its view" (view 0 0 0 0) 0)
(want "is zeros" (get64 (get64 +at+)) 0)
(want "a view that replaced nothing leaves no placeholder" (vm-unmap (get64 +at+) 2) +status-conflicting-addresses+)
(want "the first one's view goes" (vm-unmap *all* 0) 0)
(want "the placeholders go" (free *v* 0 #x8000) 0)

(if (= *s-fail* 0) (format t "PASS: sections and placeholders~%") (format t "~D failed~%" *s-fail*))
