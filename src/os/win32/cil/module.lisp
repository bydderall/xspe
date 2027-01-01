;;;; module.lisp - managed modules: a CLI image found at its loading, its metadata read, assemblies by name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The loader of PE images calls (cil-image-load path len) for a file (nt/process.lisp, LOAD-IMAGE). An IL-only PE32
;;;; image gets the 64-bit headers first (src/lib/cli.lisp, CLI-WIDEN-HEADERS). An image with a COM descriptor directory
;;;; ([PECOFF]: entry 14; [ECMA-335] II.25.3.3) gets a module record here, and its entry becomes mscoree.dll's
;;;; _CorExeMain or _CorDllMain: Windows' loader takes no notice of an IL-only image's own entry ([WINESRC]
;;;; dlls/ntdll/loader.c, fixup_imports_ilonly and its callers), and a mixed one's jumps to the same function.
;;;;
;;;; The record starts with the index that CLI-PARSE writes, so its address serves as both; it is what +MTH-MODULE+ and
;;;; +TYP-MODULE+ hold.

(in-package :os.win32)

(defconstant +md-pe+ +cli-ix-size+)               ; the loader's module index
(defconstant +md-next+ (+ +cli-ix-size+ 4))       ; the module read before it
(defconstant +md-name+ (+ +cli-ix-size+ 8))       ; the assembly's simple name (UTF-8, NUL-ended), 0 without a manifest
(defconstant +md-types+ (+ +cli-ix-size+ 12))     ; a record for each TypeDef row, 0 not made yet
(defconstant +md-refs+ (+ +cli-ix-size+ 16))      ; for each TypeRef row
(defconstant +md-fixed+ (+ +cli-ix-size+ 20))     ; 1: its VTable fixups are made
(defconstant +md-ran+ (+ +cli-ix-size+ 24))       ; 1: its module initializer ran
(defconstant +md-size+ (+ +cli-ix-size+ 32))

(defconstant +dir-com-descriptor+ 14 "[PECOFF], \"Optional Header Data Directories\": the CLR Runtime Header")

(defmacro mc-thunk (dll name)
  "the thunk of the virtual DLL's function (literals): D3-THUNK's, for a build without the d3d area"
  `(+ +thunk-base+ (* 16 (hle-resolve ,(import-key-of dll name)))))

(defun mc-module-add (m)
  "the loader's module M, which has a CLI header -> its record, or 0 (the reason is said)"
  (declare (type u32 m))
  (let ((md (mc-new +md-size+)))
    (declare (type u32 md))
    (when (or (= md 0) (= (mc-scratch-ready) 0)) (return-from mc-module-add 0))
    (when (> (+ (aref *mod-base* m) (aref *mod-size* m)) #xFFFFFFFF)
      (return-from mc-module-add (mc-refuse "a managed image above 4 GiB")))
    (when (/= (cli-parse (wrap 32 (aref *mod-base* m)) (wrap 32 (aref *mod-size* m))
                         (wrap 32 (dir-rva m +dir-com-descriptor+)) md)
              fmt-ok)
      (return-from mc-module-add 0))
    (let ((types (mc-new (* 4 (+ (cli-rows md typedef) 1)))) (refs (mc-new (* 4 (+ (cli-rows md typeref) 1)))))
      (declare (type u32 types refs))
      (when (or (= types 0) (= refs 0)) (return-from mc-module-add 0))
      (mc-set md +md-pe+ m)
      (mc-set md +md-next+ *mc-modules*)
      (mc-set md +md-types+ types)
      (mc-set md +md-refs+ refs)
      (when (/= (cli-rows md assembly) 0) (mc-set md +md-name+ (cli-string md (cli-ref md assembly name 1)))))
    (setq *mc-modules* md)
    (setf (aref *mc-module-of* m) md)
    (say 1 "cil: the managed module " (text (aref *mod-name* m) (aref *mod-namelen* m)) ": " (udec (cli-rows md typedef))
         " types, " (udec (cli-rows md methoddef)) " methods")
    md))

(defun mc-cor-flags (md)
  (declare (type u32 md))
  (guest-ref cor20 flags (cli-word md +cli-ix-cor+)))

(defun mc-image-made (m)
  "the PE module M is mapped: when it is managed, its record and its entry -> M, or a negative code"
  (declare (type u32 m))
  (if (= (dir-rva m +dir-com-descriptor+) 0)
      m
      (let ((md (mc-module-add m)))
        (declare (type u32 md))
        (cond ((= md 0) fmt-e-format)
              ((/= (logand (aref *mod-flags* m) #x2000) 0)        ; IMAGE_FILE_DLL [PECOFF]
               ;; a mixed DLL's own entry calls _CorDllMain itself, after its C run-time's part
               (when (or (mc-flag-p (mc-cor-flags md) +cor-ilonly+) (= (aref *mod-entry* m) 0))
                 (setf (aref *mod-entry* m) (mc-thunk "mscoree.dll" "_CorDllMain")))
               m)
              (t
               (when (or (mc-flag-p (mc-cor-flags md) +cor-ilonly+) (= (aref *mod-entry* m) 0))
                 (setf (aref *mod-entry* m) (mc-thunk "mscoree.dll" "_CorExeMain")))
               m)))))

(defmacro mc-word-bits () "a pointer's bits" (nt-word))

(defun cil-image-load (path len)
  "PE-LOAD for a process that runs managed code: the file read, an IL-only PE32 image widened, the image mapped, a
   managed one's module record made -> its module, or a negative code"
  (declare (type u32 path len))
  (when (= *mod-count* 0) (mc-reset))
  (let ((h (host-file-open path len)))
    (declare (type (signed-byte 32) h))
    (when (< h 0) (return-from cil-image-load fmt-e-io))
    (let ((size (host-file-size h)))
      (declare (type s64 size))
      ;; only the headers decide; another image goes PE-LOAD's own way
      (if (or (< size 512) (= (mc-word-bits) 32) (= (mc-cli-pe32-p h (wrap 64 size)) 0))
          (progn (host-file-close h)
                 (let ((r (pe-load path len)))
                   (declare (type (signed-byte 32) r))
                   (if (< r 0) r (mc-image-made (wrap 32 r)))))
          (let ((f (if (<= (+ (- *stage-top* stage-base) size) +stage-limit+) (stage-alloc (wrap 32 size)) 0)) (got 0))
            (declare (type u32 f) (type s64 got))
            (when (/= f 0) (setq got (host-file-read h 0 f (wrap 32 size))))
            (host-file-close h)
            (cond ((= f 0) (say 0 "cil: a file of " (udec size) " bytes does not fit the staging area") fmt-e-space)
                  ((/= got size) fmt-e-io)
                  ((>= *mod-count* +max-modules+) fmt-e-space)
                  (t
                   (let ((w (cli-widen-headers f (wrap 64 size) (nt-machine))))
                     (declare (type (signed-byte 32) w))
                     (if (< w 0)
                         w
                         (let ((r (pe-map f (wrap 64 size) path len)))
                           (declare (type (signed-byte 32) r))
                           (if (< r 0) r (mc-image-made (wrap 32 r)))))))))))))

(defun mc-cli-pe32-p (h size)
  "1 when the open file H is a PE32 image with a COM descriptor directory; its headers read at the scratch's stage"
  (declare (type (signed-byte 32) h) (type u64 size))
  (let* ((top *stage-top*) (b (stage-alloc 512)) (r 0))
    (declare (type u32 top b r))
    (when (and (/= b 0) (= (host-file-read h 0 b 512) 512) (= (mem-read 16 b :le) #x5A4D))
      (let ((pe (mem-read 32 (+ b #x3C) :le)))
        (declare (type u32 pe))
        (when (and (<= (+ (wrap 64 pe) 512) size) (= (host-file-read h pe b 512) 512))
          ;; [PECOFF]: the optional header 24 bytes after the signature, PE32's directories at 96 of it
          (when (and (= (mem-read 32 b :le) #x4550) (= (mem-read 16 (+ b 24) :le) #x10B)
                     (/= (mem-read 32 (+ b 24 96 (* 8 +dir-com-descriptor+)) :le) 0))
            (setq r 1)))))
    (setq *stage-top* top)
    r))

;;; ---- assemblies by name ---------------------------------------------------------------------------

(defun mc-library-name-p (name)
  "T when the assembly NAME is the class library's (src/os/clr): mscorlib, netstandard, System and the System.* facades"
  (declare (type u32 name))
  (or (mc-is name "mscorlib") (mc-is name "netstandard") (mc-is name "System") (bytes= name "System.")
      (mc-is name "Microsoft.Win32.Primitives") (mc-is name "WindowsBase")))

(defun mc-module-named (name)
  "the module read whose assembly has the simple NAME, 0 none"
  (declare (type u32 name))
  (let ((md *mc-modules*))
    (declare (type u32 md))
    (loop while (and (/= md 0) (or (= (mc-w md +md-name+) 0) (not (mc-str= (mc-w md +md-name+) name))))
          do (setq md (mc-w md +md-next+)))
    md))

(defun mc-pe-module-of (base)
  "the loader's module at BASE, -1 none"
  (declare (type u64 base))
  (let ((r -1))
    (declare (type (signed-byte 32) r))
    (dotimes (m *mod-count*) (when (= (aref *mod-base* m) base) (setq r m)))
    r))

(defun mc-assembly (name)
  "the module of the assembly of the simple NAME: one read already, else NAME.dll from the program's directory, as
   LoadLibrary finds it -> its record, or 0 (said)"
  (declare (type u32 name))
  (let ((md (mc-module-named name)))
    (declare (type u32 md))
    (when (/= md 0) (return-from mc-assembly md))
    (let* ((buf (+ *mc-scratch* +mc-s-path+)) (n (mc-copy-text buf name 250)))
      (declare (type u32 buf n))
      (put-literal (+ buf n) ".dll")
      (mem-write 8 (+ buf n 4) 0)
      (let ((m (mc-pe-module-of (kb-find-or-vdll-a buf 1))))
        (declare (type (signed-byte 32) m))
        (when (>= m 0) (setq md (aref *mc-module-of* m))))
      (if (= md 0)
          (mc-refuse "the assembly " (text name n) " is not beside the program")
          md))))
