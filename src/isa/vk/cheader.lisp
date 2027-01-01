;;;; cheader.lisp - <vulkan/vulkan.h> and <vk_video/...> as C, from the registry (registry.lisp, gen/).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A kit made by xcc takes no header of the system: cmake/vkheaders.cmake runs this file after the registry with
;;;; --set vk-headers=DIR, and the kit's C includes DIR/vulkan/vulkan.h. The names, values and places are those of
;;;; the Khronos headers of the registry's version (test vk_cheader).
;;;;
;;;; A file is a list of providers (features and extensions): what they provide, and the types that those need and
;;;; that no file before it declared. Every struct is declared before any is defined, and defined after the structs
;;;; that it holds, so the order of the registry does not matter. The values of a 64-bit flags type are macros: an
;;;; enum of C has 32 bits.

(in-package :isa.vk)

(defvar *vkh-done* (make-hash-table :test 'equal) "(kind key) of what a file declares -> the file")
(defvar *vkh-file* nil "the file being written")
(defvar *vkh-uses* nil "the video files whose types the file being written names")
(defvar *vkh-types* nil "the types of the file being written, newest first")
(defvar *vkh-constants* nil "the API constants of the file being written, newest first")
(defvar *vkh-out* nil)

(defun vkh-line (&rest pieces)
  (dolist (p pieces) (princ p *vkh-out*))
  (terpri *vkh-out*))

(defun vkh-once (kind name)
  "true the first time that KIND (:macro, :type, :body, :command) asks for NAME"
  (let ((key (list kind (vk-key name))))
    (unless (gethash key *vkh-done*)
      (setf (gethash key *vkh-done*) *vkh-file*))))

(defun vkh-number (v)
  (cond ((stringp v) (format nil "\"~A\"" v))
        ((floatp v) (format nil "~FF" v))
        ((> v #xFFFFFFFF) (format nil "0x~XULL" v))
        ((minusp v) (format nil "(~D)" v))
        (t (format nil "~DU" v))))

(defun vkh-constant (name)
  "NAME, when it is an API constant, belongs to the file"
  (multiple-value-bind (v kind) (vk-find-value name nil)
    (when (and v (equal kind "API Constants") (vkh-once :macro name))
      (push (cons name v) *vkh-constants*))))

(defun vkh-need (name)
  "the type NAME, and all that its declaration names, belong to the file, unless a file before declared them"
  (let* ((ty (gethash (vk-key name) *vk-types*))
         (file (and ty (gethash (list :type (vk-key name)) *vkh-done*))))
    (when (and file (string/= file *vkh-file*) (string= (subseq file 0 9) "vk_video/"))
      (pushnew file *vkh-uses* :test #'string=))
    (when (and ty (vkh-once :type name))
      (case (vkt-kind ty)
        (:alias (vkh-need (vkt-base ty)))
        (:flags (when (vkt-bits ty) (vkh-need (vkt-bits ty))))
        (:funcpointer (when (car (vkt-base ty)) (vkh-need (car (vkt-base ty)))))
        (t nil))
      (dolist (m (vkt-members ty)) (vkh-need-member m))
      (push ty *vkh-types*))))

(defun vkh-need-member (m)
  (vkh-need (vkm-type m))
  (dolist (d (vkm-array m)) (when (stringp d) (vkh-constant d))))

(defun vkh-declarator (m)
  "a member or a parameter as C"
  (format nil "~A~A~A~A ~A~{[~A]~}~@[ : ~D~]"
          (if (vkm-const m) "const " "") (if (vkm-struct m) "struct " "") (vkm-type m)
          (cond ((vkm-const-ptr m) "* const*")
                (t (make-string (vkm-ptr m) :initial-element #\*)))
          (vkm-name m) (vkm-array m) (vkm-bits m)))

(defun vkh-parameters (params)
  (if params (format nil "~{~A~^, ~}" (mapcar #'vkh-declarator params)) "void"))

(defun vkh-body (ty)
  "the definition of the struct or union TY, after those of the ones it holds"
  (when (vkh-once :body (vkt-name ty))
    (dolist (m (vkt-members ty))
      (let ((held (and (= (vkm-ptr m) 0) (vk-find-type (vkm-type m) nil))))
        (when (and held (member (vkt-kind held) '(:struct :union))) (vkh-body held))))
    (vkh-line (if (eq (vkt-kind ty) :union) "union " "struct ") (vkt-name ty) " {")
    (dolist (m (vkt-members ty)) (vkh-line " " (vkh-declarator m) ";"))
    (vkh-line "};")))

(defun vkh-enum (ty)
  (let ((name (vkt-name ty)))
    (cond ((eql (vkt-base ty) 64)
           (vkh-line "typedef VkFlags64 " name ";")
           (loop for (n . v) in (vkt-values ty)
                 do (vkh-line (format nil "#define ~A 0x~XULL" n v))))
          (t
           (vkh-line "typedef enum " name " {")
           (loop for (n . v) in (vkt-values ty)
                 do (vkh-line (format nil (if (eq (vkt-kind ty) :bitmask) " ~A = 0x~X," " ~A = ~D,") n v)))
           ;; the type is an int's size whatever its values are
           (vkh-line " " name "_MAX_ENUM = 0x7FFFFFFF")
           (vkh-line "} " name ";")))))

(defun vkh-providers (providers)
  "what PROVIDERS, entries of *vk-providers*, bring: their macros, then types, then commands"
  (let ((names (mapcan (lambda (p) (copy-list (getf* (second p) :provides))) providers))
        (commands nil))
    (setq *vkh-types* nil *vkh-constants* nil
          *vkh-uses* (remove-if-not (lambda (n) (and (> (length n) 9) (string= (subseq n 0 9) "vk_video/"))) names))
    (dolist (n names)
      (vkh-constant n)
      (vkh-need n)
      (let ((c (and (> (length n) 2) (string= (subseq n 0 2) "vk") (vk-find-command n nil))))
        (when (and c (vkh-once :command n))
          (push (cons n c) commands)
          (vkh-need (vkc-result c))
          (mapc #'vkh-need-member (vkc-params c)))))
    (setq *vkh-types* (reverse *vkh-types*) commands (nreverse commands))
    (dolist (f (sort *vkh-uses* #'string<)) (vkh-line "#include \"" f "\""))
    ;; the registry's own macros, in its order: some test whether another is there
    (loop for (n . text) in (reverse *vk-defines*)
          do (when (and (member n names :test #'string=) (vkh-once :macro n)) (vkh-line text)))
    (loop for (n . v) in (reverse *vkh-constants*)
          do (vkh-line "#define " n " " (vkh-number v)))
    (dolist (p providers)
      (vkh-line "#define " (first p) " 1")
      (loop for (n v other) in (cddr p)
            do (when (vkh-once :macro n)
                 (vkh-line "#define " n " " (if (keywordp v) other (vkh-number v))))))
    (flet ((each (kinds f) (dolist (ty *vkh-types*) (when (member (vkt-kind ty) kinds) (funcall f ty)))))
      (each '(:basetype) (lambda (ty) (when (vkt-text ty) (vkh-line (vkt-text ty)))))
      (each '(:handle)
            (lambda (ty)
              (vkh-line (if (search "NON_DISPATCHABLE" (string-upcase (format nil "~A" (vkt-base ty))))
                            "VK_DEFINE_NON_DISPATCHABLE_HANDLE(" "VK_DEFINE_HANDLE(")
                        (vkt-name ty) ")")))
      (each '(:enum :bitmask) #'vkh-enum)
      (each '(:flags)
            (lambda (ty) (vkh-line "typedef " (if (eql (vkt-base ty) 64) "VkFlags64 " "VkFlags ") (vkt-name ty) ";")))
      (each '(:struct) (lambda (ty) (vkh-line "typedef struct " (vkt-name ty) " " (vkt-name ty) ";")))
      (each '(:union) (lambda (ty) (vkh-line "typedef union " (vkt-name ty) " " (vkt-name ty) ";")))
      (each '(:alias) (lambda (ty) (vkh-line "typedef " (vkt-base ty) " " (vkt-name ty) ";")))
      (each '(:funcpointer)
            (lambda (ty)
              (vkh-line (format nil "typedef ~A~A (VKAPI_PTR *~A)(~A);" (or (car (vkt-base ty)) "void")
                                (make-string (or (getf* (cdr (vkt-base ty)) :ptr) 0) :initial-element #\*)
                                (vkt-name ty) (vkh-parameters (vkt-members ty))))))
      (each '(:struct :union) #'vkh-body))
    (when commands
      (loop for (n . c) in commands
            do (vkh-line (format nil "typedef ~A (VKAPI_PTR *PFN_~A)(~A);" (vkc-result c) n
                                 (vkh-parameters (vkc-params c)))))
      (vkh-line "#ifndef VK_NO_PROTOTYPES")
      (loop for (n . c) in commands
            do (vkh-line (format nil "VKAPI_ATTR ~A VKAPI_CALL ~A(~A);" (vkc-result c) n
                                 (vkh-parameters (vkc-params c)))))
      (vkh-line "#endif"))))

(defmacro vkh-file ((dir name) &body body)
  `(let* ((file ,name) (*vkh-file* file))
     (with-open-file (*vkh-out* (format nil "~A/~A" ,dir file) :direction :output :if-exists :supersede)
       (let ((guard (format nil "~A_" (substitute-if #\_ (lambda (c) (find c "./")) (string-upcase file)))))
         (vkh-line "/* " file " - derived from the Vulkan registry by src/isa/vk/cheader.lisp; do not edit */")
         (vkh-line "#ifndef " guard)
         (vkh-line "#define " guard)
         ,@body
         (vkh-line "#endif")))))

(defmacro vkh-c-names (&body body)
  `(progn (vkh-line "#ifdef __cplusplus
extern \"C\" {
#endif")
          ,@body
          (vkh-line "#ifdef __cplusplus
}
#endif")))

(defun vkh-system-headers (providers)
  "the headers that PROVIDERS' types want included first: those of a system's type that no `struct' precedes"
  (let ((out nil))
    (labels ((look (members)
               (dolist (m members)
                 (let ((e (assoc (vkm-type m) *vk-externals* :test #'string=)))
                   (when (and e (not (vkm-struct m)) (cdr e) (search ".h" (cdr e)))
                     (pushnew (cdr e) out :test #'string=))))))
      (dolist (p providers)
        (dolist (n (getf* (second p) :provides))
          (let ((ty (gethash (vk-key n) *vk-types*)) (c (vk-find-command n nil)))
            (when ty (look (vkt-members ty)))
            (when c (look (vkc-params c)))))))
    (sort out #'string<)))

(defun vkh-platform-file (platform)
  (if (string= platform "provisional") "vulkan_beta.h" (format nil "vulkan_~A.h" platform)))

(defun vkh-write (dir)
  "every header into DIR/vulkan and DIR/vk_video, which exist"
  (let* ((all (reverse *vk-providers*))
         (video-p (lambda (p) (search "vulkan_video_" (first p))))
         (video (remove-if-not video-p all))
         (vulkan (remove-if video-p all)))
    (clrhash *vkh-done*)
    (flet ((of (platform)
             (remove-if-not (lambda (p) (equal (getf* (second p) :platform) platform)) vulkan)))
      ;; the video standards first: <vulkan/vulkan_core.h> includes them
      (dolist (p video)
        (vkh-file (dir (format nil "vk_video/~A.h" (first p)))
          (vkh-line "#include <stdint.h>")
          (vkh-c-names (vkh-providers (list p)))))
      (vkh-file (dir "vulkan/vk_platform.h")
        (vkh-line "#include <stddef.h>
#include <stdint.h>
#define VKAPI_ATTR
#ifdef _WIN32
#define VKAPI_CALL __stdcall
#else
#define VKAPI_CALL
#endif
#define VKAPI_PTR VKAPI_CALL"))
      (vkh-file (dir "vulkan/vulkan_core.h")
        (vkh-line "#include \"vk_platform.h\"")
        (vkh-c-names (vkh-providers (of nil))))
      (let ((platforms (remove-if-not (lambda (x) (of (car x))) (reverse *vk-platforms*))))
        (dolist (x platforms)
          (vkh-file (dir (format nil "vulkan/~A" (vkh-platform-file (car x))))
            (vkh-line "#include \"vulkan_core.h\"")
            (vkh-c-names (vkh-providers (of (car x))))))
        (vkh-file (dir "vulkan/vulkan.h")
          (vkh-line "#include \"vulkan_core.h\"")
          (loop for (platform . guard) in platforms
                do (vkh-line "#ifdef " guard)
                   (dolist (h (vkh-system-headers (of platform))) (vkh-line "#include <" h ">"))
                   (vkh-line "#include \"" (vkh-platform-file platform) "\"")
                   (vkh-line "#endif")))))))

(let ((dir (%setting "vk-headers")))
  (when dir (vkh-write dir)))
