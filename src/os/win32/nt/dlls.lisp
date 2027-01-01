;;;; dlls.lisp - the DLL manager: the virtual DLLs' functions as thunks, the API-set map, overrides, forwards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The last file of the virtual DLLs' tables: (define-win32-dispatch) makes, from every
;;;; defwin32-* form read (win32.lisp), what the shared loader (src/sys/x64/pe.lisp) asks the
;;;; HLE for:
;;;;
;;;; - every function of a virtual DLL gets an index, its thunk +THUNK-BASE+ + 16 * index: the
;;;;   functions with a body first, then the stubs. A forwarded export (:forward "NTDLL.RtlX") is
;;;;   the index of the function it names, followed at transpile time; one whose target no
;;;;   virtual DLL has is a stub of its own.
;;;; - the keys (pe.lisp: FNV-1a of the DLL's name and the function's name or ordinal) of every
;;;;   function, sorted: HLE-RESOLVE is a binary search. A data export (defwin32-extern,
;;;;   -variable, -equate) has no key yet: an import of one binds to an unknown thunk and is
;;;;   said by name (README.md, "What is missing").
;;;; - HLE-CALL: a body runs with its arguments where the function's ABI passes them (target.lisp's
;;;;   :abi, core's HOOK-LAYOUT; x64's, [MSX64ABI]: the first four in RCX, RDX, R8, R9 or XMM0-XMM3,
;;;;   then the stack above the home space), as src/sys/xsx/hle's defxhle binds them; a stub says its
;;;;   DLL and name at its first call (the names the import that bound it gave: HLE-BOUND) and returns
;;;;   0 in RAX (X0, EAX).
;;;;
;;;; A 32-bit target. The bodies were written for 64-bit programs: most of them read and write
;;;; structures at 64-bit offsets. One is bound only when W32-FITS-P reads in its forms that it does
;;;; no such thing: it computes, asks the target's offsets (NT-AT), or calls a function of
;;;; *W32-WIDTH-CLEAN*. The others are refused: a call says the name and stops the process, since a
;;;; wrong structure would go on unseen. Two more things are asked there:
;;;; - an argument's width: a stub's prototype gives a 64-bit integer and a pointer-sized one alike
;;;;   (:i64). The name tools/winspec gave it says which (longN a word of the stack, int64-N two), or its
;;;;   Windows type does (:win-args); with neither it is not known. Nor is a structure passed by value;
;;;; - the argument bytes a stdcall, thiscall or fastcall function takes off the stack
;;;;   (*CPU-CALLEE-POP*). When an argument is not known they are not either, and a call says so and
;;;;   stops: the stack would be wrong after it. A cdecl function takes none ([MSX86ABI]).
;;;;
;;;; The API-set map (dll/apisetschema.lisp): an import of an API set (a name that starts with
;;;; "api-" or "ext-") is an import of its first host DLL. The name is compared without its
;;;; ".dll" and without its last "-N", the version, as the loader does *(unverified: the rule as
;;;; [MSAPISET] gives it)*; DLL-HASH (pe.lisp's hook) gives the host's key, and DLL-FILE-NAME
;;;; the host's file name for the overrides.
;;;;
;;;; Overrides: a DLL in a directory of --dll-dir (a list split by ":") whose name --dll-override
;;;; selects ("all", the default, or names split by ","; "-NAME" keeps one virtual), is loaded as a module (mapped,
;;;; relocated, its own imports loaded and bound, its DllMain run): it takes the place of the
;;;; virtual DLL of its name for every import, GetProcAddress and forward (a loaded module is
;;;; found first, pe.lisp's BIND-IMPORT). Then the virtual DLLs, then the program's directory.

(in-package :os.win32)

;;; ---- transpile time: the functions, their indices and keys ---------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun w32-dll-file (name)
    "the DLL file name of a forward's or an API set's DLL part: lower case, \".dll\" added when it has no dot"
    (let ((low (string-downcase name)))
      (if (find #\. low) low (concatenate 'string low ".dll"))))

  (defun w32-apiset-strip (name)
    "an API set's name as the map compares it: lower case, no \".dll\", no last \"-N\""
    (let* ((low (string-downcase name))
           (low (if (and (> (length low) 4) (string= ".dll" low :start2 (- (length low) 4)))
                    (subseq low 0 (- (length low) 4)) low))
           (dash (position #\- low :from-end t)))
      (if dash (subseq low 0 dash) low)))

  (defun w32-apiset-table ()
    "hash table mapping each stripped API-set name to its first host DLL"
    (let ((tab (make-hash-table :test #'equal)))
      (maphash (lambda (k hosts)
                 (when hosts
                   (let ((s (w32-apiset-strip k)))
                     (unless (gethash s tab) (setf (gethash s tab) (first hosts))))))
               *win32-apisets*)
      tab))

  (defun w32-apiset-of (name &optional apiset-tab)
    "the host DLL of the API set NAME (with or without \".dll\"), NIL when it is not one"
    (let ((key (w32-apiset-strip name)))
      (if apiset-tab
          (gethash key apiset-tab)
          (let ((r nil))
            (maphash (lambda (k hosts) (when (and hosts (null r) (string= (w32-apiset-strip k) key)) (setq r (first hosts))))
                     *win32-apisets*)
            r))))

  (defun w32-forward-target (entry depth &optional apiset-tab ord-tab)
    "the function ENTRY's forward chain ends at (an entry with no :forward), NIL when a link is missing"
    (let ((fwd (getf entry :forward)))
      (cond ((null fwd) entry)
            ((> depth 16) nil)
            (t (let* ((dot (position #\. fwd :from-end t))
                      (dll (w32-dll-file (subseq fwd 0 dot)))
                      (dll (or (w32-apiset-of dll apiset-tab) dll))
                      (what (subseq fwd (1+ dot)))
                      (next (if (and (> (length what) 1) (char= (char what 0) #\#))
                                (let ((n (parse-integer what :start 1)))
                                  (if ord-tab
                                      (gethash (cons (string-downcase dll) n) ord-tab)
                                      (find-if (lambda (e) (eql (getf e :ordinal) n)) (win32-dll-exports dll))))
                                (win32-find-export dll what))))
                 (and next (eq (getf next :kind) :function) (w32-forward-target next (1+ depth) apiset-tab ord-tab)))))))

  (defun w32-names-p (sym form)
    (cond ((eq form sym) t) ((consp form) (or (w32-names-p sym (car form)) (w32-names-p sym (cdr form)))) (t nil)))

  (defun w32-wide-p (type) (and (member type '(:u64 :i64 :f64)) t))

  (defun w32-arg-at (type place abi)
    "the form that reads an argument of TYPE at PLACE (HOOK-LAYOUT of ABI) as a u64"
    (let ((fbits (if (eq type :f32) 32 64)))
      (flet ((slot (ea) (let ((x `(mem-read 64 ,ea :le)))
                          (if (hook-float-p type) `(wrap ,fbits ,x) (hook-u64-arg type x))))
             (reg (n) `(cpu-reg ,n)))
        (ecase (nt-target-name)
          (:x64 (ecase (first place)
                  (:gpr (hook-u64-arg type (reg (x64-reg-of-place place))))
                  (:xmm `(wrap ,fbits (xmm ,(second place))))
                  (:stack (slot `(+ (cpu-sp) ,(+ 8 (* 8 (second place))))))))
          (:arm64 (ecase (first place)
                    (:r (hook-u64-arg type (reg (abi-reg-number abi (nth (second place) (abi-args abi :int))))))
                    (:f `(wrap ,fbits (cpu-vec ,(second place))))
                    (:stack (slot `(+ (cpu-sp) ,(second place))))))
          ;; 32-bit registers and stack words; the stack's are above the return address
          (:x86 (flet ((word (x) (if (eq type :isize) `(wrap 64 (sext 32 ,x)) (hook-u64-arg type x))))
                  (ecase (first place)
                    (:gpr (word (reg (abi-reg-number abi (nth (second place) (abi-args abi :int))))))
                    (:stack (let ((ea `(+ (cpu-sp) ,(+ 4 (second place)))))
                              (if (w32-wide-p type) `(mem-read 64 ,ea :le) (word `(mem-read 32 ,ea :le))))))))))))

  ;; ---- a 32-bit target: the arguments' widths, the bytes a callee pops, the bodies that fit

  ;; the Windows types behind :u64 and :i64 that are as wide as a pointer ([WINESRC] include/basetsd.h, windef.h,
  ;; winsock2.h: SOCKET, wincrypt.h: the HCRYPT handles), a signed one apart, and the ones of 64 bits
  (defparameter *w32-pointer-wide*
    '("DWORD_PTR" "UINT_PTR" "UINTPTR_T" "ULONG_PTR" "SIZE_T" "RSIZE_T" "KAFFINITY" "WPARAM" "SOCKET"
      "HCRYPTPROV" "HCRYPTKEY" "HCRYPTHASH"))
  (defparameter *w32-pointer-wide-signed* '("INT_PTR" "INTPTR_T" "LONG_PTR" "LPARAM" "LRESULT" "PTRDIFF_T" "SSIZE_T"))
  (defparameter *w32-64-wide*
    '("__INT64" "INT64" "UINT64" "LONGLONG" "ULONGLONG" "DWORD64" "DWORDLONG" "LONG64" "ULONG64" "INTMAX_T" "UINTMAX_T"
      "INT64_T" "UINT64_T" "LARGE_INTEGER" "ULARGE_INTEGER" "FILETIME" "LUID" "POINT" "SIZE"))

  (defun w32-spec-arg-p (name kind)
    "NAME is the one tools/winspec makes for an argument of Wine's spec kind KIND: KIND, then its number"
    (let ((s (symbol-name name)) (n (length kind)))
      (and (> (length s) n) (string= kind s :end2 n) (every #'digit-char-p (subseq s n)))))

  (defun w32-args32 (entry)
    "ENTRY's ((NAME TYPE) ...) in a 32-bit process, :UNKNOWN when one's width is not said"
    (let ((win (getf entry :win-args)) (out nil))
      (when (eq (getf entry :conv) :stub) (return-from w32-args32 :unknown))
      (loop for (name type) in (getf (getf entry :proto) :args) for i from 0
            do (cond
                 ((w32-spec-arg-p name "INT128-") (return-from w32-args32 :unknown))
                 ((w32-spec-arg-p name "INT64-") (push (list name :u64) out))
                 ((and (w32-spec-arg-p name "LONG") (member type '(:u64 :i64))) (push (list name :usize) out))
                 ((member type '(:u64 :i64))
                   (let* ((w (nth i win)) (s (if w (string-upcase (symbol-name w)) ""))
                          (s (if (and (> (length s) 4) (string= "WIN-" s :end2 4)) (subseq s 4) s)))
                     (flet ((in (l) (member s l :test #'string=)))
                       (cond ((in *w32-pointer-wide*) (push (list name :usize) out))
                             ((in *w32-pointer-wide-signed*) (push (list name :isize) out))
                             ((in *w32-64-wide*) (push (list name type) out))
                             (t (return-from w32-args32 :unknown))))))
                 ;; a structure by value: x64 passes its address, IA-32 the whole of it on the stack
                 ((and (eq type :addr) (not (w32-spec-arg-p name "PTR"))
                       (member (getf (gethash (nth i win) *win32-types*) :kind) '(:struct :union :unknown)))
                  (return-from w32-args32 :unknown))
                 (t (push (list name type) out))))
      (nreverse out)))

  (defun w32-args (entry) (if (= (nt-word) 64) (getf (getf entry :proto) :args) (w32-args32 entry)))

  (defconstant +w32-pop-unknown+ #xFFFF)
  (defun w32-pop-bytes (entry)
    "the argument bytes the function ENTRY takes off an IA-32 stack, +W32-POP-UNKNOWN+ when not known"
    (let ((args (w32-args32 entry)) (conv (getf entry :conv)))
      (cond ((eq conv :cdecl) 0)
            ((eq args :unknown) +w32-pop-unknown+)
            ;; where fastcall puts an argument of 64 bits is not said ([MSX86ABI] speaks of 32 bits or less)
            ((and (member conv '(:fastcall :thiscall)) (find-if #'w32-wide-p args :key #'second)) +w32-pop-unknown+)
            (t (loop for a in args for place in (hook-layout (nt-abi conv) args)
                     when (eq (first place) :stack) maximize (+ (second place) (if (w32-wide-p (second a)) 8 4)) into n
                     finally (return (or n 0)))))))

  ;; BY HAND (the issue of the multi-target win32): the functions of this area read and found to touch no structure of a 64-bit layout (their own
  ;; tables and blocks are not the program's to read). Wanted: every structure of the bodies a DEFINE-NT-STRUCT, and
  ;; this list gone
  (defparameter *w32-width-clean*
    '(w32-exit w32-get-last-error w32-set-last-error w32-get-last-status w32-set-last-status w32-set-ntstatus
      w32-ntstatus-to-dos w32-process-heap w32-heap-create w32-heap-destroy w32-heap-alloc w32-heap-free w32-heap-realloc
      w32-heap-size w32-heap-validate w32-heap-slot w32-teb thread-current thread-yield put-u32
      kb-get-std-handle kb-set-std-handle kb-console-idx kb-read-file kb-write-file kb-write-console-a kb-write-console-w
      kb-tls-alloc kb-tls-free kb-tls-get kb-tls-set kb-get-startup-info kb-galloc kb-gfree kb-grealloc kb-gsize
      kb-get-cmdline-a kb-sleep-ex
      cil-exe-main cil-dll-main cil-reverse-enter cil-host-com cil-hostfxr cil-coreclr fxr-pair cor-version-out
      cor-directory-out))
  (defparameter *w32-plain-ops*
    '(+ - * = /= < > <= >= logand logior logxor lognot ash ldb byte wrap sext min max if when unless progn not and or
      setq nt-ptr nt-set-ptr nt-fact nt-fact-word-bytes cpu-teb cpu-pc cpu-return-address))

  (defun w32-fits-p (form)
    "FORM, a body's, does nothing that depends on a 64-bit layout"
    (cond ((atom form) t)
          ((not (symbolp (first form))) nil)
          ((member (first form) '(quote declare nt-at)) t)
          ((member (first form) '(let let*))
           (and (every (lambda (b) (or (atom b) (every #'w32-fits-p (rest b)))) (second form)) (every #'w32-fits-p (cddr form))))
          ((eq (first form) 'cond) (every (lambda (c) (every #'w32-fits-p c)) (rest form)))
          ;; an access at an offset the target gives
          ((member (first form) '(mem-read mem-write)) (and (w32-names-p 'nt-at form) (every #'w32-fits-p (rest form))))
          ((or (member (first form) *w32-plain-ops*) (member (first form) *w32-width-clean*)) (every #'w32-fits-p (rest form)))
          (t nil)))

  (defun w32-bound-p (entry)
    "ENTRY has a body that runs on the build's target"
    (and (getf entry :body)
         (or (= (nt-word) 64)
             (and (not (eq (w32-args32 entry) :unknown))
                  (/= (w32-pop-bytes entry) +w32-pop-unknown+)
                  (not (hook-float-p (getf (getf entry :proto) :ret)))       ; ST0: the x87's stack is not pushed here
                  (every #'w32-fits-p (getf entry :body))))))

  (defun w32-body-defun (sym entry)
    "the DEFUN of the function ENTRY's body: its arguments bound, its result in the integer or the vector result register"
    (let* ((proto (getf entry :proto)) (args (w32-args entry)) (ret (getf proto :ret)) (abi (nt-abi (getf entry :conv)))
           (raw-body (getf entry :body))
           (body (loop for tail on raw-body
                       unless (and (consp (car tail)) (eq (caar tail) 'declare))
                         return tail))
           (bound (loop for a in args for place in (hook-layout abi args)
                        unless (and (eq (first place) :stack) (not (w32-names-p (first a) body)))
                          collect (list (first a) (w32-arg-at (second a) place abi))))
           (vars (mapcar #'first bound)))
      `(defun ,sym ()
         (let ,bound
           (declare (type u64 ,@vars) (ignorable ,@vars))
           ,(cond ((member ret '(:f32 :f64))
                   (let ((v `(wrap ,(if (eq ret :f32) 32 64) (progn ,@body))))
                     (if (eq (nt-target-name) :x64) `(setf (xmm 0) ,v) `(cpu-set-vec 0 ,v))))
                  ((eq ret :void) `(progn ,@body nil))
                  (t `(let ((v (wrap 64 (progn ,@body))))
                        (when (= *cpu-rip-set* 0)
                          (cpu-set-ret v)
                          ;; [MSX86ABI]: a result of 64 bits is in EDX:EAX
                          ,@(when (and (eq (nt-target-name) :x86) (w32-wide-p ret)) `((cpu-set-reg 2 (ash v -32))))))))
           nil))))

  (defun w32-fnv-string (s) (fnv-of +fnv-basis+ (map 'list #'char-code (string-downcase s)))))

;;; ---- the HLE's state ------------------------------------------------------------------------------

(declaim (type (simple-array u64 (#.+hle-max+)) *w32-fn-dll* *w32-fn-name*)
         (type (simple-array u32 (#.+hle-max+)) *w32-fn-ordinal*)
         (type (simple-array u64 (#.+hle-max+)) *w32-fn-calls*)
         (type u8 *w32-log*))
(defparameter *w32-fn-dll* (make-array +hle-max+ :element-type 'u64 :initial-element 0))   ; the DLL's name, 0: none yet
(defparameter *w32-fn-name* (make-array +hle-max+ :element-type 'u64 :initial-element 0))  ; the name, 0: by ordinal
(defparameter *w32-fn-ordinal* (make-array +hle-max+ :element-type 'u32 :initial-element 0))
(defparameter *w32-fn-calls* (make-array +hle-max+ :element-type 'u64 :initial-element 0))
(defparameter *w32-log* 0)       ; 1: every call of a virtual DLL's function

(defun hle-bound (index dll name ordinal)
  "the names the first import bound to INDEX gave, kept for its messages"
  (declare (type u32 index ordinal) (type u64 dll name))
  (when (= (aref *w32-fn-dll* index) 0)
    (setf (aref *w32-fn-dll* index) dll (aref *w32-fn-name* index) name (aref *w32-fn-ordinal* index) ordinal))
  nil)

(defun hle-name (index)
  (declare (type u32 index))
  (let ((dll (aref *w32-fn-dll* index)) (name (aref *w32-fn-name* index)))
    (cond ((= dll 0) (say-on 0 "#" (udec index)))
          ((= name 0) (say-on 0 (text dll (cstr-len dll 256)) "!#" (udec (aref *w32-fn-ordinal* index))))
          (t (say-on 0 (text dll (cstr-len dll 256)) "!" (text name (cstr-len name 256))))))
  nil)

(defmacro w32-say-call (what index)
  "a line: WHAT (a literal), the function INDEX's name, its first four arguments (words) and its return address"
  `(progn
     (host-write-string ,what) (hle-name ,index)
     (say 0 " (" (hex (cpu-arg 0) 1) ", " (hex (cpu-arg 1) 1) ", " (hex (cpu-arg 2) 1) ", " (hex (cpu-arg 3) 1) ") from "
          (hex (cpu-return-address) 1))))

;;; ---- the dispatch ---------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun w32-function-order ()
    "the virtual DLLs' functions -> (values FUNCS TARGETS ORDERED INDEX): every function export in the order
     read, the entry each one's forward chain ends at, the targets that get a thunk (the ones with a body
     first, then on a 32-bit target the ones whose body does not fit it) and a table from a target to its thunk's index. The dispatch and the DLL images (vdll.lisp) share it"
    (let* ((entries (mapcar (lambda (k) (gethash k *win32-exports*)) (reverse *win32-export-order*)))
           (apiset-tab (w32-apiset-table))
           (ord-tab (let ((tab (make-hash-table :test #'equal)))
                      (dolist (e entries tab)
                        (let ((o (getf e :ordinal)))
                          (when o
                            (let ((k (cons (string-downcase (getf e :dll)) o)))
                              (unless (gethash k tab) (setf (gethash k tab) e))))))))
           (funcs (remove-if-not (lambda (e) (eq (getf e :kind) :function)) entries))
           (targets (mapcar (lambda (e) (or (w32-forward-target e 0 apiset-tab ord-tab) e)) funcs))
           ;; O(N) eq-deduplication keeping the last occurrence, matching (remove-duplicates targets :test #'eq)
           (own (let ((seen (make-hash-table :test #'eq)) (out nil))
                  (dolist (e (reverse targets) out)
                    (unless (gethash e seen)
                      (setf (gethash e seen) t)
                      (push e out)))))
           (bodied (remove-if-not #'w32-bound-p own))
           (ordered (append bodied (remove-if (lambda (e) (or (null (getf e :body)) (w32-bound-p e))) own)
                            (remove-if (lambda (e) (getf e :body)) own)))
           (index (make-hash-table :test #'eq)))
      (when (> (length ordered) +hle-max+)
        (error "~D functions of the virtual DLLs: more than the ~D thunks (params.lisp's +hle-max+)"
               (length ordered) +hle-max+))
      (loop for e in ordered for i from 0 do (setf (gethash e index) i))
      (values funcs targets ordered index))))

(defmacro define-win32-dispatch ()
  (multiple-value-bind (funcs targets ordered index) (w32-function-order)
  (let* ((bodied (remove-if-not #'w32-bound-p ordered))
         (refused (- (count-if (lambda (e) (getf e :body)) ordered) (length bodied)))
         (keys nil) (dll-keys nil) (sets nil) (hosts nil))
    (loop for e in funcs for target in targets
          do (let ((i (gethash target index)) (dll (getf e :dll)))
               (unless (getf e :noname) (push (cons (import-key-of dll (getf e :name)) i) keys))
               (when (getf e :ordinal) (push (cons (ordinal-key-of dll (getf e :ordinal)) i) keys))))
    (setq keys (sort keys (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))
    (let ((uniq nil) (prev nil))
      (dolist (k keys)
        (unless (and prev (= (car k) (car prev)) (= (cdr k) (cdr prev)))
          (push k uniq)
          (setq prev k)))
      (setq keys (nreverse uniq)))
    (loop for (a b) on keys
          when (and b (= (car a) (car b))) do (error "win32: two functions have the key ~X" (car a)))
    (let ((seen-dll (make-hash-table)))
      (dolist (d *win32-dlls*)
        (let ((dk (dll-key-of (first d))))
          (unless (gethash dk seen-dll)
            (setf (gethash dk seen-dll) t)
            (push dk dll-keys)))))
    (setq dll-keys (sort dll-keys #'<))
    ;; the API-set map: the stripped name's key -> its host's file name (an index of HOSTS)
    (let ((host-idx (make-hash-table :test #'equal))
          (host-rev nil)
          (host-n 0)
          (seen-set (make-hash-table)))
      (maphash (lambda (k hs)
                 (when hs
                   (let* ((h (string-downcase (first hs)))
                          (hi (or (gethash h host-idx)
                                  (prog1 host-n
                                    (setf (gethash h host-idx) host-n)
                                    (push h host-rev)
                                    (incf host-n))))
                          (sk (w32-fnv-string (w32-apiset-strip k))))
                     (unless (gethash sk seen-set)
                       (setf (gethash sk seen-set) t)
                       (push (cons sk hi) sets)))))
               *win32-apisets*)
      (setq hosts (nreverse host-rev)))
    (setq sets (sort sets #'< :key #'car))
    (let* ((syms (loop for e in bodied
                       collect (intern (format nil "W32/~A!~A" (string-upcase (getf e :dll)) (string-upcase (getf e :name)))
                                       :os.win32)))
           (blob (loop for h in hosts append (append (map 'list #'char-code h) (list 0))))
           (offs (let ((o 0)) (loop for h in hosts collect (prog1 o (incf o (1+ (length h))))))))
      `(progn
         ,@(loop for e in bodied for s in syms collect (w32-body-defun s e))
         (defconstant w32-function-count ,(length ordered))
         (defconstant w32-body-count ,(length bodied))
         (defconstant w32-refused-end ,(+ (length bodied) refused))      ; bodies of another width: none at 64 bits
         ,@(when (eq (nt-target-name) :x86)
             `((declaim (type (simple-array (unsigned-byte 16) (,(length ordered))) *w32-fn-pop*))
               (defparameter *w32-fn-pop* (make-array ,(length ordered) :element-type '(unsigned-byte 16)
                                                      :initial-contents ',(mapcar #'w32-pop-bytes ordered)))))
         (defconstant w32-key-count ,(length keys))
         (declaim (type (simple-array u64 (,(length keys))) *w32-key-sorted*)
                  (type (simple-array u32 (,(length keys))) *w32-key-index*)
                  (type (simple-array u64 (,(length dll-keys))) *w32-dll-keys*)
                  (type (simple-array u64 (,(max 1 (length sets)))) *w32-set-keys*)
                  (type (simple-array u32 (,(max 1 (length sets)))) *w32-set-host*)
                  (type (simple-array u8 (,(max 1 (length blob)))) *w32-host-names*)
                  (type (simple-array u32 (,(max 1 (length offs)))) *w32-host-offset*))
         (defparameter *w32-key-sorted* (make-array ,(length keys) :element-type 'u64 :initial-contents ',(mapcar #'car keys)))
         (defparameter *w32-key-index* (make-array ,(length keys) :element-type 'u32 :initial-contents ',(mapcar #'cdr keys)))
         (defparameter *w32-dll-keys* (make-array ,(length dll-keys) :element-type 'u64 :initial-contents ',dll-keys))
         (defparameter *w32-set-keys* (make-array ,(max 1 (length sets)) :element-type 'u64
                                                  :initial-contents ',(or (mapcar #'car sets) '(0))))
         (defparameter *w32-set-host* (make-array ,(max 1 (length sets)) :element-type 'u32
                                                  :initial-contents ',(or (mapcar #'cdr sets) '(0))))
         (defparameter *w32-host-names* (make-array ,(max 1 (length blob)) :element-type 'u8 :initial-contents ',(or blob '(0))))
         (defparameter *w32-host-offset* (make-array ,(max 1 (length offs)) :element-type 'u32 :initial-contents ',(or offs '(0))))
         (defconstant w32-set-count ,(length sets))
         (defun hle-resolve (key)
           (declare (type u64 key))
           (let ((lo 0) (hi w32-key-count) (r -1))
             (declare (type u32 lo hi) (type (signed-byte 32) r))
             (loop while (< lo hi)
                   do (let* ((mid (floor (+ lo hi) 2)) (x (aref *w32-key-sorted* mid)))
                        (cond ((= x key) (setq r (aref *w32-key-index* mid) lo hi))
                              ((< x key) (setq lo (1+ mid)))
                              (t (setq hi mid)))))
             r))
         (defun hle-dll-p (dllh)
           (declare (type u64 dllh))
           (let ((lo 0) (hi ,(length dll-keys)) (r 0))
             (declare (type u32 lo hi) (type u8 r))
             (loop while (< lo hi)
                   do (let* ((mid (floor (+ lo hi) 2)) (x (aref *w32-dll-keys* mid)))
                        (cond ((= x dllh) (setq r 1 lo hi))
                              ((< x dllh) (setq lo (1+ mid)))
                              (t (setq hi mid)))))
             (= r 1)))
         (defun apiset-host (key)
           "the index of the API set's host whose stripped name has the key KEY, -1 when none"
           (declare (type u64 key))
           (let ((lo 0) (hi w32-set-count) (r -1))
             (declare (type u32 lo hi) (type (signed-byte 32) r))
             (loop while (< lo hi)
                   do (let* ((mid (floor (+ lo hi) 2)) (x (aref *w32-set-keys* mid)))
                        (cond ((= x key) (setq r (aref *w32-set-host* mid) lo hi))
                              ((< x key) (setq lo (1+ mid)))
                              (t (setq hi mid)))))
             r))
         (defun hle-boot ()
           (dotimes (i +hle-max+)
             (setf (aref *w32-fn-dll* i) 0 (aref *w32-fn-name* i) 0 (aref *w32-fn-ordinal* i) 0 (aref *w32-fn-calls* i) 0))
           (w32-state-reset)
           nil)
         (defun hle-call (index)
           (declare (type u32 index))
           (setf (aref *w32-fn-calls* index) (wrap 64 (+ (aref *w32-fn-calls* index) 1)))
           (when (or (= *w32-log* 1) (>= *fmt-verbose* 3)) (w32-say-call "win32: " index))
           ,@(when (> refused 0)
               `((when (and (>= index w32-body-count) (< index w32-refused-end))
                   (w32-say-call "win32: written for 64-bit programs only: " index)
                   (setq *cpu-stopped* 1 *exit-code* 1)
                   (return-from hle-call nil))))
           (if (>= index w32-body-count)
               (progn
                 (setq *hle-todo-calls* (+ *hle-todo-calls* 1))
                 (when (and (= (aref *w32-fn-calls* index) 1) (>= *fmt-verbose* 1)) (w32-say-call "win32: stub " index))
                 (cpu-set-ret 0))
               (case index
                 ,@(loop for s in syms for i from 0 collect `(,i (,s)))
                 (otherwise nil)))
           (nt-case (:x86 (let ((n (aref *w32-fn-pop* index)))
                            (declare (type (unsigned-byte 16) n))
                            (when (= n +w32-pop-unknown+)
                              (w32-say-call "win32: its argument bytes are not known: " index)
                              (setq *cpu-stopped* 1 *exit-code* 1))
                            (setq *cpu-callee-pop* n)))
                    (t nil))
           nil))))))

;;; ---- the API-set map and the DLL names ---------------------------------------------------------------

(defun apiset-p (ea len)
  "the LEN bytes at EA name an API set: they begin with \"api-\" or \"ext-\""
  (declare (type u64 ea) (type u32 len))
  (or (lower-prefix-p ea len "api-") (lower-prefix-p ea len "ext-")))

(defun apiset-stripped-len (ea len)
  "the length of the API set's name at EA as the map compares it: no \".dll\", no last \"-N\""
  (declare (type u64 ea) (type u32 len))
  (let ((n len) (dash 0))
    (declare (type u32 n dash))
    (when (and (>= n 4) (= (mem-read 8 (+ ea n -4)) 46) (= (lower-byte (+ ea n -3)) 100)
               (= (lower-byte (+ ea n -2)) 108) (= (lower-byte (+ ea n -1)) 108))
      (setq n (- n 4)))
    (dotimes (i n) (when (= (mem-read 8 (+ ea i)) 45) (setq dash i)))
    (if (> dash 0) dash n)))

(defun apiset-host-of (ea len)
  "the index of the host of the API set named by the LEN bytes at EA, -1 when it is none the map has"
  (declare (type u64 ea) (type u32 len))
  (if (apiset-p ea len)
      (let ((h +fnv-basis+))
        (declare (type u64 h))
        (dotimes (i (apiset-stripped-len ea len)) (setq h (fnv-step h (lower-byte (+ ea i)))))
        (apiset-host h))
      -1))

(defun host-name-hash (k)
  (declare (type u32 k))
  (let ((h +fnv-basis+) (o (aref *w32-host-offset* k)))
    (declare (type u64 h) (type u32 o))
    (loop while (/= (aref *w32-host-names* o) 0)
          do (setq h (fnv-step h (aref *w32-host-names* o)) o (1+ o)))
    h))

(defun dll-hash (ea len)
  "the key of the DLL name of LEN bytes at EA: its API set's host's, or its own name's in lower case"
  (declare (type u64 ea) (type u32 len))
  (let ((k (apiset-host-of ea len)))
    (if (>= k 0)
        (host-name-hash (wrap 32 k))
        (let ((h +fnv-basis+))
          (declare (type u64 h))
          (dotimes (i len) (setq h (fnv-step h (lower-byte (+ ea i)))))
          h))))

(defun dll-file-name (ea len dst)
  "the file name of the DLL named by the LEN bytes at EA (its API set's host, or itself; lower case) written
   at DST, NUL-ended -> its length"
  (declare (type u64 ea) (type u32 len dst))
  (let ((k (apiset-host-of ea len)) (n 0))
    (declare (type u32 n))
    (if (>= k 0)
        (let ((o (aref *w32-host-offset* k)))
          (declare (type u32 o))
          (loop while (/= (aref *w32-host-names* (+ o n)) 0)
                do (mem-write 8 (+ dst n) (aref *w32-host-names* (+ o n))) (setq n (1+ n))))
        (progn (dotimes (i len) (mem-write 8 (+ dst i) (lower-byte (+ ea i))))
               (setq n len)))
    (mem-write 8 (+ dst n) 0)
    n))
