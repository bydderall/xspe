;;;; process.lisp - a Windows process: the program and its DLLs loaded, the PEB, the TEB, the main thread.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (w32-load-program) loads the PE32+ executable the command line names (module 0), then the
;;;; DLLs it needs (LOAD-DLL: an override, a virtual DLL, the program's directory; dlls.lisp),
;;;; each loaded DLL's own the same way, then binds every module's imports -> FMT-OK or a
;;;; negative code. (w32-start) makes the process's blocks and its main thread and starts it:
;;;;
;;;; (the offsets said here are x64's; the code asks the NT target's, target.lisp)
;;;;
;;;; - the PEB: ImageBaseAddress (10h), ProcessParameters (20h),
;;;;   NumberOfProcessors (B8h) 1, OSMajorVersion (118h) 10, OSMinorVersion 0, OSBuildNumber
;;;;   19045, OSPlatformId 2 (VER_PLATFORM_WIN32_NT): Windows 10 22H2 *(unverified: the build
;;;;   number from memory)*;
;;;; - RTL_USER_PROCESS_PARAMETERS, normalized (Flags 1: its strings' Buffers are addresses):
;;;;   CurrentDirectory (38h) "C:\", ImagePathName (60h) "C:\" and the file's name, CommandLine
;;;;   (70h) the image path (quoted when it has a space), a space and --args, Environment (80h)
;;;;   empty, UTF-16LE: a byte of the command line is one character (Latin-1; UTF-8 is not
;;;;   decoded yet);
;;;; - the main thread's TEB: NT_TIB's StackBase (08h), StackLimit (10h), Self (30h), ClientId
;;;;   (40h: the process 10h, the thread 14h), ThreadLocalStoragePointer (58h) the slot array, its
;;;;   blocks the modules' TLS templates ([PECOFF] the TLS directory), Peb (60h),
;;;;   DeallocationStack (1478h); the CPU finds it as the target's Windows does (GS on x64);
;;;; - each module's TLS callbacks and DllMain (DLL_PROCESS_ATTACH), the last loaded first, then
;;;;   the executable's entry with the exit thunk as its return address: when it returns, the
;;;;   program exits with its EAX as the code.

(in-package :os.win32)

(declaim (type u32 *opt-dll-dir* *opt-dll-override* *opt-args* *opt-wine-debug* *prog-path* *prog-len* *prog-dir-len*))
(defparameter *opt-dll-dir* #xFFFFFFFF)       ; --dll-dir: the argument's index, #xFFFFFFFF none
(defparameter *opt-dll-override* #xFFFFFFFF)  ; --dll-override
(defparameter *opt-args* #xFFFFFFFF)          ; --args
(defparameter *opt-wine-debug* #xFFFFFFFF)    ; --wine-debug
(defparameter *prog-path* 0)                  ; the executable's host path (+buf-base+)
(defparameter *prog-len* 0)
(defparameter *prog-dir-len* 0)               ; its directory's length, the last slash's index

(defconstant +pid+ #x10)
(defconstant +main-tid+ #x14)

;;; ---- the files ----------------------------------------------------------------------------------

(defun host-file-exists-p (path len)
  (declare (type u32 path len))
  (let ((h (host-file-open path len)))
    (when (>= h 0) (host-file-close h))
    (>= h 0)))

(declaim (notinline cil-image-load))
(defun cil-image-load (path len)
  "PE-LOAD; src/os/win32/cil defines it again and finds the managed images (a COM descriptor directory)"
  (declare (type u32 path len))
  (pe-load path len))

(defun load-image (path len)
  "the PE32+ image of the host file named by the LEN bytes at PATH loaded -> its module, or a negative code;
   the staging area made empty again"
  (declare (type u32 path len))
  (stage-reset)
  (let ((r (cil-image-load path len)))
    (stage-reset)
    r))

(defun arg-item (i k sep dst)
  "item K (from 0) of command-line argument I split at the byte SEP, written at DST -> its length, -1 when
   there is none; when SEP is #\\:, a Windows drive prefix X:\\ or X:/ stays literal"
  (declare (type u32 i k sep dst))
  (let* ((all (+ dst 1024)) (n (host-arg i all 1024)) (lim (if (> n 0) (wrap 32 n) 0))
         (item 0) (cur 0) (len 0) (r -1))
    (declare (type u32 lim item cur len) (type (signed-byte 32) n r))
    (dotimes (j lim)
      (let* ((c (mem-read 8 (+ all j)))
             (drive-colon
               (and (= sep 58) (= c 58) (= cur 1) (< (1+ j) lim)
                    (let ((prv (mem-read 8 (- (+ all j) 1)))
                          (nxt (mem-read 8 (+ all j 1))))
                      (and (or (and (>= prv 65) (<= prv 90))
                               (and (>= prv 97) (<= prv 122)))
                           (or (= nxt 92) (= nxt 47)))))))
        (cond ((and (= c sep) (not drive-colon))
               (when (= item k) (setq r len))
               (setq item (1+ item) cur 0 len 0))
              (t
               (setq cur (1+ cur))
               (when (= item k)
                 (mem-write 8 (+ dst len) c)
                 (setq len (1+ len)))))))
    (when (and (> n 0) (= item k)) (setq r len))
    r))

(defun override-p (name len)
  "the DLL file NAME (LEN bytes) is overridden: there is a --dll-dir, and --dll-override is absent, \"all\",
   or names it among its names split by \",\" (case ignored), and no name \"-NAME\" among them keeps it virtual"
  (declare (type u32 name len))
  (cond ((= *opt-dll-dir* #xFFFFFFFF) nil)
        ((= *opt-dll-override* #xFFFFFFFF) t)
        (t (let ((buf (+ +buf-base+ #x8000)) (k 0) (hit 0) (out 0) (more 1) (h (dll-hash name len)))
             (declare (type u32 k) (type u8 hit out more))
             (loop while (= more 1)
                   do (let ((n (arg-item *opt-dll-override* k 44 buf)))
                        (cond ((< n 0) (setq more 0))
                              ((and (= n 3) (lower-prefix-p buf 3 "all")) (setq hit 1))
                              ((and (> n 1) (= (mem-read 8 buf) 45) (= (dll-hash (1+ buf) (wrap 32 (1- n))) h))
                               (setq out 1))
                              ((= (dll-hash buf (wrap 32 n)) h) (setq hit 1)))
                        (setq k (1+ k))))
             (and (= hit 1) (= out 0))))))

(defun load-dll (name len)
  "the DLL file NAME (LEN bytes, lower case) loaded from an override directory when it is overridden, else,
   when no virtual DLL has its name, from the program's directory -> its module, -1 when none"
  (declare (type u32 name len))
  (let ((path (+ +buf-base+ #x4000)) (r -1))
    (declare (type (signed-byte 32) r))
    (when (override-p name len)
      (let ((k 0) (more 1))
        (declare (type u32 k) (type u8 more))
        (loop while (and (= more 1) (< r 0))
              do (let ((n (arg-item *opt-dll-dir* k 58 path)))
                   (if (< n 0)
                       (setq more 0)
                       (progn
                         (mem-write 8 (+ path n) 47)
                         (guest-move (+ path n 1) name len)
                         (when (and (> n 0)
                                    (/= (host-file-confined-p path (wrap 32 n) path (+ (wrap 32 n) 1 len)) 0)
                                    (host-file-exists-p path (+ n 1 len)))
                           (setq r (load-image path (+ n 1 len)))
                           (say 1 "win32: " (text name len) " from " (text path (+ n 1 len)) " (an override)"))))
                   (setq k (1+ k))))))
    (when (and (< r 0) (> *prog-dir-len* 0) (not (hle-dll-p (dll-hash name len))))
      (guest-move path *prog-path* *prog-dir-len*)
      (mem-write 8 (+ path *prog-dir-len*) 47)
      (guest-move (+ path *prog-dir-len* 1) name len)
      (when (and (/= (host-file-confined-p *prog-path* *prog-dir-len* path (+ *prog-dir-len* 1 len)) 0)
                 (host-file-exists-p path (+ *prog-dir-len* 1 len)))
        (setq r (load-image path (+ *prog-dir-len* 1 len)))))
    (when (>= r 0) (load-deps-of (wrap 32 r)))
    r))

(defun load-deps-of (m)
  "the DLLs module M imports that no module is yet, loaded (LOAD-DLL)"
  (declare (type u32 m))
  (do-imports (m dll lookup iat)
    (let* ((n (cstr-len dll 256)) (dllh (dll-hash dll n)))
      (when (and (< (module-of-key dllh) 0) (< *mod-count* +max-modules+))
        (let* ((name (+ +buf-base+ (* 256 (+ 64 (logand *mod-count* 63))))) (len (dll-file-name dll n name)))
          (load-dll name len))))))

(defun export-forward (m at)
  "the address the forwarder string at AT (\"DLL.name\" or \"DLL.#ordinal\") of module M names: the export of
   a loaded module (loaded now when it is not yet), else the virtual DLL's thunk; 0 when neither has it"
  (declare (type u32 m) (type u64 at) (ignorable m))
  (let* ((s at) (n (cstr-len s 512)) (dot 0) (dll (+ +buf-base+ #x6000)) (file (+ +buf-base+ #x6200)))
    (declare (type u32 dot))
    (dotimes (i n) (when (= (mem-read 8 (+ s i)) 46) (setq dot i)))
    (guest-move dll s dot)
    ;; the DLL part and ".dll"
    (mem-write 8 (+ dll dot) 46) (mem-write 8 (+ dll dot 1) 100) (mem-write 8 (+ dll dot 2) 108)
    (mem-write 8 (+ dll dot 3) 108) (mem-write 8 (+ dll dot 4) 0)
    (let* ((dn (+ dot 4)) (dllh (dll-hash dll dn)) (name (+ s dot 1)) (by-ord (= (mem-read 8 name) 35))
           (ordinal 0) (owner (module-of-key dllh)) (a 0))
      (declare (type u32 ordinal) (type u64 a))
      (when by-ord
        (loop for i from 1 below (- n dot 1)
              do (setq ordinal (wrap 32 (+ (* ordinal 10) (- (mem-read 8 (+ name i)) 48))))))
      (when (and (< owner 0) (< *mod-count* +max-modules+))
        (let ((fl (dll-file-name dll dn file)))
          (when (>= (load-dll file fl) 0) (setq owner (module-of-key dllh)))))
      (when (>= owner 0) (setq a (export-find (wrap 32 owner) (if by-ord 0 name) ordinal)))
      (if (/= a 0)
          a
          (let ((k (hle-resolve (if by-ord (ordinal-hash dllh ordinal) (name-hash dllh name (cstr-len name 256))))))
            (cond ((>= k 0)
                   (hle-bound (wrap 32 k) dll (if by-ord 0 name) ordinal)
                   (+ +thunk-base+ (* 16 k)))
                  (t (say 1 "win32: the forward " (text s n) " names nothing loaded or virtual")
                     0)))))))

;;; ---- the program --------------------------------------------------------------------------------

(defun w32-set-prog-path (image)
  "read the executable path from command-line argument IMAGE into *PROG-PATH* (+BUF-BASE+);
   prepend './' when it has no directory separator so *PROG-DIR-LEN* > 0 -> length, or <= 0"
  (declare (type u32 image))
  (setq *prog-path* +buf-base+)
  (let ((n (host-arg image +buf-base+ 3998)))
    (if (<= n 0)
        n
        (progn
          (setq *prog-dir-len* 0)
          (mem-write 8 (+ +buf-base+ n) 0)
          (let ((has-slash 0))
            (declare (type u8 has-slash))
            (dotimes (i (wrap 32 n))
              (let ((c (mem-read 8 (+ +buf-base+ i))))
                (when (or (= c 47) (= c 92)) (setq *prog-dir-len* i has-slash 1))))
            (if (= has-slash 0)
                (progn
                  (dotimes (k (wrap 32 (1+ n)))
                    (let ((j (wrap 32 (- n k))))
                      (mem-write 8 (+ +buf-base+ j 2) (mem-read 8 (+ +buf-base+ j)))))
                  (mem-write 8 +buf-base+ 46)
                  (mem-write 8 (+ +buf-base+ 1) 47)
                  (setq *prog-len* (wrap 32 (+ n 2)) *prog-dir-len* 1))
                (setq *prog-len* (wrap 32 n))))
          *prog-len*))))

(defun w32-load-program (image)
  "the executable command-line argument IMAGE names, its DLLs, their imports bound -> FMT-OK or a negative code"
  (declare (type u32 image))
  (pe-reset)
  (hle-boot)
  (stage-reset)
  (let ((n (w32-set-prog-path image)))
    (if (<= n 0)
        fmt-e-io
        (let ((r (load-image +buf-base+ *prog-len*)))
          (cond
            ((< r 0) r)
            ((wine-ntdll-p) (wine-load))
            (t
              (let ((m 0))
                (declare (type u32 m))
                (load-deps-of 0)
                (loop while (< m *mod-count*) do (pe-link m) (setq m (1+ m)))
                (dotimes (k *mod-count*) (vm-note-image (aref *mod-base* k) (aref *mod-size* k)))
                (say 1 "win32: " (udec *mod-count*) " modules; imports: " (udec *link-module*) " from modules, "
                     (udec *link-hle*) " virtual, " (udec *link-unknown*) " unknown (" (udec *unk-count*) " functions)")
                fmt-ok)))))))

;;; ---- the process's blocks -------------------------------------------------------------------------

(declaim (type u32 *pstr-top*))
(defparameter *pstr-top* +pstr-base+)

(defun ustr-set (at buf bytes)
  "the UNICODE_STRING at AT: BYTES bytes at BUF (a NUL after them, outside its Length)"
  (declare (type u32 at buf bytes))
  (mem-write 16 at bytes :le)
  (mem-write 16 (+ at 2) (+ bytes 2) :le)
  (nt-set-ptr (+ at (nt-at :ustr :buffer)) buf))

(defun pstr-widen (src n)
  "N bytes at SRC as UTF-16LE characters at the next free place of the parameters' strings -> its address"
  (declare (type u32 src n))
  (let ((at *pstr-top*))
    (dotimes (i n) (mem-write 16 (+ at (* 2 i)) (mem-read 8 (+ src i)) :le))
    (mem-write 16 (+ at (* 2 n)) 0 :le)
    (setq *pstr-top* (wrap 32 (align-up (+ at (* 2 n) 2) 16)))
    at))

(defun w32-image-path (dst)
  "\"C:\\\" and the executable's file name at DST -> its length"
  (declare (type u32 dst))
  (let ((n (- *prog-len* *prog-dir-len* 1)))
    (mem-write 8 dst 67) (mem-write 8 (1+ dst) 58) (mem-write 8 (+ dst 2) 92)
    (guest-move (+ dst 3) (+ *prog-path* *prog-dir-len* 1) n)
    (+ n 3)))

;; the variables of a logged-in user's process, in the order of their names, as Windows keeps them. The directories are
;; VOLUME-OPEN's (file.lisp); the system's own are the registry's (reg.lisp, Session Manager\Environment)
(defmacro put-environment (at)
  "the environment as NAME=VALUE texts, a NUL after each, at the variable AT, which moves past them"
  `(progn
     ,@(loop for v in `("ALLUSERSPROFILE=C:\\ProgramData" "APPDATA=C:\\users\\user\\AppData\\Roaming"
                        "CommonProgramFiles=C:\\Program Files\\Common Files" "COMPUTERNAME=XSPE"
                        "ComSpec=C:\\windows\\system32\\cmd.exe" "HOMEDRIVE=C:" "HOMEPATH=\\users\\user"
                        "LOCALAPPDATA=C:\\users\\user\\AppData\\Local" "NUMBER_OF_PROCESSORS=1" "OS=Windows_NT"
                        "PATH=C:\\windows\\system32;C:\\windows" "PATHEXT=.COM;.EXE;.BAT;.CMD"
                        ,(format nil "PROCESSOR_ARCHITECTURE=~A"
                                 (ecase (nt-target-name) (:x64 "AMD64") (:x86 "x86") (:arm64 "ARM64") (:ia64 "IA64")
                                   (:mips "MIPS") (:powerpc "PPC")))
                        "ProgramData=C:\\ProgramData" "ProgramFiles=C:\\Program Files" "PUBLIC=C:\\users\\Public"
                        "SystemDrive=C:" "SystemRoot=C:\\windows" "TEMP=C:\\users\\user\\AppData\\Local\\Temp"
                        "TMP=C:\\users\\user\\AppData\\Local\\Temp" "USERDOMAIN=XSPE" "USERNAME=user"
                        "USERPROFILE=C:\\users\\user" "windir=C:\\windows")
             collect `(progn (setq ,at (+ ,at (put-literal ,at ,v))) (mem-write 8 ,at 0) (setq ,at (+ ,at 1))))))

;;; Wine's ntdll and every DLL of it ask for a debug channel's classes in a table the loader leaves at the PEB plus two
;;; pages (64-bit) or one (32-bit): entries of 16 bytes, a byte of classes and a name of 15, sorted by name; the entry with
;;; no name ends it and has the classes of every other channel ([WINE1118] dlls/ntdll/thread.c, init_options;
;;; include/wine/debug.h, __wine_debug_channel).

(defconstant +dbg-entry+ 16)
(defconstant +dbg-max+ 255 "the entries of a page, less the last")
(defconstant +dbg-default+ #b0011 "fixme (bit 0) and err (bit 1); warn is bit 2, trace bit 3")

(defun debug-table () (+ +peb-base+ (* #x1000 (floor (nt-fact-word-bytes) 4))))

(defmacro guest-literal-p (ea n text)
  "the N bytes at EA are TEXT"
  (let ((a (gensym "A")))
    `(let ((,a ,ea))
       (declare (type u64 ,a))
       (and (= ,n ,(length text))
            ,@(loop for c across text for k from 0 collect `(= (mem-read 8 (+ ,a ,k)) ,(char-code c)))))))

(defun debug-class (ea n)
  "the class of the N bytes at EA as a bit, 0 when it is none"
  (declare (type u64 ea) (type u32 n))
  (cond ((guest-literal-p ea n "fixme") 1)
        ((guest-literal-p ea n "err") 2)
        ((guest-literal-p ea n "warn") 4)
        ((guest-literal-p ea n "trace") 8)
        (t 0)))

(defun debug-name-order (a b n)
  "the order of the entry name at A and the N bytes at B: -1, 0 or 1"
  (declare (type u64 a b) (type u32 n))
  (dotimes (i (- +dbg-entry+ 1) 0)
    (let ((x (mem-read 8 (+ a i))) (y (if (< i n) (mem-read 8 (+ b i)) 0)))
      (declare (type u32 x y))
      (cond ((< x y) (return -1))
            ((> x y) (return 1))
            ((= x 0) (return 0))))))

(defun debug-channel (count name n clear set)
  "the channel of the N bytes at NAME with the classes CLEAR off and SET on, in the table of COUNT entries -> the count"
  (declare (type u64 name) (type u32 count n clear set))
  (let ((table (debug-table)) (at 0))
    (declare (type u64 table) (type u32 at))
    (loop while (and (< at count) (< (debug-name-order (+ table (* at +dbg-entry+) 1) name n) 0)) do (incf at))
    (let ((e (+ table (* at +dbg-entry+))))
      (declare (type u64 e))
      (cond ((and (< at count) (= (debug-name-order (+ e 1) name n) 0)))
            ((>= count +dbg-max+) (return-from debug-channel count))
            (t ;; the entries after it, the last with the default, go one up
               (loop for i of-type u32 from count downto at
                     do (let ((from (+ table (* i +dbg-entry+))))
                          (declare (type u64 from))
                          (dotimes (k 4) (mem-write 32 (+ from +dbg-entry+ (* 4 k)) (mem-read 32 (+ from (* 4 k)) :le) :le))))
               (guest-zero e +dbg-entry+)
               (mem-write 8 e (mem-read 8 (+ table (* (+ count 1) +dbg-entry+))))
               (guest-move (+ e 1) name n)
               (incf count)))
      (mem-write 8 e (logior (logandc2 (mem-read 8 e) clear) set)))
    count))

(defun debug-channels (text len)
  "the table made of the LEN bytes at TEXT, in the form of Wine's WINEDEBUG: [class]+channel or [class]-channel, split by
   commas; no class means all four, the channel `all' every channel that is not named -> the channels named"
  (declare (type u64 text) (type u32 len))
  (let ((count 0) (i 0) (table (debug-table)))
    (declare (type u32 count i) (type u64 table))
    (guest-zero table (* (+ +dbg-max+ 1) +dbg-entry+))
    (mem-write 8 table +dbg-default+)
    (loop while (< i len)
          do (let ((end i) (sign i))
               (declare (type u32 end sign))
               (loop while (and (< end len) (/= (mem-read 8 (+ text end)) 44)) do (incf end))
               (loop while (and (< sign end) (/= (mem-read 8 (+ text sign)) 43) (/= (mem-read 8 (+ text sign)) 45))
                     do (incf sign))
               (let* ((name (+ sign 1)) (n (if (< name end) (- end name) 0))
                      (class (if (= sign i) #b1111 (debug-class (+ text i) (- sign i)))))
                 (declare (type u32 name n class))
                 (when (and (> n 0) (< n (- +dbg-entry+ 1)) (/= class 0))
                   (let* ((on (= (mem-read 8 (+ text sign)) 43)) (set (if on class 0)) (clear (if on 0 class)))
                     (declare (type u32 set clear))
                     (if (guest-literal-p (+ text name) n "all")
                         (let ((e (+ table (* count +dbg-entry+))))
                           (mem-write 8 e (logior (logandc2 (mem-read 8 e) clear) set)))
                         (setq count (debug-channel count (+ text name) n clear set))))))
               (setq i (+ end 1))))
    count))

(defun w32-process-init ()
  "the PEB and the process parameters"
  (guest-zero +peb-base+ (- +pstr-end+ +peb-base+))
  (setq *pstr-top* +pstr-base+)
  (let* ((p +params-base+) (tmp (+ +buf-base+ #x8000)) (n (w32-image-path tmp)) (space 0))
    (declare (type u32 space))
    (nt-set-ptr (+ +peb-base+ (nt-at :peb :image-base)) (aref *mod-base* 0))
    (nt-set-ptr (+ +peb-base+ (nt-at :peb :params)) p)
    (mem-write 32 (+ +peb-base+ (nt-at :peb :processors)) 1 :le)
    (mem-write 32 (+ +peb-base+ (nt-at :peb :os-major)) 10 :le)
    (mem-write 32 (+ +peb-base+ (nt-at :peb :os-minor)) 0 :le)
    (mem-write 32 (+ +peb-base+ (nt-at :peb :os-build)) 19045 :le)
    (mem-write 32 (+ +peb-base+ (nt-at :peb :os-platform)) 2 :le)
    (mem-write 32 (+ p (nt-at :params :allocation-size)) #x1000 :le)
    (mem-write 32 (+ p (nt-at :params :size)) #x1000 :le)
    (mem-write 32 (+ p (nt-at :params :flags)) 1 :le)
    (ustr-set (+ p (nt-at :params :image-path)) (pstr-widen tmp n) (* 2 n))
    (ustr-set (+ p (nt-at :params :current-directory)) (pstr-widen tmp 3) 6)
    ;; the command line: the image path, quoted when it has a space, then --args
    (dotimes (i n) (when (= (mem-read 8 (+ tmp i)) 32) (setq space 1)))
    (let ((c (+ tmp #x1000)) (k 0))
      (declare (type u32 k))
      (when (= space 1) (mem-write 8 c 34) (setq k 1))
      (guest-move (+ c k) tmp n)
      (setq k (+ k n))
      (when (= space 1) (mem-write 8 (+ c k) 34) (setq k (1+ k)))
      (when (/= *opt-args* #xFFFFFFFF)
        (let ((a (host-arg *opt-args* (+ c k 1) 3000)))
          (when (> a 0) (mem-write 8 (+ c k) 32) (setq k (wrap 32 (+ k 1 a))))))
      (ustr-set (+ p (nt-at :params :command-line)) (pstr-widen c k) (* 2 k)))
    (let ((n (if (= *opt-wine-debug* #xFFFFFFFF) 0 (host-arg *opt-wine-debug* tmp 3000))))
      (debug-channels tmp (wrap 32 (max n 0))))
    ;; the environment: a NUL after each variable and one after them all
    (volume-open)
    (let ((e tmp))
      (declare (type u32 e))
      (put-environment e)
      ;; Wine's GetUserName reads its Unix side's variable ([WINESRC] dlls/ntdll/unix/env.c, add_dynamic_environment)
      (when (wine-ntdll-p)
        (setq e (+ e (put-literal e "WINEUSERNAME=user")))
        (mem-write 8 e 0)
        (setq e (+ e 1)))
      (nt-set-ptr (+ p (nt-at :params :environment)) (pstr-widen tmp (- e tmp)))
      ;; ntdll copies so many bytes, and no more ([WINESRC] dlls/ntdll/env.c, init_user_process_params)
      (nt-set-ptr (+ p (nt-at :params :environment-size)) (wrap 64 (* 2 (+ (- e tmp) 1)))))
    ;; the standard handles: the kit's console (file.lisp)
    (file-std-handles p)
    nil))

(defun tls-need ()
  "the bytes the TLS blocks of every module with TLS take (as TLS-BLOCK places them, src/sys/x64/pe.lisp)"
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (m *mod-count*)
      (when (/= (aref *mod-tls-index* m) #xFFFFFFFF)
        (setq n (align-up (+ n (wrap 32 (- (aref *mod-tls-end* m) (aref *mod-tls-start* m))) (aref *mod-tls-zero* m) 16)
                          16))))
    n))

(defun thread-env (teb stack-top stack-size tid)
  "the block at TEB of the thread TID whose stack is STACK-SIZE bytes below STACK-TOP: its TEB, its TLS slot
   array and blocks; the CPU's TEB it"
  (declare (type u64 teb stack-top stack-size) (type u32 tid))
  (guest-zero teb +teb-block+)
  (nt-set-ptr (+ teb (nt-at :teb :stack-base)) stack-top)
  (nt-set-ptr (+ teb (nt-at :teb :stack-limit)) (- stack-top stack-size))
  (nt-set-ptr (+ teb (nt-at :teb :self)) teb)
  (nt-set-ptr (+ teb (nt-at :teb :process-id)) +pid+)
  (nt-set-ptr (+ teb (nt-at :teb :thread-id)) tid)
  (nt-set-ptr (+ teb (nt-at :teb :tls-pointer)) (+ teb +tls-slots+))
  (nt-set-ptr (+ teb (nt-at :teb :peb)) +peb-base+)
  (nt-set-ptr (+ teb (nt-at :teb :dealloc-stack)) (- stack-top stack-size))
  ;; an IA-32 thread's list of EXCEPTION_REGISTRATION_RECORDs, which has no .pdata: empty is all ones ([WINESRC]
  ;; dlls/ntdll/unix/virtual.c, init_teb: Tib.ExceptionList)
  (nt-case (:x86 (mem-write 32 (+ teb (nt-at :teb :exception-list)) #xFFFFFFFF :le)) (t nil))
  ;; the rest of Wine's init_teb ([WINE1123] dlls/ntdll/unix/virtual.c; the TEB64 offsets of include/winternl.h):
  ;; Tib.FiberData 1E00h (+20h), ActivationContextStackPointer (+2C8h) at the TEB's own ActivationContextStack (+290h)
  ;; whose FrameListCache (+298h) is an empty list, RealClientId (+7D8h) the ClientId, StaticUnicodeString (+1258h)
  ;; on StaticUnicodeBuffer (+1268h, 261 WCHARs). ntdll reads the stack pointer's target at its first activation
  ;; context call (RtlGetActiveActivationContext): 0 there read address 0
  (nt-set-ptr (+ teb (nt-at :teb :fiber-data)) #x1E00)
  (nt-set-ptr (+ teb (nt-at :teb :activation-pointer)) (+ teb (nt-at :teb :activation-stack)))
  (nt-set-ptr (+ teb (nt-at :teb :frame-list)) (+ teb (nt-at :teb :frame-list)))
  (nt-set-ptr (+ teb (nt-at :teb :frame-list-back)) (+ teb (nt-at :teb :frame-list)))
  (nt-set-ptr (+ teb (nt-at :teb :real-process-id)) +pid+)
  (nt-set-ptr (+ teb (nt-at :teb :real-thread-id)) tid)
  (mem-write 16 (+ teb (nt-at :teb :static-string) (nt-at :ustr :maximum)) 522 :le)
  (nt-set-ptr (+ teb (nt-at :teb :static-string) (nt-at :ustr :buffer)) (+ teb (nt-at :teb :static-buffer)))
  ;; the TLS blocks after the slot array; when they need more than the block has (Unity: DC70h of D000h), a region of
  ;; their own (nt/vm.lisp), so that no block runs into the next thread's TEB *(xspe's choice; the region is not freed
  ;; at the thread's end: a gap)*
  (let ((need (tls-need)) (at (+ teb +tls-blocks+)))
    (declare (type u64 need at))
    (when (> need (- +teb-block+ +tls-blocks+))
      (setq at (vm-alloc need))
      (when (= at 0) (say 0 "win32: no region is free for the TLS blocks of " (hex need 1) " bytes")))
    (setq *tls-next* at)
    (when (/= at 0)
      (dotimes (m *mod-count*)
        (when (/= (aref *mod-tls-index* m) #xFFFFFFFF)
          (nt-set-ptr (+ teb +tls-slots+ (* (nt-fact-word-bytes) (aref *mod-tls-index* m))) (tls-block m))))))
  (cpu-set-teb teb)
  nil)

(defun w32-start ()
  "start the loaded program: the PEB, the main thread, the modules attached, the executable's entry (to run)"
  (cpu-clear)
  (w32-process-init)
  (let ((top (- +stack-end+ 64)))
    (cpu-set-sp top)
    (thread-env +teb-base+ +stack-end+ +main-stack-size+ +main-tid+))
  (loop for k from 0 below *mod-count* do (module-attach (- *mod-count* 1 k)))
  ;; the entry, called: the exit thunk its return address
  (cpu-call-frame +exit-thunk+)
  (cpu-set-pc (aref *mod-entry* 0))
  (say 1 "win32: entry " (hex (aref *mod-entry* 0) 8)))

(defun w32-exit (code)
  "the process ends with CODE"
  (declare (type u32 code))
  (say 1 "win32: the program exited (" (udec code) ")")
  (setq *cpu-stopped* 1 *exit-code* code *cpu-rip-set* 1)
  nil)
