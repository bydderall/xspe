;;;; console.lisp - Console, the text writers, File, Path, Environment, Debug and the invariant culture.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.clr)

(defhelper out-units ((stream u32) (ea u32) (n u32)) u32
  "N UTF-16 units to the console's STREAM, 1 or 2, as UTF-8"
  (with-pins
    (let* ((bytes (utf8-bytes-of ea n)) (a (chk (new-array cpu (type-rec "System.Byte") bytes))))
      (declare (type u32 bytes a))
      (utf8-encode ea n (w+ a 8))
      (when (and (> bytes 0) (= (clr-os-write stream (w+ a 8) bytes) 0)) (throw-new :io "The console cannot be written."))))
  0)

;; TEXT to the writer W. The library's own writers take it at once; a program's own gets it character by character
;; through its Write(char), the one method that a TextWriter has to have
(defhelper writer-put ((w u32) (s u32)) u32
  (when (= w 0) (throw-new :null))
  (when (= s 0) (ret 0))
  (let ((type (type-of w)) (m 0))
    (declare (type u32 type m))
    (cond ((= type (type-rec "System.IO.ConsoleWriter")) (out-units cpu (get-u4 w "System.IO.ConsoleWriter" "_stream") (w+ s 8) (len-of s)))
          ((= type (type-rec "System.IO.StringWriter")) (sb-str cpu (get-ref w "System.IO.StringWriter" "_sb") s))
          (t (setq m (find-virtual cpu type (find-write-char cpu)))
             (dotimes (i (len-of s))
               (push-this w m)
               (push-i4 (char-at s i))
               (chk (invoke-mth cpu m)))
             0))))
(defhelper find-write-char () u32
  "TextWriter.Write(char), its first method of that name (below)"
  (find-named (type-rec "System.IO.TextWriter") "Write"))
(defhelper writer-line ((w u32) (s u32)) u32
  "S and the end of the line: CR LF, .NET's on Windows; one write, so that lines of two threads do not mix"
  (let ((sb (chk (sb-new cpu))))
    (chk (sb-str cpu sb s))
    (chk (sb-newline cpu sb))
    (writer-put cpu w (chk (sb-string cpu sb)))))

(defhelper console-writer ((error u32)) u32
  "Console.Out or Console.Error"
  (let* ((at (if (= error 1) (static-at "System.Console" "_error") (static-at "System.Console" "_out"))) (w (rd-ref at)))
    (declare (type u32 at w))
    (when (= w 0)
      (setq w (chk (new-obj cpu (type-rec "System.IO.ConsoleWriter"))))
      (set-i4 w "System.IO.ConsoleWriter" "_stream" (+ 1 error))
      (wr-ref at w))
    w))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *write-forms*
    ;; the type of the value written, and its text as a String
    '((:char (char-text cpu value)) (:string value) (:object (to-string cpu value))
      (:bool (if (= value 0) (lit "False") (lit "True")))
      (:i4 (integer-text cpu value 4 1 0)) (:u4 (integer-text cpu value 4 0 0))
      (:i8 (integer-text cpu value 8 1 0)) (:u8 (integer-text cpu (sext 64 value) 8 0 0))
      (:r4 (real-text cpu value 1 0)) (:r8 (real-text cpu value 0 0))
      ((:array :char) (if (= value 0) 0 (clr-string-new cpu (w+ value 8) (len-of value)))))))

;; Write(char) is abstract in its meaning: a class of the program's own gives it
(defclr-method "System.IO.TextWriter" "Write" ((value :char)) :void (:virtual) (chk (writer-own cpu this (chk (char-text cpu value)))))
(defhelper writer-own ((w u32) (s u32)) u32
  "Write(char) of the library's writers; of any other class, nothing"
  (if (or (= (type-of w) (type-rec "System.IO.ConsoleWriter")) (= (type-of w) (type-rec "System.IO.StringWriter"))) (writer-put cpu w s) 0))
(defmacro defclr-writes ()
  `(progn
     ,@(loop for (type text) in *write-forms*
             unless (eq type :char)
               collect `(defclr-method "System.IO.TextWriter" "Write" ((value ,type)) :void (:virtual) (chk (writer-put cpu this (chk ,text))))
             collect `(defclr-method "System.IO.TextWriter" "WriteLine" ((value ,type)) :void (:virtual) (chk (writer-line cpu this (chk ,text))))
             collect `(defclr-method "System.Console" "Write" ((value ,type)) :void (:static)
                        (chk (writer-put cpu (chk (console-writer cpu 0)) (chk ,text))))
             collect `(defclr-method "System.Console" "WriteLine" ((value ,type)) :void (:static)
                        (chk (writer-line cpu (chk (console-writer cpu 0)) (chk ,text)))))
     (defclr-method "System.IO.TextWriter" "WriteLine" () :void (:virtual) (chk (writer-line cpu this 0)))
     (defclr-method "System.Console" "WriteLine" () :void (:static) (chk (writer-line cpu (chk (console-writer cpu 0)) 0)))))
(defclr-writes)
(defclr-formats ("System.IO.TextWriter" "Write" :void (:virtual)) (chk (writer-put cpu this (chk (format-string cpu format args)))))
(defclr-formats ("System.IO.TextWriter" "WriteLine" :void (:virtual)) (chk (writer-line cpu this (chk (format-string cpu format args)))))
(defclr-formats ("System.Console" "Write" :void (:static)) (chk (writer-put cpu (chk (console-writer cpu 0)) (chk (format-string cpu format args)))))
(defclr-formats ("System.Console" "WriteLine" :void (:static)) (chk (writer-line cpu (chk (console-writer cpu 0)) (chk (format-string cpu format args)))))
(defclr-method "System.IO.TextWriter" ".ctor" () :void () 0)
(defclr-method "System.IO.TextWriter" "Flush" () :void (:virtual) 0)
(defclr-method "System.IO.TextWriter" "Close" () :void (:virtual) 0)
(defclr-method "System.IO.TextWriter" "Dispose" () :void (:virtual) 0)
(defclr-method "System.IO.StringWriter" ".ctor" () :void () (set-ref this "System.IO.StringWriter" "_sb" (chk (sb-new cpu))))
(defclr-method "System.IO.StringWriter" ".ctor" ((sb "System.Text.StringBuilder")) :void ()
  (when (= sb 0) (throw-new :argument-null))
  (set-ref this "System.IO.StringWriter" "_sb" sb))
(defclr-method "System.IO.StringWriter" "GetStringBuilder" () "System.Text.StringBuilder" () (get-ref this "System.IO.StringWriter" "_sb"))
(defclr-method "System.IO.StringWriter" "ToString" () :string (:virtual) (sb-string cpu (get-ref this "System.IO.StringWriter" "_sb")))

(defclr-method "System.Console" "get_Out" () "System.IO.TextWriter" (:static) (console-writer cpu 0))
(defclr-method "System.Console" "get_Error" () "System.IO.TextWriter" (:static) (console-writer cpu 1))
(defclr-method "System.Console" "SetOut" ((writer "System.IO.TextWriter")) :void (:static)
  (when (= writer 0) (throw-new :argument-null))
  (wr-ref (static-at "System.Console" "_out") writer))
(defclr-method "System.Console" "SetError" ((writer "System.IO.TextWriter")) :void (:static)
  (when (= writer 0) (throw-new :argument-null))
  (wr-ref (static-at "System.Console" "_error") writer))

;;; the input: a buffer of bytes, decoded a line at a time
(defconstant +line-room+ 4096)
(defmacro console-word (field) `(rd32 (static-at "System.Console" ,field)))
(defhelper console-byte () s32
  "the next byte of the input, or -1 at its end"
  (let ((buf (rd-ref (static-at "System.Console" "_line"))))
    (declare (type u32 buf))
    (when (= buf 0)
      (setq buf (chk (new-array cpu (type-rec "System.Byte") +line-room+)))
      (wr-ref (static-at "System.Console" "_line") buf))
    (when (>= (console-word "_at") (console-word "_filled"))
      (let ((n (clr-os-read (w+ buf 8) +line-room+)))
        (declare (type s32 n))
        (when (<= n 0) (ret -1))
        (wr32 (static-at "System.Console" "_at") 0)
        (wr32 (static-at "System.Console" "_filled") (wrap 32 n))))
    (let ((at (console-word "_at")))
      (wr32 (static-at "System.Console" "_at") (+ at 1))
      (rd8 (+ buf 8 at)))))
(defclr-method "System.Console" "Read" () :i4 (:static) (console-byte cpu))
(defclr-method "System.Console" "ReadLine" () :string (:static)
  (let ((row (chk (new-array cpu (type-rec "System.Byte") 128))) (n 0) (b 0))
    (declare (type u32 row n) (type s32 b))
    (loop
      (setq b (chk (console-byte cpu)))
      (when (and (< b 0) (= n 0)) (ret 0))
      (when (or (< b 0) (= b 10)) (return))
      (when (>= n (len-of row))
        (let ((to (chk (new-array cpu (type-rec "System.Byte") (* 2 n))))) (copy-bytes (+ to 8) (+ row 8) n) (setq row to)))
      (wr8 (+ row 8 n) (wrap 8 b))
      (inc n))
    (when (and (> n 0) (= (rd8 (+ row 7 n)) 13)) (setq n (- n 1)))
    (string-of-utf8 cpu (w+ row 8) n)))

(defmacro defclr-debug-writes ()
  "Debug's methods do nothing: a Release build's calls of them are not there at all ([Conditional(\"DEBUG\")])"
  `(progn ,@(loop for (name args) in '(("WriteLine" ((message :string))) ("Write" ((message :string))) ("WriteLine" ((value :object)))
                                       ("Assert" ((condition :bool))) ("Assert" ((condition :bool) (message :string))))
                  collect `(defclr-method "System.Diagnostics.Debug" ,name ,args :void (:static) 0))))
(defclr-debug-writes)

;;; ---- File and Path ----------------------------------------------------------------------------------------------

(defhelper file-open ((path u32) (mode u32)) s32
  (when (= path 0) (throw-new :argument-null))
  (when (= (len-of path) 0) (throw-new :argument "The path is empty."))
  (let ((h (clr-os-file-open (w+ path 8) (len-of path) mode)))
    (declare (type s32 h))
    (when (= h -1) (throw-new :file "Could not find the file."))
    (when (< h 0) (throw-new :io "The file cannot be opened."))
    h))
(defhelper file-read ((path u32)) u32
  "the file's bytes in an array"
  (let* ((h (chk (file-open cpu path 0))) (size (clr-os-file-size h)) (a 0) (at 0) (n 0))
    (declare (type s32 h) (type s64 size) (type u32 a at) (type s64 n))
    (when (or (< size 0) (> size #x7FFFFFC7)) (clr-os-file-close h) (throw-new :io "The file is too large."))
    (setq a (new-array cpu (type-rec "System.Byte") size))
    (when (pending-p) (clr-os-file-close h) (ret 0))
    (loop while (< at size) do
      (setq n (clr-os-file-read h at (w+ a 8 at) (wrap 32 (- size at))))
      (when (<= n 0) (clr-os-file-close h) (throw-new :io))
      (inc at n))
    (clr-os-file-close h)
    a))
(defhelper file-write ((path u32) (ea u32) (n u32) (mode u32)) u32
  (let ((h (chk (file-open cpu path mode))) (at 0) (k 0))
    (declare (type s32 h) (type u32 at) (type s64 k))
    (loop while (< at n) do
      (setq k (clr-os-file-write h (w+ ea at) (- n at)))
      (when (<= k 0) (clr-os-file-close h) (throw-new :io))
      (inc at k))
    (clr-os-file-close h)
    0))
(defhelper text-of-bytes ((a u32)) u32
  "the text of the bytes in the array A: UTF-8, or UTF-16 with its mark"
  (let ((n (len-of a)) (at (w+ a 8)))
    (declare (type u32 n at))
    (cond ((and (>= n 3) (= (rd8 at) #xEF) (= (rd8 (+ at 1)) #xBB) (= (rd8 (+ at 2)) #xBF)) (decode-string cpu 65001 (+ at 3) (- n 3)))
          ((and (>= n 2) (= (rd8 at) #xFF) (= (rd8 (+ at 1)) #xFE)) (decode-string cpu 1200 (+ at 2) (- n 2)))
          (t (decode-string cpu 65001 at n)))))
(defhelper file-write-text ((path u32) (s u32) (mode u32)) u32
  (let ((a (chk (if (= s 0) (new-array cpu (type-rec "System.Byte") 0) (encode-new cpu 65001 (w+ s 8) (len-of s))))))
    (file-write cpu path (w+ a 8) (len-of a) mode)))
(defclr-method "System.IO.File" "Exists" ((path :string)) :bool (:static)
  (when (or (= path 0) (= (len-of path) 0)) (ret 0))
  (let ((h (clr-os-file-open (w+ path 8) (len-of path) 0)))
    (declare (type s32 h))
    (if (< h 0) 0 (progn (clr-os-file-close h) 1))))
(defclr-method "System.IO.File" "ReadAllBytes" ((path :string)) (:array :u1) (:static) (file-read cpu path))
(defclr-method "System.IO.File" "ReadAllText" ((path :string)) :string (:static) (text-of-bytes cpu (chk (file-read cpu path))))
(defclr-method "System.IO.File" "ReadAllLines" ((path :string)) (:array :string) (:static)
  (let* ((s (chk (text-of-bytes cpu (chk (file-read cpu path))))) (n (len-of s)) (lines 0) (from 0) (a 0) (k 0))
    (declare (type u32 s n lines from a k))
    (dotimes (i n) (when (= (char-at s i) 10) (inc lines)))
    (when (and (> n 0) (/= (char-at s (- n 1)) 10)) (inc lines))
    (setq a (chk (new-array cpu (type-rec "System.String") lines)))
    (loop while (< k lines) do
      (let ((to from))
        (declare (type u32 to))
        (loop while (and (< to n) (/= (char-at s to) 10)) do (inc to))
        (with-pins
          (wr-ref (elem-at a k (ptr-bytes))
                  (chk (clr-string-new cpu (w+ s 8 (* 2 from)) (- (if (and (> to from) (= (char-at s (- to 1)) 13)) (- to 1) to) from)))))
        (setq from (+ to 1)))
      (inc k))
    a))
(defclr-method "System.IO.File" "WriteAllBytes" ((path :string) (bytes (:array :u1))) :void (:static)
  (let ((n (chk (text-units cpu bytes)))) (chk (file-write cpu path (w+ bytes 8) n 1))))
(defclr-method "System.IO.File" "WriteAllText" ((path :string) (contents :string)) :void (:static) (chk (file-write-text cpu path contents 1)))
(defclr-method "System.IO.File" "AppendAllText" ((path :string) (contents :string)) :void (:static) (chk (file-write-text cpu path contents 2)))

(defmacro separator-p (c) "a path's \\ or /" `(or (= ,c 92) (= ,c 47)))
(defun name-start (s)
  "where the file name of the path S begins"
  (declare (type u32 s))
  (let ((i (len-of s)))
    (declare (type u32 i))
    (loop while (and (> i 0) (not (separator-p (char-at s (- i 1)))) (/= (char-at s (- i 1)) 58)) do (setq i (- i 1)))
    i))
(defun name-dot (s)
  "where its extension begins, or its end"
  (declare (type u32 s))
  (let ((i (len-of s)) (from (name-start s)))
    (declare (type u32 i from))
    (loop while (> i from) do
      (setq i (- i 1))
      (when (= (char-at s i) 46) (return-from name-dot i)))
    (len-of s)))
(defclr-method "System.IO.Path" "GetFileName" ((path :string)) :string (:static)
  (if (= path 0) 0 (let ((i (name-start path))) (sub-string cpu path i (- (len-of path) i)))))
(defclr-method "System.IO.Path" "GetFileNameWithoutExtension" ((path :string)) :string (:static)
  (if (= path 0) 0 (let ((i (name-start path))) (sub-string cpu path i (- (name-dot path) i)))))
(defclr-method "System.IO.Path" "GetExtension" ((path :string)) :string (:static)
  (if (= path 0) 0 (let ((i (name-dot path))) (if (= (+ i 1) (len-of path)) (lit "") (sub-string cpu path i (- (len-of path) i))))))
(defclr-method "System.IO.Path" "GetDirectoryName" ((path :string)) :string (:static)
  (when (= path 0) (ret 0))
  (let ((i (name-start path)))
    (declare (type u32 i))
    (when (and (> i 1) (separator-p (char-at path (- i 1))) (/= (char-at path (- i 2)) 58)) (setq i (- i 1)))
    (sub-string cpu path 0 i)))
(defhelper path-join ((a u32) (b u32)) u32
  (when (or (= a 0) (= b 0)) (throw-new :argument-null))
  (when (= (len-of b) 0) (ret a))
  (when (or (= (len-of a) 0) (separator-p (char-at b 0)) (and (> (len-of b) 1) (= (char-at b 1) 58))) (ret b))
  (let ((c (char-at a (- (len-of a) 1))))
    (declare (type u32 c))
    (if (or (separator-p c) (= c 58)) (concat-strings cpu a b 0 0) (concat-strings cpu a (lit "\\") b 0))))
(defclr-method "System.IO.Path" "Combine" ((a :string) (b :string)) :string (:static) (path-join cpu a b))
(defclr-method "System.IO.Path" "Combine" ((a :string) (b :string) (c :string)) :string (:static) (path-join cpu (chk (path-join cpu a b)) c))

;;; ---- Environment ------------------------------------------------------------------------------------------------

(defhelper os-text ((name u32) (i u32)) u32
  "the environment variable of the String NAME, or for NAME 0 the argument I of the command line -> a String, or 0"
  (let* ((room 1024) (a (chk (new-array cpu (type-rec "System.Char") room)))
         (n (if (= name 0) (clr-os-arg i (w+ a 8) room) (clr-os-env (w+ name 8) (len-of name) (w+ a 8) room))))
    (declare (type u32 room a) (type s64 n))
    ;; a full array may hold a part only
    (loop while (and (>= n room) (< room #x100000)) do
      (setq room (* room 2) a (chk (new-array cpu (type-rec "System.Char") room)))
      (setq n (if (= name 0) (clr-os-arg i (w+ a 8) room) (clr-os-env (w+ name 8) (len-of name) (w+ a 8) room))))
    (when (< n 0) (ret 0))
    (when (> n room) (throw-new :memory))
    (clr-string-new cpu (w+ a 8) (wrap 32 n))))
(defhelper arg-array ((first u32)) u32
  "the command line's arguments from FIRST on"
  (let ((n 0) (a 0) (s 0))
    (declare (type u32 n a s))
    (loop
      (with-pins (setq s (chk (os-text cpu 0 (+ first n)))))
      (when (= s 0) (return))
      (inc n))
    (setq a (chk (new-array cpu (type-rec "System.String") n)))
    (dotimes (i n) (with-pins (wr-ref (elem-at a i (ptr-bytes)) (chk (os-text cpu 0 (+ first i))))))
    a))
(defun clr-main-args (cpu)
  "the string[] that Main takes -> its reference, or 0 with an exception pending"
  (declare (type cil cpu))
  (let ((a 0)) (declare (type u32 a)) (with-pins (setq a (arg-array cpu 1))) a))
(defclr-method "System.Environment" "GetCommandLineArgs" () (:array :string) (:static) (arg-array cpu 0))
(defclr-method "System.Environment" "GetEnvironmentVariable" ((name :string)) :string (:static)
  (when (= name 0) (throw-new :argument-null))
  (os-text cpu name 0))
(defclr-method "System.Environment" "get_NewLine" () :string (:static)
  (let ((s (chk (new-string cpu 2)))) (set-char-at s 0 13) (set-char-at s 1 10) s))
(defclr-method "System.Environment" "get_TickCount" () :i4 (:static) (sext 32 (wrap 32 (truncate (clr-os-tick-usec) 1000))))
(defclr-method "System.Environment" "get_TickCount64" () :i8 (:static) (sext 64 (truncate (clr-os-tick-usec) 1000)))
(defclr-method "System.Environment" "get_ProcessorCount" () :i4 (:static) 1)
(defclr-method "System.Environment" "get_CurrentManagedThreadId" () :i4 (:static) (+ 1 (clr-os-self)))
(defclr-method "System.Environment" "get_Is64BitProcess" () :bool (:static) (if (= (ptr-bytes) 8) 1 0))
(defclr-method "System.Environment" "get_StackTrace" () :string (:static) (stack-trace cpu))
(defclr-method "System.Environment" "get_HasShutdownStarted" () :bool (:static) 0)
(defclr-method "System.Environment" "get_ExitCode" () :i4 (:static) (sext 32 (rd32 (static-at "System.Environment" "_exitCode"))))
(defclr-method "System.Environment" "set_ExitCode" ((value :i4)) :void (:static) (wr32 (static-at "System.Environment" "_exitCode") (wrap 32 value)))
(defclr-method "System.Environment" "Exit" ((code :i4)) :void (:static)
  (when (= (clr-os-exit code) 0) (throw-new :platform "The system cannot end the process.")))
(defclr-method "System.Environment" "FailFast" ((message :string)) :void (:static)
  (when (/= message 0) (chk (out-units cpu 2 (w+ message 8) (len-of message))))
  (when (= (clr-os-exit -2146232797) 0) (throw-new :platform "The system cannot end the process.")))   ; COR_E_FAILFAST

;;; ---- the one culture, the invariant one -------------------------------------------------------------------------

(defhelper culture-new ((name u32)) u32
  (let ((c (chk (new-obj cpu (type-rec "System.Globalization.CultureInfo"))))) (set-ref c "System.Globalization.CultureInfo" "_name" name) c))
(defmacro defclr-cultures (&rest names)
  `(progn ,@(loop for n in names
                  collect `(defclr-method "System.Globalization.CultureInfo" ,n () "System.Globalization.CultureInfo" (:static) (culture-new cpu (lit ""))))))
(defclr-cultures "get_InvariantCulture" "get_CurrentCulture" "get_CurrentUICulture")
(defclr-method "System.Globalization.CultureInfo" "set_CurrentCulture" ((value "System.Globalization.CultureInfo")) :void (:static) 0)
(defclr-method "System.Globalization.CultureInfo" ".ctor" ((name :string)) :void ()
  (when (= name 0) (throw-new :argument-null))
  (set-ref this "System.Globalization.CultureInfo" "_name" name))
(defclr-method "System.Globalization.CultureInfo" "get_Name" () :string (:virtual) (get-ref this "System.Globalization.CultureInfo" "_name"))
(defclr-method "System.Globalization.CultureInfo" "ToString" () :string (:virtual) (get-ref this "System.Globalization.CultureInfo" "_name"))
(defclr-method "System.Globalization.CultureInfo" "GetFormat" ((type "System.Type")) :object (:virtual)
  (if (and (/= type 0) (= (type-record type) (type-rec "System.Globalization.NumberFormatInfo"))) (new-obj cpu (type-rec "System.Globalization.NumberFormatInfo")) 0))
(defclr-method "System.Globalization.CultureInfo" "get_NumberFormat" () "System.Globalization.NumberFormatInfo" (:virtual)
  (new-obj cpu (type-rec "System.Globalization.NumberFormatInfo")))
(defclr-method "System.Globalization.NumberFormatInfo" "get_InvariantInfo" () "System.Globalization.NumberFormatInfo" (:static)
  (new-obj cpu (type-rec "System.Globalization.NumberFormatInfo")))
(defclr-method "System.Globalization.NumberFormatInfo" "get_CurrentInfo" () "System.Globalization.NumberFormatInfo" (:static)
  (new-obj cpu (type-rec "System.Globalization.NumberFormatInfo")))
(defclr-method "System.Globalization.NumberFormatInfo" "GetFormat" ((type "System.Type")) :object (:virtual)
  (if (and (/= type 0) (= (type-record type) (type-rec "System.Globalization.NumberFormatInfo"))) this 0))
