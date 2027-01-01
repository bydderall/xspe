;;;; vdll.lisp - the virtual DLLs' images: a DLL of the NT target made for each, so a loader can map it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A virtual DLL (one file of src/os/win32/dll) has no file: its functions are thunks
;;;; (dlls.lisp), and the shared loader binds a program's imports to them. A program that loads
;;;; a DLL at run time (LoadLibrary, through Wine's ntdll: LdrLoadDll opens
;;;; \windows\system32\NAME and maps it by NtCreateSection with SEC_IMAGE, [WINE1123]
;;;; dlls/ntdll/loader.c, open_dll_file) needs an image. When NAME is a virtual DLL that no
;;;; --dll-override selects, the image section (vm.lisp, VM-IMAGE-SECTION) is this DLL's image,
;;;; made here, and not the file the path names.
;;;;
;;;; The image ([PECOFF], the PE32+ or PE32 headers, the section table and the export directory):
;;;; - the headers (1000h bytes): a DLL of the target's machine, relocations stripped, its ImageBase the
;;;;   loader's next free base, so it maps where it is made and needs no relocation;
;;;; - .text (from 1000h): one stub of 16 bytes an export, JMP [RIP+0] and the 64-bit address of
;;;;   its function's thunk (FF 25 00000000, then the address, then CC CC): a call of the export
;;;;   reaches the thunk with the caller's return address on the stack, as a bound import does;
;;;;   x86: MOV EAX, imm32; JMP EAX (B8 imm32, FF E0: EAX holds nothing at a call, [MSX86ABI]); arm64: LDR X16, 8;
;;;;   BR X16; the 64-bit address (X16 is a veneer's to use, [MSARM64ABI]);
;;;; - .edata: the export directory, the addresses (an ordinal's slot, 0 for an ordinal no
;;;;   function has), the names in byte order (the loader's search is a binary search with
;;;;   strcmp: [WINE1123] dlls/ntdll/loader.c, find_named_export), their ordinals, the DLL's name.
;;;;
;;;; An export with no ordinal in its form gets the next ordinal after the DLL's largest one, in
;;;; the order read. A data export (defwin32-extern, -variable, -equate) has no thunk: it is not
;;;; in the image, and the first image of a DLL that has some says how many are left out.
;;;;
;;;; The tables (made by DEFINE-WIN32-IMAGES once every DLL's file is read): for each DLL, sorted
;;;; by its key (pe.lisp's DLL-KEY-OF), its first entry, its count of named entries and of all,
;;;; its ordinal base and span, its names' first byte and their size, its data exports. An
;;;; entry is a u64: the thunk's index in its low 32 bits, the ordinal above. The named entries
;;;; of a DLL come first, in their names' order, then the ones with no name; the names are
;;;; NUL-terminated bytes in that order, eight in each u64 of *VD-NAMES*, the first in its low
;;;; byte.
;;;;
;;;; Gap: the file the path names must exist (in a --dll-dir) for the open that comes before the
;;;; section; a virtual DLL with no such file is not found by a run-time load.

(in-package :os.win32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vd-dll-tables ()
    "-> a list, for each virtual DLL sorted by key, of (KEY NAMED ALL BASE SPAN DATA ENTRIES NAME-BYTES):
     ENTRIES the u64 entries of the DLL in image order, NAME-BYTES its names' NUL-terminated bytes"
    (multiple-value-bind (funcs targets ordered index) (w32-function-order)
      (declare (ignore ordered))
      (let ((by-dll (make-hash-table :test #'equal))
            (data-by-dll (make-hash-table :test #'equal))
            (rows nil))
        (loop for e in funcs for tg in targets
              do (push (cons e (gethash tg index)) (gethash (string-downcase (getf e :dll)) by-dll)))
        (dolist (k *win32-export-order*)
          (let ((e (gethash k *win32-exports*)))
            (unless (eq (getf e :kind) :function)
              (let ((dl (string-downcase (getf e :dll))))
                (setf (gethash dl data-by-dll) (1+ (gethash dl data-by-dll 0)))))))
        (dolist (d *win32-dlls*)
          (let* ((dll (first d))
                 (dl (string-downcase dll))
                 (mine (nreverse (gethash dl by-dll)))
                 (data (gethash dl data-by-dll 0))
                 (top (reduce #'max (mapcar (lambda (x) (or (getf (car x) :ordinal) 0)) mine) :initial-value 0))
                 (next top)
                 (ords (mapcar (lambda (x) (or (getf (car x) :ordinal) (incf next))) mine)))
            (let ((seen (make-hash-table)))
              (dolist (o ords)
                (when (gethash o seen) (error "win32: ~A has two exports of ordinal ~D" dll o))
                (setf (gethash o seen) t)))
            (when mine
              (let* ((items (mapcar (lambda (x o) (list (getf (car x) :name) (getf (car x) :noname) o (cdr x)))
                                    mine ords))
                     (named (sort (remove-if #'second items) #'string< :key #'first))
                     (anon (remove-if-not #'second items))
                     (all (append named anon))
                     (base (reduce #'min (mapcar #'third all)))
                     (span (1+ (- (reduce #'max (mapcar #'third all)) base))))
                (push (list (dll-key-of dll) (length named) (length all) base span data
                            (mapcar (lambda (it) (logior (fourth it) (ash (third it) 32))) all)
                            (loop for it in named append (append (map 'list #'char-code (first it)) (list 0))))
                      rows)))))
        (sort rows #'< :key #'first)))))

(defmacro define-win32-images ()
  (let* ((rows (vd-dll-tables)) (n (length rows))
         (entries (loop for r in rows append (seventh r)))
         (bytes (loop for r in rows append (eighth r)))
         (firsts (let ((o 0)) (loop for r in rows collect (prog1 o (incf o (third r))))))
         (name-at (let ((o 0)) (loop for r in rows collect (prog1 o (incf o (length (eighth r))))))))
    (let ((packed (let ((v (coerce bytes 'vector)))
                    (loop for i from 0 below (max 1 (ceiling (length v) 8))
                          collect (loop for j from 0 below 8
                                        for k = (+ (* i 8) j)
                                        sum (ash (if (< k (length v)) (aref v k) 0) (* 8 j)))))))
      (flet ((tab (name type vals)
               `((declaim (type (simple-array ,type (,(max 1 (length vals)))) ,name))
                 (defparameter ,name (make-array ,(max 1 (length vals)) :element-type ',type
                                                 :initial-contents ',(or vals '(0)))))))
        `(progn
           (defconstant vd-dll-count ,n)
           ,@(tab '*vd-key* 'u64 (mapcar #'first rows))
           ,@(tab '*vd-first* 'u32 firsts)
           ,@(tab '*vd-named* 'u32 (mapcar #'second rows))
           ,@(tab '*vd-all* 'u32 (mapcar #'third rows))
           ,@(tab '*vd-base* 'u32 (mapcar #'fourth rows))
           ,@(tab '*vd-span* 'u32 (mapcar #'fifth rows))
           ,@(tab '*vd-data* 'u32 (mapcar #'sixth rows))
           ,@(tab '*vd-name-at* 'u32 name-at)
           ,@(tab '*vd-name-size* 'u32 (mapcar (lambda (r) (length (eighth r))) rows))
           ,@(tab '*vd-entry* 'u64 entries)
           ,@(tab '*vd-names* 'u64 packed))))))

(define-win32-images)

(defun vd-find (key)
  "the virtual DLL of the key KEY, -1 when none"
  (declare (type u64 key))
  (let ((lo 0) (hi vd-dll-count) (r -1))
    (declare (type u32 lo hi) (type (signed-byte 32) r))
    (loop while (< lo hi)
          do (let* ((mid (floor (+ lo hi) 2)) (x (aref *vd-key* mid)))
               (cond ((= x key) (setq r mid lo hi))
                     ((< x key) (setq lo (1+ mid)))
                     (t (setq hi mid)))))
    r))

(defun vd-name-byte (i)
  "byte I of the names"
  (declare (type u32 i))
  (wrap 8 (ash (aref *vd-names* (floor i 8)) (- (* 8 (logand i 7))))))

(defconstant +vd-text+ #x1000 "the RVA of .text, the stubs; the headers fill the page before it")

(defun vd-write-headers (f isize tsize esize eused base)
  "the DOS stub's header, the PE headers and the two sections' headers of an image of ISIZE bytes at F:
   .text TSIZE bytes, .edata ESIZE bytes (EUSED of them the export directory's), its ImageBase BASE ([PECOFF])"
  (declare (type u64 f base) (type u32 isize tsize esize eused))
  (let ((opt (+ f #x58)) (sec (+ f #x58 (nt-at :opt :end))) (e (+ +vd-text+ tsize)))
    (declare (type u64 opt sec) (type u32 e))
    (mem-write 16 f #x5A4D :le)                         ; "MZ"
    (mem-write 32 (+ f #x3C) #x40 :le)                  ; e_lfanew
    (mem-write 32 (+ f #x40) #x00004550 :le)            ; "PE\0\0"
    ;; the COFF header: the target's machine, 2 sections, the optional header's bytes, a DLL that is an executable
    ;; image, large-address aware (32-bit: a machine of 32-bit words, 100h), its relocations stripped
    (mem-write 16 (+ f #x44) (nt-machine) :le)
    (mem-write 16 (+ f #x46) 2 :le)
    (mem-write 16 (+ f #x54) (nt-at :opt :end) :le)
    (mem-write 16 (+ f #x56) (nt-case (:word64 #x2023) (t #x2103)) :le)
    ;; the optional header
    (mem-write 16 opt (nt-fact :pe :magic) :le)
    (mem-write 32 (+ opt 4) tsize :le)                  ; SizeOfCode
    (mem-write 32 (+ opt 8) esize :le)                  ; SizeOfInitializedData
    (mem-write 32 (+ opt 20) +vd-text+ :le)             ; BaseOfCode
    (nt-set-ptr (+ opt (nt-at :opt :image-base)) base)
    (mem-write 32 (+ opt 32) #x1000 :le)                ; SectionAlignment
    (mem-write 32 (+ opt 36) #x1000 :le)                ; FileAlignment
    (mem-write 16 (+ opt 40) 6 :le)                     ; the OS's version 6.0
    (mem-write 16 (+ opt 48) 6 :le)                     ; the subsystem's version 6.0
    (mem-write 32 (+ opt 56) isize :le)                 ; SizeOfImage
    (mem-write 32 (+ opt 60) +vd-text+ :le)             ; SizeOfHeaders
    (mem-write 16 (+ opt 68) 2 :le)                     ; IMAGE_SUBSYSTEM_WINDOWS_GUI
    (mem-write 16 (+ opt 70) #x100 :le)                 ; IMAGE_DLLCHARACTERISTICS_NX_COMPAT
    (nt-set-ptr (+ opt (nt-at :opt :stack-reserve)) #x100000)
    (nt-set-ptr (+ opt (nt-at :opt :stack-commit)) #x1000)
    (nt-set-ptr (+ opt (nt-at :opt :heap-reserve)) #x100000)
    (nt-set-ptr (+ opt (nt-at :opt :heap-commit)) #x1000)
    (mem-write 32 (+ opt (nt-at :opt :directory-count)) 16 :le)
    (mem-write 32 (+ opt +pe-opt-dirs+) e :le)          ; the export directory
    (mem-write 32 (+ opt +pe-opt-dirs+ 4) eused :le)
    ;; the sections: .text (code, execute, read), .edata (initialized data, read)
    (mem-write 64 sec #x747865742E :le)                 ; ".text"
    (mem-write 32 (+ sec 8) tsize :le)
    (mem-write 32 (+ sec 12) +vd-text+ :le)
    (mem-write 32 (+ sec 16) tsize :le)
    (mem-write 32 (+ sec 20) +vd-text+ :le)
    (mem-write 32 (+ sec 36) #x60000020 :le)
    (mem-write 64 (+ sec 40) #x61746164652E :le)        ; ".edata"
    (mem-write 32 (+ sec 48) eused :le)
    (mem-write 32 (+ sec 52) e :le)
    (mem-write 32 (+ sec 56) esize :le)
    (mem-write 32 (+ sec 60) e :le)
    (mem-write 32 (+ sec 76) #x40000040 :le)
    nil))

(defun vd-write-stub (at thunk)
  "the 16 bytes at AT that jump to THUNK"
  (declare (type u64 at thunk))
  (nt-case
   ;; JMP [RIP+0], the address, two INT3
   (:x64 (mem-write 16 at #x25FF :le)
         (mem-write 64 (+ at 6) thunk :le)
         (mem-write 16 (+ at 14) #xCCCC :le))
   ;; MOV EAX, imm32; JMP EAX; INT3s
   (:x86 (mem-write 8 at #xB8)
         (mem-write 32 (+ at 1) (wrap 32 thunk) :le)
         (mem-write 16 (+ at 5) #xE0FF :le)
         (mem-write 8 (+ at 7) #xCC)
         (mem-write 64 (+ at 8) #xCCCCCCCCCCCCCCCC :le))
   ;; LDR X16, .+8; BR X16 ([ARMARM] C6.2, LDR (literal) and BR)
   (:arm64 (mem-write 32 at #x58000050 :le)
           (mem-write 32 (+ at 4) #xD61F0200 :le)
           (mem-write 64 (+ at 8) thunk :le)))
  nil)

(defun vdll-image (path n s)
  "the image of the virtual DLL whose file is named by the N bytes at PATH (its name from offset S) made and
   mapped as a module -> it; -1 when no virtual DLL has the name, a negative fmt code when the image does
   not fit"
  (declare (type u64 path) (type u32 n s))
  (let ((d (vd-find (dll-hash (+ path s) (- n s)))))
    (declare (type (signed-byte 32) d))
    (if (< d 0)
        -1
        (let* ((fst (aref *vd-first* d)) (named (aref *vd-named* d)) (all (aref *vd-all* d))
               (obase (aref *vd-base* d)) (span (aref *vd-span* d)) (nb (aref *vd-name-size* d))
               (len (- n s))
               (tsize (align-up (* 16 all) #x1000))
               (e (+ +vd-text+ tsize))
               ;; the export directory: its 40 bytes, the addresses, the names' RVAs, their ordinals, the DLL's
               ;; name, the names
               (funcs (+ e 40)) (names (+ funcs (* 4 span))) (ords (+ names (* 4 named)))
               (dname (+ ords (* 2 named))) (nbytes (+ dname len 1))
               (eused (- (+ nbytes nb) e))
               (esize (align-up eused #x1000))
               (isize (+ e esize))
               (f (progn (stage-reset)
                         (if (<= isize +stage-limit+) (stage-alloc isize) 0)))
               (r -1))
          (declare (type u32 fst named all obase span nb len tsize e funcs names ords dname nbytes eused esize
                         isize)
                   (type u64 f) (type (signed-byte 32) r))
          (cond
            ((= f 0)
             (say 0 "win32: the image of " (text (+ path s) len) " (" (udec isize) " bytes) does not fit the staging area")
             (setq r fmt-e-space))
            (t
             (guest-zero f isize)
             (vd-write-headers f isize tsize esize eused *mod-next*)
             ;; the export directory: Name, Base, NumberOfFunctions, NumberOfNames and the three arrays' RVAs
             (mem-write 32 (+ f e 12) dname :le)
             (mem-write 32 (+ f e 16) obase :le)
             (mem-write 32 (+ f e 20) span :le)
             (mem-write 32 (+ f e 24) named :le)
             (mem-write 32 (+ f e 28) funcs :le)
             (mem-write 32 (+ f e 32) names :le)
             (mem-write 32 (+ f e 36) ords :le)
             (guest-move (+ f dname) (+ path s) len)
             (let ((at nbytes) (src (aref *vd-name-at* d)))
               (declare (type u32 at src))
               (dotimes (j all)
                 (let* ((ent (aref *vd-entry* (+ fst j))) (stub (+ +vd-text+ (* 16 j)))
                        (ord (wrap 32 (ash ent -32))))
                   (declare (type u64 ent) (type u32 stub ord))
                   (vd-write-stub (+ f stub) (+ +thunk-base+ (* 16 (logand ent #xFFFFFFFF))))
                   (mem-write 32 (+ f funcs (* 4 (- ord obase))) stub :le)
                   (when (< j named)
                     (mem-write 32 (+ f names (* 4 j)) at :le)
                     (mem-write 16 (+ f ords (* 2 j)) (- ord obase) :le)
                     (let ((c 1))
                       (declare (type u8 c))
                       (loop while (/= c 0)
                             do (setq c (vd-name-byte src))
                                (mem-write 8 (+ f at) c)
                                (setq at (1+ at) src (1+ src))))))))
             (setq r (pe-map f isize (+ path s) len))
             (when (>= r 0)
               ;; each function's names, for its messages (HLE-BOUND keeps the first a function got)
               (let ((b (aref *mod-base* r)))
                 (declare (type u64 b))
                 (dotimes (j all)
                   (let ((ent (aref *vd-entry* (+ fst j))))
                     (declare (type u64 ent))
                     (hle-bound (wrap 32 (logand ent #xFFFFFFFF)) (+ b dname)
                                (if (< j named) (+ b (mem-read 32 (+ b names (* 4 j)) :le)) 0)
                                (wrap 32 (ash ent -32))))))
               (say 1 "win32: " (text (+ path s) len) " is the virtual DLL's image (" (udec all) " functions)")
               (when (> (aref *vd-data* d) 0)
                 (say 1 "win32: " (text (+ path s) len) ": " (udec (aref *vd-data* d))
                      " data exports are not in its image (they have no thunk)")))))
          (stage-reset)
          r))))
