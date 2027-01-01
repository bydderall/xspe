;;;; cilprog.lisp - managed programs for the tests, assembled with cliasm.lisp and written to the working directory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each is a whole PE image with no compiler, SDK or runtime behind it. The opcodes are ECMA-335 Partition III's; the
;;;; attributes' values and the signatures' bytes Partition II's (II.23.1, II.23.2). cilrun.cmake runs them:
;;;;
;;;;   hello.exe, hello32.exe  Console.WriteLine, exit code 42; PE32+ and an AnyCPU PE32
;;;;   native.exe              P/Invoke with a string, a callback through a delegate, UnmanagedCallersOnly and calli: 114
;;;;   dxdev.exe               D3D12CreateDevice, and a method of the COM interface it gives: 7
;;;;   uselib.exe, mlib.dll    a static method of a managed DLL, whose module initializer runs when it is loaded: 43

(in-package :os.win32)

(defconstant +cg-main+ #x16 "II.23.1.10: public static")

(defun cg-save (path v)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (loop for b across v do (write-byte b s))))

(defun cg-il (&rest items)
  "bytes; (OP TOKEN) an opcode, one or two bytes, and a token"
  (loop for x in items
        append (cond ((integerp x) (list x))
                     ((> (first x) #xFF) (list (ash (first x) -8) (logand (first x) #xFF) (logand (second x) #xFF)
                                               (ldb (byte 8 8) (second x)) (ldb (byte 8 16) (second x)) (ldb (byte 8 24) (second x))))
                     (t (cons (first x) (ca-le (second x) 4))))))

(defun cg-def (row) "the TypeDefOrRef coded index of a TypeDef in a signature (II.23.2.8)" (ca-packed (ash row 2)))

(defun cg-type (name &optional (namespace "System"))
  (ca-row 'typeref :scope '(assemblyref 1) :name name :namespace namespace))

(defun cg-begin (name)
  "the rows that every program has: TypeRef 1 is System.Object, 2 System.Console; MemberRef 1 Console.WriteLine(string)"
  (ca-reset)
  (ca-row 'module :name name :mvid (loop for i below 16 collect (+ i 1)))
  (ca-row 'assembly :major 1 :name (subseq name 0 (position #\. name)))
  (ca-row 'assemblyref :major 4 :name "mscorlib")
  (cg-type "Object")
  (cg-type "Console")
  (ca-row 'memberref :class '(typeref 2) :name "WriteLine" :signature '(0 1 1 #x0E)))

;;; ---- hello ------------------------------------------------------------------------------------------

(defun cg-hello (path pe32)
  (cg-begin "hello.exe")
  (ca-row 'typedef :name "<Module>" :fields 1 :methods 1)
  (ca-row 'typedef :flags 1 :name "P" :extends '(typeref 1) :fields 1 :methods 1)
  (ca-row 'methoddef :name "Main" :signature '(0 0 8) :params 1 :flags +cg-main+
          :rva (ca-body (cg-il (list #x72 (ca-us "hello managed")) (list #x28 (ca-tok 'memberref 1)) #x1F 42 #x2A)))
  (cg-save path (ca-file :pe32 pe32 :entry (ca-tok 'methoddef 1))))

(cg-hello "hello.exe" nil)
(cg-hello "hello32.exe" t)

;;; ---- native code, out and back ------------------------------------------------------------------------
;;; class P: 1 Main, 2 lstrlenW, 3 qsort, 4 Desc, 5 Triple; delegate int Cmp(ref int, ref int): 6 .ctor, 7 Invoke

(cg-begin "native.exe")
(cg-type "MulticastDelegate")                                                        ; 3
(cg-type "Int32")                                                                    ; 4
(cg-type "UnmanagedCallersOnlyAttribute" "System.Runtime.InteropServices")           ; 5
(ca-row 'memberref :class '(typeref 5) :name ".ctor" :signature '(#x20 0 1))
(ca-row 'standalonesig :signature '(7 1 #x1D 8))                                     ; int[]
(ca-row 'standalonesig :signature '(2 1 8 8))                                        ; unmanaged stdcall int(int)
(ca-row 'typedef :name "<Module>" :fields 1 :methods 1)
(ca-row 'typedef :flags 1 :name "P" :extends '(typeref 1) :fields 1 :methods 1)
(ca-row 'typedef :flags #x101 :name "Cmp" :extends '(typeref 3) :fields 1 :methods 6)
(ca-row 'methoddef :name "Main" :signature '(0 0 8) :params 1 :flags +cg-main+
        :rva (ca-body (cg-il #x19 (list #x8D (ca-tok 'typeref 4)) #x0A                 ; new int[3]
                             #x06 #x16 #x1B #x9E  #x06 #x17 #x1F 9 #x9E  #x06 #x18 #x1D #x9E ; 5, 9, 7
                             ;; qsort(ref a[0], 3, 4, new Cmp(Desc))
                             #x06 #x16 (list #x8F (ca-tok 'typeref 4)) #x19 #xD3 #x1A #xD3
                             #x14 (list #xFE06 (ca-tok 'methoddef 4)) (list #x73 (ca-tok 'methoddef 6))
                             (list #x28 (ca-tok 'methoddef 3))
                             ;; a[0] * 10 + a[1]: 97
                             #x06 #x16 #x94 #x1F 10 #x5A #x06 #x17 #x94 #x58
                             ;; + lstrlenW("abcde"): 102
                             (list #x72 (ca-us "abcde")) (list #x28 (ca-tok 'methoddef 2)) #x58
                             ;; + Triple(4) through its native address: 114
                             #x1A (list #xFE06 (ca-tok 'methoddef 5)) (list #x29 (ca-tok 'standalonesig 2)) #x58 #x2A)
                      :locals (ca-tok 'standalonesig 1) :init t))
(ca-row 'methoddef :name "lstrlenW" :signature '(0 1 8 #x0E) :params 1 :flags (logior +cg-main+ #x2000) :implflags #x80)
(ca-row 'methoddef :name "qsort" :signature (append '(0 4 1 #x10 8 #x18 #x18 #x12) (cg-def 3)) :params 1
        :flags (logior +cg-main+ #x2000) :implflags #x80)
(ca-row 'methoddef :name "Desc" :signature '(0 2 8 #x10 8 #x10 8) :params 1 :flags +cg-main+
        :rva (ca-body (cg-il #x03 #x4A #x02 #x4A #x59 #x2A)))                         ; *b - *a
(ca-row 'methoddef :name "Triple" :signature '(0 1 8 8) :params 1 :flags +cg-main+ :rva (ca-body (cg-il #x02 #x19 #x5A #x2A)))
(ca-row 'methoddef :name ".ctor" :signature '(#x20 2 1 #x1C #x18) :params 1 :flags #x1886 :implflags 3)
(ca-row 'methoddef :name "Invoke" :signature '(#x20 2 8 #x10 8 #x10 8) :params 1 :flags #x1C6 :implflags 3)
(ca-row 'customattribute :parent '(methoddef 5) :type '(memberref 2) :value '(1 0 0 0))
(ca-row 'moduleref :name "kernel32.dll")
(ca-row 'moduleref :name "ucrtbase.dll")
(ca-row 'implmap :flags #x105 :member '(methoddef 2) :name "lstrlenW" :scope 1)       ; NoMangle, Unicode, Winapi
(ca-row 'implmap :flags #x201 :member '(methoddef 3) :name "qsort" :scope 2)          ; NoMangle, Cdecl
(cg-save "native.exe" (ca-file :entry (ca-tok 'methoddef 1)))

;;; ---- a COM interface of Direct3D 12 ---------------------------------------------------------------------
;;; class P: field iid; 1 Main, 2 D3D12CreateDevice. interface ID3D12Device: the four methods of ID3D12Object, then
;;; GetNodeCount, slot 7 ([WINESRC] include/d3d12.idl, with the interface's ID)

(cg-begin "dxdev.exe")
(cg-type "ValueType")                                                                ; 3
(cg-type "GuidAttribute" "System.Runtime.InteropServices")                           ; 4
(cg-type "InterfaceTypeAttribute" "System.Runtime.InteropServices")                  ; 5
(ca-row 'memberref :class '(typeref 4) :name ".ctor" :signature '(#x20 1 1 #x0E))
(ca-row 'memberref :class '(typeref 5) :name ".ctor" :signature '(#x20 1 1 6))
(ca-row 'standalonesig :signature (append '(7 2 #x12) (cg-def 3) '(8)))
(ca-row 'typedef :name "<Module>" :fields 1 :methods 1)
(ca-row 'typedef :flags 1 :name "P" :extends '(typeref 1) :fields 1 :methods 1)
(ca-row 'typedef :flags #x10A1 :name "ID3D12Device" :fields 2 :methods 3)
(ca-row 'typedef :flags #x109 :name "Bytes16" :extends '(typeref 3) :fields 2 :methods 8)
(ca-row 'classlayout :packing 1 :size 16 :parent 4)
(ca-row 'field :flags #x116 :name "iid" :signature (append '(6 #x11) (cg-def 4)))
(ca-row 'fieldrva :field 1 :rva (ca-data '(#xF1 #x19 #x98 #x18 #xB6 #x1D #x57 #x4B #xBE #x54 #x18 #x21 #x33 #x9B #x85 #xF7)))
(ca-row 'methoddef :name "Main" :signature '(0 0 8) :params 1 :flags +cg-main+
        :rva (ca-body (cg-il #x16 #xD3 (list #x20 #xB000) (list #x7F (ca-tok 'field 1)) #x12 0
                             (list #x28 (ca-tok 'methoddef 2)) #x0B
                             ;; GetNodeCount() + 6 + the HRESULT
                             #x06 (list #x6F (ca-tok 'methoddef 7)) #x1C #x58 #x07 #x58 #x2A)
                      :locals (ca-tok 'standalonesig 1) :init t))
(ca-row 'methoddef :name "D3D12CreateDevice" :signature (append '(0 4 8 #x18 8 #x0F 1 #x10 #x12) (cg-def 3)) :params 1
        :flags (logior +cg-main+ #x2000) :implflags #x80)
(dolist (name '("GetPrivateData" "SetPrivateData" "SetPrivateDataInterface" "SetName"))
  (ca-row 'methoddef :name name :signature '(#x20 0 1) :params 2 :flags #x5C6 :implflags #x1080))
(ca-row 'methoddef :name "GetNodeCount" :signature '(#x20 0 9) :params 2 :flags #x5C6 :implflags #x1080)
(ca-row 'param :flags 2 :sequence 4 :name "device")
(ca-row 'customattribute :parent '(typedef 3) :type '(memberref 2)
        :value (append '(1 0 36) (ca-ascii "189819f1-1db6-4b57-be54-1821339b85f7") '(0 0)))
(ca-row 'customattribute :parent '(typedef 3) :type '(memberref 3) :value '(1 0 1 0 0 0))
(ca-row 'moduleref :name "d3d12.dll")
(ca-row 'implmap :flags #x101 :member '(methoddef 2) :name "D3D12CreateDevice" :scope 1)
(cg-save "dxdev.exe" (ca-file :entry (ca-tok 'methoddef 1)))

;;; ---- a managed DLL ----------------------------------------------------------------------------------------

(cg-begin "mlib.dll")
(ca-row 'typedef :name "<Module>" :fields 1 :methods 1)
(ca-row 'typedef :flags 1 :name "L" :namespace "N" :extends '(typeref 1) :fields 1 :methods 2)
(ca-row 'methoddef :name ".cctor" :signature '(0 0 1) :params 1 :flags #x1811
        :rva (ca-body (cg-il (list #x72 (ca-us "mlib attached")) (list #x28 (ca-tok 'memberref 1)) #x2A)))
(ca-row 'methoddef :name "Add" :signature '(0 2 8 8 8) :params 1 :flags +cg-main+ :rva (ca-body '(#x02 #x03 #x58 #x2A) :tiny t))
(cg-save "mlib.dll" (ca-file :dll t))

(cg-begin "uselib.exe")
(ca-row 'assemblyref :major 1 :name "mlib")
(ca-row 'typeref :scope '(assemblyref 2) :name "L" :namespace "N")                    ; 3
(ca-row 'memberref :class '(typeref 3) :name "Add" :signature '(0 2 8 8 8))
(ca-row 'typedef :name "<Module>" :fields 1 :methods 1)
(ca-row 'typedef :flags 1 :name "P" :extends '(typeref 1) :fields 1 :methods 1)
(ca-row 'methoddef :name "Main" :signature '(0 0 8) :params 1 :flags +cg-main+
        :rva (ca-body (cg-il #x1F 41 #x18 (list #x28 (ca-tok 'memberref 2)) #x2A) :tiny t))
(cg-save "uselib.exe" (ca-file :entry (ca-tok 'methoddef 1)))

(format t "PASS: managed programs written~%")
