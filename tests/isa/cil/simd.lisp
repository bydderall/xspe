;;;; tests/isa/cil/simd.lisp - vector methods by name on lanes in memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defun lanes (method elem bytes a b &optional c)
  "the 32-bit words of METHOD of Vector128 on the words A, B, C"
  (let ((cpu (fresh)))
    (words #x7100 a)
    (words #x7200 b)
    (when c (words #x7300 c))
    (words #x7400 '(7 7 7 7 7 7 7 7))
    (cil-vector-run cpu (cil-vector-code "System.Runtime.Intrinsics" "Vector128" method) elem
                    #x7400 #x7100 #x7200 (if c #x7300 0) bytes)
    (if (= (cil-exc cpu) 0)
        (with-isa (cil) (loop for i below 5 collect (mem 32 (+ #x7400 (* 4 i)))))
        (cil-exc cpu))))

(chk "add-r4" (lanes "Add" +et-r4+ 16 '(#x3FC00000 0 0 #x3F800000) '(#x3F000000 0 0 #x3F800000)) '(#x40000000 0 0 #x40000000 7))
(chk "add-i1" (lanes "Add" +et-i1+ 16 '(#xFF01FF01 0 0 0) '(#x01010101 0 0 0)) '(#x00020002 0 0 0 7))
(chk "12-bytes" (lanes "Add" +et-i4+ 12 '(1 2 3 4) '(1 1 1 1)) '(2 3 4 7 7))
(chk "gt-i4" (lanes "GreaterThan" +et-i4+ 16 '(#xFFFFFFFF 2 0 1) '(1 1 0 0)) '(0 #xFFFFFFFF 0 #xFFFFFFFF 7))
(chk "gt-u4" (lanes "GreaterThan" +et-u4+ 16 '(#xFFFFFFFF 2 0 1) '(1 1 0 0)) '(#xFFFFFFFF #xFFFFFFFF 0 #xFFFFFFFF 7))
(chk "eq-nan" (lanes "Equals" +et-r4+ 16 '(#x7FC00000 0 0 0) '(#x7FC00000 #x80000000 1 0)) '(0 #xFFFFFFFF 0 #xFFFFFFFF 7))
(chk "select" (lanes "ConditionalSelect" +et-i4+ 16 '(#xFFFF0000 0 #xFFFFFFFF 0) '(#x11111111 1 1 1) '(#x22222222 2 2 2))
     '(#x11112222 2 1 2 7))
(chk "div-i4" (lanes "Divide" +et-i4+ 16 '(4 4 4 4) '(2 2 2 2)) +exc-refused+)
(chk "no-row" (list (cil-vector-code "System.Runtime.Intrinsics.X86" "Sse" "Add") (cil-vector-code "System.Numerics" "Vector4" "Equals"))
     '(nil nil))

(chk-done "cil_simd")
