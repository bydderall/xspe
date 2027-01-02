;;;; mips.lisp - functions of the VR4300 lifted to SSA form: a frame, a spill, calls, a loop, a switch, floats, likely branches.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(dec-begin-program)
(vr4300-setup)
(setq *dec-big-endian* 1)
(put-code #x80001000
          '(;; int f(int a, int b) { return g(a + 4) + b; }
            #x27BDFFE8 #xAFBF0014 #xAFA5001C #x0C000410 #x24840004 #x8FA5001C #x8FBF0014 #x27BD0018 #x03E00008 #x00451021
            0 0 0 0 0 0
            ;; 80001040: int g(int n) { s = i = 0; do { s += i; i++; } while (i < n); return s; }
            #x00001025 #x00001825 #x00431021 #x24630001 #x0064082A #x1420FFFC #x00000000 #x03E00008 #x00000000 0 0 0
            ;; 80001070: float h(float x, int i) { return i ? x * 2 : x; }, which nobody calls: x is read elsewhere too, so that
            ;; nothing says that it is given back. The taken path's instruction in a likely branch's slot
            #x3C014000 #x44812000 #x54A00001 #x46046302 #x03E00008 #x46006006 0 0
            ;; 80001090: int s(unsigned k) { switch (k) { case 0: return 7; case 1: return 9; } return 0; }, a table at 80001100
            #x2C810002 #x1020000A #x00047080 #x3C018000 #x002E0821 #x8C2E1100 #x01C00008 #x00000000 #x03E00008 #x24020007
            #x03E00008 #x24020009 #x03E00008 #x00001025 0 0 0 0 0 0 0 0 0 0 0 0 0 0))
(put-code #x80001100 '(#x800010B0 #x800010B8))
(setf (dg-flags 2) 0)
(vr4300-sweep #x80001000 #x80001100)
(dec-sort-funcs)
(show-functions #'vr4300-lift 4)
(format t "instructions that are a call of their name: ~D~%" vr4300-*opaque*)
