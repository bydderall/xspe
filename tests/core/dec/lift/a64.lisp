;;;; a64.lisp - functions of AArch64 lifted to SSA form: pairs of saved registers, a call, a counted loop, a selection, a division by a constant, floats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(dec-begin-program)
(a64-setup)
(put-code #x10000
          '(;; what Clang makes at -O2 of
            ;; int f(int a, int b) { return g(a + 4) + b; }
            ;; int sum(int *p, int n) { int s = 0; for (int i = 0; i < n; i++) s += p[i]; return s; }
            ;; unsigned dv(unsigned x) { return x / 10; }
            ;; int sel(int a, int b) { return a < b ? a : b + 1; }
            ;; float h(float x, float y) { return x * y + 2.0f; }
            ;; int sw(int k, int x) { switch (k) { case 0: return x + 3; case 1: return x * 5; case 2: return g(x);
            ;;                                     case 3: return x - 9; case 4: return x ^ 77; case 5: return g(x + 1); } return 0; }
            ;; struct s { short a; char b; int c; };
            ;; int fld(struct s *p) { if (p->a > 3 && p->b) { p->c = 7; return 1; } return p->c; }
            #xA9BE7BFD #x11001000 #xF9000BF3 #x910003FD #x2A0103F3 #x94003FFB #x0B130000 #xF9400BF3 #xA8C27BFD #xD65F03C0
            #x7100043F #x5400012B #xAA0003E8 #x2A1F03E0 #x2A0103E9 #xB840450A #xF1000529 #x0B000140 #x54FFFFA1 #xD65F03C0
            #x2A1F03E0 #xD65F03C0 #x529999A8 #x72B99988 #x9BA87C08 #xD363FD00 #xD65F03C0 #x6B01001F #x1A81B400 #xD65F03C0
            #x1E210800 #x1E201001 #x1E212800 #xD65F03C0 #x2A0003E8 #x7100081F #x2A1F03E0 #x5400010C #x340001E8 #x7100051F
            #x54000220 #x7100091F #x54000181 #x2A0103E0 #x14003FD4 #x71000D1F #x54000120 #x7100111F #x54000160 #x7100151F
            #x54000081 #x11000420 #x14003FCC #x11000C20 #xD65F03C0 #x51002420 #xD65F03C0 #x0B010820 #xD65F03C0 #x528009A8
            #x4A080020 #xD65F03C0 #x79C00008 #x7100111F #x540000EB #x39400808 #x340000A8 #x528000E8 #xB9000408 #x52800020
            #xD65F03C0 #xB9400400 #xD65F03C0))
(a64-sweep #x10000 #x10124)
(dec-sort-funcs)
(show-functions #'a64-lift 4)
(format t "instructions that are a call of their name: ~D~%" a64-*opaque*)
