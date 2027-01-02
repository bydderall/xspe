;;;; ppc.lisp - functions of PowerPC lifted to SSA form: the link register, a call, a loop on CTR, condition fields, a constant of the program, floats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

(dec-begin-program)
(gekko-setup)
(setq *dec-big-endian* 1)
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
            #x7C0802A6 #x9421FFF0 #x38630004 #x90010014 #x93C10008 #x7C9E2378 #x4800FFE9 #x7C63F214 #x83C10008 #x80010014
            #x38210010 #x7C0803A6 #x4E800020 #x2C040000 #x40810020 #x38A3FFFC #x38600000 #x7C8903A6 #x84850004 #x7C641A14
            #x4200FFF8 #x4E800020 #x38600000 #x4E800020 #x3C80CCCC #x6084CCCD #x7C632016 #x5463E8FE #x4E800020 #x7C032000
            #x4D800020 #x38640001 #x4E800020 #x3C600002 #xC0030154 #xEC2100B2 #xEC21002A #x4E800020 #x7C0802A6 #x9421FFF0
            #x7C651B78 #x2C030003 #x38600000 #x90010014 #x40800028 #x28050000 #x41820040 #x28050001 #x41820048 #x28050002
            #x4082004C #x7C832378 #x4800FF31 #x48000040 #x41820028 #x28050004 #x41820030 #x28050005 #x4082002C #x38640001
            #x4800FF11 #x48000020 #x38640003 #x48000018 #x3864FFF7 #x48000010 #x1C640005 #x48000008 #x6883004D #x80010014
            #x38210010 #x7C0803A6 #x4E800020 #xA8830000 #x2C040004 #x41800020 #x88830002 #x28040000 #x41820014 #x38800007
            #x90830004 #x38600001 #x4E800020 #x80630004 #x4E800020
            ;; jump table via CTR (bcctr masks low 2 bits): cmplwi r3,3; bgt +56; lis r4,3; slwi r3,r3,2; lwzx r4,r4,r3; mtctr r4; bctr
            #x28030003 #x41810038 #x3C800003 #x5463103A #x7C84182E #x7C8903A6 #x4E800420
            #x3860000A #x4E800020 #x38600014 #x4E800020 #x3860001E #x4E800020 #x38600028 #x4E800020 #x38600000 #x4E800020
            ;; unaligned frame word spanning two granules: stw r3,-14(r1); stw r4,-12(r1); lwz r3,-14(r1); blr
            #x9061FFF2 #x9081FFF4 #x8061FFF2 #x4E800020))
(let ((at *dec-bytes-end*))
  (dolist (w '(#x10170 #x10178 #x10180 #x10188))
    (dotimes (k 4)
      (setf (aref *dec-bytes* *dec-bytes-end*) (ldb (byte 8 (- 24 (* 8 k))) w))
      (incf *dec-bytes-end*)))
  (dec-image-add #x30000 16 at 0 0))
(gekko-sweep #x10000 #x101A8)
(dec-sort-funcs)
(show-functions #'gekko-lift 4)
(format t "instructions that are a call of their name: ~D~%" gekko-*opaque*)
