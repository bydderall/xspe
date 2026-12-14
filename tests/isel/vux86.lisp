;; The PS2 vector units' FMAC instructions on x86-64 through the generic front (src/isel/front.lisp,
;; vux86.lisp): VF and ACC as 128-bit registers, an FMAC a lane map (src/isa/vu/micro.lisp's VU-FMAC)
;; of the EE's exact double operations (src/isa/mips/eefloat.lisp's -FORM macros). Each plan writes fd
;; (or ACC), MAC and status; it is checked on samples against the interpreter, and its proof is
;; reported. A guard leaves out the cases the plan does not take (vf0 as an operand, whose lanes are
;; constants): the recompiler falls back to the interpreter there. The products and the sums (ADD,
;; SUB) are covered; MADD's lane map (a sum of ACC and the truncated product) has no covering, and a
;; broadcast's plans (bc: four forms) run out of ctil's cons container when they are priced.
(in-package :isel)

;; the uppers VU1's blocks take as plans: each group of *VU-X86-REC-GROUPS* (src/isel/vux86.lisp) a search
;; of its own, through the search cache under the key the kit's plans use
(print-vu-x86 nil 8)
(print-vu-x86-proofs nil)
