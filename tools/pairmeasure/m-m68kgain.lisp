(in-package :isel)
(let ((names '(isa.m68k::rts isa.m68k::rtr isa.m68k::tas.ea isa.m68k::sne.ea isa.m68k::unlk.a isa.m68k::trapv
               isa.m68k::mulsw.ea.d isa.m68k::movel.usp.a isa.m68k::movew.sr.ea isa.m68k::lslb.i.d isa.m68k::addxb.d.d
               isa.m68k::moveb.ea.ea isa.m68k::bras.rel isa.m68k::btst.d.ea)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.m68k::m68000 (isel-host :x86) :names names)
    (let ((*print-pretty* nil))
      (dolist (p plans)
        (let ((i (find-insn 'isa.m68k::m68000 (first p))))
          (format t "~(~A~) mask ~8,'0X fields ~S~%" (first p) (insn-mask i) (insn-fields i)))
        (dolist (v (cdr p)) (format t "  [~D] guards ~S~%    writes ~S~%    assume ~S~%" (first v) (second v) (third v) (fourth v))))
      (format t "refused: ~S~%" refusals))))
