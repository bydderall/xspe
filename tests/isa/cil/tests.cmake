# SPDX-License-Identifier: GPL-3.0-or-later
# .NET CIL (src/isa/cil): opcode table consistency (cil_optab), instruction semantics (cil_sem), arithmetic by
# operand type (cil_flt), value types and calls (cil_types), exceptions (cil_eh), 32-bit pointers (cil_w32), vector
# methods (cil_simd), and a multi-method CIL program evaluated and lowered to C (cil_prog, lower_cil).

set(cil_t ${CMAKE_CURRENT_LIST_DIR})
xspe_cil_files(cil_l "ecma335;net8")
xspe_eval_test(cil_optab ${XSPE_CORE} ${cil_l} ${cil_t}/optab.lisp)
xspe_eval_test(cil_sem ${XSPE_CORE} ${cil_l} ${cil_t}/sem.lisp)
xspe_eval_test(cil_prog ${XSPE_CORE} ${cil_l} ${cil_t}/prog.lisp ${cil_t}/run.lisp)
xspe_lower_test(cil ${XSPE_CORE} ${cil_l} ${cil_t}/prog.lisp)
foreach(part flt types eh simd)
    xspe_eval_test(cil_${part} ${XSPE_CORE} ${cil_l} ${cil_t}/kit.lisp ${cil_t}/${part}.lisp)
endforeach()
xspe_cil_files(cil_l32 "net8w32")
xspe_eval_test(cil_w32 ${XSPE_CORE} ${cil_l32} ${cil_t}/kit.lisp ${cil_t}/w32.lisp)
