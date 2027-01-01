# SPDX-License-Identifier: GPL-3.0-or-later
# The SuperH family (src/isa/sh/README.md, package ISA.SH): one
# description, instantiated for each CPU model of XSPE_SH_MODELS
# (model/<name>.lisp), all of them by default. Encodings from binutils
# (gen/, tools/isagen/sh.lisp); the guest role (exec, exc, asm).
# the build's models of the family (cmake/models.cmake)
xspe_isa_models(sh ${CMAKE_CURRENT_LIST_DIR} sh1 sh2 sh3 sh4)
# xspe_sh_files(<var> <models> [<bus>]): the files of a description of MODELS (a
# list of model names) in load order; BUS defaults to XSPE_SH_BUS
function(xspe_sh_files var models)
    if(ARGC GREATER 2)
        set(bus ${ARGV2})
    else()
        set(bus ${XSPE_SH_BUS})
    endif()
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    xspe_isa_model_files(model_files sh ${d} "${models}")
    set(l ${d}/package.lisp ${d}/model.lisp ${model_files} ${d}/state.lisp)
    if(bus)
        list(APPEND l ${XSPE_CORE_CPULOOP} ${d}/bus.lisp)
    endif()
    list(APPEND l ${d}/defsh.lisp ${d}/gen/opcodes.lisp ${d}/alu.lisp ${d}/move.lisp
        ${d}/flow.lisp ${d}/fpmode.lisp ${d}/fpu.lisp ${d}/mmu.lisp ${d}/exc.lisp ${d}/exec.lisp ${d}/asm.lisp
        ${d}/enc.lisp ${d}/cost.lisp ${d}/abi.lisp)
    set(${var} ${l} PARENT_SCOPE)
endfunction()
xspe_sh_files(xspe_sh_l "${XSPE_SH_MODELS}")
xspe_sh_files(XSPE_SH_FLAT "${XSPE_SH_MODELS}" OFF)
list(APPEND XSPE_LISP ${xspe_sh_l})
