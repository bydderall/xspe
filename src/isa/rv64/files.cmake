# SPDX-License-Identifier: GPL-3.0-or-later
# RISC-V RV32 / RV64 / RV128 (src/isa/rv64/README.md): the encodings from
# riscv-opcodes (+ QEMU insn32.decode for RV128; gen/, tools/isagen/rv64.lisp),
# full G semantics (I, M, A, F, D, Zicsr, Zifencei) across XLEN 32/64/128,
# guest role (exec, asm) and host role's encoders (enc) and prices (cost).
# XSPE_RV64_MODEL: the RISC-V model the build loads (model/<name>.lisp)
file(GLOB xspe_rv64_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/model ${CMAKE_CURRENT_LIST_DIR}/model/*.lisp)
list(TRANSFORM xspe_rv64_models REPLACE "\\.lisp$" "")
# As the CPU host it is RV64G: its ABI is LP64D (src/core/abi.lisp), and the recompiler multiplies
set(xspe_rv64_default rv64i)
if(XSPE_HOST STREQUAL "rv64")
    set(xspe_rv64_default rv64g)
endif()
set(XSPE_RV64_MODEL ${xspe_rv64_default} CACHE STRING "RISC-V model: src/isa/rv64/model/<model>.lisp")
set_property(CACHE XSPE_RV64_MODEL PROPERTY STRINGS ${xspe_rv64_models})
if(NOT XSPE_RV64_MODEL IN_LIST xspe_rv64_models)
    message(FATAL_ERROR "XSPE_RV64_MODEL=${XSPE_RV64_MODEL}: no such model (${xspe_rv64_models})")
endif()
function(xspe_rv64_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR})
    if(model MATCHES "^rv32")
        set(gen_file ${d}/gen/rv32.lisp)
        set(extra_files)
    elseif(model MATCHES "^rv128")
        set(gen_file ${d}/gen/rv128.lisp)
        set(extra_files ${d}/rv128.lisp)
    else()
        set(gen_file ${d}/gen/opcodes.lisp)
        set(extra_files)
    endif()
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/state.lisp
        ${d}/defrv.lisp
        ${gen_file}
        ${d}/rv64i.lisp
        ${d}/rv64m.lisp
        ${d}/rv64a.lisp
        ${d}/rv64f.lisp
        ${d}/rv64d.lisp
        ${d}/rv64zicsr.lisp
        ${extra_files}
        ${d}/exec.lisp
        ${d}/enc.lisp
        ${d}/asm.lisp
        ${d}/cost.lisp
        ${d}/abi.lisp
        PARENT_SCOPE)
endfunction()
xspe_rv64_files(xspe_rv64_model_files ${XSPE_RV64_MODEL})
list(APPEND XSPE_LISP ${xspe_rv64_model_files})
