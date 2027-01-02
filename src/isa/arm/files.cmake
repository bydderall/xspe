# SPDX-License-Identifier: GPL-3.0-or-later
# Unified ARM architecture (AArch32 and AArch64, src/isa/arm).
#
# An ARM processor implements one of three execution-state profiles (declared by a machine's
# XSPE_ARM_MODES, defaulting to both when unspecified):
#   a32      32-bit ARM only (ARMv3..ARMv7-A: GBA, NDS, 3DS, Vita, 3DO, Dreamcast AICA, N-Gage, Zeebo)
#   a32 a64  32-bit + 64-bit ARM (ARMv8-A with AArch32 + AArch64: Nintendo Switch)
#   a64      64-bit ARM only (AArch64-only cores: Switch 2 Cortex-A78C, Android arm64, iOS)
#
# Both XSPE_A32 and XSPE_A64 are always populated for tests, host helpers, and pair-plan search;
# XSPE_LISP (stored as XSPE_ARM) receives only the modes active for the machine/host.

# ---- AArch32 execution state (a32/, package ISA.A32) ----
# AArch32's A32, T32 and T16 (docs/a32-from-sail.md, src/isa/arm/a32/README.md): the encodings from
# sail-arm's instrs32.sail (gen/, tools/sailscaf --arm32), the semantics by hand, and the guest role (exec).
# gen/stubs.lisp is not loaded: it is the scaffold the semantics are copied from.
#
# XSPE_A32_MODELS: the CPU models the build loads (cmake/models.cmake; a32/model/<name>.lisp, each a core defmodel of
# the ISAs a32, t32, t16): a57 (ARMv8-A's AArch32, the default), a9 (ARMv7-A), a9sys (ARMv7-A at PL1/PL0),
# arm7di (ARMv3: 3DO ARM60 and Dreamcast AICA ARM7DI), arm7tdmi (ARMv4T), arm946e (ARMv5TE),
# arm926ej (ARMv5TEJ: Wii Starlet and Wii U Starbuck) or arm11 (ARMv6K, VFPv2); a machine sets its default before
# this (docs/design.md, "CPU models"). The first keeps the ISAs' names, a later one takes a32-<model> ...
# (src/isa/arm/a32/package.lisp): a machine of two lists first the one whose names the other areas use. XSPE_A32_MODEL,
# the one model's key before the list, is read as its first.
xspe_isa_old_model(a32 XSPE_A32_MODEL)
xspe_isa_models(a32 ${CMAKE_CURRENT_LIST_DIR}/a32 a57)
# xspe_a32_files(<var> <models>): the description's files before the bus and the bodies, for MODELS (a list):
# a test of one model calls it for that model (tests/isa/arm/a32/tests.cmake)
function(xspe_a32_files var models)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/a32)
    xspe_isa_model_files(model_files a32 ${d} "${models}")
    set(${var} ${d}/package.lisp ${model_files} ${d}/state.lisp PARENT_SCOPE)
endfunction()
xspe_a32_files(xspe_a32_head "${XSPE_A32_MODELS}")
set(XSPE_A32 ${xspe_a32_head})
# a machine's memory map under the loads, stores and fetches (bus.lisp), or the low 32 bits of the wide
# space (wide.lisp), before any body expands
if(XSPE_A32_BUS)
    list(APPEND XSPE_A32 ${CMAKE_CURRENT_LIST_DIR}/a32/bus.lisp)
    # and the pages its MMU found, for recompiled code (pages.lisp)
    if(XSPE_A32_PAGES)
        list(APPEND XSPE_A32 ${CMAKE_CURRENT_LIST_DIR}/a32/pages.lisp)
    endif()
elseif(XSPE_A32_WIDE)
    list(APPEND XSPE_A32 ${CMAKE_CURRENT_LIST_DIR}/a32/wide.lisp)
endif()
set(xspe_a32_body
    ${CMAKE_CURRENT_LIST_DIR}/a32/defa.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/arch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/mode.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/cp15.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/gen/enc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/shift.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/mul.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/ldm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/branch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/sys.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/priv.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/sat.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/ext.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/thumb-int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/thumb-media.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/thumb-ldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/thumb-branch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/sync.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/fpmode.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/armfp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/vfp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/vfpldst.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon-int.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon-sh.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon-fp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon-mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/neon-perm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/crypto.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/cycles.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/exec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/a32/abi.lisp
)
list(APPEND XSPE_A32 ${xspe_a32_body})
# its short-descriptor page tables (core/pt.lisp): no instruction is in them and no plan search reads them. The machines
# whose MMU they are load them in front of it
set(XSPE_A32_SHORT ${CMAKE_CURRENT_LIST_DIR}/a32/short.lisp)
# flat-memory AArch32 description without a machine's bus (a32/bus.lisp) or wide-space overlay
# (a32/wide.lisp), for cross-machine isel/rec/os tests independent of XSPE_A32_BUS / XSPE_A32_WIDE
set(XSPE_A32_FLAT ${xspe_a32_head} ${xspe_a32_body})

# ---- AArch64 execution state (a64/, package ISA.A64) ----
# AArch64 A64 (docs/a64-from-sail.md, src/isa/arm/a64/README.md): the
# encodings from ScarletNX's a64.sail (gen/, tools/sailscaf --a64), the
# semantics by hand, and the guest role (exec).
# gen/stubs.lisp is not loaded: it is the scaffold the semantics are copied from.
#
# XSPE_A64_MODEL: the CPU model the build loads (a64/model/<name>.lisp, a core defmodel of the ISA a64): el0 (a
# Switch program at EL0 under an HLE system, Horizon's, with the Cortex-A57's instructions: the default), a78c
# (a Switch 2 program at EL0 under an HLE system, with the Cortex-A78C's instructions), a57 (the Switch's
# Cortex-A57 at EL0 to EL3, with its MMU, its exceptions and interrupts, every physical access through the
# machine's bus), g4 (Google Tensor G4, ARMv9.2-A at EL0) or oryon3 (Qualcomm SM8975/Hawi Oryon 3 at EL0 to EL3,
# with MMU and ARMv9 extensions); a machine sets its default before this (src/sys/nx/machine.cmake: a57 in lle;
# src/sys/ounce/machine.cmake: a78c; src/sys/arm/qcom/machine.cmake: oryon3). sreg.lisp, el.lisp, mmu.lisp
# and bus.lisp are loaded for every model and define nothing without the :el3/:mmu features.
file(GLOB xspe_a64_models RELATIVE ${CMAKE_CURRENT_LIST_DIR}/a64/model ${CMAKE_CURRENT_LIST_DIR}/a64/model/*.lisp)
list(TRANSFORM xspe_a64_models REPLACE "\\.lisp$" "")
set(XSPE_A64_MODEL el0 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp (el0, a78c, a57, g4, oryon3)")
set_property(CACHE XSPE_A64_MODEL PROPERTY STRINGS ${xspe_a64_models})
if(NOT XSPE_A64_MODEL IN_LIST xspe_a64_models)
    message(FATAL_ERROR "XSPE_A64_MODEL=${XSPE_A64_MODEL}: no such model (${xspe_a64_models})")
endif()
# xspe_a64_files(<var> <model>): the description's files for MODEL in load order
function(xspe_a64_files var model)
    set(d ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/a64)
    set(${var}
        ${d}/package.lisp
        ${d}/model/${model}.lisp
        ${d}/sreg.lisp
        ${d}/state.lisp
        ${d}/el.lisp
        ${d}/bus.lisp
        ${d}/mmu.lisp
        ${d}/defa.lisp
        ${d}/gen/enc.lisp
        ${d}/int.lisp
        ${d}/move.lisp
        ${d}/cond.lisp
        ${d}/mul.lisp
        ${d}/branch.lisp
        ${d}/ldst.lisp
        ${d}/lse.lisp
        ${d}/pauth.lisp
        ${d}/sys.lisp
        ${d}/mte.lisp
        ${d}/sve.lisp
        ${d}/fp.lisp
        ${d}/fpmode.lisp
        ${d}/fpu.lisp
        ${d}/vldst.lisp
        ${d}/simd.lisp
        ${d}/vint.lisp
        ${d}/vlong.lisp
        ${d}/vshift.lisp
        ${d}/vperm.lisp
        ${d}/vfp.lisp
        ${d}/crypto.lisp
        ${d}/exec.lisp
        ${d}/cost.lisp
        ${d}/abi.lisp
        PARENT_SCOPE)
endfunction()
xspe_a64_files(XSPE_A64 ${XSPE_A64_MODEL})

# Pair-model registration for src/isel/files.cmake: a32 and a64 pairs (a32x86, a64x86, a64a64, ...)
set(XSPE_PAIR_MODELS_arm a32 a64)

# Active ARM execution states for this machine/host
if(DEFINED XSPE_ARM_MODES AND XSPE_ARM_MODES)
    set(xspe_arm_modes ${XSPE_ARM_MODES})
    foreach(m ${xspe_arm_modes})
        if(NOT m STREQUAL "a32" AND NOT m STREQUAL "a64")
            message(FATAL_ERROR "XSPE_ARM_MODES: unknown mode '${m}' (expected a32 and/or a64)")
        endif()
    endforeach()
else()
    set(xspe_arm_modes a32 a64)
endif()
set(XSPE_GUEST_SUB_ISAS_arm ${xspe_arm_modes})

if("a32" IN_LIST xspe_arm_modes)
    list(APPEND XSPE_LISP ${XSPE_A32})
endif()
if("a64" IN_LIST xspe_arm_modes OR XSPE_HOST STREQUAL "a64")
    if(XSPE_HOST STREQUAL "a64")
        include(${PROJECT_SOURCE_DIR}/cmake/costauto.cmake)
        xspe_cost_a64_models(xspe_a64_cost_models)
        set(XSPE_COST_CPU auto CACHE STRING "A64 cost model: src/isa/arm/a64/cost.lisp model, generic, or auto")
        set_property(CACHE XSPE_COST_CPU PROPERTY STRINGS auto ${xspe_a64_cost_models})
        set(xspe_a64_cost ${XSPE_COST_CPU})
        if(xspe_a64_cost STREQUAL "auto")
            if(DEFINED XSPE_HOST_COST_CPU AND NOT XSPE_HOST_COST_CPU STREQUAL "")
                set(xspe_a64_cost ${XSPE_HOST_COST_CPU})
            else()
                set(xspe_a64_cost generic)
            endif()
        endif()
        if(NOT xspe_a64_cost IN_LIST xspe_a64_cost_models)
            message(FATAL_ERROR "XSPE_COST_CPU=${xspe_a64_cost}: no such A64 cost model (${xspe_a64_cost_models})")
        endif()
        if(DEFINED XSPE_GEN_DIR AND NOT XSPE_GEN_DIR STREQUAL "")
            set(_xspe_a64_cost_lisp ${XSPE_GEN_DIR}/a64cost-${xspe_a64_cost}.lisp)
            if(xspe_a64_cost STREQUAL "generic")
                set(_xspe_a64_cost_val "nil")
            else()
                set(_xspe_a64_cost_val "'isa.a64::${xspe_a64_cost}")
            endif()
            set(_xspe_a64_cost_body ";;;; a64cost.lisp - selected A64 host CPU cost model (XSPE_COST_CPU). GENERATED.\n(in-package :core)\n(eval-when (:compile-toplevel :load-toplevel :execute)\n  (setq *cost-cpu* ${_xspe_a64_cost_val}))\n")
            set(_xspe_a64_cost_old "")
            if(EXISTS "${_xspe_a64_cost_lisp}")
                file(READ "${_xspe_a64_cost_lisp}" _xspe_a64_cost_old)
            endif()
            if(NOT _xspe_a64_cost_old STREQUAL "${_xspe_a64_cost_body}")
                file(MAKE_DIRECTORY "${XSPE_GEN_DIR}")
                file(WRITE "${_xspe_a64_cost_lisp}" "${_xspe_a64_cost_body}")
            endif()
            list(APPEND XSPE_A64 ${_xspe_a64_cost_lisp})
        endif()
    endif()
    list(APPEND XSPE_LISP ${XSPE_A64})
endif()
