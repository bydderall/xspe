# SPDX-License-Identifier: GPL-3.0-or-later
# The decompiler (README.md): xdec-<guest>, src/core/dec lowered by ctil with the lifter of one guest's ISA (<guest>.lisp)
# and a main of its own (load.lisp, main.lisp), with the unix resolute.
if(NOT XSPE_PLATFORM STREQUAL "unix" OR WIN32)
    return()
endif()
xspe_mips_files(dec_isa_mips-vr4300 vr4300 OFF)
set(dec_isa_mips-vr4300 ${PROJECT_SOURCE_DIR}/tests/isa/mips/vrhle.lisp ${dec_isa_mips-vr4300})
set(dec_guest_mips-vr4300 ${PROJECT_SOURCE_DIR}/src/isel/guest-mips.lisp)
xspe_a64_files(dec_isa_a64 el0)
set(dec_guest_a64)
xspe_ppc_files(dec_isa_ppc-gekko gekko OFF)
set(dec_guest_ppc-gekko ${PROJECT_SOURCE_DIR}/src/isel/guest-ppc.lisp)
foreach(g mips-vr4300 a64 ppc-gekko)
    set(lisp ${XSPE_CORE} ${dec_isa_${g}} ${XSPE_ISEL_CORE} ${dec_guest_${g}} ${XSPE_CORE_ADDRSPACE} ${XSPE_CORE_DOD}
        ${PROJECT_SOURCE_DIR}/src/lib/package.lisp ${PROJECT_SOURCE_DIR}/src/lib/util.lisp ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
        ${XSPE_CORE_DEC} ${CMAKE_CURRENT_SOURCE_DIR}/load.lisp ${CMAKE_CURRENT_SOURCE_DIR}/guest.lisp
        ${CMAKE_CURRENT_SOURCE_DIR}/${g}.lisp
        ${CMAKE_CURRENT_SOURCE_DIR}/main.lisp)
    set(c ${CMAKE_CURRENT_BINARY_DIR}/xdec-${g}.c)
    add_custom_command(OUTPUT ${c}
        COMMAND $<TARGET_FILE:ctil> --emit ${c} ${xspe_ctil_cache_args} --prefix ${XSPE_PREFIX} ${lisp}
        DEPENDS ctil ${lisp} ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
        COMMENT "ctil: the decompiler for ${g} to C"
        VERBATIM)
    add_executable(xdec-${g} ${c} ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c ${xspe_rt}/unix/oss.c)
    target_compile_definitions(xdec-${g} PRIVATE CTIL_PREFIX=${XSPE_PREFIX})
    target_include_directories(xdec-${g} PRIVATE ${xspe_rt}/common ${xspe_rt}/unix ${XSPE_GEN_DIR})
    target_compile_options(xdec-${g} PRIVATE ${XSPE_HOST_C_FLAGS})
    find_package(Threads REQUIRED)
    target_link_libraries(xdec-${g} PRIVATE m Threads::Threads)
    set_source_files_properties(${c} PROPERTIES COMPILE_OPTIONS
        "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
endforeach()
