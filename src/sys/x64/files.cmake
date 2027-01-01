# SPDX-License-Identifier: GPL-3.0-or-later
# An x86-64 guest run by the interpreter (README.md), in load order: what the
# machines that use it share. The machine's parameters (XSPE_X64_PARAMS, its
# machine.cmake) come right after the package.
if(NOT XSPE_X64_PARAMS)
    message(FATAL_ERROR "src/sys/x64: the machine sets no XSPE_X64_PARAMS")
endif()
# The CPU: x86-64 (cpu.lisp), or the file the machine names in XSPE_X64_CPU (cpu-i386.lisp, cpu-a64.lisp), which has
# the run loop of cpurun.lisp after it.
if(XSPE_X64_CPU AND NOT XSPE_X64_CPU STREQUAL "cpu.lisp")
    set(xspe_x64_cpu ${CMAKE_CURRENT_LIST_DIR}/${XSPE_X64_CPU} ${CMAKE_CURRENT_LIST_DIR}/cpurun.lisp)
else()
    set(xspe_x64_cpu ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
endif()
# XSPE_X64_CPUID: CPUID answers from the instruction forms (src/isa/x86/cpuid.lisp); without it every leaf is zeros
set(xspe_x64_cpuid)
if(XSPE_X64_CPUID)
    set(xspe_x64_cpuid ${CMAKE_CURRENT_LIST_DIR}/../../isa/x86/cpuid.lisp ${CMAKE_CURRENT_LIST_DIR}/cpuid.lisp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_X64_PARAMS}
    ${xspe_x64_cpuid}
    ${xspe_x64_cpu}
    ${CMAKE_CURRENT_LIST_DIR}/pe.lisp)
