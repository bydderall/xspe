# SPDX-License-Identifier: GPL-3.0-or-later
# Programs without a C runtime (xcc --standalone) whose library makes the calls that are more than a number of the
# kernel's (src/os/linux/libc/calls.c): standalone_calls.c of those, and the programs that test the library's
# with cbcaot's runtime. Each prints its name and "ok".
# RUN and CBCAOT_A64: each of them for AArch64 too, run by RUN (an emulator of the host's, or nothing on AArch64)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
set(ENV{STANDALONE_CALLS} "this environment")
set(wrong "")

function(try label name)
    set(exe "${OUT}/${name}_${label}")
    execute_process(COMMAND "${XCC}" --syslib --standalone ${build} --libc-dir "${LIBC}" -o "${exe}" "${SRC}/${name}.c"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${build} -o ${exe} ${name}.c failed (${rc}):\n${out}${err}")
    endif()
    file(REMOVE_RECURSE "${OUT}/folder")
    file(MAKE_DIRECTORY "${OUT}/folder")
    execute_process(COMMAND ${runner} "${exe}" ${ARGN} RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err
        TIMEOUT 120)
    if(NOT rc STREQUAL "0" OR NOT "${out}${err}" STREQUAL "${name} ok\n")
        set(wrong "${wrong}${name} for ${label} ended with ${rc}:\n${out}${err}\n" PARENT_SCOPE)
    endif()
endfunction()

macro(try_all label)
    try(${label} standalone_calls "${OUT}/folder")
    try(${label} threads_sockets)
    try(${label} rlimit_cpuid)
    try(${label} system "${OUT}/folder")
    try(${label} sys_ext "${OUT}/folder")
endmacro()

set(runner)
set(build --cbcaot "${CBCAOT}")
try_all(x64)
if(CBCAOT_A64 AND DEFINED RUN)
    set(runner ${RUN})
    set(build -t aarch64-aapcs --cbcaot-a64 "${CBCAOT_A64}")
    try_all(a64)
endif()
if(NOT wrong STREQUAL "")
    message(FATAL_ERROR "${wrong}")
endif()
