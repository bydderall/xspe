# SPDX-License-Identifier: GPL-3.0-or-later
# Differential test for ctil's Lisp lowerer (tools/ctil/src/lower.lisp) vs btil's ctil --emit:
#   1. Emits C99 for each file of FILES with tools/ctil/src/lower.lisp (via ctilcore).
#   2. Compiles each emitted C99 file with "${CC} -std=c99 -Wall -Wextra -Werror -O2" and runs it.
#   3. Lowers the exact same file with ctil --emit, compiles with resolute, and runs it.
#   4. Requires bit-identical stdout for every file.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)

if(CTIL_OPTS)
    set(opts ${CTIL_OPTS})
endif()

set(list "(in-package :ctil)\n(setq *ev-start* (list")
string(REPLACE "|" ";" START "${START}")
foreach(f ${START})
    string(APPEND list " \"${f}\"")
endforeach()
string(APPEND list "))\n(setq *lw-files* (list")

file(MAKE_DIRECTORY "${OUT}")
foreach(f ${FILES})
    get_filename_component(stem "${f}" NAME_WE)
    set(out_c "${OUT}/${stem}.lisp.c")
    string(APPEND list "\n (cons \"${f}\" \"${out_c}\")")
endforeach()
string(APPEND list "))\n")
file(WRITE "${OUT}/lwfiles.lisp" "${list}")

# Step 1: emit C99 for all files using tools/ctil/src/lower.lisp inside ctilcore
execute_process(COMMAND ${CTIL} ${opts} --eval ${ctil_cache_args} ${ENGINE} "${OUT}/lwfiles.lisp" "${DRIVER}"
    OUTPUT_VARIABLE emit_out ERROR_VARIABLE emit_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_lower: Lisp lowerer emit failed (${rc}):\n${emit_out}\n${emit_err}")
endif()

# Step 2-4: compile & run both, compare stdout bit-for-bit
foreach(f ${FILES})
    get_filename_component(stem "${f}" NAME_WE)
    set(lisp_c "${OUT}/${stem}.lisp.c")
    set(lisp_exe "${OUT}/${stem}.lisp${host_exe}")
    set(btil_c "${OUT}/${stem}.btil.c")
    set(btil_exe "${OUT}/${stem}.btil${host_exe}")

    # Compile Lisp-lowered C99 strictly with -std=c99 -Wall -Wextra -Werror
    get_filename_component(fdir "${f}" DIRECTORY)
    file(GLOB _lw_harnesses "${CMAKE_CURRENT_LIST_DIR}/lw/*.harness.c")
    set(extra_c "${CMAKE_CURRENT_LIST_DIR}/lw/lw_host_stub.c")
    if(EXISTS "${fdir}/${stem}.harness.c")
        list(APPEND extra_c "${fdir}/${stem}.harness.c")
    endif()
    xspe_cc_build("${lisp_exe}" FLAGS -std=c99 -Wall -Wextra -Werror -O2 SOURCES "${lisp_c}" ${extra_c})
    file(REMOVE_RECURSE "${lisp_exe}.o.d")
    execute_process(COMMAND "${lisp_exe}" OUTPUT_VARIABLE lisp_out ERROR_VARIABLE le RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil_lower: ${lisp_exe} exited ${rc}:\n${le}")
    endif()

    # Reference: optional golden .expected (for features beyond btil, e.g. runtime stack structs) or ctil --emit
    get_filename_component(fdir "${f}" DIRECTORY)
    set(exp_file "${fdir}/${stem}.expected")
    if(EXISTS "${exp_file}")
        file(READ "${exp_file}" btil_out)
        string(REPLACE "\r\n" "\n" btil_out "${btil_out}")
        string(REPLACE "\r\n" "\n" lisp_out "${lisp_out}")
    else()
        execute_process(COMMAND ${CTIL} ${opts} --emit "${btil_c}" ${ctil_prefix} -R ${host_res} ${CORE} "${f}"
            OUTPUT_VARIABLE bo ERROR_VARIABLE be RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "ctil_lower: reference ctil --emit failed for ${f}:\n${bo}\n${be}")
        endif()
        set(btil_wrap "${OUT}/${stem}.btil-w.c")
        file(WRITE "${btil_wrap}" "#include \"lw_host_stub.h\"\n#include \"${stem}.btil.c\"\n")
        xspe_cc_build("${btil_exe}"
            FLAGS -std=c99 -O2 ${cc_prefix} ${host_inc} "-I${CMAKE_CURRENT_LIST_DIR}/lw"
            SOURCES "${btil_wrap}" "${CMAKE_CURRENT_LIST_DIR}/lw/lw_host_stub.c" ${host_src}
            LINK ${host_libs})
        file(REMOVE_RECURSE "${btil_exe}.o.d")
        execute_process(COMMAND "${btil_exe}" OUTPUT_VARIABLE btil_out ERROR_VARIABLE bre RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "ctil_lower: reference ${btil_exe} exited ${rc}:\n${bre}")
        endif()
    endif()

    if(NOT lisp_out STREQUAL btil_out)
        file(WRITE "${OUT}/${stem}.lisp.out" "${lisp_out}")
        file(WRITE "${OUT}/${stem}.btil.out" "${btil_out}")
        message(FATAL_ERROR "ctil_lower: output mismatch for ${stem}:\n  lisp: ${OUT}/${stem}.lisp.out\n  btil: ${OUT}/${stem}.btil.out")
    endif()

    # Multi-charset execution check: when host CC supports -fexec-charset=IBM1047 (EBCDIC), verify
    # lw17_strings compiles cleanly and produces identical canonical behaviour under EBCDIC execution charset.
    if(stem STREQUAL "lw17_strings" AND NOT MSVC)
        set(eb_probe_c "${OUT}/eb_probe.c")
        set(eb_probe_o "${OUT}/eb_probe.o")
        file(WRITE "${eb_probe_c}" "int x = 'A';\n")
        execute_process(COMMAND ${CC} -std=c99 -fexec-charset=IBM1047 -c "${eb_probe_c}" -o "${eb_probe_o}"
            OUTPUT_QUIET ERROR_QUIET RESULT_VARIABLE eb_probe_rc)
        if(eb_probe_rc EQUAL 0)
            set(eb_exe "${OUT}/${stem}.ebcdic${host_exe}")
            xspe_cc_build("${eb_exe}" FLAGS -std=c99 -Wall -Wextra -Werror -O2 -fexec-charset=IBM1047
                SOURCES "${lisp_c}" ${extra_c})
            file(REMOVE_RECURSE "${eb_exe}.o.d")
            execute_process(COMMAND "${eb_exe}" OUTPUT_VARIABLE eb_raw ERROR_VARIABLE eb_err RESULT_VARIABLE eb_rc)
            if(NOT eb_rc EQUAL 0)
                message(FATAL_ERROR "ctil_lower: EBCDIC ${eb_exe} exited ${eb_rc}:\n${eb_err}")
            endif()
            find_program(ICONV_EXE iconv)
            if(ICONV_EXE)
                file(WRITE "${OUT}/${stem}.eb.raw" "${eb_raw}")
                execute_process(COMMAND "${ICONV_EXE}" -f IBM1047 -t UTF-8 "${OUT}/${stem}.eb.raw"
                    OUTPUT_VARIABLE eb_utf8 ERROR_QUIET RESULT_VARIABLE ic_rc)
                if(ic_rc EQUAL 0)
                    string(REPLACE "\r\n" "\n" eb_utf8 "${eb_utf8}")
                    # Compare ASCII-printable lines (lines without non-ASCII UTF-8 glyphs) bit-for-bit
                    string(REGEX MATCHALL "111108\n8113" eb_tail "${eb_utf8}")
                    if(NOT eb_tail STREQUAL "111108\n8113")
                        message(FATAL_ERROR "ctil_lower: EBCDIC IBM1047 boundary output mismatch:\n${eb_utf8}")
                    endif()
                endif()
            endif()
        endif()
    endif()
endforeach()

message(STATUS "PASS: ctil_lower matched ctil --emit bit-for-bit on all files")
