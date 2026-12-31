# SPDX-License-Identifier: GPL-3.0-or-later
# Build rlimit_cpuid.c with xcc -O2 -static and verify getrlimit/setrlimit and cpuid (#6392).
# cmake -DXCC=... -DSRC=... -DOUT=... -P rlimit_cpuid.cmake
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND ${XCC} -O2 -static -o ${OUT} ${SRC}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -O2 -static -o ${OUT} ${SRC} failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${OUT} failed (${rc}):\n${out}${err}")
endif()
string(STRIP "${out}" stripped)
if(NOT stripped STREQUAL "rlimit_cpuid ok")
    message(FATAL_ERROR "unexpected output from ${OUT}: '${stripped}'")
endif()
