# SPDX-License-Identifier: GPL-3.0-or-later
# Compile and run fileshare.c on the unix resolute with the file reads that map (CTIL_FILE_MMAP) and the flat memory in
# the wide space: cmake -DCC=... -DRT=... -DOUT=dir -DTESTS=dir -DPREFIX=... -P fileshare.cmake
cmake_minimum_required(VERSION 3.28)
include(${TESTS}/prefix.cmake)
set(dir ${OUT}/fileshare)
file(MAKE_DIRECTORY ${dir})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -DCTIL_FILE_MMAP -DCTIL_MEM_IN_WMEM=39
        ${cc_prefix} ${host_inc} ${TESTS}/core/fileshare.c ${host_src} ${host_libs} -o ${dir}/fileshare${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling fileshare.c failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${dir}/fileshare${host_exe} WORKING_DIRECTORY ${dir}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "fileshare ok\n")
    message(FATAL_ERROR "fileshare failed (${rc}): ${out} ${err}")
endif()
