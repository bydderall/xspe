# SPDX-License-Identifier: GPL-3.0-or-later
# Run a freestanding program and one linked with the xcc C library.
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND "${XCC}" -t "${TRIPLE}" --standalone -nostdlib
    -o "${OUT}" "${CMAKE_CURRENT_LIST_DIR}/line.c" COMMAND_ERROR_IS_FATAL ANY)

# Keep other tests' kit-fs caches out of the guest's stderr and leave them intact.
set(work "${OUT}-run")
file(MAKE_DIRECTORY "${work}")
function(check_program image stdout stderr)
    foreach(mode IN ITEMS "" "--interp")
        execute_process(COMMAND "${KIT}" --audio none --unpaced --log 0 ${mode} "${image}"
            WORKING_DIRECTORY "${work}" RESULT_VARIABLE status OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 30)
        if(NOT status STREQUAL "7" OR NOT out STREQUAL stdout OR NOT err STREQUAL stderr)
            message(FATAL_ERROR "${image} ${mode} exited ${status}, stdout [${out}], stderr [${err}]")
        endif()
    endforeach()
endfunction()

check_program("${OUT}" "Linux user mode\n" "stderr\n${OUT}")

execute_process(COMMAND "${XCC}" -t "${TRIPLE}" --standalone
    -o "${OUT}-libc" "${CMAKE_CURRENT_LIST_DIR}/libc.c" COMMAND_ERROR_IS_FATAL ANY)
check_program("${OUT}-libc" "Linux malloc 42\n" "")

# An interpreter-only build has no blocks to count.
execute_process(COMMAND "${KIT}" --audio none --unpaced --log 1 "${OUT}-libc"
    WORKING_DIRECTORY "${work}" RESULT_VARIABLE status OUTPUT_VARIABLE log ERROR_VARIABLE err TIMEOUT 30)
if(NOT status STREQUAL "7")
    message(FATAL_ERROR "${TRIPLE} summary run exited ${status}: ${log} ${err}")
endif()
if(log MATCHES "cpu recompiled")
    if(NOT log MATCHES "instructions in blocks [1-9][0-9]*, native [1-9][0-9]*")
        message(FATAL_ERROR "${TRIPLE} did not run native instructions: ${log}")
    endif()
    message(STATUS "${TRIPLE}: ${CMAKE_MATCH_0}")
    execute_process(COMMAND "${KIT}" --audio none --unpaced --log 1 --interp "${OUT}-libc"
        WORKING_DIRECTORY "${work}" RESULT_VARIABLE status OUTPUT_VARIABLE log ERROR_VARIABLE err TIMEOUT 30)
    if(NOT status STREQUAL "7" OR NOT log MATCHES "entered 0," OR
       NOT log MATCHES "instructions in blocks 0, native 0")
        message(FATAL_ERROR "${TRIPLE} --interp exited ${status}: ${log} ${err}")
    endif()
endif()
