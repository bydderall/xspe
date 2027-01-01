# SPDX-License-Identifier: GPL-3.0-or-later
# Run a freestanding program and one linked with the xcc C library.
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND "${XCC}" -t "${TRIPLE}" --standalone -nostdlib
    -o "${OUT}" "${CMAKE_CURRENT_LIST_DIR}/line.c" COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND "${KIT}" --audio none --unpaced --log 0 "${OUT}"
    RESULT_VARIABLE status OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 30)
if(NOT status STREQUAL "7" OR NOT out STREQUAL "Linux user mode\n" OR NOT err STREQUAL "stderr\n${OUT}")
    message(FATAL_ERROR "Linux program exited ${status}, stdout [${out}], stderr [${err}]")
endif()

execute_process(COMMAND "${XCC}" -t "${TRIPLE}" --standalone
    -o "${OUT}-libc" "${CMAKE_CURRENT_LIST_DIR}/libc.c" COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND "${KIT}" --audio none --unpaced --log 0 "${OUT}-libc"
    RESULT_VARIABLE status OUTPUT_VARIABLE out ERROR_VARIABLE err TIMEOUT 30)
if(NOT status STREQUAL "7" OR NOT out STREQUAL "Linux malloc 42\n" OR NOT err STREQUAL "")
    message(FATAL_ERROR "${TRIPLE} libc exited ${status}, stdout [${out}], stderr [${err}]")
endif()
