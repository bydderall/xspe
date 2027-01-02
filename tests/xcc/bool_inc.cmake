# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
function(check cc opt name)
    execute_process(COMMAND "${cc}" -std=c11 ${opt} "${SRC}" -o "${OUT}/${name}"
        COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
    execute_process(COMMAND "${OUT}/${name}" OUTPUT_VARIABLE result
        COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
    message(STATUS "${cc} ${opt}: ${result}")
    if(DEFINED reference AND NOT result STREQUAL reference)
        message(FATAL_ERROR "${cc} ${opt} gave ${result}, expected ${reference}")
    endif()
    set(reference "${result}" PARENT_SCOPE)
endfunction()

foreach(host clang gcc)
    find_program(${host}_path NAMES ${host})
    if(${host}_path)
        check("${${host}_path}" -O2 ${host})
    endif()
endforeach()
check("${XCC}" -O0 xcc0)
check("${XCC}" -O2 xcc2)
