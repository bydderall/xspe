# SPDX-License-Identifier: GPL-3.0-or-later
# ctil_memory: ctil --memory says what it holds at each step, and the text of a function is let go once it is lowered
# (ctil_text, tools/btil/src/obj.c): the most at one time is less than all of it.
# cmake -DCTIL=<ctil> "-DINPUT=files..." -DOUT=<dir> -P memory.cmake   (no run cache: a kept run has no steps)
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --memory --set made=0 --emit ${OUT}/out.c ${INPUT} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_memory: ctil ended with ${rc}:\n${out}${err}")
endif()
foreach(step "the program is read and evaluated" "it is lowered" "it is written")
    if(NOT err MATCHES "ctil-memory: ${step}: [^\n]*objects; bytes: records [0-9]+, names [0-9]+, texts ([0-9]+) at the most of ([0-9]+)\n")
        message(FATAL_ERROR "ctil_memory: no line for \"${step}\":\n${err}")
    endif()
endforeach()
if(NOT CMAKE_MATCH_1 LESS CMAKE_MATCH_2)
    message(FATAL_ERROR "ctil_memory: no text was let go: ${CMAKE_MATCH_1} bytes at the most of ${CMAKE_MATCH_2}")
endif()
