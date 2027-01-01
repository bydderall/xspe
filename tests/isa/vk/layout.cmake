# SPDX-License-Identifier: GPL-3.0-or-later
# The Lisp layout of every Vulkan struct against cc and the real vulkan.h:
# tests/isa/vk/layout.lisp (run by ctil) writes a C program that checks
# sizeof, _Alignof and offsetof.
# cmake -DCTIL=... -DCC=... -DVKINC=<dir with vulkan/vulkan.h> -DINPUT="files" -DOUT=dir -P layout.cmake
# -DHEADERS="files": VKINC is a folder for the headers that these files derive (src/isa/vk/cheader.lisp), written first;
# then every type of the registry is to be there, and the files of the systems' types too
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/layouthas.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${INPUT}
    OUTPUT_FILE ${OUT}/layout.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
if(HEADERS)
    file(MAKE_DIRECTORY ${VKINC}/vulkan ${VKINC}/vk_video)
    execute_process(COMMAND ${CTIL} --eval ${HEADERS} --set vk-headers=${VKINC} COMMAND_ERROR_IS_FATAL ANY)
endif()
xspe_vk_layout_has(${VKINC} ${OUT}/has.h)
xspe_cc_build(${OUT}/layout
    FLAGS -std=c11 -Wall -Wextra -Werror -I${VKINC} -I${OUT}
    SOURCES ${OUT}/layout.c)
execute_process(COMMAND ${OUT}/layout OUTPUT_VARIABLE out RESULT_VARIABLE rc)
message(STATUS "${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "Lisp layouts differ from the C compiler's:\n${out}")
endif()
if(HEADERS)
    # the program includes no system's file: what it skips is in one of those
    file(GLOB files ${VKINC}/vulkan/*.h)
    set(text "")
    foreach(f IN LISTS files)
        file(READ ${f} t)
        string(APPEND text "${t}")
    endforeach()
    string(REGEX MATCHALL "skip [A-Za-z0-9_]+ .not in these headers" skips "${out}")
    foreach(s IN LISTS skips)
        string(REGEX REPLACE "skip ([A-Za-z0-9_]+) .*" "\\1" s "${s}")
        if(NOT text MATCHES "\ntypedef (struct|union) ${s} ${s};")
            message(FATAL_ERROR "the derived headers do not declare ${s}, a type of the registry")
        endif()
    endforeach()
endif()
