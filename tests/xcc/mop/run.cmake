# SPDX-License-Identifier: GPL-3.0-or-later
# all.c (its own start, no C library: 42 and "ok") and prog.c (the C library: prog.out and 7) linked by xcc for TARGET,
# and run with the command RUN, if there is one, or all.c alone by own.lisp: CTIL --eval, the files OWN, the ISA's step
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)
file(MAKE_DIRECTORY ${OUT})
function(one name status text)
    file(REMOVE ${OUT}/${name})
    execute_process(COMMAND ${XCC} -t ${TARGET} --cbcaot-mop ${MOP} ${ARGN} -o ${OUT}/${name} ${CMAKE_CURRENT_LIST_DIR}/${name}.c
        RESULT_VARIABLE r ERROR_VARIABLE e)
    if(NOT r EQUAL 0 OR NOT EXISTS ${OUT}/${name})
        message(FATAL_ERROR "${name}.c for ${TARGET}: xcc ended with ${r}: ${e}")
    endif()
    if(OWN AND NOT name STREQUAL "all")
        return() # some ten million steps
    elseif(OWN)
        file(WRITE ${OUT}/${name}.lisp "(in-package :core)\n(defparameter *own-elf* \"${OUT}/${name}\")\n"
            "(defparameter *own-name* \"${NAME}\")\n(defparameter *own-steps* 20000000)\n(setq *mop-declare-only* t)\n")
        execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${OWN} ${OUT}/${name}.lisp ${SOLVE} ${CMAKE_CURRENT_LIST_DIR}/own.lisp
            OUTPUT_VARIABLE o ERROR_VARIABLE e)
        if(NOT o MATCHES "^${text}status ${status}\n")
            message(FATAL_ERROR "${name}.c for ${TARGET}: not status ${status} and\n${text}but\n${o}\n${e}")
        endif()
    elseif(RUN)
        execute_process(COMMAND ${RUN} ${OUT}/${name} RESULT_VARIABLE r OUTPUT_VARIABLE o ERROR_VARIABLE e)
        if(NOT r EQUAL ${status} OR NOT o STREQUAL "${text}")
            message(FATAL_ERROR "${name}.c for ${TARGET}: status ${r}, not ${status}; output:\n${o}\nnot:\n${text}\n${e}")
        endif()
    endif()
endfunction()
file(READ ${CMAKE_CURRENT_LIST_DIR}/prog.out text)
one(all 42 "ok\n" -nostdlib)
if(NOT ALONE) # the C library has no int16_t to be built with there
    one(prog 7 "${text}")
endif()
if(NOT RUN AND NOT OWN)
    message(STATUS "linked for ${TARGET}, not run: no runner here")
endif()
