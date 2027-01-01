# SPDX-License-Identifier: GPL-3.0-or-later
# The kit's C by xcc (XSPE_KIT_CC=xcc, cmake/kitcc.cmake): KITC by xcc -c --tu-obj through the translator CBCAOT, with the
# kit's compile definitions and include directories, into the object OUT, which links in kit.c's place. It is an object as
# any other compiler's: its functions have the host's calls and its data is where the system's linker and loader put it.
# With IMAGE (Windows, kitcc.cmake) KITC by xcc --native --exe is an image of the C bitcode, IMAGE, and that by cbcaot
# the object OUT, which cbcaot_lib runs.
# cmake -DXCC=... -DCBCAOT=... -DKITC=kit.c [-DIMAGE=kit.img -DFMT=coff] -DOUT=kit.aot.o -DDEFS="A|B=1|..." -DINCS="dir|..."
#       -P kitcc-aot.cmake
cmake_minimum_required(VERSION 3.28)
string(REPLACE "|" ";" defs "${DEFS}")
string(REPLACE "|" ";" incs "${INCS}")
set(args)
foreach(d ${defs})
    list(APPEND args -D ${d})
endforeach()
foreach(i ${incs})
    list(APPEND args -I ${i})
endforeach()
# the kit is for the build's CPU, as its own recompiler's code is (gen/hostcpu.lisp)
if(IMAGE)
    execute_process(COMMAND ${XCC} --native --exe ${IMAGE} ${args} ${KITC} RESULT_VARIABLE rc ERROR_VARIABLE err)
    set(said "${err}")
    set(step "xcc --native --exe on ${KITC}")
    if(rc EQUAL 0)
        execute_process(COMMAND ${CBCAOT} --march=native --format=${FMT} ${IMAGE} OUTPUT_FILE ${OUT}.part
            RESULT_VARIABLE rc ERROR_VARIABLE err)
        string(APPEND said "${err}")
        set(step "cbcaot on ${IMAGE}")
    endif()
else()
    execute_process(COMMAND ${XCC} --cbcaot ${CBCAOT} --cbcaot-a64 ${CBCAOT} -march=native -c --tu-obj -o ${OUT}.part ${args} ${KITC}
        RESULT_VARIABLE rc ERROR_VARIABLE said)
    set(step "xcc -c --tu-obj on ${KITC}")
endif()
if(NOT rc EQUAL 0)
    file(REMOVE ${OUT}.part ${OUT}.part.cbc)
    message(FATAL_ERROR "${step} ended with ${rc}:\n${said}")
endif()
if(said)
    message("${said}")
endif()
file(RENAME ${OUT}.part ${OUT})
