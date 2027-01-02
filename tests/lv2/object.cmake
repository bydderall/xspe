# SPDX-License-Identifier: GPL-3.0-or-later
# An object of xcc's bitcode as the PS3 kit's own code is, big-endian PowerPC64 under version 2 of the ELF ABI:
# tests/xcc/objstack.c, objargs.c, objfloat.c and objfield.c as an image (xcc -c --tu-image), its object by cbcaot_ppc64v2
# --tu-obj, linked with the lv2 resolute's core and a host's side by clang (objhost.c), and run in this build's PS3 kit. The
# program prints what the same source by clang does.
# cmake -DXCC=<xcc> -DCBCAOT=<cbcaot_ppc64v2> -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld>
#       -DSRC=<source> -DOUT=<dir> -DKIT=<PS3 kit> [-DFLASH=<a PS3's dev_flash>] -P object.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/inc ${OUT}/fs/app_home)
set(rt ${SRC}/tools/ctil/resolute)
file(WRITE ${OUT}/lv2parts.h "#define CTIL_LV2_PARTS {0x0u,1u}\n#define CTIL_LV2_CODE_MIB 1\n")
file(WRITE ${OUT}/inc/stdio.h "int printf(const char *f, ...);\n")
file(WRITE ${OUT}/inc/stdlib.h
    "#include <stddef.h>\nvoid qsort(void *at, size_t n, size_t size, int (*less)(const void *, const void *));\n")
# the lv2 resolute has the program's main
set(stack ${OUT}/stack.c)
file(WRITE ${stack} "#define main object_main\n#include \"${SRC}/tests/xcc/objstack.c\"\n")
foreach(part objargs objfloat objfield)
    file(APPEND ${stack} "#include \"${CMAKE_CURRENT_LIST_DIR}/${part}.c\"\n")
endforeach()

function(program name)
    file(MAKE_DIRECTORY ${OUT}/${name})
    file(COPY_FILE ${OUT}/lv2parts.h ${OUT}/${name}/lv2parts.h)
    xspe_lv2_program(${OUT}/${name}/object.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
        -I${rt}/unix -I${rt}/console -I${rt}/common -I${CMAKE_CURRENT_LIST_DIR} -I${OUT}/inc -Wno-unused-function -fno-builtin
        -DCTIL_PREFIX=kit "-DCTIL_ENV_PREFIX=\"KIT_\"" -DCTIL_ONE_THREAD -DCTIL_WINDOW_NO_VULKAN -DCTIL_AUDIO_NONE
        -DCTIL_INPUT_NONE -DCTIL_MEM_WINDOW=0x10000000u
        -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${CMAKE_CURRENT_LIST_DIR}/objhost.c ${ARGN})
    set(flash)
    if(FLASH)
        set(flash --flash ${FLASH})
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
            ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs ${flash} --tty ${OUT}/${name}/tty.log ${OUT}/${name}/object.elf
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 100)
    file(WRITE ${OUT}/${name}/log.txt "${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name}: the PS3 kit failed (${rc}); see ${OUT}/${name}/log.txt\n${err}")
    endif()
    file(READ ${OUT}/${name}/tty.log tty)
    # what the resolute says of the program's memory is not the program's
    string(REGEX REPLACE "(^|\n)(kit: [^\n]*\n)+" "\\1" tty "${tty}")
    set(tty "${tty}" PARENT_SCOPE)
endfunction()

program(by_cc ${stack})
set(want "${tty}")
if(NOT want MATCHES "^depth 10000 500, cycles 0 1 2251\n.*\n123456789\nplaces 1 2 3 4 5 6 7 8 9 -10 -11 12 -1\n108126 -1234567884\nsingle .*widths: -?[0-9]+\nfields -?[0-9]+ -?[0-9]+ -?[0-9]+\nobject: PASS\n$")
    message(FATAL_ERROR "the build's compiler gives a program that prints:\n${want}")
endif()
foreach(opt -O0 -O2)
    foreach(step "${XCC};-t;ppc64-elfv2;${opt};-I${OUT}/inc;-I${xspe_lv2_inc};-c;--tu-image;-o;${OUT}/stack${opt}.img;${stack}"
            "${CBCAOT};--tu-obj;${OUT}/stack${opt}.o;${OUT}/stack${opt}.img")
        execute_process(COMMAND ${step} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0)
            list(JOIN step " " line)
            message(FATAL_ERROR "${line}\nended with ${rc}:\n${o}${e}")
        endif()
    endforeach()
    program(by_xcc${opt} ${OUT}/stack${opt}.o)
    if(NOT tty STREQUAL want)
        message(FATAL_ERROR "xcc ${opt}: the program prints\n${tty}and the build's compiler's\n${want}")
    endif()
endforeach()
