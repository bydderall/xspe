# SPDX-License-Identifier: GPL-3.0-or-later
# run.cmake: run.c, the signed loader of images, as an ELF for LV2, to be signed as every program of the package is.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<run.elf> -DCODE_MIB=<n>
#       -DDATA_MIB=<n> [-DIMAGE=<path>] -P run.cmake
# CODE_MIB, DATA_MIB: the room for an image's code, the recompiler's region in it, and for its data, all of which the
# process has from its start: those of the largest image that this loader is for.
# IMAGE: a test's, whose console gives a program no arguments: the image's path.
# It imports every function that the files of the kits' program declare: an image's imports are some of these.
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
get_filename_component(dir ${OUT} DIRECTORY)
file(MAKE_DIRECTORY ${dir})
set(callers)
file(GLOB files ${SRC}/tools/ctil/resolute/lv2/*.c ${SRC}/tools/ctil/resolute/window/*.c)
foreach(f ${files})
    file(STRINGS ${f} declared REGEX "^LV2_PRX\\(" LIMIT_COUNT 1)
    if(declared)
        list(APPEND callers ${f})
    endif()
endforeach()
set(image)
if(IMAGE)
    set(image "-DRUN_IMAGE=\"${IMAGE}\"")
endif()
xspe_lv2_program(${OUT} ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} LOADER -fno-builtin -DRUN_CODE_MIB=${CODE_MIB}
    -DRUN_DATA_MIB=${DATA_MIB} ${image} -- ${SRC}/tools/lv2/run.c -- ${callers})
