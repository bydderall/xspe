# SPDX-License-Identifier: GPL-3.0-or-later
# tool.cmake: a tool of the build, written in Lisp, as a program for LV2, to be signed as every program of the package is. It is
# lowered with the lv2 resolute and the host functions in Lisp, and its memory comes where it is touched
# (tools/ctil/resolute/lv2/lazy.h): what it needs depends on its input, and its tables have the bounds of a PC's. That, and the
# screen that it has while it works, follow from what LV2 is (cmake/platforms.cmake).
# cmake -DNAME=<the program's name, whose options and log are beside it> -DPREFIX=<ctil's --prefix> -DWINDOW=<bytes of guest
#       memory> -DLISP=<its Lisp files> [-DARGS=<more of ctil's arguments>] [-DDEFS=<the C's options>] [-DMORE=<more C files>]
#       [-DHOME=<the folder that it is in, where the system that starts it does not say so: our PS3 kit>]
#       -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<folder> -P tool.cmake -> OUT/NAME.elf
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
include(${SRC}/cmake/platforms.cmake)
xspe_platform_tool(tool_defs tool_srcs lv2)
file(MAKE_DIRECTORY ${OUT})
set(rt ${SRC}/tools/ctil/resolute)
list(TRANSFORM tool_srcs PREPEND ${rt}/)
xspe_lv2_lisp_host(host ${SRC})
set(lisp ${LISP} ${SRC}/src/lib/gstruct.lisp ${host})
list(REMOVE_DUPLICATES lisp)
execute_process(COMMAND ${CTIL} ${CTIL_OPTS} ${ARGS} --emit ${OUT}/${NAME}.c --emit-host-h ${OUT}/${NAME}_host.h -R lv2
        --prefix ${PREFIX} ${lisp}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lowering ${NAME} for LV2 failed (${rc}): ${err}${out}")
endif()
file(WRITE ${OUT}/lv2parts.h "#define CTIL_LV2_PARTS {0u,0u}\n")
set(home)
if(HOME)
    set(home "-DLV2_PROGRAM=\"${HOME}/${NAME}.self\"")
endif()
string(TOUPPER ${PREFIX} env)
xspe_lv2_program(${OUT}/${NAME}.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
    -I${rt}/unix -I${rt}/console -I${rt}/common -I${OUT} -fno-builtin -Wno-unused-variable -Wno-unused-label
    -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
    "-DCTIL_HOST_H=\"${NAME}_host.h\"" -DCTIL_LV2_LISP_HOST ${tool_defs} -DCTIL_WINDOW_LV2 -DCTIL_ONE_THREAD
    -DCTIL_PREFIX=${PREFIX}
    "-DCTIL_ENV_PREFIX=\"${env}_\"" -DCTIL_MEM_WINDOW=${WINDOW}u -DCTIL_WINDOW_NO_VULKAN -DCTIL_AUDIO_NONE -DCTIL_INPUT_NONE
    ${home} ${DEFS}
    -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${tool_srcs} ${rt}/window/winlv2.c ${rt}/window/lv2rsx.c ${MORE} ${OUT}/${NAME}.c)
