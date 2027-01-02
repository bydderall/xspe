# SPDX-License-Identifier: GPL-3.0-or-later
# lv2elf as a program of LV2 (tools/lv2/tool.cmake), run in our PS3 kit: the program that it links from the objects of least.c
# is, byte for byte, the one that the PC's lv2elf links from them, and what it refuses ends it with a status.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<dir> -DKIT=<PS3 kit>
#       -DLV2ELF=<the PC's lv2elf> -DLISP=<its Lisp files> [-DFLASH=<a PS3's dev_flash>] -P tool.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
file(REMOVE_RECURSE ${OUT})
set(home ${OUT}/fs/app_home)
file(MAKE_DIRECTORY ${home} ${OUT}/least)
xspe_lv2_program(${OUT}/least/least.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} -fno-builtin
    -- ${CMAKE_CURRENT_LIST_DIR}/least.c)
file(GLOB objs RELATIVE ${OUT}/least ${OUT}/least/*.o)
execute_process(COMMAND ${LV2ELF} -o ${OUT}/least/pc.elf ${objs} WORKING_DIRECTORY ${OUT}/least
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the PC's lv2elf failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -DNAME=lv2elf -DPREFIX=lv2elf -DWINDOW=0x800000 "-DLISP=${LISP}" -DHOME=/app_home
        -DCTIL=${CTIL} -DCTIL_OPTS=${CTIL_OPTS} -DCC=${CC} -DLLD=${LLD} -DSRC=${SRC} -DOUT=${OUT}/tool
        -P ${SRC}/tools/lv2/tool.cmake
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2elf.self was not made (${rc}): ${err}${out}")
endif()
foreach(o ${objs})
    file(COPY_FILE ${OUT}/least/${o} ${home}/${o})
endforeach()
set(flash)
if(FLASH)
    set(flash --flash ${FLASH})
endif()
# lv2elf.self with these OPTIONS, a line each, as the menu gives them -> its log; STATUS: how it has to end
function(link options status)
    file(REMOVE ${home}/lv2elf.log ${home}/out.self)
    list(JOIN options "\n" options)
    file(WRITE ${home}/lv2elf.txt "${options}\n")
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
            ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs ${flash} --tty ${OUT}/tty.log ${OUT}/tool/lv2elf.elf
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 100)
    set(log "")
    if(EXISTS ${home}/lv2elf.log)
        file(READ ${home}/lv2elf.log log)
    endif()
    if(NOT rc EQUAL 0 OR NOT log MATCHES "lv2elf: memory on demand took [1-9][^\n]+\n[^\n]+\n[^\n]*lv2elf: exit status ${status}\n$")
        message(FATAL_ERROR "lv2elf.self did not end with status ${status} (the kit: ${rc}):\n${log}${err}")
    endif()
    set(log "${log}" PARENT_SCOPE)
endfunction()
list(TRANSFORM objs PREPEND /app_home/ OUTPUT_VARIABLE there)
link("-o;/app_home/out.self;${there}" 0)
file(SHA256 ${OUT}/least/pc.elf pc)
file(SHA256 ${home}/out.self console)
if(NOT pc STREQUAL console)
    message(FATAL_ERROR "the console's program is another than the PC's: ${home}/out.self, ${OUT}/least/pc.elf")
endif()
message("${log}")
list(GET there 0 one)
link("-o;/app_home/out.self;${one};${one}" 1)
if(NOT log MATCHES "duplicate symbol")
    message(FATAL_ERROR "the same object twice was not refused for that:\n${log}")
endif()
message("PASS")
