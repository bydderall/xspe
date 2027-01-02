# SPDX-License-Identifier: GPL-3.0-or-later
# make.self (tools/lv2/make.c) and the steps that it starts. Our PS3 kit says what a program would start and ends with it
# (src/sys/ps3/lv2/prx4user.lisp), so this script starts that one, as LV2 does, until it is the menu's turn.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<dir> -DKIT=<PS3 kit>
#       [-DFLASH=<a PS3's dev_flash>] -P make.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
file(REMOVE_RECURSE ${OUT})
set(home ${OUT}/fs/app_home)
file(MAKE_DIRECTORY ${home})
set(rt ${SRC}/tools/ctil/resolute)
file(WRITE ${OUT}/lv2parts.h "#define CTIL_LV2_PARTS {0x0u,1u},{0x02000000u,1u}\n")
foreach(which one two)
    xspe_lv2_program(${OUT}/${which}.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
        -I${rt}/unix -I${rt}/console -I${rt}/common -I${CMAKE_CURRENT_LIST_DIR} -fno-builtin
        -DCTIL_PREFIX=kit "-DCTIL_ENV_PREFIX=\"KIT_\"" -DCTIL_ONE_THREAD -DCTIL_WINDOW_NO_VULKAN -DCTIL_AUDIO_NONE
        -DCTIL_INPUT_NONE -DCTIL_MEM_WINDOW=0x10000000u "-DLV2_PROGRAM=\"/app_home/${which}.self\""
        -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${CMAKE_CURRENT_LIST_DIR}/step.c)
    file(COPY_FILE ${OUT}/${which}.elf ${home}/${which}.self)
endforeach()
execute_process(COMMAND ${CMAKE_COMMAND} -DCTIL=${CTIL} -DCTIL_OPTS=${CTIL_OPTS} -DCC=${CC} -DLLD=${LLD} -DSRC=${SRC}
        -DOUT=${OUT}/make/make.elf -P ${SRC}/tools/lv2/make.cmake
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "make.self was not made (${rc}): ${err}")
endif()
file(COPY_FILE ${OUT}/make/make.elf ${home}/make.self)
file(COPY_FILE ${OUT}/one.elf ${home}/bar.self)
set(flash)
if(FLASH)
    set(flash --flash ${FLASH})
endif()
# make.state's line STATE ("go N" or "at N") for RECIPE, with its length and its sum (FNV-1a) -> OUT; "" stays
function(state_of out state recipe)
    set(${out} "" PARENT_SCOPE)
    if(NOT state)
        return()
    endif()
    string(HEX "${recipe}" hex)
    string(REGEX MATCHALL ".." hex "${hex}")
    list(LENGTH hex n)
    set(sum 2166136261)
    foreach(byte IN LISTS hex)
        math(EXPR sum "((${sum} ^ 0x${byte}) * 16777619) & 0xFFFFFFFF")
    endforeach()
    set(${out} "${state} ${n} ${sum}\n" PARENT_SCOPE)
endfunction()
# the recipe RECIPE from make.state STATE ("": there is none), left by it or by the recipe ARGV6, to the menu: the programs that
# ran are RAN, make.log is LOG and make.state then LEFT. A program whose end starts no other ends it too
function(make name recipe state ran log left)
    file(REMOVE ${home}/make.state)
    file(WRITE ${home}/make.txt "${recipe}")
    set(of "${recipe}")
    if(ARGC GREATER 6)
        set(of "${ARGV6}")
    endif()
    state_of(state "${state}" "${of}")
    state_of(left "${left}" "${recipe}")
    if(state)
        file(WRITE ${home}/make.state "${state}")
    endif()
    set(program make)
    set(did)
    while(program AND NOT program STREQUAL "bar")
        list(APPEND did ${program})
        list(LENGTH did n)
        if(n GREATER 9)
            message(FATAL_ERROR "${name}: no end after ${did}")
        endif()
        set(elf ${OUT}/${program}.elf)
        if(program STREQUAL "make")
            set(elf ${OUT}/make/make.elf)
        endif()
        execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
                ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs ${flash} --tty ${OUT}/${name}.${n}.tty ${elf}
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
        file(WRITE ${OUT}/${name}.${n}.txt "${out}${err}")
        set(program)
        if("${out}${err}" MATCHES "exitspawn of /app_home/([a-z]+)[.]self:")
            set(program ${CMAKE_MATCH_1})
        endif()
    endwhile()
    list(APPEND did ${program})
    if(NOT did STREQUAL ran)
        message(FATAL_ERROR "${name}: these ran: ${did}; it should be ${ran}; see ${OUT}/${name}.*.txt")
    endif()
    file(READ ${home}/make.log text)
    if(NOT text MATCHES "^${log}\n$")
        message(FATAL_ERROR "${name}: make.log does not say what it should:\n${text}")
    endif()
    set(text)
    if(EXISTS ${home}/make.state)
        file(READ ${home}/make.state text)
    endif()
    if(NOT "${text}" STREQUAL "${left}")
        message(FATAL_ERROR "${name}: make.state is \"${text}\", not \"${left}\"")
    endif()
endfunction()
# step N of the last recipe said SAYS
function(said n says)
    file(READ ${home}/make.${n}.log text)
    string(REGEX REPLACE "(^|\n)\\[ *[0-9]+\\.[0-9][0-9][0-9]\\] " "\\1" text "${text}")
    if(NOT text MATCHES "${says}")
        message(FATAL_ERROR "make.${n}.log does not say what it should:\n${text}")
    endif()
endfunction()
set(free "MiB, [0-9]+ of 213 are free")
set(first "step first 20 one.self\n--status 0\na file's name\n")
# three steps, two of them by one program, each with its own options and log
make(right "${first}step second 30 two.self\nstep third 20 one.self\n--status 0\nanother\n" "" "make;one;make;two;make;one;make;bar"
    "\\[1/3\\] first: needs 20 ${free}\n\\[2/3\\] second: needs 30 ${free}\n\\[3/3\\] third: needs 20 ${free}\nmake: done" "")
said(1 "an option: --status\nan option: 0\nan option: a file's name\nkit: the run is over, status 0\nkit: LV2 has [0-9]+ KiB free of 218112\n")
said(2 "the run is over, status 0\n")
said(3 "an option: 0\nan option: another\nkit: the run is over")
# one that fails ends it, and the next time begins with it
make(fails "${first}step second 30 two.self\n--status 3\n" "" "make;one;make;two;make;bar"
    "\\[1/2\\] first: needs 20 ${free}\n\\[2/2\\] second: needs 30 ${free}\nmake: second ended with status 3: make.2.log" "go 2")
set(two "${first}step second 30 two.self\n--status 0\n")
file(REMOVE ${home}/two.self)
make(absent "${two}" "" "make;one;make;bar"
    "\\[1/2\\] first: needs 20 ${free}\n\\[2/2\\] second: needs 30 ${free}\nmake: there is no /app_home/two.self" "go 2")
file(COPY_FILE ${OUT}/two.elf ${home}/two.self)
make(again "${two}" "go 2" "make;two;make;bar" "\\[2/2\\] second: needs 30 ${free}\nmake: done" "")
# what another recipe left, a longer one or a shorter one, by a step that failed or by one that is gone: from the first step
set(whole "\\[1/2\\] first: needs 20 ${free}\n\\[2/2\\] second: needs 30 ${free}\nmake: done")
make(shorter "${two}" "go 3" "make;one;make;two;make;bar" "${whole}" "" "${two}${two}")
make(longer "${two}" "go 2" "make;one;make;two;make;bar" "${whole}" "" "${first}")
make(other "${two}" "at 2" "make;one;make;two;make;bar" "${whole}" "" "${two}step third 20 one.self\n")
make(beyond "${first}" "at 5" "make;bar" ".*make: make.state names step 5 of 1" "")
# one that is gone without the word of its end: LV2 starts nothing then, and the menu is opened by hand and starts make.self
make(dies "${first}step second 30 two.self\n--dies\n" "" "make;one;make;two"
    "\\[1/2\\] first: needs 20 ${free}\n\\[2/2\\] second: needs 30 ${free}" "at 2")
make(dead "${first}step second 30 two.self\n--dies\n" "at 2" "make;bar"
    "\\[1/2\\] first: needs 20 ${free}\n\\[2/2\\] second: needs 30 ${free}\nmake: second did not come to its end: make.2.log" "go 2")
# what needs more than there is isn't started, and both numbers are said
make(large "step large 705 one.self\n" "" "make;bar" "\\[1/1\\] large: needs 705 ${free}\nmake: no room for large: not started" "go 1")
make(empty "" "" "make;bar" "make: make.txt has no step" "")
make(crooked "${first}step second two.self\n" "" "make;bar" "make: line 4 of make.txt is no \"step NAME MIB PROGRAM\"" "")
make(early "--status 0\n${first}" "" "make;bar" "make: line 1 of make.txt stands before the first step" "")
