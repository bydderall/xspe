# SPDX-License-Identifier: GPL-3.0-or-later
# The signed loader (tools/lv2/run.c) and the smallest image, least.c, which ends with 0; then files that it must not
# enter: each is refused with the reason, in the TTY and in run.log beside the loader, and the status is 1.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<dir> -DKIT=<PS3 kit>
#       [-DFLASH=<a PS3's dev_flash>] [-DPYTHON=<python3>] -P image.cmake
# PYTHON makes the images with one fault in their headers (crooked.py)
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
file(REMOVE_RECURSE ${OUT})
set(app ${OUT}/fs/app_home)
file(MAKE_DIRECTORY ${app})
set(here ${CMAKE_CURRENT_LIST_DIR})
execute_process(COMMAND ${CMAKE_COMMAND} -DCTIL=${CTIL} -DCTIL_OPTS=${CTIL_OPTS} -DCC=${CC} -DLLD=${LLD} -DSRC=${SRC}
        -DOUT=${OUT}/run/run.elf -DCODE_MIB=1 -DDATA_MIB=1 -DIMAGE=/app_home/image.elf -P ${SRC}/tools/lv2/run.cmake
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the loader was not made (${rc}): ${err}")
endif()
xspe_lv2_program(${OUT}/image.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} IMAGE -fno-builtin -- ${here}/least.c)
xspe_lv2_program(${OUT}/plain.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} -fno-builtin -- ${here}/least.c)
# a function that no kit imports, and so the loader neither
file(WRITE ${OUT}/other.c "#include \"lv2prx.h\"\nLV2_PRX(int32_t, cellMsgDialogAbort, void);\n"
    "int main(void) { return cellMsgDialogAbort(); }\n")
xspe_lv2_program(${OUT}/other.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} IMAGE -fno-builtin -- ${OUT}/other.c)
string(REPEAT "a line of a log\n" 8 text)
file(WRITE ${OUT}/text.elf "${text}")
file(WRITE ${OUT}/signed.elf "SCE${text}")
file(WRITE ${OUT}/short.elf "a line")
set(crooked)
if(PYTHON)
    foreach(fault entry imports far)
        execute_process(COMMAND ${PYTHON} ${here}/crooked.py ${OUT}/image.elf ${OUT}/${fault}.elf ${fault} RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "crooked.py ${fault} ended with ${rc}")
        endif()
    endforeach()
    set(crooked "entry|its entry is not in its code but at F0000010"
        "imports|its module parameters are not a program's" "far|no room here for what it has at 1000[0-9A-F]+ ")
endif()
set(flash)
if(FLASH)
    set(flash --flash ${FLASH})
endif()
foreach(case "image|" "plain|no room here for what it has at 10000 "
        "other|it calls a function that this loader does not import, NID [0-9A-F]+ cellSysutil"
        "text|it is no program for this console" "signed|it is a signed program, which LV2 starts by itself"
        "short|the file ends before its byte 40" "absent|LV2 doesn't open it: 80010006" ${crooked})
    string(REGEX MATCH "^([a-z]+)[|](.*)$" case "${case}")
    set(name ${CMAKE_MATCH_1})
    set(want "${CMAKE_MATCH_2}")
    set(status 0)
    if(want)
        set(status 1)
        set(want "^run: /app_home/image.elf: ${want}[^\n]*\n$")
    endif()
    file(REMOVE ${app}/image.elf ${app}/run.log ${OUT}/tty.log)
    if(EXISTS ${OUT}/${name}.elf)
        file(COPY_FILE ${OUT}/${name}.elf ${app}/image.elf)
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
            ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs ${flash} --tty ${OUT}/tty.log ${OUT}/run/run.elf
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    file(WRITE ${OUT}/${name}.txt "${out}${err}")
    if(NOT rc EQUAL 0 OR NOT "${out}${err}" MATCHES "process exit ${status}\n")
        message(FATAL_ERROR "${name}: the program did not end with status ${status} (${rc}); see ${OUT}/${name}.txt")
    endif()
    foreach(f ${OUT}/tty.log ${app}/run.log)
        set(said)
        if(EXISTS ${f})
            file(READ ${f} said)
        endif()
        if(NOT said MATCHES "${want}" OR (said AND NOT want))
            message(FATAL_ERROR "${name}: ${f} says \"${said}\", awaited \"${want}\"")
        endif()
    endforeach()
endforeach()
message("image: PASS")
