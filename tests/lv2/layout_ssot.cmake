# SPDX-License-Identifier: GPL-3.0-or-later
# Verify that tools/lv2/lv2ld.lisp generates every PHDR, base address, section, symbol, and ASSERT
# from the single source of truth tools/lv2/lv2layout.lisp and that no hand-maintained copy exists.
cmake_minimum_required(VERSION 3.28)
if(EXISTS ${SRC}/tools/ctil/resolute/lv2/lv2.ld)
    message(FATAL_ERROR "duplicate hand-maintained tools/ctil/resolute/lv2/lv2.ld must not exist")
endif()
execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --eval ${SRC}/tools/lv2/lv2layout.lisp ${SRC}/tools/lv2/lv2ld.lisp
    OUTPUT_VARIABLE gen ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2ld.lisp failed (${rc}): ${err}")
endif()
foreach(want
        "ENTRY(lv2_start)"
        "text PT_LOAD FILEHDR PHDRS FLAGS(5);"
        "data PT_LOAD FLAGS(6);"
        "srodata PT_LOAD FLAGS(0x00400004);"
        "sdata PT_LOAD FLAGS(0x00600006);"
        "rsx PT_NULL FLAGS(0x06600006);"
        "tls PT_TLS FLAGS(4);"
        "param 0x60000001 FLAGS(0);"
        "prx 0x60000002 FLAGS(0);"
        "DEFINED(lv2_image) ? 0x20000 : 0x10000"
        "DEFINED(lv2_image) ? 0x10020000 : 0x10000000"
        "__lv2_text_start" "*(.stext .stext.*) *(.text .text.*)" "__lv2_text_end"
        "__libentstart" "__libentend" "__libstubstart" "__libstubend"
        "lv2_codecache" "lv2_codecache_end"
        "__init_array_start" "__init_array_end"
        "SORT_BY_INIT_PRIORITY(.init_array.*)"
        "lv2_bss" "_end" "*(.bss.hole) *(.bss .bss.* COMMON)"
        "ASSERT(!DEFINED(lv2_loader) || 0x20000 == lv2_codecache"
        "ASSERT(!DEFINED(lv2_loader) || 0x10020000 == lv2_bss"
        "/DISCARD/")
    string(FIND "${gen}" "${want}" pos)
    if(pos EQUAL -1)
        message(FATAL_ERROR "generated lv2.ld missing expected SSOT entry: ${want}")
    endif()
endforeach()
message("lv2_layout_ssot: PASS")
