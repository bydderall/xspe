# SPDX-License-Identifier: GPL-3.0-or-later
if(NOT DEFINED XSPE_DREAMCAST_MODEL_FILES)
    xspe_machine_revisions(dreamcast ${CMAKE_CURRENT_LIST_DIR} va1)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../core/soundchip.cmake)
list(APPEND XSPE_LISP
    ${XSPE_CORE_CPULOOP}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${XSPE_DREAMCAST_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/units.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/sh4io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/holly.lisp
    ${XSPE_CORE_COMMANDS}
    ${CMAKE_CURRENT_LIST_DIR}/pvr.lisp
    ${CMAKE_CURRENT_LIST_DIR}/aica.lisp
    ${CMAKE_CURRENT_LIST_DIR}/maple.lisp
    ${CMAKE_CURRENT_LIST_DIR}/disc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gdrom.lisp
    ${CMAKE_CURRENT_LIST_DIR}/flash.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bios.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp
    ${CMAKE_CURRENT_LIST_DIR}/runs.lisp)
