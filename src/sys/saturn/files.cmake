# SPDX-License-Identifier: GPL-3.0-or-later
# The Saturn hardware around its dual SH-2 CPUs (src/sys/saturn/README.md):
# clocks and CPU state (sched.lisp), SCU and SMPC (scu.lisp), CD Block (cdblock.lisp),
# VDP1/VDP2 video (vdp.lisp), picture hashing (present.lisp), memory map and SH7604
# on-chip peripherals (bus.lisp), HLE BIOS vectors (bios.lisp), disc/binary/ELF loader
# (loader.lisp), and reset / run loop (loop.lisp).
if(NOT DEFINED XSPE_SATURNHW_MODEL_FILES)
    xspe_machine_revisions(saturnhw ${CMAKE_CURRENT_LIST_DIR} ntsc_u)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../core/soundchip.cmake)
list(APPEND XSPE_LISP
    ${XSPE_CORE_CPULOOP}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${XSPE_SATURNHW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/units.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_COMMANDS}
    ${CMAKE_CURRENT_LIST_DIR}/scu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/scudsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cdblock.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vdp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/scsp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/bios.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp
    ${CMAKE_CURRENT_LIST_DIR}/runs.lisp)
