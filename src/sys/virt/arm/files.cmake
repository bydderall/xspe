# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Virt board files in load order: package, subscribed :machine revisions, board & CPU.
if(XSPE_MODE STREQUAL "hle")
    list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/os/linux/process.lisp)
    return()
endif()
if(NOT DEFINED XSPE_VIRT_ARM_MODEL_FILES)
    xspe_machine_revisions(virt_arm ${CMAKE_CURRENT_LIST_DIR} virt)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_VIRT_ARM_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/board.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp)
