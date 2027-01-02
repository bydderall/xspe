# SPDX-License-Identifier: GPL-3.0-or-later
# ASIX AX88179 USB 3.0 Gigabit Ethernet adapter (src/dev/net/ax88179/README.md).
include(${CMAKE_CURRENT_LIST_DIR}/../../usb/core/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_COMMANDS}
    ${CMAKE_CURRENT_LIST_DIR}/ax88179.lisp)
