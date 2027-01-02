# SPDX-License-Identifier: GPL-3.0-or-later
# ASIX AX88179 USB 3.0 Gigabit Ethernet adapter tests (src/dev/net/ax88179).
set(xspe_ax88179_saved ${XSPE_LISP})
set(XSPE_LISP)
include(${PROJECT_SOURCE_DIR}/src/dev/dev/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/usb/core/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/usb/xhci/files.cmake)
include(${PROJECT_SOURCE_DIR}/src/dev/net/ax88179/files.cmake)
set(xspe_ax88179_files ${XSPE_LISP})
set(XSPE_LISP ${xspe_ax88179_saved})
xspe_eval_test(dev_ax88179 ${XSPE_CORE} ${XSPE_LIB} ${xspe_ax88179_files} ${CMAKE_CURRENT_LIST_DIR}/ax88179.lisp)
