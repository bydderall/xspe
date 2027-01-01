# SPDX-License-Identifier: GPL-3.0-or-later
# Managed code in a Windows process (README.md), an area after os/clr and os/win32/nt: what it takes of the CIL guest
# (word), the modules (module), type records (type) and methods (member) from metadata, calls out to native code
# (native) and back (reverse), COM both ways (com), the hosting interfaces (host), the start and the hooks (start).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/word.lisp
    ${CMAKE_CURRENT_LIST_DIR}/module.lisp
    ${CMAKE_CURRENT_LIST_DIR}/type.lisp
    ${CMAKE_CURRENT_LIST_DIR}/member.lisp
    ${CMAKE_CURRENT_LIST_DIR}/native.lisp
    ${CMAKE_CURRENT_LIST_DIR}/reverse.lisp
    ${CMAKE_CURRENT_LIST_DIR}/com.lisp
    ${CMAKE_CURRENT_LIST_DIR}/host.lisp
    ${CMAKE_CURRENT_LIST_DIR}/start.lisp)
