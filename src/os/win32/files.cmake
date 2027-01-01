# SPDX-License-Identifier: GPL-3.0-or-later
# The Windows DLLs as virtual shared libraries (README.md), an area a machine names in its
# XSPE_MACHINE_HLE_AREAS: the NT target (target.cmake; not again when the machine's parameters, which ask it,
# brought it before them), the package, the calling conventions, the forms, the Windows types (types.lisp,
# tools/winspec), then one file a DLL (dll/files.cmake, made by tools/winspec with the files).
include(${CMAKE_CURRENT_LIST_DIR}/target.cmake)
foreach(f ${XSPE_NT_TARGET_LISP})
    if(NOT f IN_LIST XSPE_LISP)
        list(APPEND XSPE_LISP ${f})
    endif()
endforeach()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/abi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/win32.lisp
    ${CMAKE_CURRENT_LIST_DIR}/types.lisp)
include(${CMAKE_CURRENT_LIST_DIR}/dll/files.cmake)
