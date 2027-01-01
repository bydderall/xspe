# SPDX-License-Identifier: GPL-3.0-or-later
# The NT target of the build (target.lisp; model/<name>.lisp, one a CPU): XSPE_NT_MODELS, checked as an ISA's models
# are (cmake/models.cmake), one only. Included by the machine (src/sys/win32/machine.cmake), whose guest ISA it
# decides, and by files.cmake. What CMake needs of a target is read from its declaration, not said again:
#   XSPE_NT_TARGET         its name
#   XSPE_NT_TARGET_LISP    the declaration's files, in load order
#   XSPE_NT_WORD           32 or 64
#   XSPE_NT_ISA            the guest ISA's package (isa.x86, isa.i386, isa.a64, ...)
#   XSPE_NT_ABI            its default calling convention
#   XSPE_NT_CPU            the file of src/sys/x64 that puts the ISA under the process, empty when there is none
#   XSPE_NT_REFUSED        why there is none
xspe_isa_models(nt ${CMAKE_CURRENT_LIST_DIR} x64)
list(LENGTH XSPE_NT_MODELS xspe_nt_n)
if(NOT xspe_nt_n EQUAL 1)
    message(FATAL_ERROR "XSPE_NT_MODELS=${XSPE_NT_MODELS}: one target a build (a process has one CPU, one pointer's "
        "width and one CONTEXT)")
endif()
set(XSPE_NT_TARGET ${XSPE_NT_MODELS})
set(XSPE_NT_TARGET_LISP)
foreach(f ${CMAKE_CURRENT_LIST_DIR}/target.lisp ${XSPE_NT_MODEL_FILES})
    get_filename_component(f ${f} ABSOLUTE)     # one spelling: files.cmake asks whether XSPE_LISP has them
    list(APPEND XSPE_NT_TARGET_LISP ${f})
endforeach()
file(READ ${XSPE_NT_MODEL_FILES} xspe_nt_text)
function(xspe_nt_read var regex)
    set(${var} "" PARENT_SCOPE)
    if(xspe_nt_text MATCHES "${regex}")
        set(${var} "${CMAKE_MATCH_1}" PARENT_SCOPE)
    endif()
endfunction()
xspe_nt_read(XSPE_NT_WORD ":word ([0-9]+)")
xspe_nt_read(XSPE_NT_ISA ":isa :(isa\\.[a-z0-9]+)")
xspe_nt_read(XSPE_NT_ABI ":default :([a-z0-9-]+)")
xspe_nt_read(XSPE_NT_CPU ":cpu \"([^\"]+)\"")
xspe_nt_read(XSPE_NT_REFUSED ":cpu \\(:refused \"([^\"]+)\"")
unset(xspe_nt_text)
if(NOT XSPE_NT_WORD OR NOT XSPE_NT_ISA OR NOT XSPE_NT_ABI OR (NOT XSPE_NT_CPU AND NOT XSPE_NT_REFUSED))
    message(FATAL_ERROR "${XSPE_NT_MODEL_FILES}: no :word, :isa, :abi or :cpu is read from its define-nt-target")
endif()
