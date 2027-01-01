# SPDX-License-Identifier: GPL-3.0-or-later
# The Windows process (the machine win32, after the virtual DLLs of src/sys/win32): the memory map,
# the DLL manager, the process's blocks and its start, then the dispatch made from every DLL's
# forms. An HLE area (XSPE_MACHINE_HLE_AREAS).
# What an ISA's package has to be told is in a file of its own: its segment registers (seg-*.lisp) and its bus
# (bus-*.lisp), by the NT target's ISA (XSPE_NT_ISA, ../target.cmake).
set(xspe_nt_seg)
set(xspe_nt_bus)
if(XSPE_NT_ISA STREQUAL "isa.x86")
    set(xspe_nt_seg ${CMAKE_CURRENT_LIST_DIR}/seg-x64.lisp)
    set(xspe_nt_bus ${CMAKE_CURRENT_LIST_DIR}/bus-x64.lisp)
elseif(XSPE_NT_ISA STREQUAL "isa.i386")
    set(xspe_nt_seg ${CMAKE_CURRENT_LIST_DIR}/seg-i386.lisp)
    set(xspe_nt_bus ${CMAKE_CURRENT_LIST_DIR}/bus-i386.lisp ${CMAKE_CURRENT_LIST_DIR}/fetch.lisp)
elseif(XSPE_NT_ISA STREQUAL "isa.a64")
    set(xspe_nt_bus ${CMAKE_CURRENT_LIST_DIR}/fetch.lisp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/layout.lisp
    ${CMAKE_CURRENT_LIST_DIR}/object.lisp
    ${CMAKE_CURRENT_LIST_DIR}/thread.lisp
    ${CMAKE_CURRENT_LIST_DIR}/context.lisp
    ${xspe_nt_seg}
    ${CMAKE_CURRENT_LIST_DIR}/vm.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vmpage.lisp
    ${xspe_nt_bus}
    ${CMAKE_CURRENT_LIST_DIR}/sync.lisp
    ${CMAKE_CURRENT_LIST_DIR}/file.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pipe.lisp
    ${CMAKE_CURRENT_LIST_DIR}/afd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/reg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysinfo.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dlls.lisp
    ${CMAKE_CURRENT_LIST_DIR}/process.lisp
    ${CMAKE_CURRENT_LIST_DIR}/vdll.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dispatch.lisp
    ${CMAKE_CURRENT_LIST_DIR}/syscall.lisp
    ${CMAKE_CURRENT_LIST_DIR}/start.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ucb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wnd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/msg.lisp
    ${CMAKE_CURRENT_LIST_DIR}/disp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gdi.lisp
    ${CMAKE_CURRENT_LIST_DIR}/font.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dwrite.lisp
    ${CMAKE_CURRENT_LIST_DIR}/surface.lisp
    ${CMAKE_CURRENT_LIST_DIR}/except.lisp)
