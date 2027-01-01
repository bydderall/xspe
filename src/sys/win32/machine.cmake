# SPDX-License-Identifier: GPL-3.0-or-later
# Windows (src/os/win32/README.md): a program is a PE executable that
# imports Windows' DLLs. The NT target (XSPE_NT_MODELS: x64, the default,
# x86 or arm64; src/os/win32/model) gives its CPU, interpreted, which the
# shared area (src/sys/x64, XSPE_MACHINE_BASE: the CPU, the PE loader) runs
# with this machine's parameters (params.lisp). The Windows OS/HLE layer (src/os/win32: the
# virtual DLLs, one file a DLL) comes next, then the process (os/win32/nt:
# the memory map, the DLL manager and its dispatch, the PEB and the TEBs,
# the start), both HLE areas. A DLL found in an override directory
# (--dll-dir) takes the place of the virtual DLL of its name.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Windows programs")
set(XSPE_MACHINE_MAKER "Microsoft")
set(XSPE_MACHINE_KIND program)
# the NT target: its word, its ISA, its file of src/sys/x64. mips, powerpc and ia64 are declared, and refused here with
# the reason their declarations give
xspe_machine_models(nt x64)
include(${CMAKE_CURRENT_LIST_DIR}/../../os/win32/target.cmake)
if(NOT XSPE_NT_CPU)
    message(FATAL_ERROR "XSPE_NT_MODELS=${XSPE_NT_TARGET}: no CPU runs this target's programs: ${XSPE_NT_REFUSED}")
endif()
# Direct3D 12 is a guest too (src/isa/dx12): a program's d3d12.dll and dxgi.dll calls are virtual
# (src/os/win32/d3d, with --dll-override all,-d3d12.dll,-dxgi.dll when Wine's DLLs are loaded) and change the
# abstract graphics state, which the presenter draws (src/sys/win32/w32gfx: the frame hooks, by GPU host)
# .NET's CIL is one as well (src/isa/cil): a managed image's code, started by the virtual mscoree.dll
# (src/os/win32/cil) over the class library (src/os/clr)
set(XSPE_GUESTS x86 cil dx12)
if(XSPE_NT_ISA STREQUAL "isa.a64")
    set(XSPE_GUESTS arm cil dx12)
    set(XSPE_ARM_MODES a64)
    if(NOT DEFINED CACHE{XSPE_A64_MODEL})
        set(XSPE_A64_MODEL el0 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp")
    endif()
elseif(XSPE_NT_ISA STREQUAL "isa.i386")
    # Windows programs of the last twenty years use SSE2: the one IA-32 model that has it
    xspe_machine_models(i386 qemu64)
endif()
if(XSPE_NT_WORD EQUAL 32)
    xspe_machine_models(cil net8w32)
endif()
# the Direct3D 12 model: a base one, a feature level of Windows' D3D12 (model/fl12_0, fl12_1, fl12_2), never the
# Xbox's D3D12.X (xs12); src/isa/dx12/files.cmake reads it from the cache
if(NOT DEFINED CACHE{XSPE_DX12_MODEL})
    set(XSPE_DX12_MODEL fl12_0 CACHE STRING "Direct3D 12 model: src/isa/dx12/model/<model>.lisp")
endif()
if(XSPE_DX12_MODEL STREQUAL "xs12")
    message(FATAL_ERROR "XSPE_DX12_MODEL=xs12 is the Xbox's D3D12.X: a Windows program has a base model (fl12_0, fl12_1, fl12_2)")
endif()
set(XSPE_MACHINE_BASE sys/x64)
set(XSPE_X64_PARAMS ${XSPE_NT_TARGET_LISP} ${CMAKE_CURRENT_LIST_DIR}/params.lisp)
set(XSPE_X64_CPU ${XSPE_NT_CPU})
# a 64-bit Windows process's space is 128 TiB, and a program reserves past 4 GiB (a Unity player's heaps are 512 MiB
# blocks; a console emulator's arena is the console's whole 2^39): the guest memory is the wide one (cmake/switch.cmake,
# XSPE_MEM_WIDE; src/os/win32/nt/vm.lisp), of 42 bits, 4 TiB, which a host's 47 hold.
# A 32-bit process's is the flat 4 GiB
if(XSPE_NT_WORD EQUAL 64)
    set(XSPE_MEM_WIDE ON)
    set(XSPE_MACHINE_MEM_WIDE_BITS 42)
endif()
# every guest load, store and fetch through the page rights of the process's regions (src/os/win32/nt/vmpage.lisp);
# AArch64 has no such bus: its fetches only (src/os/win32/nt/fetch.lisp)
if(XSPE_NT_ISA STREQUAL "isa.x86")
    set(XSPE_X86_BUS ON)
    set(XSPE_X64_CPUID ON)
elseif(XSPE_NT_ISA STREQUAL "isa.i386")
    set(XSPE_I386_BUS ON)
endif()
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_AREAS os/win32 os/win32/d3d os/win32/nt os/clr os/win32/cil sys/win32/w32gfx)
set(XSPE_MACHINE_HLE_AREAS os/win32 os/win32/d3d os/win32/nt os/clr os/win32/cil sys/win32/w32gfx)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
# the calling convention its programs are compiled to (src/core/abi.lisp): Microsoft x64. The other
# targets' are src/os/win32/abi.lisp's, which is read after the core: none is named
if(XSPE_NT_TARGET STREQUAL "x64")
    set(XSPE_MACHINE_ABI ${XSPE_NT_ABI})
endif()
