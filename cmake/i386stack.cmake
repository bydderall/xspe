# SPDX-License-Identifier: GPL-3.0-or-later
# i386stack.cmake - XSPE_I386_STACK_FLAGS: what the C of an IA-32 program is compiled with, so that it calls with the stack
# at a multiple of 16 bytes, as a recompiled block expects (src/rec/emitx86.lisp: it traps where the stack is not). The
# System V ABI's IA-32 supplement says 16; the BSDs keep the 4 of the first one, and their compilers with them: there a
# function aligns its own stack and keeps it so for what it calls. Elsewhere, empty.
set(XSPE_I386_STACK_FLAGS)
if(CMAKE_SYSTEM_NAME MATCHES "BSD|DragonFly")
    if(CMAKE_C_COMPILER_ID MATCHES "Clang")
        set(XSPE_I386_STACK_FLAGS -mstackrealign -mstack-alignment=16)
    else()
        set(XSPE_I386_STACK_FLAGS -mstackrealign -mpreferred-stack-boundary=4)
    endif()
endif()
