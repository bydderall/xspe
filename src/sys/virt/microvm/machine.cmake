# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU x86-64 MicroVM machine (src/sys/virt/microvm/README.md).
set(XSPE_MACHINE_NAME "x86 MicroVM")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

set(XSPE_GUESTS x86)
set(XSPE_MACHINE_MODES lle hle)
if(XSPE_MODE STREQUAL "hle")
    set(XSPE_MACHINE_OS linux)
    set(XSPE_MACHINE_KIND program)
    set(XSPE_MACHINE_ABI sysv-x86-64)
    if(XSPE_LINUX_ABI)
        set(XSPE_MACHINE_ABI ${XSPE_LINUX_ABI})
    endif()
    if(XSPE_MACHINE_ABI STREQUAL "sysv-x86-64")
        set(XSPE_MEM_WIDE ON)
    else()
        # Select IA-32 with the flat default map of ia32/bus.lisp.
        set(XSPE_I386_BUS ON)
    endif()
    string(REGEX REPLACE "^sysv-" "" XSPE_MACHINE_CPU "${XSPE_MACHINE_ABI}")
    set(XSPE_MACHINE_MAIN ${PROJECT_SOURCE_DIR}/src/os/linux/main.lisp
        ${CMAKE_CURRENT_LIST_DIR}/linux-${XSPE_MACHINE_ABI}.lisp)
else()
    xspe_machine_revisions(virt_microvm ${CMAKE_CURRENT_LIST_DIR} microvm)

    set(XSPE_I386_BUS ON)
    set(XSPE_I386_SYSTEM ON)
    set(XSPE_X86_BUS ON)
    set(XSPE_X86_SYSTEM ON)
    if(NOT DEFINED CACHE{XSPE_I386_MODELS})
        set(XSPE_I386_MODELS qemu64 CACHE STRING
            "i386 CPU models: src/isa/x86/ia32/model/<model>.lisp, a list, in load order (the first keeps the names)")
    endif()
    if(NOT DEFINED CACHE{XSPE_I386_FEATURES})
        set(XSPE_I386_FEATURES "" CACHE STRING "IA-32 optional features of the model (a list: mmx, sep, fxsr, sse)")
    endif()

    set(XSPE_MACHINE_CPU ${XSPE_I386_MODELS})
    set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
    set(XSPE_MACHINE_DEVICE_AREAS
        dev/dev dev/bus/pci dev/bus/virtio
        dev/irq/ioapic dev/irq/lapic
        dev/io/uart dev/timer/rtc dev/misc/fwcfg
        dev/storage/blk dev/storage/virtblk
        dev/crypto/virtrng)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
    set(XSPE_MACHINE_ABI none)
endif()
