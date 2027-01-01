# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU RISC-V Virt and reference boards (src/sys/virt/riscv/README.md).
# Revisions (cmake/models.cmake): rv64virt (default), rv32virt, sifiveu, sifivee, spike, shaktic, icicle.
set(XSPE_MACHINE_NAME "RISC-V Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

set(XSPE_GUESTS rv64)
set(XSPE_MACHINE_MODES lle hle)
if(XSPE_MODE STREQUAL "hle")
    set(XSPE_MACHINE_OS linux)
    set(XSPE_MACHINE_KIND program)
    set(XSPE_MACHINE_ABI lp64d)
    if(XSPE_LINUX_ABI)
        set(XSPE_MACHINE_ABI ${XSPE_LINUX_ABI})
    endif()
    set(XSPE_RV64_MODEL rv64g)
    set(XSPE_MEM_WIDE ON)
    set(XSPE_MACHINE_CPU ${XSPE_RV64_MODEL})
    set(XSPE_MACHINE_MAIN ${PROJECT_SOURCE_DIR}/src/os/linux/main.lisp
        ${CMAKE_CURRENT_LIST_DIR}/linux-${XSPE_MACHINE_ABI}.lisp)
else()
    xspe_machine_revisions(virt_riscv ${CMAKE_CURRENT_LIST_DIR} rv64virt)

    if(NOT DEFINED CACHE{XSPE_RV64_MODEL})
        if(XSPE_VIRT_RISCV_MODELS STREQUAL "rv32virt" OR XSPE_VIRT_RISCV_MODELS STREQUAL "sifivee")
            set(XSPE_RV64_MODEL rv32g CACHE STRING "RISC-V model: src/isa/rv64/model/<model>.lisp")
        else()
            set(XSPE_RV64_MODEL rv64g CACHE STRING "RISC-V model: src/isa/rv64/model/<model>.lisp")
        endif()
    endif()

    set(XSPE_MACHINE_CPU ${XSPE_RV64_MODEL})
    set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
    set(XSPE_MACHINE_DEVICE_AREAS
        dev/dev dev/bus/pci dev/bus/virtio
        dev/irq/clint dev/irq/plic
        dev/io/uart dev/timer/goldfish
        dev/misc/fwcfg dev/misc/sftest
        dev/storage/blk dev/storage/pflash dev/storage/virtblk
        dev/crypto/virtrng)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
    set(XSPE_MACHINE_ABI none)
endif()
