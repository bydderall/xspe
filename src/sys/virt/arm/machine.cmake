# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU ARM Virt and SBSA Reference machines (src/sys/virt/arm/README.md).
# Revisions (cmake/models.cmake): virt (default, AArch64 GICv3), virtgic2 (AArch64 GICv2),
# virt32 (AArch32 GICv2) and sbsaref (AArch64 SBSA Reference).
set(XSPE_MACHINE_NAME "ARM Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

set(XSPE_GUESTS arm)
set(XSPE_MACHINE_MODES lle hle)
if(XSPE_MODE STREQUAL "hle")
    set(XSPE_MACHINE_OS linux)
    set(XSPE_MACHINE_KIND program)
    set(XSPE_MACHINE_ABI aapcs64)
    if(XSPE_LINUX_ABI)
        set(XSPE_MACHINE_ABI ${XSPE_LINUX_ABI})
    endif()
    if(XSPE_MACHINE_ABI STREQUAL "aapcs64")
        set(XSPE_ARM_MODES a64)
        set(XSPE_A64_MODEL el0)
        set(XSPE_MACHINE_CPU ${XSPE_A64_MODEL})
    else()
        set(XSPE_ARM_MODES a32)
        xspe_machine_models(a32 a57)
        set(XSPE_MACHINE_CPU a57)
    endif()
    set(XSPE_MACHINE_MAIN ${PROJECT_SOURCE_DIR}/src/os/linux/main.lisp
        ${CMAKE_CURRENT_LIST_DIR}/linux-${XSPE_MACHINE_ABI}.lisp)
else()
    xspe_machine_revisions(virt_arm ${CMAKE_CURRENT_LIST_DIR} virt)

    set(XSPE_ARM_MODES a32 a64)
    set(XSPE_A32_BUS ON)
    xspe_machine_models(a32 a9sys REQUIRE a9sys)
    if(NOT DEFINED CACHE{XSPE_A64_MODEL})
        set(XSPE_A64_MODEL a57 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp (el0, a78c, a57)")
    endif()

    set(XSPE_MACHINE_CPU a57)
    set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
    set(XSPE_MACHINE_DEVICE_AREAS
        dev/dev dev/bus/pci dev/bus/virtio dev/irq/gic
        dev/io/pl011 dev/io/pl061 dev/timer/pl031 dev/misc/fwcfg
        dev/storage/blk dev/storage/ata dev/storage/ahci dev/storage/pflash dev/storage/virtblk
        dev/crypto/virtrng dev/video/fb dev/video/bochs dev/usb/core dev/usb/xhci)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
    set(XSPE_MACHINE_ABI none)
endif()
