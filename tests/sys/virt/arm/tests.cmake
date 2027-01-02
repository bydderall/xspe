# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Virt closed-by-default VNet safety test (src/sys/virt/arm + src/dev/net/virtnet + src/lib/vnet.lisp).
set(xspe_va_saved ${XSPE_LISP})
set(XSPE_LISP)
xspe_a32_files(va_a32 a9sys)
list(APPEND va_a32 ${PROJECT_SOURCE_DIR}/src/isa/arm/a32/bus.lisp ${xspe_a32_body})
foreach(a dev/dev dev/bus/pci dev/bus/virtio dev/irq/gic
        dev/io/pl011 dev/io/pl061 dev/timer/pl031 dev/misc/fwcfg
        dev/storage/blk dev/storage/ata dev/storage/ahci dev/storage/pflash dev/storage/virtblk
        dev/net/virtnet
        dev/crypto/virtrng dev/video/fb dev/video/bochs dev/usb/core dev/usb/xhci)
    include(${PROJECT_SOURCE_DIR}/src/${a}/files.cmake)
endforeach()
set(va_devs ${XSPE_LISP})
set(XSPE_LISP ${xspe_va_saved})
set(va_sys
    ${PROJECT_SOURCE_DIR}/src/sys/virt/arm/package.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/virt/arm/model/virt.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/virt/arm/board.lisp
    ${PROJECT_SOURCE_DIR}/src/sys/virt/arm/cpu.lisp)
xspe_eval_test(virt_arm_vnet_safety ${XSPE_CORE} ${XSPE_LIB} ${va_a32} ${XSPE_A64_A57} ${va_devs} ${va_sys}
    ${CMAKE_CURRENT_LIST_DIR}/vnet_safety.lisp)
