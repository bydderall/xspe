;;;; package.lisp - the SYS.VIRT.ARM package: QEMU ARM Virt and SBSA Reference machines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.arm
  (:use :cl :core :lib :isa.a64 :dev
        :dev.bus.pci :dev.bus.virtio :dev.irq.gic
        :dev.io.pl011 :dev.io.pl061 :dev.timer.pl031 :dev.misc.fwcfg
        :dev.storage.blk :dev.storage.pflash :dev.storage.ahci :dev.storage.virtblk
        :dev.net.virtnet
        :dev.crypto.virtrng :dev.video.bochs :dev.usb.xhci)
  (:export
    #:virt_arm
    #:*cpu64* #:*cpu32* #:*gic* #:*uart* #:*rtc* #:*gpio* #:*fwcfg*
    #:*pflash0* #:*pflash1* #:*vblk* #:*vrng* #:*vnet* #:*blk0* #:*ahci* #:*xhci* #:*bochs*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*dtb-addr* #:*start-el* #:+arm-cycles-per-us+
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:*virt-arm-net-card* #:*virt-arm-net-allow* #:*virt-arm-net-stack*
    #:virt-arm-net-uplink #:virt-arm-net-out #:virt-arm-net-in #:virt-arm-net-tick
    #:virt-arm-net-before-load
    #:lan-reset #:lan-tick #:lan-set-link #:lan-forward-add #:lan-before-load #:lan-loaded
    #:*lan-tx-count* #:*lan-tx-dropped* #:*lan-rx-deferred*
    #:arm-ram-rd #:arm-ram-wr
    #:arm-virt-reset #:arm-virt-load-image #:arm-virt-load-pflash #:arm-virt-attach-disk
    #:arm-virt-boot #:arm-virt-run-slice #:arm-virt-peek32 #:arm-virt-pc))

(in-package :sys.virt.arm)

(define-model-family virt_arm :role :machine)
