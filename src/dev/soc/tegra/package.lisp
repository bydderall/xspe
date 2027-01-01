;;;; package.lisp - the DEV.SOC.TEGRA package: the blocks of NVIDIA's Tegra SoCs, each derived from its family's baseline.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.soc.tegra
  (:use :cl :core :lib :dev :dev.bus.i2c :dev.bus.spi :dev.io.serial :dev.io.gpio :dev.video.fb :dev.storage.sdcard :dev.storage.sdhci)
  (:export
    ;; I2C (i2c.lisp)
    #:tegra-i2c #:make-tegra-i2c #:ti2c-bus #:ti2c-reset #:ti2c-read #:ti2c-write
    ;; SPI (spi.lisp)
    #:tegra-spi #:make-tegra-spi #:tspi-bus #:tspi-reset #:tspi-read #:tspi-write
    ;; UART (uart.lisp)
    #:tegra-uart #:make-tegra-uart #:tuart-link #:tuart-reset #:tuart-read #:tuart-write #:tuart-pump #:tuart-tick
    #:tuart-next-us #:tuart-reg-msr #:tuart-tx-dreq #:tuart-rx-dreq
    ;; APB DMA (apbdma.lisp)
    #:tegra-apbdma #:make-tegra-apbdma #:tapb-reset #:tapb-read #:tapb-write #:tapb-active #:tapb-to-device-p
    #:tapb-flow-p #:tapb-req #:tapb-apb #:tapb-unit #:tapb-ahb #:tapb-left #:tapb-moved #:tapb-swap32
    ;; GPIO (gpio.lisp)
    #:tegra-gpio #:make-tegra-gpio #:tgpio-reset #:tgpio-read #:tgpio-write #:tgpio-drive
    ;; SDMMC (sdmmc.lisp)
    #:tegra-sdmmc #:make-tegra-sdmmc #:tsdmmc-reset #:tsdmmc-read #:tsdmmc-write
    ;; MC and EMC (mc.lisp)
    #:tegra-mc #:make-tegra-mc #:tmc-reset #:tmc-read #:tmc-write #:tmc-write-ns #:tmc-dram-denied-p
    #:tmc-dram-mib #:tmc-translate #:tmc-translate-checked #:tmc-translate-in #:tmc-entry-address #:tmc-region-digest #:tmc-ptb #:tmc-tlb-flushes #:tmc-ptc-flushes
    #:tmc-tlb-drop #:tmc-tlb-drop-bank #:tmc-tlb-gen #:*tmc-tlb-gens*
    #:+tmc-dir-compat+ #:+tmc-dir-read+ #:+tmc-dir-write+ #:+tmc-fault+
    #:tegra-emc #:make-tegra-emc #:temc-reset #:temc-read #:temc-write
    ;; DC (dc.lisp)
    #:tegra-dc #:make-tegra-dc #:tdc-read #:tdc-write #:tdc-frame #:tdc-fetch #:tdc-hash
    #:tdc-scanout #:tdc-prepare #:tdc-pixel #:tdc-compose-pixel
    #:tdc-rows #:tdc-rows-latch                             ; dcrows.lisp, which a machine's binary loads
    #:tdc-general-syncpt #:tdc-frame-syncpt #:tdc-frame-syncpt-done #:tdc-spt-n #:+dc-no-syncpt+
    ;; DSI (dsi.lisp)
    #:tegra-dsi #:make-tegra-dsi #:tdsi-reset #:tdsi-read #:tdsi-write
    ;; SE (se.lisp)
    #:tegra-se #:make-tegra-se #:tse-attach #:tse-reset #:tse-read #:tse-write
    #:tse-read-ns #:tse-write-ns #:tse-keys #:tse-iova
    ;; the Falcons' host interface (falcon.lisp) and the TSEC (tsec.lisp)
    #:tegra-falcon #:make-tegra-falcon #:tfalcon-reset #:tfalcon-read #:tfalcon-write #:tfalcon-imem #:tfalcon-dmem
    #:tfalcon-irqstat #:tfalcon-irqmask #:tfalcon-client #:tfalcon-iova
    #:tegra-tsec #:make-tegra-tsec #:ttsec-reset #:ttsec-read #:ttsec-write #:ttsec-answer #:ttsec-answered
    ;; the VIC (vic.lisp)
    #:tegra-vic #:make-tegra-vic #:tvic-reset #:tvic-read #:tvic-write #:tvic-method-write #:tvic-methods
    ;; host1x (host1x.lisp)
    #:tegra-host1x #:make-tegra-host1x #:th1x-reset #:th1x-incr #:th1x-read #:th1x-write
    #:th1x-syncpt #:+host1x-syncpts+
    #:th1x-reached-p #:th1x-thresh-enable #:th1x-thresh-ack #:th1x-exec-pushbuf #:th1x-iova #:th1x-engine-method
    ;; DFLL (dfll.lisp)
    #:tegra-dfll #:make-tegra-dfll #:tdfll-reset #:tdfll-read #:tdfll-write
    ;; GM20B (gm20b.lisp)
    #:+gm20b-bar0+ #:+gm20b-boot0+ #:tgm20b-reset #:tgm20b-read #:tgm20b-write #:*gm20b-irq*
    #:*gm20b-chan-event* #:*gm20b-runlist* #:*gm20b-runlist-n* #:+gm20b-channels+ #:tgm20b-ccsr
    #:tgm20b-bar1-read #:tgm20b-bar1-write #:*gm20b-ctx-save* #:tgm20b-ctx-save
    #:tgm20b-iova #:tgm20b-pt #:tgm20b-no-page
    ;; XUSB (xusb.lisp)
    #:tegra-xusb #:make-tegra-xusb #:txusb-reset #:txusb-read #:txusb-write
    ;; PCIe (pcie.lisp)
    #:tegra-pcie #:make-tegra-pcie #:tpcie-reset
    #:tpcie-pads-read #:tpcie-pads-write #:tpcie-afi-read #:tpcie-afi-write
    #:tpcie-rp-read #:tpcie-rp-write))
