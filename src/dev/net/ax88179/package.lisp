;;;; package.lisp - the DEV.NET.AX88179 package: ASIX AX88179 USB 3.0 Gigabit Ethernet adapter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.ax88179
  (:use :cl :core :lib :dev :dev.usb.core)
  (:export
    #:+ax-vid+ #:+ax-pid+
    #:+ax-ep-intr-in+ #:+ax-ep-bulk-in+ #:+ax-ep-bulk-out+
    #:+ax-phy-id+
    #:+ax-cmd-access-mac+ #:+ax-cmd-access-phy+ #:+ax-cmd-access-eeprom+
    #:+ax-cmd-access-efus+ #:+ax-cmd-reload-eeprom+
    #:+ax-mac-plsr+ #:+ax-mac-gsr+ #:+ax-mac-srom-addr+ #:+ax-mac-srom-data-lo+
    #:+ax-mac-srom-data-hi+ #:+ax-mac-srom-cmd+ #:+ax-mac-rx-ctl+
    #:+ax-mac-node-id+ #:+ax-mac-mulfltary+ #:+ax-mac-msr+
    #:+ax-mac-monitor-mod+ #:+ax-mac-gpio-ctrl+ #:+ax-mac-phypwr-rstctl+
    #:+ax-mac-rx-bulkin-qctrl+ #:+ax-mac-clk-select+
    #:+ax-mac-rxcoe-ctl+ #:+ax-mac-txcoe-ctl+
    #:+ax-mac-pause-wl-lo+ #:+ax-mac-pause-wl-hi+
    #:+ax-int-ppls-link+
    #:ax88179 #:make-ax88179 #:ax88179-reset
    #:ax88179-set-mac #:ax88179-set-link #:ax88179-set-speed
    #:ax88179-receive #:ax88179-tx-hook
    #:ax88179-tx-buf #:ax88179-tx-frames #:ax88179-rx-frames
    #:ax88179-rx-filtered #:ax88179-tx-bad-hdr #:ax88179-link
    #:ax88179-mac-read #:ax88179-mac-write
    #:ax88179-phy-read #:ax88179-phy-write
    #:ax88179-usb-describe #:ax88179-usb-asked #:ax88179-usb-told
    #:ax88179-usb-in #:ax88179-usb-out #:ax88179-usb-reset))
