<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/dev/usb/core: shared USB host controller core

Shared Data-Oriented USB host controller base (`:dev.usb.core`) reused by OpenHCI
(`src/dev/usb/ohci`), EHCI (`src/dev/usb/ehci`), and xHCI (`src/dev/usb/xhci`):

- **Base struct (`usb-hc`, `(:include dev)`):** common bus-master DMA memory window
  (`mem`, `mask`, `limit`, `fault`), per-frame/microframe visit budget (`visits`), and next
  boundary countdown (`frame-left`).
- **Bus-master memory accessors:** `usb-hc-set-memory` (flat window), `usb-hc-set-wide-memory`
  (64-bit wide-memory window), `usb-hc-rd8`, `usb-hc-wr8`, `usb-hc-rd32`, `usb-hc-wr32`,
  `usb-hc-rd64`, `usb-hc-reg64` with bounds-checked system-error faulting.
- **Root-hub & scheduler helpers:** `usb-port-index`, `usb-hc-line`, `usb-hc-visit-p`,
  `usb-hc-to-event`, and `usb-hc-advance-loop`.
- **Standard USB protocol constants & SETUP decoders:** PID tokens, standard descriptor types,
  standard request codes, and SETUP packet field accessors.
- **USB 1.1 HID Boot Keyboard (`hidkbd.lisp`):** shared peripheral (`usb-hid-kbd`, [USB20],
  [HID111]) fed by abstract `host-hid-key` and `host-hid-sample 0`.
- **Declarative USB devices (`usbdev.lisp`):** `usb-dev` holds the attached bus speed (`+usb-speed-*+`),
  control endpoint standard requests (`[USB20]` / `[USB32]` chapter 9, including `SET_INTERFACE` and USB 3.0 `SET_SEL`),
  and per-endpoint halt state. Each device is declared with `(defusb-device NAME [:state TYPE] :describe … :asked …
  :told … :in … :out … [:reset …])` and the machine's `(define-usb-devices …)` (accepting `NAME`, `(NAME :of EXPR)`,
  or `(ALIAS :device NAME :of EXPR)`) emits static dispatch (a direct call for one device, a dense `case` for several).
  DMA callbacks (`:told`, `:in`, `:out`) receive the host controller's `usb-hc` base struct so reusable devices read
  and write bus memory via `usb-hc-rd8`/`usb-hc-wr8` without naming any host controller. Devices wake endpoints via
  `(usb-dev-wake d ep)` (the port is in `d`; xHCI machines redefine it to `xhci-wake`). Served by OpenHCI
  (`ohci-attach-dev`), UHCI (`uhci-attach-dev`) and xHCI (`xhci-attach`).
  - `:in` and `:out` are called once per descriptor/TRB (not once per multi-TRB transfer). When an `:in` transfer's data
    ends at the exact end of a TRB (`got = max`), the device ORs `+usb-end+` into its return value so chained host
    controllers end the transfer there; OpenHCI and UHCI mask `+usb-end+` off.
