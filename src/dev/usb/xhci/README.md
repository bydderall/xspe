<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/usb/xhci`: eXtensible Host Controller Interface (xHCI 1.2)

Reusable xHCI USB host controller (`:dev.usb.xhci`), derived from `:dev.usb.core`'s `usb-hc`
struct and following Intel's public xHCI 1.2 specification (`[XHCI]`, `docs/refs.md`).

## Interface

- **Register layout (`define-xhci-layout`):** declares an xHCI register bank at build time
  with `:caplength`, `:rtsoff`, `:dboff`, `:xcap` (extended capability list offset) and `:size`
  so all MMIO range checks constant-fold in `defdevice`. Capability registers and `PAGESIZE`
  are answered directly by the layout. Default layout matches `[QEMU]` (`#x40`, `#x1000`,
  `#x2000`, `#x20`) and defines `xhci-read` / `xhci-write`. Tegra XUSB uses
  `(:caplength #x20 :rtsoff #x800 :dboff #xC00 :xcap #x610)` (`[T210TRM]` 22.16.11).
- **Root-hub devices (one inline `usb-dev` per 1-based port `1..ports`):**
  - `(xhci-attach x port speed device)` — attach a `defusb-device` ID (`usb-device-id`) at
    `speed` (`+xhci-speed-full+` 1, `+xhci-speed-low+` 2, `+xhci-speed-high+` 3,
    `+xhci-speed-super+` 4; `[XHCI]` Table 7-13). Updates `PORTSC`, sets `USBSTS.PCD`, and
    posts a Port Status Change Event (`[XHCI]` 6.4.2.3).
  - `(xhci-detach x port)` — detach the port's device, clear `CCS`/`PED`, set `CSC` and
    `PLS=RxDetect`, post a Port Status Change Event, and wake sleeping endpoints on bound
    slots so in-flight transfers fail with `USB Transaction Error` (4).
  - `(xhci-wake x port ep)` — wake endpoint `ep` (USB `bEndpointAddress`: `#x00` EP0,
    `#x01..#x0F` OUT, `#x81..#x8F` IN) after `+usb-nak+` or `0`. Increments the device-owned
    per-endpoint counter `wake-gen` and per-port counter `port-wake-gen` (`read, add 1,
    atomic-set-aref`), touching nothing else of the controller; `drain-wakes` compares them
    against the controller-owned `wake-seen` / `port-wake-seen` copies at the next microframe
    boundary, and `xhci-to-event` checks `xhci-wake-pending-p`. Single-writer counters lose
    no wakes provided each device (port) has at most one waking thread. Because
    `core:atomic-aref` / `core:atomic-set-aref` are relaxed (`ctilrt.h`; `core`/`ctil` lack
    release/acquire array atomics), `xhci-wake` must still be called on the controller's
    thread on weakly-ordered hosts (ARM64, PowerPC) until release/acquire array atomics exist.
- **Completion model:** ringing a slot doorbell only transitions `Stopped -> Running` and
  marks the endpoint. Transfers execute at the next 125 us (500-tick) microframe boundary of
  `xhci-advance`, posting Transfer Event TRBs there. `xhci-to-event` returns at most 500 ticks
  (125 us) while running. An endpoint receiving `+usb-nak+` (IN) or `0` (OUT) sleeps without
  polling until `xhci-wake` or a new doorbell.
- **Per-TRB device callbacks (`:in` and `:out`) on chained TDs:**
  - xHCI invokes `:in` and `:out` once per Normal TRB, not once per multi-TRB TD.
  - **IN:** a device whose packet finishes with fewer than `max` bytes returns `n < max`,
    which terminates the TD with `Short Packet` and skips any remaining chained TRBs. When a
    device's packet ends **exactly at `max`** (filling the TRB with no bytes left for that
    packet), the device must return `(logior n +usb-end+)`: if `CH = 0` (last TRB) the TD
    completes with `Success`; if `CH = 1` (more TRBs chained in the same TD) xHCI skips the
    remaining chained TRBs without calling `:in` again and posts `Short Packet` (`[XHCI]`
    4.10.1.1).
  - **OUT:** the host owns the OUT length and delivers every TRB in a chained TD in order
    (`:out` does not see `CH`). Devices whose transfers span chained TRBs (such as a USB LAN
    adapter's TX header + payload) accumulate bytes across `:out` calls using their protocol's
    framing (or a 0-byte ZLP TRB, which still invokes `:out` with `n = 0`) and finish a frame
    when its length is reached, including at a TRB boundary.
- **Supported commands (`[XHCI]` 4.6):** No Op, Enable Slot, Disable Slot, Address Device
  (`BSR=0` and `BSR=1` Default state), Configure Endpoint (Bulk/Interrupt, Deconfigure),
  Evaluate Context, Reset Endpoint, Stop Endpoint, Set TR Dequeue Pointer, Reset Device
  (`Addressed`/`Configured` only; `Default` returns `Context State Error`).
- **Supported transfer features (`[XHCI]` 4.9–4.11, 6.4.1):** Control (Setup/Data/Status +
  chained Normal), Bulk, Interrupt, Link TRBs with cycle bit toggle, Transfer Ring No Op,
  Event Data TRBs, Immediate Data (`IDT=1`, OUT `<= 8` bytes), chained multi-TRB TDs,
  short packets (`ISP`/`IOC`/TD skip/`+usb-end+`), and endpoint stalls.
- **Guest ring & context bounds:** every command ring walk (`16384` TRBs), transfer ring
  walk (`1024` TRBs/endpoint/microframe), chained TD walk (`256` TRBs), TRB length (`<= 65536`,
  `IDT <= 8`), DMA buffer/context range (`usb-hc-range-ok-p`, overflow-free), and
  slot/endpoint/port index is bounded. Out-of-memory accesses raise Host System Error (`HSE`,
  `[XHCI]` 5.4.2).

## Not implemented (and the error each answers)

Nothing unsupported silently returns `Success`:

| Feature | xHCI section | Behaviour / error returned |
| --- | --- | --- |
| `Get Port Bandwidth` | 4.6.15 | Refused once by name; command ring stops at TRB |
| `Force Event`, `Negotiate Bandwidth`, `Set Latency Tolerance Value`, `Force Header`, unknown command TRBs | 4.6.12–4.6.14, 4.6.16 | `TRB Error` (`5`) |
| Isochronous endpoints (`EP Type` 1 or 5) in `Configure Endpoint` | 4.6.6, 6.2.3 | `Parameter Error` (`17`) |
| Isochronous TRBs (`type 5`) or invalid TRB types on Transfer Ring | 6.4.1.3 | Endpoint halted, `TRB Error` (`5`) |
| Bulk Streams (`MaxPStreams > 0` in Endpoint Context, `SCT`/`Stream ID != 0` in `Set TR Dequeue Pointer`, non-zero stream in doorbell) | 4.6.6, 4.6.10, 5.6 | `Parameter Error` (`17`) / `TRB Error` (`5`) / doorbell ignored |
| USB Hubs (`Hub=1` or non-zero `Route String` in Slot Context) | 4.6.5, 6.2.2 | `Parameter Error` (`17`) / `USB Transaction Error` (`4`) |
| Multiple interrupters (`Interrupter Target != 0`) | 4.6.5–4.6.7 | `Parameter Error` (`17`) |
| Multiple Event Ring segments (`ERSTSZ > 1`; `ERST Max = 0` in `HCSPARAMS2`) | 4.9.4, 5.3.4 | First segment only (16..4096 TRBs; outside range refused) |
| 64-byte contexts (`HCCPARAMS1.CSZ = 0`) | 5.3.6, 6.2 | 32-byte contexts only |
| Save/restore registers (`USBCMD.CSS`/`CRS`) | 5.4.1 | `CRS` sets `USBSTS.SRE` (`Save/Restore Error`) |
| Overcurrent, port power control (`PPC=0`), light host reset (`LHRC=0`) | 5.3.6, 5.4.8 | Capabilities report absent; ignored per spec |
