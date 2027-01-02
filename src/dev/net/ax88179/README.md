<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/net/ax88179`: ASIX AX88179 USB 3.0 Gigabit Ethernet Adapter

Reusable USB 3.0 / 2.0 / 1.1 Gigabit Ethernet adapter (`:dev.net.ax88179`, VID `0B95h`,
PID `1790h`), declared both as a stateful `defusb-device` (`:dev.usb.core`, host-controller
neutral — works on xHCI, OHCI, UHCI, EHCI without naming any controller) and as the ninth
Ethernet card of `define-net-card` (`:lib`, bound to any VNet via `defnet-port`).

## Sources

Facts are taken from public documentation and open-source drivers (read for facts only,
nothing copied; see [docs/refs.md](../../../../docs/refs.md)):

- `[AX88179]` ASIX Electronics AX88179 public datasheet (VID/PID, endpoints `81h`/`82h`/`03h`,
  BOS/FS/HS/SS descriptors, checksum offload engine, multicast hash, PHY/EEPROM/eFuse).
- `[LINUXAX88179]` Linux `drivers/net/usb/ax88179_178a.c` (vendor commands, MAC/PHY register
  offsets and bits, TX 8-byte header & `0x80008000` padding, RX multi-frame footer & per-packet
  headers, `AX_RX_CTL_IPE` 2-byte IP alignment, 8-byte interrupt status packet).
- `[FBSDAXGE]` FreeBSD `sys/dev/usb/net/if_axge.c` and `if_axgereg.h` (register names, TX
  `DICF` per-frame checksum-disable bit, multi-frame RX parsing).
- `[USB20]` / `[USB32]` USB 2.0 and USB 3.2 Chapter 9 descriptors and standard requests.

## Endpoints & Framing

- **EP0 (Control):** Standard USB 2.0 / 3.2 descriptors (Device, Config, BOS `0Fh`, Device
  Qualifier `06h`, Other-Speed Config `07h`, Strings) adapted to `usb-dev-speed` (FS 64B,
  HS 512B, SS 1024B + SuperSpeed Endpoint Companion descriptors), plus vendor requests
  `01h` (`AX_ACCESS_MAC`), `02h` (`AX_ACCESS_PHY`), `04h` (`AX_ACCESS_EEPROM`), `05h`
  (`AX_ACCESS_EFUS`), `06h` (`AX_RELOAD_EEPROM_EFUSE`).
- **EP1 IN (`81h`, Interrupt, 8B):** 8-byte `ax88179_int_data` (`intdata1` bit 16 =
  `AX_INT_PPLS_LINK`). Latched on attach and on every link state change; wakes via
  `(usb-dev-wake (ax88179-usb a) #x81)`. Returns `+usb-nak+` while unchanged.
- **EP2 IN (`82h`, Bulk IN):** Packs all queued Ethernet frames that fit into one transfer
  (bounded by `AX_RX_BULKIN_QCTRL` size and 16 KiB buffer), prepending 2 alignment bytes per
  frame when `AX_RX_CTL.IPE` (`0200h`) is set, padding each frame to 8 bytes, appending 4-byte
  per-packet RX headers (`pkt_len << 16`, L4 type, L3/L4 checksum error flags) at `hdr_off`,
  and a 4-byte footer `(hdr_off << 16) | pkt_cnt` at the end. Returns `(logior got +usb-end+)`
  on the final TRB of each assembled transfer so chained xHCI TDs terminate cleanly at exact
  TRB boundaries without spurious ZLPs.
- **EP3 OUT (`03h`, Bulk OUT):** Reassembles frames across arbitrary chained TRBs (accepting
  0-byte ZLP TRBs at frame boundaries per `[USB20]` 5.8.3, absorbing trailing 1..7-byte
  padding bytes when `tx_hdr2` bit 31 / `0x80008000` is set at MPS multiples as Linux's
  `usbnet` appends, and discarding truncated partial frames on mid-frame ZLP). Validates
  the 8-byte header (`tx_hdr1` length 14..1522, bit 29 `DICF`; `tx_hdr2` MSS and padding),
  computes IPv4/TCP/UDP TX checksums via `lib:inet-csum-*` when `AX_TXCOE_CTL` is enabled
  and `DICF = 0`, and emits frames solely through `ax88179-tx-hook` (never calling host
  sockets from inside a USB transfer).

## Registers & Unknown Offsets

Declared via `defdevice` / `defdevreg`:

- **MAC bank (`ax88179-mac`, 256 x 8-bit):** `02h` `PLSR` (RO, USB FS/HS/SS speed), `03h`
  `GSR` (RO, `AX_SECLD`), `07h..0Ah` `SROM_ADDR`/`DATA_LO`/`DATA_HI`/`CMD`, `0Bh..0Ch`
  `RX_CTL` (`PRO`/`AMALL`/`AB`/`AM`/`AP`/`START`/`DROPCRCERR`/`IPE`), `10h..15h` `NODE_ID`
  (MAC), `16h..1Dh` `MULFLTARY` (64-bit multicast CRC-32 hash), `22h..23h` `MSR`, `24h`
  `MONITOR_MOD`, `25h` `GPIO_CTRL`, `26h..27h` `PHYPWR_RSTCTL`, `2Eh..32h` `RX_BULKIN_QCTRL`,
  `33h` `CLK_SELECT`, `34h` `RXCOE_CTL`, `35h` `TXCOE_CTL`, `54h` `PAUSE_WL_LO`, `55h`
  `PAUSE_WL_HI`.
- **Internal PHY bank (`ax88179-phy`, PHY ID `03h`, 32 x 16-bit):** IEEE 802.3 `BMCR` (`00h`),
  `BMSR` (`01h`), `PHYID1`/`2` (`02h`/`03h`), `ANAR` (`04h`), `ANLPAR` (`05h`), `ANER` (`06h`),
  `CTRL1000` (`09h`), `STAT1000` (`0Ah`), `ESTATUS` (`0Fh`), and `GMII_PHY_PHYSR` (`11h`:
  link, full duplex, 10/100/1000M speed).
- **Not known (read back last written value, reset 0):** MAC offsets `01h`, `20h`, `42h`,
  `56h`, `57h`, `91h`, `92h`, and all other undocumented MAC offsets or PHY registers (such
  as page select `1Fh` and MMD/EEE registers `0Dh`/`0Eh`) store and read back what the driver
  writes with no invented default values.
- **Not implemented:** TCP Segmentation Offload (non-zero MSS in `tx_hdr2` is rejected),
  hardware VLAN tag insertion/stripping, Wake-on-LAN host wakeups, and IPv6 checksum offload
  (`AX_RXCOE_TCPV6`/`UDPV6`, `AX_TXCOE_TCPV6`/`UDPV6`).

## Save States

All state (MAC/PHY registers, EEPROM/eFuse, RX FIFO, Bulk IN/OUT reassembly buffers, link,
speed, counters, and embedded `usb-dev` port/speed copy) resides inside the `ax88179` struct
with no run-only globals.
