<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# ARM Virt (`src/sys/virt/arm`)

Virtual ARM reference platforms modelled as `:role :machine` revisions of family `virt_arm`
(`-DXSPE_MACHINE=virt/arm`, revisions selected with `-DXSPE_VIRT_ARM_MODELS=...`):

| Revision | Architecture | Interrupt Controller | Peripherals |
|---|---|---|---|
| `virt` (default) | AArch64 (`a57`) | GICv3 (GICD + GICR) | PL011 UART, PL031 RTC, PL061 GPIO, CFI pflash, fw_cfg, PCIe ECAM, 32 VirtIO-MMIO slots, PSCI 1.0 |
| `virtgic2` | AArch64 (`a57`) | GICv2 (GICD + GICC) | Same peripheral map as `virt` with GICv2 |
| `virt32` | AArch32 (`a9sys`) | GICv2 (GICD + GICC) | 32-bit ARMv7-A `virt` map with PL011, PL031, PL061, CFI pflash, fw_cfg, PCIe ECAM, 32 VirtIO-MMIO slots, PSCI |
| `sbsaref` | AArch64 (`a57`) | GICv3 (GICD + GICR) | SBSA Reference platform: PL011 UART, PL031 RTC, CFI pflash, AHCI, xHCI, Bochs VBE, PCIe ECAM |

## References

- Arm Architecture Reference Manual for A-profile (`[ARMARM]`), GIC Architecture Specification
  (`GICv2`/`GICv3`), Arm Power State Coordination Interface (`[ARMPSCI]`), Server Base System
  Architecture (`[SBSA]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- Platform-specific base addresses and SPI assignments matching QEMU's `virt` and `sbsa-ref`
  boards are marked `*(unverified)*` citing `[QEMU]`.

<!-- modes -->
Modes: `lle`, `hle` (the first is the default; `-DXSPE_MODE`). The hle build runs one static Linux program (below).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | pflash0 firmware image (UEFI/AAVMF or bare-metal ROM) |
| `--pflash1 FILE` | none | pflash1 variable store image |
| `--drive FILE` | none | raw block image for VirtIO-blk / SBSA AHCI |
| `--net-forward SPEC` | none | forward `tcp:HOSTPORT:PORT` on `127.0.0.1` to the console |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index when multiple revisions are subscribed |

## Linux user programs

`-DXSPE_MACHINE=linux-arm64` selects the HLE configuration of this board.
The kit takes a static AArch64 ELF as its image and returns the guest's exit
status. Use `--log 0 --unpaced --audio none` for just the program's output.
The CPU starts at EL0 with the image path as argv[0] and an empty environment.
Freestanding programs can use write, exit and exit_group.
It has no kernel, devices, dynamic loader, memory allocation calls or threads.
The ordinary `virt/arm` build still defaults to LLE.
