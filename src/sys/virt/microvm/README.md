<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# x86 MicroVM (`src/sys/virt/microvm`)

Lightweight x86-64 virtual machine without PCI, legacy PIC, VGA or PS/2 keyboard controller,
modelled as `:role :machine` revision `microvm` of family `virt_microvm`
(`-DXSPE_MACHINE=virt/microvm`, `-DXSPE_VIRT_MICROVM_MODELS=microvm`).

## Hardware Model

- **CPU**: x86-64 (`src/isa/x86`, `qemu64` model with IA-32 + IA-32e system level)
- **Interrupt Controllers**: Local APIC (`0xFEE00000`) and I/O APIC (`0xFEC00000`, 24 GSIs)
- **Peripherals**:
  - NS16550A COM1 UART (`0x3F8..0x3FF`, GSI 4)
  - MC146818 RTC (`0x70..0x71`, GSI 8)
  - fw_cfg (`0x510..0x511` / DMA `0x514..0x51B`)
  - 8 VirtIO-MMIO slots (`0xFEB00000..0xFEB00FFF`, stride `0x200`, GSIs 5..12: `virtblk` in slot 0,
    `virtrng` in slot 1)
  - ACPI GED reset/shutdown (`0x600..0x60F` and port `0xCF9`)
- **Boot**: Optional flat firmware/BIOS ROM (`--bios`, mapped at top of 4 GiB and below 1 MiB) or
  direct PVH/ELF32/ELF64/raw kernel boot.

## References

- Intel 64 and IA-32 Architectures Software Developer's Manual (`[SDM3]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- MicroVM MMIO/IO map and GSI assignments follow QEMU's `hw/i386/microvm.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle`, `hle` (the first is the default; `-DXSPE_MODE`). The hle build runs one static Linux program
([src/os/linux](../../../os/linux/README.md)).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional firmware/BIOS image (mapped at top of 4 GiB) |
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index |
