<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# RISC-V Virt (`src/sys/virt/riscv`)

Virtual and reference RISC-V platforms modelled as `:role :machine` revisions of family `virt_riscv`
(`-DXSPE_MACHINE=virt/riscv`, revisions selected with `-DXSPE_VIRT_RISCV_MODELS=...`):

| Revision | XLEN | Platform | Peripherals |
|---|---|---|---|
| `rv64virt` (default) | 64 | QEMU RISC-V `virt` | CLINT, PLIC, NS16550A, Goldfish RTC, SiFive Test, CFI pflash, fw_cfg, PCIe ECAM, 8 VirtIO-MMIO slots |
| `rv32virt` | 32 | QEMU RISC-V 32-bit `virt` | Same `virt` peripheral map for RV32G |
| `sifiveu` | 64 | SiFive HiFive Unleashed (`sifive_u`) | CLINT, PLIC, SiFive UART0/1, PRCI, SiFive Test |
| `sifivee` | 32 | SiFive HiFive1 (`sifive_e`) | CLINT, PLIC, SiFive UART0/1, PRCI/AON, SiFive Test |
| `spike` | 64 | RISC-V ISA Simulator (`spike`) | CLINT, HTIF (`tohost`/`fromhost`) console and exit |
| `shaktic` | 64 | IIT Madras Shakti C-class (`shakti_c`) | CLINT, PLIC, Shakti UART |
| `icicle` | 64 | Microchip PolarFire SoC Icicle Kit (`microchip-icicle-kit`) | CLINT, PLIC, NS16550A MMUART0/1, SYSREG |

## References

- RISC-V Unprivileged and Privileged Architecture Specifications (`[RVUNPRIV]`), RISC-V SBI Specification,
  SiFive FU540/FE310 manuals, OASIS VirtIO 1.2 (`[VIRTIO12]`).
- QEMU board memory maps and IRQ numbers follow QEMU's `hw/riscv/*.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle`, `hle` (the first is the default; `-DXSPE_MODE`). The hle build runs one static Linux program
([src/os/linux](../../../os/linux/README.md)).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | pflash0 firmware image (OpenSBI / bare-metal ROM) |
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index when multiple revisions are subscribed |
