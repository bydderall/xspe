<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/saturn: Saturn

The Saturn machine built on `src/isa/sh` (model `sh2`, big-endian, routed through `XSPE_SH_BUS`)
and `src/isa/m68k` (model `m68000`, routed through `XSPE_M68K_BUS`).

## What is described

- **CPUs (`sched.lisp`, `loop.lisp`, `bus.lisp`, `src/rec/cpuloop.lisp`):** Dual Hitachi SH-2 (SH7604) at 28.63636 MHz
  (Master + Slave SH-2, both recompiled declaratively through `shx86`/`shppc` with guarded WRAM-H/WRAM-L
  direct loads and stores, bounds-checked WRAM-H code-watch invalidation, and `--interp` fallback; Slave
  started/stopped by SMPC `SSHON`/`SSHOFF`, Master/Slave FRT
  input capture doorbells at `01000000h` / `01800000h`), plus SH7604 on-chip 32/64-bit divider
  (`DIVU` at `FFFFFF00h`), 2-channel on-chip DMAC (`FFFFFF80h..FFFFFFBFh`, `DRCR0/1`, `IPRA`),
  free-running timer (`FRT` at `FFFFFE10h`), and 4 KiB cache-as-RAM scratchpad (`C0000000h`).
- **Memory map (`bus.lisp`):** 512 KiB Boot ROM (`00000000h`), 64 KiB Backup RAM (`00180000h`),
  1 MiB Low Work RAM (`00200000h`), 1 MiB High Work RAM (`06000000h`), 512 KiB SCSP Sound RAM
  (`05A00000h`), 512 KiB VDP1 VRAM + 256 KiB VDP1 Framebuffer (`05C00000h` / `05C80000h`),
  512 KiB VDP2 VRAM + 4 KiB CRAM (`05E00000h` / `05F00000h`), and cache-through mirrors via
  SH-2 address masking.
- **SCU, SCU DSP & SMPC (`scu.lisp`, `scudsp.lisp`, `model/`):** 3-channel synchronous direct- and indirect-mode SCU DMA
  (`05FE0000h`), SCU DSP coprocessor (`05FE0080h..05FE008Fh`: `PPAF`/`PPD`/`PDA`/`PDD`, 256×32 Program RAM,
  4×64×32 Data RAM `MD0..MD3`, 48-bit MAC/ALU, 1-stage prefetch with delayed branches/loops, D0-bus DMA and
  SCU DSP End IRQ bit 5 `45h`), SCU Timer 0/1 scanline compare IRQs, SCU interrupt controller (`IMS`/`IST`/`AIACK`
  routing VBlank-in `40h`, VBlank-out `41h`, HBlank-in `42h`, Timer0 `43h`, Timer1 `44h`, DSP End `45h`,
  Sound `46h`, SMPC `47h`, Pad `48h`, A-Bus Ext0 / CD Block `50h`, DMA2/1/0 `49h`/`4Ah`/`4Bh`, and VDP1 `4Dh`
  to Master SH-2), hardware revision register (`VER=4`), SMPC commands (`MSHON`, `SSHON`, `SSHOFF`, `SNDON`,
  `SNDOFF`, `CDON`, `CDOFF`, `SYSRES`, `CKCHG352`, `CKCHG320`, `INTBACK` Phase A status + Phase B standard/3D pad
  peripheral stream with CONTINUE/BREAK (`defhid-pad saturn-pad`), `SETSMEM`, `RESENAB`, `RESDISA`), and region
  `defmodel`s (`ntsc_u`, `ntsc_j`, `pal`; `-DXSPE_SATURNHW_MODELS`).
- **SCSP & M68EC000 (`scsp.lisp`):** Declarative YMF292-F SCSP register map (`05B00000h..05B00FFFh`
  on SH-2, mirrored at `100000h..1FFFFFh` on M68EC000), 32-slot PCM/FM/ADSR synthesis (`defvoice` /
  `defsoundchip`: 8/16-bit PCM, `SBCTL`, 17-bit noise LFSR, `OCT`/`FNS`, `LPCTL` 0–3, 10-bit ADSR EG,
  `TL`/`DISDL`/`DIPAN`/`MVOL`, sound stack FM, and `408h` `CA`/`SGC`/`EG` monitor), 128-step VLIW DSP
  effects processor (`COEF`, `MADRS`, `MPRO`, `TEMP`, `MEMS`, `MIXS`, `EFREG`, 16-bit float/linear
  `RBL`/`RBP`/`MDEC_CT` Sound RAM ring buffer, slot `ISEL`/`IMXL` sends, and slots 0–15 `EFSDL`/`EFPAN`
  returns), CD-DA `EXTS[0..1]` mixing through slots 16–17 `EFSDL`/`EFPAN` with `core:audio` 44.1 kHz
  stereo output, Timers A/B/C, `SCILV0..2` 3-bit 68k IPL routing, `SCIEB`/`SCIPD`/`SCIRE`,
  `MCIEB`/`MCIPD`/`MCIRE` -> SCU bit 6 (`46h`), SCSP DMA (`DMEA`/`DRGA`/`DTLG`/`DEXE`), and the
  M68EC000 sound CPU (`isa.m68k` model `m68000`) executing from 512 KiB SCSP Sound RAM
  (`000000h..07FFFFh`) on SMPC `SNDON`/`SNDOFF`.
- **CD Block (`cdblock.lisp`):** Declarative YGR/SH-1 host interface (`05800000h..058FFFFFh`: `DTR`,
  `HIRQ`, `HIRQMASK`, `CR1..CR4`, `MPEGRGB`), 200-sector buffer pool with buffer-full backpressure,
  24 filters/partitions with per-sector Mode 2 XA subheader matching, TOC/session/subcode/ISO 9660
  file-system commands (`00h..E1h`), 2x playback feed, and SCU A-Bus Ext0 IRQ.
- **BIOS HLE (`bios.lisp`):** Work RAM vector table (`06000000h..060003FFh`), SH-2 SCU IRQ wrappers
  (`SYS_SETUINT`/`SYS_GETUINT`), direct SH-2 vectors (`SYS_SETSINT`/`SYS_GETSINT`), clock/IMS/semaphore
  services (`SYS_CHGSYSCK`, `SYS_TASSEM`/`CLRSEM`, `SYS_SETSCUIM`/`CHGSCUIM`, `SYS_CHGUIPR`), and
  `BUP_Init` backup RAM jump-table services.
- **VDP1 & VDP2 (`vdp.lisp`, `present.lisp`, `show.lisp`):** VDP1 command table processor
  (full 3-bit `JP` Skip/Next/Assign/Call/Return, System and User clipping, local coordinates,
  double-buffered `FBCR` swap (`FCM`/`FCT`, `TVMR.VBE`, active-display and VBlank erase,
  `EDSR.BEF`/`CEF`, `PTMR` auto-plot), `EWLR`/`EWRR` erase rectangle, 8bpp/16bpp `TVMR` frame buffer, `MODR` mirroring,
  all 6 colour modes `CM=0..5`, normal/scaled/distorted sprites, quad polygons, polylines, lines,
  Gouraud shading, mesh, half-luminance, half-transparency, shadow, `MON`, `ECD`,
  `EDSR` status and VDP1 draw-end IRQ) composited over VDP2 back-screen colour (`BKTAU.BKCLMD`
  per-line table), line colour screen (`LNCLEN`/`LCTAU`/`LCTAL`), mosaic (`MZCTL`), NBG0/1 bitmaps (256/32768/16.77M
  `XBGR8888`, `LSTA0`/`VCSTA0`), NBG0..3 cell tilemaps, `RBG0` and `RBG1` affine rotation (`RPMD 0..3`,
  `WCTLD[7:0]` Rotation Parameter Window, `KTCTL`/`KTAOF` coefficient tables), Colour Calculation
  (`CCCTL`, `EXCCEN` 3-/4-layer blending, `BOKEN`/`BOKN` horizontal gradation, `CCRSA..CCRLB`), per-layer Colour Offset, Shadow (`SDCTL`),
  Windows 0/1 + `LWTA0`/`LWTA1` + Sprite Window (`WCTLA..WCTLD`), 15/24-bit CRAM, `SPCTL` Sprite Types `0..15`
  (`SPCLMD`, `SPWINEN`, `CRAOFB.SPCAOS`) and `PRINA`/`PRINB`/`PRIR`/`PRISA..PRISD` priorities with FNV-1a frame hashing.
  What both draw is `src/isa/satvdp`, as instructions.
- **Loader (`loader.lisp`):** Saturn CD disc images (`.cue`/`.bin`, `.chd`, `.iso` via `src/lib/cdisc.lisp`,
  loading `IP.BIN` to `06002000h` and the ISO 9660 1st Read File), raw big-endian SH-2 binaries
  (default `06004000h`), big-endian 32-bit SuperH `ELF32` (`EM_SH`), and optional `--bios` Boot ROM.

## What is not described yet

- VDP1 `4h` polygon command fills its bounding box in the loop path (`src/isa/satvdp/README.md`).

## Building and testing

```sh
cmake -B build-saturn -G Ninja -DXSPE_MACHINE=saturn -DXSPE_ENABLE_TESTING=ON
cmake --build build-saturn --target kit.saturn.sh2.hle
ctest --test-dir build-saturn -R '^(saturn_.*|lower_saturn_.*)$' --output-on-failure

# PS3 GameOS (LV2, Cell PPU big-endian, lv2_rsx scanout, lv2_audio, lv2_pad; uses clang + ld.lld via -DXSPE_KIT_CC=cc)
cmake -B build-saturn-lv2 -G Ninja -DCMAKE_C_COMPILER=clang -DXSPE_KIT_CC=cc -DXSPE_PLATFORM=lv2 -DXSPE_MACHINE=saturn -DXSPE_GPU=sw
cmake --build build-saturn-lv2 --target kit
```

<!-- modes -->
Modes: `hle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios PATH` | none | optional 512 KiB Saturn Boot ROM for LLE boot |
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--load ADDR` | 0: 06004000h | load/entry address in decimal for raw binaries |
