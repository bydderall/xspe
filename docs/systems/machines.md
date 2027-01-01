<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Machines

## Index

* [Machines with code](#machines-with-code)
* [Directory layout and OS layers](#directory-layout-and-os-layers)
* [Skeletons](#skeletons)
* [The names](#the-names)
* [Work that several machines share](#work-that-several-machines-share)

Every machine of `src/sys`, and how far it is. All of them have code: a build of each one makes a
kit. How much of the hardware or of the system it has is in the machine's README.

## Machines with code

| Machine | `XSPE_MACHINE` | Where |
|---|---|---|
| PlayStation | `ps1` | `src/sys/ps1`, `src/os/ps1` |
| PlayStation 2 | `ps2` | `src/sys/ps2`, `src/os/ps2` |
| PlayStation 3 | `ps3` | `src/sys/ps3` |
| PlayStation 4 | `ps4` | `src/sys/ps4`, `src/os/orbis` |
| PlayStation 5 (programs that draw with the CPU; the GPU's command buffers and RDNA shaders to colour target 0; depth and block-compressed textures not yet) | `ps5` | `src/sys/ps5`, `src/os/orbis` |
| Microsoft Xbox Series X\|S (PE32+ titles load and run on the CPU; XMem and XGameRuntime's start; no GPU) | `xsx` | `src/sys/xsx`, `src/os/xbox` |
| Microsoft Xbox One (Gen8 profile on `src/os/xbox` and `src/sys/x64`: PE32+ titles, XMem and XGameRuntime HLE; no GPU) | `xone` | `src/sys/xone`, `src/os/xbox` |
| Windows (WIP: PE programs of x64, x86 or arm64, by `XSPE_NT_MODELS`, load with the virtual DLLs and DLL overrides; .NET programs on the CIL guest; x86 and arm64 run in tests only) | `win32` | `src/sys/win32`, `src/os/win32` |
| PlayStation Vita | `vita` | `src/sys/vita` |
| PlayStation Portable (programs load and run their threads; files, the GE, the display and audio not described yet) | `psp` | `src/sys/psp` |
| Nintendo Switch | `nx` | `src/sys/nx`, `src/os/horizon` |
| Nintendo Switch 2 (Cortex-A78C at EL0, GA10F GPU model with `mme2` and `sm86`, GPU presenter and NVN HLE hooks) | `ounce` | `src/sys/ounce`, `src/os/horizon` |
| Nintendo 64 | `n64` | `src/sys/n64` |
| Nintendo GameCube (a DOL as the IPL leaves one; `gx` described with a reference rasterizer) | `gc` | `src/sys/gc` |
| Nintendo Wii (Broadway with 8 BATs, 64 MiB MEM2, Hollywood MMIO and minimal synchronous IOS HLE on `src/sys/gc`) | `wii` | `src/sys/wii`, `src/sys/gc` |
| Nintendo Wii U (tri-core Espresso, MEM1/MEM2/MEM0, Latte/Hollywood MMIO, Cafe OS HLE and RPX/RPL + ELF32 loader) | `wiiu` | `src/sys/wiiu`, `src/os/cafe` |
| Nintendo DS | `nds` | `src/sys/nds` |
| Nintendo Game Boy Advance | `gba` | `src/sys/gba` |
| Nintendo Game Boy | `gb` | `src/sys/gb` |
| Nintendo Game Boy Color (on the Game Boy's machine) | `gbc` | `src/sys/gbc` |
| Nintendo Entertainment System (NTSC) | `nes` | `src/sys/nes` |
| Nintendo 3DS | `ctr` | `src/sys/ctr` |
| Nokia N-Gage (ARMv4T, 176x208 LCD, keypad/audio MMIO, Symbian OS 6.1 SWI HLE and E32/ELF32 loader) | `ngage` | `src/sys/ngage`, `src/os/symbian` |
| Apple iOS (AArch64 EL0 HLE on `src/os/darwin`: 24 MHz counter, 39-bit wide space, Darwin TLS `TPIDRRO_EL0`/`x18`, Mach-O 64-bit & `LC_DYLD_CHAINED_FIXUPS` loader, Darwin/XNU `svc #0x80` BSD/Mach traps and `libSystem` stubs) | `ios` | `src/sys/ios`, `src/os/darwin` |
| Android arm64 (AArch64 EL0 on `src/os/android`: 39-bit guest address space, bionic `TPIDR_EL0` TLS, ELF64/`ET_DYN` dynamic loader, Linux AArch64 SVC and bionic HLE hooks) | `android/arm64` (`arm64`) | `src/sys/android/arm64`, `src/os/android` |
| Atari 2600 | `a2600` | `src/sys/a2600` |
| Atari ST (MC68000 with 24-bit bus errors, ST Shifter low/med/high planar video, MC68901 MFP timers/IRQs, YM2149 sound, GEMDOS `.PRG` loader) | `st` | `src/sys/st` |
| Atari Jaguar (MC68000 at 13.295 MHz, 2 MiB DRAM, Tom Object Processor RGB16/CRY16 320x240, Blitter, VI/PIT IRQs, Jerry timers/joypad, JRISC GPU/DSP clean refusal, Cartridge/ABS/binary loader) | `jaguar` | `src/sys/jaguar` |
| Commodore 64 (MOS 6510 with PLA banking, VIC-II text/bitmap/sprites and raster IRQ, CIA1/CIA2, SID sound, PRG loader) | `c64` | `src/sys/c64` |
| Commodore Amiga (500, OCS: 68000, Agnus Copper/Blitter, Denise bitplanes/RGB444, Paula IRQs, CIA-A/B, Hunk loader) | `amiga` | `src/sys/amiga` |
| Apple 68k Macintosh Family (29 models via `XSPE_MAC_MODELS`, default `quadra800`: Compact `mac128k`..`macclassic`, 68020/030 `macse30`/`macclas2`/`macii`..`maclc3`, Quadra `quadra610`..`quadra950`, PowerBook `pb100`..`pb540`; DJMEMC, VIA1/2 + CUDA/ADB/RTC, DAFB 1–24bpp, EASC, NCR 53C96 ESP + PDMA / 5380 SCSI, SONIC, Z85C30 ESCC, SWIM2, NuBus) | `mac/quadra800` (`quadra800`) | `src/sys/mac/quadra800` |
| Sega Mega Drive / Genesis | `md` | `src/sys/md` |
| Sega Saturn (dual SH-2, SH7604 DIVU/FRT, SCU DMA/IRQs, SMPC, VDP1/VDP2 compositor, binary/ELF32 loader) | `saturn` | `src/sys/saturn` |
| Sega Dreamcast (SH-4 + AICA ARM7DI/PCM/ADPCM + Holly IRQs/DMAs + PowerVR2 TA/3D rasterizer + Maple controller + GD-ROM SPI/DMA) | `dreamcast` | `src/sys/dreamcast` |
| Panasonic 3DO Interactive Multiplayer (ARM60 `arm7di`, 2 MiB DRAM, 1 MiB VRAM, MADAM/SPORT, CLIO timers/IRQs, VDL RGB555 scan-out, AIF/Opera loader, a first part of Portfolio) | `threedo` | `src/sys/threedo` |
| Zeebo (ARM11 `arm11`, 32 MiB SDRAM, 2 MiB MDP VRAM, Adreno 130/MSM MMIO, BREW vtable/SWI HLE, `.MOD`/ELF32 loader) | `zeebo` | `src/sys/zeebo`, `src/os/brew` |
| SNK Neo Geo (MVS / AES: 68000 + Z80, LSPC2 fix and sprite layers, YM2610 sound, `.neo` / P-ROM loader) | `neogeo` | `src/sys/neogeo` |
| MSX1 (Z80, TMS9918A VDP, AY-3-8910 PSG + joystick, i8255A PPI slot banking, 64 KiB RAM, `AB`-header cartridge loader) | `msx1` | `src/sys/msx1` |
| ColecoVision (Z80, TMS9918A/TMS9928A/TMS9929A VDP with scanline 5S/C flags & VBlank NMI, SN76489 PSG, Super Game Module 32 KiB RAM + AY-3-8910 PSG, MegaCart 16 KiB bankswitching, Roller/Super Action quadrature spinner IRQ & extra keypad codes; models `coleco-ntsc`, `coleco-pal`, `coleco-sgm`) | `coleco` | `src/sys/coleco` |
| Mattel Intellivision (CP1610 10-bit decles, STIC AY-3-8900 160x192 Color Stack/FG-BG/8 MOBs with pixel collisions, AY-3-8914 PSG + dual 16-direction disc/keypad controllers, EXEC/GROM/GRAM, optional Intellivoice & ECS, `.int`/`.bin`/`.rom` Intellicart + Mattel page-flipping; models `intv`, `intv2`, `intv-ecs`, `intv-pal`) | `intv` | `src/sys/intv` |
| Mattel HyperScan (Sunplus SPG290 SoC: 108 MHz S+core7 `score7`, NTSC/PAL models, 16 MiB SDRAM, 8 MiB NOR Flash, 32 KiB SRAM, PPU/TVE/LCD 320x240 & 640x480 RGB555/RGB565/YUV422 + BG/sprite layers, 16-ch PCM/ADPCM SPU + DAC FIFO, INTC, 6 timers, WDT, DMA, dual 14-button controllers, ISO-15693 RFID card reader `--card`, CD-ROM/ATAPI ISO9660/`HYPER.EXE` & Flash BIOS loader; `hle` and `lle`) | `hyperscan` | `src/sys/hyperscan`, `src/dev/soc/spg290` |
| Philips CD-i (`cdi210`, `cdi220`, `cdi450`, `cdi910`: SCC68070 15.5 MHz + on-chip LIR/PICR/I2C/UART/T0-T2/DMA/MMU, MCD212 VDSC dual planes ICA/DCA/DYUV/CLUT4-8/RGB555/QHY/RL3/RL7, CDIC Mode 2 Form 1/2 & ADPCM Level A/B/C, SLAVE MCU, MK48T08 NVRAM/RTC, optional DVC hooks) | `cdi` | `src/sys/cdi` |
| Apple Bandai Pippin (`pippin-atmark`, `pippin-world`: PowerPC 603 66 MHz, 6 MiB RAM, 4 MiB ROM, 128 KiB NVRAM, TAOS ASIC 640x480/512x384 CLUT8/RGB555 + flicker filter & IRQ/DMA, 4x SCSI/IDE CD-ROM ISO9660/HFS, AppleJack P-ADB, GeoPort Z8530 SCC, 16-bit stereo AWACS audio) | `pippin` | `src/sys/pippin` |
| NeXTcube / NeXTstation (`next-cube040`, `next-cube030`, `next-station`, `next-station-color`: MC68040/MC68030, 8-64 MiB DRAM, 128 KiB ROM, NeXT ASIC INT/12-ch DMA/SCR1-2/Hardclock/Event Counter/MC68HC68T1 & MCS1850 RTC, Z8530 SCC, NCR 53C90 SCSI, MB8795 Ethernet, 82077AA Floppy/MO, DSP56001 Host Interface, Soundbox/KMS 44.1 kHz audio, 1120x832 MegaPixel Mono & Color displays) | `next` | `src/sys/next` |
| Tiger Game.com (Sharp SM8521 at 5.53 MHz, 200x160 4-shade LCD with 2x VRAM & DMA bit-blitter, 4-ch sound, dual cartridge slots, 13x10 touchscreen, timers/IRQs, `.tgc`/`.bin` loader) | `gamecom` | `src/sys/gamecom` |
| Bandai WonderSwan / WonderSwan Color / SwanCrystal (NEC V30MZ 16-bit x86 at 3.072 MHz via `src/isa/x86` real mode, 16/64 KiB RAM, 1/2 KiB EEPROM, ASWAN/SPHINX 224x144 mono & 4096-colour PPU with SCR1/SCR2/128 sprites/windows & GDMA/SDMA, 4-ch wavetable/voice/sweep/noise + HyperVoice audio, Bandai 2001/2003 cart/SRAM/EEPROM/RTC, `.ws`/`.wsc` loader) | `wswan` | `src/sys/wswan` |
| Atari Lynx / Lynx II (65SC02 `g65sc02` at 4 MHz, 64 KiB RAM, 512 B boot ROM & `MAPCTL`, Suzy sprite engine & 16x16/32x16 math coprocessor, Mikey 160x102 12-bit RGB444 LCD DMA, 8 cascaded timers, 4-ch LFSR audio with Lynx II stereo panning, ComLynx UART, `.lnx`/`.lyx`/`.o` loader) | `lynx` | `src/sys/lynx` |
| Sinclair ZX Spectrum 48K (Z80, ULA 320x240 bitmap/attribute/border video, 1-bit EAR beeper, 8x5 keyboard, Kempston, `.sna` loader) | `zxspec` | `src/sys/zxspec` |
| Midway 8080 B&W arcade board (Z80/8080 subset in IM 0, 16-bit barrel shifter, rotated 224x256 1-bpp VRAM, `RST 1`/`RST 2` raster IRQs, discrete sound triggers) | `midway8080` | `src/sys/midway8080` |
| SG-1000 / SC-3000 (Z80, TMS9918A VDP with VBlank IRQ, SN76489 PSG, i8255A PPI joysticks, 1 KiB mirrored RAM, cartridge loader) | `sg1000` | `src/sys/sg1000` |
| Amstrad CPC 464/6128 (Z80, MC6845 CRTC, Gate Array 27-colour Modes 0/1/2 640x200 & 52-line HSync IRQ, AY-3-8912 PSG via i8255A PPI, 128 KiB RAM banking, `.sna` loader) | `cpc` | `src/sys/cpc` |
| Apple II / II+ (MOS 6502, 48 KiB RAM + Language Card, `C000h`–`C0FFh` soft-switches, 280x192 Text/Lo-Res/Hi-Res/Mixed video, 1-bit `C030h` speaker, binary loader) | `apple2` | `src/sys/apple2` |
| BBC Micro Model B (MOS 6502, MC6845 CRTC, Video ULA 640x256 Modes 0/1/2/4/5, SN76489 PSG via System VIA slow bus, dual 6522 VIAs with VSync CA1 IRQ, sideways ROM, binary loader) | `bbcmicro` | `src/sys/bbcmicro` |
| CPS-1 arcade board (68000 + Z80, YM2151 OPM FM, OKI MSM6295 ADPCM, CPS-A/B 384x224 Scroll 1/2/3 & OBJ PPU, 192 KiB GFX RAM, JAMMA inputs, `CPS1` bundle / P-ROM loader) | `cps1` | `src/sys/cps1` |
| Williams 6809 arcade board (MC6809, dual MC6821 PIAs, 304x256 4-bpp column-major bitmap, 16-entry `BBGGGRRR` palette, SC2 DMA blitter, VBlank/4ms PIA IRQs, watchdog, PIA0 sound DAC, banked ROM loader) | `williams` | `src/sys/williams` |
| Vectrex (MC6809, MOS 6522 VIA, AY-3-8912 PSG, DAC/integrator 256x320 phosphor vector rasterizer, 1 KiB RAM, cartridge & optional BIOS loader) | `vectrex` | `src/sys/vectrex` |
| Atari 800 (MOS 6502 1.79 MHz, 48 KiB RAM, ANTIC Modes 2–F/PMG/DLI/WSYNC + GTIA 128-colour/GTIA 9-11/collisions, POKEY 4-channel audio/timers, MC6821 PIA, `.XEX`/cartridge/OS ROM loader; NTSC/PAL models) | `atari800` | `src/sys/atari800` |
| Atari 5200 (SALLY 6502C 1.79 MHz, 16 KiB RAM, GTIA `C000h`, ANTIC `D400h` Modes 2–F/PMG/DLI, POKEY `E800h` 4-port analog pots & keypad scan, 2 KiB BIOS, 16K 1/2-chip/32K/banked 40K mappers) | `a5200` | `src/sys/a5200` |
| Atari 7800 (SALLY 6502C 1.79/1.19 MHz, MARIA `dev/video/maria` DLL/DL 160A–320D GPU, TIA audio/ProLine inputs, RIOT 6532, 4 KiB RAM, 4K/16K BIOS, `.a78` SuperGame/POKEY/SuperRAM/Absolute/Activision mappers) | `a7800` | `src/sys/a7800`, `src/dev/video/maria` |
| Atari XEGS (SALLY 6502C 1.79/1.77 MHz, 64 KiB RAM, PIA Port B MMU for OS/BASIC/built-in ROM/Self-Test, GTIA `TRIG2` keyboard detect, POKEY, ANTIC Modes 2–F/PMG/DLI, 32 KiB system ROM, `D500h` 32/64/128K XEGS carts & `.XEX` loader) | `xegs` | `src/sys/xegs` |
| TRS-80 Color Computer (MC6809E, dual MC6821 PIAs with Field Sync IRQ & 6-bit DAC, MC6883 SAM, MC6847 VDG 256x192 9-colour renderer, 64 KiB RAM, `.BIN` / Program Pak ROM loader) | `coco` | `src/sys/coco` |
| TKG4 dual-CPU arcade board (Z80 + Intel 8035 MCS-48 sound MCU, i8255A PPI, 224x256 2-bpp tilemap + 128 sprites + RGB palette PROM, 8-bit sound DAC, VBlank NMI, flat / `DKG4` bundle loader) | `dkong` | `src/sys/dkong` |
| Magnavox Odyssey 2 / Philips Videopac G7000 (Intel 8048 MCS-48, Intel 8244/8245 VDC 160x200 grid/characters/sprites & 24-bit shift-register sound, 128 B external RAM, banked cartridge / `O2RM` loader) | `odyssey2` | `src/sys/odyssey2` |
| Taito F2 System arcade board (68000 + Z80, Yamaha YM2610 OPNB FM/SSG/ADPCM-A/B, TC0100SCN 320x224 2-scroll + FG0 tilemap, TC0200OBJ 16x16 sprites, 4096-colour RGB555 palette RAM, `TF2!` / P-ROM loader) | `taitof2` | `src/sys/taitof2` |
| Galaxian-class Z80 arcade hardware (Z80, 224x256 LFSR scrolling colour starfield + column-scroll tilemap + 8 sprites + 8 bullets, 32-entry `BBGGGRRR` colour PROM, AY-3-8910 PSG, VBlank NMI, flat / `GALX` loader) | `galaxian` | `src/sys/galaxian` |
| Sega Master System (Z80, Sega 315-5124 Mode 4 VDP 256x192 64-colour scrolling tilemap & 64 sprites, SN76489 PSG, Sega 3-slot ROM/SRAM mapper, 8 KiB RAM, `.sms` ROM loader) | `sms` | `src/sys/sms` |
| Namco Z80 arcade board (Z80, Namco 3-voice WSG wavetable PSG, 224x288 8x8 tilemap, 8 16x16 hardware sprites, 32-entry `BBGGGRRR` colour PROM, IM 2 VBlank IRQ, `PACM`/ROM loader) | `pacman` | `src/sys/pacman` |
| Sega System 16B arcade board (68000 + Z80, YM2151 OPM FM, dual 320x224 scrolling tilemap planes, hardware sprites, 15-bit `sBGR555` Palette RAM, Level 4 VBlank IRQ, `S16B`/ROM loader) | `segas16` | `src/sys/segas16` |
| TRS-80 MC-10 (MC6803 with 128-byte internal RAM & 16-bit timer/OCF IRQ, MC6847 VDG 256x192 9-colour renderer, 1-bit sound DAC, 20 KiB RAM, `MC10`/ROM loader) | `mc10` | `src/sys/mc10` |
| Texas Instruments TI-99/4A (TMS9900 16-bit workspace CPU, TMS9918A VDP 256x192, SN76489 PSG, TMS5220 LPC-10 speech synthesizer, 256 B scratchpad + 32 KiB expansion RAM, TMS9901 CRU I/O, flat / `TI99` loader) | `ti99` | `src/sys/ti99` |
| Emerson Arcadia 2001 (Signetics 2650, Signetics 2637 UVI 128x208 8-colour tile/UDG/sprite renderer & 3-channel tone/noise audio, VRLE VBlank Sense & IRQ, 4/8 KiB cartridge ROM loader) | `arcadia` | `src/sys/arcadia` |
| Toaplan 1 arcade board (68000 + Z80, Yamaha YM3812 OPL2 9-ch 2-op FM on the Z80's ports, sound map from MAME, [refs](../refs.md), 320x240 4-layer scrolling tilemaps + 128 16x16 sprites + 1024-colour RGB555 palette, flat / `TP1!` loader) | `toaplan1` | `src/sys/toaplan1` |
| CAVE 1st-Generation arcade board (14 MHz 68000, OKI MSM6295 4-ch ADPCM, one board's map from MAME, [refs](../refs.md), 320x240, one scrolling tilemap + 256 16x16 sprites + 16384-colour RGB555 palette, flat / `CAVE` loader) | `cave` | `src/sys/cave` |
| NEC TurboGrafx-16 / PC Engine (HuC6280 with 21-bit MPR MMU, HuC6270 VDC tiles/sprites/DMA, HuC6260 VCE palette, `.pce` HuCard loader) | `pce` | `src/sys/pce` |
| NEC PC-FX (V810 with separate memory/I/O bus, 2 MiB RAM, dual HuC6270 VDCs, HuC6261 YUV compositor, HuC6272 KING KRAM, priority ICU/Timer, BIOS/ELF32/flat loader) | `pcfx` | `src/sys/pcfx` |
| Nintendo Virtual Boy (V810 VUE at 20 MHz, 64 KiB WRAM, 64 KiB SRAM, VIP stereo 384x224 dual-eye Worlds/BGs/Affine/OBJ, VSU 6-ch wavetable+noise audio, Timer, dual-D-pad controller, `.vb` ROM loader) | `vb` | `src/sys/vb` |
| Microsoft Xbox (the machine, the XBE loader and the kernel's exports, mle; the guest stops at IA-32 forms not described yet; NV2A not connected) | `xbox` | `src/sys/xbox` |
| Microsoft Xbox 360 (tri-core IBM Xenon `xenon`, 512 MiB unified big-endian memory, XEX2/ELF64 loader, `xboxkrnl.exe`/`xam.xex` ordinal HLE, `VdSwap` display scan-out) | `x360` | `src/sys/x360`, `src/os/x360krnl` |
| Fujitsu FM Towns Marty (IA-32 system mode, 4 MiB RAM, two-layer GRB555/paletted VRAM, 16x16 sprites, RF5C68 sound, I/O ports, Towns OS/Phar Lap `.EXP`/ELF32 HLE) | `towns` | `src/sys/towns`, `src/os/townsos` |
| Java (JVM) | `jvm` | `src/sys/jvm` |
| Adobe Flash Player (AVM1 and AVM2) | `flash` | `src/sys/flash` |
| SUBLEQ (number files, [SQRUN]'s form; the console's output, a file as input) | `subleq` | `src/sys/subleq` |
| WebAssembly (a binary module, a WASI command: fd_write, proc_exit, the arguments and the monotonic clock of preview 1) | `wasm` | `src/sys/wasm` |
| Varvara (Uxn ROMs: System, Console, Screen, Controller, Mouse, File and Datetime; no Audio yet) | `varvara` | `src/sys/varvara` |
| Snapdragon aDSP, the QCS6490's (six Hexagon threads in system mode, an ELF32 image, semihosting; no L2VIC or QTimer yet) | `adsp` | `src/sys/adsp` |
| Snapdragon cDSP, the QCS6490's as QEMU's qcs6490-cdsp (the aDSP's machine with its facts: a V68 of six threads, HVX of 128 bytes, its integer instructions as QEMU's) | `cdsp` | `src/sys/cdsp` |
| CDC 6000 / Cyber 170 (`cy175`, `cdc6600`, `cy865` via `--model`: 10 or 20 PPs, 60-bit CP, 6612 console, 669/679 tapes, SCR and 865 maintenance channel 17; deadstarts KRONOS 2.1 and NOS 2.8.7 tapes; no disks yet) | `cyber` | `src/sys/cyber` |
| CDC Cyber 180 (64-bit Virtual State CPU, 48-bit segmented PVA MMU with ring brackets and 4 KiB page tables, Segment 15 console/maintenance channel MMIO, monitor traps and hex image loader) | `cy180` | `src/sys/cy180` |
| CDC Cyber 18 (the 1700 line; a core image, the 1711/1713 teletypewriter; no MSOS: no disks yet) | `cy18` | `src/sys/cy18` |
| CDC 1604 / 3000 (`cdc1604`, `cdc3300`, `cdc3600` via `--model`: 48-bit 32K 1604, 24-bit 262K paged 3300 with PIF, and 48-bit 262K 8-bank 3600 with OB/IB and storage protect; six buffered channels, typewriter, paper tape and card reader) | `cdc48` | `src/sys/cdc48` |
| CDC Cyber 200 model 205 (64-bit STAR-100 lineage scalar and memory-to-memory vector processor, 256 registers, bit-addressed 64-bit word memory with 4 KiB page tables, control-vector masking, gather/scatter/compress, station processor channel MMIO and monitor `EXJ`) | `cy205` | `src/sys/cy205` |
| IBM System/370 (one S/370 CPU in the BC and EC modes with DAT, keys and prefixing; the channels, a 3215 console, printers, a card reader and punch, CKD DASDs; configured from a Hercules configuration; IPLs MVS 3.8j TK4-) | `s390` | `src/sys/s390` |
| Generic Q35 machine (x86-64, SeaBIOS and OVMF boot to the UEFI shell) | `q35` | `src/sys/q35` |
| Dell Dimension XPS H266 (Pentium II, 440FX and PIIX3, PC87307; lle: Dell's BIOS boots FreeDOS from the IDE disk) | `xpsh266` | `src/sys/xpsh266` |
| ARM Virt (AArch64 `virt`/`virtgic2`/`sbsaref` and AArch32 `virt32`: GICv3/GICv2, PL011, PL031, PL061, CFI pflash, fw_cfg, PCIe ECAM, 32 VirtIO-MMIO slots, PSCI 1.0, SBSA AHCI/xHCI/Bochs VBE) | `virt/arm` | `src/sys/virt/arm` |
| RISC-V Virt (`rv64virt`, `rv32virt`, `sifiveu`, `sifivee`, `spike`, `shaktic`, `icicle`: CLINT, PLIC, NS16550A/SiFive/Shakti UART, Goldfish RTC, SiFive Test, CFI pflash, fw_cfg, PCIe ECAM, 8 VirtIO-MMIO slots, SBI, HTIF) | `virt/riscv` | `src/sys/virt/riscv` |
| LoongArch Virt (`la464` with its MMU and exceptions: EIOINTC, PCH-PIC, PCH-MSI, IPI, 4 NS16550A, LS7A RTC, ACPI GED, CFI pflash, fw_cfg, PCIe with VirtIO, devicetree and direct kernel boot) | `virt/loong` | `src/sys/virt/loong` |
| m68k Virt (MC68040: 6x Goldfish PIC on IPL 1..6, Goldfish TTY, Goldfish RTC, VirtCtrl, 128 VirtIO-MMIO slots, Linux/m68k `bootinfo`) | `virt/m68k` | `src/sys/virt/m68k` |
| OpenRISC Virt (`virt` and `or1ksim`: OMPIC, NS16550A, Goldfish RTC, SiFive Test/syscon reset, PCIe ECAM, 8 VirtIO-MMIO slots) | `virt/or1k` | `src/sys/virt/or1k` |
| Xtensa Virt (`virt`, `sim`, `lx60`, `lx200`, `ml605`, `kc705`: NS16550A, XTFPGA board regs, CFI pflash, PCIe ECAM, VirtIO-MMIO, SIMCALL semihosting) | `virt/xtensa` | `src/sys/virt/xtensa` |
| s390x CCW Virt (`ccwvirt` / `s390-ccw-virtio`: z/Architecture, Channel Subsystem CSS, VirtIO-CCW blk/rng/net, SCLP `SERVC` console, `DIAG 500h`/`308h`, IPL) | `virt/s390x` | `src/sys/virt/s390x` |
| x86 MicroVM (`qemu64` IA-32/IA-32e: LAPIC, IOAPIC, COM1 NS16550A, MC146818 RTC, fw_cfg, 8 VirtIO-MMIO slots, ACPI GED reset/shutdown) | `virt/microvm` | `src/sys/virt/microvm` |
| ARM Versatile / RealView / Integrator/CP (`verspb`, `versab`, `rveb`, `rvpba8`, `rvpbxa9`, `integcp`: PL190/GIC, PL011, SP804, PL031, PL110/PL111, PL061, PCI/SMC) | `arm/versatil` | `src/sys/arm/versatil` |
| ARM Versatile Express & Calxeda Highbank/Midway (`vexpa9`, `vexpa15`, `highbank`, `midway`: GIC, PL011, SP804, PL031, PL111/HDLCD, CFI pflash, MMCI/SDHCI) | `arm/vexpress` | `src/sys/arm/vexpress` |
| Raspberry Pi (`raspi0`, `raspi1ap`, `raspi2b`, `raspi3ap`, `raspi3b`, `raspi4b`: BCM2835/2836/2837/2711, PL011 + mini-UART, system timer, VideoCore mailbox/framebuffer, GPIO, SDHCI, GIC-400 on Pi 4B) | `arm/raspi` | `src/sys/arm/raspi` |
| ARM Cortex-M Boards (`lm3s811`, `lm3s6965`, `mps2an385`, `mps2an386`, `mps2an500`, `mps2an505`, `mps2an511`, `mps2an521`, `mps3an524`, `mps3an547`, `microbit`, `netduin2`, `netduinp`, `stm32vl`, `bl475e`, `olimex405`: NVIC, SysTick, CMSDK/PL011/STM32/nRF51 UART, Flash/SRAM map) | `arm/cortexm` | `src/sys/arm/cortexm` |
| Allwinner Boards (`cubie` A10, `orangepi` H3, `bpim2u` R40: A10-PIC/GIC-400, DW-APB 16550A UART, Timer, CCU, SDHCI/MMC, EMAC/GMAC) | `arm/allwin` | `src/sys/arm/allwin` |
| NXP i.MX Boards (`sabrelt` i.MX6Q, `imx6ul`, `imx7d`, `imx25pdk`, `kzm` i.MX31: GIC/AVIC, i.MX UART/EPIT/GPT/CCM/SRC, USDHC/ESDHC) | `arm/imx` | `src/sys/arm/imx` |
| ASPEED & Nuvoton BMC Boards (`palmetto`, `romulus`, `wspoon`, `ast2500`, `ast2600`, `rainier`, `fuji`, `bletchl`, `ast1030`, `fby35`, `npcm750`: VIC/GIC/NVIC, 16550A UART, SCU/GCR, Timer, I2C, SPI/FMC flash) | `arm/aspeed` | `src/sys/arm/aspeed` |
| AMD/Xilinx Zynq / ZynqMP / Versal (`zynqa9`, `zcu102`, `versal`: GIC, Cadence/PL011 UART, TTC timer, SLCR/CRL, OCM, SDHCI) | `arm/xilinx` | `src/sys/arm/xilinx` |
| ARM Handheld & Legacy SoCs (`mainst`, `spitz`, `akita`, `borzoi`, `terrier`, `tosa`, `connex`, `verdex`, `musicpal`, `n800`, `n810`, `sx1`, `cheetah`, `collie`, `z2`: PXA255/270, OMAP1/2, SA-1110, Marvell MV88W8618) | `arm/pxaomap` | `src/sys/arm/pxaomap` |
| Qualcomm Snapdragon (`sm8975`: Oryon CPU, Adreno 850, GICv3) | `arm/qcom` | `src/sys/arm/qcom` |
| IBM PowerPC pSeries / PowerNV (`pseries` sPAPR hypercalls/VIO VTY/RTAS/XICS/XIVE/PHB, `powernv8`, `powernv9`, `powernv10` OPAL/XSCOM/PSI/LPC UART/PNOR) | `ppc/pseries` | `src/sys/ppc/pseries` |
| Apple PowerPC Mac (`mac99` Core99 UniNorth/KeyLargo/OpenPIC/PMU/ADB/ESCC/ATA/VGA, `g3beige` Grackle/Heathrow/CUDA/ADB/ESCC/ATA/VGA) | `ppc/mac` | `src/sys/ppc/mac` |
| PowerPC Embedded / PReP (`ppce500`, `mpc8544`, `prep40p`, `bamboo`, `ref405ep`, `sam460ex`, `ml507`, `amigaone`, `pegasos2`: MPIC/i8259/UIC/XPS INTC, NS16550A, RTC, PCI, ATA, CFI flash) | `ppc/embedded` | `src/sys/ppc/embedded` |
| MIPS Boards (`malta` GT-64120/PIIX4/i8259/i8254/RTC/NS16550A/PCI/ATA/VGA, `mipssim`, `magnum`, `pica61`, `fuloong`, `boston`, `loong3v`) | `mips/malta` | `src/sys/mips/malta` |
| Sun SPARC sun4m / LEON3 (`ss5`, `ss4`, `ss10`, `ss20`, `ss600mp`, `lx`, `voyager`, `classic`, `book` Slavio/IOMMU/ESCC/ESP/TCX/CG3, and `leon3` GRLIB APBUART/IRQMP/GPTIMER) | `sparc/sun4m` | `src/sys/sparc/sun4m` |
| Sun SPARC64 sun4u / sun4v (`sun4u` Sabre/Simba PCI/NS16550A/RTC/ATA/VGA/OpenBIOS, `sun4v`, and `niagara` UltraSPARC T1/T2 HV) | `sparc/sun4u` | `src/sys/sparc/sun4u` |
| PC (568 boards of history from the IBM PC to the Pentium III by their chipsets, on-board devices and firmware, and QEMU's `i440fx`, `isapc`, `xenfv`: rows of `models.lisp`, chosen via `XSPE_PC_MODELS`; [which ones work](pcs.md)) | `pc` | `src/sys/pc` |
| DEC Alpha Clipper (EV67 + 21272 Tsunami/Typhoon Cchip/Dchip/Pchip0, Cypress 82C693 PCI-ISA, dual 8259A, 8254 PIT, MC146818 RTC, NS16550A, ATA IDE, std VGA, SRM HWRPB/PALcode) | `alpha/clipper` | `src/sys/alpha/clipper` |
| HP PA-RISC (B160L 32-bit PA-1.1 with Lasi/Dino/Artist/VGA and C3700 64-bit PA-2.0 with Astro/Elroy/SuperIO, NS16550A, PS/2, SeaBIOS-hppa via `XSPE_PARISC_MODELS`) | `hppa/parisc` | `src/sys/hppa/parisc` |
| Renesas SuperH R2D-PLUS / SHIX (SH-4 `sh4` with `XSPE_SH_BUS`: R2D-PLUS SH7751R FPGA IRL/SM501/PCI/CF-ATA/pflash and minimal SH7750 `shix` via `XSPE_R2D_MODELS`) | `sh/r2d` | `src/sys/sh/r2d` |
| Arduino (AVR: `uno`, `duemil`, `mega`, `mega2560`; ATmega328P/1280/2560 Flash/SRAM/EEPROM, USART0–3, Timer0–5, GPIO ports, ELF32/Intel HEX/raw loader) | `avr/arduino` | `src/sys/avr/arduino` |
| m68k ColdFire & NeXT (`mcf5208` M5208EVB, `an5206` Arnewsh 5206, `m5206e` M5206eC3, `m5475evb` ColdFire V4e, `firebee` Atari FireBee, `mvme101`, `nextcube` NeXTcube MC68040; ColdFire INTC/UART/PIT/Timer/SLT/FEC/CCM and NeXT SCR/INT/Z8530 SCC/NCR 53C90 SCSI/1120x832 VRAM) | `m68k/boards` | `src/sys/m68k/boards` |
| AMD/Xilinx MicroBlaze Boards (`s3adsp` Spartan-3A DSP 1800A, `ml605` Virtex-6 ML605, `zynqpmu` ZynqMP PMU; XPS/AXI INTC, Timer, UARTLite/16550A, CFI Flash, PMU IOM) | `mblaze/boards` | `src/sys/mblaze/boards` |
| Intel/Altera Nios II Boards (`m50ghrd` MAX 10 10M50 GHRD with MMU, `nommu` generic No-MMU; Altera Interval Timer, JTAG UART, Avalon/16550A UART, System ID, IIC) | `nios2/boards` | `src/sys/nios2/boards` |
| Renesas RX GDBSim (`rx62n7` R5F562N7, `rx62n8` R5F562N8; RX62N ICU, SCI0–2 UART, CMT0/1, TPU0–5, Flash/Data Flash/SRAM/SDRAM) | `rx/gdbsim` | `src/sys/rx/gdbsim` |
| Infineon TriCore boards (`testbrd` QEMU's `tricore_testboard`, TC1.6.2, with its test device; `tc277` AURIX TC277 TriBoard, CPU0, TC1.6.1, STM0, ASCLIN0, SCU, 256-node IR) | `tricore/triboard` | `src/sys/tricore/triboard` |
| Axis CRIS DevBoard (`dev88` Axis DevBoard 88 / ETRAX FS; CRISv32, PIC, Timer0/1, SER0 UART, NAND/GPIO, Ethernet MAC, Flash/SRAM/DDR) | `cris/axis` | `src/sys/cris/axis` |
| LatticeMico32 Boards (`evr` lm32-evr, `uclinux` lm32-uclinux, `milkymst` Milkymist One SoC; LM32/Milkymist UART, Timers, SysCtl, CFI Flash, SDRAM) | `lm32/boards` | `src/sys/lm32/boards` |
| C bitcode (`src/isa/cbc` runner for `tools/xcc` programs) | `cbc` | `src/sys/cbc` |
| DEC PDP-11 (19 models, the 11/03 to the 11/94; the 11/70 by default: `XSPE_PDP11SYS_MODELS`) | `pdp11` | `src/sys/pdp11` |
| DEC VAX (13 models of the VAX, MicroVAX and VAXstation; the MicroVAX 3900 by default: `XSPE_VAXSYS_MODELS`) | `vax` | `src/sys/vax` |

## Directory layout and OS layers

`cmake/machine.cmake` discovers machines in both the flat 1-level layout and the 2-level family layout, so hardware
families can be grouped incrementally without moving unrelated boards:

- **1-level board:** `src/sys/<board>/machine.cmake` (selected with `-DXSPE_MACHINE=<board>`).
- **2-level family board:** `src/sys/<family>/<board>/machine.cmake` (for example `src/sys/mac/quadra800/`
  and `src/sys/android/arm64/`). Select explicitly with
  `-DXSPE_MACHINE=<family>/<board>`, or by unique short alias `-DXSPE_MACHINE=<board>`. If two families share a
  `<board>` name, the short alias is refused with the list of `<family>/<board>` choices and each colliding board must
  opt in with `set(XSPE_MACHINE_QUALIFIED ON)` (`tools/ci/check-sys.py`).
- **Derived CMake variables:** `xspe_resolve_machine` exposes `XSPE_MACHINE_PATH` (relative to `src/sys`),
  `XSPE_MACHINE_DIR`, `XSPE_MACHINE_CMAKE`, `XSPE_MACHINE_FAMILY`, `XSPE_MACHINE_BOARD`, `XSPE_MACHINE_ALIAS`, and a
  flat C/Lisp/binary-safe `XSPE_MACHINE_ID` (`<board>` when unique across `src/sys`, or `<family>_<board>` when a board
  name is shared).
- **ISA-parametric OS/HLE layers:** OS personalities live in `src/os/<os>/` (see
  [src/os/README.md](../../src/os/README.md)), exposed via `XSPE_OS_DIR`, `xspe_os_dir(<out> <os>)`, and
  `XSPE_MACHINE_OS` so physical hardware boards in `src/sys/` compose with OS layers declaratively.

## Skeletons

A machine that is only planned is a **skeleton**: a README that says what the machine is, what xspe has for it
and where work can start, and a `machine.cmake` that stops a build of it and names what is missing
(`tests/sys/skeleton.cmake` checks that it does). Replace both when the machine's first area is written.
No machine of the tree is a skeleton now.

## The names

Each `machine.cmake` names its machine for the front ends (`tools/gui`: `xmb`), before anything
that can stop a build, so that a skeleton has its names too:

| Variable | What it is | Example |
|---|---|---|
| `XSPE_MACHINE_NAME` | the short name: the name only, without a model list or another name in brackets | `"Atari 2600"` |
| `XSPE_MACHINE_MAKER` | the maker, when there is one | `"Atari"` |
| `XSPE_MACHINE_KIND` | `home`, `handheld`, `arcade`, `computer`, `phone`, `program` or `chip`: the group that a front end shows it in | `home` |

The long name stays the README's first heading. A front end shows the short name in its lists, and the long
name in the details. The build does not read these variables.

`cmake/kinds.cmake` declares the kinds: their order, the words of each kind's group, and the group's icon
(`program` and `chip` are one group, "Miscellaneous"). `xmb` shows each group that has a machine as a category
of its bar. A new kind goes in that file, not in a front end. A machine of a kind that the file does not declare
is in the last group, and `xmb` says so.

## Work that several machines share

What more than one machine waits on, so it is worth doing once, and what is there of it:

- **ARM models of `src/isa/arm/a32`:** ARMv3 (`arm7di`: `threedo`, `dreamcast` AICA), ARMv4T (`arm7tdmi`: `gba`, `nds`
  ARM7), ARMv5TE (`arm946e`: `nds`/`ctr` ARM9), ARMv5TEJ (`arm926ej`: `wii` Starlet, `wiiu` Starbuck, `zeebo`)
  and ARMv6K (`arm11`: `ctr`) are there; ARM920T (`ngage`, which runs `arm7tdmi`) and ARM1136EJ-S (`zeebo`, which runs `arm11`) remain to come.
- **The 32-bit PowerPC 750 of `src/isa/ppc`** (paired singles and OEA) has `gekko` (`src/sys/gc`), `broadway`
  (`wii`, 8 IBAT/8 DBAT) and `espresso` (`wiiu`, tri-core, HID5/PIR); `src/sys/gc`'s devices are the `wii` base.
- **The x86's system level** (real mode, segments, paging, interrupts): FM Towns Marty, Q35, the Xbox's LLE
  (`src/sys/xbox` is mle).
- **New ISAs** ([processors.md](processors.md) lists every processor and its public source): the
  Jaguar's RISC is not described yet; V810 (`src/isa/v810`), Z80 (`src/isa/z80`) and Allegrex with its VFPU (`src/isa/mips`) are in xspe,
  and HuC6280 is a model of `src/isa/m6502`, not a new ISA.
- **OS HLE:** BREW (Zeebo), Symbian (N-Gage), bionic (Android), the 3DS's Horizon, IOS and Cafe OS,
  the Xbox 360's kernel (the Xbox's is in `src/sys/xbox/kernel`); the Vita's NID machinery (`src/sys/vita/hle`) is the pattern for the PSP.
- **Phone GPUs by SoC** (`android`, `ios`): on Android, a Snapdragon has an Adreno (`src/isa/adreno`: the S20+'s
  Snapdragon 865 an Adreno 650, the 8 Elite an Adreno 830). An Exynos up to the 990 (the international
  S20+) has an Arm Mali (the 990 a Mali-G77, Valhall, not yet a model of `src/isa/mali`); the Exynos 2200
  and later have a Samsung Xclipse, which is AMD RDNA with a gfx11 shader core behind Samsung's sgpu
  driver, amdgpu's interface (`src/isa/rdna`, models `xclipse920` for the 2200, `xclipse940` for the
  2400, `xclipse950` for the 2500; README.md "Samsung Xclipse"). The mid-range Exynos 1480 and later
  have smaller Xclipses (530, 540, 550), not modelled.
