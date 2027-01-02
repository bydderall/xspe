<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/linux: Linux's system calls

Guest ISAs and packages: `OS.LINUX.X86-64`, `.I386`, `.ARM` (EABI), `.A64`, `.RV64`, `.PPC64`, `.O32` (MIPS). Each
has its own table (`svc-decl`, `svc-decl-by-name`) and its own constants.

A machine composes it with `set(XSPE_MACHINE_OS linux)` and writes
`(define-unix-dispatch name linux-<isa>)` over its guest's registers, which the convention names
(`unix-conv-fact`). It gives the files with `unix-path-open`. A kit that runs on Linux takes its header from
`tools/osgen/osnums.lisp` (`--set unix_system=linux-x86-64`).

| File | What |
|---|---|
| `gen/*.lisp` | numbers and constants, by `tools/osgen/osgen.py` [OSGEN-LINUX]: do not edit |
| `linux.lisp` | the conventions [MANSYSCALL] and the systems, with their declared differences |
| `struct.lisp` | `struct stat` and `timespec` (64-bit, little-endian) |
| `cc.lisp`, `chead.lisp`, `stdio.lisp`, `libc/errname.c` | what Linux is to a C compiler (src/os/README.md), its own headers, and GNU's `__fpending` and `program_invocation_name` |
| `uapi.lisp` | the kernel's own interfaces as data: input, HID, DMA buffers, the framebuffer, DRM and io_uring; `chead.lisp` derives `<linux/...>` and `<drm/...>` from it, and the test `xcc_uapi` compares every number and place with a system's headers |
| `libc/event.c` | `<sys/epoll.h>` and `<sys/eventfd.h>`, by `syscall()` |
| `libc/shm.c` | `shm_open()` and `shm_unlink()`: files of `/dev/shm` |

Android's own HLE (`src/os/android`) has a Linux AArch64 dispatch of its own. It does not use these tables yet.

## Licence

Linux is GPL-2.0-only. xspe takes facts of its binary interface only (numbers, names, values, layouts) and writes
them in its own form. Do not copy text, code or comments of the kernel into this folder.

## Static user programs

`-DXSPE_MACHINE=linux-arm`, `linux-arm64`, `linux-i386`, `linux-x86-64` and
`linux-riscv64` select HLE on the corresponding Virt board. The board's ordinary
name still defaults to LLE. Pass the static ELF as the image. Use
`--log 0 --unpaced --audio none` to keep the program's output separate from
the kit's diagnostics. The initial stack has argv[0], an empty environment
and an auxiliary vector. With one guest thread, both exit and exit_group
end the process.

`program.cmake` joins each Linux system's convention to its C ABI and the
Virt board's guest ISA. The system supplies the ELF machine and user VA
width. The memory backend can impose a smaller bound (39 bits for the shared
wide mapping on x86-64). `process.lisp` uses the ISA byte order and ABI word
size for segment loading and stack construction. `main.lisp` reads the
register file, stack pointer, PC and syscall registers from the ISA and ABI
declarations. The board supplies its step and trap handling.

ARM, AArch64, RV64 and i386 use the recompiler by default when the build has a guest
and host pair. Use `--interp` to step through every instruction. ARM, AArch64 and RV64
return to the machine on an exception or at the instruction limit. The
i386 decoder leaves traps and instructions outside a native block to the
machine. x86-64 programs still run in the interpreter.

The `linux_program` CTest runs the configured target. The native Linux
`linux_programs_<target>` tests each build and run one resolved target,
using the build's xcc and its backends. The freestanding probe writes to
both streams. A second program starts the xcc C library, uses malloc and
free and prints a sum read back from the allocation. Both must exit with
status 7 and match stdout and stderr exactly in both modes. On recompiled
builds the libc probe also checks that native instructions ran by default
and that the interpreter entered no blocks.

## Process memory

The loader places one static TLS module after the image, with its thread
pointer according to the ABI. The break starts on the next page. Anonymous
private mappings use a separate area of 32768 guest pages between the heap
and the stack. In a flat 32-bit guest all three end below staging. Unix
copies check ranges and page permissions. A pathname stops at its first NUL.
The auxiliary vector includes the executable name and 16 bytes from a
SplitMix64 sequence reset at program startup. `getrandom` continues that
sequence. These bytes are deterministic and unsuitable for secrets.

There is one thread. The mapping table controls syscall copies. The flat
interpreter can still access unmapped or protected pages directly. Shared
and file-backed mappings, dynamic loading, signals and additional arguments
are outside this implementation.
