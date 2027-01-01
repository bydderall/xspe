<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/win32: Windows OS/HLE layer and virtual DLLs

The Windows OS/HLE layer (`:os.win32`), following the [src/os/README.md](../README.md) contract:
the virtual shared libraries a Windows x64 program imports (`kernel32.dll`, `ntdll.dll`,
`user32.dll`, `msvcrt.dll`, ...), Windows type table, API-set map, and NT process/DLL manager
(`nt/`).

## Files

| File | What it holds |
| --- | --- |
| `package.lisp` | the `OS.WIN32` package |
| `target.lisp`, `target.cmake` | what an NT target is (`define-nt-target`), the process's structures in both widths; the build's target (`XSPE_NT_MODELS`) |
| `model/<target>.lisp` | the targets: `x64`, `x86`, `arm64`, `ia64`, `mips`, `powerpc` |
| `abi.lisp` | the calling conventions no ISA's file has (fastcall, thiscall, MIPS, PowerPC) |
| `win32.lisp` | the forms: `defwin32-dll`, a function by its convention (`defwin32-stdcall`, `-cdecl`, `-thiscall`, `-fastcall`, `-stub`), data (`-extern`, `-variable`, `-equate`), `defwin32-apiset`; the tables they fill |
| `dll/<name>.lisp` | one file a DLL, and only one: its `defwin32-dll`, the forms written by hand, then its stubs |
| `types.lisp` | the Windows types the prototypes name, what each one is (tools/winspec; `defwin32-type`) |
| `dll/files.cmake` | the DLLs' files in order (tools/winspec) |
| `nt/layout.lisp` | the Windows process memory map |
| `nt/dlls.lisp` | the DLL manager: `define-win32-dispatch`, `HLE-RESOLVE`, `HLE-CALL`, the API-set map (`DLL-HASH`, `DLL-FILE-NAME`) |
| `nt/process.lisp` | PE32+ DLL loading (`LOAD-DLL`, `LOAD-DEPS-OF`, `EXPORT-FORWARD`), PEB, process parameters, TEB, start and exit |
| `cil/` | managed code (.NET) in the process ([cil/README.md](cil/README.md)) |
| `nt/dispatch.lisp` | the dispatch, made last; `THUNK-CALL` |

## The NT targets

A build has one target, `-DXSPE_NT_MODELS=x64` (the default). `model/<target>.lisp` says what its CPU decides, once:
the pointer's width, the PE machine values, magic and base relocations, where the TEB is, the calling convention of
each of `win32.lisp`'s forms, the CONTEXT's layout, a thread's first CONTEXT, the stack an exception is given, the
system call stub, the `.pdata` entry. `target.lisp` gives the code `nt-fact`, `nt-case`, `nt-at` (a TEB, PEB or
parameter block's field at the target's width) and `nt-ptr`. The process (`nt/`) and the DLLs' bodies name no register
of an ISA: they ask `src/sys/x64`'s `cpu-*` names (`cpu-sp`, `cpu-arg`, `cpu-teb`, `cpu-return-address`, ...). What an
ISA's package must be told is in `nt/seg-*.lisp` (segment registers), `nt/bus-*.lisp` (the pages' rights) and `nt/fetch.lisp` (the right to run).

A function's arguments are read where its convention has them (`nt/dlls.lisp`, from `:abi` and core's `hook-layout`),
and on IA-32 a `stdcall` function takes them off the stack. An export or body written for 64-bit programs only is not
run on a 32-bit target: `w32-fits-p` reads each body's forms and binds the ones that compute, ask `nt-at` for their
offsets, or call a function of `*w32-width-clean*`. A call of another says the name and stops the process, as does
a call whose argument bytes are not known (a `:i64` with no Windows type, a structure by value).

| Target | CPU | State |
| --- | --- | --- |
| `x64` | `src/isa/x86` | as before |
| `x86` | `src/isa/x86/ia32` | written, not run yet; 32-bit, no WoW64; the DLL bodies that fit 32 bits (files, the heap, TLS, the console, errors) |
| `arm64` | `src/isa/arm/a64` | written, not run yet; every DLL body but `setjmp`'s; loads and stores not checked against the pages' rights; no ARM64EC |
| `ia64` | none | declared; refused: no file puts `src/isa/ia64` under the process |
| `mips` | none | declared; refused: no little-endian R4000 in `src/isa/mips` |
| `powerpc` | none | declared; refused: no 32-bit little-endian model in `src/isa/ppc` |

Not sourced, so refused by name and not guessed: the system call traps of Windows NT on MIPS, PowerPC and Itanium, and
the `.pdata` entry of Windows NT on PowerPC ([PECOFF] gives Windows CE's). The test `win32_targets` checks every
declaration, `win32_hello_x86` and `win32_hello_arm64` run a program.

## The stubs and tools/winspec

`tools/winspec/winspec.py` reads a Wine tree's `dlls/<dir>/<dir>.spec` ([WINESRC]: names, ordinals,
calling conventions, argument kinds and forwards, facts only; Wine's code is not taken) and writes one file a
DLL: 651 DLLs, the 16-bit modules left out. An entry that only some CPUs' builds export gets `:arch (TARGET ...)`,
which a build of another target skips (the files here are from before that: x86-64's exports, until the next run). Each function a stub: it says its name at its first call and returns 0.

Two more DLLs, `hostfxr.dll` and `coreclr.dll`, are .NET's, unknown to Wine and written by hand; with `mscoree.dll` they
lead to managed code ([cil/README.md](cil/README.md)). Their two lines in `dll/files.cmake` are not winspec's.

The files are **patched**, never overwritten (`XSPE_REGEN=ON`, `XSPE_WINE_DIR=<a Wine checkout>`, the
target `win32_spec_gen`; the test `win32_spec_regen` in `tests/os/win32/tests.cmake` fails when a run
would change a file).

## `+buf-base+` scratch layout

`+buf-base+` (`#x14900000`, 1 MiB before `+apiset-base+`, `nt/layout.lisp`) is partitioned without overlap:

| Offset range | Owner | Purpose |
| --- | --- | --- |
| `#x00000..#x0FFFF` | `nt/process.lisp`, `nt/start.lisp`, `nt/syscall.lisp` | Executable path, module names, loader literals |
| `#x20000..#x2FFFF` | `nt/vm.lisp` | `+vm-scratch+` (64 KiB) |
| `#x40000..#x5FFFF` | `nt/file.lisp` | `+file-scratch+` |
| `#x60000..#x6FFFF` | `nt/reg.lisp` | `+reg-scratch+` |
| `#x70000..#x7FFFF` | `nt/reg.lisp` | `+nls-path+` |
| `#x80000..#x8FFFF` | `nt/sysinfo.lisp` | `+si-tmp+` (64 KiB) |
| `#x90000..#x90FFF` | `dll/ntdll.lisp` | Depth-indexed `RtlRunOnceExecuteOnce` slots (`#x90000..#x9003F`), version strings (`#x90700..#x907FF`) |
| `#x91000..#xAFFFF` | `dll/kernelbase.lisp` | Small NT structs, UTF-16 path/conversion buffers, `kb-cmda`, `kb-env-buf` (`#xA6000..#xAFFFF`, 40 KiB) |
| `#xB0000..#xB7FFF` | `dll/gdi32.lisp` | `g32-scratch` (32 KiB) |
| `#xB8000..#xBFFFF` | `dll/kernelbase.lisp` | `kb-curdir-buf`, `kb-find-buf`, `FindFirstFile` scratch |
| `#xC0000..#xC1FFF` | `dll/version.lisp`, `dll/dbghelp.lisp` | Version info (`#xC0000`) and minidump scratch (`#xC1000`) |
| `#xD0000..#xDFFFF` | `dll/user32.lisp` | `u32-scratch` (64 KiB, including depth-indexed `CREATESTRUCT` at `+#x8000`) |
| `#xE0000..#xEFFFF` | `dll/ntdll.lisp` | Depth-indexed exception dispatch frames (`#x800` bytes each, 8 levels) |

## Composition

The Windows x64 machine ([src/sys/win32](../../sys/win32/README.md)) composes `src/sys/x64`
(`XSPE_MACHINE_BASE`) with `os/win32` and `os/win32/nt` (`XSPE_MACHINE_AREAS` /
`XSPE_MACHINE_HLE_AREAS`).
