<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/win32/cil: managed code in a Windows process

A `.NET` program or DLL runs in the same NT process as native code: the loader, the virtual DLLs, the threads and the
memory are `src/os/win32`'s, the bytecode is run by `src/isa/cil`, the class library is `src/os/clr`. Nothing of Mono
or of Microsoft's runtime takes part. This area makes what the CIL guest runs (type, method and field records) from an
image's metadata (`src/lib/cli.lisp`, [ECMA-335] Partition II), and carries calls between managed and native code.

Written against the other areas' sources; **not built or run yet**.

| File | What it holds |
| --- | --- |
| `word.lisp` | names taken of `ISA.CIL`, the area's memory, `mc-refuse` |
| `module.lisp` | `cil-image-load` (the loader's call for each file), module records, assemblies by name |
| `type.lisp` | signatures to type records, generic instances, field layout |
| `member.lisp` | methods, virtual tables, interface tables, tokens, custom attributes; a method is prepared at its first use |
| `native.lisp` | P/Invoke and unmanaged `calli`: how each type crosses, where the convention puts it |
| `reverse.lisp` | native code calls managed code: delegates, `UnmanagedCallersOnly`, VTable fixups |
| `com.lisp` | COM both ways by virtual table slot: `System.__ComObject` in, a block for an object's interface out |
| `host.lisp` | what `mscoree.dll`'s COM interfaces, `hostfxr.dll` and `coreclr.dll` do |
| `start.lisp` | `_CorExeMain`, `_CorDllMain`, the class library's hooks into the process |

## How a program starts

`load-image` (`nt/process.lisp`) calls `cil-image-load`. An IL-only PE32 image gets 64-bit headers on a 64-bit target.
An image with a COM descriptor gets a module record, and its entry becomes the virtual `mscoree.dll`'s `_CorExeMain` or
`_CorDllMain`, so `LoadLibrary` of a managed DLL runs its module initializer. The process then starts as any does.

## Conventions

A call is placed from the facts of the target's convention in `src/core/abi.lisp`: by position (Microsoft x64) or all on
the stack (IA-32 stdcall and cdecl). Another shape (ARM64) is refused by name at the first call.

## What is refused or missing

A refusal says `cil: refused:` and why, and ends the run or gives the host's error; no wrong result is given silently.

- One managed thread a process: `Thread.Start`, and an entry from another NT thread, are refused.
- The managed program runs inside one virtual DLL call, so the machine's run loop (events, save states) waits for it.
- An exception does not cross native frames: it ends the process with E0434352h; a COM method returns its HRESULT. An NT
  exception in native code is not turned into a managed one.
- Marshalling: `PreserveSig=false` P/Invoke, `StringBuilder`, `SafeHandle`, `VARIANT`, `SAFEARRAY`, varargs, generic
  delegates, thiscall and fastcall, IA-32 floating-point results. ANSI is Latin-1. A string that native code returns is
  not freed.
- COM: interfaces by `IDispatch` only, WinRT, and `new` of a `ComImport` class. A pointer got twice is two objects.
- 512 thunks for native code (`+mc-thunks+`), none given back. Fixups that call the most derived method.
- Assemblies of more than one file. `coreclr_initialize`'s properties are not read: an assembly is found as a DLL is.
- Hosting: delegate types other than 5, 6 and 7 of `hostfxr_get_runtime_delegate`; runtime properties; the slots of the
  hosting interfaces that `host.lisp` does not name.

## Sources

[ECMA-335] Partition II; [PECOFF]; [MSX64ABI]; [WINESRC] `include/mscoree.idl`, `include/metahost.idl`, `dlls/ntdll/loader.c`;
[DOTNET-HOST] for `hostfxr`, `coreclr` and `CorHdr.h` (`docs/refs.md`). Facts only.
