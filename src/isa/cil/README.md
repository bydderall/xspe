<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# .NET CIL (`ISA.CIL`) — Guest and Host ISA

Single-source description of the **.NET Common Intermediate Language (CIL, ECMA-335 Partition III)** as both a guest ISA (`src/isa/cil/`) and a single-ISA stack host layer (`src/isel/cil.lisp`, package `:isel`).

## Models

- `ecma335` (`src/isa/cil/model/ecma335.lisp`): ECMA-335 6th Edition baseline
- `net8` (`src/isa/cil/model/net8.lisp`): .NET 8 CLR profile (default `XSPE_CIL_MODELS`)
- `net8w32` (`src/isa/cil/model/net8w32.lisp`): the same in a 32-bit process

`:ptr-bytes` of a model is the width of `native int`, of a managed pointer and of a stored reference (I.12.1.1). The
records, the heap and the library are laid out with it, so all models of a build have one width (`cil-ptr-bytes`).

## Files

| File | Role |
|---|---|
| `files.cmake` | Multi-model CMake setup (`xspe_isa_models(cil ... net8)`) |
| `package.lisp` | `:isa.cil` package exports |
| `model.lisp`, `model/*.lisp` | `define-model-family cil`, `defcilmodel` (`:width 48 :endian :little :state cil`) |
| `optab.lisp` | The 219 instructions of Partition III: 1-byte and `0xFE`-prefixed 2-byte opcodes with operands and stack effects |
| `state.lisp` | 64-bit evaluation stack/local/arg slot file (`65536` slots, `:role :gpr`), `ap`/`lp`/`sp`/`fp`, little-endian memory, exceptions |
| `hooks.lisp` | The `notinline` functions that the loader (`src/os/win32/cil`) and the class library (`src/os/clr`) define again: token resolution, native and internal calls, strings, allocation, casts, virtual calls, class constructors, unhandled exceptions |
| `defcil.lisp` | `defcil` / `defcil-n` macros generating per-model `definsn` rows from `optab.lisp` |
| `slots.lisp` | Kinds of slots, values of a type in memory, locals with an address, `cil-pick` (III.1.5 tables 2 to 7) |
| `frame.lisp` | Frames, `ret`, exceptions: first pass, unwinding, filters, `leave`, `rethrow` |
| `value.lisp` | Bodies of the instructions with a type or field token: fields, elements, boxes, casts, tokens, typed references, `localloc` |
| `call.lisp` | `call`, `callvirt`, `constrained.`, `calli`, `tail.`, `jmp`, `newobj`, `ldftn`; `cil-enter`, `cil-invoke` |
| `stack.lisp` | Constants (`ldc.i4*`, `ldc.i8`, `ldc.r4`, `ldc.r8`, `ldnull`), locals/args (`ldarg*`, `starg*`, `ldloc*`, `stloc*`), `dup`, `pop`, `nop`, `break` |
| `arith.lisp` | Arithmetic on int32, int64 and F values, `.ovf`/`.ovf.un`, bitwise, shifts, conversions, `ckfinite`, comparisons and the conditions that the branches share |
| `flow.lisp` | `.s` and 32-bit branches relative to next instruction, `switch`, calls, exceptions, prefixes |
| `object.lisp` | Typed `ldind.*`, `stind.*`, `ldelem.*`, `stelem.*`, `cpblk`, `initblk`; the token instructions, as calls of `value.lisp` |
| `exec.lisp` | `cil-prepare`, `cil-finish` and the executors of the typed meanings; 48-bit little-endian fetch, variable instruction length, per-model decoder/executor/`cil-step`/`cil-run` |
| `simd.lisp` | Methods of the vector types by name, as operations on lanes |
| `rec.lisp` | The decoder that the generic recompiler reads (`defcontrol` `:decoded`) |
| `asm.lisp` | Lisp-form CIL assembler with label resolution and `cil-seed-method` helper |
| `src/isel/cil.lisp` | Host ISA stack tiles (`cil-tiles`, `cil-moves`, `cil-host`, `cil-guest-result`) normalized from `DEFCIL` semantics |

## Gaps & Choices

- Every evaluation stack slot is `64` bits (`u64`) so `int32`, `int64`, `native int`, `float32`, `float64`, and references each occupy 1 slot as ECMA-335 specifies.
- Branch offsets (`ShortInlineBrTarget`, `InlineBrTarget`, `switch`) count from the next instruction (`:rel-base :npc`).
- Methods, types and fields are records in low guest memory (`+mth-*+`, `+typ-*+`, `+fld-*+`, `+ehc-*+` in `state.lisp`), written by the loader. `cil-resolve-token` turns a metadata token into a record's address; its default takes the token as the address itself, which the tests use.
- `+mth-locals-sig+` is not the signature's blob but a table of 32-bit type records, one a slot: the locals, the arguments (the receiver first), the result. An entry of 0, or no table, leaves a slot with what the program puts in it. `cil-slot-type` reads it and may be defined again.
- `arglist` and managed `vararg` calls, static virtual calls of an interface (`constrained.` before `call` or `ldftn`), `constrained.` on a `Nullable` whose method is inherited, `jmp` out of the frame that the machine or `cil-invoke` made, and a string or array constructor that is no internal call raise `:refused`.
- `tail.` ends the current frame where the standard lets it; where the frame has `localloc` memory, a lock or more on its stack, the call is a plain one (III.2.4).
- `no.` and `unaligned.` have no effect: every check is made and every access may be at any address.
- A conversion of an F value to an integer that cannot hold it is unspecified (III.3.27); here it is the nearest int64 (int32 for the types up to 32 signed bits), cut to the type.
- `localloc` takes its memory from `cil-lmem` to `cil-lend`, which whoever makes the thread sets; without it the instruction is refused.

## Values

A slot has 64 bits. What it holds is its kind (`cil-kinds`, `+k-*+`), which is the type that a verifier computes for it (III.1.8); the step reads the operands' kinds to choose an instruction's meaning and writes the result's. No `defcil` body names a kind, so the bodies stay the tiles of `src/isel/cil.lisp`.

| Value | Slot |
|---|---|
| int32, smaller integers, native int of a 32-bit model | sign-extended |
| int64, native int | its 64 bits |
| float32, float64 | its bits; an operation on both is done in float64 |
| reference, managed pointer | the address, zero-extended |
| struct (no primitive, no enumeration), of any size | a reference to a box that no other slot shares: type record at 0, data at 8 |
| local or argument whose address was taken, of another type than a struct | `+k-home+`: a reference to a vector of one element, which then is the local |

A store, `dup` and a load of a struct copy the box; `ldloca` and `ldarga` give the address of its data. Objects never move. A local whose type is known (`cil-slot-type`) has `+k-declared+`, and a store converts to it.

Roots of a collector: the slots below `cil-sp` (references, interior pointers and boxes; the words of a frame's link are small numbers) and `cil-exo`.

## Frames and exceptions

Slots from low to high: arguments, locals, link (`+frame-link-words+`), one slot for each exception clause, evaluation stack. Other areas make frames with `cil-enter` and `cil-invoke` only.

- `cil-dispatch` runs when an instruction raised. A trap becomes a managed exception by `cil-throw-kind`; where that has none, the trap stays in `cil-exc` and the machine stops. `:unresolved` and `:refused` always stop it.
- The first pass asks the clauses outwards, filters included; the second runs finally and fault handlers and enters the catch handler (I.12.4.2.5). Filters, finally and fault handlers run in frames above the stack.
- The first pass ends at a `cil-invoke`, which returns 0 with the exception pending (`+exc-thrown+`, the object in `cil-exo`); the instruction that led there then goes on with it. A filter outside native code thus runs after the finally handlers inside it.
- Without a handler `cil-unhandled` is called before anything unwinds.

State is one `cil` struct for each thread; nothing else is written but memory and the decode table of `rec.lisp`.

## Vector types

`simd.lisp` maps methods of `System.Numerics` and `System.Runtime.Intrinsics` by name onto core's operations on lanes: `(cil-vector-code namespace type method)` at compile time, `(cil-vector-run cpu op elem to a b c bytes)` at run time. The classes of one processor have no rows: their `IsSupported` is false.

## Recompiler

`defcontrol` declares the decoder (`:decoded`, `rec.lisp`), `defexceptions` the traps and `defregs` the slot file, so `define-rec-auto-guest` needs no file for `cil` in `src/rec`. Blocks hold only what the step adds nothing to (`nop`, `pop`, `br`, `brtrue`, `brfalse`). The rest needs these generic mechanisms:

- A translation-time value of a register that indexes another: `sp` at each instruction follows from the stack effects, so `slot[sp - 1]` is one known slot of the frame, and can live in a host register within a block.
- Typed meanings chosen when a block is made: the kinds of the operands are known there as `sp` is, and pick `cil-i4`, `cil-r4`, `cil-r8` or the model's own set (as `:sets` of `defcontrol` picks a set by a mode).
- The kinds written back where a block ends, from what the translation knows.
