<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/os/clr: the managed runtime and the base class library

What a `.NET` program finds under its bytecode: objects and their heap, types, calls, exceptions, threads, and the
types of `mscorlib`, `System.Runtime`, `System.Private.CoreLib` and the facades. The bytecode is run by
[`src/isa/cil`](../../isa/cil/README.md); this layer (package `OS.CLR`) defines the hooks that it asks of a class
library. Written from [ECMA-335] and the .NET API reference; nothing of Mono, CoreCLR or Microsoft's libraries is in it.

**Not built or run yet**: the files read, and every declaration expands into the library's image.

## Scope

- **Guest ISA:** `cil`, any of its models, 32-bit and 64-bit pointers (`cil-ptr-bytes`).
- **System:** none. What the library needs of one goes through the functions of `hooks.lisp`, each refused until a
  system defines it again. Windows does in `src/os/win32/cil`.
- **Composition:** a machine with the guest `cil` names `os/clr` in its `XSPE_MACHINE_HLE_AREAS`, before the area that
  defines the hooks. There is no `machine.cmake`.

| File | What it holds |
| --- | --- |
| `word.lisp`, `decl.lisp` | guest memory words; `defclr-type`, `defclr-enum`, `defclr-delegate`, `defclr-method` and the words of a body |
| `image.lisp` | the declarations as one image of records, made when the kit is built, relocated by `clr-start` |
| `hooks.lisp` | what a system defines |
| `heap.lisp` | allocation, the collector, handles, finalizers |
| `types.lisp` | names, layout, generic instances, arrays, signatures |
| `object.lisp` | values, casts, virtual and interface calls, class constructors, exceptions thrown by the runtime |
| `runtime.lisp` | interned strings, `Type` objects, stack traces, delegates, locks, thread statics |
| `text.lisp`, `num.lisp`, `mathbind.lisp` | UTF-8 and UTF-16, numbers as text, ISO C's functions of `src/lib/libc` |
| `lib/types.lisp` | every type: base, interfaces, fields |
| `lib/*.lisp` | the methods, by area; `lib/library.lisp` is the last file and makes the image |

## One declaration, every assembly

`clr-type-named` finds a type by namespace and name alone. An assembly reference to any library name gives the same
record, so `System.Runtime`'s `String` is `mscorlib`'s. To add a type: a `defclr-type` in `lib/types.lisp`, its methods
with `defclr-method` in a file before `lib/library.lisp`. The image's build stops with an error when a type has no
method for one of its interfaces.

```lisp
(defclr-method "System.String" "Contains" ((value :string)) :bool () ...)
```

## Conventions

- **Records** are `src/isa/cil/state.lisp`'s. The name of a method or a field is the word before its record. The module
  of the library's records is `FFFFFFFFh`. A nested type is named `Outer+Inner`.
- **Signatures** are ECMA-335 II.23.2.1 without the length; a type is `ELEMENT_TYPE_INTERNAL` (21h) and the address of
  its record. An instance is `15 21 record n argument...`.
- **References** are 32-bit addresses in low memory. An object is its type's record, a word with the length of an array
  or a String, and the data at offset 8. A String has UTF-16 units and a 0.
- **A struct** on the evaluation stack is a reference to a private boxed copy. An argument of a body that is a struct is
  that box, `this` of a value type the address of the data. A struct's result is a new box.
- **A body** is run by `cil-internal-call` with its arguments on the stack, which stay there, and so are roots, until it
  ends. What it makes is pinned until then (`with-pins` for a step of a loop). `(chk form)` leaves the body when `form`
  left an exception pending, `(throw-new kind "text")` leaves with a new one.
- **Managed code is called** through `invoke-mth` only, which is `cil-invoke`.

## The heap

Mark and sweep (McCarthy 1960), nothing moves, so a pinned object or a `Span` costs nothing. Objects are traced
exactly, by each type's reference map. The roots are the evaluation stack of each thread with the exception on its way
(`cil-exo`), static fields, thread statics, handles, interned strings, `Type` objects and what bodies have pinned. The
slots of another thread are read as possible addresses (Boehm and Weiser 1988). Finalizers run once (Hayes 1992). The
citations with their links are at the head of `heap.lisp`. There is one generation; a collection runs when memory is
short and in `GC.Collect`.

## What a system defines

All are `notinline` in `OS.CLR`; the contract of each is its docstring in `hooks.lisp`.

| Function | For |
| --- | --- |
| `clr-module-type`, `clr-module-method-instance`, `clr-module-method-ready` | the loader's side: a type token of a module, an instance of a generic virtual method, a method's types for reflection |
| `clr-os-write`, `clr-os-read` | the console |
| `clr-os-utc-ticks`, `clr-os-tick-usec` | the two clocks |
| `clr-os-exit`, `clr-os-arg`, `clr-os-env` | the process |
| `clr-os-file-open`, `-size`, `-read`, `-write`, `-close` | files |
| `clr-os-self`, `clr-os-thread-start`, `clr-os-thread-ended-p`, `clr-os-pause` | threads |
| `clr-os-slots`, `clr-os-slot`, `clr-os-stop-world`, `clr-os-resume-world` | the collector's view of the other threads |
| `clr-os-native-thunk` | native code that calls a delegate |
| `clr-os-native-delegate` | a call of a native function by a delegate that `Marshal.GetDelegateForFunctionPointer` made |

- **Start:** `(clr-start cpu at end)` before the first managed instruction, `(clr-exit-finalizers cpu)` after the last.
- **A managed thread** has a `cil` state of its own. Who makes it sets `cil-lmem` and `cil-lend`, or `localloc` is
  refused, and calls `(clr-os-thread-main cpu thread-object)`. That gives 0 when an exception left the thread's method.
- **One thread at a time** is in the library: a system switches threads between two instructions of managed code or in
  `clr-os-pause`, never inside a body. `Interlocked`, `Monitor` and the collector rest on it. A system that runs guest
  threads in parallel (`src/core/sched`, host mode) holds its lock around `cil-internal-call`, and
  `clr-os-stop-world` and `clr-os-resume-world` are `sched-stop-world` and `sched-resume-world`.
- `clr-os-slots` counts the slots below a thread's `cil-sp` and one more, its `cil-exo`.

## What is there

- `Object`, `ValueType`, `Enum`, the primitives, `String`, `Nullable`, `Array` (also of more dimensions), delegates,
  `Action` and `Func` of up to 8 arguments, the exceptions, `Type`, `Attribute`.
- `StringBuilder`, interpolated strings, composite formats, standard and custom numeric formats, parsing, `Encoding`
  (UTF-8, UTF-16, ASCII), `Convert`, `BitConverter`, `CultureInfo` (the invariant one).
- `List`, `Dictionary`, `HashSet`, `Stack`, `Queue`, comparers, and the collection interfaces.
- `Math`, `MathF`, `BitOperations`, `Random`, `TimeSpan`, `DateTime`, `Stopwatch`.
- `Console`, `TextWriter`, `StringWriter`, `File` (whole files), `Path`, `Environment`, `Debug`.
- `Thread`, `Monitor`, `Interlocked`, `Volatile`, `ThreadPool.QueueUserWorkItem`, events, cancellation, `Task`,
  `Task<T>`, `TaskCompletionSource`, and the builders and awaiters that a compiler makes of `async` and `await`.
- Members by reflection, `Invoke`, `Activator`, `RuntimeHelpers`.
- `Span`, `ReadOnlySpan`, `Index`, `Range`, `MemoryMarshal`, `Unsafe`, `Marshal`, `GCHandle`, `GC`, `WeakReference`.
- `Vector64` to `Vector512`, `Numerics.Vector`, `Vector2` to `Vector4`: lane arithmetic, comparisons, loads and stores.

## Gaps

A method or a type that is not declared is not found by the loader, which says its name.

- **Missing:** `Decimal`, `Guid`, `DateTimeOffset`, `DateTime.Parse`, LINQ, `Regex`, `Stream` and its kin, `SortedList`,
  `LinkedList`, the concurrent and immutable collections, `Lazy`, `Tuple` and `ValueTuple`, `Memory`, `Mutex`,
  `Semaphore`, `SemaphoreSlim`, `Timer`, `ThreadLocal`, `AsyncLocal`, `ValueTask`, `IAsyncEnumerable`, `Assembly`,
  `PropertyInfo`, `ParameterInfo`, custom attributes by reflection, `Reflection.Emit`, expression trees.
- **Async methods run to their end in the call that starts them**; an `await` waits there. A program that completes
  the awaited task only after that call gets a `SynchronizationLockException` where it would hang. Only tasks are
  awaited.
- **`Task.Run`** uses a thread for each task; with a system that starts no thread, the task runs at once in the caller.
  A cancellation has no callbacks.
- **Culture:** the invariant one for every name. Comparison is ordinal, also where a culture is asked for. Upper and
  lower case are known for ASCII, Latin-1, Greek and Cyrillic.
- **Time zone:** none, local time is UTC.
- **Numbers:** a custom format with an exponent is refused. `Random` with a seed gives other numbers than `.NET`.
- **Enumerations:** `[Flags]` is not in a record; the names of a sum of values are given where they add up to it.
- **Reflection** finds members of any accessibility, whatever `BindingFlags` say. `MakeGenericType` only takes the
  library's types.
- **Vectors:** no shuffles, conversions between widths, minimum or maximum. `IsHardwareAccelerated` is false, and so is
  `IsSupported` of the `X86` and `Arm` classes.
- **Addresses:** a managed pointer above 4 GiB is refused with `PlatformNotSupportedException`.
- **Text of native code** (`PtrToStringAnsi`) is read as UTF-8.
- **Limits:** 16384 interned strings, 8192 `Type` objects, 8192 handles, 1024 locks, 2048 blocks of thread statics, 256
  threads, 16384 objects with a finalizer. A full table throws `OutOfMemoryException`.

## Tests

`tests/os/clr` starts the library in the evaluator, with no system, and calls its methods by name.

## Sources

[ECMA-335] Partitions I, II and III; the .NET API reference (<https://learn.microsoft.com/dotnet/api>) for names,
signatures and messages; the papers cited where they are used.
