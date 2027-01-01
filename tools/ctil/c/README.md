# ctil's C beside the bootstrap

<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

btil ([tools/btil](../../btil/README.md)) is the reader, the evaluator, the printer and a plain lowering.
ctil is the same objects with the files of this folder, the engines and `../src`. All of this C is
transitional: each file goes when Lisp in the static subset does its work with the same output.

## The passes

`lower.c` calls the functions of `tools/btil/src/pass.h`. btil links `none.c`, where they do nothing. ctil
links these files. `passes.c` gives each form to the pass that takes it. `passes.h` has what the passes share.

| File | Pass |
|---|---|
| `passes.c` | Which pass takes a form or a body |
| `arrays.c` | Arrays that other threads read: memo arrays, the GPU's epochs, atomic elements |
| `facts.c` | The facts of a body for the plan of a loop, and a function's section |
| `floats.c` | The IEEE primitives' C lowering (`%IEEE-DIR` rewrite is in `passfloat.lisp`) |
| `forms.c` | `FLET` and `LABELS`, multiple values, arrays of a block |
| `hostcalls.c` | `DEFOS-CALL`, `DEFHOST-ABI`, `DEFINE-HOST-VAR` |
| `hostprims.c` | The primitives of the Lisp host layers |
| `indep.c` | The plans of independent loops: workers, lanes, the GPU |
| `kern.c` | A loop's body as a GPU kernel |
| `kit.c` | A kit as C files: parts, thread-local and host globals, large zeroed globals |
| `locks.c` | `WEAK-SECTION` lowering hook and `core_value` (weak wait hoisting, `weak_walk` and `:never` checks are in `passwait.lisp` and `passlock.lisp`) |
| `loops.c` | The primitives that the loop rewritings leave: a big-endian load or store, a copy |
| `passhost.c` | The other side of `../src/passheap.lisp`: the reader's objects for the passes in Lisp |
| `paged.c` | Per-page call tables and `%PAGED-SCOPE` C lowering (the rewrite and exit walk are in `passpaged.lisp`) |
| `seqviews.c` | `%SEQ-TRAP`, `%SEQ-NO-ALIAS`, `%SEQ-BOUNDS` C lowering (sequence view fusion is in `passseq.lisp`) |
| `text.c` | Console text primitive C lowering (`%TEXT-*`; output run rewriting is in `passtext.lisp`) |

These passes are Lisp, in the engine `passcore` (`../src/passcore.lisp`):

| File | Pass |
|---|---|
| `passheap.lisp` | What the passes share: btil's objects through `DEFHOST`, names, lists |
| `passpure.lisp` | Which forms have no effect, through the functions they call |
| `passloop.lisp` | Byte gathers, scatters and copies, fission, widening, unswitching |
| `passvmap.lisp` | Lane maps that share their operands |
| `passpromo.lisp` | Loop-invariant array elements kept in variables |
| `passpaged.lisp` | `DEFINE-PAGED` loop scopes and non-local exit analysis |
| `passfloat.lisp` | Directed-rounding and `FFLAGS` `%IEEE-DIR` form rewriting |
| `passwait.lisp` | Weak `WAIT-FOR` start hoisting |
| `passseq.lisp` | Sequence views (`REVERSE`, `SUBSEQ`, `MAP`, `REMOVE-IF*`) and fused consumers (`MAP-INTO`, `REDUCE`, `COUNT-IF*`, `SOME`, `EVERY`, `FIND-IF*`, `POSITION-IF*`, `NREVERSE`, `SCAN-INTO`) |
| `passrecog.lisp` | Independent loops recognised from the code |
| `passtext.lisp` | Console text output run rewriting (`FORMAT`, `WRITE-STRING`, text hosts) |
| `passlock.lisp` | Weak-section safety checks and held-lock `:never` analysis |

A ctil without engines has none of them: its loops and lane maps are lowered as they are written, and no
form counts as free of effects there.

A pass that Lisp takes over must be in an engine that btil lowers: `ctil2` lowers the engines of the next stage
with it, so that stage 3 is the fixed point.

## The rest

- `lower_cbc.c`, `bc.inc`: the back end that writes the bitcode of `src/isa/cbc`.
- `main.c`, `mux.c`, `worker.c`, `pool.c`: the command line, the shared prefix, the workers, the pool.
- `runcache.c`, `digest.c`, `pack.c`: the caches.
- `engine.c`, `engine.h`, `engines0.c`: the engines, and a ctil with none (the first of `tools/gui`).
- `gpudisp.c`, `gpudisp.h`, `gpuback.h`, `builtin_gpu.c`: the GPU.
- `eval.c`, `natives.c`, `builtin_env.c`, `builtin_file.c`, `timing.c`, `prof.c`: what the evaluator has in ctil
  and not in btil.
