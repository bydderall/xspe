# The decompiler

`src/core/dec/` reads a guest's machine code back as C and C++. It names no ISA, no ABI, no machine and no game.
What an instruction does is its description's (`DEFINSN`, read by `isel:guest-writes`), what a call passes its
convention's (`DEFABI`), what a class looks like in memory the object model's (`src/core/rtti.lisp`).

It is lowered to C with the rest: the static subset of `docs/lisp.md`, the tables of `table.lisp`, u32 indices, 0 for
none, a bound on every table. A function that does not fit, or that has an instruction nobody can read, is refused with
a reason (`DF-WHY`). Nothing is written in part, and nothing is guessed without a score.

## Passes

Each pass reads what the ones before it wrote in the tables of `table.lisp`, whose comments define every field.

| File | Entry | In | Out |
|---|---|---|---|
| `table.lisp` | | | the operations (`*dec-ops*`), the tables, text, the makers |
| `image.lisp` | `dec-image-add`, `dec-image-read` | a program's segments | bytes at an address, what each segment may do |
| `lift.lisp` | `define-dec-lifter` | one function's instructions | values in SSA form, blocks, `dec-link-preds` done |
| `idiom.lisp` | `dec-idioms` | values | fewer and plainer values: constants, division, compares, fields |
| `flow.lisp` | `dec-flow` | blocks | `DB-ORDER`, `-IDOM`, `-IPDOM`, `-HEAD`, `-DEPTH` |
| `types.lisp` | `dec-types f`, `dec-types-program` | values | `DV-TYPE`, `DV-VAR`, variables (`DX-`), `DF-TYPE`, structs |
| `cxx.lisp` | `dec-cxx-program`, `dec-cxx f` | the image, RTTI | classes, methods (`DF-CLASS`, `-SLOT`), library calls |
| `names.lisp` | `dec-names f`, `dec-names-program` | all of it | `DX-NAME`, `DF-NAME`, `DM-NAME`, each with its score |
| `units.lisp` | `dec-units` | functions, calls, data uses | translation units (`DU-`, `DF-UNIT`) |
| `struct.lisp` | `dec-structure` | blocks | statements (`DS-`) -> the first one |
| `emit.lisp` | `dec-emit-func f s`, `dec-emit-unit u` | all of it | text, a character at a time to `dec-out` |

The order for one function: lift, idioms, flow, types, names, structure, emit. The program's passes run between two
walks over all the functions: the first fills the calls, the data uses and the types, the second writes the text.

## Rules

* **A rewrite has a proof.** An idiom is an identity of the core vocabulary. Its test proves it, or checks every value
  of a narrow width and samples of the wide ones.
* **Derived, not listed.** No table of magic numbers of divisors, of a compiler's sequences or of names of registers.
  A multiplier's divisor is computed from it.
* **The order of effects is kept.** A value whose operation has an effect stays in its block and its order. A load is
  written where it is used only if no store, call or opaque instruction is between.
* **A guess has a score.** A name or a boundary that no fact gives has its probability of 1000, and the text says
  which names are guesses.
* **What we do not know we say.** An instruction with no meaning here is written as a call of its name.

## Literature

* [BRAUN13] M. Braun, S. Buchwald, S. Hack, R. Leissa, C. Mallon, A. Zwinkau, "Simple and Efficient Construction of
  Static Single Assignment Form", CC 2013, https://doi.org/10.1007/978-3-642-37051-9_6: the lifter's phis.
* [COOPER01] K. Cooper, T. Harvey, K. Kennedy, "A Simple, Fast Dominance Algorithm", Rice University TR-06-33870:
  `flow.lisp`.
* [YAKDAN15] K. Yakdan, S. Eschweiler, E. Gerhards-Padilla, M. Smith, "No More Gotos: Decompilation Using
  Pattern-Independent Control-Flow Structuring and Semantics-Preserving Transformations", NDSS 2015,
  https://doi.org/10.14722/ndss.2015.23185: `struct.lisp`.
* [LEE11] J. Lee, T. Avgerinos, D. Brumley, "TIE: Principled Reverse Engineering of Types in Binary Programs", NDSS
  2011: `types.lisp`.
* [GRANLUND94] T. Granlund, P. Montgomery, "Division by Invariant Integers using Multiplication", PLDI 1994,
  https://doi.org/10.1145/178243.178249: the divisions `idiom.lisp` reads back.
* [HE18] J. He, P. Ivanov, P. Tsankov, V. Raychev, M. Vechev, "Debin: Predicting Debug Information in Stripped
  Binaries", CCS 2018, https://doi.org/10.1145/3243734.3243866: `names.lisp`.
