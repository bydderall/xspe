# The decompiler's tool

`xdec-<guest>` runs `src/core/dec` (its [README](../../src/core/dec/README.md)) over a program. Build it with
`-DXSPE_BUILD_DEC=ON`. Each guest is one file here: its ISA, its convention and the modes its programs run in
(`mips-vr4300.lisp`, the N64's).

```
xdec-mips-vr4300 SEGMENTS            each function: F address size why integer-arguments float-arguments stack result
xdec-mips-vr4300 SEGMENTS ADDRESS    one function's values, for whoever works on the lifter
```

`SEGMENTS` is a text file, a line for each segment: `FILE AT ADDRESS SIZE FLAGS NAME`, numbers hexadecimal. FILE is beside
it, FLAGS is `x` for code, `w` data, `r` constants, `z` zeros that are in no file. No program is in this repository: the
segments and all that is made of them stay with the user.
