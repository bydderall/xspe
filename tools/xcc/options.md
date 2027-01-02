# xcc's options

Written by `xcc --help=options` from tools/xcc/src/optab.lisp and optnames.lisp: do not edit.
tools/xcc/README.md, "The options of GCC and Clang", says what the classes mean.

## What xcc makes

| Option | Class | Meaning |
|---|---|---|
| `-c`, `--compile` | done | an object of each file; no link |
| `-E`, `--preprocess` | done | the preprocessed text; no compilation |
| `-S`, `--assemble` | refused | assembly text (assembly text: xcc makes C bitcode, and writes no assembly) |
| `-o ARG`, `--output=ARG` | done | the output's file |
| `-fsyntax-only` | done | the errors and warnings of each file, and no output |
| `-x ARG`, `--language=ARG` | done | the language of the files after it: c, c++, none |
| `-save-temps`, `--save-temps` | done | with -c, each unit's preprocessed text beside its object, as NAME.i |
| `-save-temps=ARG`, `--save-temps=ARG` | done | -save-temps, in the directory of the run or of the object; done: `cwd` `obj` |
| `-###` | done | the steps, quoted, and none runs |
| `-v`, `--verbose` | done | xcc's version and target, to stderr |
| `-static`, `--static` | done | a link without shared libraries |
| `-shared`, `--shared` | refused | a shared library (a shared library: cbcaot writes a static executable only) |
| `-pie`, `--pie`, `-static-pie` | warning | an executable at any address (an executable at any address: cbcaot's executable is at the image's base) |
| `-no-pie`, `--no-pie`, `-nopie` | no effect | an executable at a fixed address |
| `-r` | refused | one relocatable object (a relocatable object of several: xcc --ar makes an archive of them) |
| `-rdynamic` | warning | the executable's names for dlsym (the names of the executable for a dynamic loader: cbcaot writes a static executable only) |
| `-symbolic` | refused | a shared library that binds its own names (a shared library: cbcaot writes a static executable only) |

## What xcc says of itself

| Option | Class | Meaning |
|---|---|---|
| `--version` | done | xcc's name |
| `--help`, `-help` | done | the options xcc acts on |
| `--help=options` | done | every option and its class, as Markdown |
| `--help=target`, `--target-help` | done | the CPU of the target, with -Q as GCC writes it |
| `-Q` | done | with --help=target, the values and not the meanings |
| `-dumpmachine` | done | the target as CPU-xspe-OS |
| `-dumpversion`, `-dumpfullversion` | done | the version of xcc's objects: xcc has no other number |
| `-dumpspecs` | refused | the spec strings (GCC's spec strings: xcc has none) |
| `-print-search-dirs`, `--print-search-dirs` | done | the directories of the library, the programs and -L |
| `-print-file-name=ARG`, `--print-file-name=ARG` | done | where the link finds a library's file; the name alone when it does not |
| `-print-prog-name=ARG`, `--print-prog-name=ARG` | done | a program of the compiler: always the name alone, for the search path to find |
| `-print-libgcc-file-name`, `--print-libgcc-file-name` | done | the name alone: xcc needs no libgcc |
| `-print-multi-directory`, `--print-multi-directory`, `-print-multi-os-directory`, `--print-multi-os-directory` | done | ".": one set of libraries |
| `-print-multi-lib`, `--print-multi-lib` | done | ".;": one set of libraries |
| `-print-multiarch`, `--print-multiarch`, `-print-sysroot`, `--print-sysroot`, `-print-sysroot-headers-suffix`, `--print-sysroot-headers-suffix` | done | an empty line: none |
| `-print-resource-dir`, `--print-resource-dir` | done | the directory of xcc's library |
| `-print-target-triple`, `--print-target-triple`, `-print-effective-triple`, `--print-effective-triple` | done | -dumpmachine |

## The preprocessor

| Option | Class | Meaning |
|---|---|---|
| `-D ARG`, `--define-macro=ARG` | done | a macro, 1 where no value is given |
| `-U ARG`, `--undefine-macro=ARG` | done | no such macro |
| `-I ARG`, `--include-directory=ARG` | done | a directory of headers |
| `-I-`, `--include-barrier` | refused | the old form of -iquote (GCC took it out for -iquote) |
| `-iquote ARG` | done | a directory of the headers in quotes |
| `-isystem ARG`, `-cxx-isystem ARG` | done | a directory of system headers, after -I's |
| `-idirafter ARG`, `--include-directory-after=ARG` | done | a directory of headers after all the others |
| `-iprefix ARG`, `--include-prefix=ARG` | done | what -iwithprefix starts with |
| `-iwithprefix ARG`, `--include-with-prefix=ARG`, `--include-with-prefix-after=ARG` | done | -idirafter, after the prefix |
| `-iwithprefixbefore ARG`, `--include-with-prefix-before=ARG` | done | -I, after the prefix |
| `-isysroot ARG`, `--sysroot=ARG` | done | a system's root: its usr/include after xcc's headers, its lib and usr/lib after -L's |
| `-include ARG`, `--include=ARG` | done | a file read before the unit |
| `-imacros ARG`, `--imacros=ARG` | done | a file whose macros alone are read before the unit |
| `-nostdinc`, `--no-standard-includes`, `-nostdlibinc`, `-nobuiltininc` | done | none of xcc's own headers |
| `-nostdinc++` | no effect | no C++ headers: a unit finds those of -I and -isystem alone |
| `-P`, `--no-line-commands` | done | with -E, the text without line markers |
| `-C`, `-CC`, `--comments`, `--comments-in-macros` | warning | with -E, the comments too (xcc's preprocessor keeps no comments) |
| `-dM` | done | with -E, the macros that stand at the end, and no text |
| `-dD`, `-dN` | done | with -E, the macros that stand at the end, then the text |
| `-dI`, `-dU` | warning | with -E, other parts of the directives (xcc writes the macros with -dM and -dD alone) |
| `-undef` | refused | no macro of the system's (xcc's own headers need the macros of the target) |
| `-A ARG`, `--assert=ARG` | refused | an assertion of the old preprocessors (#assert, which GCC itself warns of) |
| `-H`, `--trace-includes` | warning | the headers, as they are read (xcc lists the headers with -M alone) |
| `-trigraphs`, `--trigraphs` | refused | trigraphs (xcc reads no trigraphs, which C23 took out) |
| `-ftrigraphs` | refused | trigraphs (xcc reads no trigraphs, which C23 took out) |
| `-traditional`, `-traditional-cpp`, `--traditional`, `--traditional-cpp`, `-ftraditional` | refused | the preprocessor of before C89 (the preprocessor of before C89) |
| `-fmacro-prefix-map=ARG` | done | OLD=NEW: __FILE__ with another start |
| `-ffile-prefix-map=ARG` | done | -fmacro-prefix-map |
| `-Wp,ARG` | done | the preprocessor's options, a ',' between two |
| `-Xpreprocessor ARG` | done | one option of the preprocessor |

## Dependencies

| Option | Class | Meaning |
|---|---|---|
| `-M`, `--dependencies` | done | the headers of each file, as a rule of make |
| `-MM`, `--user-dependencies` | done | -M without the system's headers |
| `-MD`, `--write-dependencies` | done | -M beside the output |
| `-MMD`, `--write-user-dependencies` | done | -MM beside the output |
| `-MP` | done | a rule without a recipe for each header |
| `-MF ARG` | done | the file of the rules |
| `-MT ARG` | done | the rules' target |
| `-MQ ARG` | done | the rules' target, quoted for make |
| `-MG`, `--print-missing-file-dependencies` | refused | a missing header as one to be made (a header that is not there yet stops xcc) |
| `-MV` | warning | the rules for NMake (xcc writes the rules for make alone) |
| `-MJ ARG` | warning | an entry of a compilation database (xcc writes no compilation database) |

## The language

| Option | Class | Meaning |
|---|---|---|
| `-std=ARG`, `--std=ARG` | done | the version of C or C++ |
| `-ansi`, `--ansi` | done | -std=c89 |
| `-fgnuc-version=ARG` | done | the version of GNU C that __GNUC__ and its like say, A[.B[.C]]; 0 for none of them, which is the default of C |
| `-fgnu89-inline` | done | inline as GNU C90 has it |
| `-fpermissive` | done | implicit int and implicit declarations |
| `-ffreestanding` | done | a freestanding implementation: __STDC_HOSTED__ is 0 |
| `-fhosted` | done | not -ffreestanding |
| `-funsigned-char`, `-fno-signed-char` | done | char is unsigned |
| `-fsigned-char` | done | char is signed |
| `-fshort-enums` | done | an enumeration takes the least integer type that holds it |
| `-fpack-struct` | done | structures without padding |
| `-fpack-struct=ARG` | done | structures whose members align to N at most: 1, 2, 4, 8 or 16 |
| `-funsigned-bitfields`, `-fno-signed-bitfields` | refused | a plain bit-field is unsigned (a plain int bit-field is signed in xcc) |
| `-fsigned-bitfields`, `-fno-unsigned-bitfields` | no effect | a plain bit-field is signed |
| `-fshort-wchar` | refused | wchar_t of 2 bytes (the target's wchar_t has 4 bytes, and its library is made for them) |
| `-fshort-double` | refused | double of a float's size (double of a float's size, which GCC 7 took out) |
| `-fsingle-precision-constant`, `-cl-single-precision-constant` | refused | a constant without a suffix is a float (a constant without a suffix is a double in xcc) |
| `-fsso-struct=ARG` | refused | the byte order of the structures; no effect: `native`; any other: refused (another byte order of the structures) |
| `-fwritable-strings`, `-fvolatile`, `-fvolatile-global`, `-fvolatile-static`, `-fshared-data`, `-fpretend-float`, `-fbounds-safety`, `-fblocks`, `-fpascal-strings`, `-fapple-kext`, `-fms-compatibility-version=ARG`, `-fmsc-version=ARG` | refused | the meaning of the program (a language that xcc does not compile) |
| `-fno-char8_t` | refused | no char8_t in C++ (u8 characters are char8_t in xcc's C++) |
| `-fexec-charset=ARG` | refused | the encoding of the strings; no effect: `UTF-8` `utf-8` `UTF8` `utf8`; any other: refused (xcc's strings are UTF-8) |
| `-finput-charset=ARG`, `--input-charset=ARG` | refused | the encoding of the files; no effect: `UTF-8` `utf-8` `UTF8` `utf8` `ASCII` `ascii` `US-ASCII` `us-ascii`; any other: refused (xcc reads UTF-8) |
| `-fwide-exec-charset=ARG` | refused | the encoding of the wide strings; no effect: `UTF-32` `UTF-32LE` `utf-32` `UCS-4` `UCS-4LE` `WCHAR_T`; any other: refused (xcc's wide strings are UTF-32 (UTF-16 where wchar_t has 2 bytes)) |
| `-fopenmp`, `-fopenmp=ARG`, `-fopenacc`, `-fgnu-tm`, `-fcilkplus`, `-fsycl`, `-fobjc-arc`, `-fobjc-gc`, `--openmp` | refused | OpenMP and its like (xcc does not compile its directives or its language) |

## Warnings

| Option | Class | Meaning |
|---|---|---|
| `-w`, `--no-warnings` | done | no warning |
| `-Werror` | done | a warning is an error |
| `-Werror=ARG` | done | one warning is an error |
| `-Wfatal-errors` | no effect | one error ends the run: xcc's first always does |
| `-Wunknown-warning-option` | done | a warning for an unknown -Wno-NAME |
| `-Wpedantic`, `-pedantic`, `--pedantic`, `-pedantic-errors`, `--pedantic-errors`, `-no-pedantic` | no effect | xcc gives no warnings of extensions |

## Optimisation

| Option | Class | Meaning |
|---|---|---|
| `-O`, `--optimize`, `-O1`, `-O2`, `-O3`, `-Os`, `-Oz`, `-Og`, `-Ofast` | done | xcc's optimiser; -Ofast keeps IEEE arithmetic |
| `-O0` | done | no optimiser |
| `-OARG`, `--optimize=ARG` | done | a level above 3 is 3 |
| `-fwrapv`, `-fno-strict-overflow`, `-fwrapv-pointer` | done | signed arithmetic wraps: it always does in xcc |
| `-ftrapv` | refused | signed overflow traps (signed arithmetic wraps in xcc) |
| `-frounding-math`, `-fsignaling-nans`, `-fsignaling-math` | warning | no constant folded that the rounding mode or a signalling NaN changes (xcc folds constants as in the default environment) |
| `-ffp-model=ARG` | by value | Clang's sets of the floating options; no effect: `precise` `fast` `aggressive`; warning: `strict` (xcc folds constants as in the default environment) |
| `-ffp-exception-behavior=ARG` | by value | the exceptions of folded operations; no effect: `ignore`; warning: `maytrap` `strict` (xcc folds constants as in the default environment) |
| `-ffp-contract=ARG` | no effect | xcc never makes a fused operation of two; no effect: `off` `on` `fast` `fast-honor-pragmas` |
| `-fexcess-precision=ARG` | no effect | xcc has no excess precision; no effect: `standard` `fast` `16` `none` |
| `-fdenormal-fp-math=ARG`, `-fdenormal-fp-math-f32=ARG` | warning | subnormal numbers as 0; no effect: `ieee` `ieee,ieee`; any other: warning (xcc keeps subnormal numbers) |
| `-fstack-reuse=ARG` | no effect | whose stack slots are shared; no effect: `all` `named_vars` `none` |
| `-fvisibility=ARG` | no effect | no name of a static executable is seen; no effect: `default` `hidden` `internal` `protected` |
| `-ftls-model=ARG` | no effect | how a thread-local is reached; no effect: `global-dynamic` `local-dynamic` `initial-exec` `local-exec` |
| `-fdiagnostics-color=ARG` | no effect | xcc's messages have no colour; no effect: `auto` `always` `never` |
| `-flto=ARG`, `-flto-partition=ARG`, `-fuse-ld=ARG`, `--param=ARG`, `-foffload=ARG`, `-fopenmp-version=ARG` | no effect | how another compiler does its work |

## The code and its ABI

| Option | Class | Meaning |
|---|---|---|
| `-fexceptions`, `-fhandle-exceptions` | done | unwind tables in a native object for x86-64; C linked by xcc has no unwinder to read any |
| `-fpcc-struct-return`, `-freg-struct-return`, `-maix-struct-return`, `-msvr4-struct-return` | refused | how a structure is returned (another way to return a structure) |
| `-fcall-used-ARG`, `-fcall-saved-ARG`, `-ffixed-ARG` | refused | a register of other use (another set of registers that a call keeps) |
| `-fxl-pragma-pack`, `-fapple-pragma-pack`, `-fclang-abi-compat=ARG`, `-fvtable-thunks`, `-fvtable-thunks=ARG`, `-fsquangle`, `-fhuge-objects`, `-fname-mangling-version-ARG`, `-fexperimental-relative-c++-abi-vtables` | refused | an ABI of another compiler (another ABI) |
| `-fstrict-volatile-bitfields`, `-fms-volatile`, `-fnon-call-exceptions` | warning | the accesses of volatile objects, and traps as exceptions (xcc reads and writes volatile objects in one way, and takes no signal for an exception) |
| `-fno-strict-float-cast-overflow` | warning | casts out of range give the nearest integer (a cast out of range gives what the CPU gives) |
| `-ffp-eval-method=ARG` | by value | the precision of the operations; no effect: `source`; refused: `double` `extended` (xcc evaluates each operation in its own type) |
| `-fleading-underscore` | refused | a '_' before each name (other names in the objects) |
| `-finstrument-functions`, `-finstrument-functions-after-inlining`, `-finstrument-function-entry-bare`, `-fpatchable-function-entry=ARG`, `-fplugin=ARG`, `-fpass-plugin=ARG`, `-fropi`, `-frwpi`, `-fsplit-stack`, `-finstrument-functions-once`, `-ftrap-function=ARG`, `-ftrapv-handler=ARG`, `-fdirectives-only`, `-frewrite-includes`, `-frewrite-imports`, `-fptrauth-calls`, `-fptrauth-returns`, `-fptrauth-intrinsics`, `-fptrauth-auth-traps`, `-fptrauth-block-descriptor-pointers`, `-fptrauth-elf-got`, `-fptrauth-function-pointer-type-discrimination`, `-fptrauth-indirect-gotos`, `-fptrauth-init-fini`, `-fptrauth-init-fini-address-discrimination`, `-fptrauth-objc-class-ro`, `-fptrauth-objc-interface-sel`, `-fptrauth-objc-isa`, `-fptrauth-type-info-vtable-pointer-discrimination`, `-fptrauth-vtable-pointer-address-discrimination`, `-fptrauth-vtable-pointer-type-discrimination`, `-fptrauth-vtt-vtable-pointer-discrimination`, `-mfentry`, `-mnop-mcount`, `-mrecord-mcount` | refused | code that calls a tool's own functions, or is placed by one (code that xcc does not make) |
| `-fprefix-function-name`, `-fcheck-memory-usage`, `-fcheck-pointer-bounds`, `-fmudflap`, `-fmudflapth`, `-fmudflapir` | warning | checks of GCC's past (checks that GCC itself took out) |
| `-pg`, `-p`, `-a`, `-ax`, `--coverage`, `-coverage`, `--profile`, `-fprofile`, `-fprofile-arcs`, `-ftest-coverage`, `-fcondition-coverage`, `-fpath-coverage`, `-fcoverage-mapping`, `-fcoverage-mcdc`, `-fprofile-generate`, `-fprofile-generate=ARG`, `-fprofile-instr-generate`, `-fprofile-instr-generate=ARG`, `-fcs-profile-generate`, `-fcs-profile-generate=ARG`, `-fcreate-profile`, `-fmemory-profile`, `-fmemory-profile=ARG`, `-fxray-instrument`, `-fstack-usage`, `-fcallgraph-info`, `-fcallgraph-info=ARG` | warning | profiles and coverage (the program or the compiler writes no profile, coverage or stack data) |

## Checks and hardening

| Option | Class | Meaning |
|---|---|---|
| `-fsanitize=ARG` | done | checks of the running program: an error while any is asked for, since xcc makes none |
| `-fstack-protector`, `-fstack-protector-strong`, `-fstack-protector-all`, `-fstack-protector-explicit` | warning | a canary in the frames (xcc puts no canary in a frame) |
| `-fcf-protection` | warning | marked targets of the indirect branches (xcc marks no target of a branch) |
| `-fcf-protection=ARG` | by value | marked targets of the indirect branches; warning: `full` `branch` `return` `check`; no effect: `none` (xcc marks no target of a branch) |
| `-mbranch-protection=ARG` | warning | AArch64's marked targets and signed returns; no effect: `none`; any other: warning (xcc marks no target of a branch) |
| `-fstack-clash-protection`, `-fstack-check`, `-fstack-check=ARG`, `-mstack-arg-probe` | warning | a probe of each page of a frame (xcc probes no page of a large frame) |
| `-fstack-limit-register=ARG`, `-fstack-limit-symbol=ARG` | warning | a limit of the stack (xcc checks no limit of the stack) |
| `-fno-stack-limit` | no effect | no limit of the stack |
| `-ftrivial-auto-var-init=ARG` | by value | a value in each local variable; warning: `zero` `pattern`; no effect: `uninitialized` (xcc leaves a local variable as it finds it) |
| `-fzero-call-used-regs=ARG` | warning | cleared registers at a return; no effect: `skip`; any other: warning (xcc clears no register at a return) |
| `-fhardened`, `-fharden-compares`, `-fharden-conditional-branches`, `-fharden-control-flow-redundancy`, `-mspeculative-load-hardening`, `-mlvi-hardening`, `-mlvi-cfi`, `-mseses`, `-mretpoline`, `-mretpoline-external-thunk`, `-mtrack-speculation`, `-mmitigate-rop`, `-mshstk`, `-mcet-switch`, `-mindirect-branch-register`, `-fsanitize-coverage=ARG`, `-fvtable-verify=ARG`, `-fstrub=ARG`, `-frandomize-layout-seed=ARG`, `-frandomize-layout-seed-file=ARG` | warning | other hardening (xcc makes no such check or barrier) |
| `-mindirect-branch=ARG`, `-mfunction-return=ARG`, `-mharden-sls=ARG` | warning | barriers against speculation; no effect: `keep` `none`; any other: warning (xcc makes no such barrier) |
| `-specs=ARG`, `--specs=ARG` | warning | a file of GCC's spec strings (xcc has no specs) |

## The machine

| Option | Class | Meaning |
|---|---|---|
| `-m64` | done | x86_64-sysv |
| `-m32` | done | i386-sysv |
| `-mx32` | refused | x86-64 with pointers of 32 bits (xcc has no target of x86-64 with pointers of 32 bits) |
| `-march=ARG` | done | the CPU whose instructions may be used |
| `-mcpu=ARG` | done | -march= on x86; elsewhere the core of -mtune= |
| `-mtune=ARG` | done | the CPU whose costs count |
| `-mfpmath=ARG` | by value | the unit of the floating operations; no effect: `sse`; refused: `387` `sse,387` `sse+387` `387,sse` `387+sse` `both` (xcc's floating operations have no excess precision) |
| `-mabi=ARG` | refused | the ABI; no effect: `sysv`; any other: refused (another ABI is another target (-t)) |
| `-masm=ARG` | by value | the syntax of inline assembly; no effect: `att`; refused: `intel` (xcc reads inline assembly in AT&T's syntax) |
| `-mintel-syntax` | refused | the syntax of inline assembly (xcc reads inline assembly in AT&T's syntax) |
| `-mcmodel=ARG` | by value | how far the code and the data may be; no effect: `small` `medium` `large`; refused: `kernel` `tiny` (an address of a kernel's) |
| `-mno-red-zone` | warning | nothing below the stack pointer (cbcaot's frames may use the red zone of the ABI) |
| `-mred-zone` | no effect | the ABI's red zone |
| `-mhard-float`, `-m80387`, `-mfp-ret-in-387` | no effect | code with the floating registers |
| `-mregparm=ARG`, `-mrtd`, `-msseregparm`, `-miamcu`, `-mms-bitfields`, `-malign-double`, `-mpreferred-stack-boundary=ARG`, `-mincoming-stack-boundary=ARG`, `-mvect8-ret-in-mem`, `-m96bit-long-double`, `-mstructure-size-boundary=ARG` | refused | the ABI of the calls and of the structures (another ABI) |
| `-msoft-float`, `-mgeneral-regs-only`, `-mno-hard-float`, `-mno-80387`, `-mno-fp-ret-in-387` | refused | code without the floating registers (cbcaot's code uses the floating registers) |
| `-mpc32`, `-mpc64`, `-mdaz-ftz` | refused | the floating unit's state at the start (another state of the floating unit at the start) |
| `-municode`, `-mdll`, `-mwindows` | refused | MinGW's kinds of a program (another start of a Windows program) |

## The link

| Option | Class | Meaning |
|---|---|---|
| `-L ARG`, `--library-directory=ARG` | done | a directory of libraries |
| `-l ARG` | done | a library |
| `-nostdlib`, `--no-standard-libraries` | done | neither xcc's library nor its start |
| `-nodefaultlibs`, `-nolibc` | done | not xcc's library |
| `-nostartfiles` | done | not xcc's start |
| `-pthread` | done | _REENTRANT; the library has the threads |
| `-Wl,ARG` | done | the linker's options, a ',' between two (the table of them is below) |
| `-Xlinker ARG`, `--for-linker=ARG` | done | one option of the linker |
| `-z ARG` | done | -Wl,-z |
| `-T ARG`, `-u ARG`, `-e ARG`, `--entry=ARG`, `--force-link=ARG` | done | -Wl, of the same name |
| `-B ARG`, `--prefix=ARG` | no effect | where a compiler's programs are: --cbcaot and --libc-dir say it to xcc |
| `-dumpbase ARG`, `-dumpbase-ext ARG`, `-dumpdir ARG`, `--dumpbase ARG`, `--dumpbase-ext ARG`, `--dumpdir ARG` | no effect | the names of files that xcc does not write |
| `-s` | no effect | no symbols: the executable has none to take out |
| `-Wa,ARG`, `--for-assembler=ARG` | done | the assembler's options: there is no assembler |
| `-Xassembler ARG` | done | one option of the assembler |
| `-Xclang ARG` | done | an option of Clang's compiler, read as one of xcc's |
| `-mllvm ARG` | no effect | an option of LLVM's |
| `-framework ARG`, `-weak_framework ARG`, `-bundle_loader ARG`, `-install_name ARG`, `-compatibility_version ARG`, `-current_version ARG`, `-arch ARG`, `-exported_symbols_list ARG`, `-undefined ARG`, `-umbrella ARG`, `-seg1addr ARG`, `-image_base ARG` | refused | Apple's (an option of Apple's compiler or linker) |
| `-dynamiclib`, `-bundle`, `-flat_namespace`, `-all_load` | refused | Apple's (an option of Apple's linker) |
| `-wrapper ARG` | refused | a program around each step (xcc runs no programs of GCC's) |
| `-include-pch ARG` | refused | a precompiled header (a precompiled header of another compiler) |

## xcc's own

| Option | Class | Meaning |
|---|---|---|
| `-t ARG` | done | the target (--targets) |
| `--target=ARG`, `-target ARG`, `--target ARG` | done | the target, by Clang's triple or xcc's name |
| `--targets`, `-print-targets`, `--print-targets` | done | the names of the targets |
| `--os=ARG` | done | the system that the program is for, as src/os describes it: none, linux, macos, windows, freebsd, orbis, ... |
| `--host-cpu` | done | this machine's CPU |
| `--tree` | done | the syntax tree |
| `--bitcode` | done | the bitcode, as text |
| `--lisp` | done | the bitcode, as Lisp |
| `--frame` | done | the frames alone |
| `-k` | done | past a function that does not lower |
| `--image ARG` | done | the bitcode's image |
| `--exe ARG` | done | the image as a program of the bitcode |
| `--native` | done | the host's memory and its C library |
| `--standalone` | done | cbcaot --standalone |
| `--aot-shared` | done | cbcaot --shared |
| `--syslib` | done | the headers and functions of the target's system (src/os) beside the C standard's |
| `--no-syslib` | done | the C standard's library alone, which is the default |
| `--own-libc` | done | xcc's library beside the shared ones |
| `--tu-obj` | done | with -c, a native object |
| `--tu-image` | done | with -c, the bitcode that cbcaot --tu-obj makes the native object of, for any target |
| `--cbcaot ARG` | done | the path of cbcaot |
| `--cbcaot-a64 ARG` | done | the path of cbcaot_a64 |
| `--cbcaot-mop ARG` | done | the path of cbcaot_mop |
| `--libc-dir ARG` | done | the directory of xcc's library |
| `--base ARG` | done | the address of the image |
| `--min-base=ARG` | done | the least address of the program |

## The features of an x86 CPU

Each is done, and so is its `-mno-`: the macros of the feature, and its
instructions at the link.

`-mmmx`
`-mfxsr`
`-msse`
`-msse2`
`-msse3`
`-mssse3`
`-msse4.1`
`-msse4.2`
`-msse4`
`-msse4a`
`-mabm`
`-mpopcnt`
`-maes`
`-mpclmul`
`-msha`
`-mgfni`
`-mxsave`
`-mavx`
`-mavx2`
`-mf16c`
`-mfma`
`-mvaes`
`-mvpclmulqdq`
`-mavx512f`
`-mavx512dq`
`-mavx512cd`
`-mavx512bw`
`-mavx512vl`
`-mavx512vbmi`
`-mavx512vbmi2`
`-mavx512vnni`
`-mavx512bitalg`
`-mavx512vpopcntdq`
`-mavxvnni`
`-mavxifma`
`-mavxvnniint8`
`-mavxvnniint16`
`-mbmi`
`-mbmi2`
`-mlzcnt`
`-mmovbe`
`-madx`
`-mrdrnd`
`-mrdseed`
`-mcx16`
`-mclwb`
`-mrtm`
`-mhle`
`-mwaitpkg`
`-mrdpid`
`-mcldemote`
`-mmovdiri`
`-mserialize`
`-msahf`
`-mprfchw`
`-mmwaitx`
`-m3dnow`
`-m3dnowa`

## Debug information: all one in xcc

`-g` `-g1` `-g2` `-g3` `-ggdb` `-ggdb0` `-ggdb1` `-ggdb2` `-ggdb3` `-gdwarf` `-gdwarf-1` `-gdwarf-2` `-gdwarf-3`
`-gdwarf-4` `-gdwarf-5` `-gdwarf-6` `-gstabs` `-gstabs0` `-gstabs1` `-gstabs2` `-gstabs3` `-gstabs+` `-gcoff`
`-gcoff0` `-gcoff1` `-gcoff2` `-gcoff3` `-gxcoff` `-gxcoff+` `-gvms` `-gvms0` `-gvms1` `-gvms2` `-gvms3` `-glldb`
`-gdbx` `-gsce` `-gcodeview` `-gctf` `-gctf0` `-gctf1` `-gctf2` `-gbtf` `-gfull` `-gused` `-gmlt` `-gline-tables-only`
`-gline-directives-only` `-gtoggle`

## The linker's options (-Wl, and -Xlinker)

| Option | Class | Meaning |
|---|---|---|
| `--stack=ARG` | done | a Windows program's stack, in bytes |
| `-L ARG`, `--library-path=ARG` | done | a directory of libraries |
| `-l ARG`, `--library=ARG` | done | a library |
| `-static`, `-Bstatic`, `-dn`, `-non_shared` | done | xcc finds a static library first |
| `--as-needed`, `--no-as-needed`, `--gc-sections`, `--no-gc-sections`, `--print-gc-sections`, `--start-group`, `--end-group`, `-(`, `-)`, `--build-id`, `--no-undefined`, `--no-allow-shlib-undefined`, `--allow-shlib-undefined`, `--fatal-warnings`, `--no-fatal-warnings`, `--warn-common`, `--warn-once`, `--warn-shared-textrel`, `--warn-unresolved-symbols`, `--no-warn-mismatch`, `--no-warnings`, `--no-warn-rwx-segments`, `--warn-rwx-segments`, `--no-warn-execstack`, `--warn-execstack`, `--relax`, `--no-relax`, `--eh-frame-hdr`, `--no-eh-frame-hdr`, `--ld-generated-unwind-info`, `--no-keep-memory`, `--reduce-memory-overheads`, `--no-copy-dt-needed-entries`, `--copy-dt-needed-entries`, `--no-add-needed`, `--add-needed`, `--enable-new-dtags`, `--disable-new-dtags`, `-Bdynamic`, `-Bsymbolic`, `-Bsymbolic-functions`, `-dy`, `-call_shared`, `--strip-all`, `-s`, `--strip-debug`, `-S`, `--discard-all`, `-x`, `--discard-locals`, `-X`, `-n`, `-N`, `--nmagic`, `--omagic`, `--no-omagic`, `-g`, `-t`, `--trace`, `-v`, `--verbose`, `--stats`, `--demangle`, `--no-demangle`, `-q`, `--sort-common`, `--no-whole-archive`, `--no-gnu-unique`, `--threads`, `--no-threads`, `--no-pie`, `--no-dynamic-linker`, `--nxcompat`, `--dynamicbase`, `--high-entropy-va`, `--no-seh`, `--large-address-aware`, `--tsaware`, `--disable-auto-import`, `--enable-auto-import`, `--enable-stdcall-fixup`, `--kill-at`, `-dead_strip`, `-dead_strip_dylibs`, `-search_paths_first`, `-headerpad_max_install_names`, `-no_warn_duplicate_libraries`, `--no-rosegment`, `--no-insert-timestamp` | no effect | how the link is done, or what a static executable has no use for |
| `--build-id=ARG`, `--hash-style=ARG`, `--sort-common=ARG`, `--sort-section=ARG`, `--compress-debug-sections=ARG`, `--threads=ARG`, `--icf=ARG`, `--color-diagnostics=ARG`, `--demangle=ARG`, `--plugin-opt=ARG`, `-plugin-opt=ARG`, `--thinlto-cache-dir=ARG`, `--lto-partitions=ARG`, `-OARG` | no effect | how the link is done |
| `-soname=ARG`, `--version-script=ARG`, `--dynamic-list=ARG`, `--exclude-libs=ARG`, `--dynamic-linker=ARG`, `-rpath-link=ARG`, `--hash-style=ARG`, `--sysroot=ARG`, `--plugin=ARG`, `--out-implib=ARG`, `--hash-size=ARG`, `--version-exports-section=ARG`, `-h ARG`, `-I ARG`, `-m ARG` | no effect | what a static executable has no use for |
| `--export-dynamic`, `-export-dynamic`, `-E`, `-export_dynamic` | warning | the executable's names for dlsym (the executable has no names for a dynamic loader) |
| `-rpath=ARG`, `--enable-runtime-pseudo-reloc=ARG`, `-R ARG` | warning | where the program finds its shared libraries (the executable keeps no path of its libraries) |
| `-pie`, `--pic-executable` | warning | an executable at any address (cbcaot's executable is at the image's base) |
| `-Map=ARG`, `--dependency-file=ARG`, `--cref=ARG` | warning | a map of the link (xcc writes no map of the link) |
| `--major-os-version=ARG`, `--minor-os-version=ARG`, `--major-subsystem-version=ARG`, `--minor-subsystem-version=ARG`, `--subsystem=ARG`, `--image-base=ARG`, `--heap=ARG`, `--section-alignment=ARG`, `--file-alignment=ARG` | warning | fields of a Windows program's header (cbcaot writes this field of the header by itself) |
| `-z ARG` | done | a keyword of the linker: |
| `-z=relro`, `-z=norelro`, `-z=now`, `-z=lazy`, `-z=noexecstack`, `-z=defs`, `-z=undefs`, `-z=nodlopen`, `-z=nodelete`, `-z=origin`, `-z=text`, `-z=notext`, `-z=combreloc`, `-z=nocombreloc`, `-z=initfirst`, `-z=interpose`, `-z=nocopyreloc`, `-z=separate-code`, `-z=noseparate-code`, `-z=ibt`, `-z=shstk`, `-z=cet-report=none`, `-z=cet-report=warning`, `-z=pack-relative-relocs`, `-z=nostart-stop-gc`, `-z=start-stop-gc`, `-z=unique-symbol`, `-z=nognustack`, `-z=rodynamic`, `-z=retpolineplt` | no effect | without a use in a static executable |
| `-z=max-page-size=ARG`, `-z=common-page-size=ARG`, `-z=start-stop-visibility=ARG` | no effect | the pages of the file |
| `-z=execstack`, `-z=muldefs` | refused | a stack that runs code; names of two definitions (another program) |
| `-z=stack-size=ARG` | warning | the stack's size (the system gives the stack its size) |
| `-T ARG`, `-e ARG`, `-u ARG`, `-o ARG`, `-b ARG`, `-A ARG`, `-Ttext ARG`, `-Tdata ARG`, `-Tbss ARG`, `--script=ARG`, `--entry=ARG`, `--undefined=ARG`, `--output=ARG`, `--format=ARG`, `-Ttext=ARG`, `-Tdata=ARG`, `-Tbss=ARG` | refused | the layout and the entry of the executable (cbcaot lays the executable out by itself) |
| `--defsym=ARG`, `--wrap=ARG`, `--section-start=ARG`, `--unresolved-symbols=ARG`, `--retain-symbols-file=ARG`, `--just-symbols=ARG`, `--require-defined=ARG`, `-undefined=ARG`, `-exported_symbols_list=ARG`, `-install_name=ARG`, `-sectcreate=ARG` | refused | other names or places in the link (xcc's link has no such step) |
| `--whole-archive`, `--allow-multiple-definition`, `--emit-relocs`, `-shared`, `-r`, `-i`, `--relocatable`, `-Ur`, `--oformat=binary`, `-force_load`, `-all_load`, `-dylib`, `--dll` | refused | another kind of link (another result than a static executable of the members that it needs) |

## The assembler's options (-Wa, and -Xassembler)

| Option | Class | Meaning |
|---|---|---|
| `--noexecstack`, `--fatal-warnings`, `--no-warn`, `-W`, `--warn`, `--no-pad-sections`, `-g`, `--gdwarf-2`, `--gdwarf-3`, `--gdwarf-4`, `--gdwarf-5`, `--gstabs`, `-L`, `--keep-locals`, `-R`, `-Qy`, `-Qn`, `-s`, `-O`, `-O2`, `-mbig-obj`, `--divide`, `-v`, `-Z`, `--reduce-memory-overheads`, `-mimplicit-it=thumb`, `-mimplicit-it=always`, `--generate-missing-build-notes=yes`, `--generate-missing-build-notes=no` | no effect | how the assembler works |
| `--compress-debug-sections=[ARG]`, `-mrelax-relocations=[ARG]`, `-mtune=[ARG]`, `-march=[ARG]`, `-msse2avx[ARG]`, `-I[ARG]`, `--debug-prefix-map=[ARG]`, `--defsym=[ARG]`, `-a[ARG]`, `-mx86-used-note=[ARG]`, `-mbranches-within-32B-boundaries[ARG]` | no effect | what no assembly of xcc's reads |
| `--execstack`, `--32`, `--64`, `--x32` | warning | another object (no assembler runs) |

## Warnings that xcc gives

`-Wall`
`-Weverything`
`-Wextra`
`-Wunused`
`-Wunused-variable`
`-Wunused-parameter`
`-Wunused-function`
`-Wunused-but-set-variable`
`-Wconversion`
`-Woverflow`
`-Wreturn-type`
`-Wlocal-alignment`

## No effect: -f

`-fNote:` `-fOnly` `-fPIC` `-fPIE` `-faapcs-bitfield-load` `-faapcs-bitfield-width` `-faarch64-jump-table-hardening`
`-fabi-compat-version=` `-faccess-control` `-fada-spec-parent=` `-faddrsig` `-faggressive-function-elimination`
`-faggressive-loop-optimizations` `-falign-commons` `-falign-functions` `-falign-functions=` `-falign-jumps`
`-falign-jumps=` `-falign-labels` `-falign-labels=` `-falign-loops` `-falign-loops=` `-faligned-allocation`
`-faligned-new=` `-fall-intrinsics` `-falloc-token-max=` `-fallocation-dce` `-fallow-editor-placeholders`
`-fallow-leading-underscore` `-fallow-parameterless-variadic-functions` `-fallow-runtime-check-skip-hot-cutoff=`
`-fallow-single-precision` `-fallow-store-data-races` `-fallow-unsupported` `-falt-external-templates` `-faltivec`
`-faltivec-src-compat=` `-fanalyzer` `-fanalyzer-assume-nothrow` `-fanalyzer-call-summaries` `-fanalyzer-checker=`
`-fanalyzer-debug-text-art` `-fanalyzer-feasibility` `-fanalyzer-fine-grained` `-fanalyzer-show-duplicate-count`
`-fanalyzer-show-events-in-system-headers` `-fanalyzer-state-merge` `-fanalyzer-state-purge`
`-fanalyzer-suppress-followups` `-fanalyzer-transitivity` `-fanalyzer-undo-inlining` `-fanalyzer-verbose-edges`
`-fanalyzer-verbose-state-changes` `-fanalyzer-verbosity=` `-fandroid-pad-segment` `-fansi-escape-codes` `-fapinotes`
`-fapinotes-modules` `-fapinotes-swift-version=` `-fapple-link-rtlib` `-fapplication-extension` `-fapprox-func`
`-fargument-alias` `-fargument-noalias` `-fargument-noalias-anything` `-fargument-noalias-global`
`-fasan-shadow-offset=` `-fasm` `-fasm-blocks` `-fassociative-math` `-fassume-nothrow-exception-dtor`
`-fassume-sane-operator-new` `-fassume-sane-operators-new-delete` `-fassume-unique-vtables` `-fassumptions`
`-fasync-exceptions` `-fasynchronous-unwind-tables` `-fatomic-fine-grained-memory` `-fatomic-ignore-denormal-mode`
`-fatomic-remote-memory` `-fauto-import` `-fauto-inc-dec` `-fauto-profile` `-fauto-profile-accurate`
`-fauto-profile-inlining` `-fauto-profile=` `-fautolink` `-fautomatic` `-fbacktrace` `-fbasic-block-address-map`
`-fbasic-block-sections=` `-fbinutils-version=` `-fbit-tests` `-fblas-matmul-limit=` `-fbootclasspath=`
`-fborland-extensions` `-fbounds-check` `-fbpf-no-enum-reloc` `-fbracket-depth=` `-fbranch-count-reg`
`-fbranch-probabilities` `-fbranch-target-load-optimize` `-fbranch-target-load-optimize2` `-fbtr-bb-exclusive`
`-fbuild-session-file=` `-fbuild-session-timestamp=` `-fbuilding-libgcc` `-fbuilding-libgfortran`
`-fbuilding-libphobos-tests` `-fbuiltin` `-fbuiltin-` `-fc++-abi=` `-fc++-static-destructors`
`-fc++-static-destructors=` `-fcaller-saves` `-fcanon-prefix-map` `-fcanonical-system-headers` `-fcaret-diagnostics`
`-fcaret-diagnostics-max-lines=` `-fcf-runtime-abi=` `-fcheck-array-temporaries` `-fstrict-overflow` `-fchecking`
`-fcheck-data-deps` `-fcheck-new` `-fcheck=` `-fchecking=` `-fchkp-check-incomplete-type` `-fchkp-check-read`
`-fchkp-check-write` `-fchkp-first-field-has-own-bounds` `-fchkp-flexible-struct-trailing-arrays`
`-fchkp-instrument-calls` `-fchkp-instrument-marked-only` `-fchkp-narrow-bounds` `-fchkp-narrow-to-innermost-array`
`-fchkp-optimize` `-fchkp-store-bounds` `-fchkp-treat-zero-dynamic-size-as-infinite`
`-fchkp-use-fast-string-functions` `-fchkp-use-nochk-string-functions` `-fchkp-use-static-bounds`
`-fchkp-use-static-const-bounds` `-fchkp-use-wrappers` `-fchkp-zero-input-bounds-for-main` `-fclangir`
`-fclangir-analysis-warnings=` `-fclangir-call-conv-lowering` `-fclasspath=` `-fcode-hoisting`
`-fcodegen-data-generate` `-fcodegen-data-generate=` `-fcodegen-data-use` `-fcodegen-data-use=` `-fcolor-diagnostics`
`-fcombine-stack-adjustments` `-fcomment-block-commands=` `-fcommon` `-fcompare-debug` `-fcompare-debug-second`
`-fcompare-elim` `-fcompile-resource=` `-fcomplete-member-pointers` `-fcomplex-arithmetic=` `-fconcepts`
`-fconcepts-diagnostics-depth=` `-fcond-mismatch` `-fconserve-space` `-fconserve-stack` `-fconst-strings`
`-fconstant-array-class=` `-fconstant-cfstrings` `-fconstant-dictionary-class=` `-fconstant-double-number-class=`
`-fconstant-float-number-class=` `-fconstant-integer-number-class=` `-fconstant-nsarray-literals`
`-fconstant-nsdictionary-literals` `-fconstant-nsnumber-literals` `-fconstant-string-class=`
`-fconstexpr-backtrace-limit=` `-fconstexpr-cache-depth=` `-fconstexpr-depth=` `-fconstexpr-loop-limit=`
`-fconstexpr-ops-limit=` `-fconstexpr-steps=` `-fcontract-checks-outlined` `-fcontract-disable-optimized-checks`
`-fcontract-evaluation-semantic=` `-fcontracts` `-fcontracts-client-check=` `-fcontracts-conservative-ipa`
`-fcontracts-definition-check=` `-fconvergent-functions` `-fcopyprof` `-fcopyprof-static-size-threshold`
`-fcoro-aligned-allocation` `-fcoroutines` `-fcoverage-compilation-dir=` `-fcoverage-prefix-map=` `-fcprop-registers`
`-fcrash-diagnostics` `-fcrash-diagnostics-dir=` `-fcrash-diagnostics-tar=` `-fcrash-diagnostics=` `-fcray-pointer`
`-fcrossjumping` `-fcse-follow-jumps` `-fcse-skip-blocks` `-fcuda-approx-transcendentals`
`-fcuda-flush-denormals-to-zero` `-fcuda-rdc` `-fcuda-short-ptr` `-fcx-fortran-rules` `-fcx-limited-range`
`-fcx-method` `-fcxx-exceptions` `-fcxx-modules` `-fdata-sections` `-fdbg-cnt-list` `-fdbg-cnt=` `-fdce`
`-fdebug-compilation-dir` `-fdebug-compilation-dir=` `-fdebug-cpp` `-fdebug-default-version=`
`-fdebug-info-for-profiling` `-fdebug-macro` `-fdebug-pass-arguments` `-fdebug-pass-structure` `-fdebug-prefix-map=`
`-fdebug-ranges-base-address` `-fdebug-record-sysroot` `-fdebug-types-section` `-fdeclspec` `-fdefault-inline`
`-fdefer-pop` `-fdefer-ts` `-fdefine-target-os-macros` `-fdefined-pointer-subtraction` `-fdelayed-branch`
`-fdelayed-template-parsing` `-fdelete-dead-exceptions` `-fdelete-null-pointer-checks` `-fdep-fusion`
`-fdepfile-entry=` `-fdeps-file=` `-fdeps-format=` `-fdeps-target=` `-fdepscan-log-path` `-fdevirtualize`
`-fdevirtualize-at-ltrans` `-fdevirtualize-speculatively` `-fdiagnostics-absolute-paths` `-fdiagnostics-add-output=`
`-fdiagnostics-all-candidates` `-fdiagnostics-column-origin=` `-fdiagnostics-column-unit=`
`-fdiagnostics-escape-format=` `-fdiagnostics-fixit-info` `-fdiagnostics-format=` `-fdiagnostics-generate-patch`
`-fdiagnostics-hotness-threshold=` `-fdiagnostics-json-formatting` `-fdiagnostics-minimum-margin-width=`
`-fdiagnostics-misexpect-tolerance=` `-fdiagnostics-parseable-fixits` `-fdiagnostics-path-format=`
`-fdiagnostics-plain-output` `-fdiagnostics-print-source-range-info` `-fdiagnostics-set-output=`
`-fdiagnostics-show-caret` `-fdiagnostics-show-category=` `-fdiagnostics-show-context` `-fdiagnostics-show-cwe`
`-fdiagnostics-show-event-links` `-fdiagnostics-show-highlight-colors` `-fdiagnostics-show-hotness`
`-fdiagnostics-show-inlining-chain` `-fdiagnostics-show-labels` `-fdiagnostics-show-line-numbers`
`-fdiagnostics-show-location=` `-fdiagnostics-show-nesting` `-fdiagnostics-show-nesting-levels`
`-fdiagnostics-show-nesting-locations` `-fdiagnostics-show-note-include-stack` `-fdiagnostics-show-option`
`-fdiagnostics-show-path-depths` `-fdiagnostics-show-rules` `-fdiagnostics-show-template-tree`
`-fdiagnostics-text-art-charset=` `-fdiagnostics-urls=` `-fdigraphs` `-fdirect-access-external-data` `-fdisable-`
`-fdisable-block-signature-string` `-fdiscard-value-names` `-fdollar-ok` `-fdollars-in-identifiers`
`-fdouble-square-bracket-attributes` `-fdriver-only` `-fdse` `-fdump-` `-fdump-go-spec=` `-fdwarf-directory-asm`
`-fdwarf-exceptions` `-fdwarf2-cfi-asm` `-fdx-rootsignature-define=` `-fdx-rootsignature-version=`
`-fdx-semantic-signature-packing-mode` `-fdynamic-debugging` `-fearly-inlining` `-felide-constructors` `-felide-type`
`-feliminate-dwarf2-dups` `-feliminate-unused-debug-symbols` `-feliminate-unused-debug-types` `-fembed-bitcode`
`-fembed-bitcode-marker` `-fembed-bitcode=` `-fembed-offload-object=` `-femit-all-decls` `-femit-class-debug-always`
`-femit-compact-unwind-non-canonical` `-femit-dwarf-unwind=` `-femit-struct-debug-baseonly`
`-femit-struct-debug-detailed=` `-femit-struct-debug-reduced` `-femscripten-exceptions` `-femulated-tls` `-fenable-`
`-fenable-matrix` `-fenable-new-pm-codegen` `-fencoding=` `-fenforce-eh-specs` `-ferror-limit=`
`-fescaping-block-tail-calls` `-fexpensive-optimizations` `-fexperimental-allow-pointer-field-protection-attr`
`-fexperimental-call-graph-section` `-fexperimental-isel` `-fexperimental-late-parse-attributes`
`-fexperimental-library` `-fexperimental-loop-fusion` `-fexperimental-modules-reduced-bmi`
`-fexperimental-new-constant-interpreter` `-fexperimental-openacc-macro-override`
`-fexperimental-pointer-field-protection-abi` `-fexperimental-pointer-field-protection-tagged`
`-fexperimental-sanitize-metadata-ignorelist=` `-fexperimental-sanitize-metadata=`
`-fexperimental-strict-floating-point` `-fext-dce` `-fext-numeric-literals` `-fextdirs=` `-fextend-arguments=`
`-fextend-variable-liveness` `-fextend-variable-liveness=` `-fextended-identifiers` `-fexternal-blas`
`-fexternal-templates` `-ff2c` `-ffast-math` `-ffat-lto-objects` `-ffile-compilation-dir=` `-ffile-reproducible`
`-ffine-grained-bitfield-accesses` `-ffinite-loops` `-ffinite-math-only` `-ffix-and-continue` `-ffixed-point`
`-ffloat-store` `-ffold-mem-offsets` `-ffold-simple-inlines` `-ffor-scope` `-fforce-addr`
`-fforce-check-cxx20-modules-input-files` `-fforce-dwarf-frame` `-fforce-emit-vtables` `-fforce-enable-int128`
`-fforce-mem` `-fforward-propagate` `-ffp-int-builtin-inexact` `-ffpe-trap=` `-ffree-line-length-`
`-ffriend-injection` `-ffrontend-optimize` `-ffuchsia-api-level=` `-ffunction-cse` `-ffunction-sections`
`-ffuse-ops-with-volatile-access` `-fgcse` `-fgcse-after-reload` `-fgcse-las` `-fgcse-lm` `-fgcse-sm` `-fgimple`
`-fglobal-isel` `-fgnat-encodings=` `-fgnu-inline-asm` `-fgnu-keywords` `-fgnu-linker` `-fgnu-runtime` `-fgnu-unique`
`-fgpu-allow-device-init` `-fgpu-approx-transcendentals` `-fgpu-default-stream=` `-fgpu-defer-diag`
`-fgpu-exclude-wrong-side-overloads` `-fgpu-flush-denormals-to-zero` `-fgpu-inline-threshold=` `-fgpu-rdc`
`-fgpu-sanitize` `-fgraphite` `-fgraphite-identity` `-fguess-branch-probability` `-fguiding-decls`
`-fhandle-signatures` `-fhardcfr-check-exceptions` `-fhardcfr-check-noreturn-calls=` `-fhardcfr-check-returning-calls`
`-fhardcfr-skip-leaf` `-fheinous-gnu-extensions` `-fhip-dump-offload-linker-script` `-fhip-emit-relocatable`
`-fhip-fp32-correctly-rounded-divide-sqrt` `-fhip-kernel-arg-name` `-fhip-new-launch-api` `-fhlsl-strict-availability`
`-fhlx-vector-stack-limit` `-fhoist-adjacent-loads` `-fhonor-infinites` `-fhonor-infinities` `-fhonor-nans`
`-fhonor-std` `-fident` `-fif-conversion` `-fif-conversion2` `-fignore-exceptions` `-filelist`
`-fimmediate-escalation` `-fimplement-inlines` `-fimplicit-constexpr` `-fimplicit-inline-templates`
`-fimplicit-module-maps` `-fimplicit-modules` `-fimplicit-modules-lock-timeout=` `-fimplicit-modules-validation-key`
`-fimplicit-templates` `-fincremental-extensions` `-findirect-data` `-findirect-inlining` `-findirect-virtual-calls`
`-finhibit-size-directive` `-finit-character=` `-finit-integer=` `-finit-local-zero` `-finit-logical=`
`-finit-priority` `-finit-real=` `-finline` `-finline-atomics` `-finline-functions` `-finline-functions-called-once`
`-finline-hint-functions` `-finline-limit-` `-finline-limit=` `-finline-max-stacksize=` `-finline-small-functions`
`-finline-stringops` `-finline-stringops=` `-finstrument-functions-exclude-file-list=`
`-finstrument-functions-exclude-function-list=` `-finteger-4-integer-8` `-fintegrated-as` `-fintegrated-cc1`
`-fintegrated-objemitter` `-fipa-bit-cp` `-fipa-cp` `-fipa-cp-alignment` `-fipa-cp-clone` `-fipa-icf`
`-fipa-icf-functions` `-fipa-icf-variables` `-fipa-matrix-reorg` `-fipa-modref` `-fipa-profile` `-fipa-pta`
`-fipa-pure-const` `-fipa-ra` `-fipa-reference` `-fipa-reference-addressable` `-fipa-reorder-for-locality` `-fipa-sra`
`-fipa-stack-alignment` `-fipa-strict-aliasing` `-fipa-struct-reorg` `-fipa-vrp` `-fira-algorithm=`
`-fira-hoist-pressure` `-fira-loop-pressure` `-fira-region=` `-fira-share-save-slots` `-fira-share-spill-slots`
`-fira-verbose=` `-fisolate-erroneous-paths-attribute` `-fisolate-erroneous-paths-dereference` `-fivar-visibility=`
`-fivopts` `-fjmc` `-fjump-tables` `-fkeep-gc-roots-live` `-fkeep-inline-functions`
`-fkeep-persistent-storage-variables` `-fkeep-static-consts` `-fkeep-static-functions` `-fkeep-system-includes`
`-fknr-functions` `-flang-info-include-translate` `-flang-info-include-translate-not` `-flang-info-module-cmi`
`-flarge-source-files` `-flate-combine-instructions` `-flax-vector-conversions` `-flax-vector-conversions=`
`-flifetime-dse` `-flifetime-dse=` `-flifetime-safety-c` `-flimit-debug-info` `-flimit-function-alignment`
`-flimited-precision=` `-flink-libatomic` `-flive-patching` `-flive-patching=` `-flive-range-shrinkage`
`-flocal-ivars` `-floop-block` `-floop-flatten` `-floop-interchange` `-floop-nest-optimize` `-floop-optimize`
`-floop-parallelize-all` `-floop-strip-mine` `-floop-unroll-and-jam` `-flra-remat` `-flto` `-flto-compression-level=`
`-flto-incremental-cache-size=` `-flto-incremental=` `-flto-jobs=` `-flto-odr-type-merging` `-flto-partitions=`
`-flto-report` `-flto-report-wpa` `-flto-toplevel-asm-heuristics` `-fmacro-backtrace-limit=` `-fmalloc-dce`
`-fmath-errno` `-fmatrix-memory-layout=` `-fmax-array-constructor=` `-fmax-errors=` `-fmax-identifier-length`
`-fmax-include-depth=` `-fmax-stack-var-size=` `-fmax-subrecord-length=` `-fmax-tokens=` `-fmax-type-align`
`-fmax-type-align=` `-fmem-report` `-fmem-report-wpa` `-fmemory-profile-use=` `-fmerge-all-constants`
`-fmerge-constants` `-fmerge-debug-strings` `-fmessage-length=` `-fmin-function-alignment=` `-fminimize-whitespace`
`-fmodule-file-deps` `-fmodule-file-deps=` `-fmodule-file=` `-fmodule-header` `-fmodule-header=`
`-fmodule-implementation-of` `-fmodule-implicit-inline` `-fmodule-lazy` `-fmodule-local-hints` `-fmodule-map-file=`
`-fmodule-mapper=` `-fmodule-maps` `-fmodule-name=` `-fmodule-only` `-fmodule-output` `-fmodule-output=`
`-fmodule-private` `-fmodulemap-allow-subdirectory-search` `-fmodules` `-fmodules-cache-path=` `-fmodules-decluse`
`-fmodules-disable-diagnostic-validation` `-fmodules-driver` `-fmodules-embed-all-files`
`-fmodules-force-validate-user-headers` `-fmodules-ignore-macro=` `-fmodules-ignore-search-path`
`-fmodules-prune-after=` `-fmodules-prune-interval=` `-fmodules-reduced-bmi` `-fmodules-search-all`
`-fmodules-strict-decluse` `-fmodules-user-build-path` `-fmodules-validate-directory-dependencies`
`-fmodules-validate-input-files-content` `-fmodules-validate-once-per-build-session`
`-fmodules-validate-system-headers` `-fmodules-validate-textual-header-includes` `-fmodulo-sched`
`-fmodulo-sched-allow-regmoves` `-fmove-all-movables` `-fmove-loop-invariants` `-fmove-loop-stores`
`-fms-anonymous-structs` `-fms-compatibility` `-fms-define-stdc` `-fms-extensions` `-fmultiflags` `-fms-hotpatch`
`-fms-memptr-rep=` `-fms-omit-default-lib` `-fms-runtime-lib=` `-fms-secure-hotpatch-functions-file=`
`-fms-secure-hotpatch-functions-list=` `-fms-tls-guards` `-fmultilib-flag` `-fnamed-loops` `-fnested-functions`
`-fnew-alignment=` `-fnew-infallible` `-fnew-inheriting-ctors` `-fnew-ra` `-fnew-ttp-matching` `-fnext-runtime`
`-fnil-receivers` `-fnonansi-builtins` `-fnothrow-opt` `-fobjc-abi-version=` `-fobjc-arc-exceptions`
`-fobjc-avoid-heapify-local-blocks` `-fobjc-call-cxx-cdtors` `-fobjc-constant-literals`
`-fobjc-convert-messages-to-runtime-calls` `-fobjc-direct-dispatch` `-fobjc-direct-precondition-thunk`
`-fobjc-disable-direct-methods-for-testing` `-fobjc-encode-cxx-class-template-spec` `-fobjc-exceptions`
`-fobjc-infer-related-result-type` `-fobjc-legacy-dispatch` `-fobjc-link-runtime`
`-fobjc-msgsend-class-selector-stubs` `-fobjc-msgsend-selector-stubs` `-fobjc-nilcheck` `-fobjc-nonfragile-abi`
`-fobjc-nonfragile-abi-version=` `-fobjc-runtime=` `-fobjc-sender-dependent-dispatch` `-fobjc-std=` `-fobjc-weak`
`-foffload-abi=` `-foffload-implicit-host-device-templates` `-foffload-lto` `-foffload-lto=` `-foffload-options=`
`-foffload-uniform-block` `-foffload-via-llvm` `-fold-unroll-all-loops` `-fold-unroll-loops` `-fomit-frame-pointer`
`-fopenacc-dim=` `-fopenmp-assume-no-nested-parallelism` `-fopenmp-assume-no-thread-state`
`-fopenmp-assume-teams-oversubscription` `-fopenmp-assume-threads-oversubscription` `-fopenmp-cuda-blocks-per-sm=`
`-fopenmp-cuda-mode` `-fopenmp-cuda-number-of-sm=` `-fopenmp-cuda-teams-reduction-recs-num=`
`-fopenmp-enable-irbuilder` `-fopenmp-extensions` `-fopenmp-force-usm` `-fopenmp-new-driver`
`-fopenmp-offload-mandatory` `-fopenmp-optimistic-collapse` `-fopenmp-relocatable-target` `-fopenmp-simd`
`-fopenmp-target-atomic-reduction` `-fopenmp-target-debug` `-fopenmp-target-debug=` `-fopenmp-target-fast`
`-fopenmp-target-jit` `-fopenmp-target-new-runtime` `-fopenmp-target-simd-clone` `-fopenmp-target-simd-clone=`
`-fopenmp-targets=` `-fopenmp-use-tls` `-foperator-arrow-depth=` `-foperator-names` `-fopt-info` `-fopt-info-`
`-foptimization-record-file=` `-foptimization-record-passes=` `-foptimize-crc` `-foptimize-register-move`
`-foptimize-register-moves` `-foptimize-sibling-calls` `-foptimize-strlen` `-foptional-diags` `-foutput-class-dir=`
`-fp` `-fpack-derived` `-fparse-all-comments` `-fpartial-inlining` `-fpartition-static-data-sections`
`-fpass-plugin-arg` `-fpch-base-dir-is-cwd` `-fpch-codegen` `-fpch-debuginfo` `-fpch-deps`
`-fpch-instantiate-templates` `-fpch-preprocess` `-fpch-validate-input-files-content` `-fpeel-loops` `-fpeephole`
`-fpeephole2` `-fpermitted-flt-eval-methods=` `-fpic` `-fpie` `-fplan9-extensions` `-fplt` `-fplugin-arg-`
`-fpointer-tbaa` `-fpost-ipa-mem-report` `-fpre-include=` `-fpre-ipa-mem-report` `-fprebuilt-implicit-modules`
`-fprebuilt-module-path=` `-fpredictive-commoning` `-fpreferred-function-alignment=` `-fprefetch-loop-arrays`
`-fpreprocessed` `-fpreserve-as-comments` `-fpretty-templates` `-fprintf-return-value` `-fproc-stat-report`
`-fproc-stat-report=` `-fprofile-abs-path` `-fprofile-continuous` `-fprofile-correction` `-fprofile-dir=`
`-fprofile-exclude-files=` `-fprofile-filter-files=` `-fprofile-function-groups=`
`-fprofile-generate-cold-function-coverage` `-fprofile-generate-cold-function-coverage=` `-fprofile-info-section`
`-fprofile-info-section=` `-fprofile-instr-use` `-fprofile-instr-use=` `-fprofile-list=` `-fprofile-note=`
`-fprofile-partial-training` `-fprofile-prefix-map=` `-fprofile-prefix-path=` `-fprofile-remapping-file=`
`-fprofile-reorder-functions` `-fprofile-report` `-fprofile-reproducible=` `-fprofile-sample-accurate`
`-fprofile-sample-use` `-fprofile-sample-use=` `-fprofile-selected-function-group=` `-fprofile-update=`
`-fprofile-use` `-fprofile-use=` `-fprofile-values` `-fprotect-parens` `-fpseudo-probe-for-profiling` `-frandom-seed`
`-frandom-seed=` `-frange-check` `-frange-for-ext-temps` `-fraw-string-literals` `-freal-4-real-10` `-freal-4-real-16`
`-freal-4-real-8` `-freal-8-real-10` `-freal-8-real-16` `-freal-8-real-4` `-freciprocal-math` `-frecord-command-line`
`-frecord-gcc-switches` `-frecord-marker=` `-frecursive` `-freduce-all-givs` `-free` `-freflection`
`-fregister-global-dtors-with-atexit` `-fregmove` `-frename-registers` `-freorder-blocks`
`-freorder-blocks-algorithm=` `-freorder-blocks-and-partition` `-freorder-functions` `-freplace-objc-classes` `-frepo`
`-freport-bug` `-frerun-cse-after-loop` `-frerun-loop-opt` `-freschedule-modulo-scheduled-loops` `-fretain-comments`
`-fretain-comments-from-system-headers` `-frtlib-add-rpath` `-frtlib-defaultlib` `-frtti` `-frtti-data`
`-fsafe-buffer-usage-suggestions` `-fsample-profile-use-profi` `-fsanitize-address-destructor=`
`-fsanitize-address-field-padding=` `-fsanitize-address-globals-dead-stripping`
`-fsanitize-address-outline-instrumentation` `-fsanitize-address-poison-custom-array-cookie`
`-fsanitize-address-use-after-return=` `-fsanitize-address-use-after-scope` `-fsanitize-address-use-odr-indicator`
`-fsanitize-address-vcasan-lib` `-fsanitize-alloc-token-extended` `-fsanitize-alloc-token-fast-abi`
`-fsanitize-annotate-debug-info` `-fsanitize-annotate-debug-info=` `-fsanitize-blacklist` `-fsanitize-blacklist=`
`-fsanitize-cfi-canonical-jump-tables` `-fsanitize-cfi-cross-dso`
`-fsanitize-cfi-icall-experimental-normalize-integers` `-fsanitize-cfi-icall-generalize-pointers`
`-fsanitize-compilation-dir` `-fsanitize-coverage-allowlist=` `-fsanitize-coverage-ignorelist=`
`-fsanitize-coverage-stack-depth-callback-min=` `-fsanitize-debug-trap-reasons` `-fsanitize-debug-trap-reasons=`
`-fsanitize-handler-preserve-all-regs` `-fsanitize-hwaddress-abi=` `-fsanitize-hwaddress-experimental-aliasing`
`-fsanitize-ignore-for-ubsan-feature=` `-fsanitize-ignorelist` `-fsanitize-ignorelist=` `-fsanitize-kcfi-arity`
`-fsanitize-kcfi-hash=` `-fsanitize-link-c++-runtime` `-fsanitize-link-runtime` `-fsanitize-memory-param-retval`
`-fsanitize-memory-track-origins` `-fsanitize-memory-track-origins=` `-fsanitize-memory-use-after-dtor`
`-fsanitize-memtag-mode=` `-fsanitize-merge` `-fsanitize-merge=` `-fsanitize-minimal-runtime` `-fsanitize-recover`
`-fsanitize-recover=` `-fsanitize-sections=` `-fsanitize-skip-hot-cutoff=` `-fsanitize-stable-abi` `-fsanitize-stats`
`-fsanitize-system-ignorelist=` `-fsanitize-thread-atomics` `-fsanitize-thread-func-entry-exit`
`-fsanitize-thread-memory-access` `-fsanitize-trap` `-fsanitize-trap-loop` `-fsanitize-trap=`
`-fsanitize-type-outline-instrumentation` `-fsanitize-undefined-ignore-overflow-pattern=`
`-fsanitize-undefined-strip-path-components=` `-fsanitize-undefined-trap-on-error` `-fsave-optimization-record`
`-fsave-optimization-record=` `-fsched-critical-path-heuristic` `-fsched-dep-count-heuristic`
`-fsched-group-heuristic` `-fsched-interblock` `-fsched-last-insn-heuristic` `-fsched-pressure`
`-fsched-rank-heuristic` `-fsched-spec` `-fsched-spec-insn-heuristic` `-fsched-spec-load`
`-fsched-spec-load-dangerous` `-fsched-stalled-insns` `-fsched-stalled-insns-dep` `-fsched-stalled-insns-dep=`
`-fsched-stalled-insns=` `-fsched-verbose=` `-fsched2-use-superblocks` `-fsched2-use-traces` `-fschedule-fusion`
`-fschedule-insns` `-fschedule-insns2` `-fsecond-underscore` `-fsection-anchors` `-fsee` `-fseh-exceptions`
`-fsel-sched-dump-cfg` `-fsel-sched-pipelining` `-fsel-sched-pipelining-outer-loops` `-fsel-sched-pipelining-verbose`
`-fsel-sched-reschedule-pipelined` `-fsel-sched-verbose` `-fselective-scheduling` `-fselective-scheduling2`
`-fsemantic-interposition` `-fseparate-named-sections` `-fset-stack-executable` `-fshow-column` `-fshow-overloads=`
`-fshow-skipped-includes` `-fshow-source-location` `-fshrink-wrap` `-fshrink-wrap-separate` `-fsign-zero`
`-fsigned-zeros` `-fsimd-cost-model=` `-fsized-deallocation` `-fsjlj-exceptions` `-fskip-odr-check-in-gmf`
`-fslp-vectorize` `-fspeculatively-call-stored-functions` `-fspell-checking` `-fspell-checking-limit=`
`-fsplit-dwarf-inlining` `-fsplit-ivs-in-unroller` `-fsplit-loops` `-fsplit-lto-unit` `-fsplit-machine-functions`
`-fsplit-paths` `-fsplit-wide-types` `-fsplit-wide-types-early` `-fspv-extension=` `-fspv-target-env=`
`-fssa-backprop` `-fssa-phiopt` `-fstack-size-section` `-fstandalone-debug` `-fstats` `-fstdarg-opt` `-fstore-merging`
`-fstrength-reduce` `-fstrict-aliasing` `-fstrict-bool` `-fstrict-bool=` `-fstrict-enums` `-fstrict-flex-arrays`
`-fstrict-flex-arrays=` `-fstrict-modules-decluse` `-fstrict-prototype` `-fstrict-return` `-fstrict-vtable-pointers`
`-fstrong-eval-order` `-fstruct-path-tbaa` `-fswift-async-fp=` `-fswift-version-independent-apinotes`
`-fsycl-device-image-split` `-fsycl-device-image-split=` `-fsycl-device-only` `-fsycl-host-only` `-fsymbol-partition=`
`-fsync-libcalls` `-fsystem-module` `-ftabstop=` `-ftemp-file` `-ftemplate-backtrace-limit=` `-ftemplate-depth-`
`-ftemplate-depth=` `-ftemporal-profile` `-fterminated-vtables` `-fthin-link-bitcode=` `-fthinlto-distributor=`
`-fthinlto-index=` `-fthis-is-variable` `-fthread-jumps` `-fthreadsafe-statics` `-ftime-report`
`-ftime-report-details` `-ftime-report-json` `-ftime-report=` `-ftime-trace` `-ftime-trace-compress`
`-ftime-trace-granularity=` `-ftime-trace-verbose` `-ftime-trace=` `-ftoplevel-reorder` `-ftracer`
`-ftrack-macro-expansion` `-ftrack-macro-expansion=` `-ftrampoline-impl=` `-ftrampolines` `-ftrapping-math`
`-ftree-bit-ccp` `-ftree-builtin-call-dce` `-ftree-ccp` `-ftree-ch` `-ftree-coalesce-inline-vars`
`-ftree-coalesce-inlined-vars` `-ftree-coalesce-vars` `-ftree-copy-prop` `-ftree-copyrename` `-ftree-cselim`
`-ftree-dce` `-ftree-dominator-opts` `-ftree-dse` `-ftree-forwprop` `-ftree-fre` `-ftree-loop-distribute-patterns`
`-ftree-loop-distribution` `-ftree-loop-if-convert` `-ftree-loop-if-convert-stores` `-ftree-loop-im`
`-ftree-loop-ivcanon` `-ftree-loop-linear` `-ftree-loop-optimize` `-ftree-loop-vectorize` `-ftree-lrs`
`-ftree-parallelize-loops=` `-ftree-partial-pre` `-ftree-phiprop` `-ftree-pre` `-ftree-pta` `-ftree-reassoc`
`-ftree-salias` `-ftree-scev-cprop` `-ftree-sink` `-ftree-slp-vectorize` `-ftree-slsr` `-ftree-sra` `-ftree-store-ccp`
`-ftree-store-copy-prop` `-ftree-switch-conversion` `-ftree-tail-merge` `-ftree-ter` `-ftree-vect-loop-version`
`-ftree-vectorize` `-ftree-vectorizer-verbose=` `-ftree-vrp` `-ftrivial-auto-var-init-max-size=`
`-ftrivial-auto-var-init-stop-after=` `-funconstrained-commons` `-funcoverride` `-funified-lto`
`-funique-basic-block-section-names` `-funique-internal-linkage-names` `-funique-section-names`
`-funique-source-file-identifier=` `-funique-source-file-names` `-funit-at-a-time` `-funreachable-traps`
`-funroll-all-loops` `-funroll-completely-grow-size` `-funroll-loops` `-funsafe-loop-optimizations`
`-funsafe-math-optimizations` `-funswitch-loops` `-funwind-tables` `-fuse-cuid=` `-fuse-cxa-atexit`
`-fuse-cxa-get-exception-ptr` `-fuse-init-array` `-fuse-line-directives` `-fuse-linker-plugin` `-fuse-lipo=`
`-fvalidate-ast-input-files-content` `-fvar-tracking` `-fvar-tracking-assignments` `-fvar-tracking-assignments-toggle`
`-fvar-tracking-uninit` `-fvariable-expansion-in-unroller` `-fveclib=` `-fvect-cost-model` `-fvect-cost-model=`
`-fvectorize` `-fverbose-asm` `-fversion-loops-for-strides` `-fvirtual-function-elimination` `-fvisibility-dllexport=`
`-fvisibility-externs-dllimport=` `-fvisibility-externs-nodllstorageclass=` `-fvisibility-from-dllstorageclass`
`-fvisibility-global-new-delete-hidden` `-fvisibility-global-new-delete=` `-fvisibility-inlines-hidden`
`-fvisibility-inlines-hidden-static-local-var` `-fvisibility-ms-compat` `-fvisibility-nodllstorageclass=` `-fvpt`
`-fvtv-counts` `-fvtv-debug` `-fwasm-exceptions` `-fweak` `-fweb` `-fwhole-file` `-fwhole-program`
`-fwhole-program-vtables` `-fwin-cfg-mechanism=` `-fwinx64-eh-unwind=` `-fwinx64-eh-unwindv2=` `-fworking-directory`
`-fwpa` `-fwritable-relocated-rdata` `-fxray-always-emit-customevents` `-fxray-always-emit-typedevents`
`-fxray-always-instrument=` `-fxray-attr-list=` `-fxray-function-groups=` `-fxray-function-index`
`-fxray-ignore-loops` `-fxray-instruction-threshold=` `-fxray-instrumentation-bundle=` `-fxray-link-deps`
`-fxray-modes=` `-fxray-never-instrument=` `-fxray-selected-function-group=` `-fxray-shared` `-fzee`
`-fzero-init-padding-bits=` `-fzero-initialized-in-bss` `-fzero-link` `-fzos-extensions` `-fzos-le-char-mode`
`-fzvector`

## No effect: -m

`-m128bit-long-double` `-m386` `-m486` `-m8bit-idiv` `-maccumulate-outgoing-args` `-maddress-mode=`
`-malign-branch-boundary=` `-malign-branch=` `-malign-data=` `-malign-functions=` `-malign-jumps=` `-malign-loops=`
`-malign-stringops` `-mamx-avx512` `-mamx-bf16` `-mamx-complex` `-mamx-fp16` `-mamx-fp8` `-mamx-int8` `-mamx-movrs`
`-mamx-tf32` `-mamx-tile` `-mamx-transpose` `-mapx-features=` `-mapx-inline-asm-use-gpr32` `-mapxf` `-matt-syntax`
`-mavx10.1` `-mavx10.1-256` `-mavx10.1-512` `-mavx10.2` `-mavx256-split-unaligned-load`
`-mavx256-split-unaligned-store` `-mavx5124fmaps` `-mavx5124vnniw` `-mavx512bf16` `-mavx512bmm` `-mavx512er`
`-mavx512fp16` `-mavx512ifma` `-mavx512pf` `-mavx512vp2intersect` `-mavxneconvert` `-mbranch-cost=`
`-mcall-ms2sysv-xlogues` `-mcld` `-mclflush` `-mclflushopt` `-mclzero` `-mcmpccxadd` `-mconsole`
`-mconstructor-aliases` `-mcrc32` `-mdirect-extern-access` `-mdispatch-scheduler` `-mdump-tune-features`
`-mearly-ldp-fusion` `-menqcmd` `-mevex512` `-mfancy-math-387` `-mfentry-name=` `-mfentry-section=`
`-mfix-cortex-a53-835769` `-mfix-cortex-a53-843419` `-mfma4` `-mforce-drap` `-mforce-indirect-call` `-mfsgsbase`
`-mfused-madd` `-mgather` `-mglibc` `-mhreset` `-mieee-fp` `-mimplicit-float` `-mincremental-linker-compatible`
`-mindirect-branch-cs-prefix` `-minline-all-stringops` `-minline-plt-calls` `-minline-stringops-dynamically`
`-minstrument-return=` `-minvpcid` `-mkl` `-mlam=` `-mlarge-data-threshold=` `-mlate-ldp-fusion` `-mlow-precision-div`
`-mlow-precision-recip-sqrt` `-mlow-precision-sqrt` `-mlwp` `-mmanual-endbr` `-mmemcpy-strategy=` `-mmemset-strategy=`
`-mmovdir64b` `-mmove-max=` `-mmovrs` `-mmpx` `-mmwait` `-mneeded` `-mno-cygwin` `-mnoexecstack`
`-mnoreturn-no-callee-saved-registers` `-momit-leaf-frame-pointer` `-moutline` `-moutline-atomics`
`-mpartial-vector-fp-math` `-mpc-relative-literal-loads` `-mpc80` `-mpcommit` `-mpconfig` `-mpentium` `-mpentiumpro`
`-mpku` `-mprefer-avx128` `-mprefer-vector-width=` `-mprefetchi` `-mprefetchwt1` `-mptwrite` `-mpush-args` `-mraoint`
`-mrecip` `-mrecip=` `-mrecord-return` `-mrelax-all` `-mrelax-cmpxchg-loop` `-mscatter` `-msched-weight` `-msgx`
`-msha512` `-mskip-rax-setup` `-msm3` `-msm4` `-msse5` `-mstack-alignment=` `-mstack-protector-guard-offset=`
`-mstack-protector-guard-reg=` `-mstack-protector-guard-symbol=` `-mstack-protector-guard=` `-mstackrealign`
`-mstore-max=` `-mstrict-align` `-mstringop-strategy=` `-mstv` `-msvr3-shlib` `-mtbm` `-mthreads` `-mtls-dialect=`
`-mtls-direct-seg-refs` `-mtsxldtrk` `-mtune-ctrl=` `-muintr` `-munroll-only-small-loops` `-muser-msr` `-musermsr`
`-mveclibabi=` `-mverbose-cost-dump` `-mvzeroupper` `-mwbnoinvd` `-mwide-multiply` `-mwidekl` `-mxop` `-mxsavec`
`-mxsaveopt` `-mxsaves`

## No effect: others

`-gas-loc-support` `-gno-as-loc-support` `-gas-locview-support` `-gno-as-locview-support` `-gcolumn-info`
`-gno-column-info` `-gdescribe-dies` `-gno-describe-dies` `-ginline-points` `-gno-inline-points`
`-ginternal-reset-location-views` `-gno-internal-reset-location-views` `-gpubnames` `-gno-pubnames` `-ggnu-pubnames`
`-gno-gnu-pubnames` `-grecord-gcc-switches` `-gno-record-gcc-switches` `-grecord-command-line`
`-gno-record-command-line` `-gstatement-frontiers` `-gno-statement-frontiers` `-gstrict-dwarf` `-gno-strict-dwarf`
`-gvariable-location-views` `-gno-variable-location-views` `-gsplit-dwarf` `-gno-split-dwarf` `-gmodules`
`-gno-modules` `-gsctf` `-gno-sctf` `-gprune-btf` `-gno-prune-btf` `-gcall-site-info` `-gno-call-site-info`
`-gembed-source` `-gno-embed-source` `-ginline-line-tables` `-gno-inline-line-tables` `-gkey-instructions`
`-gno-key-instructions` `-gomit-unreferenced-methods` `-gno-omit-unreferenced-methods` `-gsimple-template-names`
`-gno-simple-template-names` `-gstructor-decl-linkage-names` `-gno-structor-decl-linkage-names` `-gtemplate-alias`
`-gno-template-alias` `-gcodeview-ghash` `-gno-codeview-ghash` `-gcodeview-command-line` `-gno-codeview-command-line`
`-gcodeview-cwd` `-gno-codeview-cwd` `-gdwarf-aranges` `-gheterogeneous-dwarf` `-gno-heterogeneous-dwarf`
`-gvariable-location-views=incompat5` `-gdwarf32` `-gdwarf64` `-gz` `-gz=` `-gsplit-dwarf=` `-gsrc-hash=`
`-gsimple-template-names=` `-gpulibc` `-pipe` `--pipe` `-time` `-time=` `--save-stats` `-save-stats=` `--save-stats=`
`-pass-exit-codes` `-no-canonical-prefixes` `-canonical-prefixes` `-no-integrated-cpp` `-integrated-as`
`-no-integrated-as` `-remap` `--remap` `-stdlib=` `--stdlib=` `--rtlib=` `-rtlib=` `--unwindlib=` `-unwindlib=`
`--gcc-toolchain=` `--gcc-install-dir=` `--gcc-triple=` `--driver-mode=gcc` `--config=` `--no-default-config`
`-resource-dir=` `--ld-path=` `--rsp-quoting=` `--start-no-unused-arguments` `--end-no-unused-arguments`
`-Qunused-arguments` `-Qy` `-Qn` `-static-libgcc` `-shared-libgcc` `-static-libstdc++` `-static-libasan`
`-static-libtsan` `-static-liblsan` `-static-libubsan` `-static-libhwasan` `-shared-libasan` `-shared-libsan`
`-static-libsan` `-static-openmp` `-nostdlib++` `-noprofilelib` `-nolibdld` `-ObjC` `-ObjC++` `-no-pthread` `-dA`
`-dH` `-dp` `-dP` `-dx` `-da` `-bind_at_load` `-prebind` `-W` `--all-warnings` `--extra-warnings` `--debug` `--debug=`

## No effect: -W

`-W#pragma-messages` `-W#warnings` `-WCFString-literal` `-WCL4` `-WIndependentClass-attribute` `-WNSObject-attribute`
`-WTU-local-entity-exposure` `-Waarch64-sme-attributes` `-Wabbreviated-auto-in-template-arg` `-Wabi` `-Wabi-tag`
`-Wabi=` `-Wabsolute-value` `-Wabstract-final-class` `-Wabstract-vbase-init` `-Waddr-space-convert` `-Waddress`
`-Waddress-of-packed-member` `-Waddress-of-temporary` `-Waggregate-return` `-Waggressive-loop-optimizations`
`-Waix-compat` `-Walias-template-in-declaration-name` `-Waliasing` `-Walign-commons` `-Walign-mismatch`
`-Waligned-new` `-Waligned-new=` `-Wall` `-Walloc-size` `-Walloc-size-larger-than` `-Walloc-size-larger-than=`
`-Walloc-zero` `-Walloca` `-Walloca-larger-than` `-Walloca-larger-than=` `-Walloca-with-align-alignof`
`-Walways-inline-coroutine` `-Wambiguous-delete` `-Wambiguous-ellipsis` `-Wambiguous-macro`
`-Wambiguous-member-template` `-Wambiguous-reversed-operator` `-Wamdgpu-unguarded-builtin-usage`
`-Wamdgpu-wait-event-mask` `-Wampersand` `-Wanalyzer-allocation-size` `-Wanalyzer-deref-before-check`
`-Wanalyzer-double-fclose` `-Wanalyzer-double-free` `-Wanalyzer-exposure-through-output-file`
`-Wanalyzer-exposure-through-uninit-copy` `-Wanalyzer-fd-access-mode-mismatch` `-Wanalyzer-fd-double-close`
`-Wanalyzer-fd-leak` `-Wanalyzer-fd-phase-mismatch` `-Wanalyzer-fd-type-mismatch` `-Wanalyzer-fd-use-after-close`
`-Wanalyzer-fd-use-without-check` `-Wanalyzer-file-leak` `-Wanalyzer-free-of-non-heap`
`-Wanalyzer-imprecise-fp-arithmetic` `-Wanalyzer-incompatible-plugin` `-Wanalyzer-infinite-loop`
`-Wanalyzer-infinite-recursion` `-Wanalyzer-jump-through-null` `-Wanalyzer-malloc-leak`
`-Wanalyzer-mismatching-deallocation` `-Wanalyzer-null-argument` `-Wanalyzer-null-dereference`
`-Wanalyzer-out-of-bounds` `-Wanalyzer-overlapping-buffers` `-Wanalyzer-possible-null-argument`
`-Wanalyzer-possible-null-dereference` `-Wanalyzer-putenv-of-auto-var` `-Wanalyzer-shift-count-negative`
`-Wanalyzer-shift-count-overflow` `-Wanalyzer-stale-setjmp-buffer` `-Wanalyzer-symbol-too-complex`
`-Wanalyzer-tainted-allocation-size` `-Wanalyzer-tainted-array-index` `-Wanalyzer-tainted-assertion`
`-Wanalyzer-tainted-divisor` `-Wanalyzer-tainted-offset` `-Wanalyzer-tainted-size` `-Wanalyzer-too-complex`
`-Wanalyzer-undefined-behavior-strtok` `-Wanalyzer-unsafe-call-within-signal-handler` `-Wanalyzer-use-after-free`
`-Wanalyzer-use-of-pointer-in-stale-stack-frame` `-Wanalyzer-use-of-uninitialized-value`
`-Wanalyzer-va-arg-type-mismatch` `-Wanalyzer-va-list-exhausted` `-Wanalyzer-va-list-leak`
`-Wanalyzer-va-list-use-after-va-end` `-Wanalyzer-write-to-const` `-Wanalyzer-write-to-string-literal`
`-Wandroid-unversioned-fallback` `-Wanon-enum-enum-conversion` `-Wanonymous-pack-parens` `-Wapinotes` `-Warc`
`-Warc-bridge-casts-disallowed-in-nonarc` `-Warc-maybe-repeated-use-of-weak` `-Warc-non-pod-memaccess`
`-Warc-performSelector-leaks` `-Warc-repeated-use-of-weak` `-Warc-retain-cycles` `-Warc-unsafe-retained-assign`
`-Wargument-outside-range` `-Wargument-undefined-behaviour` `-Warith-conversion` `-Warm-interrupt-save-fp-no-vfp-unit`
`-Warm-interrupt-vfp-clobber` `-Warray-bounds` `-Warray-bounds-pointer-arithmetic` `-Warray-bounds=` `-Warray-compare`
`-Warray-compare-cxx26` `-Warray-parameter` `-Warray-parameter=` `-Warray-temporaries` `-Wasm` `-Wasm-operand-widths`
`-Wassign-enum` `-Wassign-intercept` `-Wassume` `-Wat-protocol` `-Watimport-in-framework-header` `-Watomic-access`
`-Watomic-alignment` `-Watomic-implicit-seq-cst` `-Watomic-memory-ordering` `-Watomic-properties`
`-Watomic-property-with-user-defined-accessor` `-Wattribute-alias` `-Wattribute-alias=`
`-Wattribute-packed-for-bitfield` `-Wattribute-preprocessor-tokens` `-Wattribute-statement` `-Wattribute-warning`
`-Wattributes` `-Wattributes=` `-Wauto-decl-extensions` `-Wauto-disable-vptr-sanitizer` `-Wauto-import`
`-Wauto-profile` `-Wauto-storage-class` `-Wauto-var-id` `-Wavailability` `-Wavr-rtlib-linking-quirks`
`-Wbackend-plugin` `-Wbackslash-newline-escape` `-Wbad-function-cast` `-Wbidi-chars` `-Wbidi-chars=`
`-Wbinary-literal` `-Wbind-to-temporary-copy` `-Wbit-int-extension` `-Wbitfield-constant-conversion`
`-Wbitfield-enum-conversion` `-Wbitfield-width` `-Wbitwise-conditional-parentheses` `-Wbitwise-instead-of-logical`
`-Wbitwise-op-parentheses` `-Wblock-capture-autoreleasing` `-Wbool-compare` `-Wbool-conversion` `-Wbool-conversions`
`-Wbool-operation` `-Wbounds-safety-counted-by-elt-type-unknown-size` `-Wbraced-scalar-init` `-Wbranch-protection`
`-Wbridge-cast` `-Wbuiltin-assume-aligned-alignment` `-Wbuiltin-declaration-mismatch` `-Wbuiltin-macro-redefined`
`-Wbuiltin-memcpy-chk-size` `-Wbuiltin-requires-header` `-Wc++-compat` `-Wc++-hidden-decl` `-Wc++-keyword`
`-Wc++-unterminated-string-initialization` `-Wc++0x-compat` `-Wc++0x-extensions` `-Wc++0x-narrowing` `-Wc++11-compat`
`-Wc++11-compat-deprecated-writable-strings` `-Wc++11-compat-pedantic` `-Wc++11-compat-reserved-user-defined-literal`
`-Wc++11-extensions` `-Wc++11-extra-semi` `-Wc++11-inline-namespace` `-Wc++11-long-long` `-Wc++11-narrowing`
`-Wc++11-narrowing-const-reference` `-Wc++14-attribute-extensions` `-Wc++14-binary-literal` `-Wc++14-compat`
`-Wc++14-compat-pedantic` `-Wc++14-extensions` `-Wc++17-attribute-extensions` `-Wc++17-compat`
`-Wc++17-compat-mangling` `-Wc++17-compat-pedantic` `-Wc++17-extensions` `-Wc++1y-extensions` `-Wc++1z-compat`
`-Wc++1z-compat-mangling` `-Wc++1z-extensions` `-Wc++20-attribute-extensions` `-Wc++20-compat`
`-Wc++20-compat-pedantic` `-Wc++20-designator` `-Wc++20-extensions` `-Wc++23-attribute-extensions` `-Wc++23-compat`
`-Wc++23-extensions` `-Wc++23-lambda-attributes` `-Wc++26-compat` `-Wc++26-extensions` `-Wc++2a-compat`
`-Wc++2a-compat-pedantic` `-Wc++2a-extensions` `-Wc++2b-extensions` `-Wc++2c-compat` `-Wc++2c-extensions`
`-Wc++2d-extensions` `-Wc++98-c++11-c++14-c++17-compat` `-Wc++98-c++11-c++14-c++17-compat-pedantic`
`-Wc++98-c++11-c++14-compat` `-Wc++98-c++11-c++14-compat-pedantic` `-Wc++98-c++11-compat`
`-Wc++98-c++11-compat-binary-literal` `-Wc++98-c++11-compat-pedantic` `-Wc++98-compat`
`-Wc++98-compat-bind-to-temporary-copy` `-Wc++98-compat-extra-semi` `-Wc++98-compat-local-type-template-args`
`-Wc++98-compat-pedantic` `-Wc++98-compat-unnamed-type-template-args` `-Wc-attribute-extension` `-Wc-binding-type`
`-Wc11-c23-compat` `-Wc11-c2x-compat` `-Wc11-extensions` `-Wc23-c2y-compat` `-Wc23-compat` `-Wc23-extensions`
`-Wc2x-compat` `-Wc2x-extensions` `-Wc2y-extensions` `-Wc90-c99-compat` `-Wc99-c11-compat` `-Wc99-compat`
`-Wc99-designator` `-Wc99-extensions` `-Wcall-to-pure-virtual-from-ctor-dtor` `-Wcalled-once-parameter`
`-Wcalloc-transposed-args` `-Wcannot-profile` `-Wcast-align` `-Wcast-align=` `-Wcast-calling-convention`
`-Wcast-function-type` `-Wcast-function-type-mismatch` `-Wcast-function-type-strict` `-Wcast-of-sel-type`
`-Wcast-qual` `-Wcast-qual-unrelated` `-Wcast-result` `-Wcast-user-defined` `-Wcatch-value` `-Wcatch-value=`
`-Wcfi-unchecked-callee` `-Wchanges-meaning` `-Wchar-align` `-Wchar-subscripts` `-Wcharacter-conversion`
`-Wcharacter-truncation` `-Wchkp` `-Wclang-cl-pch` `-Wclass-conversion` `-Wclass-memaccess` `-Wclass-varargs`
`-Wclobbered` `-Wcmse-union-leak` `-Wco-re` `-Wcomma` `-Wcomma-subscript` `-Wcomment` `-Wcomments`
`-Wcompare-distinct-pointer-types` `-Wcompare-reals` `-Wcomplain-wrong-lang` `-Wcompletion-handler`
`-Wcomplex-component-init` `-Wcompound-token-split` `-Wcompound-token-split-by-macro`
`-Wcompound-token-split-by-space` `-Wconditional-type-mismatch` `-Wconditional-uninitialized`
`-Wconditionally-supported` `-Wconfig-macros` `-Wconstant-conversion` `-Wconstant-evaluated`
`-Wconstant-logical-operand` `-Wconstexpr-not-const` `-Wconsumed` `-Wconversion` `-Wconversion-extra`
`-Wconversion-null` `-Wcoro-non-aligned-allocation-function` `-Wcoro-type-aware-allocation-function` `-Wcoroutine`
`-Wcoroutine-missing-unhandled-exception` `-Wcoroutines-unsupported-target` `-Wcoverage-invalid-line-number`
`-Wcoverage-mismatch` `-Wcoverage-too-many-conditions` `-Wcovered-switch-default` `-Wcpp` `-Wcstring-format-directive`
`-Wctad-maybe-unsupported` `-Wctor-dtor-privacy` `-Wctu` `-Wctu-remarks` `-Wcuda-compat` `-Wcustom-atomic-properties`
`-Wcxx-attribute-extension` `-Wdangling` `-Wdangling-assignment` `-Wdangling-assignment-gsl` `-Wdangling-capture`
`-Wdangling-else` `-Wdangling-field` `-Wdangling-gsl` `-Wdangling-initializer-list` `-Wdangling-pointer`
`-Wdangling-pointer=` `-Wdangling-reference` `-Wdarwin-sdk-settings` `-Wdate-time` `-Wdealloc-in-category`
`-Wdebug-compression-unavailable` `-Wdeclaration-after-statement` `-Wdeclaration-missing-parameter-type`
`-Wdecls-in-multiple-modules` `-Wdefault-const-init` `-Wdefault-const-init-field` `-Wdefault-const-init-field-unsafe`
`-Wdefault-const-init-unsafe` `-Wdefault-const-init-var` `-Wdefault-const-init-var-unsafe`
`-Wdefaulted-function-deleted` `-Wdelayed-template-parsing-in-cxx20` `-Wdelegating-ctor-cycles`
`-Wdelete-abstract-non-virtual-dtor` `-Wdelete-incomplete` `-Wdelete-non-abstract-non-virtual-dtor`
`-Wdelete-non-virtual-dtor` `-Wdelimited-escape-sequence-extension` `-Wdeprecate-lax-vec-conv-all` `-Wdeprecated`
`-Wdeprecated-altivec-src-compat` `-Wdeprecated-anon-enum-enum-conversion` `-Wdeprecated-array-compare`
`-Wdeprecated-attributes` `-Wdeprecated-builtins` `-Wdeprecated-comma-subscript` `-Wdeprecated-copy`
`-Wdeprecated-copy-dtor` `-Wdeprecated-copy-with-dtor` `-Wdeprecated-copy-with-user-provided-copy`
`-Wdeprecated-copy-with-user-provided-dtor` `-Wdeprecated-coroutine` `-Wdeprecated-declarations`
`-Wdeprecated-declarations-switch-case` `-Wdeprecated-dynamic-exception-spec` `-Wdeprecated-enum-compare`
`-Wdeprecated-enum-compare-conditional` `-Wdeprecated-enum-enum-conversion` `-Wdeprecated-enum-float-conversion`
`-Wdeprecated-implementations` `-Wdeprecated-increment-bool` `-Wdeprecated-literal-operator`
`-Wdeprecated-missing-comma-variadic-parameter` `-Wdeprecated-module-dot-map` `-Wdeprecated-non-prototype`
`-Wdeprecated-objc-isa-usage` `-Wdeprecated-objc-pointer-introspection`
`-Wdeprecated-objc-pointer-introspection-performSelector` `-Wdeprecated-octal-literals` `-Wdeprecated-ofast`
`-Wdeprecated-pragma` `-Wdeprecated-redundant-constexpr-static-def` `-Wdeprecated-register`
`-Wdeprecated-this-capture` `-Wdeprecated-type` `-Wdeprecated-variadic-comma-omission` `-Wdeprecated-volatile`
`-Wdeprecated-writable-strings` `-Wdesignated-init` `-Wdirect-ivar-access` `-Wdisabled-macro-expansion`
`-Wdisabled-optimization` `-Wdiscard-qual` `-Wdiscarded-array-qualifiers` `-Wdiscarded-qualifiers`
`-Wdistributed-object-modifiers` `-Wdiv-by-zero` `-Wdivision-by-zero` `-Wdll-attribute-on-redeclaration`
`-Wdllexport-explicit-instantiation` `-Wdllexport-explicit-instantiation-decl` `-Wdllimport-static-field-def`
`-Wdo-subscript` `-Wdocumentation` `-Wdocumentation-deprecated-sync` `-Wdocumentation-html` `-Wdocumentation-pedantic`
`-Wdocumentation-unknown-command` `-Wdollar-in-identifier-extension` `-Wdouble-promotion` `-Wdtor-name`
`-Wdtor-typedef` `-Wduplicate-decl-specifier` `-Wduplicate-enum` `-Wduplicate-header-ownership`
`-Wduplicate-method-arg` `-Wduplicate-method-match` `-Wduplicate-protocol` `-Wduplicated-branches` `-Wduplicated-cond`
`-Wdxil-validation` `-Wdynamic-class-memaccess` `-Wdynamic-exception-spec` `-Weager-load-cxx-named-modules` `-Weffc++`
`-Welaborated-enum-base` `-Welaborated-enum-class` `-Wembedded-directive` `-Wempty-body` `-Wempty-decomposition`
`-Wempty-init-stmt` `-Wempty-translation-unit` `-Wencode-type` `-Wendif-labels` `-Wenum-compare`
`-Wenum-compare-conditional` `-Wenum-compare-switch` `-Wenum-compare-typo` `-Wenum-conversion`
`-Wenum-enum-conversion` `-Wenum-float-conversion` `-Wenum-int-mismatch` `-Wenum-too-large`
`-Werror-implicit-function-declaration` `-Wexceptions` `-Wexcess-initializers` `-Wexcessive-regsave`
`-Wexit-time-destructors` `-Wexpansion-stmt-missing-braces` `-Wexpansion-to-defined` `-Wexperimental-header-units`
`-Wexperimental-option` `-Wexplicit-initialize-call` `-Wexplicit-ownership-type`
`-Wexplicit-specialization-storage-class` `-Wexport-unnamed` `-Wext-cxx-type-aware-allocators` `-Wextern-c-compat`
`-Wextern-initializer` `-Wextra` `-Wextra-qualification` `-Wextra-semi` `-Wextra-semi-stmt` `-Wextra-tokens`
`-Wextractapi-misuse` `-Wextraneous-template-head` `-Wfinal-dtor-non-final-class` `-Wfinal-macro`
`-Wfixed-point-overflow` `-Wflag-enum` `-Wflex-array-member-not-at-end` `-Wflexible-array-extensions`
`-Wfloat-conversion` `-Wfloat-equal` `-Wfloat-overflow-conversion` `-Wfloat-zero-conversion` `-Wfor-loop-analysis`
`-Wformat` `-Wformat-contains-nul` `-Wformat-diag` `-Wformat-extra-args` `-Wformat-insufficient-args`
`-Wformat-invalid-specifier` `-Wformat-non-iso` `-Wformat-nonliteral` `-Wformat-overflow`
`-Wformat-overflow-non-kprintf` `-Wformat-overflow=` `-Wformat-pedantic` `-Wformat-security` `-Wformat-signedness`
`-Wformat-truncation` `-Wformat-truncation-non-kprintf` `-Wformat-truncation=` `-Wformat-type-confusion`
`-Wformat-y2k` `-Wformat-zero-length` `-Wformat=` `-Wfortify-source` `-Wfour-char-constants` `-Wframe-address`
`-Wframe-larger-than` `-Wframe-larger-than=` `-Wframework-include-private-from-public` `-Wfree-labels`
`-Wfree-nonheap-object` `-Wfriend-enum` `-Wfunction-def-in-objc-container` `-Wfunction-effect-redeclarations`
`-Wfunction-effects` `-Wfunction-elimination` `-Wfunction-multiversion` `-Wfuse-ld-path`
`-Wfuture-attribute-extensions` `-Wfuture-compat` `-Wgcc-compat` `-Wgcc-install-dir-libstdcxx` `-Wglobal-constructors`
`-Wglobal-isel` `-Wglobal-module` `-Wgnu` `-Wgnu-alignof-expression` `-Wgnu-anonymous-struct`
`-Wgnu-array-member-paren-init` `-Wgnu-auto-type` `-Wgnu-binary-literal` `-Wgnu-case-range` `-Wgnu-complex-integer`
`-Wgnu-compound-literal-initializer` `-Wgnu-conditional-omitted-operand` `-Wgnu-designator` `-Wgnu-empty-initializer`
`-Wgnu-empty-struct` `-Wgnu-flexible-array-initializer` `-Wgnu-flexible-array-union-member` `-Wgnu-folding-constant`
`-Wgnu-imaginary-constant` `-Wgnu-include-next` `-Wgnu-inline-cpp-without-extern` `-Wgnu-label-as-value`
`-Wgnu-line-marker` `-Wgnu-null-pointer-arithmetic` `-Wgnu-offsetof-extensions` `-Wgnu-pointer-arith`
`-Wgnu-redeclared-enum` `-Wgnu-statement-expression` `-Wgnu-statement-expression-from-macro-expansion`
`-Wgnu-static-float-init` `-Wgnu-string-literal-operator-template` `-Wgnu-union-cast`
`-Wgnu-variable-sized-type-not-at-end` `-Wgnu-zero-line-directive` `-Wgnu-zero-variadic-macro-arguments`
`-Wgpu-maybe-wrong-side` `-Wgroupshared-initializer` `-Whardened` `-Wheader-guard` `-Wheader-hygiene`
`-Whexagon-reserved-caller-saved` `-Whigher-precision-for-complex-division` `-Whip-deprecated-builtins`
`-Whip-omp-target-directives` `-Whip-only` `-Whlsl-202y-extensions` `-Whlsl-availability` `-Whlsl-dxc-compatability`
`-Whlsl-explicit-binding` `-Whlsl-extensions` `-Whlsl-implicit-binding` `-Whsa` `-Wid-clash-`
`-Widiomatic-parentheses` `-Wif-not-aligned` `-Wignored-attributes` `-Wignored-availability-without-sdk-settings`
`-Wignored-base-class-qualifiers` `-Wignored-gch` `-Wignored-optimization-argument` `-Wignored-pragma-intrinsic`
`-Wignored-pragma-optimize` `-Wignored-pragmas` `-Wignored-qualifiers` `-Wignored-reference-qualifiers` `-Wimplicit`
`-Wimplicit-atomic-properties` `-Wimplicit-const-int-float-conversion` `-Wimplicit-conversion-floating-point-to-bool`
`-Wimplicit-enum-enum-cast` `-Wimplicit-exception-spec-mismatch` `-Wimplicit-fallthrough`
`-Wimplicit-fallthrough-per-function` `-Wimplicit-fallthrough=` `-Wimplicit-fixed-point-conversion`
`-Wimplicit-float-conversion` `-Wimplicit-function-declaration` `-Wimplicit-int` `-Wimplicit-int-conversion`
`-Wimplicit-int-conversion-on-negation` `-Wimplicit-int-enum-cast` `-Wimplicit-int-float-conversion`
`-Wimplicit-interface` `-Wimplicit-overflow-behavior-conversion` `-Wimplicit-overflow-behavior-conversion-assignment`
`-Wimplicit-overflow-behavior-conversion-assignment-pedantic`
`-Wimplicit-overflow-behavior-conversion-function-boundary`
`-Wimplicit-overflow-behavior-conversion-function-boundary-pedantic`
`-Wimplicit-overflow-behavior-conversion-pedantic` `-Wimplicit-procedure` `-Wimplicit-retain-self`
`-Wimplicit-void-ptr-cast` `-Wimplicitly-unsigned-literal` `-Wimport`
`-Wimport-implementation-partition-unit-in-interface-unit` `-Wimport-preprocessor-directive-pedantic`
`-Winaccessible-base` `-Winclude-angled-in-module-purview` `-Winclude-next-absolute-path`
`-Winclude-next-outside-header` `-Wincompatible-exception-spec` `-Wincompatible-function-pointer-types`
`-Wincompatible-function-pointer-types-strict` `-Wincompatible-library-redeclaration`
`-Wincompatible-ms-pragma-section` `-Wincompatible-ms-struct` `-Wincompatible-pointer-types`
`-Wincompatible-pointer-types-discards-overflow-behavior` `-Wincompatible-pointer-types-discards-qualifiers`
`-Wincompatible-property-type` `-Wincompatible-sysroot` `-Wincomplete-framework-module-declaration`
`-Wincomplete-implementation` `-Wincomplete-module` `-Wincomplete-setjmp-declaration` `-Wincomplete-umbrella`
`-Winconsistent-dllimport` `-Winconsistent-missing-destructor-override` `-Winconsistent-missing-override`
`-Wincrement-bool` `-Winfinite-recursion` `-Winherited-variadic-ctor` `-Winit-list-lifetime`
`-Winit-priority-reserved` `-Winit-self` `-Winitializer-overrides` `-Winjected-class-name` `-Winline` `-Winline-asm`
`-Winline-namespace-reopened-noninline` `-Winline-new-delete` `-Winstallapi-violation`
`-Winstantiation-after-specialization` `-Wint-conversion` `-Wint-conversions` `-Wint-in-bool-context`
`-Wint-to-pointer-cast` `-Wint-to-void-pointer-cast` `-Winteger-division` `-Winteger-overflow` `-Winterference-size`
`-Wintrinsic-shadow` `-Wintrinsics-std` `-Winvalid-command-line-argument` `-Winvalid-constexpr`
`-Winvalid-feature-combination` `-Winvalid-gnu-asm-cast` `-Winvalid-iboutlet` `-Winvalid-imported-macros`
`-Winvalid-initializer-from-system-header` `-Winvalid-ios-deployment-target` `-Winvalid-memory-model`
`-Winvalid-no-builtin-names` `-Winvalid-noreturn` `-Winvalid-offsetof` `-Winvalid-or-nonexistent-directory`
`-Winvalid-partial-specialization` `-Winvalid-pch` `-Winvalid-pp-token` `-Winvalid-source-encoding`
`-Winvalid-specialization` `-Winvalid-static-assert-message` `-Winvalid-token-paste` `-Winvalid-unevaluated-string`
`-Winvalid-utf8` `-Winvalid-version-availability` `-Wjump-misses-init` `-Wjump-seh-finally` `-Wkeyword-compat`
`-Wkeyword-macro` `-Wknr-promoted-parameter` `-Wlanguage-extension-token` `-Wlarge-by-value-copy` `-Wlarger-than`
`-Wlarger-than-` `-Wlarger-than=` `-Wleading-whitespace=` `-Wlegacy-constant-register-binding` `-Wliblto`
`-Wlifetime-safety` `-Wlifetime-safety-all` `-Wlifetime-safety-annotation-placement`
`-Wlifetime-safety-annotation-verification` `-Wlifetime-safety-cross-tu-constructor-suggestions`
`-Wlifetime-safety-cross-tu-misplaced-lifetimebound` `-Wlifetime-safety-cross-tu-suggestions`
`-Wlifetime-safety-dangling-field` `-Wlifetime-safety-dangling-field-moved` `-Wlifetime-safety-dangling-global`
`-Wlifetime-safety-dangling-global-moved` `-Wlifetime-safety-inapplicable-lifetimebound`
`-Wlifetime-safety-intra-tu-constructor-suggestions` `-Wlifetime-safety-intra-tu-misplaced-lifetimebound`
`-Wlifetime-safety-intra-tu-suggestions` `-Wlifetime-safety-invalidation` `-Wlifetime-safety-lifetimebound-violation`
`-Wlifetime-safety-misplaced-lifetimebound` `-Wlifetime-safety-noescape` `-Wlifetime-safety-permissive`
`-Wlifetime-safety-return-stack-addr` `-Wlifetime-safety-return-stack-addr-moved` `-Wlifetime-safety-strict`
`-Wlifetime-safety-suggestions` `-Wlifetime-safety-use-after-free` `-Wlifetime-safety-use-after-scope`
`-Wlifetime-safety-use-after-scope-moved` `-Wlifetime-safety-validations` `-Wline-truncation` `-Wlinker-warnings`
`-Wliteral-conversion` `-Wliteral-range` `-Wliteral-suffix` `-Wlocal-type-template-args` `-Wlogical-not-parentheses`
`-Wlogical-op` `-Wlogical-op-parentheses` `-Wlong-long` `-Wloop-analysis` `-Wlto-type-mismatch` `-Wmacro-redefined`
`-Wmain` `-Wmain-attached-to-named-module` `-Wmain-return-type` `-Wmalformed-warning-check`
`-Wmany-braces-around-scalar-init` `-Wmath-errno-enabled-with-veclib` `-Wmathematical-notation-identifier-extension`
`-Wmatrix-conversion` `-Wmatrix-conversions` `-Wmax-tokens` `-Wmax-unsigned-zero` `-Wmaybe-musttail-local-addr`
`-Wmaybe-uninitialized` `-Wmemset-elt-size` `-Wmemset-transposed-args` `-Wmemsize-comparison` `-Wmethod-signatures`
`-Wmicrosoft` `-Wmicrosoft-abstract` `-Wmicrosoft-anon-tag` `-Wmicrosoft-cast` `-Wmicrosoft-charize`
`-Wmicrosoft-comment-paste` `-Wmicrosoft-const-init` `-Wmicrosoft-cpp-macro` `-Wmicrosoft-default-arg-redefinition`
`-Wmicrosoft-drectve-section` `-Wmicrosoft-empty-enum` `-Wmicrosoft-end-of-file` `-Wmicrosoft-enum-forward-reference`
`-Wmicrosoft-enum-value` `-Wmicrosoft-exception-spec` `-Wmicrosoft-exists` `-Wmicrosoft-explicit-constructor-call`
`-Wmicrosoft-extra-qualification` `-Wmicrosoft-fixed-enum` `-Wmicrosoft-flexible-array` `-Wmicrosoft-goto`
`-Wmicrosoft-inaccessible-base` `-Wmicrosoft-include` `-Wmicrosoft-init-from-predefined`
`-Wmicrosoft-inline-on-non-function` `-Wmicrosoft-mutable-reference` `-Wmicrosoft-pure-definition`
`-Wmicrosoft-redeclare-static` `-Wmicrosoft-sealed` `-Wmicrosoft-string-literal-from-predefined`
`-Wmicrosoft-template` `-Wmicrosoft-template-shadow` `-Wmicrosoft-union-member-reference`
`-Wmicrosoft-unqualified-friend` `-Wmicrosoft-using-decl` `-Wmicrosoft-void-pseudo-dtor` `-Wmisexpect`
`-Wmisleading-indentation` `-Wmismatched-dealloc` `-Wmismatched-new-delete` `-Wmismatched-parameter-types`
`-Wmismatched-return-types` `-Wmismatched-special-enum` `-Wmismatched-tags` `-Wmissing-attributes` `-Wmissing-braces`
`-Wmissing-constinit` `-Wmissing-declarations` `-Wmissing-designated-field-initializers` `-Wmissing-exception-spec`
`-Wmissing-field-initializers` `-Wmissing-format-attribute` `-Wmissing-include-dirs` `-Wmissing-method-return-type`
`-Wmissing-multilib` `-Wmissing-noescape` `-Wmissing-noreturn` `-Wmissing-parameter-name` `-Wmissing-parameter-type`
`-Wmissing-profile` `-Wmissing-prototype-for-cc` `-Wmissing-prototypes` `-Wmissing-requires` `-Wmissing-selector-name`
`-Wmissing-sysroot` `-Wmissing-template-arg-list-after-template-kw` `-Wmissing-template-keyword`
`-Wmissing-variable-declarations` `-Wmisspelled-assumption` `-Wmisspelled-isr` `-Wmix-packoffset`
`-Wmmap-deprecated-symlink-to-modular-header` `-Wmodule-build` `-Wmodule-conflict` `-Wmodule-file-config-mismatch`
`-Wmodule-file-extension` `-Wmodule-file-mapping-mismatch` `-Wmodule-import` `-Wmodule-import-in-extern-c`
`-Wmodule-include-translation` `-Wmodule-lock` `-Wmodule-map` `-Wmodule-map-path-outside-directory`
`-Wmodule-validation` `-Wmodules-ambiguous-internal-linkage` `-Wmodules-driver` `-Wmodules-import-nested-redundant`
`-Wmost` `-Wmove` `-Wms-bitfield-padding` `-Wmsvc-include` `-Wmsvc-not-found` `-Wmudflap` `-Wmulti-gpu` `-Wmultichar`
`-Wmultilib-not-found` `-Wmultiple-inheritance` `-Wmultiple-move-vbase` `-Wmultiple-parameter-fwd-decl-lists`
`-Wmultistatement-macros` `-Wmusttail-local-addr` `-Wnamespaces` `-Wnan-infinity-disabled` `-Wnarrowing`
`-Wnested-anon-types` `-Wnested-externs` `-Wnew-returns-null` `-Wnewline-eof` `-Wnoderef` `-Wnoexcept`
`-Wnoexcept-type` `-Wnon-c-typedef-for-linkage` `-Wnon-gcc` `-Wnon-literal-null-conversion`
`-Wnon-modular-include-in-framework-module` `-Wnon-modular-include-in-module` `-Wnon-pod-varargs`
`-Wnon-power-of-two-alignment` `-Wnon-template-friend` `-Wnon-virtual-dtor` `-Wnonnull` `-Wnonnull-compare`
`-Wnonportable-cfstrings` `-Wnonportable-include-path` `-Wnonportable-include-path-separator`
`-Wnonportable-private-apinotes-path` `-Wnonportable-private-system-apinotes-path` `-Wnonportable-sycl`
`-Wnonportable-system-include-path` `-Wnonportable-vector-initialization` `-Wnontrivial-memaccess`
`-Wnontrivial-memcall` `-Wnormalized` `-Wnormalized=` `-Wnrvo` `-Wnsconsumed-mismatch` `-Wnsreturns-mismatch`
`-Wnull-arithmetic` `-Wnull-character` `-Wnull-conversion` `-Wnull-dereference` `-Wnull-pointer-arithmetic`
`-Wnull-pointer-subtraction` `-Wnullability` `-Wnullability-completeness` `-Wnullability-completeness-on-arrays`
`-Wnullability-declspec` `-Wnullability-extension` `-Wnullability-inferred-on-nested-type`
`-Wnullable-to-nonnull-conversion` `-Wnvcc-compat` `-Wobjc-autosynthesis-property-ivar-name-match`
`-Wobjc-bool-constant-conversion` `-Wobjc-boxing` `-Wobjc-circular-container` `-Wobjc-cocoa-api`
`-Wobjc-designated-initializers` `-Wobjc-dictionary-duplicate-keys` `-Wobjc-duplicate-category-definition`
`-Wobjc-flexible-array` `-Wobjc-forward-class-redefinition` `-Wobjc-interface-ivars` `-Wobjc-literal-compare`
`-Wobjc-literal-conversion` `-Wobjc-macro-redefinition` `-Wobjc-messaging-id` `-Wobjc-method-access`
`-Wobjc-missing-property-synthesis` `-Wobjc-missing-super-calls` `-Wobjc-multiple-method-names`
`-Wobjc-noncopy-retain-block-property` `-Wobjc-nonunified-exceptions` `-Wobjc-property-assign-on-object-type`
`-Wobjc-property-implementation` `-Wobjc-property-implicit-mismatch` `-Wobjc-property-matches-cocoa-ownership-rule`
`-Wobjc-property-no-attribute` `-Wobjc-property-synthesis` `-Wobjc-protocol-method-implementation`
`-Wobjc-protocol-property-synthesis` `-Wobjc-protocol-qualifiers` `-Wobjc-readonly-with-setter-property`
`-Wobjc-redundant-api-use` `-Wobjc-redundant-literal-use` `-Wobjc-root-class` `-Wobjc-signed-char-bool`
`-Wobjc-signed-char-bool-implicit-float-conversion` `-Wobjc-signed-char-bool-implicit-int-conversion`
`-Wobjc-string-compare` `-Wobjc-string-concatenation` `-Wobjc-unsafe-perform-selector` `-Woctal-prefix-extension`
`-Wodr` `-Wold-style-cast` `-Wold-style-declaration` `-Wold-style-definition` `-Wopenacc`
`-Wopenacc-cache-var-inside-loop` `-Wopenacc-confusing-routine-name` `-Wopenacc-deprecated-clause-alias`
`-Wopenacc-dims` `-Wopenacc-extension` `-Wopenacc-parallelism` `-Wopenacc-self-if-potential-conflict`
`-Wopenacc-var-lacks-operation` `-Wopenacc-var-non-const-array` `-Wopencl-unsupported-rgba` `-Wopenmp`
`-Wopenmp-51-extensions` `-Wopenmp-clauses` `-Wopenmp-extensions` `-Wopenmp-future` `-Wopenmp-loop-form`
`-Wopenmp-mapping` `-Wopenmp-simd` `-Wopenmp-target` `-Wopenmp-target-exception` `-Woption-ignored`
`-Wordered-compare-function-pointers` `-Wout-of-line-declaration` `-Wout-of-scope-function` `-Wover-aligned`
`-Woverflow` `-Woverflow-behavior-attribute-ignored` `-Woverflow-behavior-conversion` `-Woverlength-strings`
`-Woverloaded-shift-op-parentheses` `-Woverloaded-virtual` `-Woverloaded-virtual=` `-Woverride-init`
`-Woverride-init-side-effects` `-Woverride-module` `-Woverriding-complex-range` `-Woverriding-deployment-version`
`-Woverriding-method-mismatch` `-Woverriding-option` `-Woverwrite-recursive` `-Wpacked` `-Wpacked-bitfield-compat`
`-Wpacked-non-pod` `-Wpacked-not-aligned` `-Wpadded` `-Wpadded-bitfield` `-Wparentheses` `-Wparentheses-equality`
`-Wpartial-availability` `-Wpass` `-Wpass-analysis` `-Wpass-failed` `-Wpass-missed` `-Wpch-date-time` `-Wpch-vfs-diff`
`-Wpedantic-core-features` `-Wpedantic-macros` `-Wpedantic-ms-format` `-Wperf-constraint-implies-noexcept`
`-Wpessimizing-move` `-Wpgo-coverage` `-Wplacement-new` `-Wplacement-new=` `-Wpmf-conversions` `-Wpointer-arith`
`-Wpointer-bool-conversion` `-Wpointer-compare` `-Wpointer-integer-compare` `-Wpointer-sign` `-Wpointer-to-enum-cast`
`-Wpointer-to-int-cast` `-Wpointer-type-mismatch` `-Wpoison-system-directories` `-Wpotentially-direct-selector`
`-Wpotentially-evaluated-expression` `-Wpragma-clang-attribute` `-Wpragma-once-outside-header` `-Wpragma-pack`
`-Wpragma-pack-suspicious-include` `-Wpragma-system-header-outside-header` `-Wpragmas` `-Wpre-c++14-compat`
`-Wpre-c++14-compat-pedantic` `-Wpre-c++17-compat` `-Wpre-c++17-compat-pedantic` `-Wpre-c++20-compat`
`-Wpre-c++20-compat-pedantic` `-Wpre-c++23-compat` `-Wpre-c++23-compat-pedantic` `-Wpre-c++26-compat`
`-Wpre-c++26-compat-pedantic` `-Wpre-c++2c-compat` `-Wpre-c++2c-compat-pedantic` `-Wpre-c++2d-compat`
`-Wpre-c++2d-compat-pedantic` `-Wpre-c11-compat` `-Wpre-c11-compat-pedantic` `-Wpre-c23-compat`
`-Wpre-c23-compat-pedantic` `-Wpre-c2x-compat` `-Wpre-c2x-compat-pedantic` `-Wpre-c2y-compat`
`-Wpre-c2y-compat-pedantic` `-Wpre-openmp-51-compat` `-Wpredefined-identifier-outside-function`
`-Wpreferred-type-bitfield-enum-conversion` `-Wpreferred-type-bitfield-width` `-Wprio-ctor-dtor` `-Wprivate-extern`
`-Wprivate-header` `-Wprivate-module` `-Wprofile-instr-missing` `-Wprofile-instr-out-of-date`
`-Wprofile-instr-unprofiled` `-Wproperty-access-dot-syntax` `-Wproperty-assign-default`
`-Wproperty-attribute-mismatch` `-Wprotocol` `-Wprotocol-property-synthesis-ambiguity` `-Wpsabi`
`-Wptrauth-null-pointers` `-Wqualified-void-return-type` `-Wquoted-include-in-framework-header`
`-Wrange-loop-analysis` `-Wrange-loop-bind-reference` `-Wrange-loop-construct` `-Wread-only-types`
`-Wreadonly-iboutlet-property` `-Wreal-q-constant` `-Wrealloc-lhs` `-Wrealloc-lhs-all` `-Wreceiver-expr`
`-Wreceiver-forward-class` `-Wredeclared-class-member` `-Wreduced-bmi-output-overrided` `-Wredundant-attribute`
`-Wredundant-consteval-if` `-Wredundant-decls` `-Wredundant-move` `-Wredundant-parens` `-Wredundant-tags`
`-Wreference-tu-local-entity-in-other-tu` `-Wregister` `-Wreinterpret-base-class` `-Wremark-backend-plugin`
`-Wreorder` `-Wreorder-ctor` `-Wreorder-init-list` `-Wrequires-super-attribute` `-Wreserved-attribute-identifier`
`-Wreserved-id-macro` `-Wreserved-identifier` `-Wreserved-macro-identifier` `-Wreserved-module-identifier`
`-Wreserved-user-defined-literal` `-Wrestrict` `-Wrestrict-expansion` `-Wretained-language-linkage`
`-Wreturn-local-addr` `-Wreturn-mismatch` `-Wreturn-stack-address` `-Wreturn-std-move` `-Wreturn-type`
`-Wreturn-type-c-linkage` `-Wrewrite-not-bool` `-Wriscv-be-experimental` `-Wround-trip-cc1-args` `-Wrtti`
`-Wsanitize-address` `-Wsarif-format-unstable` `-Wscalable-static-analysis-framework` `-Wscalar-storage-order`
`-Wsearch-path-usage` `-Wsection` `-Wselector` `-Wselector-type-mismatch` `-Wself-assign` `-Wself-assign-field`
`-Wself-assign-overloaded` `-Wself-move` `-Wsemicolon-before-method-body` `-Wsentinel` `-Wsequence-point`
`-Wserialized-diagnostics` `-Wshadow` `-Wshadow-all` `-Wshadow-compatible-local` `-Wshadow-field`
`-Wshadow-field-in-constructor` `-Wshadow-field-in-constructor-modified` `-Wshadow-header` `-Wshadow-ivar`
`-Wshadow-local` `-Wshadow-uncaptured-local` `-Wshadow=` `-Wshift-bool` `-Wshift-count-negative`
`-Wshift-count-overflow` `-Wshift-negative-value` `-Wshift-op-parentheses` `-Wshift-overflow` `-Wshift-overflow=`
`-Wshift-sign-overflow` `-Wshorten-64-to-32` `-Wsign-compare` `-Wsign-conversion` `-Wsign-promo`
`-Wsigned-enum-bitfield` `-Wsigned-unsigned-wchar` `-Wsimdlen` `-Wsingle-bit-bitfield-constant-conversion`
`-Wsized-deallocation` `-Wsizeof-array-argument` `-Wsizeof-array-decay` `-Wsizeof-array-div` `-Wsizeof-pointer-div`
`-Wsizeof-pointer-memaccess` `-Wslash-u-filename` `-Wslh-asm-goto` `-Wsloc-usage` `-Wsometimes-uninitialized`
`-Wsource-mgr` `-Wsource-uses-openacc` `-Wsource-uses-openmp` `-Wspir-compat` `-Wspirv-compat` `-Wspirv-validation`
`-Wstack-exhausted` `-Wstack-protector` `-Wstack-usage` `-Wstack-usage=` `-Wstatic-float-init` `-Wstatic-in-inline`
`-Wstatic-inline-explicit-instantiation` `-Wstatic-local-in-inline` `-Wstatic-self-init` `-Wstdlibcxx-not-found`
`-Wstrict-aliasing` `-Wstrict-aliasing=` `-Wstrict-flex-arrays` `-Wstrict-null-sentinel` `-Wstrict-overflow`
`-Wstrict-overflow=` `-Wstrict-potentially-direct-selector` `-Wstrict-primary-template-shadow` `-Wstrict-prototypes`
`-Wstrict-selector-match` `-Wstring-compare` `-Wstring-concatenation` `-Wstring-conversion` `-Wstring-plus-char`
`-Wstring-plus-int` `-Wstringop-overflow` `-Wstringop-overflow=` `-Wstringop-overread` `-Wstringop-truncation`
`-Wstrlcpy-strlcat-size` `-Wstrncat-size` `-Wsubobject-linkage` `-Wsuggest-attribute=` `-Wsuggest-destructor-override`
`-Wsuggest-final-methods` `-Wsuggest-final-types` `-Wsuggest-override` `-Wsuper-class-method-mismatch` `-Wsurprising`
`-Wsuspicious-bzero` `-Wsuspicious-memaccess` `-Wswift-name-attribute` `-Wswitch` `-Wswitch-bool` `-Wswitch-default`
`-Wswitch-enum` `-Wswitch-outside-range` `-Wswitch-unreachable` `-Wsync-alignment`
`-Wsync-fetch-and-nand-semantics-changed` `-Wsync-nand` `-Wsynth` `-Wsystem-headers` `-Wsystem-headers-in-module=`
`-Wtabs` `-Wtarget-clones-mixed-specifiers` `-Wtarget-lifetime` `-Wtautological-bitwise-compare`
`-Wtautological-compare` `-Wtautological-constant-compare` `-Wtautological-constant-in-range-compare`
`-Wtautological-constant-out-of-range-compare` `-Wtautological-negation-compare` `-Wtautological-objc-bool-compare`
`-Wtautological-overlap-compare` `-Wtautological-pointer-compare` `-Wtautological-type-limit-compare`
`-Wtautological-undefined-compare` `-Wtautological-unsigned-char-zero-compare`
`-Wtautological-unsigned-enum-zero-compare` `-Wtautological-unsigned-zero-compare`
`-Wtautological-value-range-compare` `-Wtcb-enforcement` `-Wtemplate-id-cdtor` `-Wtemplate-in-declaration-name`
`-Wtemplate-names-tu-local` `-Wtemplates` `-Wtentative-definition-array` `-Wtentative-definition-compat`
`-Wtentative-definition-incomplete-type` `-Wterminate` `-Wthread-safety` `-Wthread-safety-analysis`
`-Wthread-safety-attributes` `-Wthread-safety-beta` `-Wthread-safety-negative` `-Wthread-safety-pointer`
`-Wthread-safety-precise` `-Wthread-safety-reference` `-Wthread-safety-reference-return` `-Wthread-safety-verbose`
`-Wtraditional` `-Wtraditional-conversion` `-Wtrailing-whitespace` `-Wtrailing-whitespace=` `-Wtrampolines`
`-Wtrigraphs` `-Wtrivial-auto-var-init` `-Wtsan` `-Wtype-limits` `-Wtype-safety` `-Wtypedef-redefinition`
`-Wtypename-missing` `-Wunable-to-open-stats-file` `-Wunaligned-access` `-Wunaligned-qualifier-implicit-cast`
`-Wunavailable-declarations` `-Wundeclared-selector` `-Wundef` `-Wundef-prefix` `-Wundef-prefix=` `-Wundef-true`
`-Wundefined-arm-za` `-Wundefined-arm-zt0` `-Wundefined-bool-conversion` `-Wundefined-do-loop`
`-Wundefined-func-template` `-Wundefined-inline` `-Wundefined-internal` `-Wundefined-internal-type`
`-Wundefined-reinterpret-cast` `-Wundefined-var-template` `-Wunderaligned-exception-object` `-Wunderflow`
`-Wunderlying-atomic-qualifier-ignored` `-Wunderlying-cv-qualifier-ignored` `-Wunevaluated-expression`
`-Wunguarded-availability` `-Wunguarded-availability-new` `-Wunicode` `-Wunicode-homoglyph` `-Wunicode-whitespace`
`-Wunicode-zero-width` `-Wuninitialized` `-Wuninitialized-const-pointer` `-Wuninitialized-const-reference`
`-Wuninitialized-explicit-init` `-Wunique-object-duplication` `-Wunknown-acc-extension-clause` `-Wunknown-argument`
`-Wunknown-assumption` `-Wunknown-attributes` `-Wunknown-cuda-version` `-Wunknown-directives`
`-Wunknown-escape-sequence` `-Wunknown-pragmas` `-Wunknown-sanitizers` `-Wunnamed-type-template-args`
`-Wunnecessary-virtual-specifier` `-Wunneeded-internal-declaration` `-Wunneeded-member-function`
`-Wunqualified-std-cast-call` `-Wunreachable-code` `-Wunreachable-code-aggressive` `-Wunreachable-code-break`
`-Wunreachable-code-fallthrough` `-Wunreachable-code-generic-assoc` `-Wunreachable-code-loop-increment`
`-Wunreachable-code-return` `-Wunsafe-buffer-usage` `-Wunsafe-buffer-usage-in-container`
`-Wunsafe-buffer-usage-in-format-attr-call` `-Wunsafe-buffer-usage-in-libc-call`
`-Wunsafe-buffer-usage-in-static-sized-array` `-Wunsafe-buffer-usage-in-unique-ptr-array-access`
`-Wunsafe-loop-optimizations` `-Wunsequenced` `-Wunsuffixed-float-constants` `-Wunsupported-abi` `-Wunsupported-abs`
`-Wunsupported-availability-guard` `-Wunsupported-cb` `-Wunsupported-dll-base-class-template`
`-Wunsupported-floating-point-opt` `-Wunsupported-friend` `-Wunsupported-gpopt` `-Wunsupported-nan`
`-Wunsupported-target-opt` `-Wunsupported-visibility` `-Wunterminated-string-initialization`
`-Wunusable-partial-specialization` `-Wunused` `-Wunused-argument` `-Wunused-but-set-global`
`-Wunused-but-set-parameter` `-Wunused-but-set-parameter=` `-Wunused-but-set-variable` `-Wunused-but-set-variable=`
`-Wunused-command-line-argument` `-Wunused-comparison` `-Wunused-const-variable` `-Wunused-const-variable=`
`-Wunused-dummy-argument` `-Wunused-exception-parameter` `-Wunused-function` `-Wunused-getter-return-value`
`-Wunused-label` `-Wunused-lambda-capture` `-Wunused-local-typedef` `-Wunused-local-typedefs` `-Wunused-macros`
`-Wunused-member-function` `-Wunused-parameter` `-Wunused-private-field` `-Wunused-property-ivar` `-Wunused-result`
`-Wunused-template` `-Wunused-value` `-Wunused-variable` `-Wunused-volatile-lvalue` `-Wuse-after-free`
`-Wuse-after-free=` `-Wuse-without-only` `-Wused-but-marked-unused` `-Wuseless-cast` `-Wuser-defined-literals`
`-Wuser-defined-warnings` `-Wvarargs` `-Wvariadic-macro-arguments-omitted` `-Wvariadic-macros` `-Wvec-elem-size`
`-Wvector-conversion` `-Wvector-conversions` `-Wvector-operation-performance` `-Wvexing-parse` `-Wvirtual-inheritance`
`-Wvirtual-move-assign` `-Wvisibility` `-Wvla` `-Wvla-cxx-extension` `-Wvla-extension` `-Wvla-extension-static-assert`
`-Wvla-larger-than` `-Wvla-larger-than=` `-Wvla-parameter` `-Wvoid-pointer-to-enum-cast` `-Wvoid-pointer-to-int-cast`
`-Wvoid-ptr-dereference` `-Wvolatile` `-Wvolatile-register-var` `-Wwasm-exception-spec` `-Wweak-template-vtables`
`-Wweak-vtables` `-Wwritable-strings` `-Wwrite-strings` `-Wxor-used-as-pow` `-Wzero-as-null-pointer-constant`
`-Wzero-length-array` `-Wzero-length-bounds` `-Wzerotrip`
