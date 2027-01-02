;;;; optab.lisp - xcc's command line as data: every option, how its argument is given, and its class
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The one table of the options (opts.lisp reads it: the parser, --help and tools/xcc/options.md come from it).
;;;; The names are those of [GCC16-OPTIONS], [CLANG-CLREF] and the older manuals that [GCC-OLDOPTS] lists; the
;;;; descriptions are xcc's own. The long lists of names that xcc takes without effect are in optnames.lisp.
;;;;
;;;; A section is (:section TITLE), and the entries after it are of it. An entry is
;;;;   (NAMES FORM CLASS ALIASES . plist)
;;;; NAMES  a spelling, or a list of them, options that have all the rest in common
;;;; ALIASES  other spellings of the first name: each (SPELLING FORM), or SPELLING for the same form
;;;; FORM   nil      no argument (:joined for a spelling that ends in '=' or '-')
;;;;        :sep     the next argument
;;;;        :both    joined, or the next argument
;;;;        :joined  joined ("-fabi-version=" and its like: the '=' is of the name)
;;;;        :maybe   joined or none
;;;;        :long    NAME=ARG, or the next argument
;;;; CLASS  :do      does what the manual says
;;;;        :quiet   without effect here, and no program can tell
;;;;        :warn    cannot be done, and a promise is lost: a warning that names it (an error with -Werror)
;;;;        :error   cannot be done, and the program or its ABI would be another: an error that names it
;;;; plist  :do FORMS     what it does: V is the argument (a string, 0 for none), (stop N) ends the run with N
;;;;        :undo FORMS   what the negative does (-fno-X of -fX, -mno-X of -mX, -Wno-X of -WX)
;;;;        :no CLASS     the negative's class (:quiet when not given; :none: there is no negative)
;;;;        :why TEXT     the reason of :warn and :error
;;;;        :key NAME     the option whose place this one takes: of the options of a key, the last one counts
;;;;        :link t       a matter of the link alone: a run without one says nothing, as GCC's does
;;;;        :unless FORM  :warn and :error hold only where FORM is false (the target is known then)
;;;;        :values ((CLASS VALUE...)...)  the values of a :joined option; another is an error
;;;;        :other CLASS  the class of a value that :values does not list
;;;;        :doc TEXT     one line for --help and options.md

(in-package :xcc)

(eval-when (:compile-toplevel :load-toplevel :execute)

(defparameter *opts-run*
  '((:section "What xcc makes")
    ("-c" nil :do (("--compile" nil)) :do ((setf (mn want-c) 1)) :doc "an object of each file; no link")
    ("-E" nil :do (("--preprocess" nil)) :do ((setf (mn want-e) 1)) :doc "the preprocessed text; no compilation")
    ("-S" nil :error (("--assemble" nil)) :no :none
     :why "assembly text: xcc makes C bitcode, and writes no assembly" :doc "assembly text")
    ("-o" :both :do (("--output" :long)) :do ((setf (mn to) v)) :doc "the output's file")
    ("-fsyntax-only" nil :do nil :do ((setf (mn want-c) 1 (mn syntax-only) 1)) :no :none
     :doc "the errors and warnings of each file, and no output")
    ("-x" :both :do (("--language" :long)) :do ((set-language v)) :doc "the language of the files after it: c, c++, none")
    ("-save-temps" nil :do (("--save-temps" nil)) :do ((setf (mn save-temps) 1))
     :doc "with -c, each unit's preprocessed text beside its object, as NAME.i")
    ("-save-temps=" :joined :do (("--save-temps=" :joined)) :do ((setf (mn save-temps) 1))
     :values ((:do "cwd" "obj")) :doc "-save-temps, in the directory of the run or of the object")
    ("-###" nil :do nil :do ((setf (mn dry-run) 1)) :doc "the steps, quoted, and none runs")
    ("-v" nil :do (("--verbose" nil)) :do ((setf (mn verbose) 1)) :doc "xcc's version and target, to stderr")
    ("-static" nil :do (("--static" nil)) :do ((setf (mn static-link) 1)) :no :none :link t
     :doc "a link without shared libraries")
    ("-shared" nil :error (("--shared" nil)) :link t
     :why "a shared library: cbcaot writes a static executable only" :doc "a shared library")
    ("-pie" nil :warn (("--pie" nil) ("-static-pie" nil)) :key "-pie" :link t
     :why "an executable at any address: cbcaot's executable is at the image's base" :doc "an executable at any address")
    ("-no-pie" nil :quiet (("--no-pie" nil) ("-nopie" nil)) :key "-pie" :doc "an executable at a fixed address")
    ("-r" nil :error nil :link t :why "a relocatable object of several: xcc --ar makes an archive of them"
     :doc "one relocatable object")
    ("-rdynamic" nil :warn nil :link t
     :why "the names of the executable for a dynamic loader: cbcaot writes a static executable only"
     :doc "the executable's names for dlsym")
    ("-symbolic" nil :error nil :link t :why "a shared library: cbcaot writes a static executable only"
     :doc "a shared library that binds its own names")

    (:section "What xcc says of itself")
    ("--version" nil :do nil
     :do ((setf (tx nout) 0)
          (out-lit "xcc (xspe): C to the C bitcode of src/isa/cbc, tools/xcc/README.md")
          (out-byte 10)
          (write-out-stdout)
          (stop 0))
     :doc "xcc's name")
    ("--help" nil :do (("-help" nil)) :do ((opt-help 0) (stop 0)) :doc "the options xcc acts on")
    ("--help=options" nil :do nil :do ((opt-help 1) (stop 0)) :doc "every option and its class, as Markdown")
    ("--help=target" nil :do (("--target-help" nil)) :do ((setf (mn want-help-target) 1))
     :doc "the CPU of the target, with -Q as GCC writes it")
    ("-Q" nil :do nil :do ((setf (mn want-q) 1)) :doc "with --help=target, the values and not the meanings")
    ("-dumpmachine" nil :do nil :do ((setf (mn say) 1)) :doc "the target as CPU-xspe-OS")
    ("-dumpversion" nil :do (("-dumpfullversion" nil)) :do ((out-line "1") (stop 0))
     :doc "the version of xcc's objects: xcc has no other number")
    ("-dumpspecs" nil :error nil :why "GCC's spec strings: xcc has none" :doc "the spec strings")
    ("-print-search-dirs" nil :do (("--print-search-dirs" nil)) :do ((setf (mn say) 2))
     :doc "the directories of the library, the programs and -L")
    ("-print-file-name=" :joined :do (("--print-file-name=" :joined)) :do ((setf (mn say) 3 (mn say-arg) v))
     :doc "where the link finds a library's file; the name alone when it does not")
    ("-print-prog-name=" :joined :do (("--print-prog-name=" :joined)) :do ((out-st v) (out-line "") (stop 0))
     :doc "a program of the compiler: always the name alone, for the search path to find")
    ("-print-libgcc-file-name" nil :do (("--print-libgcc-file-name" nil)) :do ((out-line "libgcc.a") (stop 0))
     :doc "the name alone: xcc needs no libgcc")
    ("-print-multi-directory" nil :do (("--print-multi-directory" nil) ("-print-multi-os-directory" nil)
                                        ("--print-multi-os-directory" nil))
     :do ((out-line ".") (stop 0)) :doc "\".\": one set of libraries")
    ("-print-multi-lib" nil :do (("--print-multi-lib" nil)) :do ((out-line ".;") (stop 0))
     :doc "\".;\": one set of libraries")
    ("-print-multiarch" nil :do (("--print-multiarch" nil) ("-print-sysroot" nil) ("--print-sysroot" nil)
                                  ("-print-sysroot-headers-suffix" nil) ("--print-sysroot-headers-suffix" nil))
     :do ((out-line "") (stop 0)) :doc "an empty line: none")
    ("-print-resource-dir" nil :do (("--print-resource-dir" nil)) :do ((setf (mn say) 4))
     :doc "the directory of xcc's library")
    ("-print-target-triple" nil :do (("--print-target-triple" nil) ("-print-effective-triple" nil)
                                      ("--print-effective-triple" nil))
     :do ((setf (mn say) 1)) :doc "-dumpmachine")

    (:section "The preprocessor")
    ("-D" :both :do (("--define-macro" :long)) :do ((define v 0)) :doc "a macro, 1 where no value is given")
    ("-U" :both :do (("--undefine-macro" :long))
     :do ((bytes-lit defs-byte "#undef ") (defs-st v 0) (defs-byte 10)) :doc "no such macro")
    ("-I" :both :do (("--include-directory" :long)) :do ((list-add 1 v)) :doc "a directory of headers")
    ("-I-" nil :error (("--include-barrier" nil)) :why "GCC took it out for -iquote" :doc "the old form of -iquote")
    ("-iquote" :both :do nil :do ((list-add 6 v)) :doc "a directory of the headers in quotes")
    ("-isystem" :both :do (("-cxx-isystem" :both)) :do ((list-add 2 v)) :doc "a directory of system headers, after -I's")
    ("-idirafter" :both :do (("--include-directory-after" :long)) :do ((list-add 7 v))
     :doc "a directory of headers after all the others")
    ("-iprefix" :both :do (("--include-prefix" :long)) :do ((setf (mn iprefix) v)) :doc "what -iwithprefix starts with")
    ("-iwithprefix" :both :do (("--include-with-prefix" :long) ("--include-with-prefix-after" :long))
     :do ((list-add 7 (st-cat (mn iprefix) v))) :doc "-idirafter, after the prefix")
    ("-iwithprefixbefore" :both :do (("--include-with-prefix-before" :long)) :do ((list-add 1 (st-cat (mn iprefix) v)))
     :doc "-I, after the prefix")
    ("-isysroot" :both :do (("--sysroot" :long)) :do ((setf (mn sysroot) v))
     :doc "a system's root: its usr/include after xcc's headers, its lib and usr/lib after -L's")
    ("-include" :both :do (("--include" :long)) :do ((include-line incl-byte v)) :doc "a file read before the unit")
    ("-imacros" :both :do (("--imacros" :long)) :do ((include-line imac-byte v))
     :doc "a file whose macros alone are read before the unit")
    ("-nostdinc" nil :do (("--no-standard-includes" nil) ("-nostdlibinc" nil) ("-nobuiltininc" nil))
     :do ((setf (pp nostdinc) 1)) :doc "none of xcc's own headers")
    ("-nostdinc++" nil :quiet nil :doc "no C++ headers: a unit finds those of -I and -isystem alone")
    ("-P" nil :do (("--no-line-commands" nil)) :do ((setf (mn no-lines) 1)) :doc "with -E, the text without line markers")
    ("-C" nil :warn (("-CC" nil) ("--comments" nil) ("--comments-in-macros" nil))
     :why "xcc's preprocessor keeps no comments" :doc "with -E, the comments too")
    ("-dM" nil :do nil :do ((setf (mn dump-macros) 1)) :doc "with -E, the macros that stand at the end, and no text")
    ("-dD" nil :do (("-dN" nil)) :do ((setf (mn dump-macros) 2))
     :doc "with -E, the macros that stand at the end, then the text")
    (("-dI" "-dU") nil :warn nil :why "xcc writes the macros with -dM and -dD alone" :doc "with -E, other parts of the directives")
    ("-undef" nil :error nil :why "xcc's own headers need the macros of the target" :doc "no macro of the system's")
    ("-A" :both :error (("--assert" :long)) :why "#assert, which GCC itself warns of" :doc "an assertion of the old preprocessors")
    ("-H" nil :warn (("--trace-includes" nil)) :why "xcc lists the headers with -M alone" :doc "the headers, as they are read")
    ("-trigraphs" nil :error (("--trigraphs" nil)) :why "xcc reads no trigraphs, which C23 took out" :doc "trigraphs")
    ("-ftrigraphs" nil :error nil :key "-trigraphs" :why "xcc reads no trigraphs, which C23 took out" :doc "trigraphs")
    (("-traditional" "-traditional-cpp" "--traditional" "--traditional-cpp" "-ftraditional") nil :error nil
     :why "the preprocessor of before C89" :doc "the preprocessor of before C89")
    ("-fmacro-prefix-map=" :joined :do nil :do ((prefix-map v)) :doc "OLD=NEW: __FILE__ with another start")
    ("-ffile-prefix-map=" :joined :do nil :do ((prefix-map v)) :doc "-fmacro-prefix-map")
    ("-Wp," :joined :do nil :do ((wp-args v)) :doc "the preprocessor's options, a ',' between two")
    ("-Xpreprocessor" :sep :do nil :do ((arg-again v)) :doc "one option of the preprocessor")

    (:section "Dependencies")
    ("-M" nil :do (("--dependencies" nil)) :do ((setf (mn want-m) 1 (mn want-deps) 1)) :doc "the headers of each file, as a rule of make")
    ("-MM" nil :do (("--user-dependencies" nil)) :do ((setf (mn want-m) 1 (mn want-deps) 2)) :doc "-M without the system's headers")
    ("-MD" nil :do (("--write-dependencies" nil)) :do ((setf (mn want-deps) 1) (wp-dep-file)) :doc "-M beside the output")
    ("-MMD" nil :do (("--write-user-dependencies" nil)) :do ((setf (mn want-deps) 2) (wp-dep-file)) :doc "-MM beside the output")
    ("-MP" nil :do nil :do ((setf (mn want-mp) 1)) :doc "a rule without a recipe for each header")
    ("-MF" :both :do nil :do ((setf (mn dep-file) v)) :doc "the file of the rules")
    ("-MT" :both :do nil :do ((dep-target v 0)) :doc "the rules' target")
    ("-MQ" :both :do nil :do ((dep-target v 1)) :doc "the rules' target, quoted for make")
    ("-MG" nil :error (("--print-missing-file-dependencies" nil)) :why "a header that is not there yet stops xcc"
     :doc "a missing header as one to be made")
    ("-MV" nil :warn nil :why "xcc writes the rules for make alone" :doc "the rules for NMake")
    ("-MJ" :both :warn nil :why "xcc writes no compilation database" :doc "an entry of a compilation database")

    (:section "The language")
    ("-std=" :joined :do (("--std" :long)) :do ((set-std v)) :doc "the version of C or C++")
    ("-ansi" nil :do (("--ansi" nil)) :do ((set-std (st-lit "c89"))) :doc "-std=c89")
    ("-fgnuc-version=" :joined :do nil :do ((set-gnuc v))
     :doc "the version of GNU C that __GNUC__ and its like say, A[.B[.C]]; 0 for none of them, which is the default of C")
    ("-fgnu89-inline" nil :do nil :do ((setf (mn ginl) 1)) :undo ((setf (mn ginl) 0)) :doc "inline as GNU C90 has it")
    ("-fpermissive" nil :do nil :do ((setf (mn permissive) 1)) :undo ((setf (mn permissive) 0))
     :doc "implicit int and implicit declarations")
    ("-ffreestanding" nil :do nil :do ((setf (pp freestanding) 1)) :undo ((setf (pp freestanding) 0))
     :doc "a freestanding implementation: __STDC_HOSTED__ is 0")
    ("-fhosted" nil :do nil :do ((setf (pp freestanding) 0)) :undo ((setf (pp freestanding) 1)) :doc "not -ffreestanding")
    ("-funsigned-char" nil :do (("-fno-signed-char" nil)) :do ((setf (mn char-sign) 2)) :undo ((setf (mn char-sign) 1))
     :doc "char is unsigned")
    ("-fsigned-char" nil :do nil :do ((setf (mn char-sign) 1)) :undo ((setf (mn char-sign) 2)) :doc "char is signed")
    ("-fshort-enums" nil :do nil :do ((setf (mn short-enums) 1)) :undo ((setf (mn short-enums) 0))
     :doc "an enumeration takes the least integer type that holds it")
    ("-fpack-struct" nil :do nil :do ((setf (mn pack) 1)) :undo ((setf (mn pack) 0)) :doc "structures without padding")
    ("-fpack-struct=" :joined :do nil :do ((set-pack v)) :doc "structures whose members align to N at most: 1, 2, 4, 8 or 16")
    ("-funsigned-bitfields" nil :error (("-fno-signed-bitfields" nil)) :key "bitfields"
     :why "a plain int bit-field is signed in xcc" :doc "a plain bit-field is unsigned")
    ("-fsigned-bitfields" nil :quiet (("-fno-unsigned-bitfields" nil)) :no :none :key "bitfields" :doc "a plain bit-field is signed")
    ("-fshort-wchar" nil :error nil :unless (= (tg-size-wchar (mn tg)) 2)
     :why "the target's wchar_t has 4 bytes, and its library is made for them" :doc "wchar_t of 2 bytes")
    ("-fshort-double" nil :error nil :why "double of a float's size, which GCC 7 took out" :doc "double of a float's size")
    ("-fsingle-precision-constant" nil :error (("-cl-single-precision-constant" nil))
     :why "a constant without a suffix is a double in xcc" :doc "a constant without a suffix is a float")
    ("-fsso-struct=" :joined :error nil :values ((:quiet "native")) :other :error
     :why "another byte order of the structures" :doc "the byte order of the structures")
    (("-fwritable-strings" "-fvolatile" "-fvolatile-global" "-fvolatile-static" "-fshared-data" "-fpretend-float"
      "-fbounds-safety" "-fblocks" "-fpascal-strings" "-fapple-kext" "-fms-compatibility-version=" "-fmsc-version=")
     nil :error nil :why "a language that xcc does not compile" :doc "the meaning of the program")
    ("-fno-char8_t" nil :error nil :no :none :why "u8 characters are char8_t in xcc's C++" :doc "no char8_t in C++")
    ("-fexec-charset=" :joined :error nil :values ((:quiet "UTF-8" "utf-8" "UTF8" "utf8")) :other :error
     :why "xcc's strings are UTF-8" :doc "the encoding of the strings")
    ("-finput-charset=" :joined :error (("--input-charset=" :joined))
     :values ((:quiet "UTF-8" "utf-8" "UTF8" "utf8" "ASCII" "ascii" "US-ASCII" "us-ascii")) :other :error
     :why "xcc reads UTF-8" :doc "the encoding of the files")
    ("-fwide-exec-charset=" :joined :error nil
     :values ((:quiet "UTF-32" "UTF-32LE" "utf-32" "UCS-4" "UCS-4LE" "WCHAR_T")) :other :error
     :why "xcc's wide strings are UTF-32 (UTF-16 where wchar_t has 2 bytes)" :doc "the encoding of the wide strings")
    (("-fopenmp" "-fopenmp=" "-fopenacc" "-fgnu-tm" "-fcilkplus" "-fsycl" "-fobjc-arc" "-fobjc-gc") nil :error
     (("--openmp" nil)) :why "xcc does not compile its directives or its language" :doc "OpenMP and its like")

    (:section "Warnings")
    ("-w" nil :do (("--no-warnings" nil)) :do ((setf (cw inhibit) 1)) :doc "no warning")
    ("-Werror" nil :do nil :do ((setf (cw werror) 1 (cw noerr) 0))
     :undo ((setf (cw werror) 0 (cw err) 0 (cw noerr) #xFFFFFFFF)) :doc "a warning is an error")
    ("-Werror=" :joined :do nil :do ((warn-error v 1)) :undo ((warn-error v 0)) :doc "one warning is an error")
    ("-Wfatal-errors" nil :quiet nil :doc "one error ends the run: xcc's first always does")
    ("-Wunknown-warning-option" nil :do nil :do ((setf (mn say-unknown) 1)) :undo ((setf (mn say-unknown) 0))
     :doc "a warning for an unknown -Wno-NAME")
    ("-Wpedantic" nil :quiet (("-pedantic" nil) ("--pedantic" nil) ("-pedantic-errors" nil) ("--pedantic-errors" nil)
                               ("-no-pedantic" nil))
     :doc "xcc gives no warnings of extensions")

    (:section "Optimisation")
    ("-O" nil :do (("--optimize" nil) "-O1" "-O2" "-O3" "-Os" "-Oz" "-Og" "-Ofast") :do ((setf (mn no-opt) 0))
     :doc "xcc's optimiser; -Ofast keeps IEEE arithmetic")
    ("-O0" nil :do nil :do ((setf (mn no-opt) 1)) :doc "no optimiser")
    ("-O" :joined :do (("--optimize=" :joined)) :do ((set-olevel v)) :doc "a level above 3 is 3")
    ("-fwrapv" nil :do (("-fno-strict-overflow" nil) ("-fwrapv-pointer" nil)) :undo () :do ()
     :doc "signed arithmetic wraps: it always does in xcc")
    ("-ftrapv" nil :error nil :why "signed arithmetic wraps in xcc" :doc "signed overflow traps")
    (("-frounding-math" "-fsignaling-nans" "-fsignaling-math") nil :warn nil :why "xcc folds constants as in the default environment"
     :doc "no constant folded that the rounding mode or a signalling NaN changes")
    ("-ffp-model=" :joined :warn nil :values ((:quiet "precise" "fast" "aggressive") (:warn "strict"))
     :why "xcc folds constants as in the default environment" :doc "Clang's sets of the floating options")
    ("-ffp-exception-behavior=" :joined :warn nil :values ((:quiet "ignore") (:warn "maytrap" "strict"))
     :why "xcc folds constants as in the default environment" :doc "the exceptions of folded operations")
    ("-ffp-contract=" :joined :quiet nil :values ((:quiet "off" "on" "fast" "fast-honor-pragmas"))
     :doc "xcc never makes a fused operation of two")
    ("-fexcess-precision=" :joined :quiet nil :values ((:quiet "standard" "fast" "16" "none")) :doc "xcc has no excess precision")
    (("-fdenormal-fp-math=" "-fdenormal-fp-math-f32=") :joined :warn nil :values ((:quiet "ieee" "ieee,ieee")) :other :warn
     :why "xcc keeps subnormal numbers" :doc "subnormal numbers as 0")
    ("-fstack-reuse=" :joined :quiet nil :values ((:quiet "all" "named_vars" "none")) :doc "whose stack slots are shared")
    ("-fvisibility=" :joined :quiet nil :values ((:quiet "default" "hidden" "internal" "protected"))
     :doc "no name of a static executable is seen")
    ("-ftls-model=" :joined :quiet nil :values ((:quiet "global-dynamic" "local-dynamic" "initial-exec" "local-exec"))
     :doc "how a thread-local is reached")
    ("-fdiagnostics-color=" :joined :quiet nil :values ((:quiet "auto" "always" "never")) :doc "xcc's messages have no colour")
    (("-flto=" "-flto-partition=" "-fuse-ld=" "--param" "-foffload=" "-fopenmp-version=") :long :quiet nil
     :doc "how another compiler does its work")

    (:section "The code and its ABI")
    ("-fexceptions" nil :do (("-fhandle-exceptions" nil)) :do ((setf (mn exceptions) 1)) :undo ((setf (mn exceptions) 0))
     :doc "unwind tables in a native object for x86-64; C linked by xcc has no unwinder to read any")
    (("-fpcc-struct-return" "-freg-struct-return" "-maix-struct-return" "-msvr4-struct-return") nil :error nil
     :why "another way to return a structure" :doc "how a structure is returned")
    (("-fcall-used-" "-fcall-saved-" "-ffixed-") :joined :error nil :why "another set of registers that a call keeps"
     :doc "a register of other use")
    (("-fxl-pragma-pack" "-fapple-pragma-pack" "-fclang-abi-compat=" "-fvtable-thunks" "-fvtable-thunks=" "-fsquangle"
      "-fhuge-objects" "-fname-mangling-version-" "-fexperimental-relative-c++-abi-vtables")
     nil :error nil :why "another ABI" :doc "an ABI of another compiler")
    (("-fstrict-volatile-bitfields" "-fms-volatile" "-fnon-call-exceptions") nil :warn nil
     :why "xcc reads and writes volatile objects in one way, and takes no signal for an exception"
     :doc "the accesses of volatile objects, and traps as exceptions")
    ("-fno-strict-float-cast-overflow" nil :warn nil :no :none :why "a cast out of range gives what the CPU gives"
     :doc "casts out of range give the nearest integer")
    ("-ffp-eval-method=" :joined :error nil :values ((:quiet "source") (:error "double" "extended"))
     :why "xcc evaluates each operation in its own type" :doc "the precision of the operations")
    ("-fleading-underscore" nil :error nil :why "other names in the objects" :doc "a '_' before each name")
    (("-finstrument-functions" "-finstrument-functions-after-inlining" "-finstrument-function-entry-bare"
      "-fpatchable-function-entry=" "-fplugin=" "-fpass-plugin=" "-fropi" "-frwpi" "-fsplit-stack" "-finstrument-functions-once"
      "-ftrap-function=" "-ftrapv-handler=" "-fdirectives-only" "-frewrite-includes" "-frewrite-imports" "-fptrauth-calls"
      "-fptrauth-returns" "-fptrauth-intrinsics" "-fptrauth-auth-traps" "-fptrauth-block-descriptor-pointers"
      "-fptrauth-elf-got" "-fptrauth-function-pointer-type-discrimination" "-fptrauth-indirect-gotos" "-fptrauth-init-fini"
      "-fptrauth-init-fini-address-discrimination" "-fptrauth-objc-class-ro" "-fptrauth-objc-interface-sel" "-fptrauth-objc-isa"
      "-fptrauth-type-info-vtable-pointer-discrimination" "-fptrauth-vtable-pointer-address-discrimination"
      "-fptrauth-vtable-pointer-type-discrimination" "-fptrauth-vtt-vtable-pointer-discrimination" "-mfentry" "-mnop-mcount" "-mrecord-mcount")
     nil :error nil :why "code that xcc does not make" :doc "code that calls a tool's own functions, or is placed by one")
    (("-fprefix-function-name" "-fcheck-memory-usage" "-fcheck-pointer-bounds" "-fmudflap" "-fmudflapth" "-fmudflapir")
     nil :warn nil :why "checks that GCC itself took out" :doc "checks of GCC's past")
    (("-pg" "-p" "-a" "-ax" "--coverage" "-coverage" "--profile" "-fprofile" "-fprofile-arcs" "-ftest-coverage"
      "-fcondition-coverage" "-fpath-coverage" "-fcoverage-mapping" "-fcoverage-mcdc" "-fprofile-generate"
      "-fprofile-generate=" "-fprofile-instr-generate" "-fprofile-instr-generate=" "-fcs-profile-generate"
      "-fcs-profile-generate=" "-fcreate-profile" "-fmemory-profile" "-fmemory-profile=" "-fxray-instrument"
      "-fstack-usage" "-fcallgraph-info" "-fcallgraph-info=")
     nil :warn nil :why "the program or the compiler writes no profile, coverage or stack data" :doc "profiles and coverage")

    (:section "Checks and hardening")
    ("-fsanitize=" :joined :do nil :do ((sanitize v 1)) :undo ((sanitize v 0))
     :doc "checks of the running program: an error while any is asked for, since xcc makes none")
    (("-fstack-protector" "-fstack-protector-strong" "-fstack-protector-all" "-fstack-protector-explicit") nil :warn
     nil :key "-fstack-protector" :why "xcc puts no canary in a frame" :doc "a canary in the frames")
    ("-fcf-protection" nil :warn nil :why "xcc marks no target of a branch" :doc "marked targets of the indirect branches")
    ("-fcf-protection=" :joined :warn nil :key "-fcf-protection"
     :values ((:warn "full" "branch" "return" "check") (:quiet "none"))
     :why "xcc marks no target of a branch" :doc "marked targets of the indirect branches")
    ("-mbranch-protection=" :joined :warn nil :values ((:quiet "none")) :other :warn
     :why "xcc marks no target of a branch" :doc "AArch64's marked targets and signed returns")
    (("-fstack-clash-protection" "-fstack-check" "-fstack-check=" "-mstack-arg-probe") nil :warn nil
     :why "xcc probes no page of a large frame" :doc "a probe of each page of a frame")
    (("-fstack-limit-register=" "-fstack-limit-symbol=") :joined :warn nil :key "stack-limit"
     :why "xcc checks no limit of the stack" :doc "a limit of the stack")
    ("-fno-stack-limit" nil :quiet nil :no :none :key "stack-limit" :doc "no limit of the stack")
    ("-ftrivial-auto-var-init=" :joined :warn nil :values ((:warn "zero" "pattern") (:quiet "uninitialized"))
     :why "xcc leaves a local variable as it finds it" :doc "a value in each local variable")
    ("-fzero-call-used-regs=" :joined :warn nil :other :warn :values ((:quiet "skip"))
     :why "xcc clears no register at a return" :doc "cleared registers at a return")
    (("-fhardened" "-fharden-compares" "-fharden-conditional-branches" "-fharden-control-flow-redundancy"
      "-mspeculative-load-hardening" "-mlvi-hardening" "-mlvi-cfi" "-mseses" "-mretpoline" "-mretpoline-external-thunk" "-mtrack-speculation"
      "-mmitigate-rop" "-mshstk" "-mcet-switch" "-mindirect-branch-register" "-fsanitize-coverage=" "-fvtable-verify="
      "-fstrub=" "-frandomize-layout-seed=" "-frandomize-layout-seed-file=")
     nil :warn nil :why "xcc makes no such check or barrier" :doc "other hardening")
    (("-mindirect-branch=" "-mfunction-return=" "-mharden-sls=") :joined :warn nil :values ((:quiet "keep" "none")) :other :warn
     :why "xcc makes no such barrier" :doc "barriers against speculation")
    (("-specs=" "--specs") :long :warn nil :why "xcc has no specs" :doc "a file of GCC's spec strings")

    (:section "The machine")
    ;; THE WIDTHS: an option that chooses a target by its width is an entry of this kind. -m1, -m8, -m16, -m24,
    ;; -m31 and their like go here, one each: (setf (mn tg) +tg-...+ (mn target-given) 1).
    ("-m64" nil :do nil :do ((setf (mn target-given) 1 (mn tg) +tg-x86-64+)) :no :none :key "width" :doc "x86_64-sysv")
    ("-m32" nil :do nil :do ((setf (mn target-given) 1 (mn tg) +tg-i386+)) :no :none :key "width" :doc "i386-sysv")
    ("-mx32" nil :error nil :no :none :key "width" :why "xcc has no target of x86-64 with pointers of 32 bits"
     :doc "x86-64 with pointers of 32 bits")
    ;; THE LONG DOUBLES: -mlong-double-64, -80 and -128 go here, with :key "long-double" so that the last counts.
    ("-march=" :joined :do nil :do ((setf (mn march-given) v)) :doc "the CPU whose instructions may be used")
    ("-mcpu=" :joined :do nil :do ((setf (mn mcpu-given) v)) :doc "-march= on x86; elsewhere the core of -mtune=")
    ("-mtune=" :joined :do nil :do ((setf (mn mtune-given) v)) :doc "the CPU whose costs count")
    ("-mfpmath=" :joined :quiet nil :values ((:quiet "sse") (:error "387" "sse,387" "sse+387" "387,sse" "387+sse" "both"))
     :why "xcc's floating operations have no excess precision" :doc "the unit of the floating operations")
    ("-mabi=" :joined :error nil :values ((:quiet "sysv")) :other :error :why "another ABI is another target (-t)" :doc "the ABI")
    ("-masm=" :joined :quiet nil :values ((:quiet "att") (:error "intel")) :why "xcc reads inline assembly in AT&T's syntax"
     :doc "the syntax of inline assembly")
    ("-mintel-syntax" nil :error nil :why "xcc reads inline assembly in AT&T's syntax" :doc "the syntax of inline assembly")
    ("-mcmodel=" :joined :quiet nil :values ((:quiet "small" "medium" "large") (:error "kernel" "tiny"))
     :why "an address of a kernel's" :doc "how far the code and the data may be")
    ("-mno-red-zone" nil :warn nil :no :quiet :why "cbcaot's frames may use the red zone of the ABI"
     :doc "nothing below the stack pointer")
    ("-mred-zone" nil :quiet nil :no :none :key "-mno-red-zone" :doc "the ABI's red zone")
    (("-mhard-float" "-m80387" "-mfp-ret-in-387") nil :quiet nil :no :none :doc "code with the floating registers")
    (("-mregparm=" "-mrtd" "-msseregparm" "-miamcu" "-mms-bitfields" "-malign-double" "-mpreferred-stack-boundary="
      "-mincoming-stack-boundary=" "-mvect8-ret-in-mem" "-m96bit-long-double" "-mstructure-size-boundary=")
     nil :error nil :why "another ABI" :doc "the ABI of the calls and of the structures")
    (("-msoft-float" "-mgeneral-regs-only" "-mno-hard-float" "-mno-80387" "-mno-fp-ret-in-387") nil :error nil
     :no :quiet :why "cbcaot's code uses the floating registers" :doc "code without the floating registers")
    (("-mpc32" "-mpc64" "-mdaz-ftz") nil :error nil :why "another state of the floating unit at the start"
     :doc "the floating unit's state at the start")
    (("-municode" "-mdll" "-mwindows") nil :error nil :link t :why "another start of a Windows program"
     :doc "MinGW's kinds of a program")

    (:section "The link")
    ("-L" :both :do (("--library-directory" :long)) :do ((list-add 3 v)) :doc "a directory of libraries")
    ("-l" :both :do nil :do ((list-add 4 v)) :doc "a library")
    ("-nostdlib" nil :do (("--no-standard-libraries" nil)) :do ((setf (mn no-libc) 1 (mn no-start) 1))
     :doc "neither xcc's library nor its start")
    ("-nodefaultlibs" nil :do (("-nolibc" nil)) :do ((setf (mn no-libc) 1)) :doc "not xcc's library")
    ("-nostartfiles" nil :do nil :do ((setf (mn no-start) 1)) :doc "not xcc's start")
    ("-pthread" nil :do nil :do ((define (st-lit "_REENTRANT") 0)) :doc "_REENTRANT; the library has the threads")
    ("-Wl," :joined :do nil :do ((ld-args v)) :doc "the linker's options, a ',' between two (the table of them is below)")
    ("-Xlinker" :sep :do (("--for-linker" :long)) :do ((list-add 8 v)) :doc "one option of the linker")
    ("-z" :sep :do nil :do ((list-add 8 (st-lit "-z")) (list-add 8 v)) :doc "-Wl,-z")
    (("-T" "-u" "-e") :both :do (("--entry" :long) ("--force-link" :long))
     :do ((list-add 8 h) (when (= joined 0) (list-add 8 v))) :doc "-Wl, of the same name")
    ("-B" :both :quiet (("--prefix" :long)) :doc "where a compiler's programs are: --cbcaot and --libc-dir say it to xcc")
    (("-dumpbase" "-dumpbase-ext" "-dumpdir" "--dumpbase" "--dumpbase-ext" "--dumpdir") :sep :quiet nil :no :none
     :doc "the names of files that xcc does not write")
    ("-s" nil :quiet nil :doc "no symbols: the executable has none to take out")
    ("-Wa," :joined :do (("--for-assembler" :long)) :do ((as-args v)) :doc "the assembler's options: there is no assembler")
    ("-Xassembler" :sep :do nil :do ((as-args v)) :doc "one option of the assembler")
    ("-Xclang" :sep :do nil :do ((arg-again v)) :doc "an option of Clang's compiler, read as one of xcc's")
    ("-mllvm" :sep :quiet nil :doc "an option of LLVM's")
    (("-framework" "-weak_framework" "-bundle_loader" "-install_name" "-compatibility_version" "-current_version" "-arch"
      "-exported_symbols_list" "-undefined" "-umbrella" "-seg1addr" "-image_base")
     :sep :error nil :why "an option of Apple's compiler or linker" :doc "Apple's")
    (("-dynamiclib" "-bundle" "-flat_namespace" "-all_load") nil :error nil :link t :why "an option of Apple's linker" :doc "Apple's")
    ("-wrapper" :sep :error nil :why "xcc runs no programs of GCC's" :doc "a program around each step")
    ("-include-pch" :sep :error nil :why "a precompiled header of another compiler" :doc "a precompiled header")

    (:section "xcc's own")
    ("-t" :sep :do nil :do ((set-target v)) :doc "the target (--targets)")
    ("--target=" :joined :do (("-target" :sep) ("--target" :sep)) :do ((set-triple v)) :doc "the target, by Clang's triple or xcc's name")
    ("--targets" nil :do (("-print-targets" nil) ("--print-targets" nil))
     :do ((setf (tx nout) 0)
          (dotimes (k +ntargets+) (out-target-name k) (out-byte 10))
          (write-out-stdout)
          (stop 0))
     :doc "the names of the targets")
    ("--os" :long :do nil :do ((set-os v))
     :doc "the system that the program is for, as src/os describes it: none, linux, macos, windows, freebsd, orbis, ...")
    ("--host-cpu" nil :do nil :do ((say-host-cpu)) :doc "this machine's CPU")
    ("--tree" nil :do nil :do ((setf (mn want-tree) 1)) :doc "the syntax tree")
    ("--bitcode" nil :do nil :do ((setf (mn want-code) 1)) :doc "the bitcode, as text")
    ("--lisp" nil :do nil :do ((setf (mn want-code) 2)) :doc "the bitcode, as Lisp")
    ("--frame" nil :do nil :do ((setf (mn frame-only) 1)) :doc "the frames alone")
    ("-k" nil :do nil :do ((setf (mn keep-going) 1)) :doc "past a function that does not lower")
    ("--image" :sep :do nil :do ((setf (mn image-file) v)) :doc "the bitcode's image")
    ("--exe" :sep :do nil :do ((setf (mn exe-file) v) (when (= (mn want-code) 0) (setf (mn want-code) 1)))
     :doc "the image as a program of the bitcode")
    ("--native" nil :do nil :do ((setf (mn native-memory) 1)) :doc "the host's memory and its C library")
    ("--standalone" nil :do nil :do ((setf (mn standalone) 1)) :doc "cbcaot --standalone")
    ("--aot-shared" nil :do nil :do ((setf (mn aot-shared) 1)) :doc "cbcaot --shared")
    ("--syslib" nil :do nil :do ((setf (mn syslib) 1))
     :doc "the headers and functions of the target's system (src/os) beside the C standard's")
    ("--no-syslib" nil :do nil :do ((setf (mn syslib) 0)) :doc "the C standard's library alone, which is the default")
    ("--own-libc" nil :do nil :do ((setf (mn own-libc) 1)) :doc "xcc's library beside the shared ones")
    ("--tu-obj" nil :do nil :do ((setf (mn tu-obj) 1)) :doc "with -c, a native object")
    ("--tu-image" nil :do nil :do ((setf (mn tu-obj) 1 (mn tu-image) 1))
     :doc "with -c, the bitcode that cbcaot --tu-obj makes the native object of, for any target")
    ("--cbcaot" :sep :do nil :do ((setf (mn cbcaot) v)) :doc "the path of cbcaot")
    ("--cbcaot-a64" :sep :do nil :do ((setf (mn cbcaot-a64) v)) :doc "the path of cbcaot_a64")
    ("--cbcaot-mop" :sep :do nil :do ((setf (mn cbcaot-mop) v)) :doc "the path of cbcaot_mop")
    ("--libc-dir" :sep :do nil :do ((setf (mn libc-given) v)) :doc "the directory of xcc's library")
    ("--base" :sep :do nil :do ((setf (mn base) (strtoull0 v))) :doc "the address of the image")
    ("--min-base" :long :do nil :do ((setf (mn min-base) (strtoull0 v))) :doc "the least address of the program")))

;; The warnings that xcc gives (tools/xcc/README.md, "Warnings"), without their "-W": the name and the bits of its
;; warnings. -Wall and -Wextra are sets of them. Every other name of GCC's and Clang's is in optnames.lisp.
(defparameter *opts-warn*
  '(("all" 109) ("everything" 383) ("extra" 2) ("unused" 15) ("unused-variable" 1) ("unused-parameter" 2) ("unused-function" 4)
    ("unused-but-set-variable" 8) ("conversion" 16) ("overflow" 32) ("return-type" 64) ("local-alignment" 256)))

;; The features of an x86 CPU ([GCC16-MANUAL], "x86 Options"): the option, xcc's feature (cpu.lisp's *feats*), and
;; the options that it asks for. -mno-NAME takes away the feature and what asks for it.
(defparameter *opts-feat*
  '(("-mmmx" "mmx") ("-mfxsr" "fxsr") ("-msse" "sse" "-mmmx") ("-msse2" "sse2" "-msse") ("-msse3" "sse3" "-msse2")
    ("-mssse3" "ssse3" "-msse3") ("-msse4.1" "sse4-1" "-mssse3") ("-msse4.2" "sse4-2" "-msse4.1" "-mpopcnt")
    ("-msse4" "sse4-2" "-msse4.1" "-mpopcnt")
    ("-msse4a" "sse4a" "-msse3") ("-mabm" "lzcnt" "-mpopcnt") ("-mpopcnt" "popcnt") ("-maes" "aes" "-msse2") ("-mpclmul" "pclmulqdq" "-msse2")
    ("-msha" "sha" "-msse2") ("-mgfni" "gfni" "-msse2") ("-mxsave" "xsave") ("-mavx" "avx" "-msse4.2" "-mxsave")
    ("-mavx2" "avx2" "-mavx") ("-mf16c" "f16c" "-mavx") ("-mfma" "fma" "-mavx") ("-mvaes" "vaes" "-mavx" "-maes")
    ("-mvpclmulqdq" "vpclmulqdq" "-mavx" "-mpclmul") ("-mavx512f" "avx512f" "-mavx2" "-mfma" "-mf16c")
    ("-mavx512dq" "avx512dq" "-mavx512f") ("-mavx512cd" "avx512cd" "-mavx512f") ("-mavx512bw" "avx512bw" "-mavx512f")
    ("-mavx512vl" "avx512vl" "-mavx512f") ("-mavx512vbmi" "avx512vbmi" "-mavx512bw")
    ("-mavx512vbmi2" "avx512vbmi2" "-mavx512bw") ("-mavx512vnni" "avx512vnni" "-mavx512f")
    ("-mavx512bitalg" "avx512bitalg" "-mavx512bw") ("-mavx512vpopcntdq" "avx512vpopcntdq" "-mavx512f")
    ("-mavxvnni" "avx-vnni" "-mavx2") ("-mavxifma" "avx-ifma" "-mavx2") ("-mavxvnniint8" "avx-vnni-int8" "-mavx2")
    ("-mavxvnniint16" "avx-vnni-int16" "-mavx2") ("-mbmi" "bmi1") ("-mbmi2" "bmi2") ("-mlzcnt" "lzcnt")
    ("-mmovbe" "movbe") ("-madx" "adx") ("-mrdrnd" "rdrand") ("-mrdseed" "rdseed") ("-mcx16" "cx16")
    ("-mclwb" "clwb") ("-mrtm" "rtm") ("-mhle" "hle") ("-mwaitpkg" "waitpkg") ("-mrdpid" "rdpid")
    ("-mcldemote" "cldemote") ("-mmovdiri" "movdiri") ("-mserialize" "serialize") ("-msahf" "sahf")
    ("-mprfchw" "prefetchw") ("-mmwaitx" "mwaitx") ("-m3dnow" "3dnow" "-mmmx") ("-m3dnowa" "3dnow-a" "-m3dnow")))

;; The linker's options (-Wl, and -Xlinker; [LD-MANUAL]). One that is written with one '-' is found with two also.
(defparameter *opts-ld*
  '((:section "The linker's options (-Wl, and -Xlinker)")
    ("--stack" :long :do nil :do ((setf (mn stack-flag) (st-cat (st-lit "-Wl,--stack,") v))) :doc "a Windows program's stack, in bytes")
    ("-L" :both :do (("--library-path" :long)) :do ((list-add 3 v)) :doc "a directory of libraries")
    ("-l" :both :do (("--library" :long)) :do ((list-add 4 v)) :doc "a library")
    ("-static" nil :do (("-Bstatic" nil) ("-dn" nil) ("-non_shared" nil)) :do () :doc "xcc finds a static library first")
    (("--as-needed" "--no-as-needed" "--gc-sections" "--no-gc-sections" "--print-gc-sections" "--start-group" "--end-group"
      "-(" "-)" "--build-id" "--no-undefined" "--no-allow-shlib-undefined" "--allow-shlib-undefined" "--fatal-warnings"
      "--no-fatal-warnings" "--warn-common" "--warn-once" "--warn-shared-textrel" "--warn-unresolved-symbols"
      "--no-warn-mismatch" "--no-warnings" "--no-warn-rwx-segments" "--warn-rwx-segments" "--no-warn-execstack"
      "--warn-execstack" "--relax" "--no-relax" "--eh-frame-hdr" "--no-eh-frame-hdr" "--ld-generated-unwind-info"
      "--no-keep-memory" "--reduce-memory-overheads" "--no-copy-dt-needed-entries" "--copy-dt-needed-entries"
      "--no-add-needed" "--add-needed" "--enable-new-dtags" "--disable-new-dtags" "-Bdynamic" "-Bsymbolic"
      "-Bsymbolic-functions" "-dy" "-call_shared" "--strip-all" "-s" "--strip-debug" "-S" "--discard-all" "-x"
      "--discard-locals" "-X" "-n" "-N" "--nmagic" "--omagic" "--no-omagic" "-g" "-t" "--trace" "-v" "--verbose" "--stats"
      "--demangle" "--no-demangle" "-q" "--sort-common" "--no-whole-archive" "--no-gnu-unique" "--threads" "--no-threads"
      "--no-pie" "--no-dynamic-linker" "--nxcompat" "--dynamicbase" "--high-entropy-va" "--no-seh" "--large-address-aware"
      "--tsaware" "--disable-auto-import" "--enable-auto-import" "--enable-stdcall-fixup" "--kill-at" "-dead_strip"
      "-dead_strip_dylibs" "-search_paths_first" "-headerpad_max_install_names" "-no_warn_duplicate_libraries"
      "--no-rosegment" "--no-insert-timestamp")
     nil :quiet nil :doc "how the link is done, or what a static executable has no use for")
    (("--build-id=" "--hash-style=" "--sort-common=" "--sort-section=" "--compress-debug-sections=" "--threads=" "--icf="
      "--color-diagnostics=" "--demangle=" "--plugin-opt=" "-plugin-opt=" "--thinlto-cache-dir=" "--lto-partitions=" "-O")
     :joined :quiet nil :doc "how the link is done")
    (("-soname" "--version-script" "--dynamic-list" "--exclude-libs" "--dynamic-linker" "-rpath-link" "--hash-style" "--sysroot"
      "--plugin" "--out-implib" "--hash-size" "--version-exports-section")
     :long :quiet (("-h" :both) ("-I" :both) ("-m" :both)) :doc "what a static executable has no use for")
    (("--export-dynamic" "-export-dynamic" "-E" "-export_dynamic") nil :warn nil :why "the executable has no names for a dynamic loader"
     :doc "the executable's names for dlsym")
    (("-rpath" "--enable-runtime-pseudo-reloc") :long :warn (("-R" :both)) :why "the executable keeps no path of its libraries"
     :doc "where the program finds its shared libraries")
    (("-pie" "--pic-executable") nil :warn nil :why "cbcaot's executable is at the image's base" :doc "an executable at any address")
    (("-Map" "--dependency-file" "--cref") :long :warn nil :why "xcc writes no map of the link" :doc "a map of the link")
    (("--major-os-version" "--minor-os-version" "--major-subsystem-version" "--minor-subsystem-version" "--subsystem"
      "--image-base" "--heap" "--section-alignment" "--file-alignment")
     :long :warn nil :why "cbcaot writes this field of the header by itself" :doc "fields of a Windows program's header")
    ("-z" :sep :do nil :do ((ld-keyword v)) :doc "a keyword of the linker:")
    (("-z=relro" "-z=norelro" "-z=now" "-z=lazy" "-z=noexecstack" "-z=defs" "-z=undefs" "-z=nodlopen" "-z=nodelete" "-z=origin"
      "-z=text" "-z=notext" "-z=combreloc" "-z=nocombreloc" "-z=initfirst" "-z=interpose" "-z=nocopyreloc" "-z=separate-code"
      "-z=noseparate-code" "-z=ibt" "-z=shstk" "-z=cet-report=none" "-z=cet-report=warning" "-z=pack-relative-relocs"
      "-z=nostart-stop-gc" "-z=start-stop-gc" "-z=unique-symbol" "-z=nognustack" "-z=rodynamic" "-z=retpolineplt")
     nil :quiet nil :doc "without a use in a static executable")
    (("-z=max-page-size=" "-z=common-page-size=" "-z=start-stop-visibility=") :joined :quiet nil :doc "the pages of the file")
    (("-z=execstack" "-z=muldefs") nil :error nil :why "another program" :doc "a stack that runs code; names of two definitions")
    ("-z=stack-size=" :joined :warn nil :why "the system gives the stack its size" :doc "the stack's size")
    (("-T" "-e" "-u" "-o" "-b" "-A" "-Ttext" "-Tdata" "-Tbss") :both :error
     (("--script" :long) ("--entry" :long) ("--undefined" :long) ("--output" :long) ("--format" :long) ("-Ttext=" :joined)
      ("-Tdata=" :joined) ("-Tbss=" :joined))
     :why "cbcaot lays the executable out by itself" :doc "the layout and the entry of the executable")
    (("--defsym" "--wrap" "--section-start" "--unresolved-symbols" "--retain-symbols-file" "--just-symbols" "--require-defined"
      "-undefined" "-exported_symbols_list" "-install_name" "-sectcreate")
     :long :error nil :why "xcc's link has no such step" :doc "other names or places in the link")
    (("--whole-archive" "--allow-multiple-definition" "--emit-relocs" "-shared" "-r" "-i" "--relocatable" "-Ur" "--oformat=binary"
      "-force_load" "-all_load" "-dylib" "--dll")
     nil :error nil :why "another result than a static executable of the members that it needs" :doc "another kind of link")))

;; The assembler's options (-Wa, and -Xassembler): no assembler runs, so those that only tune one are taken.
(defparameter *opts-as*
  '((:section "The assembler's options (-Wa, and -Xassembler)")
    (("--noexecstack" "--fatal-warnings" "--no-warn" "-W" "--warn" "--no-pad-sections" "-g" "--gdwarf-2" "--gdwarf-3"
      "--gdwarf-4" "--gdwarf-5" "--gstabs" "-L" "--keep-locals" "-R" "-Qy" "-Qn" "-s" "-O" "-O2" "-mbig-obj" "--divide" "-v" "-Z"
      "--reduce-memory-overheads" "-mimplicit-it=thumb" "-mimplicit-it=always" "--generate-missing-build-notes=yes"
      "--generate-missing-build-notes=no")
     nil :quiet nil :doc "how the assembler works")
    (("--compress-debug-sections=" "-mrelax-relocations=" "-mtune=" "-march=" "-msse2avx" "-I" "--debug-prefix-map=" "--defsym=" "-a"
      "-mx86-used-note=" "-mbranches-within-32B-boundaries")
     :maybe :quiet nil :doc "what no assembly of xcc's reads")
    (("--execstack" "--32" "--64" "--x32") nil :warn nil :why "no assembler runs" :doc "another object")))
)
