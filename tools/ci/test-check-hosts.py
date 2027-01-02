#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/ci/check-hosts.py (test ci_check_hosts)."""

import importlib.util
import sys
import tempfile
from pathlib import Path

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('check_hosts', HERE / 'check-hosts.py')
checker = importlib.util.module_from_spec(spec)
spec.loader.exec_module(checker)

LAYER = '''(in-package :core)
;; (defhost-body host-in-a-comment () 0)
(defhost-bodies ("HOST-GPU") :signed -1 :unsigned 0)
(defhost-body present:host-clock () *clock*)
'''
GPU_C = 'int CTIL_N(host_gpu_open)(int (*f)(void))\n{\n\treturn f();\n}\n'
UNIX_C = '''/* uint64_t CTIL_N(host_clock)(void) { } */
uint64_t CTIL_N(host_clock)(void);
uint64_t CTIL_N(host_clock_real)(void)
{
	return CTIL_N(host_clock)() + 1;
}
'''
ROW = {'src/hostisa/x.lisp': {'not': ('gpu',)}}
BESIDE = {'src/hostisa/x.lisp': {'beside': ('unix',), 'off': 'LISP'}}
TREE = {'src/hostisa/x.lisp': LAYER, 'tools/ctil/resolute/gpu/gpu.c': GPU_C, 'tools/ctil/resolute/unix/unix.c': UNIX_C}
# a recompiler that asks for two host functions, on two systems: unix has both, and the console answers one in Lisp and includes the C of the other
CMAKE = 'xspe_platform(unix DOC "a")\nxspe_platform(unix/app DOC "b")\nxspe_platform(console DOC "c")\n'
ASKS = '(defhost host-keep () u32 0)\n(defhost host-clock () u64 0)\n(defun take () "not host-text" (host-keep) (host-clock)) ; not host-note\n'
KEEP_C = 'static const char all[] = "*/*";\nuint32_t CTIL_N(host_keep)(void)\n{\n\treturn 1;\n}\n/* */\n'
CLOCK_C = 'uint64_t CTIL_N(host_clock)(void) { return 1; }\n'
CONSOLE = '(defhost-body host-clock () 1)\n'
KITS = {
    'cmake/platforms.cmake': CMAKE,
    'src/rec/hosts.lisp': ASKS,
    'src/core/text.lisp': '(defhost host-text () u32 0)\n(defhost host-note () u32 0)\n',
    'src/hostisa/platform/consolebody.lisp': CONSOLE,
    'tools/ctil/resolute/unix/unix.c': KEEP_C + CLOCK_C,
    'tools/ctil/resolute/console/con.c': '#include "../common/keep.h"\n',
    'tools/ctil/resolute/common/keep.h': KEEP_C,
}
SYSTEMS = {'unix': ('unix', None), 'console': ('console', 'consolebody')}
NO_KEEP = {'tools/ctil/resolute/common/keep.h': 'uint32_t CTIL_N(host_keep)(void);\n'}
TABLES = {
    'src/rec/kept.lisp': '(define-valloc :variables (*kept*))\n',
    'tools/ctil/resolute/unix/unix.c': KEEP_C + CLOCK_C + 'void *CTIL_N(valloc)(size_t n) { return calloc(1, n); }\n',
}
# the blocks of a declared unit: a macro writes their host function by the unit's name, and a unit that is no processor has none
UNIT = {
    'src/rec/unitrec.lisp': "`((defhost host-code-run-unit ((entry u32)) u32 0)\n  (host-code-run-unit entry))\n",
    'src/sys/units.lisp': '(defunit draw\n  :role :draw)\n\n(defunit vec ; its program\n  :isa isa::vec :step vec-step)\n\n(defunit sound\n  :role :mix)\n',
}
RUN_VEC = {'tools/ctil/resolute/unix/unix.c': KEEP_C + CLOCK_C + 'uint32_t CTIL_N(host_code_run_vec)(uint32_t entry) { return entry; }\n'}


def said_of_systems(files, systems, lacks):
    return said({**KITS, **files}, None, lambda root: checker.check_platforms(root, systems, lacks))


def said(files, replaces, check=None):
    with tempfile.TemporaryDirectory() as td:
        root = Path(td)
        for rel, text in {**TREE, **files}.items():
            (root / rel).parent.mkdir(parents=True, exist_ok=True)
            (root / rel).write_text(text, encoding='utf-8')
        return check(root) if check else checker.check(root, replaces)


def main():
    both = 'uint64_t CTIL_N(host_clock)(void)\n{\n\treturn 0;\n}\n'
    off = '#ifndef LISP\n' + '#if X\n' + both + '#endif\n#endif\n'
    guarded = '#ifndef CTIL_HOST_BODY_HOST_CLOCK\nuint64_t CTIL_N(host_clock)(void)\n{\n\treturn 0;\n}\n#endif\n'
    wrong_guard = '#ifndef CTIL_HOST_BODY_HOST_OTHER\nuint64_t CTIL_N(host_clock)(void)\n{\n\treturn 0;\n}\n#endif\n'
    if_layer = LAYER + '(defhost-if "HOST-FLAG" () 0)\n'
    flag_c = 'int CTIL_N(host_flag)(void)\n{\n\treturn 0;\n}\n'
    cases = (
        # name, files changed, rows, what each line said must have
        ('clean: declared, called or in a comment is no definition', {}, ROW, ()),
        ('clean: guarded standalone fallback matching CTIL_HOST_BODY_<NAME>',
         {'tools/ctil/resolute/unix/unix.c': UNIX_C + guarded}, ROW, ()),
        ('wrong guard name still refused',
         {'tools/ctil/resolute/unix/unix.c': UNIX_C + wrong_guard}, ROW,
         ('unix/unix.c:8: host_clock is answered by src/hostisa/x.lisp',)),
        ('defhost-if and unguarded C refused',
         {'src/hostisa/x.lisp': if_layer, 'tools/ctil/resolute/unix/unix.c': UNIX_C + flag_c}, ROW,
         ('unix/unix.c:7: host_flag is answered by src/hostisa/x.lisp',)),
        ('a body by name and C', {'tools/ctil/resolute/unix/unix.c': UNIX_C + both}, ROW,
         ('unix/unix.c:7: host_clock is answered by src/hostisa/x.lisp',)),
        ('a body by the rule and C', {'tools/ctil/resolute/dos/dos.c': GPU_C}, ROW, ('dos/dos.c:1: host_gpu_open',)),
        ('the replaced resolute is not beside it', {}, {'src/hostisa/x.lisp': {'not': ()}}, ('gpu/gpu.c:1: host_gpu_open',)),
        ('another system has the function in C', {'tools/ctil/resolute/dos/dos.c': both}, BESIDE, ()),
        ('its own has it too', {'tools/ctil/resolute/unix/unix.c': UNIX_C + both}, BESIDE, ('unix/unix.c:7: host_clock',)),
        ('left out by the macro', {'tools/ctil/resolute/unix/unix.c': UNIX_C + off}, BESIDE, ()),
        ('left out by one of several macros', {'tools/ctil/resolute/unix/unix.c': UNIX_C + off},
         {'src/hostisa/x.lisp': {'beside': ('unix',), 'off': ('OTHER', 'LISP')}}, ()),
        ('left in by the macro', {'tools/ctil/resolute/unix/unix.c': UNIX_C + off.replace('ifndef', 'ifdef')}, BESIDE,
         ('unix/unix.c:9: host_clock',)),
        ('the other side of an #else', {'tools/ctil/resolute/unix/unix.c': UNIX_C + '#ifdef LISP\n#if X\n#endif\n#else\n'
                                        + both + '#endif\n'}, BESIDE, ()),
        ('a layer with no row', {}, {}, ('src/hostisa/x.lisp: a host layer with no row',)),
        ('a row with no layer', {}, {**ROW, 'src/hostisa/y.lisp': {'not': ()}}, ('names src/hostisa/y.lisp',)),
        ('a row with no resolute', {}, {'src/hostisa/x.lisp': {'not': ('gpu', 'gone')}}, ('no tools/ctil/resolute/gone',)),
    )
    lack = ((('host_keep',), ('console',), 'of a kind'),)
    systems = (
        # name, files changed, systems, rows of what one lacks, what each line said must have
        ('every system has what the recompiler asks for', {}, SYSTEMS, (), ()),
        ('a console has only the declaration', NO_KEEP, SYSTEMS, (), ('src/rec/hosts.lisp: no C of XSPE_PLATFORM=console (tools/ctil/resolute/console) has host_keep',)),
        ('and says so', NO_KEEP, SYSTEMS, lack, ()),
        ('it says so and has it', {}, SYSTEMS, lack, ('LACKS says that console has no host_keep, and it has',)),
        ('a row of a name that nobody asks for', {}, SYSTEMS, ((('host_text',), ('unix',), 'x'),), ('LACKS names host_text',)),
        ("no memory for a DEFINE-VALLOC's tables", TABLES, SYSTEMS, (), ('src/rec/kept.lisp: no C of XSPE_PLATFORM=console (tools/ctil/resolute/console) has valloc',)),
        ("a unit's blocks, by the unit's name", {**UNIT, **RUN_VEC}, {'unix': SYSTEMS['unix']}, (), ('XSPE_PLATFORM=console (cmake/platforms.cmake) has no row',)),
        ("a unit's blocks, and no C by its name", {**UNIT, **RUN_VEC}, SYSTEMS, (), ('src/rec/unitrec.lisp: no C of XSPE_PLATFORM=console (tools/ctil/resolute/console) has host_code_run_vec',)),
        ('a system with no row', {}, {'unix': SYSTEMS['unix']}, (), ('XSPE_PLATFORM=console (cmake/platforms.cmake) has no row',)),
        ('a row with no system', {'cmake/platforms.cmake': CMAKE.replace('xspe_platform(console', '# ')}, SYSTEMS, (), ('PLATFORMS names console',)),
    )
    fails = 0
    cases = [(name, said(files, rows), wanted) for name, files, rows, wanted in cases]
    cases += [(name, said_of_systems(files, rows, lacks), wanted) for name, files, rows, lacks, wanted in systems]
    for name, got, wanted in cases:
        if len(got) != len(wanted) or not all(w in g for w, g in zip(wanted, got)):
            print(f'FAIL: {name}: wanted {wanted}, got {got}', file=sys.stderr)
            fails += 1
    print(f'test-check-hosts: {len(cases) - fails}/{len(cases)} passed')
    return 1 if fails else 0


if __name__ == '__main__':
    sys.exit(main())
