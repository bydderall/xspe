# SPDX-License-Identifier: GPL-3.0-or-later
"""win32_spec_arch: tools/winspec gives each spec entry the NT targets that export it (python3 wsarch.py WINSPEC)."""
import importlib.util
import os
import sys
import tempfile

spec = importlib.util.spec_from_file_location('winspec', sys.argv[1])
w = importlib.util.module_from_spec(spec)
sys.dont_write_bytecode = True
spec.loader.exec_module(w)
bad = 0


def want(what, got, expect):
    global bad
    if got != expect:
        bad += 1
        print('FAIL: %s: %r, not %r' % (what, got, expect))


want('no flag', w.arch_list(['-noname']), None)
want('i386', w.arch_list(['-arch=i386']), ['x86'])
want('-i386', w.arch_list(['-i386']), ['x86'])
want('not i386', w.arch_list(['-arch=!i386']), ['x64', 'arm64', 'ia64', 'mips', 'powerpc'])
want('win64', w.arch_list(['-arch=win64']), ['x64', 'arm64', 'ia64'])
want('two', w.arch_list(['-arch=arm,x86_64']), ['x64'])
want('no target of ours', w.arch_list(['-arch=arm']), [])
with tempfile.TemporaryDirectory() as d:
    p = os.path.join(d, 't.spec')
    with open(p, 'w') as f:
        f.write('@ stdcall Every(long)\n@ cdecl -arch=i386 Both(ptr)\n@ cdecl -arch=win64 Both(ptr ptr)\n'
                '@ stdcall -arch=arm Gone()\n@ stdcall -arch=i386 Later()\n@ stdcall Later()\n')
    out, _ = w.parse_spec(p)
want('the entries', [e[1] for e in out], ['Every', 'Both', 'Both', 'Later', 'Later'])
want('no :arch for every target', ':arch' in out[0][2], False)
want('the first', ':arch (:x86)' in out[1][2], True)
want('the second', ':arch (:x64 :arm64 :ia64)' in out[2][2], True)
want('the rest of an entry said again', ':arch (:x64 :arm64 :ia64 :mips :powerpc)' in out[4][2], True)
print('PASS: spec targets' if bad == 0 else '%d failed' % bad)
sys.exit(1 if bad else 0)
