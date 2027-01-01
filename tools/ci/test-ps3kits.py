#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# test-ps3kits.py - tools/dist/ps3kits.sh over a cmake of its own, which answers as the build does: a machine that is taken, one
# a folder deeper, one whose memory isn't said, one that doesn't configure, one whose linked kit is too large, and one that breaks.
import os
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CMAKE = r'''#!/bin/sh
echo "$*" >>"$SAID"
if [ "$1" = --fresh ]; then
	while [ $# -gt 0 ]; do
		case $1 in
		-B) b=$2; shift ;;
		-DXSPE_MACHINE=*) m=${1#*=} ;;
		esac
		shift
	done
	mkdir -p "$b"; echo "$m" >"$b/machine"
	echo "-- GPU host: XSPE_GPU=auto resolves to sw (a test)"
	[ "$m" != skeleton ] || { printf 'CMake Error at x.cmake:1 (message):\n  skeleton: no kit\n\n\nCall Stack\n'; exit 1; }
	exit 0
fi
b=$2 t=$4 m=$(cat "$2/machine")
case $t:$m in
gen/lv2parts.h:unsaid)
	printf 'CMake Error at %s/tools/isagen/buildgen.cmake:9 (message):\n  tools/isagen: isagen ctil: isel: 264 plans\n\n  ctil: unsaid says no size\nCall Stack\n' "$PS3_TREE"
	exit 1 ;;
gen/lv2parts.h:broken) echo 'cc: internal error'; exit 1 ;;
gen/lv2parts.h:*) ;;
kit:large) echo 'lv2pack.py: kit.large.x.hle.elf: 300.0 MiB, past the 213 MiB LV2 gives a program'; exit 1 ;;
kit:broken) echo 'kit.c:1: error: no'; exit 1 ;;
kit:*) echo "$m" >"$b/kit.${m##*/}.x.hle.elf" ;;
xspe_xmb_lisp:*) mkdir -p "$b/tools/gui/src/launch"; echo menu >"$b/tools/gui/src/xspe_xmb_lisp.elf" ;;
xspe_ps3_launch:*) echo launch >"$b/tools/gui/src/launch/launch.elf" ;;
*) echo "a target the test doesn't know: $t"; exit 9 ;;
esac
'''


def main():
    with tempfile.TemporaryDirectory() as d:
        d = Path(d)
        (d / 'bin').mkdir()
        (d / 'bin/cmake').write_text(CMAKE)
        (d / 'bin/cmake').chmod(0o755)
        for m in ('small', 'group/deep', 'unsaid', 'skeleton', 'large'):
            (d / 'tree/src/sys' / m).mkdir(parents=True)
            (d / 'tree/src/sys' / m / 'machine.cmake').touch()
        env = dict(os.environ, PATH=f"{d}/bin:{os.environ['PATH']}", PS3_TREE=str(d / 'tree'), PS3_CC='sh', PS3_LLD='sh', SAID=str(d / 'said'))
        env.pop('PS3_KITS', None)

        def run(*args, **more):
            return subprocess.run(['sh', str(ROOT / 'tools/dist/ps3kits.sh'), *map(str, args)], env=dict(env, **more), capture_output=True, text=True)

        bad = []

        def want(what, r, status, out=None, err=()):
            if r.returncode != status or (out is not None and r.stdout.split() != out) or any(e not in r.stderr for e in err):
                bad.append(f'{what}: status {r.returncode}, want {status}\n{r.stdout}{r.stderr}')

        for jobs in (1, 2, 7):
            want(f'list, {jobs} folders', run('list', d / 'w', jobs), 0, ['group/deep', 'large', 'small'],
                 ('no unsaid: unsaid says no size', "no skeleton: it doesn't configure: skeleton: no kit"))
        want('kit', run('kit', 'group/deep', d / 'w', d / 'out'), 0, [], ('group/deep: sw (a test)',))
        want('kit that is too large', run('kit', 'large', d / 'w', d / 'out'), 3, [], ('no large: ', '213 MiB'))
        want('kit that breaks', run('kit', 'broken', d / 'w', d / 'out'), 1, [], ('broken: kit: the build failed',))
        want('all', run('all', d / 'w', d / 'all'), 0, [])
        want('all, of one machine', run('all', d / 'w', d / 'one', PS3_KITS='small'), 0, [])
        for o, files in (('out', ['kit.deep.elf']), ('all', ['bar.elf', 'kit.deep.elf', 'kit.small.elf', 'launch.elf']),
                         ('one', ['bar.elf', 'kit.small.elf', 'launch.elf'])):
            got = sorted(p.name for p in (d / o).iterdir())
            if got != files:
                bad.append(f'{o}: {got}, want {files}')
        # the card is the build's choice, so no kit is configured with one; the menu alone is
        for line in (d / 'said').read_text().splitlines():
            if '-DXSPE_GPU=' in line and '-DXSPE_BUILD_XMB_LISP=ON' not in line:
                bad.append(f'a kit with a card named: {line}')
        # a build that breaks before it says the memory is no machine that is left out
        (d / 'tree/src/sys/broken').mkdir()
        (d / 'tree/src/sys/broken/machine.cmake').touch()
        want('list with a broken build', run('list', d / 'w', 2), 1, [], ('broken: the build failed before',))
        want('all with a broken build', run('all', d / 'w', d / 'none'), 1, [])
        if bad:
            print('test-ps3kits: ' + '\ntest-ps3kits: '.join(bad))
            return 1
    print('test-ps3kits: ok')
    return 0


sys.exit(main())
