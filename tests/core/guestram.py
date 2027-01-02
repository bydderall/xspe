#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""guestram.py - where each machine needs guest memory on a host that has little (src/core/guestram.lisp).

Each machine whose Lisp files say OWN-STAGING is read as a build for LV2 that recompiles reads it, up to where the
recompiler asks for its room (tools/ci/check-machines.py knows the files), and its line has the parts, {place, MiB}, their sum, the MiB that are left for
the recompiler's code and those that the code leaves for the blocks kept from run to run. A machine of the golden that says it no more, and one that says it and is not in the golden, both fail."""

import argparse
import concurrent.futures
import importlib.util
import os
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SHOW = """(in-package :core)
(let ((ram (mapcar (lambda (p) (list (first p) (/ (second p) #x100000))) (guest-ram))))
  (format t "~{~{~8,'0Xh+~D~}~^ ~} = ~D MiB, ~D for code, ~D for kept blocks~%" ram (reduce #'+ (mapcar #'second ram)) (/ (host-code-room) #x100000)
          (/ (host-room-left) #x100000)))
"""
ROOM = 'src/core/coderoom.lisp'
# the recompiler's plans, of which check-machines searches a few: it comes after ROOM
PLANS = ('sample-plans.lisp', 'samplepairs.lisp', 'recplans.lisp')


def check_machines():
    spec = importlib.util.spec_from_file_location('check_machines', ROOT / 'tools/ci/check-machines.py')
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument('--ctil', required=True)
    ap.add_argument('--cmake', default='cmake')
    ap.add_argument('--golden', required=True, type=Path)
    ap.add_argument('--out', required=True, type=Path)
    args = ap.parse_args()
    cm = check_machines()
    out = args.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    script, show = out / 'resolve.cmake', out / 'show.lisp'
    script.write_text(cm.RESOLVE_CMAKE, encoding='utf-8')
    show.write_text(SHOW, encoding='utf-8')
    sys_dir = ROOT / 'src/sys'
    says = {p for p in sys_dir.rglob('*.lisp') if re.search(r'^\(own-staging\b', p.read_text(encoding='utf-8'), re.M)}
    # the machines in whose folder a file says it, and those that may take such a file from another's folder
    machines = []
    for mk in sorted(sys_dir.rglob('machine.cmake')):
        text = mk.read_text(encoding='utf-8')
        if any(p.parent == mk.parent or f'../{p.parent.name}/' in text for p in says):
            machines.append(mk.parent.relative_to(sys_dir).as_posix())

    def line(machine: str) -> str:
        mdir, files, why = cm.resolve(ROOT, args.cmake, out, script, machine, 'sw+lv2+rec', 240)
        if why:
            return why
        if not says & set(map(Path, files)):
            return ''
        at = next((i for i, f in enumerate(files) if f.endswith(ROOM)), None)
        if at is None:
            return f'loads no {ROOM}'
        read = [f for f in files[: at + 1] if os.path.basename(f) not in PLANS]
        r = subprocess.run([args.ctil, '--eval', *read, str(show)], cwd=mdir, capture_output=True, text=True)
        return (r.stdout if r.returncode == 0 else r.stderr.strip()).strip()

    with concurrent.futures.ThreadPoolExecutor(max_workers=min(4, os.cpu_count() or 1)) as pool:
        got = ''.join(f'{m}: {t}\n' for m, t in zip(machines, pool.map(line, machines)) if t)
    (out / 'guestram.out').write_text(got, encoding='utf-8')
    want = args.golden.read_text(encoding='utf-8') if args.golden.is_file() else ''
    if got.splitlines() != want.splitlines():
        print(f'{out / "guestram.out"} is not {args.golden}:\n{got}')
        return 1
    print(got, end='')
    return 0


if __name__ == '__main__':
    sys.exit(main())
