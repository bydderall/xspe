#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""check-hosts.py - a host function has one implementation in a kit: a layer's Lisp body or a resolute's C, not both and not none.

A host layer answers a DEFHOST in Lisp (DEFHOST-BODY, DEFHOST-IF and DEFHOST-BODIES, src/hostisa/body.lisp). ctil then makes no call
of the C function of that name, so a C one that is left in the same kit is dead, and the two can differ with nobody told.
This check reads every such form under src/ and every definition CTIL_N(host_...) under tools/ctil/resolute/, and
refuses a C function that a layer answers in a kit that has both. LAYERS has a row for each layer, which says what else
its kit has (cmake/kit.cmake, cmake/lv2plat.cmake):
  not     the resolutes that it takes the place of: any other can be beside it
  beside  or the resolutes that are beside it: no other is
  off     the macro, or the macros, that its kit defines, which leaves functions out of those resolutes (#ifdef, #ifndef)

A C function in #ifndef CTIL_HOST_BODY_<its name> is left out where a layer answers it (ctil --emit-host-h), and is refused by
no row.

A layer with no row fails, and so does a row with no layer or with a resolute that is not there.

And the recompiler's: a kit with one is built for each system only now and then, and a host function that its C lacks is an undefined symbol at
that kit's link. So each host function that the files under src/rec name has a definition in the C of every system of XSPE_PLATFORM
(cmake/platforms.cmake; PLATFORMS has the folder) or a body in the system's own layer, or a row of LACKS says which systems have none and which
kits would ask for it. A name with neither fails, and so does a row's that the system has by now. So is CTIL_N(valloc), which a file with a
DEFINE-VALLOC asks for.
It reads text and expands no macro: it knows the one name that a macro makes (OF_A_UNIT), and not a name that another would make, nor the host
functions that the rest of a kit asks for. That a kit links is for a build of it to say, and a complaint here is worth one before it is believed.

Usage: check-hosts.py [--root DIR]
"""

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RESOLUTES = 'tools/ctil/resolute'

LAYERS = {
    'src/hostisa/netbody.lisp': {'not': ()},
    'src/hostisa/wait/wordbody.lisp': {'not': ('win32', 'dos', 'lv2', 'horizon', 'console')},
    'src/hostisa/gpu/none.lisp': {'not': ('vulkan', 'metal')},
    'src/hostisa/gpu/vkbody.lisp': {'not': ('metal', 'dx12')},
    'src/hostisa/gpu/dx12body.lisp': {'not': ('vulkan', 'metal')},
    'src/hostisa/platform/unixbody.lisp': {'not': ('win32', 'dos', 'lv2', 'horizon', 'console')},
    'src/hostisa/platform/winbody.lisp': {'not': ('unix', 'dos', 'lv2', 'horizon', 'console')},
    'src/hostisa/platform/dosbody.lisp': {'not': ('unix', 'win32', 'lv2', 'horizon', 'console')},
    'src/hostisa/platform/lv2body.lisp': {'not': ('unix', 'win32', 'dos', 'screen', 'horizon')},
    'src/os/lv2/host.lisp': {'beside': ('lv2', 'console', 'common', 'hid', 'screen', 'window'),
                             'off': ('CTIL_LV2_LISP_HOST', 'CON_NO_HOST_FILES')},
}

# XSPE_PLATFORM's words: the folder of the system's C, and the layer that answers for it in Lisp
PLATFORMS = {
    'unix': ('unix', 'unixbody'),
    'android': ('unix', 'unixbody'),
    'win32': ('win32', 'winbody'),
    'dos': ('dos', 'dosbody'),
    'lv2': ('lv2', 'lv2body'),
    'horizon': ('horizon', None),
}
RECOMPILER = 'src/rec'
OF_A_UNIT = 'host-code-run-unit'  # REC-UNIT-NAMED (src/rec/unitrec.lisp) writes it by the name of each unit that has an :ISA, N64's RSP -run-rsp
NOT_IN_A_KIT = ('mopsolv.lisp',)  # the build's own solver: its host functions are tools/cbcaot's
# (host functions, the systems whose C has none, the kits that ask for them: one for such a system does not link, and its link says the name)
LACKS = (
    (('host_code_run_wide', 'host_code_run_chain_wide'), ('dos', 'lv2', 'horizon'), 'of a guest in a space of more than 32 bits'),
    (('host_code_run_upto',), ('dos', 'lv2', 'horizon'), "of a guest with DEFINE-REC-PREFIX-EXIT, which x86-64's layer alone writes"),
    (('host_code_link_own', 'host_code_chain_ctx', 'host_code_run_chain_spu'), ('dos', 'lv2', 'horizon'), "with the blocks of a guest's SPUs (lcode.lisp)"),
    (('host_code_run_spu',), ('lv2', 'horizon'), "with the blocks of a guest's SPUs (spu.lisp)"),
    (('host_code_base', 'host_code_stub'), ('dos',), "whose layer has the lookup's stub, which IA-32's has not"),
    (('host_mem_base',), ('lv2', 'horizon'), 'for IA-32'),
    (('host_mem_is_identity', 'host_wmem_is_identity'), ('lv2', 'horizon'), 'whose guest memory may lie at its own addresses (BUILD-IDENTITY-ADMISSIBLE-P)'),
    (('host_console_file',), ('dos', 'lv2', 'horizon'), 'that count their blocks (XSPE_REC_HEAT)'),
    (('host_lv2_sync',), ('unix', 'android', 'win32', 'dos', 'horizon'), "that write a unit's code for the host's SPUs (XSPE_REC_SPU), which LV2 alone has"),
)

FORMS_FILE = 'src/hostisa/body.lisp'  # defines the forms: no layer
C_FILES = ('.c', '.h', '.m', '.inc')
ONE = re.compile(r'\(defhost-body\s+(?:[^\s():]+::?)?([^\s()]+)', re.I)
ONE_IF = re.compile(r'\(defhost-if\s+"([^"]+)"', re.I)
RULE = re.compile(r'\(defhost-bodies\s+\(([^()]*)\)', re.I)
C_FUNCTION = re.compile(r'CTIL_N\((host_\w+|valloc)\)\s*\(')  # valloc: the memory of a DEFINE-VALLOC's tables (ctilrt.h)
IFNDEF_BODY = re.compile(r'^\s*#\s*ifndef\s+CTIL_HOST_BODY_(HOST_\w+)\b')
ENDIF_LINE = re.compile(r'^\s*#\s*endif\b')
IF_LINE = re.compile(r'^\s*#\s*if(?:def|ndef)?\b')


def lisp_code(text):
    """TEXT without its comments; a string stays"""
    return re.sub(r'("(?:\\.|[^"\\])*")|;[^\n]*|#\|.*?\|#', lambda m: m.group(1) or ' ', text, flags=re.S)


def c_code(text):
    """TEXT without its comments, its lines kept"""
    return re.sub(
        r'("(?:\\.|[^"\\\n])*"|\'(?:\\.|[^\'\\\n])*\')|/\*.*?\*/|//[^\n]*',
        lambda m: m.group(1) or '\n' * m.group().count('\n'),
        text,
        flags=re.S,
    )


def c_name(name):
    """the C name of the host function NAME, or of a start of one, without the prefix (docs/ctil.md, "The C prefix")"""
    return name.lower().replace('-', '_')


def layers(root):
    """{file: (names, starts of names)} of the layers under src/, as C names"""
    out = {}
    for path in sorted((root / 'src').rglob('*.lisp')):
        text = path.read_text(encoding='utf-8', errors='replace')
        rel = path.relative_to(root).as_posix()
        if '(defhost-' not in text.lower() or rel == FORMS_FILE:
            continue
        code = lisp_code(text)
        names = {c_name(n) for n in ONE.findall(code)} | {c_name(n) for n in ONE_IF.findall(code)}
        starts = {c_name(p) for r in RULE.findall(code) for p in re.findall(r'"([^"]+)"', r)}
        if names or starts:
            out[rel] = (names, starts)
    return out


def guarded_host_bodies(code):
    """{line_1based: set of lower-case host_* names guarded by #ifndef CTIL_HOST_BODY_<NAME>}"""
    out = {}
    stack = []
    for lineno, line in enumerate(code.splitlines(), 1):
        m = IFNDEF_BODY.match(line)
        if m:
            stack.append(m.group(1).lower())
        elif IF_LINE.match(line):
            stack.append(None)
        elif ENDIF_LINE.match(line) and stack:
            stack.pop()
        active = {g for g in stack if g}
        if active:
            out[lineno] = active
    return out


def without(code, macro):
    """CODE as a compiler that has MACRO defined sees it, its lines kept: of an #ifdef or #ifndef of MACRO alone, one side"""
    out, stack = [], []  # of each #if that is open: None for another one, else whether the side is left out
    for line in code.split('\n'):
        m = re.match(r'\s*#\s*(ifdef|ifndef|if|else|elif|endif)\b\s*(\w*)', line)
        if m and m[1] in ('ifdef', 'ifndef', 'if'):
            stack.append((m[1] == 'ifndef') if m[1] != 'if' and m[2] == macro else None)
        elif m and m[1] == 'else' and stack and stack[-1] is not None:
            stack[-1] = not stack[-1]
        elif m and m[1] == 'endif' and stack:
            stack.pop()
        out.append('' if any(stack) else line)
    return '\n'.join(out)


def definitions(root, macro=None, all=False):
    """[(resolute, file:line, name)] of the unguarded host functions defined in C, in a kit that defines MACRO (or
    each of several); with ALL, those that a layer's body would leave out too"""
    out = []
    base = root / RESOLUTES
    for path in sorted(p for p in base.rglob('*') if p.suffix in C_FILES):
        code = c_code(path.read_text(encoding='utf-8', errors='replace'))
        for one in (macro,) if isinstance(macro, str) else macro or ():
            code = without(code, one)
        guarded = guarded_host_bodies(code)
        for m in C_FUNCTION.finditer(code):
            i, depth = m.end(), 1
            while depth and i < len(code):
                depth += {'(': 1, ')': -1}.get(code[i], 0)
                i += 1
            if code[i:].lstrip().startswith('{'):
                line = code.count('\n', 0, m.start()) + 1
                name = m.group(1)
                if not all and name in guarded.get(line, ()):
                    continue
                rel = path.relative_to(base)
                out.append((rel.parts[0], f'{RESOLUTES}/{rel.as_posix()}:{line}', name))
    return out


def compiled(root, *patterns):
    """the files of the resolutes that the C files of PATTERNS are made of: these, and what they include"""
    base = (root / RESOLUTES).resolve()
    todo, seen = [p for pattern in patterns for p in base.glob(pattern)], set()
    while todo:
        path = todo.pop().resolve()
        if path in seen:
            continue
        seen.add(path)
        for name in re.findall(r'^\s*#\s*include\s+"([^"]+)"', path.read_text(encoding='utf-8', errors='replace'), re.M):
            todo += [p for p in (path.parent / name, *sorted(base.glob(f'*/{name}'))) if p.is_file()][:1]
    return {p.relative_to(base).as_posix() for p in seen}


def asked(root):
    """{C name: the first file} of the host functions that the recompiler's files name"""
    declared, units, out = set(), set(), {}
    for path in sorted((root / 'src').rglob('*.lisp')):
        text = path.read_text(encoding='utf-8', errors='replace')
        if '(defunit ' in text:
            units |= set(re.findall(r'^\(defunit\s+([^\s()]+)(?=[^\n]*(?:\n(?!\()[^\n]*)*?\s:isa\s)', lisp_code(text).lower(), re.M))
        if '(defhost ' in text:
            declared |= set(re.findall(r'\(defhost\s+([^\s(),]+)', lisp_code(text).lower()))
    for path in sorted((root / RECOMPILER).rglob('*.lisp')):
        if path.name not in NOT_IN_A_KIT:
            code = re.sub(r'"(?:\\.|[^"\\])*"', ' ', lisp_code(path.read_text(encoding='utf-8', errors='replace')), flags=re.S).lower()
            if '(define-valloc' in code:
                out.setdefault('valloc', path.relative_to(root).as_posix())
            for name in re.findall(r'(?<![\w*+-])host-[\w-]+(?![*+])', code):
                if name in declared:
                    for made in [f'host-code-run-{unit}' for unit in sorted(units)] if name == OF_A_UNIT else [name]:
                        out.setdefault(c_name(made), path.relative_to(root).as_posix())
    return out


def check_platforms(root, platforms, lacks):
    """what a system of PLATFORMS has not of the host functions that the recompiler names and no row of LACKS says, a line each"""
    said = (root / 'cmake/platforms.cmake').read_text(encoding='utf-8')
    words = set(re.findall(r'^xspe_platform\(([\w-]+)', said, re.M))  # a variant, /<word>, has the C of its system
    bad = [f'XSPE_PLATFORM={w} (cmake/platforms.cmake) has no row in PLATFORMS (tools/ci/check-hosts.py)' for w in sorted(words - set(platforms))]
    bad += [f'check-hosts.py: PLATFORMS names {w}, and cmake/platforms.cmake has no such XSPE_PLATFORM' for w in sorted(set(platforms) - words)]
    names, found, c = asked(root), layers(root), definitions(root, all=True)
    for platform, (folder, layer) in platforms.items():
        files = compiled(root, f'{folder}/*.c')
        has = {name for _, where, name in c if where[len(RESOLUTES) + 1 :].rsplit(':', 1)[0] in files}
        bodies, starts = found.get(f'src/hostisa/platform/{layer}.lisp', (set(), set()))
        rows = {name for row, where, _ in lacks if platform in where for name in row}
        for name, path in names.items():
            there = name in has or name in bodies or name.startswith(tuple(starts))
            if not there and name not in rows:
                bad.append(
                    f'{path}: no C of XSPE_PLATFORM={platform} ({RESOLUTES}/{folder}) has {name}, so a kit that recompiles does not link there: '
                    'write it, or say in LACKS (tools/ci/check-hosts.py) which kits ask for it'
                )
            elif there and name in rows:
                bad.append(f'check-hosts.py: LACKS says that {platform} has no {name}, and it has')
        bad += [f'check-hosts.py: LACKS names {name}, which no file of {RECOMPILER} does' for name in sorted(rows - set(names))]
    return bad


def check(root, rows):
    """what is wrong, a line each"""
    found, bad = layers(root), []
    for rel in sorted(set(rows) - set(found)):
        bad.append(f'check-hosts.py: LAYERS names {rel}, which has no DEFHOST-BODY, DEFHOST-IF or DEFHOST-BODIES')
    for rel, (names, starts) in found.items():
        if rel not in rows:
            bad.append(f'{rel}: a host layer with no row in LAYERS (tools/ci/check-hosts.py): what else does its kit have?')
            continue
        row = rows[rel]
        for r in (*row.get('not', ()), *row.get('beside', ())):
            if not (root / RESOLUTES / r).is_dir():
                bad.append(f'check-hosts.py: the row of {rel} names {r}, and there is no {RESOLUTES}/{r}')
        for resolute, where, name in definitions(root, row.get('off')):
            both = resolute in row['beside'] if 'beside' in row else resolute not in row['not']
            if both and (name in names or name.startswith(tuple(starts))):
                bad.append(f'{where}: {name} is answered by {rel} too: remove the C function or the body')
    return bad


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('--root', type=Path, default=ROOT, help='the source tree (default: this one)')
    root = ap.parse_args().root.resolve()
    bad = check(root, LAYERS) + check_platforms(root, PLATFORMS, LACKS)
    for line in bad:
        print(line, file=sys.stderr)
    if not bad:
        print(
            f'check-hosts: {len(LAYERS)} layer(s), no host function with a body and a C function in one kit; '
            f"{len(PLATFORMS)} systems, each has the recompiler's {len(asked(root))} host functions or says which it lacks"
        )
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
