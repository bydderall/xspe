#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""truth.py - what a program's source says about its binary, for measuring the decompiler.

  python3 truth.py SOURCE OUTDIR --spec FILE --stubs DIR [--libclang SO] [--clang CC] [--jobs N]
                   [--rom ROM --segments CSV --config YML] [--only SEGMENT ...] -- FLAGS

SOURCE is the tree of a matching decompilation in the style of the N64 ones: a `spec` names the segments and, in link
order, the objects of each. It is only read. FLAGS are the defines and include paths its Makefile gives the version,
relative to SOURCE, for example

  -- -DPLATFORM_N64=1 -DVERSION=1 ... -Iinclude -Iinclude/libc -I.

A file that the build would generate is made in the stubs' directory when a unit asks for it: it declares the symbols
its XML names, and an included initializer is a zero. The limb enums are needed for the sizes of structs, and
the limbs' order is only in the ROM: with --rom it is read from there. An identifier that is still unknown is declared
for that one unit.

The source is read with libclang through ctypes: its JSON dump of one of these units is 200 MB, all of it headers.

Written in OUTDIR, fields separated by tabs, `SEGMENT.txt` with one line for each thing in link and source order:

  U  path  c|s  ERRORS                    a translation unit; ERRORS clang still has with it (-1: no such file)
  F  name  static|global  LINE  SIZE  RESULT  PARAMETERS
                                          a function. SIZE: nodes of the syntax tree, or instructions of an assembly
                                          file. PARAMETERS: how many it has, - for assembly
  P  type  name                           a parameter of the function above
  L  type  name  auto|static              a local variable of it, in order
  C  callee ...                           its calls in the order they are evaluated: `*` through a pointer, `?name`
                                          one that the compiler may open (`#pragma intrinsic`)
  K  ifs  loops  switches  gotos  returns its control flow
  S  name ...                             the structs and unions its variables and fields are of
  A  name                                 (in assembly) another name of the function above

and `structs.txt`, each struct or union once, a second time if another unit lays it out in another way:

  T  struct|union  name  SIZE             sizes and offsets in bytes, a bit field's offset as byte.bit
  M  OFFSET  type  name  [BITS]           a field
"""

import argparse
import bisect
import ctypes as ct
import glob
import multiprocessing
import os
import re
import struct
import subprocess
import sys
import xml.etree.ElementTree as ET

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import rom as romfile  # noqa: E402

TARGET = ['--target=mips-unknown-elf', '-mabi=32', '-std=gnu89', '-nostdinc', '-fno-builtin', '-funsigned-char', '-w',
          '-Wno-error', '-Wno-incompatible-pointer-types', '-Wno-int-conversion', '-Wno-implicit-function-declaration',
          '-Wno-implicit-int', '-Wno-return-type', '-ferror-limit=0', '-D__sgi', '-DM2CTX', '-D_LANGUAGE_C',
          '-D_MIPS_SZLONG=32', '-D_MIPS_SZINT=32', '-D_MIPS_SZPTR=32', '-D_ABIO32=1', '-D_MIPS_SIM=_ABIO32',
          '-D__builtin_alignof=__alignof__']


# libclang, as much of it as is used here (clang-c/Index.h).

class CXString(ct.Structure):
    _fields_ = [('data', ct.c_void_p), ('flags', ct.c_uint)]


class CXCursor(ct.Structure):
    _fields_ = [('kind', ct.c_int), ('xdata', ct.c_int), ('data', ct.c_void_p * 3)]


class CXType(ct.Structure):
    _fields_ = [('kind', ct.c_int), ('data', ct.c_void_p * 2)]


class CXLocation(ct.Structure):
    _fields_ = [('ptr', ct.c_void_p * 2), ('int_data', ct.c_uint)]


class CXRange(ct.Structure):
    _fields_ = [('ptr', ct.c_void_p * 2), ('begin', ct.c_uint), ('end', ct.c_uint)]


class CXUnsaved(ct.Structure):
    _fields_ = [('name', ct.c_char_p), ('text', ct.c_char_p), ('length', ct.c_ulong)]


VISITOR = ct.CFUNCTYPE(ct.c_int, CXCursor, CXCursor, ct.c_void_p)
STRUCT, UNION, FIELD, FUNCTION, VAR, PARM = 2, 3, 6, 8, 9, 10
MEMBER_REF, CALL = 102, 103
LABEL, IF, SWITCH, WHILE, DO, FOR, GOTO, RETURN = 201, 205, 206, 207, 208, 209, 210, 214
POINTER, RECORD, TYPEDEF, ARRAYS = 101, 105, 107, (112, 114, 115, 116)
STOP, NEXT, INTO = 0, 1, 2


class Clang:
    def __init__(self, path):
        lib = self.lib = ct.CDLL(path)
        u, i, p, ll = ct.c_uint, ct.c_int, ct.c_void_p, ct.c_longlong
        for name, result, args in (
                ('createIndex', p, [i, i]), ('getCString', ct.c_char_p, [CXString]),
                ('disposeString', None, [CXString]),
                ('parseTranslationUnit', p, [p, ct.c_char_p, ct.POINTER(ct.c_char_p), i, ct.POINTER(CXUnsaved), u, u]),
                ('disposeTranslationUnit', None, [p]), ('getNumDiagnostics', u, [p]), ('getDiagnostic', p, [p, u]),
                ('getDiagnosticSeverity', i, [p]), ('getDiagnosticSpelling', CXString, [p]),
                ('disposeDiagnostic', None, [p]), ('getTranslationUnitCursor', CXCursor, [p]),
                ('visitChildren', u, [CXCursor, VISITOR, p]), ('getCursorSpelling', CXString, [CXCursor]),
                ('getCursorType', CXType, [CXCursor]), ('getTypeSpelling', CXString, [CXType]),
                ('getCursorResultType', CXType, [CXCursor]), ('getCanonicalType', CXType, [CXType]),
                ('getPointeeType', CXType, [CXType]), ('getArrayElementType', CXType, [CXType]),
                ('getTypeDeclaration', CXCursor, [CXType]), ('Cursor_getStorageClass', i, [CXCursor]),
                ('isCursorDefinition', u, [CXCursor]), ('getCursorReferenced', CXCursor, [CXCursor]),
                ('getCursorDefinition', CXCursor, [CXCursor]),
                ('Cursor_getNumArguments', i, [CXCursor]), ('getCursorLocation', CXLocation, [CXCursor]),
                ('getCursorExtent', CXRange, [CXCursor]), ('getRangeEnd', CXLocation, [CXRange]),
                ('getExpansionLocation', None,
                 [CXLocation, ct.POINTER(p), ct.POINTER(u), ct.POINTER(u), ct.POINTER(u)]),
                ('getFileName', CXString, [p]), ('Type_getSizeOf', ll, [CXType]),
                ('Cursor_getOffsetOfField', ll, [CXCursor]), ('getFieldDeclBitWidth', i, [CXCursor]),
                ('Cursor_isBitField', u, [CXCursor]), ('Cursor_isAnonymous', u, [CXCursor]),
                ('Cursor_isNull', i, [CXCursor]), ('getTypeKindSpelling', CXString, [i])):
            f = getattr(lib, 'clang_' + name)
            f.restype, f.argtypes = result, args
            setattr(self, name, f)
        self.index = self.createIndex(0, 0)

    def text(self, s):
        raw = self.getCString(s)
        self.disposeString(s)
        return raw.decode('utf-8', 'replace') if raw else ''

    def name(self, c):
        return self.text(self.getCursorSpelling(c))

    def type(self, t):
        return self.text(self.getTypeSpelling(t))

    def where(self, loc):
        """(file, line, offset) of what was written, not of a macro's body."""
        f, line, col, off = ct.c_void_p(), ct.c_uint(), ct.c_uint(), ct.c_uint()
        self.getExpansionLocation(loc, ct.byref(f), ct.byref(line), ct.byref(col), ct.byref(off))
        return f.value, line.value, off.value

    def children(self, cursor, fn):
        """Calls fn(cursor) on each child; what it returns says whether to go on."""
        failed = []

        def visit(c, _parent, _data):
            try:
                return fn(c)
            except Exception as e:       # ctypes would only print it
                failed.append(e)
                return STOP
        self.visitChildren(cursor, VISITOR(visit), None)
        if failed:
            raise failed[0]

    def parse(self, path, flags, prelude):
        args = [a.encode() for a in flags]
        unsaved = None
        if prelude:
            text = prelude.encode()
            unsaved = (CXUnsaved * 1)(CXUnsaved(b'/dec-prelude.h', text, len(text)))
            args += [b'-include', b'/dec-prelude.h']
        array = (ct.c_char_p * len(args))(*args)
        return self.parseTranslationUnit(self.index, path.encode(), array, len(args), unsaved, 1 if prelude else 0, 0)

    def errors(self, tu):
        out = []
        for i in range(self.getNumDiagnostics(tu)):
            d = self.getDiagnostic(tu, i)
            if self.getDiagnosticSeverity(d) >= 3:
                out.append(self.text(self.getDiagnosticSpelling(d)))
            self.disposeDiagnostic(d)
        return out


# Files that the build generates.

class Stubs:
    """Writes the headers that a build would, from the XML that describes the assets."""

    def __init__(self, source, out, args):
        self.source, self.out = source, out
        self.xml = {}
        if args.config:
            for m in re.finditer(r'^- name: (\S+)\s+xml_path: (\S+)', open(args.config).read(), re.M):
                self.xml[m[1]] = os.path.join(source, m[2])
        self.rom = romfile.Rom(args.rom, args.segments) if args.rom else None

    def make(self, name):
        path = os.path.normpath(os.path.join(self.out, name))
        if not path.startswith(os.path.normpath(self.out) + os.sep):
            return False
        os.makedirs(os.path.dirname(path), exist_ok=True)
        # X.inc.c is the inside of an initializer, any other file is declarations.
        text = '0\n' if name.endswith('.inc.c') else self.header(name)
        temp = f'{path}.{os.getpid()}'
        with open(temp, 'w') as f:
            f.write(text)
        os.replace(temp, path)
        return True

    def header(self, name):
        inner = re.sub(r'^assets/', '', os.path.dirname(name))
        xml = self.xml.get(inner)
        if not xml or not os.path.exists(xml):
            return '/* nothing known */\n'
        out = ['#pragma once']
        try:
            tree = ET.fromstring(open(xml, encoding='utf-8').read())
        except ET.ParseError:
            return '/* unreadable */\n'
        for file in tree.iter('File'):
            data = None
            at = 0
            for e in file:              # `.+N` is N after the element before
                if e.get('Offset'):
                    at = at + int(e.get('Offset')[2:], 0) if e.get('Offset')[0] == '.' else int(e.get('Offset'), 0)
                    e.set('Offset', str(at))
            limbs = {int(e.get('Offset')): e.get('EnumName') for e in file.iter('Limb')
                     if e.get('EnumName') and e.get('Offset')}
            for e in file:
                symbol = e.get('Name')
                if symbol and re.fullmatch(r'\w+', symbol):
                    # A .c file comes after the headers that have the types.
                    kind = 'Vtx' if e.find('Vtx') is not None else 'Gfx' if e.tag == 'DList' else ''
                    kind = kind if name.endswith('.c') and kind else 'unsigned char'
                    out.append(f'extern {kind} {symbol}[8];')
                if e.tag == 'Texture' and symbol and e.get('Width'):
                    out.append(f'#define {symbol}_WIDTH {e.get("Width")}\n#define {symbol}_HEIGHT {e.get("Height")}')
                if e.tag in ('Skeleton', 'LimbTable') and e.get('Offset') and (e.get('LimbMax') or limbs) and self.rom \
                        and file.get('Name') in self.rom.index:
                    data = data or self.rom.file(file.get('Name'))
                    out += self.limbs(data, e, limbs)
        return '\n'.join(out) + '\n'

    def limbs(self, data, e, names):
        at = int(e.get('Offset'), 0)
        if e.tag == 'Skeleton':
            table, count = struct.unpack_from('>IB', data, at)
            table &= 0xFFFFFF
        else:
            table, count = at, int(e.get('Count'))
        rows = [e.get('LimbNone') or e.get('Name') + '_dec_none']
        for i in range(count):
            limb = struct.unpack_from('>I', data, table + 4 * i)[0] & 0xFFFFFF
            rows.append(names.get(limb) or f'{e.get("Name")}_dec_{i + 1}')
        rows.append(e.get('LimbMax') or e.get('Name') + '_dec_max')
        return ['enum { ' + ', '.join(rows) + ' };']


# One unit.

class Reader:
    def __init__(self, source, stubs, flags, clang, intrinsics, verbose=False):
        self.source, self.stubs, self.clang, self.intrinsics, self.verbose = source, stubs, clang, intrinsics, verbose
        self.flags = TARGET + flags + ['-I' + stubs.out]

    def unit(self, path):
        """(errors, lines, structs)"""
        c = self.clang
        flags = self.flags + ['-I' + os.path.dirname(path)]
        prelude, made, names = '', set(), {}
        while True:
            tu = c.parse(path, flags, prelude)
            if not tu:
                return -1, [], {}
            errors, again = c.errors(tu), False
            for e in errors:
                m = re.match(r"'([^']+)' file not found", e)
                if m and m[1] not in made:
                    made.add(m[1])
                    again |= self.stubs.make(m[1])
                m = re.match(r"use of undeclared identifier '(\w+)'", e)
                if m and m[1] not in names:
                    number = m[1].isupper() or '_LIMB' in m[1]
                    names[m[1]] = f'enum {{ {m[1]} = 1 }};' if number else f'extern unsigned char {m[1]}[8];'
                    again = True
            if not again:               # each round makes a file or names a symbol, so they end
                break
            prelude = '\n'.join(names.values())
            c.disposeTranslationUnit(tu)
        lines, structs = [], {}
        own = set()
        header = {}

        def is_own(f):
            # Code of the unit itself or of a .c file that it includes.
            if f not in header:
                header[f] = c.text(c.getFileName(f)).endswith('.c') if f else False
            return header[f]

        def top(cur):
            if cur.kind == FUNCTION and c.isCursorDefinition(cur):
                f, line, _ = c.where(c.getCursorLocation(cur))
                if is_own(f) and c.name(cur) not in own:
                    own.add(c.name(cur))
                    lines.extend(self.function(cur, line, structs))
            elif cur.kind == VAR:
                f, _, _ = c.where(c.getCursorLocation(cur))
                if is_own(f):
                    self.record(c.getCursorType(cur), structs)
            return NEXT
        c.children(c.getTranslationUnitCursor(tu), top)
        c.disposeTranslationUnit(tu)
        if errors and self.verbose:
            print(path, *errors[:6], sep='\n  ', file=sys.stderr)
        return len(errors), lines, structs

    def function(self, cur, line, structs):
        c = self.clang
        used, params, local, calls = {}, [], [], []
        count = dict.fromkeys((IF, FOR, SWITCH, GOTO, RETURN), 0)
        nodes = 0

        def walk(x):
            nonlocal nodes
            nodes += 1
            kind = x.kind
            if kind == PARM:
                t = c.getCursorType(x)
                if len(params) < want:
                    params.append(('P', c.type(t), c.name(x)))
                self.record(t, structs, used)
                return NEXT             # the parameters of its own prototype are not the function's
            elif kind == VAR:
                t = c.getCursorType(x)
                storage = c.Cursor_getStorageClass(x)
                if storage != 2:                # extern
                    local.append(('L', c.type(t), c.name(x), 'static' if storage == 3 else 'auto'))
                self.record(t, structs, used)
            elif kind == CALL:
                name = c.name(x)
                target = c.getCursorReferenced(x)
                if not name or c.Cursor_isNull(target) or target.kind != FUNCTION:
                    name = '*'
                elif name in self.intrinsics:
                    name = '?' + name
                _, _, end = c.where(c.getRangeEnd(c.getCursorExtent(x)))
                calls.append((end, -nodes, name))
            elif kind == MEMBER_REF:
                self.record(c.getCursorType(x), structs, used)
            elif kind in (WHILE, DO, FOR):
                count[FOR] += 1
            elif kind in count:
                count[kind] += 1
            return INTO
        want = c.Cursor_getNumArguments(cur)
        c.children(cur, walk)
        name = c.name(cur)
        static = 'static' if c.Cursor_getStorageClass(cur) == 3 else 'global'
        result = c.getCursorResultType(cur)
        self.record(result, structs, used)
        out = [('F', name, static, str(line), str(nodes), c.type(result), str(want))] + params + local
        out.append(('C', *(n for _, _, n in sorted(calls))))
        out.append(('K', *(str(count[k]) for k in (IF, FOR, SWITCH, GOTO, RETURN))))
        out.append(('S', *used))
        return out

    def record(self, t, structs, used=None):
        """Notes the struct that a type is, points to or is an array of, and those inside it."""
        c = self.clang
        name = None
        for _ in range(12):
            if t.kind == TYPEDEF:
                name = c.type(t).replace('const ', '').replace('volatile ', '')
            t2 = c.getCanonicalType(t) if t.kind not in (POINTER, RECORD) + ARRAYS else t
            if t2.kind == POINTER:
                t, name = c.getPointeeType(t2), None
            elif t2.kind in ARRAYS:
                t, name = c.getArrayElementType(t2), None
            elif t2.kind == RECORD:
                t = t2
                break
            elif t2.kind == t.kind:
                return
            else:
                # An elaborated name: look through it once, and keep what it was called.
                spelled = c.type(t).replace('const ', '').replace('volatile ', '')
                name = name or (spelled if re.fullmatch(r'\w+', spelled) else None)
                t = t2
        if t.kind != RECORD:
            return
        decl = c.getTypeDeclaration(t)
        full = c.getCursorDefinition(decl)
        decl = decl if c.Cursor_isNull(full) else full
        if not name:
            name = re.sub(r'^(const |volatile )*(struct|union) ', '', c.type(t))
            name = re.sub(r'\(?(unnamed|anonymous).*', '', name) or '-'
        if used is not None:
            used[name] = 1
        size = c.Type_getSizeOf(t)
        if size < 0 or (name in structs and name != '-'):
            return
        structs[name] = None
        rows = []

        def field(f):
            if f.kind != FIELD:
                return NEXT
            ft = c.getCursorType(f)
            bits = c.Cursor_getOffsetOfField(f)
            at, row = f'{bits // 8:x}', ()
            if c.Cursor_isBitField(f):
                width = c.getFieldDeclBitWidth(f)
                at, row = f'{bits // 8:x}.{bits % 8}', (str(width),)
            spelled = re.sub(r'\((unnamed|anonymous)[^)]*\)', '{}', c.type(ft))
            rows.append(('M', at, spelled, c.name(f) or '-', *row))
            self.record(ft, structs)
            return NEXT
        c.children(decl, field)
        structs[name] = (('T', 'union' if decl.kind == UNION else 'struct', name, f'{size:x}'), *rows)


# Assembly.

def assembly(path, clang_cc, flags):
    text = subprocess.run([clang_cc, '-E', '-P', '-x', 'assembler-with-cpp', '-w', '-nostdinc', '-undef', '-D__sgi',
                           '-D_LANGUAGE_ASSEMBLY', '-D_MIPS_SIM=1', '-D_ABIO32=1', *flags, path],
                          capture_output=True, encoding='utf-8', errors='replace').stdout
    text = re.sub(r'/\*.*?\*/', ' ', text, flags=re.S)
    shared, section, out, names = set(), 'text', [], []
    size, calls = 0, []

    def flush():
        nonlocal size, calls, names
        if names and size:
            out.append(('F', names[0], 'global' if names[0] in shared else 'static', '0', str(size), '-', '-'))
            out.extend(('A', n) for n in names[1:])
            out.append(('C', *calls))
        if size:
            names = []
        size, calls = 0, []
    for line in re.split(r'[\n;]', text):
        line = re.split(r'#|//', line)[0].strip()
        m = re.match(r'(glabel|dlabel|leaf|LEAF|NESTED|\.globa?l|\.ent)\s+(\w+)', line)
        if m and m[1].startswith('.g'):
            shared.add(m[2])
            continue
        if m and m[1] != '.ent':
            shared.add(m[2])
            line = m[2] + ':'
        while m := re.match(r'(\w+)\s*:\s*(.*)', line):
            if section == 'text' and m[1] in shared:
                flush()
                names.append(m[1])
            line = m[2]
        m = re.match(r'(?:\.section\s+)?\.(text|data|rodata|rdata|bss|sdata)\b', line)
        if m:
            flush()
            names = []
            section = m[1]
        elif section != 'text' or not line:
            continue
        elif line.startswith('.word'):
            size += line.count(',') + 1
        elif re.match(r'[a-z][\w.]*(\s|$)', line):
            size += 2 if re.match(r'(la|li\.s)\s', line) else 1
            m = re.match(r'jal\s+([A-Za-z_]\w*)', line)
            if m:
                calls.append(m[1])
    flush()
    return out


# The program.

def read_spec(source, spec, clang_cc, flags):
    """[(segment, [object path without its suffix])] in link order."""
    text = subprocess.run([clang_cc, '-E', '-P', '-x', 'c', '-w', '-undef', '-nostdinc', *flags, spec], cwd=source,
                          capture_output=True, text=True, check=True).stdout
    out = []
    for body in re.findall(r'beginseg(.*?)endseg', text, re.S):
        name = re.search(r'name\s+"([^"]+)"', body)[1]
        out.append((name, [re.sub(r'^(\$\(BUILD_DIR\)|build/[^/]+)/|\.o$', '', o) for o in
                           re.findall(r'include(?:_data_only_within_rodata|_data_with_rodata|_no_data)?\s+"([^"]+)"',
                                      body)]))
    return out


STATE = {}


def start(args, flags, intrinsics):
    os.chdir(args.source)
    STATE['args'], STATE['flags'] = args, flags
    STATE['reader'] = Reader(args.source, Stubs(args.source, args.stubs, args), flags, Clang(args.libclang),
                             intrinsics, verbose=args.verbose)


def work(unit):
    for suffix in ('.c', '.s'):
        if os.path.exists(unit + suffix):
            break
    else:
        return unit, [(unit, 'c', -1, [])], {}
    if suffix == '.s':
        return unit, [(unit + '.s', 's', 0, assembly(unit + '.s', STATE['args'].clang, STATE['flags']))], {}
    errors, lines, structs = STATE['reader'].unit(unit + '.c')
    return unit, [(unit + '.c', 'c', errors, lines)], structs


def split_joined(source, unit):
    """An object linked from several sources, named after them (a_b.o from a.c and b.c): the sources."""
    if any(os.path.exists(os.path.join(source, unit + s)) for s in ('.c', '.s')):
        return [unit]
    folder, name = os.path.split(unit)
    for m in re.finditer('_', name):
        pair = [os.path.join(folder, p) for p in (name[:m.start()], name[m.end():])]
        if all(os.path.exists(os.path.join(source, p + '.c')) for p in pair):
            return pair
    return [unit]


def safe_out_path(out_dir, filename):
    root = os.path.normpath(os.path.abspath(out_dir))
    path = os.path.normpath(os.path.join(root, filename))
    if not path.startswith(root + os.sep):
        raise SystemExit(f'segment name escapes output directory: {filename!r}')
    return path


def build_arg_parser():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('source')
    ap.add_argument('out')
    ap.add_argument('--spec', required=True)
    ap.add_argument('--stubs', required=True)
    ap.add_argument('--libclang', default=max(glob.glob('/usr/local/llvm[0-9]*/lib/libclang.so'), default=''))
    ap.add_argument('--clang', default=max(glob.glob('/usr/local/bin/clang[0-9][0-9]'), default='clang'))
    ap.add_argument('--jobs', type=int, default=os.cpu_count() or 1)
    ap.add_argument('--rom')
    ap.add_argument('--segments')
    ap.add_argument('--config')
    ap.add_argument('--only', nargs='*')
    ap.add_argument('--verbose', action='store_true')
    return ap


def main():
    argv = sys.argv[1:]
    cut = argv.index('--') if '--' in argv else len(argv)
    ap = build_arg_parser()
    args = ap.parse_args(argv[:cut])
    if not args.libclang or not os.path.exists(args.libclang):
        raise SystemExit(f'libclang not found ({args.libclang or "none"}); pass --libclang /path/to/libclang.so')
    flags = argv[cut + 1:]
    for name in ('source', 'out', 'stubs', 'rom', 'segments', 'config'):
        if getattr(args, name):
            setattr(args, name, os.path.abspath(getattr(args, name)))
    os.makedirs(args.out, exist_ok=True)
    os.makedirs(args.stubs, exist_ok=True)

    segments = []
    for name, objects in read_spec(args.source, args.spec, args.clang, flags):
        units = [u for o in objects if not o.startswith(('assets/', 'baserom/')) for u in split_joined(args.source, o)]
        if units and (not args.only or name in args.only):
            segments.append((name, units))
    intrinsics = set()
    for root, _, files in os.walk(os.path.join(args.source, 'include')):
        for f in files:
            if f.endswith('.h'):
                text = open(os.path.join(root, f), encoding='utf-8', errors='replace').read()
                for m in re.finditer(r'#\s*pragma\s+intrinsic\s*\(([^)]*)\)', text):
                    intrinsics |= {n.strip() for n in m[1].split(',')}

    todo = list(dict.fromkeys(u for _, units in segments for u in units))
    done, structs, total = {}, {}, [0, 0, 0, 0]
    with multiprocessing.Pool(args.jobs, start, (args, flags, intrinsics)) as pool:
        for unit, parts, layout in pool.imap(work, todo, 4):
            done[unit] = parts
            for name, row in layout.items():
                if row and row not in structs.setdefault(name, []):
                    structs[name].append(row)
    bad = []
    for name, units in segments:
        out_path = safe_out_path(args.out, name + '.txt')
        os.makedirs(os.path.dirname(out_path), exist_ok=True)
        with open(out_path, 'w') as f:
            for unit in units:
                for path, kind, errors, lines in done[unit]:
                    f.write(f'U\t{path}\t{kind}\t{errors}\n')
                    f.writelines('\t'.join(line) + '\n' for line in lines)
                    total[3] += sum(line[0] == 'F' for line in lines)
                    if kind == 's':
                        total[2] += 1
                    else:
                        total[0] += 1
                        total[1] += errors == 0
                        if errors:
                            bad.append(f'{path} ({errors})')
    with open(os.path.join(args.out, 'structs.txt'), 'w') as f:
        for name in sorted(structs):
            for rows in structs[name]:
                f.writelines('\t'.join(row) + '\n' for row in rows)
    print(f'{len(segments)} segments, {total[0]} C files, {total[1]} without an error, {total[2]} assembly files, '
          f'{total[3]} functions, {len(structs)} structs')
    if bad:
        print('with errors:', *bad[:60])


if __name__ == '__main__':
    main()
