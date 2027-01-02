#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""rom.py - take the code files of an N64 ROM apart for the decompiler.

  python3 rom.py ROM OUTDIR --segments SEGMENTS.csv [--config CONFIG.yml]

ROM is in any of the three byte orders. SEGMENTS.csv ("name,address in hex") names the files in the order of the DMA
table; a file with an address is code. CONFIG.yml, if given, says where the microcode for the RSP lies ("incbins").
Nothing of a game is in this script: the DMA table and the sizes of an overlay's sections are read from the ROM, and
an overlay's address in the CSV is checked against the game's own tables of overlays.

OUTDIR gets one file for each code file and `segments.txt`, a line for each segment:

  FILE OFFSET ADDRESS SIZE FLAGS NAME        (numbers in hex, without 0x)

FLAGS: x code, w written, z zero and not in the file (OFFSET is 0), r anything else. NAME is the file's name, a dot,
and what it is: text, data, rodata, bss, rsp (microcode, not the CPU's code), reloc (an overlay's relocation table).

Yaz0: a byte of eight flags, highest first, 1 a literal byte, 0 a copy of two or three bytes: 4 bits of length,
12 of distance, and a third byte of length when the 4 bits are zero.
"""

import argparse
import bisect
import os
import re
import struct
import sys

MASK = 0xFFFFFFFF


def load(path):
    """The ROM in big-endian order, whatever order it is stored in."""
    with open(path, 'rb') as f:
        data = bytearray(f.read())
    magic = bytes(data[:4])
    if magic == b'\x80\x37\x12\x40':
        return bytes(data)
    if magic == b'\x37\x80\x40\x12':
        data[0::2], data[1::2] = data[1::2], data[0::2]
        return bytes(data)
    if magic == b'\x40\x12\x37\x80':
        data[0::4], data[1::4], data[2::4], data[3::4] = data[3::4], data[2::4], data[1::4], data[0::4]
        return bytes(data)
    raise SystemExit(f'{path}: not an N64 ROM')


def yaz0(src):
    size = struct.unpack_from('>I', src, 4)[0]
    out = bytearray()
    at = 16
    while len(out) < size:
        flags = src[at]
        at += 1
        if flags == 0xFF:
            out += src[at:at + 8]
            at += 8
            continue
        for bit in (128, 64, 32, 16, 8, 4, 2, 1):
            if flags & bit:
                out.append(src[at])
                at += 1
                continue
            if len(out) >= size:
                break
            b, c = src[at], src[at + 1]
            at += 2
            count = b >> 4
            if count:
                count += 2
            else:
                count = src[at] + 18
                at += 1
            back = ((b & 15) << 8 | c) + 1
            start = len(out) - back
            if start < 0:
                raise ValueError(f'corrupt yaz0 stream: back-reference {back} exceeds output length {len(out)}')
            if back >= count:
                out += out[start:start + count]
            else:
                piece = bytes(out[start:])
                out += (piece * (count // back + 1))[:count]
    return bytes(out[:size])


def dma_table(rom):
    """[(virtual start, virtual end, ROM start, ROM end)]. The first file starts at 0 and the table lists itself."""
    words = struct.unpack_from('>%dI' % (min(len(rom), 1 << 20) // 4), rom)
    for i in range(0, len(words) - 12, 4):
        if words[i] or words[i + 2] or words[i + 3] or not words[i + 1] or words[i + 4] != words[i + 1]:
            continue
        rows = []
        for j in range(i, len(words) - 3, 4):
            if not any(words[j:j + 4]):
                break
            rows.append(words[j:j + 4])
        if len(rows) > 2 and all(a[1] == b[0] or b[0] > a[1] for a, b in zip(rows, rows[1:])) \
                and any(r[0] == i * 4 for r in rows):
            return rows
    raise SystemExit('no DMA table found')


class Rom:
    def __init__(self, path, segments):
        self.data = load(path)
        self.rows = dma_table(self.data)
        self.names, self.address = [], {}
        with open(segments) as f:
            for line in f.read().splitlines()[1:]:
                name, _, address = line.partition(',')
                self.names.append(name.strip())
                if address.strip():
                    self.address[name.strip()] = int(address, 16)
        if len(self.names) != len(self.rows):
            print(f'warning: {len(self.names)} names for {len(self.rows)} files', file=sys.stderr)
        self.index = {name: i for i, name in enumerate(self.names)}

    def file(self, name):
        start, end, rom, rom_end = self.rows[self.index[name]]
        if rom == MASK or rom_end == MASK:
            return b''
        if rom_end:
            return yaz0(self.data[rom:rom_end])
        return self.data[rom:rom + end - start]


def words_of(data):
    return struct.unpack('>%dI' % (len(data) // 4), data[:len(data) & ~3])


def overlay_sections(data):
    """(text, data, rodata, bss, offset of the table) of an overlay, or None. Its last word is the table's distance
    from the end; the table starts with the four sizes and the count of its entries."""
    if len(data) < 32:
        return None
    back = struct.unpack_from('>I', data, len(data) - 4)[0]
    if back & 3 or not 20 <= back <= len(data):
        return None
    at = len(data) - back
    text, dat, rodata, bss, count = struct.unpack_from('>5I', data, at)
    if text + dat + rodata != at or 20 + 4 * count > back:
        return None
    return text, dat, rodata, bss, at


def s16(x):
    return (x & 0xFFFF) - ((x & 0x8000) << 1)


LOADS = {0x20, 0x21, 0x22, 0x23, 0x24, 0x25, 0x26, 0x27, 0x30, 0x31, 0x35, 0x37}
STORES = {0x28, 0x29, 0x2A, 0x2B, 0x2E, 0x38, 0x39, 0x3D, 0x3F}


def references(words, base):
    """(index, kind, address) for each address that code makes of two halves: kind l load, s store, a address,
    j a load through an index whose value is jumped to. `lui` is followed along straight code, which is enough for
    statistics."""
    high, out, table = {}, [], {}
    for i, w in enumerate(words):
        op, rs, rt, rd = w >> 26, w >> 21 & 31, w >> 16 & 31, w >> 11 & 31
        if op == 15:
            high[rt] = (w & 0xFFFF) << 16
            continue
        if op == 9 or op == 13:
            if rs in high:
                low = s16(w) if op == 9 else w & 0xFFFF
                out.append((i, 'a', high[rs] + low & MASK))
            high.pop(rt, None) if rt != rs else None
        elif op in LOADS or op in STORES:
            if rs in high:
                address = high[rs] + s16(w) & MASK
                out.append((i, 's' if op in STORES else 'l', address))
                if op == 0x23:
                    table[rt] = (i, address)
            if op in LOADS and op < 0x30:
                high.pop(rt, None)
        elif op == 0:
            fn = w & 63
            if fn == 33 and rd in (rs, rt) and rd in high:
                continue                        # lui at; addu at, at, index
            if fn == 8:
                if rs != 31 and rs in table and i - table[rs][0] < 8:
                    out.append((i, 'j', table[rs][1]))
                elif rs == 31:
                    high, table = {}, {}
            elif fn not in (9, 12, 13):
                high.pop(rd, None)
    return out


def longest(seq):
    """For each prefix of seq the length of its longest non-decreasing subsequence."""
    tails, out = [], [0]
    for x in seq:
        k = bisect.bisect_right(tails, x)
        tails[k:k + 1] = [x]
        out.append(len(tails))
    return out


def rodata_start(text, text_base, start, end):
    """Where .rodata starts in [start, end). The linker lays out .data and .rodata each in the units' order, and so is
    the code: the first use of an address grows with the address in .data, falls back at the boundary and grows again.
    The boundary is where the longest growing runs on both sides are longest together. It lies above every address that
    is stored to and not above the first jump table."""
    refs = references(text, text_base)
    first = {}
    for i, _, a in refs:
        if start <= a < end:
            first.setdefault(a, i)
    tables = [a for _, k, a in refs if k == 'j' and start <= a < end]
    limit = min(tables) if tables else end
    stored = [a for _, k, a in refs if k == 's' and start <= a < limit]
    floor = max(stored) + 4 if stored else start
    order = sorted(first)
    below = longest([first[a] for a in order])
    above = longest([-first[a] for a in reversed(order)])[::-1]
    best, where = -1, limit
    for k, a in enumerate(order + [end]):
        if floor <= a <= limit and a & 15 == 0 and below[k] + above[k] > best:
            best, where = below[k] + above[k], a
    return where


def bss_sizes(words, start):
    """The likely end of the zeroed memory that starts at `start`: code that clears it makes both addresses close to
    each other."""
    refs = references(words, 0)
    at = [i for i, k, a in refs if k == 'a' and a == start]
    ends = [a for i, k, a in refs if k == 'a' and a > start and any(abs(i - j) < 8 for j in at)]
    return min(ends) if ends else None


def table_addresses(codes, rows):
    """virtual ROM start -> (start, end) in memory, from tables of (ROM start, ROM end, start, end) in the code."""
    wanted = {r[0]: r[1] for r in rows if r[0]}
    out = {}
    for data in codes:
        w = words_of(data)
        for i in range(len(w) - 3):
            if wanted.get(w[i]) == w[i + 1] and w[i + 2] >> 24 == 0x80 and w[i + 3] > w[i + 2]:
                out[w[i]] = (w[i + 2], w[i + 3])
    return out


def incbins(path):
    out = []
    if path:
        for m in re.finditer(r'name: (\S+)\s+segment: (\S+)\s+vram: (\S+)\s+size: (\S+)', open(path).read()):
            out.append((m[1], m[2], int(m[3], 16), int(m[4], 16)))
    return out


def safe_out_path(out_dir, filename):
    root = os.path.normpath(os.path.abspath(out_dir))
    path = os.path.normpath(os.path.join(root, filename))
    if not path.startswith(root + os.sep):
        raise SystemExit(f'segment name escapes output directory: {filename!r}')
    return path


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('rom')
    ap.add_argument('out')
    ap.add_argument('--segments', required=True)
    ap.add_argument('--config')
    args = ap.parse_args()
    rom = Rom(args.rom, args.segments)
    os.makedirs(args.out, exist_ok=True)
    bins = incbins(args.config)
    lines, entry_words = [], ()

    def emit(file, off, address, size, flags, name):
        if size:
            lines.append(f'{file} {off:x} {address:x} {size:x} {flags} {name}')

    files = {name: rom.file(name) for name in rom.names if name in rom.address}
    plain = [name for name in files if not overlay_sections(files[name])]
    known = table_addresses([files[n] for n in plain], rom.rows)
    starts = sorted(rom.address.values())
    checked = wrong = 0
    for name, data in files.items():
        address = rom.address[name]
        out_path = safe_out_path(args.out, name + '.bin')
        os.makedirs(os.path.dirname(out_path), exist_ok=True)
        with open(out_path, 'wb') as f:
            f.write(data)
        file = name + '.bin'
        sections = overlay_sections(data)
        if sections:
            text, dat, rodata, bss, table = sections
            row = known.get(rom.rows[rom.index[name]][0])
            if row:
                checked += 1
                if row != (address, address + len(data) + bss):
                    wrong += 1
                    print(f'warning: {name}: the game has {row[0]:x}-{row[1]:x}', file=sys.stderr)
            emit(file, 0, address, text, 'x', name + '.text')
            emit(file, text, address + text, dat, 'w', name + '.data')
            emit(file, text + dat, address + text + dat, rodata, 'r', name + '.rodata')
            emit(file, table, address + table, len(data) - table, 'r', name + '.reloc')
            emit(file, 0, address + len(data), bss, 'z', name + '.bss')
            continue
        if data[:4] == b'\x80\x37\x12\x40':
            # The header and the boot loader; the program's first code is the rest.
            entry = struct.unpack_from('>I', data, 8)[0]
            emit(file, 0x1000, entry, len(data) - 0x1000, 'x', name + '.text')
            entry_words = words_of(data[0x1000:])
            continue
        end = address + len(data)
        ucode = sorted((a, a + n) for m, s, a, n in bins if s == name and m.endswith('Text'))
        if ucode:
            text_end, data_start = ucode[0][0], ucode[-1][1]
        else:
            # The last return and its delay slot end the code.
            w = words_of(data)
            text_end = data_start = address + (max(i for i, x in enumerate(w) if x == 0x03E00008) * 4 + 8 + 15 & ~15)
        text = words_of(data[:text_end - address])
        split = rodata_start(text, address, data_start, end)
        emit(file, 0, address, text_end - address, 'x', name + '.text')
        emit(file, text_end - address, text_end, data_start - text_end, 'r', name + '.rsp')
        emit(file, data_start - address, data_start, split - data_start, 'w', name + '.data')
        emit(file, split - address, split, end - split, 'r', name + '.rodata')
        after = [s for s in starts if s >= end]
        bss_end = None
        if any(a == end for _, _, a in references(entry_words, 0)):
            # The entry clears this one, and makes the size with one `li`.
            sizes = [w & 0xFFFF for w in entry_words[:8] if w >> 26 in (9, 13) and w >> 21 & 31 == 0]
            bss_end = end + sizes[0] if sizes else None
        for other in plain:
            bss_end = bss_end or bss_sizes(words_of(files[other]), end)
        if not bss_end:
            bss_end = after[0] if after else end
        emit(file, 0, end, bss_end - end, 'z', name + '.bss')
        if ucode and after and bss_end < after[0]:
            # Memory that is neither loaded nor cleared: buffers.
            emit(file, 0, bss_end, after[0] - bss_end, 'z', name + '.noload')
    with open(os.path.join(args.out, 'segments.txt'), 'w') as f:
        f.write('\n'.join(lines) + '\n')
    print(f'{len(rom.rows)} files, {len(files)} with code, {len(lines)} segments; '
          f'{checked} overlays checked against the game\'s tables, {wrong} differ')


if __name__ == '__main__':
    main()
