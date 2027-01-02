#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""elf.py ELF > SEGMENTS: an ELF file's allocated sections as the list that xdec reads (load.lisp), beside the file."""
import os
import struct
import sys


def main():
    path = sys.argv[1]
    data = open(path, "rb").read()
    wide, end = data[4] == 2, "<" if data[5] == 1 else ">"
    head = struct.unpack_from(end + ("HHIQQQIHHHHHH" if wide else "HHIIIIIHHHHHH"), data, 16)
    shoff, shentsize, shnum, shstrndx = head[5], head[10], head[11], head[12]
    rows = [struct.unpack_from(end + ("IIQQQQIIQQ" if wide else "IIIIIIIIII"), data, shoff + k * shentsize)
            for k in range(shnum)]
    names = rows[shstrndx][4]
    for name, kind, flags, addr, off, size, *_ in rows:
        if not flags & 2 or not size:
            continue
        text = data[names + name:data.index(b"\0", names + name)].decode()
        f = ("x" if flags & 4 else "") + ("w" if flags & 1 else "") + ("z" if kind == 8 else "")
        print(os.path.basename(path), "%x %x %x" % (off, addr, size), f or "r", text)


if __name__ == '__main__':
    main()
