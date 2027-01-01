#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""crooked.py IMAGE OUT entry|imports|far: an unsigned program with one fault (image.cmake): ENTRY, its entry's descriptor
names an address outside its code; IMPORTS, its module parameters' table of imports ends before it starts; FAR, its first
part is above 4 GiB"""
import struct
import sys

PART_PRX = 0x60000002

data = bytearray(open(sys.argv[1], "rb").read())
entry, phoff = struct.unpack_from(">QQ", data, 24)
parts = [struct.unpack_from(">IIQQQQ", data, phoff + 56 * i) for i in range(struct.unpack_from(">H", data, 56)[0])]


def at(address):
    for kind, _, offset, where, _, size in parts:
        if kind == 1 and where <= address < where + size:
            return offset + address - where
    sys.exit("crooked.py: no part of %s holds %x" % (sys.argv[1], address))


if sys.argv[3] == "entry":
    struct.pack_into(">I", data, at(entry), 0xF0000010)
elif sys.argv[3] == "far":
    struct.pack_into(">Q", data, phoff + 16, 0x100000000 + parts[0][3])
else:
    prx = at(next(p[3] for p in parts if p[0] == PART_PRX))
    imports = struct.unpack_from(">I", data, prx + 24)[0]
    struct.pack_into(">I", data, prx + 28, imports - 4)
open(sys.argv[2], "wb").write(data)
