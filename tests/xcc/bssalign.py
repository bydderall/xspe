# SPDX-License-Identifier: GPL-3.0-or-later
"""Check the same static addresses in a running ELF, the PE image and a separate COFF TU."""
from pathlib import Path
import shutil
import struct
import subprocess
import sys

import peexec

src, xcc, nodirs, cbcaot, out = map(Path, sys.argv[1:])
out.mkdir(parents=True, exist_ok=True)


def run(*args):
    subprocess.run(args, cwd=out, check=True)


run(xcc, '-c', src, '-o', 'native.o')
run(xcc, 'native.o', '-o', 'native')
assert (out / 'native').read_bytes()[:4] == b'\x7fELF'
run(out / 'native')

# Use the packaged-driver lookup with a synthetic PE runtime, even without a Windows SDK.
shutil.copy2(nodirs, out / 'xcc')
shutil.copy2(cbcaot, out / 'cbcaot')
(out / 'libc').mkdir(exist_ok=True)
for folder in ('tools/xcc/libc', 'src/os/*/libc'):  # a dist has the systems' files beside C's own
    for file in src.parents[2].glob(folder + '/*.c'):
        shutil.copy2(file, out / 'libc')
peexec.make_template(out / 'cbcaot_exe_win64.exe', peexec.MACHINE_AMD64)
win = [out / 'xcc', '-t', 'x86_64-win64', '--os', 'windows']
run(*win, '-c', src, '-o', 'win.o')
run(*win, 'win.o', '-o', 'win.exe')
pe = out / 'win.exe'
base, end = peexec.verify_pe(pe, peexec.MACHINE_AMD64, True)
data = pe.read_bytes()
marker = struct.pack('<Q', 0x619347258adfbce0)
assert data.count(marker) == 1
addresses = struct.unpack_from('<4Q', data, data.index(marker) + 8)
for addr, alignment in zip(addresses, (1, 128, 256, 4096)):
    assert base <= addr < end and addr % alignment == 0, (hex(addr), alignment)
assert addresses[-1] + 4097 <= end
print('PE addresses', *map(hex, addresses))

# TU .bss omits the image words. Check both the COFF alignment flag and symbol offsets.
run(*win, '--native', '--exe', 'tu.img', src)
run(cbcaot, '--format=coff', '--tu-obj', 'tu.obj', 'tu.img')
obj = (out / 'tu.obj').read_bytes()
symtab, count = struct.unpack_from('<II', obj, 8)
# The three sections are .text, .data, .bss in this order.
assert obj[100:104] == b'.bss'
assert struct.unpack_from('<I', obj, 136)[0] >> 20 & 15 == 13  # IMAGE_SCN_ALIGN_4096BYTES
symbols = {}
for i in range(count):
    name, offset, section = struct.unpack_from('<8sIH', obj, symtab + 18 * i)
    if section == 3:
        symbols[name.rstrip(b'\0')] = offset
for name, alignment in [(b'a', 128), (b'b', 256), (b'c', 4096)]:
    assert symbols[name] % alignment == 0, (name, symbols)

# No native image guarantees an alignment beyond its page on every target.
(out / 'over.c').write_text('int over __attribute__((aligned(8192))); int main(void) { return over; }\n')
bad = subprocess.run([xcc, 'over.c', '-o', 'over'], cwd=out, capture_output=True, text=True)
assert bad.returncode and '8192' in bad.stderr and '4096' in bad.stderr, bad
