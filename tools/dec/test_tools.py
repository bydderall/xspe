#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/dec Python helpers and tools/dec/main.lisp arg-address hex parsing."""

import os
import struct
import subprocess
import sys
import tempfile
import types
import unittest

TOOLS_DEC = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(TOOLS_DEC, '..', '..'))
sys.path.insert(0, TOOLS_DEC)

import elf  # noqa: E402
import rom  # noqa: E402
import score  # noqa: E402
import scoretypes  # noqa: E402
import truth  # noqa: E402

CTIL_BIN = None


class ToolsDecTests(unittest.TestCase):
    def test_imports_have_main_guards(self):
        self.assertTrue(callable(elf.main))
        self.assertTrue(callable(scoretypes.main))

    def test_rom_safe_out_path(self):
        with tempfile.TemporaryDirectory() as td:
            ok = rom.safe_out_path(td, 'code.bin')
            self.assertEqual(ok, os.path.join(os.path.abspath(td), 'code.bin'))
            with self.assertRaises(SystemExit):
                rom.safe_out_path(td, '../escape.bin')
            with self.assertRaises(SystemExit):
                rom.safe_out_path(td, '/etc/passwd')

    def test_truth_safe_out_path(self):
        with tempfile.TemporaryDirectory() as td:
            ok = truth.safe_out_path(td, 'code.txt')
            self.assertEqual(ok, os.path.join(os.path.abspath(td), 'code.txt'))
            with self.assertRaises(SystemExit):
                truth.safe_out_path(td, '../escape.txt')
            with self.assertRaises(SystemExit):
                truth.safe_out_path(td, '/tmp/escape.txt')

    def test_rom_yaz0_corrupt_backref(self):
        # Header: 'Yaz0', uncompressed size = 4, 8 zero bytes; flags = 0x00 (backref copy), dist=5 (> len(out)=0)
        payload = b'Yaz0' + struct.pack('>I', 4) + b'\x00' * 8 + bytes([0x00, 0x10, 0x04])
        with self.assertRaises(ValueError):
            rom.yaz0(payload)

    def test_truth_jobs_default_and_missing_libclang(self):
        ap = truth.build_arg_parser()
        args = ap.parse_args(['src', 'out', '--spec', 'spec', '--stubs', 'stubs'])
        self.assertEqual(args.jobs, os.cpu_count() or 1)
        with tempfile.TemporaryDirectory() as td:
            p = subprocess.run(
                [sys.executable, os.path.join(TOOLS_DEC, 'truth.py'),
                 td, td, '--spec', 'spec', '--stubs', td, '--libclang', ''],
                capture_output=True, text=True,
            )
            self.assertNotEqual(p.returncode, 0)
            self.assertIn('libclang not found', p.stderr)

    def test_score_name_overlap_empty_funcs(self):
        empty = types.SimpleNamespace(funcs=[])
        nonempty = types.SimpleNamespace(funcs=[types.SimpleNamespace(at=0x1000)])
        self.assertFalse(score.name_overlap([empty, nonempty], empty))

    def test_scoretypes_macro_array_bounds(self):
        self.assertEqual(scoretypes.parse_array_count(''), 1)
        self.assertEqual(scoretypes.parse_array_count('4'), 4)
        self.assertEqual(scoretypes.parse_array_count('0x10'), 16)
        self.assertEqual(scoretypes.parse_array_count('MAX_COUNT'), 1)
        self.assertEqual(scoretypes.parse_array_count('MAX_COUNT + 1'), 1)
        t = object.__new__(scoretypes.Truth)
        t.structs = {'S': (16, [(0, 'int a[MAX_COUNT]'), (4, 'u32 b[2]')])}
        t.cache = {}
        sc = t.scalars('S')
        self.assertIn((0, 4), sc)
        self.assertIn((4, 4), sc)
        self.assertIn((8, 4), sc)

    def test_main_arg_address_hex_parsing(self):
        if not CTIL_BIN:
            return
        with tempfile.TemporaryDirectory() as td:
            harness = os.path.join(td, 'hextest.lisp')
            # Extract parse-hex-byte and arg-address from tools/dec/main.lisp and exercise via stubbed host-arg-byte
            with open(os.path.join(TOOLS_DEC, 'main.lisp'), encoding='utf-8') as mf:
                src = mf.read()
            start = src.index('(defun parse-hex-byte')
            end = src.index('(define-entry main')
            fns = src[start:end]
            with open(harness, 'w', encoding='utf-8') as f:
                f.write('(defpackage :core.dec (:use :cl))\n(in-package :core.dec)\n')
                f.write('(defmacro wrap (w x) `(logand ,x ,(1- (ash 1 w))))\n')
                f.write('(defparameter *args* #("10000" "1A2b3C" "0xCAFE" "0XdeadBEEF" "0x" "12G4" "0x12_3"))\n')
                f.write('(defun host-arg-byte (n k)\n')
                f.write('  (let ((s (aref *args* n)))\n')
                f.write('    (if (< k (length s)) (char-code (char s k)) -1)))\n')
                f.write(fns + '\n')
                f.write('(dotimes (i (length *args*)) (format t "~D=~X~%" i (arg-address i)))\n')
            p = subprocess.run([CTIL_BIN, '--eval', harness], capture_output=True, text=True)
            self.assertEqual(p.returncode, 0, p.stderr)
            self.assertEqual(
                p.stdout.strip().splitlines(),
                ['0=10000', '1=1A2B3C', '2=CAFE', '3=DEADBEEF', '4=0', '5=0', '6=0'],
            )


if __name__ == '__main__':
    argv = [sys.argv[0]]
    i = 1
    while i < len(sys.argv):
        if sys.argv[i] == '--ctil' and i + 1 < len(sys.argv):
            CTIL_BIN = sys.argv[i + 1]
            i += 2
        else:
            argv.append(sys.argv[i])
            i += 1
    unittest.main(argv=argv)
