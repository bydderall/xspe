#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""tools/prof/heatmap.py on a file of a few lines, its shares worked out by hand."""
import pathlib
import sys
import unittest

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "tools" / "prof"))
import heatmap as hm  # noqa: E402

LINES = """{"guest":"rec","kind":"total","entries":10,"insns":40,"ran":38,"lost2":0,"lost3":3,"gone":4}
{"guest":"rec","kind":"block","pc":4096,"len":2,"runs":3}
{"guest":"rec","kind":"block","pc":8192,"len":5,"runs":6}
{"guest":"rec","kind":"insn","names":["add"],"runs":20,"interpreted":0,"unpriced":0,"cost":6000}
{"guest":"rec","kind":"insn","names":["ldr"],"runs":10,"interpreted":0,"unpriced":10,"cost":0}
{"guest":"rec","kind":"insn","names":["mul"],"runs":10,"interpreted":2,"unpriced":0,"cost":18000}
{"guest":"rec","kind":"chain","names":["add","ldr"],"runs":10,"cost":3000}
{"guest":"rec","kind":"chain","names":["add","ldr","mul"],"runs":7,"cost":15000}
""".splitlines()


class Heatmap(unittest.TestCase):
    def test_ranked(self):
        g = hm.read(LINES)["rec"]
        self.assertEqual([r[:3] for r in hm.ranked(g, 1, "runs", 2)], [("add", 20, 0.5), ("ldr", 10, 0.25)])
        self.assertEqual([r[:3] for r in hm.ranked(g, 1, "cost", 9)], [("mul", 18000, 0.75), ("add", 6000, 0.25)])
        self.assertEqual([r[:3] for r in hm.ranked(g, 2, "runs", 9)], [("add + ldr", 10, 0.5)])   # 20 of the 40
        self.assertEqual([r[:3] for r in hm.ranked(g, 3, "cost", 9)], [("add + ldr + mul", 15000, 0.625)])

    def test_said(self):
        t = hm.table("rec", hm.read(LINES)["rec"], "cost", 5)
        self.assertIn("(+5.26%)", t)
        self.assertIn("interpreted 5.00%, native with no price 25.00%", t)
        self.assertIn("of two 0, of three 3", t)

    def test_blocks(self):
        rows = hm.blocks(hm.read(LINES)["rec"], 1).splitlines()
        self.assertEqual(len(rows), 2)
        self.assertIn("10.00% ran in blocks that were dropped", rows[0])
        self.assertEqual(rows[1].split(), ["75.00%", "6", "times", "5", "instructions", "0x2000"])

    def test_svg(self):
        self.assertEqual(hm.svg(hm.read(LINES), "runs", 1).count("<rect x="), 3)

    def test_cut(self):
        with self.assertRaises(SystemExit):
            hm.read(LINES[1:])
        with self.assertRaises(SystemExit):
            hm.read([LINES[0][:30]])


if __name__ == "__main__":
    unittest.main()
