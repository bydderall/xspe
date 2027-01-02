#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""heatmap.py - which guest instructions, and which chains of two and three, a kit's recompiled blocks ran and paid for.

  heatmap.py FILE [--by runs|cost] [--top N] [--guest NAME] [--svg OUT] [--blocks N]

FILE is what a kit built with -DXSPE_GUEST_PROFILE=ON writes for --heatmap FILE (docs/run.md): JSON lines, one for each
guest's sums, each instruction and each chain. A cost is times run x the price of the plan that was taken, in thousandths
of a cycle; what the interpreter ran and what no plan made has none. --svg writes the same lists as a bar chart. --blocks
lists the N blocks whose instructions ran most, by address: of those that were still there at the run's end.
"""
import argparse
import html
import json
import sys


def read(lines):
    """-> {guest: {"total": row, "block": [row...], 1: [row...], 2: [...], 3: [...]}}, the numbered lists by how many
    instructions a row names"""
    guests = {}
    for n, line in enumerate(lines, 1):
        if not line.strip():
            continue
        try:
            row = json.loads(line)
            g = guests.setdefault(row["guest"], {"total": None, "block": [], 1: [], 2: [], 3: []})
            if row["kind"] == "total":
                g["total"] = row
            elif row["kind"] == "block":
                g["block"].append((row["pc"], row["len"], row["runs"]))
            else:
                g[len(row["names"])].append(row)
        except (ValueError, KeyError) as e:
            raise SystemExit(f"heatmap.py: line {n} is not a heatmap's: {e}")
    for name, g in guests.items():
        if g["total"] is None:
            raise SystemExit(f"heatmap.py: {name} has no line of its sums: the file is cut")
    return guests


def ranked(g, size, by, top):
    """the TOP rows of SIZE instructions BY runs or cost -> [(names, value, share of the whole, row)]

    The whole is every instruction's runs or cost, for the chains too: a chain's share says how much of the run stood in
    it, and as chains overlap their shares do not add up to one."""
    whole = sum(r[by] for r in g[1]) or 1
    rows = sorted((r for r in g[size] if r[by]), key=lambda r: (-r[by], r["names"]))[:top]
    return [(" + ".join(r["names"]), r[by], r[by] * (size if by == "runs" else 1) / whole, r) for r in rows]


HEAD = {1: "instructions", 2: "chains of two", 3: "chains of three"}


def said(name, g):
    t = g["total"]
    runs = sum(r["runs"] for r in g[1])
    interp, bare = (sum(r[k] for r in g[1]) for k in ("interpreted", "unpriced"))
    out = [f"{name}: {t['insns']} instructions in {t['entries']} entries of blocks; the blocks' exits say {t['ran']}"
           f" ({(t['insns'] - t['ran']) / (t['ran'] or 1):+.2%})",
           f"  interpreted {interp / (runs or 1):.2%}, native with no price {bare / (runs or 1):.2%}"]
    if t["lost2"] or t["lost3"]:
        out.append(f"  chains with no place in the kit's table, by runs: of two {t['lost2']}, of three {t['lost3']}")
    return out


def table(name, g, by, top):
    out = said(name, g)
    for size in (1, 2, 3):
        rows = ranked(g, size, by, top)
        out.append(f"  {HEAD[size]} by {by}")
        for names, value, share, r in rows:
            each = f"  {r['cost'] / 1000 / r['runs']:8.2f} cycles each"
            out.append(f"  {share:7.2%} {value:>16}{each}  {names}")
    return "\n".join(out)


def blocks(g, top):
    """the TOP blocks by what they ran, each with its share of every instruction -> the lines"""
    whole = g["total"]["insns"] or 1
    gone = g["total"].get("gone", 0)
    out = [f"  blocks, by instructions run; {gone / whole:.2%} ran in blocks that were dropped before the end"]
    for pc, n, runs in sorted(g["block"], key=lambda b: (-b[1] * b[2], b[0]))[:top]:
        out.append(f"  {n * runs / whole:7.2%} {runs:>16} times {n:3} instructions  {pc:#x}")
    return "\n".join(out)


def svg(guests, by, top):
    """one bar for each row, its length the share"""
    body, y = [], 20
    for name, g in guests.items():
        for size in (1, 2, 3):
            body.append(f'<text x="8" y="{y}" font-weight="bold">{html.escape(name)}: {HEAD[size]} by {by}</text>')
            y += 8
            for names, _, share, _ in ranked(g, size, by, top):
                y += 16
                body.append(f'<rect x="420" y="{y - 11}" width="{min(share, 1) * 400:.1f}" height="13" fill="#3b6ea5"/>'
                            f'<text x="412" y="{y}" text-anchor="end">{html.escape(names)}</text>'
                            f'<text x="{426 + min(share, 1) * 400:.1f}" y="{y}">{share:.1%}</text>')
            y += 32
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="900" height="{y}" font-family="sans-serif" font-size="12">'
            f'<rect width="100%" height="100%" fill="white"/>' + "\n".join(body) + "</svg>\n")


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("file")
    p.add_argument("--by", choices=("runs", "cost"), default="cost")
    p.add_argument("--top", type=int, default=20)
    p.add_argument("--guest")
    p.add_argument("--svg")
    p.add_argument("--blocks", type=int, default=0)
    a = p.parse_args(argv)
    with open(a.file, encoding="utf-8") as f:
        guests = read(f)
    if a.guest:
        if a.guest not in guests:
            raise SystemExit(f"heatmap.py: no guest {a.guest} in the file (it has {', '.join(guests)})")
        guests = {a.guest: guests[a.guest]}
    for name, g in guests.items():
        print(table(name, g, a.by, a.top))
        if a.blocks:
            print(blocks(g, a.blocks))
    if a.svg:
        with open(a.svg, "w", encoding="utf-8") as f:
            f.write(svg(guests, a.by, a.top))
    return 0


if __name__ == "__main__":
    sys.exit(main())
