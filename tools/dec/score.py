#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""score.py - align a decompiler's functions with the source's, and measure the decompiler.

  python3 score.py DIR FUNCTIONS [--truth DIR] [--map MAP] [--units FILE] [--names FILE] [--segment NAME ...]
                   [--rounds N] [--blind] [--verbose]

DIR is what rom.py wrote, the truth (DIR/truth) what truth.py wrote. Numbers in the files are hex without 0x, but for
the counts.

  FUNCTIONS  a line for each function: ADDRESS SIZE [PARAMETERS [GOTOS]]; the two counts are decimal, - if not known
  --units    a line for each translation unit: FIRST-ADDRESS LAST-ADDRESS
  --names    a line for each name: ADDRESS NAME

Both sequences of a segment are in link order, so they are aligned by dynamic programming [NEEDLEMAN70]: a pair of a
function in the binary and one in the source has a score, a function that only one side has costs a gap. A pair's score
is a log-likelihood ratio, that of the evidence if the two are the same function against that if they are two taken at
random:

  * the length of the code against the number of nodes of the syntax tree;
  * the number of calls, of distinct callees, of indirect calls and of jump tables;
  * a unit starts at a multiple of 16 bytes;
  * the names of the callees and of the callers. At first none is known; each round gives the functions the names of the
    round before, for all segments together, until the map stays the same. A callee that few call says more than one
    that everybody does, and a caller that calls little more than one that calls everything;
  * then, in a unit whose calls do not agree, its functions in any order, as an optimizer may have changed it.

MAP gets a line for each function of the binary: ADDRESS SIZE CONFIDENCE NAME UNIT, with - - where the source has
none. CONFIDENCE is of 1000: how much worse the best alignment is that does not have this pair.

The share of the calls whose target has the name that the source calls there checks the map. It is not independent of
it, as names are evidence; --blind aligns without them, and then it is.

[NEEDLEMAN70] S. Needleman, C. Wunsch, "A general method applicable to the search for similarities in the amino acid
sequence of two proteins", Journal of Molecular Biology 48(3), 1970, https://doi.org/10.1016/0022-2836(70)90057-4
"""

import argparse
import bisect
import collections
import math
import os
import re
import struct
import sys

GAP = -10.0         # one function that the other side does not have
FAR = -1e18


class Func:
    """One of the binary."""
    __slots__ = ('at', 'size', 'params', 'gotos', 'length', 'calls', 'indirect', 'tables')

    def __init__(self, at, size, params, gotos, words):
        self.at, self.size, self.params, self.gotos = at, size, params, gotos
        while words and words[-1] == 0:
            words = words[:-1]
        self.length = max(1, len(words))
        self.calls = [(at & 0xF0000000) | (w & 0x3FFFFFF) << 2 for w in words if w >> 26 == 3]
        self.indirect = sum(w & 0xFC00003F == 9 for w in words)
        self.tables = sum(w & 0xFC00003F == 8 and w >> 21 & 31 != 31 for w in words)


class Source:
    """One of the source."""
    __slots__ = ('name', 'alias', 'unit', 'first', 'asm', 'size', 'params', 'locals', 'calls', 'maybe', 'indirect',
                 'switches', 'gotos', 'static')

    def __init__(self, row, unit, first, asm):
        self.name, self.static, self.size, self.unit, self.first, self.asm = \
            row[1], row[2] == 'static', int(row[4]), unit, first, asm
        self.params = None if row[6] == '-' else int(row[6])
        self.alias, self.locals, self.calls, self.maybe = [], 0, [], []
        self.indirect = self.switches = self.gotos = 0


def read_truth(path):
    out, unit, first, asm = [], None, True, False
    units = []
    with open(path) as f:
        for line in f:
            row = line.rstrip('\n').split('\t')
            kind = row[0]
            if kind == 'U':
                unit, first, asm = row[1], True, row[2] == 's'
                units.append(unit)
            elif kind == 'F':
                out.append(Source(row, unit, first, asm))
                first = False
            elif kind == 'A':
                out[-1].alias.append(row[1])
            elif kind == 'L':
                out[-1].locals += 1
            elif kind == 'C':
                s = out[-1]
                s.calls = [n for n in row[1:] if n and n[0] not in '*?']
                s.maybe = [n[1:] for n in row[1:] if n.startswith('?')]
                s.indirect = row.count('*')
            elif kind == 'K':
                out[-1].switches, out[-1].gotos = int(row[3]), int(row[4])
    return out, units


class Segment:
    def __init__(self, name, funcs, source, units):
        self.name, self.funcs, self.source, self.units = name, funcs, source, units
        self.pairs = {}                 # index of the function -> (index of the source's, confidence)
        ratios = sorted(math.log(f.length) for f in funcs)
        nodes = sorted(math.log(s.size + 4) for s in source)
        self.scale = (ratios[len(ratios) // 2] - nodes[len(nodes) // 2]) if funcs and source else 0.0


def same(a, b, sharp, wide):
    """Log-likelihood ratio of two counts that are the same but for what a compiler does."""
    d = abs(a - b) / (1.0 + 0.15 * max(a, b))
    return sharp * min(1.0, math.log1p(max(a, b))) if d == 0 else -wide * min(d, 4.0)


class Scorer:
    """The score of each pair of one segment. What does not change from round to round is kept."""

    def __init__(self, seg, calls):
        """CALLS: the name of a function of any segment -> the set of names it calls."""
        self.seg, self.scale, self.plain = seg, None, {}
        where = collections.defaultdict(list)
        for j, s in enumerate(seg.source):
            where[s.name].append(j)
        self.callees = {a: sorted(j for c in names for j in where.get(c, ())) for a, names in calls.items()}
        self.wanted = [collections.Counter(s.calls) for s in seg.source]
        self.callers = collections.defaultdict(list)
        for j, w in enumerate(self.wanted):
            for name, k in w.items():
                self.callers[name].append((j, k))
        self.called = [collections.Counter()] * len(seg.funcs)
        self.weight, self.spread, self.coming = {}, {}, [()] * len(seg.funcs)

    def names(self, names, weight, coming, spread):
        """NAMES: address -> name, from the round before. WEIGHT: name -> what an agreement about a callee says.
        COMING: address -> the names of its callers, SPREAD: what an agreement about a caller says."""
        self.weight, self.spread = weight, spread
        self.coming = [sorted(coming.get(f.at, ()), key=lambda a: -spread[a])[:12] for f in self.seg.funcs]
        self.called = [collections.Counter(n for n in (names.get(t) for t in f.calls) if n in weight) if names
                       else collections.Counter() for f in self.seg.funcs]
        # Calls of a function that no source calls are the compiler's: 64-bit arithmetic, for example.
        self.counts = []
        for f in self.seg.funcs:
            calls = [t for t in f.calls if t not in names or names[t] in weight] if names else f.calls
            self.counts.append((len(calls), len(set(calls))))
        if self.scale != self.seg.scale:
            self.scale, self.plain = self.seg.scale, {}

    def evidence(self, i, j):
        f, s = self.seg.funcs[i], self.seg.source[j]
        size = math.log(s.size) if s.asm else math.log(s.size + 4) + self.scale
        z = (math.log(f.length) - size) / (0.12 if s.asm else 0.38)
        v = 1.6 - 0.5 * min(z * z, 16.0)
        if s.asm and f.length == s.size:
            v += 2.0
        if s.first and f.at & 15:
            v -= 12.0
        calls, targets = self.counts[i]
        v += same(calls, len(s.calls), 1.5, 3.0) + same(targets, len(self.wanted[j]), 1.5, 2.5)
        v += same(f.indirect, s.indirect, 1.5, 3.0)
        # A switch need not be a table, but a table is a switch.
        return v - 3.0 if f.tables and not s.switches else v + 1.0 if f.tables else v

    def agreement(self, name, k, w):
        """What w calls of NAME in the source say about k in the binary; no call at all says -3."""
        return 3.0 + self.weight[name] * min(k, w, 3) ** 0.5

    def row(self, i, low, high):
        if (i, low, high, self.counts[i]) not in self.plain:
            self.plain[i, low, high, self.counts[i]] = [self.evidence(i, j) for j in range(low, high)]
        row = self.plain[i, low, high, self.counts[i]]
        if self.called[i] or self.coming[i]:
            less = 3.0 * (len(self.called[i]) + len(self.coming[i]))
            row = [v - less for v in row]
            for name, k in self.called[i].items():
                callers = self.callers[name]
                for at in range(bisect.bisect_left(callers, (low, 0)), len(callers)):
                    j, w = callers[at]
                    if j >= high:
                        break
                    row[j - low] += self.agreement(name, k, w)
            # A function that code calls but no source is one of the compiler's helpers: no caller speaks against it.
            if self.coming[i]:
                for j in range(low, high):
                    if self.seg.source[j].name not in self.weight:
                        row[j - low] += 3.0 * len(self.coming[i]) - 2.0
            for name in self.coming[i]:
                for j in self.callees.get(name, ()):
                    if low <= j < high:
                        row[j - low] += 3.0 + self.spread[name]
        return row


def align(seg, scorer, refined):
    """Fills seg.pairs."""
    funcs, source = seg.funcs, seg.source
    n, m = len(funcs), len(source)
    seg.pairs = {}
    if not n or not m:
        return
    band = abs(n - m) + 30 + int(0.06 * max(n, m))
    slope = m / n
    low = [max(0, int(i * slope) - band) for i in range(n + 1)]
    high = [min(m, int(i * slope) + band) for i in range(n + 1)]
    low[0], high[n] = 0, m
    scores = [scorer.row(i, low[i], high[i]) for i in range(n)]

    def cell(row, i, j):
        return row[j - low[i]] if low[i] <= j <= high[i] else FAR
    # Forwards: the best of the first i functions with the first j sources; backwards: of what is left.
    fore = [[GAP * j for j in range(low[0], high[0] + 1)]]
    for i in range(1, n + 1):
        prev, row, best = fore[-1], [], FAR
        sc = scores[i - 1]
        for j in range(low[i], high[i] + 1):
            v = max(cell(prev, i - 1, j), best) + GAP
            if j and low[i - 1] <= j - 1 < high[i - 1]:
                v = max(v, prev[j - 1 - low[i - 1]] + sc[j - 1 - low[i - 1]])
            row.append(v)
            best = v
        fore.append(row)
    back = [None] * (n + 1)
    back[n] = [GAP * (m - j) for j in range(low[n], high[n] + 1)]
    for i in range(n - 1, -1, -1):
        nxt, sc, best = back[i + 1], scores[i], FAR
        row = [0.0] * (high[i] - low[i] + 1)
        for j in range(high[i], low[i] - 1, -1):
            v = max(cell(nxt, i + 1, j), best) + GAP
            if j < high[i] and low[i + 1] <= j + 1 <= high[i + 1]:
                v = max(v, nxt[j + 1 - low[i + 1]] + sc[j - low[i]])
            row[j - low[i]] = best = v
        back[i] = row
    total = fore[n][m - low[n]]
    pairs, i, j = {}, n, m
    while i and j:
        v = fore[i][j - low[i]]
        if low[i - 1] <= j - 1 < high[i - 1] and \
                abs(fore[i - 1][j - 1 - low[i - 1]] + scores[i - 1][j - 1 - low[i - 1]] - v) < 1e-6:
            i, j = i - 1, j - 1
            pairs[i] = j
        elif abs(cell(fore[i - 1], i - 1, j) + GAP - v) < 1e-6:
            i -= 1
        else:
            j -= 1
    seg.pairs = {}
    for i, j in pairs.items():
        # The best alignment in which function i is another one, or none.
        other = FAR
        for k in range(low[i], high[i] + 1):
            b = cell(back[i + 1], i + 1, k)
            other = max(other, fore[i][k - low[i]] + GAP + b)
            if k != j and k < high[i]:
                other = max(other, fore[i][k - low[i]] + scores[i][k - low[i]] + cell(back[i + 1], i + 1, k + 1))
        seg.pairs[i] = (j, int(1000 * (1 - math.exp(-max(0.0, total - other)))))
    if not refined:
        # The sizes are fitted again on the pairs.
        d = sorted(math.log(funcs[i].length) - math.log(source[j].size + 4) for i, j in pairs.items()
                   if not source[j].asm)
        if d:
            seg.scale = d[len(d) // 2]


def reorder(seg, scorer, units):
    """An optimizer that sees all of a unit may write its functions in another order than the source has them. For each
    of the small UNITS, whose calls do not agree: the best assignment in any order of its functions to those that lie
    between the units around it, if it is better by more than an order is worth."""
    spans = collections.defaultdict(list)
    for j, s in enumerate(seg.source):
        if s.unit in units:
            spans[s.unit].append(j)
    order = sorted(seg.pairs)
    for unit, js in spans.items():
        if not 2 <= len(js) <= 8:
            continue
        inside = [i for i in order if js[0] <= seg.pairs[i][0] <= js[-1]]
        if not inside:
            continue
        first, last = inside[0], inside[-1]
        # The next function that has no name may be one of this unit, if it is not where another could start, or if the
        # unit still lacks some.
        while first and first - 1 not in seg.pairs and first > inside[0] - 3 \
                and (seg.funcs[first].at & 15 or last - first + 1 < len(js)):
            first -= 1
        while last + 1 < len(seg.funcs) and last + 1 not in seg.pairs and last < inside[-1] + 3 \
                and (seg.funcs[last + 1].at & 15 or last - first + 1 < len(js)):
            last += 1
        if last - first > 11:
            continue
        rows = [scorer.row(i, js[0], js[-1] + 1) for i in range(first, last + 1)]
        # The unit's start is at 16 bytes whichever function is there.
        for i, row in enumerate(rows):
            if seg.funcs[first + i].at & 15 and seg.source[js[0]].first:
                row = rows[i] = list(row)
                row[0] += 12.0

        def best(without=None):
            states = {0: (0.0, ())}
            for i, row in enumerate(rows):
                after = {}
                for mask, (v, path) in states.items():
                    steps = [(mask, v + GAP, path)]
                    steps += [(mask | 1 << k, v + x, path + ((first + i, js[0] + k),)) for k, x in enumerate(row)
                              if not mask >> k & 1 and (i, k) != without]
                    for new, value, way in steps:
                        if new not in after or after[new][0] < value:
                            after[new] = (value, way)
                states = after
            return max((v + GAP * (len(js) - bin(mask).count('1')), way) for mask, (v, way) in states.items())
        total, way = best()
        now = {i: seg.pairs[i][0] for i in range(first, last + 1) if i in seg.pairs}
        held = sum(rows[i - first][j - js[0]] for i, j in now.items()) + GAP * (len(rows) + len(js) - 2 * len(now))
        if total > held + 5.0 and dict(way) != now:
            for i in now:
                del seg.pairs[i]
            for i, j in way:
                other = best((i - first, j - js[0]))[0]
                seg.pairs[i] = (j, int(1000 * (1 - math.exp(min(0.0, other - total)))))


def suspects(segments, tables):
    """The units of callers and callees that do not agree, and those that a function is missing from."""
    unit_of = {f.name: f.unit for s in segments for f in s.source}
    out = set()
    for s in segments:
        for i, (j, _) in s.pairs.items():
            src = s.source[j]
            wants = set(src.calls) | set(src.maybe)
            for t in s.funcs[i].calls:
                name = tables[s.name].get(t)
                if name and name not in wants:
                    out |= {src.unit, unit_of[name]}
        used = {j for j, _ in s.pairs.values()}
        out |= {f.unit for j, f in enumerate(s.source) if j not in used}
    return out


def name_tables(segments, floor=0):
    """For each segment the names that its calls can reach: its own, and those of the segments that share no
    addresses with another one."""
    shared, own = {}, {}
    spans = [(s.funcs[0].at, s.funcs[-1].at, s) for s in segments if s.funcs]
    for s in segments:
        own[s.name] = {s.funcs[i].at: s.source[j].name for i, (j, c) in s.pairs.items() if c >= floor}
    for first, last, s in spans:
        if not any(t is not s and a <= last and first <= b for a, b, t in spans):
            shared.update(own[s.name])
    return {s.name: {**shared, **own[s.name]} for s in segments}


def callers(segments, tables):
    """segment -> address -> the names of the functions that call it. A call to an address that its own segment has
    stays there; another one goes to a segment that shares its addresses with none."""
    own = {s.name: {f.at for f in s.funcs} for s in segments}
    alone = {f.at: s.name for s in segments if not name_overlap(segments, s) for f in s.funcs}
    out = {s.name: collections.defaultdict(set) for s in segments}
    for s in segments:
        for f in s.funcs:
            name = tables[s.name].get(f.at)
            for t in f.calls if name else ():
                home = s.name if t in own[s.name] else alone.get(t)
                if home:
                    out[home][t].add(name)
    return out


def canonical(segments):
    """An alias of an assembly function is the function."""
    alias = {a: f.name for s in segments for f in s.source for a in f.alias}
    for s in segments:
        for f in s.source:
            f.calls = [alias.get(c, c) for c in f.calls]


def graph(segments, tables, verbose):
    """(agreeing calls, calls with a known target, calls of the compiler's helpers, unknown)."""
    everything = {c for s in segments for f in s.source for c in f.calls + f.maybe}
    out = {}
    for s in segments:
        good = known = helper = unknown = 0
        for i, (j, _) in s.pairs.items():
            f, src = s.funcs[i], s.source[j]
            wants = set(src.calls) | set(src.maybe)
            for t in f.calls:
                name = tables[s.name].get(t)
                if name is None:
                    unknown += 1
                elif name in wants:
                    good += 1
                    known += 1
                elif name not in everything:
                    helper += 1
                else:
                    known += 1
                    if verbose:
                        print(f'  {s.name} {f.at:x} {src.name}: calls {name} at {t:x}')
        out[s.name] = (good, known, helper, unknown)
    return out


def tokens(name):
    """EnTest_SetupWalk2 -> en test setup walk 2"""
    return [t.lower() for t in re.findall(r'[A-Z]+(?![a-z])|[A-Z]?[a-z]+|\d+', name)]


def percent(a, b):
    return f'{100.0 * a / b:.2f}% ({a}/{b})' if b else '- (0/0)'


def f1(precision, recall):
    return 2 * precision * recall / (precision + recall) if precision + recall else 0.0


def read_functions(path):
    rows = []
    with open(path) as f:
        for line in f:
            p = line.split()
            if p and p[0][0] != '#':
                extra = [int(x) if x != '-' else None for x in p[2:4]] + [None, None]
                rows.append((int(p[0], 16), int(p[1], 16), extra[0], extra[1]))
    return sorted(set(rows))


def load(args):
    rows = read_functions(args.functions)
    at = [r[0] for r in rows]
    segments = []
    with open(os.path.join(args.dir, 'segments.txt')) as f:
        lines = [line.split() for line in f]
    for file, off, address, size, flags, name in lines:
        base = name.rsplit('.', 1)[0]
        path = os.path.join(args.truth, base + '.txt')
        if flags != 'x' or not os.path.exists(path):
            continue
        off, address, size = int(off, 16), int(address, 16), int(size, 16)
        with open(os.path.join(args.dir, file), 'rb') as f:
            f.seek(off)
            words = struct.unpack('>%dI' % (size // 4), f.read(size & ~3))
        funcs = []
        for a, n, params, gotos in rows[bisect.bisect_left(at, address):bisect.bisect_left(at, address + size)]:
            k = (a - address) // 4
            funcs.append(Func(a, n, params, gotos, words[k:k + n // 4]))
        source, units = read_truth(path)
        segments.append(Segment(base, funcs, source, units))
    return segments


def solve(segments, rounds, blind):
    uses = collections.Counter(c for s in segments for f in s.source for c in set(f.calls))
    total = sum(len(s.source) for s in segments)
    weight = {name: min(7.0, math.log(total / k)) for name, k in uses.items()}
    calls = collections.defaultdict(set)
    for s in segments:
        for f in s.source:
            calls[f.name] |= set(f.calls)
    spread = {name: min(7.0, math.log(total / max(1, len(c)))) for name, c in calls.items()}
    scorers = [Scorer(s, calls) for s in segments]
    tables, before = None, None
    for turn in range(rounds):
        units = suspects(segments, tables) if tables and not blind else None
        named = tables and not blind
        coming = callers(segments, tables) if named else {}
        for s, scorer in zip(segments, scorers):
            scorer.names(tables[s.name] if named else None, weight, coming.get(s.name, {}), spread)
            align(s, scorer, turn > 1)
            if units:
                reorder(s, scorer, units)
        now = [s.pairs and {i: j for i, (j, _) in s.pairs.items()} for s in segments]
        # A doubtful pair names nothing in the first rounds.
        tables = name_tables(segments, 900 if turn == 0 else 500 if turn == 1 else 0)
        print(f'round {turn + 1}: {sum(len(s.pairs) for s in segments)} pairs', file=sys.stderr)
        if now == before and turn > 2:
            break
        before = now
    return name_tables(segments)


def measure(segments, tables, args):
    funcs = sum(len(s.funcs) for s in segments)
    source = sum(len(s.source) for s in segments)
    pairs = [(s, s.funcs[i], s.source[j], c) for s in segments for i, (j, c) in sorted(s.pairs.items())]
    print('functions: precision', percent(len(pairs), funcs), 'recall', percent(len(pairs), source))
    print('pairs with a confidence of 900 or more:', percent(sum(c >= 900 for *_, c in pairs), len(pairs)))
    sums = graph(segments, tables, args.verbose)

    def line(what, rows):
        good, known, helper, unknown = (sum(r[k] for r in rows) for k in range(4))
        print(f'calls that the source makes too, {what}:', percent(good, known),
              f'and {helper} of helpers no source names, {unknown} of unknown targets')
    for name in ('boot', 'code'):
        if name in sums:
            line(name, [sums[name]])
    line('all', sums.values())

    if args.units:
        found = set()
        with open(args.units) as f:
            for row in f:
                if row.split():
                    found.add(int(row.split()[0], 16))
        good = n_found = n_true = 0
        for s in segments:
            seen, true = set(), set()
            for i, (j, _) in sorted(s.pairs.items()):
                if s.source[j].unit not in seen:
                    seen.add(s.source[j].unit)
                    true.add(s.funcs[i].at)
            if not true:
                continue
            # The first unit of a segment starts where the segment does: nothing to find.
            true.discard(s.funcs[0].at)
            here = {a for a in found if s.funcs[0].at < a <= s.funcs[-1].at}
            if name_overlap(segments, s):
                here &= {f.at for f in s.funcs}
            good, n_found, n_true = good + len(true & here), n_found + len(here), n_true + len(true)
        print('unit boundaries: precision', percent(good, n_found), 'recall', percent(good, n_true),
              f'F1 {f1(good / max(1, n_found), good / max(1, n_true)):.3f}')
    have = [(f, src) for _, f, src, _ in pairs if f.params is not None and src.params is not None]
    if have:
        print('parameters, right count:', percent(sum(f.params == s.params for f, s in have), len(have)))
    have = [(f, src) for _, f, src, _ in pairs if f.gotos is not None]
    if have:
        print('control flow without a goto:', percent(sum(f.gotos == 0 for f, _ in have), len(have)))
        plain = [(f, s) for f, s in have if not s.gotos and not s.asm]
        print('the same where the source has none:', percent(sum(f.gotos == 0 for f, _ in plain), len(plain)))
    if args.names:
        names = {}
        with open(args.names) as f:
            for row in f:
                p = row.split()
                if len(p) > 1:
                    names[int(p[0], 16)] = p[1]
        exact = hit = said = true = named = 0
        for _, f, src, _ in pairs:
            if f.at not in names:
                true += len(tokens(src.name))
                continue
            named += 1
            a, b = collections.Counter(tokens(names[f.at])), collections.Counter(tokens(src.name))
            exact += names[f.at] in [src.name] + src.alias
            hit, said, true = hit + sum((a & b).values()), said + sum(a.values()), true + sum(b.values())
        print('names: exact', percent(exact, len(pairs)), 'given', percent(named, len(pairs)))
        print('tokens of names: precision', percent(hit, said), 'recall', percent(hit, true),
              f'F1 {f1(hit / max(1, said), hit / max(1, true)):.3f}')


def name_overlap(segments, s):
    if not s.funcs:
        return False
    return any(t is not s and t.funcs and t.funcs[0].at <= s.funcs[-1].at and s.funcs[0].at <= t.funcs[-1].at
               for t in segments)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('dir')
    ap.add_argument('functions')
    ap.add_argument('--truth')
    ap.add_argument('--map')
    ap.add_argument('--units')
    ap.add_argument('--names')
    ap.add_argument('--segment', nargs='*')
    ap.add_argument('--rounds', type=int, default=12)
    ap.add_argument('--blind', action='store_true')
    ap.add_argument('--verbose', action='store_true')
    args = ap.parse_args()
    args.truth = args.truth or os.path.join(args.dir, 'truth')
    segments = load(args)
    if args.segment:
        segments = [s for s in segments if s.name in args.segment]
    canonical(segments)
    tables = solve(segments, args.rounds, args.blind)
    if args.map:
        with open(args.map, 'w') as f:
            for s in segments:
                for i, fn in enumerate(s.funcs):
                    j, c = s.pairs.get(i, (None, 0))
                    name, unit = (s.source[j].name, s.source[j].unit) if j is not None else ('-', '-')
                    f.write(f'{fn.at:x} {fn.size:x} {c} {name} {unit}\n')
    if args.verbose:
        for s in segments:
            used = {j for j, _ in s.pairs.values()}
            lost = [f'{f.unit}:{f.name}' for j, f in enumerate(s.source) if j not in used]
            extra = [f'{f.at:x}' for i, f in enumerate(s.funcs) if i not in s.pairs]
            if lost or extra:
                print(f'{s.name}: only in the source:', *lost, '; only in the binary:', *extra)
    measure(segments, tables, args)


if __name__ == '__main__':
    main()
