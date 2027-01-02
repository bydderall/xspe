#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""scoretypes.py - how near the structs of xdec's C are to those of the source.

  python3 scoretypes.py TEXT TRUTHDIR MAP [-v] [--struct NAME]

TEXT is what `xdec SEGMENTS c` writes, TRUTHDIR what truth.py writes, MAP has lines `ADDRESS SIZE SEGMENT NAME FILE`. A
function's parameters are compared when both sides have as many. A struct is the set of its scalars, each an offset
and a size, with what it holds by value opened up. It prints

  parameters   of those that point to a struct in the source: how many point to a struct, to something else, or are no
               pointer in the text
  members      of a struct's scalars, how many the source's struct has (precision), and how many of the source's the
               text has (recall), the mean over the parameters
  right        parameters whose struct stands most often for the one it should be, with 9 of 10 of its scalars in it
  purity       parameters whose struct stands most often for the one it should be
  mixed        the source's structs in one of the text's, and the text's for one of the source's
"""

import argparse
import collections
import glob
import os
import re

SIZES = {'char': 1, 'u8': 1, 's8': 1, 'u16': 2, 's16': 2, 'short': 2, 'u32': 4, 's32': 4, 'f32': 4, 'int': 4,
         'float': 4, 'long': 4, 'u64': 8, 's64': 8, 'f64': 8, 'double': 8, 'long long': 8, 'bool': 1,
         'OSTime': 8, 'void': 0}
ARRAY = re.compile(r'\[([^\]]*)\]')


def parse_array_count(token):
    token = token.strip()
    if not token:
        return 1
    try:
        return max(1, int(token, 0))
    except ValueError:
        return 1


def words(t):
    return ' '.join(w for w in t.split() if w not in ('const', 'volatile', 'struct', 'union', 'unsigned', 'signed'))


class Truth:
    def __init__(self, folder):
        self.structs, self.functions, self.cache = {}, {}, {}
        members = None
        for line in open(os.path.join(folder, 'structs.txt'), errors='replace'):
            f = line.rstrip('\n').split('\t')
            if f[0] == 'T':
                members = []
                self.structs.setdefault(f[2], (int(f[3], 16), members))
            elif f[0] == 'M' and '.' not in f[1]:
                members.append((int(f[1], 16), f[2]))
        for path in glob.glob(os.path.join(folder, '*.txt')):
            if path.endswith('structs.txt'):
                continue
            unit = now = None
            for line in open(path, errors='replace'):
                f = line.rstrip('\n').split('\t')
                if f[0] == 'U':
                    unit = f[1]
                elif f[0] == 'F':
                    now = []
                    if f[6] != '-':
                        self.functions[f[1], unit] = now
                elif f[0] == 'P':
                    now.append(f[1])

    def size(self, t):
        if '*' in t or '(' in t:
            return 4
        t = words(ARRAY.sub('', t))
        return self.structs[t][0] if t in self.structs else SIZES.get(t, 4)

    def scalars(self, name):
        if name not in self.cache:
            out = set()
            self.cache[name] = out
            for at, t in self.structs[name][1]:
                base = ARRAY.sub('', t).strip()
                count = 1
                if '(' not in t:
                    for n in ARRAY.findall(t):
                        count *= parse_array_count(n)
                one = self.size(base)
                inner = self.scalars(words(base)) if '*' not in base and words(base) in self.structs else {(0, one)}
                for i in range(min(count, 4096)):
                    out.update((at + i * one + a, s) for a, s in inner)
        return self.cache[name]

    def pointee(self, t):
        t = words(t)
        if t.count('*') != 1 or not t.endswith('*'):
            return None
        t = t[:-1].strip()
        return t if t in self.structs else None


class Text:
    def __init__(self, path):
        self.structs, self.functions, self.cache = {}, {}, {}
        now = address = None
        for line in open(path, errors='replace'):
            if len(line) > 20000:
                line = line[:20000]
            m = re.match(r'(?:struct|union) (\w+) \{', line)
            if m:
                now = self.structs.setdefault(m.group(1), [])
            elif line.startswith('}'):
                now = None
            elif now is not None:
                m = re.match(r'\s*/\* 0x(\w+) \*/ (.*);', line)
                # bytes of which only the place is known are no scalars
                if m and not re.search(r'\bpad_|^uint8_t \w+\[', m.group(2)):
                    now.append((int(m.group(1), 16), m.group(2)))
            m = re.match(r'/\* ([0-9A-F]{8,16}), \d+ bytes', line)
            if m:
                address = int(m.group(1), 16)
            elif re.match(r'(?:static )?\w[^;]*\bfunc_[0-9A-F]{8,16}\(.*\);', line):    # a declaration does as well
                self.functions[int(re.search(r'\bfunc_([0-9A-F]+)\(', line).group(1), 16)] = self.parameters(line)
            elif address is not None and re.match(r'\w.*\)\s*$', line):
                self.functions[address] = self.parameters(line)
                address = None

    @staticmethod
    def parameters(line):
        inner = line[re.search(r'\w+\(', line).end():line.rindex(')')]
        out, deep, word = [], 0, ''
        for c in inner + ',':
            if c == ',' and deep == 0:
                out.append(word.strip())
                word = ''
                continue
            deep += (c == '(') - (c == ')')
            word += c
        return [] if out in ([''], ['void']) else out

    def scalars(self, name, deep=0):
        if name not in self.cache:
            out = set()
            self.cache[name] = out
            for at, t in self.structs.get(name, []):
                if '(' in t or '*' in t:
                    one, inner = 4, {(0, 4)}
                else:
                    base = t.split()[-2] if len(t.split()) > 1 else t
                    if base in self.structs:
                        inner = self.scalars(base)
                        one = max([a + s for a, s in inner], default=0)
                        one = (one + 3) & ~3
                    else:
                        m = re.match(r'u?int(\d+)_t', base)
                        one = int(m.group(1)) // 8 if m else SIZES.get(base, 0)
                        inner = {(0, one)} if one else set()
                count = 1
                if '(' not in t:
                    for n in ARRAY.findall(t):
                        count *= parse_array_count(n)
                for i in range(min(count, 4096)):
                    out.update((at + i * one + a, s) for a, s in inner)
        return self.cache[name]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('text')
    ap.add_argument('truth')
    ap.add_argument('map')
    ap.add_argument('-v', action='store_true', help='the worst mixtures')
    ap.add_argument('--struct', help="a struct of the source: the text's for it, and the functions")
    o = ap.parse_args()
    truth, text = Truth(o.truth), Text(o.text)
    rows, kinds, arity = [], collections.Counter(), collections.Counter()
    for line in open(o.map):
        f = line.split()
        if len(f) < 5:
            continue
        address = int(f[0], 16)
        want, got = truth.functions.get((f[3], f[4])), text.functions.get(address)
        if want is None or got is None:
            continue
        arity[len(want) == len(got)] += 1
        if len(want) != len(got):
            continue
        for w, g in zip(want, got):
            t = truth.pointee(w)
            m = re.match(r'(?:struct )?(\w+) \*\w*$', g)
            if t is None:
                continue
            if m and m.group(1) in text.structs:
                kinds['struct'] += 1
                rows.append((t, m.group(1), f[3]))
            else:
                kinds['other pointer' if '*' in g else 'no pointer'] += 1
    print('functions: %d with the same number of parameters, %d without' % (arity[True], arity[False]))
    total = sum(kinds.values()) or 1
    print('parameters: %d to a struct;' % total,
          ', '.join('%s %d (%.1f%%)' % (k, n, 100 * n / total) for k, n in kinds.most_common()))
    ours, theirs = collections.defaultdict(collections.Counter), collections.defaultdict(collections.Counter)
    for t, s, _ in rows:
        ours[s][t] += 1
        theirs[t][s] += 1
    precision = recall = right = pure = 0
    worst = collections.Counter()
    for t, s, _ in rows:
        a, b = text.scalars(s), truth.scalars(t)
        p = len(a & b) / len(a) if a else 1
        precision += p
        recall += len(a & b) / len(b) if b else 1
        main_one = ours[s].most_common(1)[0][0] == t
        pure += main_one
        right += main_one and p >= 0.9
        worst[s, t] += 1 - p
    n = len(rows) or 1
    print('members: precision %.1f%%, recall %.1f%%' % (100 * precision / n, 100 * recall / n))
    print('right: %d (%.1f%% of all), purity %.1f%%' % (right, 100 * right / total, 100 * pure / n))
    print("mixed: %d of the text's structs for %d of the source's; the source's in one of the text's: mean %.2f, "
          "most %d;"
          " the text's for one of the source's: mean %.2f, most %d" % (
              len(ours), len(theirs), sum(map(len, ours.values())) / max(1, len(ours)),
              max(map(len, ours.values()), default=0), sum(map(len, theirs.values())) / max(1, len(theirs)),
              max(map(len, theirs.values()), default=0)))
    if o.v:
        for s, c in sorted(ours.items(), key=lambda x: sum(x[1].values()) - max(x[1].values()), reverse=True)[:12]:
            print('  %s: %d scalars, %d parameters:' % (s, len(text.scalars(s)), sum(c.values())),
                  ', '.join('%s %d' % x for x in c.most_common(8)))
        for t, c in sorted(theirs.items(), key=lambda x: -len(x[1]))[:12]:
            print('  %s: %d parameters in %d:' % (t, sum(c.values()), len(c)),
                  ', '.join('%s %d' % x for x in c.most_common(6)))
        for (s, t), x in worst.most_common(8):
            a, b = text.scalars(s), truth.scalars(t)
            print('  %s for %s, lost %.0f: not in it' % (s, t, x), ' '.join('%x.%d' % y for y in sorted(a - b)[:14]))
    if o.struct:
        for s, c in theirs[o.struct].most_common(20):
            print('  %s %d' % (s, c), ' '.join([f for t, x, f in rows if t == o.struct and x == s][:6]))


if __name__ == '__main__':
    main()
