import re, subprocess, sys
# compare plan lines "name [cost] ... when guards" of a golden on main and in the tree: lost, dearer, cheaper, new
def plans(text):
    out = {}
    for l in text.splitlines():
        m = re.match(r'^([a-z0-9.\-]+) \[(\d+)\] (.*)$', l)
        if not m: continue
        name, cost, rest = m.group(1), int(m.group(2)), m.group(3)
        g = re.search(r' when (.*?)( verified.*)?$', rest)
        key = (name, g.group(1) if g else '')
        out[key] = cost
    return out
f = sys.argv[1]
old = plans(subprocess.run(['git', 'show', 'origin/main:' + f], capture_output=True, text=True).stdout)
new = plans(open(f).read())
lost = [k for k in old if k not in new]
dearer = [(k, old[k], new[k]) for k in old if k in new and new[k] > old[k]]
cheaper = [(k, old[k], new[k]) for k in old if k in new and new[k] < old[k]]
added = [k for k in new if k not in old]
print(f"{f}: main {len(old)} variants ({len({k[0] for k in old})} instr), now {len(new)} ({len({k[0] for k in new})} instr); "
      f"lost {len(lost)}, dearer {len(dearer)}, cheaper {len(cheaper)}, new {len(added)}")
for k in lost: print('  lost', k)
for d in dearer: print('  dearer', d)
for d in cheaper: print('  cheaper', d)
print('  new:', ' '.join(sorted({k[0] for k in added})))
