#!/usr/bin/env python3
"""Top allocators from a ticky report (+RTS -r<file>) of the benchmark.

usage: ticky.py <ticky file> <steps> [<base ticky file> <base steps>] [-n N]

Without a base, the counts include start-up (loading the dex), which the
benchmark's own step count does not cover. Give a second report from a smaller
fixed-work run (POKESIM_BENCH_BATTLES) and its step count: its rows are
subtracted, which cancels start-up exactly and divides by the difference in steps.

Prints two tables of N rows (default 40): the closures (one ticky row each) and
the top-level bindings they belong to. Columns: share of all allocated bytes,
bytes per step, entries per step, bytes per call (alloc / entries). With
-ticky-allocd, 'allocd' is what the row's closures were allocated by others.
"""
import re, sys, collections

args = sys.argv[1:]
n = 40
if '-n' in args:
    i = args.index('-n'); n = int(args[i + 1]); del args[i:i + 2]
f, steps = args[0], float(args[1])
base = (args[2], float(args[3])) if len(args) >= 4 else None
ROW = re.compile(r'\s*(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\S*)\s+(.*)$')
ID = re.compile(r'(\w+)\}')
PARENT = re.compile(r' in (\w+)\s*$')

def read(path):
    rows = {}; on = False
    for line in open(path):
        if line.startswith('-----'): on = True; continue
        if not on: continue
        m = ROW.match(line.rstrip())
        if not m:
            if rows and line.strip() == '': break
            continue
        ent, alloc, allocd, _, kinds, name = m.groups()
        rows[name or kinds] = (int(ent), int(alloc), int(allocd))
    return rows

cur = read(f)
if base:
    b = read(base[0]); steps -= base[1]
    cur = {k: tuple(x - y for x, y in zip(v, b.get(k, (0, 0, 0)))) for k, v in cur.items()}
rows = [(name,) + v for name, v in cur.items()]
total = sum(r[2] for r in rows)
info = {}   # ticky id -> (display name, parent id)
for name, ent, alloc, allocd in rows:
    m = ID.search(name)
    if m:
        p = PARENT.search(name)
        info[m.group(1)] = (name.split(' (')[0].split('{')[0] or '<anon>', p.group(1) if p else None)

def top(name):
    m = ID.search(name)
    if not m: return '?'
    cur = m.group(1); seen = set()
    while cur in info and info[cur][1] and info[cur][1] not in seen:
        seen.add(cur); cur = info[cur][1]
    return info[cur][0] if cur in info else '(' + cur + ')'

print('rows %d, allocated by code %.3f GB over %d steps = %.1f kB/step%s'
      % (len(rows), total / 1e9, steps, total / steps / 1e3, ' (start-up subtracted)' if base else ' (start-up included)'))
print('\n--- closures: share  bytes/step  entries/step  bytes/call  allocd/step  name')
for name, ent, alloc, allocd in sorted(rows, key=lambda r: -r[2])[:n]:
    print('%5.1f%% %9.0f %10.2f %9.1f %9.0f  %s' % (100.0 * alloc / total, alloc / steps, ent / steps, alloc / ent if ent else 0, allocd / steps, name))
by = collections.Counter(); ents = collections.Counter(); ad = collections.Counter()
for name, ent, alloc, allocd in rows:
    t = top(name); by[t] += alloc; ents[t] += ent; ad[t] += allocd
print('\n--- top-level bindings (closures summed): share  bytes/step  entries/step  bytes/call  allocd/step  name')
for t, a in by.most_common(n):
    e = ents[t]
    print('%5.1f%% %9.0f %10.2f %9.1f %9.0f  %s' % (100.0 * a / total, a / steps, e / steps, a / e if e else 0, ad[t] / steps, t))
