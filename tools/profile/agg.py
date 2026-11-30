import sys, re, collections
# Groups: engine, rts, libc, base.
# Aggregate `perf report --no-children --sort sym --stdio` output by symbol and group.
# usage: perf report -i perf.data --no-children --sort sym --stdio > flat.txt; agg.py flat.txt
# Symbols of a plain build only cover top-level bindings; build with -fexpose-internal-symbols for local closures.
S = sys.argv[1]
def zdec(s):
    # GHC z-decoding, enough for reading
    out = []; i = 0
    rep = {'zm': '-', 'zi': '.', 'zd': '$', 'zu': '_', 'zz': 'z', 'ZZ': 'Z', 'zh': '#', 'zp': '+', 'ze': '=', 'zl': '<', 'zg': '>', 'zs': '/', 'zq': "'", 'zt': '*', 'zb': '|', 'za': '&', 'zc': ':', 'ZC': ':', 'ZM': '[', 'ZN': ']', 'ZL': '(', 'ZR': ')', 'zn': '!'}
    while i < len(s):
        two = s[i:i+2]
        if two in rep: out.append(rep[two]); i += 2
        else: out.append(s[i]); i += 1
    return ''.join(out)
rows = []
for line in open(S):
    m = re.match(r'\s*([\d.]+)%\s+\[.\]\s+(\S+)', line)
    if not m: continue
    pct = float(m.group(1)); name = m.group(2)
    name = re.sub(r'\+0x[0-9a-f]+$', '', name)
    name = zdec(name)
    name = re.sub(r'^_?poke-sim-[0-9.]+-inplace(?:-[A-Za-z]+)?_', '', name)
    name = re.sub(r'_(info|entry|closure|slow|fast|ret)$', '', name)
    rows.append((pct, name))
total = sum(p for p, _ in rows)
by = collections.Counter()
for p, n in rows: by[n] += p
def group(n):
    if n.startswith('Engine.'):
        return 'engine'
    if n.startswith(('stg_', '__stg', 'evacuate', 'scavenge', 'allocate', 'GarbageCollect', 'alloc', 'copy', 'todo_', 'free', 'resurrect', 'traverse', 'tidy', 'updateRemembSet', 'recordMutable', 'dirty_', 'newCAF', 'getNewNursery', 'resize', 'LongGC', 'gc', 'mark', 'sweep', 'init_gc', 'heapCensus', 'calcNeeded', 'countBlocks', 'checkBlock', 'hs_', 'rts', 'sched', 'thread', 'StgRun', 'stat', 'collect', 'nonmoving', 'compact', 'obj', 'look', 'clear', 'prepare', 'flush', 'move', 'push', 'frame_dummy')):
        return 'rts'
    if n.startswith('__mem') or n.startswith('_int_') or n.startswith('mem'):
        return 'libc'
    if n.startswith(('base_', 'ghc-prim', 'ghczmprim', 'integer', 'ghc-bignum')): return 'base'
    return n.split('_')[0]
g = collections.Counter()
for n, p in by.items(): g[group(n)] += p
print('total listed %.1f%%' % total)
print('--- groups'); 
for n, p in g.most_common(14): print('%6.2f  %s' % (p, n))
print('--- top 75 symbols')
for n, p in by.most_common(75): print('%6.2f  %s' % (p, n))
print('--- engine by module')
mod = collections.Counter()
for n, p in by.items():
    if n.startswith('Engine.'): mod[n.split('_')[0]] += p
for n, p in mod.most_common(): print('%6.2f  %s' % (p, n))
