# Aggregate a perf profile of a -g build by source line and by enclosing top-level function.
# usage: lines.py <perf.data> <binary> <src-root>
import sys, subprocess, collections, re, bisect, os
data, binary, root = sys.argv[1:4]
ips = subprocess.run(['perf', 'script', '-i', data, '-F', 'ip'], capture_output=True, text=True).stdout.split()
cnt = collections.Counter(int(x, 16) for x in ips)
total = sum(cnt.values())
uniq = sorted(cnt)
out = subprocess.run(['llvm-addr2line', '-e', binary] + ['%#x' % a for a in uniq], capture_output=True, text=True).stdout.splitlines()
byline = collections.Counter(); byfile = collections.Counter()
for a, loc in zip(uniq, out):
    loc = loc.split(' ')[0]
    f, _, l = loc.rpartition(':')
    f = os.path.basename(f) if f else '??'
    try: l = int(l)
    except ValueError: l = 0
    byline[(f, l)] += cnt[a]; byfile[f] += cnt[a]
# top-level function start lines
funs = {}
for f in set(f for f, _ in byline):
    p = os.path.join(root, 'src/Engine', f)
    if not os.path.exists(p): continue
    starts = []
    for i, line in enumerate(open(p), 1):
        m = re.match(r"^([a-z][A-Za-z0-9_']*) ::", line)
        if m: starts.append((i, m.group(1)))
    funs[f] = starts
byfun = collections.Counter()
for (f, l), c in byline.items():
    if f in funs and l:
        st = funs[f]; i = bisect.bisect_right([s for s, _ in st], l) - 1
        byfun[(f, st[i][1] if i >= 0 else '(header)')] += c
    else:
        byfun[(f, '')] += c
pc = lambda c: 100.0 * c / total
print('samples', total, 'unique ips', len(uniq))
print('--- by file'); [print('%6.2f  %s' % (pc(c), f)) for f, c in byfile.most_common(14)]
print('--- by top-level function (source line ranges)'); [print('%6.2f  %s %s' % (pc(c), f, n)) for (f, n), c in byfun.most_common(70)]
print('--- by line'); [print('%6.2f  %s:%d' % (pc(c), f, l)) for (f, l), c in byline.most_common(60)]
