"""coverage.py FILE [NAME..], from c-backend/: of the native handlers that have a body in src/ps_native_*.c (or of those named, N_ prefix optional), those that
never ran in the coverage FILE of ps_replay --covered, and the ten that ran least. Handlers written off with KEEPS are never dispatched and are left out."""
import collections
import glob
import re
import sys

ran = collections.Counter()
for line in open(sys.argv[1]):
    name, n = line.split()
    ran[name.removeprefix("N_")] += int(n)
names = [n.removeprefix("N_") for n in sys.argv[2:]] or sorted(n for f in glob.glob("src/ps_native_*.c") for n in re.findall(r"\bNATIVE\((\w+)\)", open(f).read()))
never = [n for n in names if not ran[n]]
print(f"{len(names)} handlers, {len(names) - len(never)} ran; never ran:", " ".join(never) or "none")
print("least:", ", ".join(f"{n} {ran[n]}" for n in sorted((n for n in names if ran[n]), key=lambda n: ran[n])[:10]))
