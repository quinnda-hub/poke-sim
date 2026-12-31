"""Writes the table of native handlers: every NATIVE(X) and KEEPS(X) that starts a line of the given C files, by its N_ id. KEEPS(X) is a handler that only
writes to the log. A handler with neither stays NULL and stops a battle that needs it. With --missing: the names of those instead."""
import re
import sys

missing = sys.argv[1] == "--missing"
if missing:
    del sys.argv[1]

ids = re.findall(r"^\s+N_(\w+) = (\d+),", open(sys.argv[1]).read(), re.M)
known = {name: int(i) for name, i in ids if name != "COUNT"}
found = {}
for path in sys.argv[2:]:
    for kind, name in re.findall(r"^(NATIVE|KEEPS)\((\w+)\)", open(path).read(), re.M):
        if name not in known:
            sys.exit(f"{path}: NATIVE({name}) is no handler of ps_ids.h")
        if name in found:
            sys.exit(f"{path}: {name} is already in {found[name][1]}")
        found[name] = (kind, path)
if missing:
    print("\n".join(name for name in known if name not in found))
    sys.exit()
print('#include "ps_internal.h"')
print("static NATIVE(keep) { return KEEP; }")
for name in found:
    if found[name][0] == "NATIVE":
        print(f"NATIVE({name});")
print("extern const ps_native ps_natives[N_COUNT];")
print("const ps_native ps_natives[N_COUNT] = {")
for name in sorted(found, key=known.get):
    print(f"  [N_{name}] = ps_h_{name if found[name][0] == 'NATIVE' else 'keep'},")
print("};")
