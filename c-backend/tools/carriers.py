"""carriers.py [NAME..]: which condition, ability, item, field condition or move carries each native handler, and for which event. Reads build/ps_dex.bin."""
import re
import struct
import sys

data = open("build/ps_dex.bin", "rb").read()
ids = open("build/ps_ids.h").read()
enum = lambda p: {int(i): n for n, i in re.findall(rf"^\s+{p}_(\w+) = (\d+),", ids, re.M) if n != "COUNT"}
tables, at = {}, 24
for _ in range(struct.unpack_from("<I", data, 16)[0]):
    name = data[at:at + 16].rstrip(b"\0").decode()
    rows, cols = struct.unpack_from("<II", data, at + 16)
    tables[name] = [struct.unpack_from(f"<{cols}i", data, at + 24 + 4 * cols * r) for r in range(rows)]
    at += 24 + 4 * rows * cols
col = {n: i for i, n in enum("ECOL").items()}
native, event, prefix = enum("N"), enum("EV"), enum("PFX")
groups = [("condition", enum("C")), ("ability", enum("AB")), ("item", enum("IT")), ("field", enum("FC")), ("move", enum("MV"))]
labels = [f"{kind} {name}" for kind, names in groups for _, name in sorted(names.items())]
found = {}
for i, row in enumerate(tables["effects"]):
    for h in tables["handlers"][row[col["handlers"]]:row[col["handlers"]] + row[col["handlers_n"]]]:
        if h[6] == 3 and h[7] in native:
            label = labels[i] if i < len(labels) else "Struggle"
            found.setdefault(native[h[7]], []).append((label, f"{'' if prefix[h[0]] == 'Own' else prefix[h[0]]}{event[h[1]]}"))
for name in sys.argv[1:] or sorted(found):
    uses = found.get(name.removeprefix("N_"), [])
    who = {}
    for label, ev in uses:
        who.setdefault(ev, []).append(label)
    print(name, "; ".join(f"{ev}: {', '.join(w[:8])}{' ..' if len(w) > 8 else ''}" for ev, w in who.items()) or "(nothing carries it)")
