"""Loads libpokesim.so through cffi in ABI mode (no compiler): the declarations are read from include/pokesim.h, the one contract."""
import os
import re
import subprocess
from pathlib import Path

import cffi

_ROOT = Path(__file__).resolve().parents[2]
HEADER = Path(os.environ.get("POKESIM_HEADER", _ROOT / "include" / "pokesim.h"))

SNAPSHOT_HEADER = HEADER.with_name("pokesim_snapshot.h")

ffi = cffi.FFI()


def _parse_header(text):
    """The integer #defines of the header (PS_*), and its declarations with the preprocessor lines taken out."""
    consts = {}
    for m in re.finditer(r"^#define\s+(PS_\w+)\s+\(?\s*(-?\d+)\s*\)?\s*(?:/\*.*)?$", text, re.M):
        consts[m.group(1)] = int(m.group(2))
    decl = []
    for line in text.splitlines():
        s = line.strip()
        if s.startswith("#") or s == 'extern "C" {':
            continue
        decl.append(line)
    body = "\n".join(decl)
    body = re.sub(r"/\*.*?\*/", "", body, flags=re.S)  # comments (some contain quotes and braces)
    body = re.sub(r"\}\s*(?=$)", "", body.rstrip())  # the closing brace of extern "C"
    for name in sorted(consts, key=len, reverse=True):
        body = body.replace(name, str(consts[name]))
    return consts, body


with open(HEADER, encoding="utf-8") as _f:
    CONSTS, _DECLS = _parse_header(_f.read())
# the layout offsets and codes of the snapshot are in a header of their own (no declarations)
with open(SNAPSHOT_HEADER, encoding="utf-8") as _f:
    CONSTS.update(_parse_header(_f.read())[0])
ffi.cdef(_DECLS)

_lib = None


def library_path():
    """POKESIM_LIB, or the library next to the path `cabal list-bin flib:pokesim` gives (run from the source tree; it builds nothing).
    Cabal builds `libpokesim.so.0.0.0`, and list-bin names `libpokesim.so`, so the directory is searched for `libpokesim.so*`."""
    env = os.environ.get("POKESIM_LIB")
    if env:
        return env
    out = subprocess.run(["cabal", "list-bin", "flib:pokesim"], cwd=_ROOT, capture_output=True, text=True)
    path = out.stdout.strip()
    found = sorted(Path(path).parent.glob("libpokesim.so*"), key=lambda p: -len(p.name)) if path else []
    if out.returncode != 0 or not found:
        raise RuntimeError("libpokesim.so not found: set POKESIM_LIB, or build it with `cabal build flib:pokesim`")
    return str(found[0])


def lib():
    """The loaded library."""
    global _lib
    if _lib is None:
        _lib = ffi.dlopen(library_path())
    return _lib
