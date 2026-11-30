"""The typed log: one frozen dataclass per constructor, generated from `ps_msg_schema`, and a decoder and an encoder written once from
the schema (never from a copy of the engine's types), so they cannot drift from the engine's `Msg`.

Decoding (little-endian): a sum type is a u16 constructor index and the fields in order; Int is an i64, Bool a u8, Text a u32 length and
UTF-8, a list a u32 count and the elements (a tuple here), Maybe a u8 tag and the value (None for Nothing)."""
import struct
from dataclasses import make_dataclass


def _py_name(name):
    return name.replace("'", "_prime")


class Schema:
    """The types of a schema, with `classes[type][i]` the dataclass of constructor i, and `msg_classes` by (sanitized) name."""

    def __init__(self, doc):
        self.root = doc["root"]
        self.types = {t["name"]: t["constructors"] for t in doc["types"]}
        taken = {}
        for t in doc["types"]:
            for c in t["constructors"]:
                taken[c["name"]] = taken.get(c["name"], 0) + 1
        self.classes = {}
        self.by_name = {}
        for t in doc["types"]:
            row = []
            for i, c in enumerate(t["constructors"]):
                name = c["name"] if taken[c["name"]] == 1 else t["name"] + "_" + c["name"]
                fields = [(f["name"] or "f%d" % j, object) for j, f in enumerate(c["fields"])]
                cls = make_dataclass(_py_name(name), fields, frozen=True, slots=True,
                                     namespace={"hs_type": t["name"], "hs_constructor": c["name"], "hs_index": i})
                row.append(cls)
                self.by_name[_py_name(name)] = cls
            self.classes[t["name"]] = row
        self._singletons = {cls: cls() for row in self.classes.values() for cls in row if not cls.__dataclass_fields__}
        self._readers = {}
        self._writers = {}

    # ---- decoding ----
    def decode(self, data, type_name=None):
        """The messages of a `ps_log_binary` buffer (u32 count, then the messages) as a list."""
        view = memoryview(data)
        (n,) = struct.unpack_from("<I", view, 0)
        pos = 4
        out = []
        rd = self._reader(type_name or self.root)
        for _ in range(n):
            v, pos = rd(view, pos)
            out.append(v)
        if pos != len(view):
            raise ValueError("trailing bytes after %d messages: %d of %d read" % (n, pos, len(view)))
        return out

    def _reader(self, ty):
        """A function (buffer, position) -> (value, new position) for a type of the schema (a name, or a field type)."""
        key = repr(ty)
        got = self._readers.get(key)
        if got is not None:
            return got
        if ty == "int":
            def rd(b, p):
                return struct.unpack_from("<q", b, p)[0], p + 8
        elif ty == "bool":
            def rd(b, p):
                return b[p] != 0, p + 1
        elif ty == "text":
            def rd(b, p):
                (n,) = struct.unpack_from("<I", b, p)
                return bytes(b[p + 4:p + 4 + n]).decode("utf-8"), p + 4 + n
        elif isinstance(ty, dict) and "list" in ty:
            inner = self._reader(ty["list"])

            def rd(b, p):
                (n,) = struct.unpack_from("<I", b, p)
                p += 4
                xs = []
                for _ in range(n):
                    x, p = inner(b, p)
                    xs.append(x)
                return tuple(xs), p
        elif isinstance(ty, dict) and "maybe" in ty:
            inner = self._reader(ty["maybe"])

            def rd(b, p):
                if b[p] == 0:
                    return None, p + 1
                return inner(b, p + 1)
        else:
            name = ty["named"] if isinstance(ty, dict) else ty
            cons = self.types[name]
            classes = self.classes[name]
            readers = [[self._reader_lazy(f["type"]) for f in c["fields"]] for c in cons]

            def rd(b, p):
                (i,) = struct.unpack_from("<H", b, p)
                p += 2
                cls = classes[i]
                fs = readers[i]
                if not fs:
                    return self._singletons[cls], p
                vals = []
                for r in fs:
                    v, p = r()(b, p)
                    vals.append(v)
                return cls(*vals), p
        self._readers[key] = rd
        return rd

    def _reader_lazy(self, ty):
        """A thunk for a reader (types may refer to each other)."""
        return lambda: self._reader(ty)

    # ---- encoding (the inverse, for round-trip checks) ----
    def encode(self, msgs):
        """The `ps_log_binary` bytes of a list of messages."""
        out = bytearray(struct.pack("<I", len(msgs)))
        for m in msgs:
            self._write(out, {"named": self.root}, m)
        return bytes(out)

    def _write(self, out, ty, v):
        if ty == "int":
            out += struct.pack("<q", v)
        elif ty == "bool":
            out.append(1 if v else 0)
        elif ty == "text":
            e = v.encode("utf-8")
            out += struct.pack("<I", len(e)) + e
        elif "list" in ty:
            out += struct.pack("<I", len(v))
            for x in v:
                self._write(out, ty["list"], x)
        elif "maybe" in ty:
            if v is None:
                out.append(0)
            else:
                out.append(1)
                self._write(out, ty["maybe"], v)
        else:
            cls = type(v)
            cons = self.types[ty["named"]][cls.hs_index]
            out += struct.pack("<H", cls.hs_index)
            for f, c in zip(cons["fields"], _values(v)):
                self._write(out, f["type"], c)


def _values(v):
    return [getattr(v, name) for name in v.__dataclass_fields__]
