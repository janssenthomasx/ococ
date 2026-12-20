#!/usr/bin/env python3
"""Generate src/tool_wire_data.sla from lib/tool_wire.ml.

Parses the OCaml `overrides` literal mechanically (no hand
transcription) and emits one encoded blob per entry. Blob
format (decoded bytes, all lengths decimal):

  entry  := str(name) desc value(schema)
  desc   := 'd' str            -- plain description
          | 'y' str str        -- year-split: prefix, suffix
  str    := <len> ':' <bytes>
  value  := 'n' | 't' | 'f' | 'i' ['-'] <digits> ';'
          | 's' str | 'a' <count> ':' value*
          | 'o' <count> ':' (str value)*

Regenerate: python3 sla/crates/tool_wire/tests/gen_tool_wire.py
(from the repo root). The differential runner proves the
generated data against the OCaml original.
"""
import sys

SRC = "lib/tool_wire.ml"
DST = "sla/crates/tool_wire/src/tool_wire_data.sla"


def tokenize(text):
    toks = []
    i, n = 0, len(text)
    while i < n:
        c = text[i]
        if c in " \t\r\n":
            i += 1
            continue
        if text.startswith("(*", i):
            depth = 1
            i += 2
            while i < n and depth:
                if text.startswith("(*", i):
                    depth += 1
                    i += 2
                elif text.startswith("*)", i):
                    depth -= 1
                    i += 2
                else:
                    i += 1
            continue
        if c == '"':
            j = i + 1
            out = bytearray()
            while True:
                ch = text[j]
                if ch == '"':
                    j += 1
                    break
                if ch == "\\":
                    e = text[j + 1]
                    if e == "n":
                        out.append(10); j += 2
                    elif e == "r":
                        out.append(13); j += 2
                    elif e == "t":
                        out.append(9); j += 2
                    elif e == "b":
                        out.append(8); j += 2
                    elif e == "s":
                        out.append(32); j += 2
                    elif e == "\\":
                        out.append(92); j += 2
                    elif e == '"':
                        out.append(34); j += 2
                    elif e == "'":
                        out.append(39); j += 2
                    elif e == "x":
                        out.append(int(text[j + 2:j + 4], 16)); j += 4
                    elif e == "o":
                        out.append(int(text[j + 2:j + 5], 8)); j += 5
                    elif e.isdigit():
                        out.append(int(text[j + 1:j + 4], 10)); j += 4
                    elif e in "\r\n":
                        j += 2
                        while text[j] in " \t":
                            j += 1
                    else:
                        raise ValueError(f"bad escape \\{e} at {j}")
                else:
                    out.extend(ch.encode("utf-8"))
                    j += 1
            toks.append(("str", bytes(out)))
            i = j
            continue
        if c.isdigit() or (c == "-" and i + 1 < n and text[i + 1].isdigit()):
            j = i + 1
            while j < n and (text[j].isdigit() or text[j] == "_"):
                j += 1
            toks.append(("int", int(text[i:j].replace("_", ""))))
            i = j
            continue
        if c.isalpha() or c == "_":
            j = i
            while j < n and (text[j].isalnum() or text[j] in "_'."):
                j += 1
            toks.append(("id", text[i:j]))
            i = j
            continue
        toks.append((c, c))
        i += 1
    return toks


class P:
    def __init__(self, toks):
        self.toks = toks
        self.i = 0

    def peek(self):
        return self.toks[self.i]

    def next(self):
        t = self.toks[self.i]
        self.i += 1
        return t

    def expect(self, kind):
        t = self.next()
        assert t[0] == kind, f"expected {kind}, got {t}"
        return t


def parse_value(p):
    kind, val = p.next()
    assert kind == "id", f"value head: {(kind, val)}"
    if val == "Message.Object":
        p.expect("[")
        fields = []
        while p.peek()[0] != "]":
            p.expect("(")
            k = p.expect("str")[1]
            p.expect(",")
            v = parse_value(p)
            p.expect(")")
            fields.append((k, v))
            if p.peek()[0] == ";":
                p.next()
        p.expect("]")
        return ("obj", fields)
    if val == "Message.Array":
        p.expect("[")
        items = []
        while p.peek()[0] != "]":
            items.append(parse_value(p))
            if p.peek()[0] == ";":
                p.next()
        p.expect("]")
        return ("arr", items)
    if val == "Message.String":
        return ("str", p.expect("str")[1])
    if val == "Message.Int":
        return ("int", p.expect("int")[1])
    if val == "Message.Bool":
        return ("bool", p.expect("id")[1] == "true")
    if val == "Message.Null":
        return ("null", None)
    raise ValueError(f"unsupported constructor {val}")


def parse_desc(p):
    parts = []  # bytes or None for the year hole
    parts.append(p.expect("str")[1])
    while p.peek()[0] == "^":
        p.next()
        t = p.peek()
        if t[0] == "str":
            parts.append(p.next()[1])
        elif t == ("id", "string_of_int"):
            # skip string_of_int ( ... ) with balanced parens
            p.next()
            p.expect("(")
            depth = 1
            while depth:
                t = p.next()
                if t[0] == "(":
                    depth += 1
                elif t[0] == ")":
                    depth -= 1
            parts.append(None)
        else:
            raise ValueError(f"desc part {t}")
    if None not in parts:
        return ("plain", b"".join(parts))
    k = parts.index(None)
    return ("year", b"".join(parts[:k]), b"".join(parts[k + 1:]))


def parse_overrides(text):
    p = P(tokenize(text))
    # skip to the '=' of the overrides binding
    while True:
        t = p.next()
        if t == ("id", "overrides"):
            break
    while p.next()[0] != "=":
        pass
    p.expect("[")
    entries = []
    while p.peek()[0] != "]":
        p.expect("(")
        name = p.expect("str")[1]
        p.expect(",")
        desc = parse_desc(p)
        p.expect(",")
        schema = parse_value(p)
        p.expect(")")
        entries.append((name, desc, schema))
        if p.peek()[0] == ";":
            p.next()
    return entries


def enc_str(b):
    return str(len(b)).encode() + b":" + b


def enc_value(v):
    tag, x = v
    if tag == "null":
        return b"n"
    if tag == "bool":
        return b"t" if x else b"f"
    if tag == "int":
        return b"i" + str(x).encode() + b";"
    if tag == "str":
        return b"s" + enc_str(x)
    if tag == "arr":
        return b"a" + str(len(x)).encode() + b":" + b"".join(enc_value(i) for i in x)
    if tag == "obj":
        return (b"o" + str(len(x)).encode() + b":" +
                b"".join(enc_str(k) + enc_value(val) for k, val in x))
    raise ValueError(tag)


def enc_entry(name, desc, schema):
    out = enc_str(name)
    if desc[0] == "plain":
        out += b"d" + enc_str(desc[1])
    else:
        out += b"y" + enc_str(desc[1]) + enc_str(desc[2])
    out += enc_value(schema)
    return out


def sla_literal(b):
    s = b.decode("ascii")
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n").replace("\r", "\\r") + '"'


def main():
    entries = parse_overrides(open(SRC, encoding="utf-8").read())
    assert len(entries) == 11, len(entries)
    names = [e[0].decode() for e in entries]
    lines = [
        "// Generated tool_wire data (mechanically extracted from",
        "// lib/tool_wire.ml by tests/gen_tool_wire.py; do not",
        "// hand-edit). One encoded blob per overrides entry;",
        "// format documented in the generator and tool_wire.sla.",
        "",
        f"fn tw_entry_count() -> i64 {{ return {len(entries)}; }}",
        "",
        "fn tw_data(idx: i64) -> Str {",
    ]
    for i, (name, desc, schema) in enumerate(entries):
        blob = enc_entry(name, desc, schema)
        assert all(c < 128 for c in blob)
        lines.append(f"    // {i}: {name.decode()}")
        lines.append(f"    if idx == {i} {{ return str_from_string({sla_literal(blob)}); }};")
    lines.append('    return str_from_string("");')
    lines.append("}")
    lines.append("")
    open(DST, "w", encoding="utf-8").write("\n".join(lines))
    print(f"wrote {DST}: {len(entries)} entries {names}")


if __name__ == "__main__":
    main()
