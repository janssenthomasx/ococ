#!/usr/bin/env python3
"""Mechanically extract SLA table fragments from the OCaml sources.

Reads lib/tui_util.ml range tables, lib/fuzzy_accents.ml fold table and
lib/tui_dialog.ml default_commands, and prints SLA fragments (chunked
push builders) to stdout. Provenance: every emitted constant is copied
from the OCaml source; nothing is hand-transcribed.
"""
import re
import sys

REPO = sys.argv[1] if len(sys.argv) > 1 else "."


def read(path):
    with open(path, encoding="utf-8") as f:
        return f.read()


def extract_ranges(src, name):
    m = re.search(r"let %s =\n\s*\[\|(.*?)\|\]" % re.escape(name), src, re.S)
    if not m:
        raise SystemExit("table not found: " + name)
    pairs = re.findall(r"\(\s*(0x[0-9A-Fa-f]+|\d+)\s*,\s*(0x[0-9A-Fa-f]+|\d+)\s*\)", m.group(1))
    return [(int(a, 0), int(b, 0)) for a, b in pairs]


def emit_ranges(fn_name, pairs, chunk=48):
    out = []
    flat = []
    for a, b in pairs:
        flat.extend([a, b])
    nchunks = (len(flat) + chunk - 1) // chunk
    for ci in range(nchunks):
        part = flat[ci * chunk:(ci + 1) * chunk]
        out.append("fn %s_%d(v: Vec<i64>) -> Vec<i64> {" % (fn_name, ci))
        for x in part:
            out.append("    v.push(%d);" % x)
        out.append("    return v;")
        out.append("}")
        out.append("")
    out.append("fn %s() -> Vec<i64> {" % fn_name)
    out.append("    let v: Vec<i64> = Vec::new();")
    for ci in range(nchunks):
        out.append("    v = %s_%d(v);" % (fn_name, ci))
    out.append("    return v;")
    out.append("}")
    out.append("")
    return "\n".join(out)


def sla_str(s):
    # Emit an SLA string literal: raw UTF-8 (the SLA lexer accepts
    # it; \\x escapes are unsupported).
    out = []
    for ch in s:
        o = ord(ch)
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        elif ch == "\r":
            out.append("\\r")
        elif o < 32:
            raise SystemExit("control char in literal: %r" % s)
        else:
            out.append(ch)
    return '"' + "".join(out) + '"'


def ocaml_unescape(s):
    # Decode an OCaml string literal body (no surrounding quotes).
    res = []
    i = 0
    while i < len(s):
        c = s[i]
        if c != "\\":
            res.append(c)
            i += 1
            continue
        n = s[i + 1]
        if n == "n":
            res.append("\n"); i += 2
        elif n == "t":
            res.append("\t"); i += 2
        elif n == "r":
            res.append("\r"); i += 2
        elif n == "\\":
            res.append("\\"); i += 2
        elif n == '"':
            res.append('"'); i += 2
        elif n == "'":
            res.append("'"); i += 2
        elif n.isdigit():
            res.append(chr(int(s[i + 1:i + 4]))); i += 4
        elif n == "x":
            res.append(chr(int(s[i + 2:i + 4], 16))); i += 4
        elif n == "u":
            j = s.index("}", i)
            res.append(chr(int(s[i + 3:j], 16))); i = j + 1
        elif n in " \t\n":
            # line continuation: skip whitespace incl. newline
            j = i + 1
            while j < len(s) and s[j] in " \t\n":
                j += 1
            i = j
        else:
            raise SystemExit("unknown escape \\%s in %r" % (n, s))
    return "".join(res)


def main():
    util = read(REPO + "/lib/tui_util.ml")
    accents = read(REPO + "/lib/fuzzy_accents.ml")
    dialog = read(REPO + "/lib/tui_dialog.ml")

    parts = []
    parts.append("// ---- generated tables (gen_tui_dialog_tables.py) ----")
    parts.append("// Range tables copied verbatim from lib/tui_util.ml;")
    parts.append("// flat [lo, hi, lo, hi, ...] searched by bisection.")
    parts.append("")
    for name, fn in [
        ("extend_ranges", "td_extend_ranges"),
        ("spacing_mark_ranges", "td_spacing_mark_ranges"),
        ("prepend_ranges", "td_prepend_ranges"),
        ("extended_pictographic_ranges", "td_pictographic_ranges"),
        ("wide_ranges", "td_wide_ranges"),
    ]:
        parts.append(emit_ranges(fn, extract_ranges(util, name)))

    # virama list
    m = re.search(r"let is_virama cp =\n\s*List\.mem cp\n\s*\[(.*?)\]", util, re.S)
    vir = [int(x, 0) for x in re.findall(r"0x[0-9A-Fa-f]+|\d+", m.group(1))]
    parts.append("fn td_is_virama(cp: i64) -> bool {")
    for v in vir:
        parts.append("    if cp == %d { return true; };" % v)
    parts.append("    return false;")
    parts.append("}")
    parts.append("")

    # accents fold: parallel key vec + value vec (binary search by key)
    fold = re.findall(r'\(\s*(0x[0-9A-Fa-f]+|\d+)\s*,\s*"((?:[^"\\]|\\.)*)"\s*\)', accents)
    keys = [int(k, 0) for k, _ in fold]
    vals = [ocaml_unescape(v) for _, v in fold]
    assert keys == sorted(keys), "fold table not sorted"
    parts.append("// Fuzzy_accents.fold copied verbatim (sorted keys).")
    chunk = 48
    nchunks = (len(keys) + chunk - 1) // chunk
    for ci in range(nchunks):
        parts.append("fn td_fold_keys_%d(v: Vec<i64>) -> Vec<i64> {" % ci)
        for x in keys[ci * chunk:(ci + 1) * chunk]:
            parts.append("    v.push(%d);" % x)
        parts.append("    return v;")
        parts.append("}")
        parts.append("")
    parts.append("fn td_fold_keys() -> Vec<i64> {")
    parts.append("    let v: Vec<i64> = Vec::new();")
    for ci in range(nchunks):
        parts.append("    v = td_fold_keys_%d(v);" % ci)
    parts.append("    return v;")
    parts.append("}")
    parts.append("")
    for ci in range(nchunks):
        parts.append("fn td_fold_vals_%d(v: Vec<Str>) -> Vec<Str> {" % ci)
        for x in vals[ci * chunk:(ci + 1) * chunk]:
            parts.append("    v.push(td_lit(%s));" % sla_str(x))
        parts.append("    return v;")
        parts.append("}")
        parts.append("")
    parts.append("fn td_fold_vals() -> Vec<Str> {")
    parts.append("    let v: Vec<Str> = Vec::new();")
    for ci in range(nchunks):
        parts.append("    v = td_fold_vals_%d(v);" % ci)
    parts.append("    return v;")
    parts.append("}")
    parts.append("")

    # default_commands: parse cmd lines inside `let default_commands =`
    start = dialog.index("let default_commands =")
    end = dialog.index("let session_only_commands =")
    block = dialog[start:end]
    # strip comments
    block = re.sub(r"\(\*.*?\*\)", "", block, flags=re.S)
    cmds = []
    pat = re.compile(
        r'cmd\s+((?:~\w+:\s*(?:"(?:[^"\\]|\\.)*"|true|false)\s+)*)'
        r'"((?:[^"\\]|\\.)*)"\s+"((?:[^"\\]|\\.)*)"\s+"((?:[^"\\]|\\.)*)"',
        re.S)
    for m in pat.finditer(block):
        opts, cid, title, group = m.groups()
        desc = None
        shortcut = ""
        suggested = False
        palette = True
        for om in re.finditer(r'~(\w+):\s*("(?:[^"\\]|\\.)*"|true|false)', opts, re.S):
            name, val = om.groups()
            if name == "description":
                desc = ocaml_unescape(val[1:-1])
            elif name == "shortcut":
                shortcut = ocaml_unescape(val[1:-1])
            elif name == "suggested":
                suggested = val == "true"
            elif name == "palette":
                palette = val == "true"
            else:
                raise SystemExit("unknown cmd opt " + name)
        cmds.append((ocaml_unescape(cid), ocaml_unescape(title),
                     ocaml_unescape(group), desc, shortcut, suggested, palette))
    if len(cmds) < 50:
        raise SystemExit("only %d commands parsed" % len(cmds))
    parts.append("// default_commands copied verbatim from lib/tui_dialog.ml.")
    chunk = 8
    nchunks = (len(cmds) + chunk - 1) // chunk
    for ci in range(nchunks):
        parts.append("fn td_default_commands_%d(v: Vec<TdCommand>) -> Vec<TdCommand> {" % ci)
        for (cid, title, group, desc, shortcut, suggested, palette) in cmds[ci * chunk:(ci + 1) * chunk]:
            if desc is None:
                desc_s = "td_none_str()"
            else:
                desc_s = "td_some_str(td_lit(%s))" % sla_str(desc)
            parts.append(
                "    v.push(td_make_command(%s, td_lit(%s), td_lit(%s), td_lit(%s), td_lit(%s), %s, %s));"
                % (desc_s, sla_str(cid), sla_str(title), sla_str(group),
                   sla_str(shortcut),
                   "true" if suggested else "false",
                   "true" if palette else "false"))
        parts.append("    return v;")
        parts.append("}")
        parts.append("")
    parts.append("fn td_default_commands() -> Vec<TdCommand> {")
    parts.append("    let v: Vec<TdCommand> = Vec::new();")
    for ci in range(nchunks):
        parts.append("    v = td_default_commands_%d(v);" % ci)
    parts.append("    return v;")
    parts.append("}")
    parts.append("")

    # session_only_commands
    start = dialog.index("let session_only_commands =")
    end = dialog.index("type palette_setting")
    block = dialog[start:end]
    block = re.sub(r"\(\*.*?\*\)", "", block, flags=re.S)
    ids = [ocaml_unescape(x) for x in re.findall(r'"((?:[^"\\]|\\.)*)"', block)]
    parts.append("fn td_session_only_commands() -> Vec<Str> {")
    parts.append("    let v: Vec<Str> = Vec::new();")
    for x in ids:
        parts.append("    v.push(td_lit(%s));" % sla_str(x))
    parts.append("    return v;")
    parts.append("}")
    parts.append("")

    # leader_commands
    start = dialog.index("let leader_commands =")
    end = dialog.index("let global_step")
    block = dialog[start:end]
    pairs = re.findall(r'\(\s*"((?:[^"\\]|\\.)*)"\s*,\s*"((?:[^"\\]|\\.)*)"\s*\)', block)
    parts.append("fn td_leader_commands() -> Vec<TdStrPair> {")
    parts.append("    let v: Vec<TdStrPair> = Vec::new();")
    for a, b in pairs:
        parts.append("    v.push(TdStrPair { a: td_lit(%s), b: td_lit(%s) });"
                     % (sla_str(ocaml_unescape(a)), sla_str(ocaml_unescape(b))))
    parts.append("    return v;")
    parts.append("}")
    parts.append("")

    sys.stdout.write("\n".join(parts))


if __name__ == "__main__":
    main()
