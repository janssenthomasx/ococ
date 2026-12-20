#!/usr/bin/env python3
"""Mechanical extraction of the unicode_norm tables into SLA sources.

Source of truth: lib/unicode_norm.ml (decomposition_table,
combining_class_table). This script parses both array literals,
asserts counts / ordering / value ranges, cross-checks with an
independent second parse, computes the longest decomposition
chain, and generates:

  src/unicode_norm_tables.sla   parallel Vec<i64> table builders
  tests/unicode_norm_cases.sla  differential case data (SLA side)
  tests/unicode_norm_cases.ml   differential case data (OCaml side)

Generated files are checked in; rerun this script after any change
to lib/unicode_norm.ml. Never hand-edit the generated tables.

Table encoding (SLA side): decomp = keys + part1 + part2 parallel
arrays, part2 == -1 marks a single-part decomposition (all real
parts are >= 0, asserted below); cc = keys + classes. Values are
packed as 4-char base36 in string literals and decoded by
un_parse_b36 at table-build time: the original push-per-value
encoding (chunked builders under the 5000-instruction referee
limit, GAPS.md G9) made the frontend compile ~7500 pushes across
~190 functions, which exceeded 20 minutes under CPU sharing and
was killed before finishing; literal data compiles in seconds
and the decoded arrays are identical (differential-verified). Segments return fresh
Vecs (accumulator-by-value chaining copies quadratically).
"""
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve()
CRATE = HERE.parent.parent
ROOT = CRATE.parent.parent.parent  # ococ repo root (sla/crates/unicode_norm -> root)
SRC = ROOT / "lib" / "unicode_norm.ml"
CHUNK = 40

text = SRC.read_text(encoding="utf-8")

# --- parse 1: split on the two table bindings -------------------------------
decomp_seg = text.split("let decomposition_table")[1].split("let combining_class_table")[0]
cc_seg = text.split("let combining_class_table")[1].split("let table_lookup")[0]
decomp = [(int(cp), [int(p) for p in parts.split(";") if p.strip()])
          for cp, parts in re.findall(r"\((\d+),\s*\[([0-9; ]+)\]\)", decomp_seg)]
cc = [(int(k), int(v)) for k, v in re.findall(r"\((\d+),\s*(\d+)\)", cc_seg)]

# --- parse 2 (independent): token scan over the whole file ------------------
tok_decomp = [(int(cp), [int(p) for p in parts.split(";") if p.strip()])
              for cp, parts in re.findall(r"\((\d+), \[([0-9; ]+)\]\)", text)]
tok_cc = [(int(k), int(v)) for k, v in re.findall(r"\((\d+), (\d+)\)", cc_seg)]
assert decomp == tok_decomp, "decomp parses disagree"
assert cc == tok_cc, "cc parses disagree"

# --- assertions --------------------------------------------------------------
assert len(decomp) == 2061, len(decomp)
assert len(cc) == 922, len(cc)
dkeys = [cp for cp, _ in decomp]
ckeys = [k for k, _ in cc]
assert all(dkeys[i] < dkeys[i + 1] for i in range(len(dkeys) - 1)), "decomp keys not ascending"
assert all(ckeys[i] < ckeys[i + 1] for i in range(len(ckeys) - 1)), "cc keys not ascending"
assert dkeys[-1] == 195101 and ckeys[-1] == 125258
assert all(len(parts) in (1, 2) for _, parts in decomp)
assert all(p >= 0 for _, parts in decomp for p in parts), "negative part breaks -1 sentinel"
assert all(v >= 1 for _, v in cc), "cc class 0 would collide with the default"
mp = dict(decomp)
ccmap = dict(cc)

# --- longest expansion chain -------------------------------------------------
def expand(cp):
    if cp in mp:
        out = []
        for p in mp[cp]:
            out += expand(p)
        return out
    return [cp]

def depth(cp):
    return 1 + max(depth(p) for p in mp[cp]) if cp in mp else 0

max_depth_cp = max(mp, key=depth)
max_len_cp = max(mp, key=lambda cp: len(expand(cp)))
print(f"decomp entries={len(decomp)} cc entries={len(cc)}")
print(f"max chain depth={depth(max_depth_cp)} at cp={max_depth_cp} expanded={expand(max_depth_cp)}")
print(f"max expanded len={len(expand(max_len_cp))} at cp={max_len_cp} expanded={expand(max_len_cp)}")
print(f"depth distribution: " + str({d: sum(1 for cp in mp if depth(cp) == d) for d in (1, 2, 3)}))

# --- differential case data --------------------------------------------------
# combining_class samples outside the table: specials + first/last of each gap.
gap_samples = [0, -1, 195102, 1114111]
for i in range(len(ckeys) - 1):
    lo, hi = ckeys[i] + 1, ckeys[i + 1] - 1
    if lo <= hi:
        gap_samples.append(lo)
        if hi != lo:
            gap_samples.append(hi)
# idempotence sample over single cps: every 37th decomp key + all depth-3 keys.
is_keys = [cp for i, cp in enumerate(dkeys) if i % 37 == 0 or depth(cp) == 3]

SEQS = [
    [],                                  # empty
    [65],                                # single starter
    [768],                               # single combining (cc 230)
    [192],                               # precomposed A-grave
    [65, 769, 768],                      # equal class 230,230: stable, no swap
    [65, 807, 768],                      # 202 then 230: ascending, no swap
    [65, 768, 807],                      # 230 then 202: swap
    [65, 768, 98, 807],                  # combining after second starter stays
    [768, 807],                          # no starter: 230,202 swaps
    [65, 769, 807, 768, 772],            # mixed multi-pass ordering
    [8066],                              # deepest chain (depth 3)
    [482],                               # depth 2: [198,772]
    [97, 837, 768, 807, 769, 772, 808, 775, 770, 774, 780],  # 10 combining, scrambled
    [195, 807, 945, 769, 832],           # decomposed + plain + single-part mixed
    [-5, 768],                           # negative cp is a starter (cc 0)
    [1114111, 768],                      # beyond Unicode range starter
    [65, 768, 92912],                    # class 1 bubbles before class 230
    [65, 769, 768, 770, 772],            # long equal-class run: stability witness
    [65, 768, 807, 69, 769, 807],        # two starters, each with combining pair
    [65, 768],                           # already decomposed
    [0, 768],                            # cp 0 starter
    [8070, 768, 807],                    # depth-3 expansion then reorder
    [832, 769],                          # single-part decomp [768] then stable pair
    [945, 837, 837, 768],                # class 240 run then 230: swaps across equals only by >
]
flat_seqs = []
for s in SEQS:
    flat_seqs.append(len(s))
    flat_seqs += s

# --- SLA emission helpers ----------------------------------------------------
# Compact encoding: each value as 4 base36 chars (max 36^4-1 =
# 1679615 > largest cp 195101 and seq value 1114111), packed
# into string literals chunked at 1024 values. The push-per-value
# encoding made the SLA frontend compile ~7500 pushes across
# ~190 chunk functions, which took >20 min under CPU sharing
# and got killed before finishing (2026-12-19); literal data
# compiles in seconds. Stored value = actual + bias (bias 1 for
# decomp p2 so the -1 sentinel becomes 0; bias 16 for case data
# with small negatives; bias 0 elsewhere).
B36 = "0123456789abcdefghijklmnopqrstuvwxyz"

def b36(v, bias):
    x = v + bias
    assert 0 <= x < 36 ** 4, (v, bias)
    out = []
    for _ in range(4):
        out.append(B36[x % 36])
        x //= 36
    return "".join(reversed(out))

def emit_data_fn(lines, name, values, bias):
    packed = "".join(b36(v, bias) for v in values)
    chunks = [packed[k:k + 4096] for k in range(0, len(packed), 4096)] or [""]
    lines.append(f"fn {name}_data() -> Str {{")
    lines.append(f'    let s: Str = str_from_string("{chunks[0]}");')
    for c in chunks[1:]:
        lines.append(f'    s = str_cat(s, str_from_string("{c}"));')
    lines.append("    return s;")
    lines.append("}")
    lines.append("")
    lines.append(f"fn {name}() -> Vec<i64> {{")
    lines.append(f"    return un_parse_b36({name}_data(), {len(values)}, {bias});")
    lines.append("}")
    lines.append("")

PARSER = """fn un_b36_digit(b: i64) -> i64 {
    if b >= 48 && b <= 57 { return b - 48; };
    return b - 87;
}

// Decode n fixed-width base36 values (4 chars each, stored
// value = actual + bias) from packed literal data.
fn un_parse_b36(s: Str, n: i64, bias: i64) -> Vec<i64> {
    let out: Vec<i64> = Vec::new();
    let i: i64 = 0;
    while i < n {
        let o: u64 = (4 * i) as u64;
        let v: i64 = un_b36_digit(str_byte(s, o));
        v = v * 36 + un_b36_digit(str_byte(s, o + 1));
        v = v * 36 + un_b36_digit(str_byte(s, o + 2));
        v = v * 36 + un_b36_digit(str_byte(s, o + 3));
        out.push(v - bias);
        i = i + 1;
    }
    return out;
}
"""

hdr = ("// GENERATED by tests/gen_tables.py from lib/unicode_norm.ml --\n"
       "// do not hand-edit. Rerun the generator after table changes.\n")

lines = [hdr,
         f"// decomposition_table: {len(decomp)} entries, keys ascending,",
         "// part2 == -1 marks a single-part decomposition.",
         f"// combining_class_table: {len(cc)} entries, keys ascending.",
         f"// Longest chain: depth {depth(max_depth_cp)} at cp {max_depth_cp} -> {expand(max_depth_cp)}.",
         "// Data encoding: 4-char base36 fixed width in string",
         "// literals (see gen_tables.py); un_parse_b36 decodes.",
         "",
         PARSER]
emit_data_fn(lines, "un_decomp_keys", dkeys, 0)
emit_data_fn(lines, "un_decomp_p1", [parts[0] for _, parts in decomp], 0)
emit_data_fn(lines, "un_decomp_p2", [parts[1] if len(parts) == 2 else -1 for _, parts in decomp], 1)
emit_data_fn(lines, "un_cc_keys", ckeys, 0)
emit_data_fn(lines, "un_cc_classes", [v for _, v in cc], 0)
(CRATE / "src" / "unicode_norm_tables.sla").write_text("\n".join(lines), encoding="utf-8")

lines = [hdr, "// Differential case data (SLA side); the OCaml side is",
         "// unicode_norm_cases.ml, generated from the same source list.",
         "// Same base36 literal encoding as the tables (bias 16).", ""]
emit_data_fn(lines, "un_case_gap_samples", gap_samples, 16)
emit_data_fn(lines, "un_case_is_keys", is_keys, 16)
lines.append("// Sequences flattened as [len, elems..., len, elems..., ...].")
emit_data_fn(lines, "un_case_seqs_flat", flat_seqs, 16)
lines.append(f"fn un_case_seq_count() -> i64 {{ return {len(SEQS)}; }}")
lines.append("")
(CRATE / "tests" / "unicode_norm_cases.sla").write_text("\n".join(lines), encoding="utf-8")

# --- OCaml emission ----------------------------------------------------------
def ml_int_list(xs):
    return "[" + "; ".join(str(x) for x in xs) + "]"

ml = ["(* GENERATED by gen_tables.py -- do not hand-edit. *)",
      "(* Differential case data (OCaml side); mirrors unicode_norm_cases.sla. *)",
      "",
      f"let gap_samples = {ml_int_list(gap_samples)}",
      "",
      f"let is_keys = {ml_int_list(is_keys)}",
      "",
      "let seqs = ["]
for s in SEQS:
    ml.append(f"  {ml_int_list(s)};")
ml.append("]")
ml.append("")
(CRATE / "tests" / "unicode_norm_cases.ml").write_text("\n".join(ml), encoding="utf-8")

print(f"gap_samples={len(gap_samples)} is_keys={len(is_keys)} seqs={len(SEQS)}")
print("generated: src/unicode_norm_tables.sla tests/unicode_norm_cases.sla tests/unicode_norm_cases.ml")
