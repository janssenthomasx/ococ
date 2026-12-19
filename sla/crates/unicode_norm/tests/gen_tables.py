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
parts are >= 0, asserted below); cc = keys + classes. Builders are
split into chunk functions of 40 pushes: the SA referee caps a
function at 5000 instructions and one Vec<i64> push inlines ~95
(probed 2026-12-19: 52 pushes pass, 53 trap FnSizeLimitExceeded),
so 40 keeps a safe margin (GAPS.md G9). Segments return fresh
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
SEGS_PER_SUB = 20

def emit_vec_builder(lines, name, values):
    """Segment builders: each segment fn returns its own Vec (40
    pushes, ~3838 instructions < 5000 cap); sub-builders append at
    most 20 segments into a local accumulator; the entry fn
    appends the sub-builders. Passing one accumulator Vec by
    value through every chunk (the naive chain) copies it per
    chunk -- quadratic -- so segments return fresh Vecs instead.
    Segment fns take an ignored i64 parameter, the (i64) -> T
    dispatch shape that avoids the G8 same-signature rejection.
    """
    nchunks = (len(values) + CHUNK - 1) // CHUNK
    for c in range(nchunks):
        lines.append(f"fn {name}_s{c}(x: i64) -> Vec<i64> {{")
        lines.append("    let v: Vec<i64> = Vec::new();")
        for x in values[c * CHUNK:(c + 1) * CHUNK]:
            lines.append(f"    v.push({x});")
        lines.append("    return v;")
        lines.append("}")
        lines.append("")
    nsubs = (nchunks + SEGS_PER_SUB - 1) // SEGS_PER_SUB
    for b in range(nsubs):
        lines.append(f"fn {name}_b{b}(x: i64) -> Vec<i64> {{")
        lines.append("    let acc: Vec<i64> = Vec::new();")
        for c in range(b * SEGS_PER_SUB, min((b + 1) * SEGS_PER_SUB, nchunks)):
            lines.append(f"    let s{c}: Vec<i64> = {name}_s{c}(0);")
            lines.append(f"    let j{c}: i64 = 0;")
            lines.append(f"    while j{c} < len(s{c}) {{ acc.push(s{c}[j{c}]); j{c} = j{c} + 1; }}")
        lines.append("    return acc;")
        lines.append("}")
        lines.append("")
    lines.append(f"fn {name}() -> Vec<i64> {{")
    lines.append("    let acc: Vec<i64> = Vec::new();")
    for b in range(nsubs):
        lines.append(f"    let b{b}: Vec<i64> = {name}_b{b}(0);")
        lines.append(f"    let k{b}: i64 = 0;")
        lines.append(f"    while k{b} < len(b{b}) {{ acc.push(b{b}[k{b}]); k{b} = k{b} + 1; }}")
    lines.append("    return acc;")
    lines.append("}")
    lines.append("")

hdr = ("// GENERATED by tests/gen_tables.py from lib/unicode_norm.ml --\n"
       "// do not hand-edit. Rerun the generator after table changes.\n")

lines = [hdr,
         f"// decomposition_table: {len(decomp)} entries, keys ascending,",
         "// part2 == -1 marks a single-part decomposition.",
         f"// combining_class_table: {len(cc)} entries, keys ascending.",
         f"// Longest chain: depth {depth(max_depth_cp)} at cp {max_depth_cp} -> {expand(max_depth_cp)}.",
         ""]
emit_vec_builder(lines, "un_decomp_keys", dkeys)
emit_vec_builder(lines, "un_decomp_p1", [parts[0] for _, parts in decomp])
emit_vec_builder(lines, "un_decomp_p2", [parts[1] if len(parts) == 2 else -1 for _, parts in decomp])
emit_vec_builder(lines, "un_cc_keys", ckeys)
emit_vec_builder(lines, "un_cc_classes", [v for _, v in cc])
(CRATE / "src" / "unicode_norm_tables.sla").write_text("\n".join(lines), encoding="utf-8")

lines = [hdr, "// Differential case data (SLA side); the OCaml side is",
         "// unicode_norm_cases.ml, generated from the same source list.", ""]
emit_vec_builder(lines, "un_case_gap_samples", gap_samples)
emit_vec_builder(lines, "un_case_is_keys", is_keys)
lines.append("// Sequences flattened as [len, elems..., len, elems..., ...].")
emit_vec_builder(lines, "un_case_seqs_flat", flat_seqs)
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
