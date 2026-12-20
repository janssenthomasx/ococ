#!/usr/bin/env python3
"""Generate the tui_slot differential case tables for both
sides from one spec: tui_slot_cases.sla (SLA harness tables)
and tui_slot_cases.ml (OCaml oracle tables). Run by
run_tui_slot_diff.sh before building either side, so the
two tables cannot drift.

Case spec: (paths, claims) where paths is a list of mounted
paths or ("mounted", home, sidebar) for Tui_slot's own
mounted_paths. Claims are (placement, path, text) triples.
Compose probe paths per case: the case paths followed by
fixed extras, deduplicated in order.
"""

import os

HERE = os.path.dirname(os.path.abspath(__file__))

M_STD = ("mounted", False, True)
M_HOME = ("mounted", True, False)

CASES = [
    # 0: empty claims
    (M_STD, []),
    # 1: test_tui17 case 1 -- four placements compose in order
    (M_STD, [
        ("before", "prompt.footer", "BEFORE"),
        ("prepend", "prompt.footer", "PREPEND"),
        ("append", "prompt.footer", "APPEND"),
        ("after", "prompt.footer", "AFTER"),
    ]),
    # 2: test_tui17 case 2 -- ancestor replace swallows
    # descendant replace + inside claims, last replace wins
    (M_STD, [
        ("replace", "prompt.footer.status", "INNER-REPLACE"),
        ("append", "prompt.footer.status", "INNER-APPEND"),
        ("replace", "prompt.footer", "FIRST"),
        ("replace", "prompt.footer", "TAKEOVER"),
        ("before", "prompt.footer", "BEFORE"),
        ("after", "prompt.footer", "AFTER"),
        ("prepend", "prompt.footer", "INSIDE"),
    ]),
    # 3: test_tui17 case 3 -- degrade / suppress / invalid
    (M_STD, [
        ("append", "prompt.footer.missing", "DEGRADED"),
        ("replace", "prompt.footer.missing", "GONE"),
        ("append", "no.such.path", "ORPHAN"),
        ("append", ".bad", "INVALID"),
    ]),
    # 4: no mounted paths at all
    ([], [
        ("append", "a", "X"),
        ("replace", "a", "R"),
        ("before", "a.b", "Y"),
        ("append", "a..b", "Z"),
    ]),
    # 5: invalid replace paths + one valid
    (["a"], [
        ("replace", "", "E1"),
        ("replace", ".a", "E2"),
        ("replace", "a.", "E3"),
        ("replace", "a..b", "E4"),
        ("replace", "..", "E5"),
        ("replace", ".", "E6"),
        ("replace", "a", "OK"),
    ]),
    # 6: invalid additive paths across placements
    (["a"], [
        ("before", "a..b", "B"),
        ("prepend", ".x", "P"),
        ("append", "a.", "A"),
        ("after", "", "F"),
        ("append", "a", "OK"),
    ]),
    # 7: last replace wins x3, plus a descendant replace
    (["a", "a.b"], [
        ("replace", "a", "R1"),
        ("replace", "a", "R2"),
        ("replace", "a", "R3"),
        ("replace", "a.b", "RB"),
    ]),
    # 8: nested boundaries, claims deep-first
    (["a", "a.b", "a.b.c", "a.b.c.d"], [
        ("replace", "a.b.c", "C"),
        ("replace", "a.b", "B"),
        ("replace", "a", "A"),
    ]),
    # 9: nested boundaries, claims shallow-first
    (["a", "a.b", "a.b.c", "a.b.c.d"], [
        ("replace", "a", "A"),
        ("replace", "a.b", "B"),
        ("replace", "a.b.c", "C"),
    ]),
    # 10: sibling boundaries with additive claims inside each
    (["a", "a.b", "a.b.x", "a.c", "a.c.y"], [
        ("replace", "a.b", "RB"),
        ("replace", "a.c", "RC"),
        ("append", "a.b.x", "IN-B"),
        ("append", "a.c.y", "IN-C"),
        ("append", "a", "ON-A"),
        ("before", "a.b", "BEFORE-B"),
        ("after", "a.c", "AFTER-C"),
    ]),
    # 11: boundary contents vs outside siblings
    (["a", "a.b", "a.b.x"], [
        ("replace", "a.b", "RB"),
        ("prepend", "a.b", "PRE-IN"),
        ("append", "a.b", "APP-IN"),
        ("before", "a.b", "BEF-OUT"),
        ("after", "a.b", "AFT-OUT"),
        ("before", "a.b.x", "BEF-IN"),
        ("prepend", "a.b.x", "PRE-IN2"),
        ("append", "a.b.x", "APP-IN2"),
        ("after", "a.b.x", "AFT-IN"),
    ]),
    # 12: degrade to nearest surviving ancestor
    (["a", "a.b"], [
        ("append", "a.b.c.d.e", "DEEP"),
        ("prepend", "a.x.y", "MID"),
        ("before", "zzz", "ORPHAN"),
        ("after", "a.b.c", "NEAR"),
    ]),
    # 13: degrade vs boundary suppression
    (["a", "a.b"], [
        ("replace", "a.b", "RB"),
        ("append", "a.b.c", "SUPPRESSED"),
        ("append", "a.c", "DEGRADED"),
        ("before", "a.b", "SURVIVES"),
    ]),
    # 14: degraded appends land in an existing bucket
    (["a"], [
        ("before", "a", "B"),
        ("append", "a.x", "D1"),
        ("after", "a", "F"),
        ("prepend", "a.y.z", "D2"),
    ]),
    # 15: unknown placements are additive, default append
    (["a"], [
        ("bogus", "a", "U1"),
        ("", "a", "U2"),
        ("Replace", "a", "U3"),
        ("REPLACE", "a", "U4"),
        ("replace ", "a", "U5"),
        (" append", "a", "U6"),
        ("APPEND", "a", "U7"),
        ("replace", "a", "REAL"),
    ]),
    # 16: enable order does not matter across passes
    (["a", "a.b"], [
        ("append", "a.b", "EARLY-APPEND"),
        ("replace", "a", "RA"),
        ("prepend", "a", "LATE-PREPEND"),
        ("before", "a", "BEF"),
    ]),
    # 17: final slotted order (boundaries fold to front)
    (["a", "b", "c"], [
        ("append", "b", "AB"),
        ("append", "a", "AA"),
        ("replace", "c", "RC"),
        ("before", "c", "BC"),
        ("replace", "a", "RA"),
    ]),
    # 18: multi-line texts through compose / inline
    (["a"], [
        ("replace", "a", "l1\nl2\n"),
        ("append", "a", "x\n\ny"),
        ("before", "a", ""),
        ("after", "a", "\n"),
        ("prepend", "a", "p1\np2"),
    ]),
    # 19: duplicate claims are kept; duplicate replace displaces
    (["a"], [
        ("append", "a", "dup"),
        ("append", "a", "dup"),
        ("replace", "a", "R"),
        ("replace", "a", "R"),
    ]),
    # 20: unmounted replace inside a boundary region is
    # suppressed by None, mounted one by the boundary
    (["a", "a.b"], [
        ("replace", "a", "RA"),
        ("replace", "a.b.c", "UNMOUNTED"),
        ("replace", "a.b", "SWALLOWED"),
    ]),
    # 21: ancestor search skips unmounted middles
    (["a", "a.b.c"], [
        ("append", "a.b.c.d.e", "TO-ABC"),
        ("append", "a.b.x", "TO-A"),
        ("append", "a.b.c.d", "TO-ABC2"),
    ]),
    # 22: invalid entries inside the paths list itself
    (["a..b", "a", ".a"], [
        ("replace", "a..b", "BAD-REPLACE"),
        ("append", "a..b", "BAD-APPEND"),
        ("append", "a", "OK"),
        ("append", ".a", "BAD2"),
    ]),
    # 23: home route mounted set
    (M_HOME, [
        ("append", "home.footer.status", "STATUS"),
        ("replace", "home.footer", "HF"),
        ("append", "session.panel", "NOPE"),
        ("append", "home.footer.x", "DEGRADED?"),
        ("before", "home.footer", "BEF"),
    ]),
    # 24: single mounted root, deep degrade
    (["app"], [
        ("append", "app.a.b.c.d", "DEEP"),
        ("replace", "app.a", "UNMOUNTED"),
        ("prepend", "app", "PRE"),
    ]),
    # 25: integration mix on the standard mounted set
    (M_STD, [
        ("append", "sidebar.content", "SIDE"),
        ("replace", "prompt.footer.status", "STATUS-R"),
        ("append", "prompt.footer.status", "STATUS-A"),
        ("before", "app", "APP-BEF"),
        ("replace", "session.panel", "PANEL-R"),
        ("prepend", "session.panel", "PANEL-P"),
        ("after", "session.panel", "PANEL-AFT"),
        ("append", "session.panel.inner", "PANEL-IN"),
        ("append", "prompt.footer.file.x", "FILE-DEG"),
        ("replace", "prompt.footer", "FOOT-R"),
        ("append", "prompt.footer.file", "FILE-A"),
        ("before", "prompt.footer.file", "FILE-B"),
        ("append", "sidebar.footer", "SIDE-F"),
        ("replace", "sidebar.footer", "SIDE-FR"),
        ("append", "nowhere.at.all", "ORPHAN"),
        ("after", "app", "APP-AFT"),
    ]),
    # 26: displacement chain meets swallow
    (["a", "a.b", "a.b.c"], [
        ("replace", "a.b", "B1"),
        ("replace", "a.b", "B2"),
        ("replace", "a", "A"),
        ("replace", "a.b.c", "C"),
        ("append", "a.b.c", "IN"),
        ("before", "a", "PRE"),
    ]),
    # 27: every additive placement inside a boundary
    (["a", "a.b"], [
        ("replace", "a", "RA"),
        ("prepend", "a.b", "P"),
        ("after", "a.b", "F"),
        ("append", "a.x", "X"),
        ("before", "a", "B"),
    ]),
    # 28: single-segment paths, no ancestor to degrade to
    (["x"], [
        ("replace", "x", "RX"),
        ("append", "x", "AX"),
        ("before", "x", "BX"),
        ("append", "y", "ORPHAN"),
        ("append", "y.z", "ORPHAN2"),
    ]),
    # 29: text bytes needing escape discipline
    (["a"], [
        ("append", "a", "a\tb"),
        ("append", "a", "c\\d"),
        ("append", "a", 'say "hi"'),
        ("append", "a", "  padded  "),
        ("append", "a", "trail\\"),
    ]),
    # 30: deep boundary only
    (["a", "a.b", "a.b.c"], [
        ("replace", "a.b.c", "RC"),
        ("append", "a.b.c.d", "IN-DEEP"),
        ("append", "a.b", "OUTSIDE"),
        ("prepend", "a.b.c", "CONTENTS"),
        ("after", "a.b.c", "SIBLING"),
    ]),
    # 31: additive order preserved per bucket, buckets
    # interleave by first touch
    (["a", "b"], [
        ("append", "b", "B1"),
        ("append", "a", "A1"),
        ("append", "b", "B2"),
        ("prepend", "a", "A0"),
        ("append", "a", "A2"),
        ("before", "b", "BB"),
        ("prepend", "b", "B0"),
        ("after", "a", "AF"),
    ]),
    # 32: replace winner text is multi-line; compose on the
    # boundary drops prepend/append but keeps before/after
    (["a", "a.b"], [
        ("prepend", "a", "PRE"),
        ("append", "a", "APP"),
        ("before", "a", "BEF\nBEF2"),
        ("after", "a", "AFT"),
        ("replace", "a", "W1\n\nW3"),
    ]),
]

PROBE_EXTRAS = ["prompt.footer", "a", "a.b", "a.b.c", "nope", ""]

VALID_PROBES = ["", ".", "..", "...", "a", "a.", ".a", "a..b", "a.b",
                "a.b.", ".a.b", "a...b", "a.b.c", "a b", "a/b", "-a", "a-"]
CONTAINS_PROBES = [("a", "a"), ("a", "a.b"), ("a", "ab"), ("a", "a."),
                   ("a.b", "a.b.c"), ("a.b", "a.bc"), ("", "a"), ("", ".a"),
                   ("", "."), ("a", "a.b.c"), ("a.b", "a.b"), ("ab", "a.b"),
                   ("a", ""), ("", "")]
DEPTH_PROBES = ["", "a", "a.b", "a..b", ".", "a.b.c.d", ".."]
ANCESTOR_PROBES = [
    ("a.b.c", ["a.b"]),
    ("a.b.c", ["a"]),
    ("a.b.c", ["a.b.c"]),
    ("a.b.c", []),
    ("a", ["a"]),
    ("a.b", ["a", "a.b"]),
    (".a.b", [".a"]),
    (".a.b", [""]),
    (".a.b", [".a", ""]),
    ("a.b.c.d", ["a", "a.b.c"]),
    ("x.y", ["a"]),
    ("a..b", ["a"]),
    ("a.b.", ["a"]),
    ("", ["a"]),
    ("a.b.c", ["a.b", "a"]),
]
LINES_PROBES = [
    [],
    [""],
    ["a"],
    ["a\n"],
    ["\n"],
    ["a\n\nb"],
    ["x", "y\nz", ""],
    ["\n\n"],
    ["a\rb"],
    ["trailing\n\n"],
]


def mounted_list(home, sidebar):
    out = ["app", "prompt.footer", "prompt.footer.status",
           "prompt.footer.file"]
    if home:
        out += ["home.footer", "home.footer.status"]
    else:
        out += ["session.composer.top", "session.panel"]
        if sidebar:
            out += ["sidebar.content", "sidebar.footer"]
    return out


def case_paths(spec):
    if isinstance(spec, tuple):
        return mounted_list(spec[1], spec[2])
    return list(spec)


def probe_paths(spec):
    seen, out = set(), []
    for p in case_paths(spec) + PROBE_EXTRAS:
        if p not in seen:
            seen.add(p)
            out.append(p)
    return out


def esc_lit(s):
    """String literal body shared by OCaml and SLA (both use
    backslash escapes for quote/backslash/newline/tab/CR)."""
    out = []
    for ch in s:
        if ch == "\\":
            out.append("\\\\")
        elif ch == '"':
            out.append('\\"')
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        elif ch == "\r":
            out.append("\\r")
        else:
            out.append(ch)
    return "".join(out)


def sla_str(s):
    return 'ts_lit("%s")' % esc_lit(s)


def ml_str(s):
    return '"%s"' % esc_lit(s)


def gen_sla():
    lines = []
    lines.append("// Generated by gen_tui_slot_cases.py -- do not edit.")
    lines.append("// Differential case tables for the tui_slot crate;")
    lines.append("// imported by tui_slot_harness.sla after tui_slot.sla.")
    lines.append("")
    lines.append("fn ts_lit(s: string) -> Str {")
    lines.append("    return str_from_string(s);")
    lines.append("}")
    lines.append("")
    lines.append("fn ts_claim(placement: string, path: string, text: string) -> TuiClaim {")
    lines.append("    return TuiClaim { placement: ts_lit(placement), path: ts_lit(path), text: ts_lit(text) };")
    lines.append("}")
    lines.append("")
    lines.append("fn ts_case_count() -> i64 { return %d; }" % len(CASES))
    lines.append("")
    # paths_of in groups of 6 (per-function size guard, G9)
    pgroups = [CASES[i:i + 6] for i in range(0, len(CASES), 6)]
    for gi, group in enumerate(pgroups):
        lines.append("fn ts_paths_g%d(i: i64) -> Vec<Str> {" % gi)
        for off, (spec, _claims) in enumerate(group):
            idx = gi * 6 + off
            lines.append("    if i == %d {" % idx)
            if isinstance(spec, tuple):
                lines.append("        return tui_mounted_paths(%s, %s);"
                             % ("true" if spec[1] else "false",
                                "true" if spec[2] else "false"))
            else:
                lines.append("        let v: Vec<Str> = Vec::new();")
                for p in spec:
                    lines.append("        v.push(%s);" % sla_str(p))
                lines.append("        return v;")
            lines.append("    };")
        lines.append("    return Vec::new();")
        lines.append("}")
        lines.append("")
    lines.append("fn ts_paths_of(i: i64) -> Vec<Str> {")
    for gi in range(len(pgroups)):
        lines.append("    if i < %d { return ts_paths_g%d(i); };" % ((gi + 1) * 6, gi))
    lines.append("    return Vec::new();")
    lines.append("}")
    lines.append("")
    # claims_of: one builder fn per case, pushes chunked
    # at 8 per fn (G9: one Vec<TuiClaim> push inlines ~130
    # guard instructions and the SA referee traps above
    # 5000 SA instructions, ~2000 guard; 18-push groups
    # reached 2953 guard and trapped). Chunk fns thread
    # the Vec; range dispatchers keep return sites <= 9.
    for idx, (_spec, claims) in enumerate(CASES):
        chunks = [claims[k:k + 8] for k in range(0, len(claims), 8)]
        for ci, chunk in enumerate(chunks):
            lines.append("fn ts_claims_c%d_p%d(v: Vec<TuiClaim>) -> Vec<TuiClaim> {" % (idx, ci))
            for (pl, pa, tx) in chunk:
                lines.append('    v.push(ts_claim("%s", "%s", "%s"));'
                             % (esc_lit(pl), esc_lit(pa), esc_lit(tx)))
            lines.append("    return v;")
            lines.append("}")
            lines.append("")
        lines.append("fn ts_claims_c%d() -> Vec<TuiClaim> {" % idx)
        lines.append("    let v: Vec<TuiClaim> = Vec::new();")
        for ci in range(len(chunks)):
            lines.append("    v = ts_claims_c%d_p%d(v);" % (idx, ci))
        lines.append("    return v;")
        lines.append("}")
        lines.append("")
    cranges = [list(range(k, min(k + 9, len(CASES)))) for k in range(0, len(CASES), 9)]
    for ri, rng in enumerate(cranges):
        lines.append("fn ts_claims_r%d(i: i64) -> Vec<TuiClaim> {" % ri)
        for idx in rng:
            lines.append("    if i == %d { return ts_claims_c%d(); };" % (idx, idx))
        lines.append("    return Vec::new();")
        lines.append("}")
        lines.append("")
    lines.append("fn ts_claims_of(i: i64) -> Vec<TuiClaim> {")
    for ri, rng in enumerate(cranges):
        lines.append("    if i < %d { return ts_claims_r%d(i); };" % (rng[-1] + 1, ri))
    lines.append("    return Vec::new();")
    lines.append("}")
    lines.append("")
    # probe_paths_of: one builder fn per case (G9: one
    # Vec<Str> push inlines ~86 guard instructions; the
    # longest probe list is 13 pushes, ~1300 guard).
    # Range dispatchers keep return sites <= 9.
    for idx, (spec, _claims) in enumerate(CASES):
        ps = probe_paths(spec)
        lines.append("fn ts_probe_c%d() -> Vec<Str> {" % idx)
        lines.append("    let v: Vec<Str> = Vec::new();")
        for p in ps:
            lines.append("    v.push(%s);" % sla_str(p))
        lines.append("    return v;")
        lines.append("}")
        lines.append("")
    pranges = [list(range(k, min(k + 9, len(CASES)))) for k in range(0, len(CASES), 9)]
    for ri, rng in enumerate(pranges):
        lines.append("fn ts_probe_r%d(i: i64) -> Vec<Str> {" % ri)
        for idx in rng:
            lines.append("    if i == %d { return ts_probe_c%d(); };" % (idx, idx))
        lines.append("    return Vec::new();")
        lines.append("}")
        lines.append("")
    lines.append("fn ts_probe_paths_of(i: i64) -> Vec<Str> {")
    for ri, rng in enumerate(pranges):
        lines.append("    if i < %d { return ts_probe_r%d(i); };" % (rng[-1] + 1, ri))
    lines.append("    return Vec::new();")
    lines.append("}")
    lines.append("")
    # probes
    lines.append("fn ts_valid_count() -> i64 { return %d; }" % len(VALID_PROBES))
    lines.append("fn ts_valid_of(i: i64) -> Str {")
    for idx, p in enumerate(VALID_PROBES):
        lines.append("    if i == %d { return %s; };" % (idx, sla_str(p)))
    lines.append('    return ts_lit("");')
    lines.append("}")
    lines.append("")
    lines.append("fn ts_contains_count() -> i64 { return %d; }" % len(CONTAINS_PROBES))
    lines.append("fn ts_contains_a_of(i: i64) -> Str {")
    for idx, (a, _p) in enumerate(CONTAINS_PROBES):
        lines.append("    if i == %d { return %s; };" % (idx, sla_str(a)))
    lines.append('    return ts_lit("");')
    lines.append("}")
    lines.append("fn ts_contains_p_of(i: i64) -> Str {")
    for idx, (_a, p) in enumerate(CONTAINS_PROBES):
        lines.append("    if i == %d { return %s; };" % (idx, sla_str(p)))
    lines.append('    return ts_lit("");')
    lines.append("}")
    lines.append("")
    lines.append("fn ts_depth_count() -> i64 { return %d; }" % len(DEPTH_PROBES))
    lines.append("fn ts_depth_of(i: i64) -> Str {")
    for idx, p in enumerate(DEPTH_PROBES):
        lines.append("    if i == %d { return %s; };" % (idx, sla_str(p)))
    lines.append('    return ts_lit("");')
    lines.append("}")
    lines.append("")
    lines.append("fn ts_ancestor_count() -> i64 { return %d; }" % len(ANCESTOR_PROBES))
    lines.append("fn ts_ancestor_path_of(i: i64) -> Str {")
    for idx, (p, _ps) in enumerate(ANCESTOR_PROBES):
        lines.append("    if i == %d { return %s; };" % (idx, sla_str(p)))
    lines.append('    return ts_lit("");')
    lines.append("}")
    # ancestor_paths grouped by push budget <= 8 (G9:
    # the single 18-push fn reached 2313 guard)
    agroups = []
    cur, cur_pushes = [], 0
    for idx, (_p, ps) in enumerate(ANCESTOR_PROBES):
        if cur and cur_pushes + len(ps) > 8:
            agroups.append(cur)
            cur, cur_pushes = [], 0
        cur.append((idx, ps))
        cur_pushes += len(ps)
    if cur:
        agroups.append(cur)
    for gi, group in enumerate(agroups):
        lines.append("fn ts_ancestor_paths_g%d(i: i64) -> Vec<Str> {" % gi)
        for idx, ps in group:
            lines.append("    if i == %d {" % idx)
            lines.append("        let v: Vec<Str> = Vec::new();")
            for p in ps:
                lines.append("        v.push(%s);" % sla_str(p))
            lines.append("        return v;")
            lines.append("    };")
        lines.append("    return Vec::new();")
        lines.append("}")
        lines.append("")
    lines.append("fn ts_ancestor_paths_of(i: i64) -> Vec<Str> {")
    for gi, group in enumerate(agroups):
        lines.append("    if i < %d { return ts_ancestor_paths_g%d(i); };" % (group[-1][0] + 1, gi))
    lines.append("    return Vec::new();")
    lines.append("}")
    lines.append("")
    lines.append("fn ts_lines_count() -> i64 { return %d; }" % len(LINES_PROBES))
    lines.append("fn ts_lines_texts_of(i: i64) -> Vec<Str> {")
    for idx, texts in enumerate(LINES_PROBES):
        lines.append("    if i == %d {" % idx)
        lines.append("        let v: Vec<Str> = Vec::new();")
        for t in texts:
            lines.append("        v.push(%s);" % sla_str(t))
        lines.append("        return v;")
        lines.append("    };")
    lines.append("    return Vec::new();")
    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def gen_ml():
    lines = []
    lines.append("(* Generated by gen_tui_slot_cases.py -- do not edit. *)")
    lines.append("")
    lines.append("let cases :")
    lines.append("    (string list * (string * string * string) list * string list) list =")
    lines.append("  [")
    for spec, claims in CASES:
        if isinstance(spec, tuple):
            paths_expr = "Tui_slot.mounted_paths ~home:%s ~sidebar:%s" % (
                "true" if spec[1] else "false",
                "true" if spec[2] else "false")
        else:
            paths_expr = "[ %s ]" % "; ".join(ml_str(p) for p in spec)
        claims_expr = "[ %s ]" % "; ".join(
            "(%s, %s, %s)" % (ml_str(pl), ml_str(pa), ml_str(tx))
            for (pl, pa, tx) in claims)
        probes_expr = "[ %s ]" % "; ".join(
            ml_str(p) for p in probe_paths(spec))
        lines.append("    (%s, %s, %s);" % (paths_expr, claims_expr, probes_expr))
    lines.append("  ]")
    lines.append("")
    lines.append("let valid_probes : string list = [ %s ]"
                 % "; ".join(ml_str(p) for p in VALID_PROBES))
    lines.append("let contains_probes : (string * string) list = [ %s ]"
                 % "; ".join("(%s, %s)" % (ml_str(a), ml_str(p))
                             for (a, p) in CONTAINS_PROBES))
    lines.append("let depth_probes : string list = [ %s ]"
                 % "; ".join(ml_str(p) for p in DEPTH_PROBES))
    lines.append("let ancestor_probes : (string * string list) list =")
    lines.append("  [ %s ]" % "; ".join(
        "(%s, [ %s ])" % (ml_str(p), "; ".join(ml_str(x) for x in ps))
        for (p, ps) in ANCESTOR_PROBES))
    lines.append("let lines_probes : string list list =")
    lines.append("  [ %s ]" % "; ".join(
        "[ %s ]" % "; ".join(ml_str(t) for t in texts)
        for texts in LINES_PROBES))
    lines.append("")
    return "\n".join(lines)


def main():
    with open(os.path.join(HERE, "tui_slot_cases.sla"), "w") as f:
        f.write(gen_sla())
    with open(os.path.join(HERE, "tui_slot_cases.ml"), "w") as f:
        f.write(gen_ml())
    print("generated tui_slot_cases.sla / tui_slot_cases.ml (%d cases)"
          % len(CASES))


if __name__ == "__main__":
    main()
