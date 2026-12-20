#!/usr/bin/env bash
# Differential run for the tool_wire crate: OCaml
# Tool_wire.overrides (verbatim lib/tool_wire.ml over the
# Message json type stub) vs the SLA port. Exit 0 iff the
# SLA section for the oracle's current year is identical to
# the oracle output, the committed data file matches the
# generator output, and the other probed year sections
# differ only in the year digits.
# Env: OCAMLC, SLA_TEST_SLA, EVIDENCE (see model_ref runner).
# --regen rewrites src/tool_wire_data.sla from the generator
# (tests/gen_tool_wire.py, a mechanical parse of
# lib/tool_wire.ml).
set -euo pipefail
cd "$(dirname "$0")/../../../.."
# Native compiler: bytecode executables need /usr/bin/ocamlrun,
# which a VM replacement can wipe; ocamlopt.opt binaries are
# self-contained.
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlopt.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

{
  echo "(* json type extracted verbatim from lib/message.ml lines 64-71 *)"
  sed -n '64,71p' lib/message.ml
} > "$WORK/message.ml"
grep -q "type json =" "$WORK/message.ml"
cp lib/tool_wire.ml "$WORK/"
cp sla/crates/tool_wire/tests/tool_wire_oracle.ml "$WORK/"

cp sla/crates/tool_wire/src/tool_wire_data.sla "$WORK/tool_wire_data_before.sla"
python3 sla/crates/tool_wire/tests/gen_tool_wire.py > "$EVIDENCE/tool_wire_gen.log"
if [ "${1:-}" = "--regen" ]; then
  echo "tool_wire: regenerated src/tool_wire_data.sla"
fi
if ! diff -u "$WORK/tool_wire_data_before.sla" sla/crates/tool_wire/src/tool_wire_data.sla > "$EVIDENCE/tool_wire_gen_diff.txt"; then
  echo "tool_wire differential: FAIL (committed data file != generator output)"
  cat "$EVIDENCE/tool_wire_gen_diff.txt"
  exit 1
fi

"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cmxa "$WORK/message.ml" "$WORK/tool_wire.ml" "$WORK/tool_wire_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/tool_wire_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/tool_wire/tests/tool_wire_harness.sla > "$EVIDENCE/tool_wire_sla_raw.txt" 2> "$EVIDENCE/tool_wire_sla_stderr.txt"
python3 - "$EVIDENCE/tool_wire_sla_raw.txt" "$EVIDENCE/tool_wire_sla.txt" <<'PY'
import sys
raw = open(sys.argv[1], "rb").read().decode("utf-8", "surrogateescape")
marker = "stdout: "
pos = raw.find(marker)
if pos < 0:
    sys.exit("no stdout marker in runner output")
body = raw[pos + len(marker):]
if body.endswith("\n"):
    body = body[:-1]
out = []
i = 0
while i < len(body):
    c = body[i]
    if c == "\\" and i + 1 < len(body):
        n = body[i + 1]
        if n == "n":
            out.append("\n"); i += 2; continue
        if n == "t":
            out.append("\t"); i += 2; continue
        if n == "\\":
            out.append("\\"); i += 2; continue
        if n == '"':
            out.append('"'); i += 2; continue
        if n == "r":
            out.append("\r"); i += 2; continue
    out.append(c); i += 1
open(sys.argv[2], "w", encoding="utf-8", newline="").write("".join(out))
PY

python3 - "$EVIDENCE/tool_wire_ocaml.txt" "$EVIDENCE/tool_wire_sla.txt" "$EVIDENCE/tool_wire_diff.txt" <<'PY'
import re, sys
oracle = open(sys.argv[1], encoding="utf-8").read().splitlines()
sla = open(sys.argv[2], encoding="utf-8").read().splitlines()
year = int(oracle[0].split()[1])
sections = {}
cur = None
for line in sla:
    if line.startswith("YEAR "):
        cur = int(line.split()[1])
        sections[cur] = [line]
    elif cur is not None:
        sections[cur].append(line)
fail = []
if year not in sections:
    fail.append(f"no SLA section for oracle year {year}")
else:
    sec = sections[year]
    if sec != oracle:
        for i, (a, b) in enumerate(zip(oracle, sec)):
            if a != b:
                fail.append(f"line {i}: oracle={a[:200]} sla={b[:200]}")
        if len(sec) != len(oracle):
            fail.append(f"line count oracle={len(oracle)} sla={len(sec)}")
    # Other years: identical after normalizing the year digits
    # in the websearch description ("is <year>.").
    def norm(lines, y):
        return [l.replace(f"is {y}.", "is YEAR.") for l in lines[1:]]
    base = norm(sec, year)
    for y, s in sections.items():
        if norm(s, y) != base:
            fail.append(f"year section {y} differs beyond year digits")
open(sys.argv[3], "w", encoding="utf-8").write("\n".join(fail) + ("\n" if fail else ""))
if fail:
    print("tool_wire differential: FAIL")
    print("\n".join(fail))
    sys.exit(1)
print(f"tool_wire differential: PASS ({len(oracle) - 1} tools, oracle year {year}, 0 diff)")
PY
