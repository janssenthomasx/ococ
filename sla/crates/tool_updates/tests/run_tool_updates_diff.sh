#!/usr/bin/env bash
# Differential run: OCaml original (lib/tool_updates.ml over
# lib/json.ml) vs SLA port. Exit 0 iff outputs are identical.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-g}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml lib/tool_updates.ml sla/crates/tool_updates/tests/tool_updates_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/tool_updates.ml" "$WORK/tool_updates_oracle.ml"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tool_updates_ocaml.txt"

# Harness split in three programs: referee cost is
# superlinear in program size for this crate (G9); outputs
# concatenate in oracle order.
"$SLA_TEST_SLA" --run-file sla/crates/tool_updates/tests/tool_updates_harness_1.sla > "$EVIDENCE/tool_updates_sla_1_raw.txt" 2> "$EVIDENCE/tool_updates_sla_stderr.txt"
# Harness 2 split again (2a/2b): interpreter runtime for the
# fold cases is minutes under shared-CPU contention.
"$SLA_TEST_SLA" --run-file sla/crates/tool_updates/tests/tool_updates_harness_2a.sla > "$EVIDENCE/tool_updates_sla_2a_raw.txt" 2>> "$EVIDENCE/tool_updates_sla_stderr.txt"
"$SLA_TEST_SLA" --run-file sla/crates/tool_updates/tests/tool_updates_harness_2b.sla > "$EVIDENCE/tool_updates_sla_2b_raw.txt" 2>> "$EVIDENCE/tool_updates_sla_stderr.txt"
"$SLA_TEST_SLA" --run-file sla/crates/tool_updates/tests/tool_updates_harness_3.sla > "$EVIDENCE/tool_updates_sla_3_raw.txt" 2>> "$EVIDENCE/tool_updates_sla_stderr.txt"
python3 - "$EVIDENCE/tool_updates_sla_1_raw.txt" "$EVIDENCE/tool_updates_sla_2a_raw.txt" "$EVIDENCE/tool_updates_sla_2b_raw.txt" "$EVIDENCE/tool_updates_sla_3_raw.txt" "$EVIDENCE/tool_updates_sla.txt" <<'PY'
import sys

def extract(path):
    raw = open(path, "rb").read().decode("utf-8", "surrogateescape")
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
    return "".join(out)

open(sys.argv[5], "w", encoding="utf-8", newline="").write(
    extract(sys.argv[1]) + extract(sys.argv[2]) + extract(sys.argv[3]) + extract(sys.argv[4]))
PY

if diff -u "$EVIDENCE/tool_updates_ocaml.txt" "$EVIDENCE/tool_updates_sla.txt" > "$EVIDENCE/tool_updates_diff.txt"; then
  echo "tool_updates differential: PASS ($(wc -l < "$EVIDENCE/tool_updates_ocaml.txt") canonical lines, 0 diff)"
else
  echo "tool_updates differential: FAIL"
  cat "$EVIDENCE/tool_updates_diff.txt"
  exit 1
fi
