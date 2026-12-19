#!/usr/bin/env bash
# Differential run: OCaml original (lib/instruction_builtins.ml) vs
# SLA port. Oracle runs with cwd /tmp/gcwd.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-g}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/instruction_builtins.ml sla/crates/instruction_builtins/tests/instruction_builtins_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/instruction_builtins.ml" "$WORK/instruction_builtins_oracle.ml"
TZ=UTC "$WORK/oracle" > "$EVIDENCE/instruction_builtins_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/instruction_builtins/tests/instruction_builtins_harness.sla > "$EVIDENCE/instruction_builtins_sla_raw.txt" 2> "$EVIDENCE/instruction_builtins_sla_stderr.txt"
python3 - "$EVIDENCE/instruction_builtins_sla_raw.txt" "$EVIDENCE/instruction_builtins_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/instruction_builtins_ocaml.txt" "$EVIDENCE/instruction_builtins_sla.txt" > "$EVIDENCE/instruction_builtins_diff.txt"; then
  echo "instruction_builtins differential: PASS ($(wc -l < "$EVIDENCE/instruction_builtins_ocaml.txt") canonical lines, 0 diff)"
else
  echo "instruction_builtins differential: FAIL"
  cat "$EVIDENCE/instruction_builtins_diff.txt"
  exit 1
fi
