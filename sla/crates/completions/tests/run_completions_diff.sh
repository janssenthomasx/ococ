#!/usr/bin/env bash
# Differential run: OCaml original (lib/completions.ml) vs SLA port
# (sla/crates/completions/src/completions.sla). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/completions.ml sla/crates/completions/tests/completions_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/completions.ml" "$WORK/completions_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/completions_ocaml.txt" 2> "$EVIDENCE/completions_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/completions/tests/completions_harness.sla > "$EVIDENCE/completions_sla_raw.txt" 2> "$EVIDENCE/completions_sla_stderr.txt"
python3 - "$EVIDENCE/completions_sla_raw.txt" "$EVIDENCE/completions_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/completions_ocaml.txt" "$EVIDENCE/completions_sla.txt" > "$EVIDENCE/completions_diff.txt"; then
  echo "completions differential: PASS ($(wc -l < "$EVIDENCE/completions_ocaml.txt") canonical lines, 0 diff)"
else
  echo "completions differential: FAIL"
  cat "$EVIDENCE/completions_diff.txt"
  exit 1
fi
