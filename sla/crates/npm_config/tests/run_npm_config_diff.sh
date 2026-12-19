#!/usr/bin/env bash
# Differential run: OCaml original (lib/npm_config.ml) vs SLA port
# (sla/crates/npm_config/src/npm_config.sla). Exit 0 iff canonical outputs are identical.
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

cp lib/json.ml lib/npm_config.ml sla/crates/npm_config/tests/npm_config_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/npm_config.ml" "$WORK/npm_config_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/npm_config_ocaml.txt" 2> "$EVIDENCE/npm_config_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/npm_config/tests/npm_config_harness.sla > "$EVIDENCE/npm_config_sla_raw.txt" 2> "$EVIDENCE/npm_config_sla_stderr.txt"
python3 - "$EVIDENCE/npm_config_sla_raw.txt" "$EVIDENCE/npm_config_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/npm_config_ocaml.txt" "$EVIDENCE/npm_config_sla.txt" > "$EVIDENCE/npm_config_diff.txt"; then
  echo "npm_config differential: PASS ($(wc -l < "$EVIDENCE/npm_config_ocaml.txt") canonical lines, 0 diff)"
else
  echo "npm_config differential: FAIL"
  cat "$EVIDENCE/npm_config_diff.txt"
  exit 1
fi
