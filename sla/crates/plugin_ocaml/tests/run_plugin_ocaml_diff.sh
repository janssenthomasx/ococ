#!/usr/bin/env bash
# Differential run: OCaml original (lib/plugin_ocaml.ml) vs SLA
# port. The oracle's temp dir path is normalized to __DIR__ on
# both sides. Exit 0 iff canonical outputs are identical.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-g}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/plugin_ocaml.ml sla/crates/plugin_ocaml/tests/plugin_ocaml_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/plugin_ocaml.ml" "$WORK/plugin_ocaml_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/plugin_ocaml_ocaml_raw.txt"
DIRPATH="$(grep '^resolve-server ' "$EVIDENCE/plugin_ocaml_ocaml_raw.txt" | sed 's|^resolve-server ||; s|/server$||')"
sed "s|$DIRPATH|__DIR__|g" "$EVIDENCE/plugin_ocaml_ocaml_raw.txt" > "$EVIDENCE/plugin_ocaml_ocaml.txt"

# SLA side probes the same real directory the oracle created.
sed "s|__DIR__|$DIRPATH|" sla/crates/plugin_ocaml/tests/plugin_ocaml_harness.sla > "$WORK/harness.sla"
sed -i 's|@import "../src/plugin_ocaml.sla"|@import "'"$PWD"'/sla/crates/plugin_ocaml/src/plugin_ocaml.sla"|' "$WORK/harness.sla"
"$SLA_TEST_SLA" --run-file "$WORK/harness.sla" > "$EVIDENCE/plugin_ocaml_sla_raw.txt" 2> "$EVIDENCE/plugin_ocaml_sla_stderr.txt"
python3 - "$EVIDENCE/plugin_ocaml_sla_raw.txt" "$EVIDENCE/plugin_ocaml_sla.txt" <<'PY'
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
sed -i "s|$DIRPATH|__DIR__|g" "$EVIDENCE/plugin_ocaml_sla.txt"

if diff -u "$EVIDENCE/plugin_ocaml_ocaml.txt" "$EVIDENCE/plugin_ocaml_sla.txt" > "$EVIDENCE/plugin_ocaml_diff.txt"; then
  echo "plugin_ocaml differential: PASS ($(wc -l < "$EVIDENCE/plugin_ocaml_ocaml.txt") canonical lines, 0 diff)"
else
  echo "plugin_ocaml differential: FAIL"
  cat "$EVIDENCE/plugin_ocaml_diff.txt"
  exit 1
fi
