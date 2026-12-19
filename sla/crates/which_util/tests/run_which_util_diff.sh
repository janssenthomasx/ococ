#!/usr/bin/env bash
# Differential run: OCaml stdlib Filename/String vs SLA which_util.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-c}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/which_util.ml sla/crates/which_util/tests/which_util_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/which_util.ml" "$WORK/which_util_oracle.ml"
mkdir -p "$WORK/fix/binA/dircmd" "$WORK/fix/binB"
touch "$WORK/fix/binA/mycmd" "$WORK/fix/binA/plain" "$WORK/fix/binB/mycmd" "$WORK/fix/binB/onlyb"
chmod 755 "$WORK/fix/binA/mycmd" "$WORK/fix/binB/mycmd" "$WORK/fix/binB/onlyb"
chmod 644 "$WORK/fix/binA/plain"
ln -s mycmd "$WORK/fix/binA/linkcmd"
FIXDIR="$WORK/fix" PATH="$WORK/fix/binB" "$WORK/oracle" > "$EVIDENCE/which_util_ocaml.txt"

FIXDIR="$WORK/fix" PATH="$WORK/fix/binB" "$SLA_TEST_SLA" --run-file sla/crates/which_util/tests/which_util_harness.sla > "$EVIDENCE/which_util_sla_raw.txt" 2> "$EVIDENCE/which_util_sla_stderr.txt"
python3 - "$EVIDENCE/which_util_sla_raw.txt" "$EVIDENCE/which_util_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/which_util_ocaml.txt" "$EVIDENCE/which_util_sla.txt" > "$EVIDENCE/which_util_diff.txt"; then
  echo "which_util differential: PASS ($(wc -l < "$EVIDENCE/which_util_ocaml.txt") canonical lines, 0 diff)"
else
  echo "which_util differential: FAIL"
  cat "$EVIDENCE/which_util_diff.txt"
  exit 1
fi
