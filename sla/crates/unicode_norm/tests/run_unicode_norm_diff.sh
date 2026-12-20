#!/usr/bin/env bash
# Differential run: OCaml original (lib/unicode_norm.ml) vs SLA port
# (sla/crates/unicode_norm/src/unicode_norm.sla). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
# The SLA side runs as five section programs (cc, cd, d1a, d1b,
# sq1, sq2r0-4, wc, wd, ws) whose canonical outputs concatenate in oracle order; a
# single program exceeded runner time limits under CPU sharing.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/unicode_norm.ml sla/crates/unicode_norm/tests/unicode_norm_cases.ml sla/crates/unicode_norm/tests/unicode_norm_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/unicode_norm.ml" "$WORK/unicode_norm_cases.ml" "$WORK/unicode_norm_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/unicode_norm_ocaml.txt" 2> "$EVIDENCE/unicode_norm_exn_evidence.txt"

: > "$EVIDENCE/unicode_norm_sla.txt"
: > "$EVIDENCE/unicode_norm_sla_stderr.txt"
for sec in cc cd d1a d1b sq1 sq2r0 sq2r1 sq2r2 sq2r3 sq2r4 wc wd ws; do
  "$SLA_TEST_SLA" --run-file "sla/crates/unicode_norm/tests/unicode_norm_harness_${sec}.sla" > "$EVIDENCE/unicode_norm_sla_raw_${sec}.txt" 2>> "$EVIDENCE/unicode_norm_sla_stderr.txt"
  python3 - "$EVIDENCE/unicode_norm_sla_raw_${sec}.txt" >> "$EVIDENCE/unicode_norm_sla.txt" <<'PY'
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
sys.stdout.write("".join(out))
PY
done

if diff -u "$EVIDENCE/unicode_norm_ocaml.txt" "$EVIDENCE/unicode_norm_sla.txt" > "$EVIDENCE/unicode_norm_diff.txt"; then
  echo "unicode_norm differential: PASS ($(wc -l < "$EVIDENCE/unicode_norm_ocaml.txt") canonical lines, 0 diff)"
else
  echo "unicode_norm differential: FAIL"
  cat "$EVIDENCE/unicode_norm_diff.txt"
  exit 1
fi
