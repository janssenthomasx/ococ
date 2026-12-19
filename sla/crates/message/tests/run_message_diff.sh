#!/usr/bin/env bash
# Differential run for the message crate: OCaml Message.json
# (type extracted verbatim from lib/message.ml lines 64-71) vs
# SLA Json. Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, SLA_TEST_SLA, EVIDENCE (see model_ref runner).
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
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
grep -q "Object of (string \* json) list" "$WORK/message.ml"
cp sla/crates/message/tests/message_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/message.ml" "$WORK/message_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/message_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/message/tests/message_harness.sla > "$EVIDENCE/message_sla_raw.txt" 2> "$EVIDENCE/message_sla_stderr.txt"
python3 - "$EVIDENCE/message_sla_raw.txt" "$EVIDENCE/message_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/message_ocaml.txt" "$EVIDENCE/message_sla.txt" > "$EVIDENCE/message_diff.txt"; then
  echo "message differential: PASS ($(wc -l < "$EVIDENCE/message_ocaml.txt") canonical lines, 0 diff)"
else
  echo "message differential: FAIL"
  cat "$EVIDENCE/message_diff.txt"
  exit 1
fi
