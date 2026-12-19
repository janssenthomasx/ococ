#!/usr/bin/env bash
# Differential run: OCaml original (lib/provider_gateway.ml over
# lib/json.ml + verbatim dependency faces) vs SLA port.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml lib/provider_gateway.ml "$WORK/"
cp sla/crates/provider_gateway/tests/provider_plugins_face.ml "$WORK/provider_plugins.ml"
cp sla/crates/provider_gateway/tests/provider_bedrock_face.ml "$WORK/provider_bedrock.ml"
cp sla/crates/provider_gateway/tests/shared_cache_face.ml "$WORK/shared_cache.ml"
cp sla/crates/provider_gateway/tests/provider_gateway_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_bedrock.ml" "$WORK/shared_cache.ml" \
  "$WORK/provider_plugins.ml" "$WORK/provider_gateway.ml" \
  "$WORK/provider_gateway_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/provider_gateway_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/provider_gateway/tests/provider_gateway_harness.sla > "$EVIDENCE/provider_gateway_sla_raw.txt" 2> "$EVIDENCE/provider_gateway_sla_stderr.txt"
python3 - "$EVIDENCE/provider_gateway_sla_raw.txt" "$EVIDENCE/provider_gateway_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/provider_gateway_ocaml.txt" "$EVIDENCE/provider_gateway_sla.txt" > "$EVIDENCE/provider_gateway_diff.txt"; then
  echo "provider_gateway differential: PASS ($(wc -l < "$EVIDENCE/provider_gateway_ocaml.txt") canonical lines, 0 diff)"
else
  echo "provider_gateway differential: FAIL"
  cat "$EVIDENCE/provider_gateway_diff.txt"
  exit 1
fi
