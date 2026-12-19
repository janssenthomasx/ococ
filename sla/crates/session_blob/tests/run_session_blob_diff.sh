#!/usr/bin/env bash
# Differential run: OCaml lib/session_blob.ml vs SLA port.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-n}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp sla/crates/session_blob/tests/message_stub.ml "$WORK/message.ml"
cp sla/crates/session_blob/tests/provider_bedrock_face.ml "$WORK/provider_bedrock.ml"
cp sla/crates/session_blob/tests/mime_face.ml "$WORK/mime.ml"
cp sla/crates/session_blob/tests/session_blob_face.ml "$WORK/session_blob.ml"
cp sla/crates/session_blob/tests/session_blob_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/message.ml" "$WORK/provider_bedrock.ml" "$WORK/mime.ml" "$WORK/session_blob.ml" "$WORK/session_blob_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/session_blob_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/session_blob/tests/session_blob_harness.sla > "$EVIDENCE/session_blob_sla_raw.txt" 2> "$EVIDENCE/session_blob_sla_stderr.txt"
python3 - "$EVIDENCE/session_blob_sla_raw.txt" "$EVIDENCE/session_blob_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/session_blob_ocaml.txt" "$EVIDENCE/session_blob_sla.txt" > "$EVIDENCE/session_blob_diff.txt"; then
  echo "session_blob differential: PASS ($(wc -l < "$EVIDENCE/session_blob_ocaml.txt") canonical lines, 0 diff)"
else
  echo "session_blob differential: FAIL"
  cat "$EVIDENCE/session_blob_diff.txt"
  exit 1
fi
