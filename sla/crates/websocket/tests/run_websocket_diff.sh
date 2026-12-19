#!/usr/bin/env bash
# Differential run: OCaml lib/websocket.ml vs SLA port.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-j}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/project_id.ml lib/websocket.ml sla/crates/websocket/tests/websocket_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/project_id.ml" "$WORK/websocket.ml" "$WORK/websocket_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/websocket_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/websocket/tests/websocket_harness.sla > "$EVIDENCE/websocket_sla_raw.txt" 2> "$EVIDENCE/websocket_sla_stderr.txt"
python3 - "$EVIDENCE/websocket_sla_raw.txt" "$EVIDENCE/websocket_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/websocket_ocaml.txt" "$EVIDENCE/websocket_sla.txt" > "$EVIDENCE/websocket_diff.txt"; then
  echo "websocket differential: PASS ($(wc -l < "$EVIDENCE/websocket_ocaml.txt") canonical lines, 0 diff)"
else
  echo "websocket differential: FAIL"
  cat "$EVIDENCE/websocket_diff.txt"
  exit 1
fi
