#!/usr/bin/env bash
# Differential run: OCaml lib/ai_media_outcomes.ml vs SLA port.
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

cp lib/json.ml lib/stream.ml lib/ai_media_outcomes.ml sla/crates/ai_media_outcomes/tests/message_stub.ml sla/crates/ai_media_outcomes/tests/ai_media_outcomes_oracle.ml "$WORK/"
mv "$WORK/message_stub.ml" "$WORK/message.ml"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/message.ml" "$WORK/json.ml" "$WORK/stream.ml" "$WORK/ai_media_outcomes.ml" "$WORK/ai_media_outcomes_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ai_media_outcomes_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/ai_media_outcomes/tests/ai_media_outcomes_harness.sla > "$EVIDENCE/ai_media_outcomes_sla_raw.txt" 2> "$EVIDENCE/ai_media_outcomes_sla_stderr.txt"
python3 - "$EVIDENCE/ai_media_outcomes_sla_raw.txt" "$EVIDENCE/ai_media_outcomes_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/ai_media_outcomes_ocaml.txt" "$EVIDENCE/ai_media_outcomes_sla.txt" > "$EVIDENCE/ai_media_outcomes_diff.txt"; then
  echo "ai_media_outcomes differential: PASS ($(wc -l < "$EVIDENCE/ai_media_outcomes_ocaml.txt") canonical lines, 0 diff)"
else
  echo "ai_media_outcomes differential: FAIL"
  cat "$EVIDENCE/ai_media_outcomes_diff.txt"
  exit 1
fi
