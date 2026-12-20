#!/usr/bin/env bash
# Differential run: OCaml lib/drive_ui.ml vs SLA port.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-o}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml "$WORK/json.ml"
cp lib/project_id.ml "$WORK/project_id.ml"
cp lib/websocket.ml "$WORK/websocket.ml"
cp lib/drive_ui.ml "$WORK/drive_ui.ml"
cp sla/crates/drive_ui/tests/drive_ui_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/project_id.ml" "$WORK/websocket.ml" "$WORK/drive_ui.ml" "$WORK/drive_ui_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/drive_ui_ocaml.txt"

for part in 1 2 3 4 5; do
  "$SLA_TEST_SLA" --run-file "sla/crates/drive_ui/tests/drive_ui_harness${part}.sla" > "$EVIDENCE/drive_ui_sla_raw${part}.txt" 2>> "$EVIDENCE/drive_ui_sla_stderr.txt"
done
cat "$EVIDENCE/drive_ui_sla_raw1.txt" "$EVIDENCE/drive_ui_sla_raw2.txt" "$EVIDENCE/drive_ui_sla_raw3.txt" "$EVIDENCE/drive_ui_sla_raw4.txt" "$EVIDENCE/drive_ui_sla_raw5.txt" > "$EVIDENCE/drive_ui_sla_raw.txt"
python3 - "$EVIDENCE/drive_ui_sla_raw1.txt" "$EVIDENCE/drive_ui_sla_raw2.txt" "$EVIDENCE/drive_ui_sla_raw3.txt" "$EVIDENCE/drive_ui_sla_raw4.txt" "$EVIDENCE/drive_ui_sla_raw5.txt" "$EVIDENCE/drive_ui_sla.txt" <<'PY'
import sys
marker = "stdout: "
bodies = []
for path in sys.argv[1:6]:
    raw = open(path, "rb").read().decode("utf-8", "surrogateescape")
    pos = raw.find(marker)
    if pos < 0:
        sys.exit("no stdout marker in runner output")
    body = raw[pos + len(marker):]
    if body.endswith("\n"):
        body = body[:-1]
    bodies.append(body)
body = "".join(bodies)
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
open(sys.argv[6], "w", encoding="utf-8", newline="").write("".join(out))
PY

if diff -u "$EVIDENCE/drive_ui_ocaml.txt" "$EVIDENCE/drive_ui_sla.txt" > "$EVIDENCE/drive_ui_diff.txt"; then
  echo "drive_ui differential: PASS ($(wc -l < "$EVIDENCE/drive_ui_ocaml.txt") canonical lines, 0 diff)"
else
  echo "drive_ui differential: FAIL"
  cat "$EVIDENCE/drive_ui_diff.txt"
  exit 1
fi
