#!/usr/bin/env bash
# Differential run: OCaml lib/tui_slash.ml vs SLA port.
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

cp sla/crates/tui_slash/tests/tui_input_face.ml "$WORK/tui_input.ml"
cp lib/tui_slash.ml "$WORK/tui_slash.ml"
cp sla/crates/tui_slash/tests/tui_slash_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/tui_input.ml" "$WORK/tui_slash.ml" "$WORK/tui_slash_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_slash_ocaml.txt"

for part in 1 2 3 4; do
  "$SLA_TEST_SLA" --run-file "sla/crates/tui_slash/tests/tui_slash_harness${part}.sla" > "$EVIDENCE/tui_slash_sla_raw${part}.txt" 2>> "$EVIDENCE/tui_slash_sla_stderr.txt"
done
cat "$EVIDENCE/tui_slash_sla_raw1.txt" "$EVIDENCE/tui_slash_sla_raw2.txt" "$EVIDENCE/tui_slash_sla_raw3.txt" "$EVIDENCE/tui_slash_sla_raw4.txt" > "$EVIDENCE/tui_slash_sla_raw.txt"
python3 - "$EVIDENCE/tui_slash_sla_raw1.txt" "$EVIDENCE/tui_slash_sla_raw2.txt" "$EVIDENCE/tui_slash_sla_raw3.txt" "$EVIDENCE/tui_slash_sla_raw4.txt" "$EVIDENCE/tui_slash_sla.txt" <<'PY'
import sys
marker = "stdout: "
bodies = []
for path in sys.argv[1:5]:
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
open(sys.argv[5], "w", encoding="utf-8", newline="").write("".join(out))
PY

if diff -u "$EVIDENCE/tui_slash_ocaml.txt" "$EVIDENCE/tui_slash_sla.txt" > "$EVIDENCE/tui_slash_diff.txt"; then
  echo "tui_slash differential: PASS ($(wc -l < "$EVIDENCE/tui_slash_ocaml.txt") canonical lines, 0 diff)"
else
  echo "tui_slash differential: FAIL"
  cat "$EVIDENCE/tui_slash_diff.txt"
  exit 1
fi
