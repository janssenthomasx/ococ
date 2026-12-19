#!/usr/bin/env bash
# Differential run: OCaml lib/drive_manifest.ml vs SLA port.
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

cp lib/json.ml lib/drive_manifest.ml sla/crates/drive_manifest/tests/drive_manifest_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/drive_manifest.ml" "$WORK/drive_manifest_oracle.ml"
mkdir -p "$WORK/fix"
FIXDIR="$WORK/fix" "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/drive_manifest_ocaml_raw.txt"
python3 - "$WORK/fix" "$EVIDENCE/drive_manifest_ocaml_raw.txt" "$EVIDENCE/drive_manifest_ocaml.txt" <<'PYEOF'
import sys
fix = sys.argv[1]
data = open(sys.argv[2], encoding="utf-8").read().replace(fix, "$FIX")
open(sys.argv[3], "w", encoding="utf-8", newline="").write(data)
PYEOF

export FIXDIR="$WORK/fix"
"$SLA_TEST_SLA" --run-file sla/crates/drive_manifest/tests/drive_manifest_harness.sla > "$EVIDENCE/drive_manifest_sla_raw.txt" 2> "$EVIDENCE/drive_manifest_sla_stderr.txt"
python3 - "$EVIDENCE/drive_manifest_sla_raw.txt" "$EVIDENCE/drive_manifest_sla.txt" <<'PY'
import os, sys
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
open(sys.argv[2], "w", encoding="utf-8", newline="").write("".join(out).replace(os.environ["FIXDIR"], "$FIX"))
PY

if diff -u "$EVIDENCE/drive_manifest_ocaml.txt" "$EVIDENCE/drive_manifest_sla.txt" > "$EVIDENCE/drive_manifest_diff.txt"; then
  echo "drive_manifest differential: PASS ($(wc -l < "$EVIDENCE/drive_manifest_ocaml.txt") canonical lines, 0 diff)"
else
  echo "drive_manifest differential: FAIL"
  cat "$EVIDENCE/drive_manifest_diff.txt"
  exit 1
fi
