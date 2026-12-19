#!/usr/bin/env bash
# Differential run: OCaml Flag_service (+ extracted
# Server_seed.resolve_flags) vs SLA flag_service.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-i}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml sla/crates/flag_service/tests/flag_service_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/flag_service_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/flag_service_ocaml.txt"

: > "$EVIDENCE/flag_service_sla.txt"
for part in p1 p2 p3 p4 p5; do
"$SLA_TEST_SLA" --run-file sla/crates/flag_service/tests/flag_service_harness_${part}.sla > "$EVIDENCE/flag_service_sla_raw_${part}.txt" 2> "$EVIDENCE/flag_service_sla_stderr_${part}.txt"
python3 - "$EVIDENCE/flag_service_sla_raw_${part}.txt" "$EVIDENCE/flag_service_sla_${part}.txt" <<'PY'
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
cat "$EVIDENCE/flag_service_sla_${part}.txt" >> "$EVIDENCE/flag_service_sla.txt"
done

if diff -u "$EVIDENCE/flag_service_ocaml.txt" "$EVIDENCE/flag_service_sla.txt" > "$EVIDENCE/flag_service_diff.txt"; then
  echo "flag_service differential: PASS ($(wc -l < "$EVIDENCE/flag_service_ocaml.txt") canonical lines, 0 diff)"
else
  echo "flag_service differential: FAIL"
  cat "$EVIDENCE/flag_service_diff.txt"
  exit 1
fi
