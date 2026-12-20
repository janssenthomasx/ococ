#!/usr/bin/env bash
# Differential run: OCaml originals (lib/reference.ml +
# lib/repository.ml + lib/json.ml with the real
# Plugin_transform.State extracted verbatim; see
# tests/oracle/) vs SLA port
# (sla/crates/reference/src/reference.sla). Exit 0 iff
# canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
# json.ml references Thread.yield, so the oracle links
# unix.cma + threads.cma.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp sla/crates/reference/tests/oracle/*.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/repository.ml" "$WORK/plugin_transform.ml" "$WORK/reference.ml" "$WORK/main.ml"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/reference_ocaml.txt" 2> "$EVIDENCE/reference_exn_evidence.txt"

# Sectioned harness runs (parse / misc / service) so a VM
# restart loses at most one section; outputs concatenate in
# oracle order.
: > "$EVIDENCE/reference_sla_raw.txt"
: > "$EVIDENCE/reference_sla_stderr.txt"
for sec in parse misc svc_a svc_b; do
  if [ -s "$EVIDENCE/reference_sla_raw_${sec}.txt" ] && grep -q "main exit 0" "$EVIDENCE/reference_sla_raw_${sec}.txt"; then
    echo "section $sec cached" >> "$EVIDENCE/reference_sections.log"
    cat "$EVIDENCE/reference_sla_raw_${sec}.txt" >> "$EVIDENCE/reference_sla_raw.txt"
    continue
  fi
  "$SLA_TEST_SLA" --run-file "sla/crates/reference/tests/reference_harness_${sec}.sla" > "$EVIDENCE/reference_sla_raw_${sec}.txt" 2>> "$EVIDENCE/reference_sla_stderr.txt"
  cat "$EVIDENCE/reference_sla_raw_${sec}.txt" >> "$EVIDENCE/reference_sla_raw.txt"
  echo "section $sec done" >> "$EVIDENCE/reference_sections.log"
done
python3 - "$EVIDENCE/reference_sla_raw.txt" "$EVIDENCE/reference_sla.txt" <<'PY'
import sys
raw = open(sys.argv[1], "rb").read().decode("utf-8", "surrogateescape")
# Sectioned runs: decode each "main exit 0\nstdout: ..." chunk.
parts = raw.split("main exit 0\nstdout: ")
bodies = []
for part in parts[1:]:
    body = part
    # strip trailing runner framing after the section body
    if body.endswith("\n"):
        body = body[:-1]
    bodies.append(body)
if not bodies:
    sys.exit("no stdout marker in runner output")
body = "".join(bodies)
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

if diff -u "$EVIDENCE/reference_ocaml.txt" "$EVIDENCE/reference_sla.txt" > "$EVIDENCE/reference_diff.txt"; then
  echo "reference differential: PASS ($(wc -l < "$EVIDENCE/reference_ocaml.txt") canonical lines, 0 diff)"
else
  echo "reference differential: FAIL"
  cat "$EVIDENCE/reference_diff.txt"
  exit 1
fi
