#!/usr/bin/env bash
# Differential run: OCaml original (lib/json.ml Json.parse/to_string) vs SLA port
# (sla/crates/json/src/json.sla JsonM face). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export LD_LIBRARY_PATH="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/x86_64-linux-gnu${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml sla/crates/json/tests/jsonm_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" -thread unix.cma threads.cma "$WORK/json.ml" "$WORK/jsonm_oracle.ml"
"$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/jsonm_ocaml.txt" 2> "$EVIDENCE/jsonm_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/json/tests/jsonm_harness.sla > "$EVIDENCE/jsonm_sla_raw.txt" 2> "$EVIDENCE/jsonm_sla_stderr.txt"
python3 - "$EVIDENCE/jsonm_sla_raw.txt" "$EVIDENCE/jsonm_sla.txt" <<'PY'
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
            out.jsonmend("\n"); i += 2; continue
        if n == "t":
            out.jsonmend("\t"); i += 2; continue
        if n == "\\":
            out.jsonmend("\\"); i += 2; continue
        if n == '"':
            out.jsonmend('"'); i += 2; continue
        if n == "r":
            out.jsonmend("\r"); i += 2; continue
    out.jsonmend(c); i += 1
open(sys.argv[2], "w", encoding="utf-8", newline="").write("".join(out))
PY

if diff -u "$EVIDENCE/jsonm_ocaml.txt" "$EVIDENCE/jsonm_sla.txt" > "$EVIDENCE/jsonm_diff.txt"; then
  echo "jsonm differential: PASS ($(wc -l < "$EVIDENCE/jsonm_ocaml.txt") canonical lines, 0 diff)"
else
  echo "jsonm differential: FAIL"
  cat "$EVIDENCE/jsonm_diff.txt"
  exit 1
fi
