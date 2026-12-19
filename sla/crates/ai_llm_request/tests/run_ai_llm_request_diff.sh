#!/usr/bin/env bash
# Differential run: OCaml original (lib/ai_llm_request.ml) vs SLA port
# (sla/crates/ai_llm_request/src/ai_llm_request.sla). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/ai_llm_request.ml lib/json.ml sla/crates/ai_llm_request/tests/ai_llm_request_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/ai_llm_request.ml" "$WORK/ai_llm_request_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ai_llm_request_ocaml.txt" 2> "$EVIDENCE/ai_llm_request_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/ai_llm_request/tests/ai_llm_request_harness.sla > "$EVIDENCE/ai_llm_request_sla_raw.txt" 2> "$EVIDENCE/ai_llm_request_sla_stderr.txt"
python3 - "$EVIDENCE/ai_llm_request_sla_raw.txt" "$EVIDENCE/ai_llm_request_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/ai_llm_request_ocaml.txt" "$EVIDENCE/ai_llm_request_sla.txt" > "$EVIDENCE/ai_llm_request_diff.txt"; then
  echo "ai_llm_request differential: PASS ($(wc -l < "$EVIDENCE/ai_llm_request_ocaml.txt") canonical lines, 0 diff)"
else
  echo "ai_llm_request differential: FAIL"
  cat "$EVIDENCE/ai_llm_request_diff.txt"
  exit 1
fi
