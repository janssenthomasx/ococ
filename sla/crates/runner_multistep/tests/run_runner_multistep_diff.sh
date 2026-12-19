#!/usr/bin/env bash
# Differential run: OCaml original (lib/runner_multistep.ml
# with scripted Session_runner/Compaction stubs and the real
# Permission reply logic + Acp.stop_reason; see tests/oracle/)
# vs SLA port
# (sla/crates/runner_multistep/src/runner_multistep.sla). Exit 0 iff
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

cp sla/crates/runner_multistep/tests/oracle/*.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/message.ml" "$WORK/permission.ml" "$WORK/session.ml" "$WORK/session_store.ml" "$WORK/compaction.ml" "$WORK/acp.ml" "$WORK/session_runner.ml" "$WORK/runner_multistep.ml" "$WORK/main.ml"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/runner_multistep_ocaml.txt" 2> "$EVIDENCE/runner_multistep_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/runner_multistep/tests/runner_multistep_harness.sla > "$EVIDENCE/runner_multistep_sla_raw.txt" 2> "$EVIDENCE/runner_multistep_sla_stderr.txt"
python3 - "$EVIDENCE/runner_multistep_sla_raw.txt" "$EVIDENCE/runner_multistep_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/runner_multistep_ocaml.txt" "$EVIDENCE/runner_multistep_sla.txt" > "$EVIDENCE/runner_multistep_diff.txt"; then
  echo "runner_multistep differential: PASS ($(wc -l < "$EVIDENCE/runner_multistep_ocaml.txt") canonical lines, 0 diff)"
else
  echo "runner_multistep differential: FAIL"
  cat "$EVIDENCE/runner_multistep_diff.txt"
  exit 1
fi
