#!/usr/bin/env bash
<<<<<<< HEAD
<<<<<<< HEAD
# Differential run: OCaml original (lib/json.ml Json.t/find/as_string)
# vs SLA port (sla/crates/json/src/json.sla). Exit 0 iff canonical
# outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
# json.ml references Thread.yield, so the oracle links
# unix.cma + threads.cma.
=======
=======
>>>>>>> 937cd96 (sla: port Json find/as_* face (json.ml) with differential harness; GAPS G10-G11)
# Differential run: OCaml original (lib/json.ml) vs SLA port
# (sla/crates/json/src/json.sla). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
<<<<<<< HEAD
>>>>>>> f3f18a6 (sla: port Json value type + find/accessors stub (batch B))
=======
>>>>>>> 937cd96 (sla: port Json find/as_* face (json.ml) with differential harness; GAPS G10-G11)
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml sla/crates/json/tests/json_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/json_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/json_ocaml.txt" 2> "$EVIDENCE/json_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/json/tests/json_harness.sla > "$EVIDENCE/json_sla_raw.txt" 2> "$EVIDENCE/json_sla_stderr.txt"
python3 - "$EVIDENCE/json_sla_raw.txt" "$EVIDENCE/json_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/json_ocaml.txt" "$EVIDENCE/json_sla.txt" > "$EVIDENCE/json_diff.txt"; then
  echo "json differential: PASS ($(wc -l < "$EVIDENCE/json_ocaml.txt") canonical lines, 0 diff)"
else
  echo "json differential: FAIL"
  cat "$EVIDENCE/json_diff.txt"
  exit 1
fi
