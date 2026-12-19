#!/usr/bin/env bash
# Differential run: OCaml original (lib/managed_policy.ml) vs SLA port
# (sla/crates/managed_policy/src/managed_policy.sla). Exit 0 iff canonical outputs are identical.
# Oracle deps: lib/json.ml original; permission.ml/config.ml/
# config_load.ml/credential.ml are the mechanical extracts in
# this tests dir (see their headers).
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/managed_policy.ml lib/json.ml sla/crates/managed_policy/tests/managed_policy_oracle.ml sla/crates/managed_policy/tests/permission.ml sla/crates/managed_policy/tests/config.ml sla/crates/managed_policy/tests/config_load.ml sla/crates/managed_policy/tests/credential.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/permission.ml" "$WORK/config.ml" "$WORK/config_load.ml" "$WORK/credential.ml" "$WORK/managed_policy.ml" "$WORK/managed_policy_oracle.ml"
"$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/managed_policy_ocaml.txt" 2> "$EVIDENCE/managed_policy_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/managed_policy/tests/managed_policy_harness.sla > "$EVIDENCE/managed_policy_sla_raw.txt" 2> "$EVIDENCE/managed_policy_sla_stderr.txt"
python3 - "$EVIDENCE/managed_policy_sla_raw.txt" "$EVIDENCE/managed_policy_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/managed_policy_ocaml.txt" "$EVIDENCE/managed_policy_sla.txt" > "$EVIDENCE/managed_policy_diff.txt"; then
  echo "managed_policy differential: PASS ($(wc -l < "$EVIDENCE/managed_policy_ocaml.txt") canonical lines, 0 diff)"
else
  echo "managed_policy differential: FAIL"
  cat "$EVIDENCE/managed_policy_diff.txt"
  exit 1
fi
