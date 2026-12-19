#!/usr/bin/env bash
# Differential run: OCaml original (lib/repository_cache.ml) vs SLA port
# (sla/crates/repository_cache/src/repository_cache.sla). Exit 0 iff canonical outputs are identical.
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

cp lib/repository_cache.ml lib/repository.ml lib/json.ml sla/crates/repository_cache/tests/repository_cache_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/repository.ml" "$WORK/repository_cache.ml" "$WORK/repository_cache_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/repository_cache_ocaml.txt" 2> "$EVIDENCE/repository_cache_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/repository_cache/tests/repository_cache_harness.sla > "$EVIDENCE/repository_cache_sla_raw.txt" 2> "$EVIDENCE/repository_cache_sla_stderr.txt"
python3 - "$EVIDENCE/repository_cache_sla_raw.txt" "$EVIDENCE/repository_cache_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/repository_cache_ocaml.txt" "$EVIDENCE/repository_cache_sla.txt" > "$EVIDENCE/repository_cache_diff.txt"; then
  echo "repository_cache differential: PASS ($(wc -l < "$EVIDENCE/repository_cache_ocaml.txt") canonical lines, 0 diff)"
else
  echo "repository_cache differential: FAIL"
  cat "$EVIDENCE/repository_cache_diff.txt"
  exit 1
fi
