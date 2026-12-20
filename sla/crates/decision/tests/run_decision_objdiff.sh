#!/usr/bin/env bash
# decision object-mode differential. The oracle compiles the
# real lib/decision.ml with the real lib/json.ml and the
# verbatim Ai_core trim_base_url/apply_query pure entries
# (oracle_src/ai_core.ml; lib/ai_core.ml itself is 3060 lines
# with heavy dependencies and decision.ml uses only those two
# entries) and dumps every public surface over scripted cases.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
<<<<<<< HEAD:sla/crates/decision/tests/run_decision_objdiff.sh
CRATE="$REPO_ROOT/sla/crates/decision"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-u-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
=======
CRATE="$REPO_ROOT/sla/crates/embedding"
EVIDENCE="${EVIDENCE:-$CRATE/tests/evidence}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/OCAMLC/
# OCAMLRUN/SA_STD_PATH), then sibling toolchain trees next to
# this repo, then PATH. No machine-specific absolute defaults.
SIBLING="$(dirname "$REPO_ROOT")"
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="${OCAMLC:-ocamlc}"
OCAMLRUN="${OCAMLRUN:-ocamlrun}"
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
>>>>>>> fd18a4f (embedding: AA fix round, objdiff 392 lines 0 diff):sla/crates/embedding/tests/run_embedding_objdiff.sh
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/json.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/ai_core.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/decision.ml" "$WORK/"
cp "$CRATE/tests/oracle_decision.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma str.cma threads.cma \
  "$WORK/json.ml" "$WORK/ai_core.ml" "$WORK/decision.ml" \
  "$WORK/oracle_decision.ml" > "$EVIDENCE/decision_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/decision_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/decision_ocaml.txt" 2> "$EVIDENCE/decision_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/decision_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/decision_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/decision_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/decision_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/decision_dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature (73097)",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/decision_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/decision_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/decision_sla.txt" 2> "$EVIDENCE/decision_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/decision_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/decision_sla.txt")"

if diff -u "$EVIDENCE/decision_ocaml.txt" "$EVIDENCE/decision_sla.txt" > "$EVIDENCE/decision_diff.txt"; then
  echo "PASS decision object-mode differential: $(wc -l < "$EVIDENCE/decision_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/decision_verdict.txt"
else
  echo "FAIL decision object-mode differential" | tee "$EVIDENCE/decision_verdict.txt"
  head -60 "$EVIDENCE/decision_diff.txt"
  exit 1
fi
step "done"
