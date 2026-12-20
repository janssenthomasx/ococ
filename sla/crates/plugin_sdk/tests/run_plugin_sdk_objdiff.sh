#!/usr/bin/env bash
# plugin_sdk whole-mode native differential: TEST_SLA
# --dump-sa -> SA build-asm whole -> as/ld -> native run.
# The oracle runs the real lib/plugin_sdk.ml + lib/json.ml,
# one scenario per process (fresh module-global stash /
# next_reverse_id), feeding scripted NDJSON lines on stdin.
# Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/plugin_sdk"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/plugin_sdk}"
WORK="${WORK:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/plugin_sdk/work}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE" "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/plugin_sdk.ml" "$WORK/"
cp "$CRATE/tests/plugin_sdk_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/plugin_sdk.ml" "$WORK/plugin_sdk_oracle.ml" \
  > "$EVIDENCE/plugin_sdk_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/plugin_sdk_oracle_build.log"; exit 1; }
: > "$EVIDENCE/plugin_sdk_ocaml.txt"
for sc in units S1 S2 S3 S4a S4b S5a S5b S6 S7 S7b S7c S8 S9 T1 T2 T3 T4; do
  timeout 120 "$OCAMLRUN" "$WORK/oracle" "$sc" >> "$EVIDENCE/plugin_sdk_ocaml.txt" \
    2> "$EVIDENCE/plugin_sdk_oracle_${sc}_err.log" \
    || { echo "ORACLE RUN FAILED $sc"; tail -10 "$EVIDENCE/plugin_sdk_oracle_${sc}_err.log"; exit 1; }
done
echo "DONE" >> "$EVIDENCE/plugin_sdk_ocaml.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/plugin_sdk_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/plugin_sdk_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/plugin_sdk_dump.err" \
  || { echo "DUMP FAILED"; grep -v 'fn-size-guard' "$EVIDENCE/plugin_sdk_dump.err" | tail -15; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/plugin_sdk_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/plugin_sdk_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/plugin_sdk_sla.txt" 2> "$EVIDENCE/plugin_sdk_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/plugin_sdk_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/plugin_sdk_sla.txt")"

if diff -u "$EVIDENCE/plugin_sdk_ocaml.txt" "$EVIDENCE/plugin_sdk_sla.txt" > "$EVIDENCE/plugin_sdk_diff.txt"; then
  echo "PASS plugin_sdk whole-mode differential: $(wc -l < "$EVIDENCE/plugin_sdk_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/plugin_sdk_verdict.txt"
else
  echo "FAIL plugin_sdk whole-mode differential" | tee "$EVIDENCE/plugin_sdk_verdict.txt"
  head -80 "$EVIDENCE/plugin_sdk_diff.txt"
  exit 1
fi
step "done"
