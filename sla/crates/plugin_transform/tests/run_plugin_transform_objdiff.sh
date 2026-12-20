#!/usr/bin/env bash
# plugin_transform whole-mode differential: OCaml oracle vs SLA
# port compiled natively (dump-sa -> bear build-asm whole ->
# as/ld -> run). Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/plugin_transform"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/plugin_transform}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-268435456}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$REPO_ROOT/lib/plugin_transform.ml" "$WORK/"
cp "$CRATE/tests/plugin_transform_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/plugin_transform.ml" "$WORK/plugin_transform_oracle.ml" > "$EVIDENCE/plugin_transform_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/plugin_transform_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/plugin_transform_ocaml.txt" 2> "$EVIDENCE/plugin_transform_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/plugin_transform_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/plugin_transform_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/plugin_transform_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/plugin_transform_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/plugin_transform_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/plugin_transform_build.err" \
  || { echo "BUILD FAILED"; grep "error\[" "$EVIDENCE/plugin_transform_build.err" | head -10; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/plugin_transform_sla.txt" 2> "$EVIDENCE/plugin_transform_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/plugin_transform_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/plugin_transform_sla.txt")"

if diff -u "$EVIDENCE/plugin_transform_ocaml.txt" "$EVIDENCE/plugin_transform_sla.txt" > "$EVIDENCE/plugin_transform_diff.txt"; then
  echo "PASS plugin_transform whole-mode differential: $(wc -l < "$EVIDENCE/plugin_transform_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/plugin_transform_verdict.txt"
else
  echo "FAIL plugin_transform whole-mode differential" | tee "$EVIDENCE/plugin_transform_verdict.txt"
  head -80 "$EVIDENCE/plugin_transform_diff.txt"
  exit 1
fi
step "done"
