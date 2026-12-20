#!/usr/bin/env bash
# subscription_models whole-mode differential: OCaml oracle vs
# SLA port compiled natively (dump-sa -> bear build-asm whole
# -> as/ld -> run). Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/subscription_models"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/subscription_models}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work-subscription_models"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$CRATE/tests/models_catalog_stub.ml" "$WORK/models_catalog.ml"
cp "$REPO_ROOT/lib/subscription_models.ml" "$WORK/"
cp "$CRATE/tests/subscription_models_fixtures.ml" "$WORK/"
cp "$CRATE/tests/subscription_models_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/models_catalog.ml" "$WORK/subscription_models.ml" "$WORK/subscription_models_fixtures.ml" "$WORK/subscription_models_oracle.ml" > "$EVIDENCE/subscription_models_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/subscription_models_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/subscription_models_ocaml.txt" 2> "$EVIDENCE/subscription_models_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/subscription_models_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/subscription_models_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/subscription_models_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/subscription_models_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/subscription_models_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/subscription_models_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/subscription_models_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/subscription_models_sla.txt" 2> "$EVIDENCE/subscription_models_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/subscription_models_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/subscription_models_sla.txt")"

if diff -u "$EVIDENCE/subscription_models_ocaml.txt" "$EVIDENCE/subscription_models_sla.txt" > "$EVIDENCE/subscription_models_diff.txt"; then
  echo "PASS subscription_models whole-mode differential: $(wc -l < "$EVIDENCE/subscription_models_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/subscription_models_verdict.txt"
else
  echo "FAIL subscription_models whole-mode differential" | tee "$EVIDENCE/subscription_models_verdict.txt"
  head -60 "$EVIDENCE/subscription_models_diff.txt"
  exit 1
fi
step "done"
