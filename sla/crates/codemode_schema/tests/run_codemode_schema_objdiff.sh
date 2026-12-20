#!/usr/bin/env bash
# codemode_schema whole-mode differential: OCaml oracle vs SLA
# port compiled natively (dump-sa -> bear build-asm whole ->
# as/ld -> run). Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/codemode_schema"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-w-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work-codemode_schema"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/message.ml" "$WORK/"
cp "$CRATE/tests/codemode_stub.ml" "$WORK/codemode.ml"
cp "$REPO_ROOT/lib/codemode_schema.ml" "$WORK/"
cp "$CRATE/tests/codemode_schema_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/message.ml" "$WORK/codemode.ml" "$WORK/codemode_schema.ml" "$WORK/codemode_schema_oracle.ml" > "$EVIDENCE/codemode_schema_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/codemode_schema_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/codemode_schema_ocaml.txt" 2> "$EVIDENCE/codemode_schema_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/codemode_schema_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/codemode_schema_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/codemode_schema_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/codemode_schema_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/codemode_schema_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/codemode_schema_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/codemode_schema_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/codemode_schema_sla.txt" 2> "$EVIDENCE/codemode_schema_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/codemode_schema_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/codemode_schema_sla.txt")"

if diff -u "$EVIDENCE/codemode_schema_ocaml.txt" "$EVIDENCE/codemode_schema_sla.txt" > "$EVIDENCE/codemode_schema_diff.txt"; then
  echo "PASS codemode_schema whole-mode differential: $(wc -l < "$EVIDENCE/codemode_schema_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/codemode_schema_verdict.txt"
else
  echo "FAIL codemode_schema whole-mode differential" | tee "$EVIDENCE/codemode_schema_verdict.txt"
  head -60 "$EVIDENCE/codemode_schema_diff.txt"
  exit 1
fi
step "done"
