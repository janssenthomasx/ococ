#!/usr/bin/env bash
# permission whole-mode differential: OCaml oracle vs SLA
# port compiled natively (dump-sa -> bear build-asm whole ->
# as/ld -> run). Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/permission"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/permission}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work-permission"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/message.ml" "$WORK/"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$REPO_ROOT/lib/permission.ml" "$WORK/"
cp "$CRATE/tests/permission_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/message.ml" "$WORK/json.ml" "$WORK/permission.ml" "$WORK/permission_oracle.ml" > "$EVIDENCE/permission_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/permission_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/permission_ocaml.txt" 2> "$EVIDENCE/permission_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/permission_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/permission_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/permission_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/permission_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/permission_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/permission_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/permission_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/permission_sla.txt" 2> "$EVIDENCE/permission_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/permission_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/permission_sla.txt")"

if diff -u "$EVIDENCE/permission_ocaml.txt" "$EVIDENCE/permission_sla.txt" > "$EVIDENCE/permission_diff.txt"; then
  echo "PASS permission whole-mode differential: $(wc -l < "$EVIDENCE/permission_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/permission_verdict.txt"
else
  echo "FAIL permission whole-mode differential" | tee "$EVIDENCE/permission_verdict.txt"
  head -60 "$EVIDENCE/permission_diff.txt"
  exit 1
fi
step "done"
