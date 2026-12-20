#!/usr/bin/env bash
# session_store whole-mode differential. The oracle runs
# the real lib/session_store.ml against mirror stubs for
# Session / Message / Fuzzy / Json / Session_execution /
# Permission / Background_jobs / Session_environment
# (tests/stubs/) with a scripted in-memory backend; the
# SLA side ports session_store plus the same mirrors.
# Native route: TEST_SLA --dump-sa -> SA build-asm whole
# -> as/ld -> native run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/session_store"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/session_store}"
WORK="$EVIDENCE/work"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE" "$WORK"
rm -rf "$WORK"/*
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/session_store.ml" "$WORK/"
cp "$CRATE/tests/stubs/log.ml" "$CRATE/tests/stubs/json.ml" \
   "$CRATE/tests/stubs/message.ml" "$CRATE/tests/stubs/fuzzy.ml" \
   "$CRATE/tests/stubs/session.ml" "$CRATE/tests/stubs/session_execution.ml" \
   "$CRATE/tests/stubs/permission.ml" "$CRATE/tests/stubs/background_jobs.ml" \
   "$CRATE/tests/stubs/session_environment.ml" "$WORK/"
cp "$CRATE/tests/session_store_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/log.ml" "$WORK/json.ml" "$WORK/message.ml" "$WORK/fuzzy.ml" \
  "$WORK/session.ml" "$WORK/session_execution.ml" "$WORK/permission.ml" \
  "$WORK/background_jobs.ml" "$WORK/session_environment.ml" \
  "$WORK/session_store.ml" "$WORK/session_store_oracle.ml" \
  > "$EVIDENCE/session_store_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/session_store_oracle_build.log"; exit 1; }
(timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/session_store_ocaml.txt" 2> "$EVIDENCE/session_store_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/session_store_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/session_store_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/session_store_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/session_store_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/session_store_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/session_store_build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/session_store_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/session_store_sla.txt" 2> "$EVIDENCE/session_store_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/session_store_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/session_store_sla.txt")"

if diff -u "$EVIDENCE/session_store_ocaml.txt" "$EVIDENCE/session_store_sla.txt" > "$EVIDENCE/session_store_diff.txt"; then
  echo "PASS session_store whole-mode differential: $(wc -l < "$EVIDENCE/session_store_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/session_store_verdict.txt"
else
  echo "FAIL session_store whole-mode differential" | tee "$EVIDENCE/session_store_verdict.txt"
  head -100 "$EVIDENCE/session_store_diff.txt"
  exit 1
fi
step "done"
