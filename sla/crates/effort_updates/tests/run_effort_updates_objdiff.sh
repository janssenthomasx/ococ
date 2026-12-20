#!/usr/bin/env bash
# effort_updates whole-mode differential. The oracle runs the
# real lib/effort_updates.ml + lib/message.ml (oracle_src
# copies, byte-identical to lib/) against the case list in
# oracle_effort_updates.ml. The SLA side mirrors it case for
# case in effort_updates_harness.sla.
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/effort_updates"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-effort_updates-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_NO_INLINE="${SA_NO_INLINE:-1}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/message.ml" "$WORK/message.ml"
cp "$CRATE/tests/oracle_src/effort_updates.ml" "$WORK/effort_updates.ml"
cp "$CRATE/tests/oracle_effort_updates.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/message.ml" "$WORK/effort_updates.ml" "$WORK/oracle_effort_updates.ml" \
  > "$EVIDENCE/effort_updates_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/effort_updates_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/effort_updates_ocaml.txt" 2> "$EVIDENCE/effort_updates_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/effort_updates_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/effort_updates_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/effort_updates_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/effort_updates_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/effort_updates_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/effort_updates_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/effort_updates_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/effort_updates_sla.txt" 2> "$EVIDENCE/effort_updates_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/effort_updates_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/effort_updates_sla.txt")"

if diff -u "$EVIDENCE/effort_updates_ocaml.txt" "$EVIDENCE/effort_updates_sla.txt" > "$EVIDENCE/effort_updates_diff.txt"; then
  echo "PASS effort_updates whole-mode differential: $(wc -l < "$EVIDENCE/effort_updates_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/effort_updates_verdict.txt"
else
  echo "FAIL effort_updates whole-mode differential" | tee "$EVIDENCE/effort_updates_verdict.txt"
  head -80 "$EVIDENCE/effort_updates_diff.txt"
  exit 1
fi
step "done"
