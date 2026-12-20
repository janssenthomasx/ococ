#!/usr/bin/env bash
# cli_wire whole-mode differential: OCaml oracle (real
# lib/cli_wire.ml + scripted stubs) vs SLA port compiled
# natively (dump-sa -> bear build-asm whole -> as/ld -> run).
# Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/cli_wire"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/cli_wire}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
mkdir -p "$WORK/oracle"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

normalize() {
  sed -E \
    -e 's/[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}/BOOT/g' \
    -e 's/, [0-9]+, [0-9]+\) ON CONFLICT/, T, T) ON CONFLICT/g' \
    -e 's/"updatedAt":[0-9]+/"updatedAt":T/g' \
    -e 's/22757064617465644174223a[0-9a-f]{26}/22757064617465644174223a54/g' \
    "$1" > "$1.norm"
}

step "build oracle"
rm -rf "$WORK/oracle"; mkdir -p "$WORK/oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/oracle/"
cp "$REPO_ROOT/lib/cli_wire.ml" "$WORK/oracle/"
cp "$CRATE/tests/stubs/"*.ml "$WORK/oracle/"
cp "$CRATE/tests/cli_wire_oracle.ml" "$WORK/oracle/"
STUBS="trace json config config_load server_seed credential oauth_exec identity auth_models auth_login connect identity_wire mcp_remote mcp_wiring push_sender sqlite_store server_gap message session session_store runner_provider session_deep session_runner goal goal_wire model_ref agent models_catalog plugin_js plugin_wiring worktree project_id v1_migration machine_iroh release formatter runner_multistep"
FILES=""
for m in $STUBS; do FILES="$FILES $WORK/oracle/$m.ml"; done
timeout 120 "$OCAMLC" -I "$WORK/oracle" -o "$WORK/oracle/oracle" -thread unix.cma threads.cma $FILES "$WORK/oracle/cli_wire.ml" "$WORK/oracle/cli_wire_oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle/oracle" > "$EVIDENCE/oracle.out" 2> "$EVIDENCE/oracle.err" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/oracle.err"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.out")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/cli_wire_harness.sla" > "$WORK/harness.sa" 2> "$EVIDENCE/harness_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/harness_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" 2> "$EVIDENCE/harness_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/harness_build.err"; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/harness.s"
timeout 120 as -o "$WORK/harness.o" "$WORK/harness.s" && timeout 120 ld -o "$WORK/harness" "$WORK/harness.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/harness" > "$EVIDENCE/sla.out" 2> "$EVIDENCE/sla.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/sla.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.out")"

normalize "$EVIDENCE/oracle.out"
normalize "$EVIDENCE/sla.out"
if diff -u "$EVIDENCE/oracle.out.norm" "$EVIDENCE/sla.out.norm" > "$EVIDENCE/diff.txt"; then
  echo "PASS cli_wire whole-mode differential: $(wc -l < "$EVIDENCE/oracle.out.norm") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL cli_wire whole-mode differential" | tee "$EVIDENCE/verdict.txt"
  head -80 "$EVIDENCE/diff.txt"
  exit 1
fi
step "done"
