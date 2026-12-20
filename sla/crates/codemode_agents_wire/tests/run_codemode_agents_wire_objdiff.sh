#!/usr/bin/env bash
# codemode_agents_wire whole-mode native differential: the oracle
# runs the real lib/codemode_agents_wire.ml against mirror stubs
# (tests/stubs/: Codemode_exec/Session_store/Session/Tool_task/
# Agent/Models_catalog/Session_deep/Codemode) plus the real
# Message/Json/Model_ref/Tui_util modules, with a scripted runner
# and scripted generate. The SLA side ports the same wiring with
# the same mirrors scripted on CaEnv. Native route: TEST_SLA
# --dump-sa -> SA build-asm whole -> as/ld -> run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/codemode_agents_wire"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/codemode_agents_wire}"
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
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/message.ml" "$REPO_ROOT/lib/json.ml" \
   "$REPO_ROOT/lib/model_ref.ml" "$REPO_ROOT/lib/tui_util.ml" \
   "$REPO_ROOT/lib/codemode_agents_wire.ml" "$WORK/"
cp "$CRATE/tests/stubs/codemode.ml" "$CRATE/tests/stubs/codemode_exec.ml" \
   "$CRATE/tests/stubs/session.ml" "$CRATE/tests/stubs/session_store.ml" \
   "$CRATE/tests/stubs/tool_task.ml" "$CRATE/tests/stubs/agent.ml" \
   "$CRATE/tests/stubs/models_catalog.ml" \
   "$CRATE/tests/stubs/session_deep.ml" "$WORK/"
cp "$CRATE/tests/codemode_agents_wire_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/model_ref.ml" \
  "$WORK/tui_util.ml" "$WORK/codemode.ml" "$WORK/codemode_exec.ml" \
  "$WORK/session.ml" "$WORK/session_store.ml" "$WORK/tool_task.ml" \
  "$WORK/agent.ml" "$WORK/models_catalog.ml" "$WORK/session_deep.ml" \
  "$WORK/codemode_agents_wire.ml" "$WORK/codemode_agents_wire_oracle.ml" \
  > "$EVIDENCE/codemode_agents_wire_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/codemode_agents_wire_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/codemode_agents_wire_ocaml.txt" 2> "$EVIDENCE/codemode_agents_wire_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/codemode_agents_wire_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/codemode_agents_wire_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/codemode_agents_wire_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/codemode_agents_wire_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/codemode_agents_wire_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/codemode_agents_wire_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/codemode_agents_wire_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/codemode_agents_wire_sla.txt" 2> "$EVIDENCE/codemode_agents_wire_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/codemode_agents_wire_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/codemode_agents_wire_sla.txt")"

if diff -u "$EVIDENCE/codemode_agents_wire_ocaml.txt" "$EVIDENCE/codemode_agents_wire_sla.txt" > "$EVIDENCE/codemode_agents_wire_diff.txt"; then
  echo "PASS codemode_agents_wire whole-mode differential: $(wc -l < "$EVIDENCE/codemode_agents_wire_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/codemode_agents_wire_verdict.txt"
else
  echo "FAIL codemode_agents_wire whole-mode differential" | tee "$EVIDENCE/codemode_agents_wire_verdict.txt"
  head -80 "$EVIDENCE/codemode_agents_wire_diff.txt"
  exit 1
fi
step "done"
