#!/usr/bin/env bash
# tool_task native differential (whole route). The oracle compiles
# the real lib/json.ml, lib/model_ref.ml and lib/tool_task.ml
# against stub Message/Session/Session_store/Agent/Permission
# modules (tests/*.ml) with deterministic id/clock counters; the
# SLA harness mirrors every scenario.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_task"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/tool_task}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/model_ref.ml" "$REPO_ROOT/lib/tool_task.ml" \
   "$CRATE/tests/message.ml" "$CRATE/tests/session.ml" "$CRATE/tests/session_store.ml" \
   "$CRATE/tests/agent.ml" "$CRATE/tests/permission.ml" "$CRATE/tests/oracle_tool_task.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" unix.cma threads.cma -o "$WORK/oracle" \
  "$WORK/json.ml" "$WORK/model_ref.ml" "$WORK/message.ml" "$WORK/session.ml" \
  "$WORK/permission.ml" "$WORK/agent.ml" "$WORK/session_store.ml" \
  "$WORK/tool_task.ml" "$WORK/oracle_tool_task.ml" \
  > "$EVIDENCE/tool_task_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tool_task_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" \
  > "$EVIDENCE/tool_task_ocaml.txt" 2> "$EVIDENCE/tool_task_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tool_task_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_task_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_task_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_task_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/tool_task_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tool_task_build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/tool_task_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tool_task_sla.txt" 2> "$EVIDENCE/tool_task_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tool_task_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_task_sla.txt")"

if diff -u "$EVIDENCE/tool_task_ocaml.txt" "$EVIDENCE/tool_task_sla.txt" > "$EVIDENCE/tool_task_diff.txt"; then
  echo "PASS tool_task native differential: $(wc -l < "$EVIDENCE/tool_task_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tool_task_verdict.txt"
else
  echo "FAIL tool_task native differential" | tee "$EVIDENCE/tool_task_verdict.txt"
  head -80 "$EVIDENCE/tool_task_diff.txt"
  exit 1
fi
step "done"
