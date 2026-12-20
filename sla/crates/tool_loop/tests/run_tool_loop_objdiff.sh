#!/usr/bin/env bash
# tool_loop whole-mode differential. The oracle runs the
# real lib/tool_loop.ml (+ real lib/json.ml, mirror stubs
# for Message / Turn / Permission / Tool_* / Instructions /
# Formatter / Shell_select / Provider_transport /
# Session_execution / Agent / Image_resize / Ai_freeform)
# against scripted host handlers. The SLA side ports
# tool_loop with the same surfaces mirrored locally (see
# sla/GAPS.md G340-G349).
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_loop"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-af2-evidence/tool_loop}"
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
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tool_loop.ml" "$WORK/"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/instructions_stub.ml" "$WORK/instructions.ml"
cp "$CRATE/tests/formatter_stub.ml" "$WORK/formatter.ml"
cp "$CRATE/tests/image_resize_stub.ml" "$WORK/image_resize.ml"
cp "$CRATE/tests/agent_stub.ml" "$WORK/agent.ml"
cp "$CRATE/tests/provider_transport_stub.ml" "$WORK/provider_transport.ml"
cp "$CRATE/tests/session_execution_stub.ml" "$WORK/session_execution.ml"
cp "$CRATE/tests/shell_select_stub.ml" "$WORK/shell_select.ml"
cp "$CRATE/tests/tool_output_stub.ml" "$WORK/tool_output.ml"
cp "$CRATE/tests/permission_stub.ml" "$WORK/permission.ml"
cp "$CRATE/tests/turn_stub.ml" "$WORK/turn.ml"
cp "$CRATE/tests/tool_read_stub.ml" "$WORK/tool_read.ml"
cp "$CRATE/tests/tool_glob_stub.ml" "$WORK/tool_glob.ml"
cp "$CRATE/tests/tool_grep_stub.ml" "$WORK/tool_grep.ml"
cp "$CRATE/tests/tool_edit_stub.ml" "$WORK/tool_edit.ml"
cp "$CRATE/tests/tool_patch_stub.ml" "$WORK/tool_patch.ml"
cp "$CRATE/tests/tool_bash_stub.ml" "$WORK/tool_bash.ml"
cp "$CRATE/tests/tool_task_stub.ml" "$WORK/tool_task.ml"
cp "$CRATE/tests/tool_web_stub.ml" "$WORK/tool_web.ml"
cp "$CRATE/tests/tool_hooks_stub.ml" "$WORK/tool_hooks.ml"
cp "$CRATE/tests/tool_media_stub.ml" "$WORK/tool_media.ml"
cp "$CRATE/tests/tool_cd_classify_stub.ml" "$WORK/tool_cd_classify.ml"
cp "$CRATE/tests/tool_namespace_stub.ml" "$WORK/tool_namespace.ml"
cp "$CRATE/tests/tool_loop_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/ai_freeform.ml" \
  "$WORK/instructions.ml" "$WORK/formatter.ml" "$WORK/image_resize.ml" \
  "$WORK/agent.ml" "$WORK/provider_transport.ml" \
  "$WORK/session_execution.ml" "$WORK/shell_select.ml" \
  "$WORK/tool_output.ml" "$WORK/permission.ml" "$WORK/turn.ml" \
  "$WORK/tool_read.ml" "$WORK/tool_glob.ml" "$WORK/tool_grep.ml" \
  "$WORK/tool_edit.ml" "$WORK/tool_patch.ml" "$WORK/tool_bash.ml" \
  "$WORK/tool_task.ml" "$WORK/tool_web.ml" "$WORK/tool_hooks.ml" \
  "$WORK/tool_media.ml" "$WORK/tool_cd_classify.ml" \
  "$WORK/tool_namespace.ml" "$WORK/tool_loop.ml" \
  "$WORK/tool_loop_oracle.ml" \
  > "$EVIDENCE/tool_loop_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/tool_loop_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tool_loop_ocaml.txt" 2> "$EVIDENCE/tool_loop_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/tool_loop_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_loop_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_loop_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_loop_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/tool_loop_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tool_loop_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/tool_loop_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 1073741824/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tool_loop_sla.txt" 2> "$EVIDENCE/tool_loop_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/tool_loop_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_loop_sla.txt")"

if diff -u "$EVIDENCE/tool_loop_ocaml.txt" "$EVIDENCE/tool_loop_sla.txt" > "$EVIDENCE/tool_loop_diff.txt"; then
  echo "PASS tool_loop whole-mode differential: $(wc -l < "$EVIDENCE/tool_loop_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tool_loop_verdict.txt"
else
  echo "FAIL tool_loop whole-mode differential" | tee "$EVIDENCE/tool_loop_verdict.txt"
  head -80 "$EVIDENCE/tool_loop_diff.txt"
  exit 1
fi
step "done"
