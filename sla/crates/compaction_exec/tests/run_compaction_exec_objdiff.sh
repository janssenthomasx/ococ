#!/bin/bash
# Whole native differential for compaction_exec:
# oracle (real lib module + stubs) vs SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/compaction_exec"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/compaction_exec.ml" "$WORK/"
cp "$REPO/sla/crates/compaction_exec/tests/message.ml" "$REPO/sla/crates/compaction_exec/tests/session.ml" "$REPO/sla/crates/compaction_exec/tests/session_store.ml" "$REPO/sla/crates/compaction_exec/tests/session_usage.ml" "$REPO/sla/crates/compaction_exec/tests/provider_error.ml" "$REPO/sla/crates/compaction_exec/tests/session_runner.ml" "$REPO/sla/crates/compaction_exec/tests/tui_util.ml" "$REPO/sla/crates/compaction_exec/tests/compaction.ml" "$REPO/sla/crates/compaction_exec/tests/session_deep.ml" "$REPO/sla/crates/compaction_exec/tests/codemode_agents_wire.ml" "$REPO/sla/crates/compaction_exec/tests/oracle_compaction_exec.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma message.ml session.ml session_store.ml session_usage.ml provider_error.ml session_runner.ml tui_util.ml compaction.ml session_deep.ml codemode_agents_wire.ml compaction_exec.ml oracle_compaction_exec.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/compaction_exec/tests/compaction_exec_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$E/compaction_exec_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/compaction_exec_sla.txt" > "$E/compaction_exec.diff"; then
  echo "compaction_exec DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "compaction_exec DIFF FAIL"
  head -80 "$E/compaction_exec.diff"
  exit 1
fi
