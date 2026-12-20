#!/bin/bash
# Whole native differential for session_deep:
# oracle (real lib modules + scripted stubs) vs SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/session_deep"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/json.ml" "$REPO/lib/message.ml" "$REPO/lib/session.ml" "$REPO/lib/project_id.ml" "$REPO/lib/session_deep.ml" "$WORK/"
cp "$REPO/sla/crates/session_deep/tests/tool_edit.ml" "$REPO/sla/crates/session_deep/tests/sqlite_store.ml" "$REPO/sla/crates/session_deep/tests/snapshot.ml" "$REPO/sla/crates/session_deep/tests/session_store.ml" "$REPO/sla/crates/session_deep/tests/session_execution.ml" "$REPO/sla/crates/session_deep/tests/oracle_session_deep.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma json.ml message.ml session.ml project_id.ml tool_edit.ml sqlite_store.ml snapshot.ml session_store.ml session_execution.ml session_deep.ml oracle_session_deep.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/session_deep/tests/session_deep_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$E/session_deep_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/session_deep_sla.txt" > "$E/session_deep.diff"; then
  echo "session_deep DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "session_deep DIFF FAIL"
  head -80 "$E/session_deep.diff"
  exit 1
fi
