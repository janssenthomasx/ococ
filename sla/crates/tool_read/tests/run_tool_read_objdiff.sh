#!/bin/bash
# Whole native differential for tool_read:
# oracle (real lib/tool_read.ml + lib/file_access.ml +
# lib/mime.ml + lib/unicode_norm.ml over a real fixture
# tree) vs SLA harness (injected virtual filesystem).
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/tool_read"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK" "$E/fix"
mkdir -p "$WORK"
cp "$REPO/lib/unicode_norm.ml" "$REPO/lib/mime.ml" "$REPO/lib/file_access.ml" "$REPO/lib/tool_read.ml" "$WORK/"
cp "$REPO/sla/crates/tool_read/tests/oracle_tool_read.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma unicode_norm.ml mime.ml file_access.ml tool_read.ml oracle_tool_read.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 120 env HOME="$E/fix/home" "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle_main.txt" 2> "$WORK/oracle_run.log"
( cd "$WORK" && timeout 120 env -u HOME "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle_nohome.txt" 2> "$WORK/oracle_nohome.log"
cat "$E/oracle_main.txt" "$E/oracle_nohome.txt" > "$E/oracle.txt"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/tool_read/tests/tool_read_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 120 "$WORK/harness" ) > "$E/tool_read_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/tool_read_sla.txt" > "$E/tool_read.diff"; then
  echo "tool_read DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "tool_read DIFF FAIL"
  head -80 "$E/tool_read.diff"
  exit 1
fi
