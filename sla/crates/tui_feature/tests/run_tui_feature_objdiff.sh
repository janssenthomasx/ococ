#!/bin/bash
# Whole native differential for tui_feature:
# oracle (real lib/tui_feature.ml + verbatim stub surfaces) vs SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/tui_feature"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/tui_feature.ml" "$WORK/"
cp "$REPO/sla/crates/tui_feature/tests/notty.ml" "$REPO/sla/crates/tui_feature/tests/message.ml" "$REPO/sla/crates/tui_feature/tests/plugin.ml" "$REPO/sla/crates/tui_feature/tests/session.ml" "$REPO/sla/crates/tui_feature/tests/stats_debug.ml" "$REPO/sla/crates/tui_feature/tests/tui_util.ml" "$REPO/sla/crates/tui_feature/tests/tui.ml" "$REPO/sla/crates/tui_feature/tests/tui_theme.ml" "$REPO/sla/crates/tui_feature/tests/oracle_tui_feature.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma notty.ml message.ml plugin.ml session.ml stats_debug.ml tui_util.ml tui.ml tui_theme.ml tui_feature.ml oracle_tui_feature.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && TZ=UTC0 timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/tui_feature/tests/tui_feature_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$E/tui_feature_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/tui_feature_sla.txt" > "$E/tui_feature.diff"; then
  echo "tui_feature DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "tui_feature DIFF FAIL"
  head -80 "$E/tui_feature.diff"
  exit 1
fi
