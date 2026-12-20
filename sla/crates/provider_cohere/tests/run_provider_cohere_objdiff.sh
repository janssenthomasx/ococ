#!/bin/bash
# Whole native differential for provider_cohere:
# oracle (real lib modules + verbatim stubs) vs SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/provider_cohere"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/json.ml" "$REPO/lib/message.ml" "$REPO/lib/provider_error.ml" "$REPO/lib/provider_cohere.ml" "$WORK/"
cp "$REPO/sla/crates/provider_cohere/tests/stream.ml" "$REPO/sla/crates/provider_cohere/tests/turn.ml" "$REPO/sla/crates/provider_cohere/tests/provider_openai.ml" "$REPO/sla/crates/provider_cohere/tests/ai_core.ml" "$REPO/sla/crates/provider_cohere/tests/oracle_provider_cohere.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma json.ml message.ml provider_error.ml stream.ml turn.ml provider_openai.ml ai_core.ml provider_cohere.ml oracle_provider_cohere.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/provider_cohere/tests/provider_cohere_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$E/provider_cohere_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/provider_cohere_sla.txt" > "$E/provider_cohere.diff"; then
  echo "provider_cohere DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "provider_cohere DIFF FAIL"
  head -80 "$E/provider_cohere.diff"
  exit 1
fi
