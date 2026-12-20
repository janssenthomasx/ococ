#!/bin/bash
# Whole native differential for ai_media_jobs:
# oracle (real lib modules + verbatim Provider_media stub) vs
# SLA harness.
set -e
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
E="$HOME/workspace/goals/goal/hidden_files/ococ-port-ad2-evidence/ai_media_jobs"
WORK="$E/work"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
source "$HOME_OCAML/env.sh"
rm -rf "$WORK"
mkdir -p "$WORK"
cp "$REPO/lib/json.ml" "$REPO/lib/ai_media_jobs.ml" "$WORK/"
cp "$REPO/sla/crates/ai_media_jobs/tests/provider_media.ml" "$REPO/sla/crates/ai_media_jobs/tests/oracle_ai_media_jobs.ml" "$WORK/"
( cd "$WORK" && timeout 120 ocamlc -thread -o oracle unix.cma threads.cma json.ml provider_media.ml ai_media_jobs.ml oracle_ai_media_jobs.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 "$HOME_OCAML/root/usr/bin/ocamlrun" ./oracle ) > "$E/oracle.txt" 2> "$WORK/oracle_run.log"
timeout 120 "$TEST_SLA" --dump-sa "$REPO/sla/crates/ai_media_jobs/tests/ai_media_jobs_harness.sla" > "$WORK/harness.sa" 2> "$WORK/dump.log"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" > "$WORK/asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$E/ai_media_jobs_sla.txt" 2> "$WORK/run.log"
if diff -u "$E/oracle.txt" "$E/ai_media_jobs_sla.txt" > "$E/ai_media_jobs.diff"; then
  echo "ai_media_jobs DIFF PASS ($(wc -l < "$E/oracle.txt") lines)"
else
  echo "ai_media_jobs DIFF FAIL"
  head -80 "$E/ai_media_jobs.diff"
  exit 1
fi
