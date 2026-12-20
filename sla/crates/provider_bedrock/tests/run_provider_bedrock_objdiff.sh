#!/usr/bin/env bash
# provider_bedrock whole-mode differential. The oracle runs
# the real lib/provider_bedrock.ml (+ real lib/json.ml and
# lib/provider_error.ml, mirror stubs for Message / Stream /
# Turn / Ai_core / Ai_freeform / Provider_openai / Mime /
# Provider_anthropic / Provider_mistral) against scripted
# requests, signing inputs and event-stream payloads. The SLA
# side ports provider_bedrock with the same surfaces mirrored
# locally (see sla/GAPS.md G330-G339).
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_bedrock"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-af2-evidence/provider_bedrock}"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/provider_error.ml" "$REPO_ROOT/lib/provider_bedrock.ml" "$WORK/"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/stream_stub.ml" "$WORK/stream.ml"
cp "$CRATE/tests/turn_stub.ml" "$WORK/turn.ml"
cp "$CRATE/tests/ai_core_stub.ml" "$WORK/ai_core.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/provider_openai_stub.ml" "$WORK/provider_openai.ml"
cp "$CRATE/tests/mime_stub.ml" "$WORK/mime.ml"
cp "$CRATE/tests/provider_anthropic_stub.ml" "$WORK/provider_anthropic.ml"
cp "$CRATE/tests/provider_mistral_stub.ml" "$WORK/provider_mistral.ml"
cp "$CRATE/tests/provider_bedrock_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/stream.ml" \
  "$WORK/provider_error.ml" "$WORK/ai_freeform.ml" "$WORK/turn.ml" \
  "$WORK/ai_core.ml" "$WORK/provider_openai.ml" "$WORK/mime.ml" \
  "$WORK/provider_anthropic.ml" "$WORK/provider_mistral.ml" \
  "$WORK/provider_bedrock.ml" "$WORK/provider_bedrock_oracle.ml" \
  > "$EVIDENCE/provider_bedrock_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/provider_bedrock_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_bedrock_ocaml.txt" 2> "$EVIDENCE/provider_bedrock_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/provider_bedrock_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_bedrock_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_bedrock_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_bedrock_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/provider_bedrock_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/provider_bedrock_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/provider_bedrock_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/provider_bedrock_sla.txt" 2> "$EVIDENCE/provider_bedrock_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/provider_bedrock_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_bedrock_sla.txt")"

if diff -u "$EVIDENCE/provider_bedrock_ocaml.txt" "$EVIDENCE/provider_bedrock_sla.txt" > "$EVIDENCE/provider_bedrock_diff.txt"; then
  echo "PASS provider_bedrock whole-mode differential: $(wc -l < "$EVIDENCE/provider_bedrock_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_bedrock_verdict.txt"
else
  echo "FAIL provider_bedrock whole-mode differential" | tee "$EVIDENCE/provider_bedrock_verdict.txt"
  head -80 "$EVIDENCE/provider_bedrock_diff.txt"
  exit 1
fi
step "done"
