#!/usr/bin/env bash
# ai_loop whole-mode differential: OCaml oracle (real
# lib/ai_loop.ml closure: json, provider_transport stub,
# provider_error, ai_http_runtime, tool_updates) vs SLA port
# compiled natively (dump-sa -> build-asm whole -> as/ld ->
# native run). Every step capped at 120s. Exit 0 iff canonical
# outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/ai_loop"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ai2-evidence/ai_loop}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/provider_error.ml" "$REPO_ROOT/lib/ai_http_runtime.ml" "$REPO_ROOT/lib/tool_updates.ml" "$REPO_ROOT/lib/ai_loop.ml" "$WORK/"
cp "$CRATE/tests/provider_transport_stub.ml" "$WORK/provider_transport.ml"
cp "$CRATE/tests/ai_loop_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_transport.ml" "$WORK/provider_error.ml" "$WORK/ai_http_runtime.ml" \
  "$WORK/tool_updates.ml" "$WORK/ai_loop.ml" "$WORK/ai_loop_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

# The harness is split into three binaries (parts 1-3) so each
# process stays within the SA heap arena; outputs concatenate
# in oracle order.
: > "$EVIDENCE/sla.txt"
for part in 1 2 3; do
  step "dump-sa part $part"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/ai_loop_harness$part.sla" > "$WORK/unit$part.sa" 2> "$EVIDENCE/dump$part.err" \
    || { echo "DUMP FAILED part $part"; tail -20 "$EVIDENCE/dump$part.err"; exit 1; }
  step "build-asm part $part"
  timeout 120 "$SA" build-asm "$WORK/unit$part.sa" -o "$WORK/unit$part.s" 2> "$EVIDENCE/build$part.err" \
    || { echo "BUILD FAILED part $part"; tail -20 "$EVIDENCE/build$part.err"; exit 1; }
  sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit$part.s"
  as -o "$WORK/unit$part.o" "$WORK/unit$part.s" && ld -o "$WORK/unit$part.bin" "$WORK/unit$part.o" \
    || { echo "LINK FAILED part $part"; exit 1; }
  step "native run part $part"
  (ulimit -s unlimited; timeout 120 "$WORK/unit$part.bin" > "$EVIDENCE/sla_part$part.txt" 2> "$EVIDENCE/run$part.err") \
    || { echo "RUN FAILED part $part"; tail -5 "$EVIDENCE/run$part.err"; exit 1; }
  cat "$EVIDENCE/sla_part$part.txt" >> "$EVIDENCE/sla.txt"
  step "part $part lines: $(wc -l < "$EVIDENCE/sla_part$part.txt")"
done
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS ai_loop whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL ai_loop whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
