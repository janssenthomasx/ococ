#!/usr/bin/env bash
# stream whole-mode differential: OCaml oracle vs SLA
# port compiled natively (dump-sa -> bear build-asm whole ->
# as/ld -> run). Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/stream"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-w-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work-stream"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/message.ml" "$WORK/"
cp "$REPO_ROOT/lib/stream.ml" "$WORK/"
cp "$REPO_ROOT/lib/stream.ml" "$WORK/"
cp "$CRATE/tests/stream_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/message.ml" "$WORK/stream.ml" "$WORK/stream_oracle.ml" > "$EVIDENCE/stream_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/stream_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/stream_ocaml.txt" 2> "$EVIDENCE/stream_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/stream_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/stream_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/stream_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/stream_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/stream_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/stream_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/stream_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/stream_sla.txt" 2> "$EVIDENCE/stream_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/stream_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/stream_sla.txt")"

if diff -u "$EVIDENCE/stream_ocaml.txt" "$EVIDENCE/stream_sla.txt" > "$EVIDENCE/stream_diff.txt"; then
  echo "PASS stream whole-mode differential: $(wc -l < "$EVIDENCE/stream_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/stream_verdict.txt"
else
  echo "FAIL stream whole-mode differential" | tee "$EVIDENCE/stream_verdict.txt"
  head -60 "$EVIDENCE/stream_diff.txt"
  exit 1
fi
step "done"
