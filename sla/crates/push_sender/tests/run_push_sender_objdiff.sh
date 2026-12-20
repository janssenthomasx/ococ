#!/usr/bin/env bash
# push_sender whole-mode differential. The oracle drives the
# real lib/push_sender.ml with real lib/json.ml, the Tui_util
# codepoint face (tui_util_stub.ml, verbatim) and real
# lib/push_crypto.ml (provider_bedrock_stub.ml /
# machine_link_stub.ml verbatim segments, random_bytes pinned
# to zero bytes so sealed boxes are reproducible; G189). The
# SLA side is the whole native route: test_sla --dump-sa,
# SA build-asm (whole), SA_HEAP_BYTES raised, as+ld, run.
# targets/kv/post/session lookup/send/clear/hook/clock are
# scripted from the same fact table on both sides.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/push_sender"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/push_sender}"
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
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/push_crypto.ml" \
   "$REPO_ROOT/lib/push_sender.ml" "$WORK/"
cp "$CRATE/tests/tui_util_stub.ml" "$WORK/tui_util.ml"
cp "$CRATE/tests/provider_bedrock_stub.ml" "$WORK/provider_bedrock.ml"
cp "$CRATE/tests/machine_link_stub.ml" "$WORK/machine_link.ml"
cp "$CRATE/tests/push_sender_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/tui_util.ml" "$WORK/provider_bedrock.ml" \
  "$WORK/machine_link.ml" "$WORK/push_crypto.ml" "$WORK/push_sender.ml" \
  "$WORK/push_sender_oracle.ml" > "$EVIDENCE/push_sender_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/push_sender_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/push_sender_ocaml.txt" 2> "$EVIDENCE/push_sender_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/push_sender_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/push_sender_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/push_sender_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/push_sender_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/push_sender_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/push_sender_build.err" \
  || { echo "BUILD FAILED"; grep -a "error" "$EVIDENCE/push_sender_build.err" | head -5; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/push_sender_sla.txt" 2> "$EVIDENCE/push_sender_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/push_sender_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/push_sender_sla.txt")"

if diff -u "$EVIDENCE/push_sender_ocaml.txt" "$EVIDENCE/push_sender_sla.txt" > "$EVIDENCE/push_sender_diff.txt"; then
  echo "PASS push_sender whole-mode differential: $(wc -l < "$EVIDENCE/push_sender_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/push_sender_verdict.txt"
else
  echo "FAIL push_sender whole-mode differential" | tee "$EVIDENCE/push_sender_verdict.txt"
  head -80 "$EVIDENCE/push_sender_diff.txt"
  exit 1
fi
step "done"
