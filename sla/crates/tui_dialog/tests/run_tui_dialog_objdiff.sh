#!/usr/bin/env bash
# tui_dialog differential: OCaml oracle (real lib/tui_dialog.ml
# with Unix.localtime/gettimeofday routed to a scripted Host,
# real tui_theme/fuzzy/tui_keybind, verbatim-slice tui_util)
# vs the SLA port compiled natively by the whole route
# (dump-sa -> SA build-asm whole -> as/ld -> run).
# Every step capped at 120s. Exit 0 iff outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_dialog"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/tui_dialog}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE"/tests/oracle_src/*.ml "$WORK/"
cp "$CRATE/tests/tui_dialog_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma \
  "$WORK/host.ml" "$WORK/json.ml" "$WORK/tui_theme.ml" \
  "$WORK/tui_util.ml" "$WORK/tui.ml" "$WORK/fuzzy_accents.ml" \
  "$WORK/fuzzy.ml" "$WORK/tui_keybind.ml" "$WORK/message.ml" \
  "$WORK/tui_dialog.ml" "$WORK/tui_dialog_oracle.ml" \
  > "$EVIDENCE/tui_dialog_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_dialog_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_dialog_ocaml.txt" 2> "$EVIDENCE/tui_dialog_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_dialog_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_dialog_ocaml.txt")"

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_dialog_harness.sla" > "$WORK/tui_dialog.sa" 2> "$EVIDENCE/tui_dialog_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_dialog_dump.err"; exit 1; }

step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/tui_dialog.sa" -o "$WORK/tui_dialog.s" 2> "$EVIDENCE/tui_dialog_build.err" \
  || { echo "BUILD FAILED"; grep 'error\[' "$EVIDENCE/tui_dialog_build.err" | head -5; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/tui_dialog.s"
as -o "$WORK/tui_dialog.o" "$WORK/tui_dialog.s" && ld -o "$WORK/tui_dialog.bin" "$WORK/tui_dialog.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/tui_dialog.bin" > "$EVIDENCE/tui_dialog_sla.txt" 2> "$EVIDENCE/tui_dialog_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_dialog_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_dialog_sla.txt")"

if diff -u "$EVIDENCE/tui_dialog_ocaml.txt" "$EVIDENCE/tui_dialog_sla.txt" > "$EVIDENCE/tui_dialog_diff.txt"; then
  echo "PASS tui_dialog whole-native differential: $(wc -l < "$EVIDENCE/tui_dialog_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_dialog_verdict.txt"
else
  echo "FAIL tui_dialog whole-native differential" | tee "$EVIDENCE/tui_dialog_verdict.txt"
  head -60 "$EVIDENCE/tui_dialog_diff.txt"
  exit 1
fi
step "done"
