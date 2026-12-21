#!/usr/bin/env bash
# AJ2 tui_app differential: real lib oracle (ocamlc file chain) vs
# SLA whole-native. WORK lives in the evidence dir (never /tmp).
set -u
REPO="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO/sla/crates/tui_app"
EV="$HOME/workspace/goals/goal/hidden_files/ococ-port-aj2-evidence"
WORK="$EV/work"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"; OCAMLRUN="$HOME_TC/bin/ocamlrun"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
export SA_MAX_SOURCE_BYTES=400000000
export TMPDIR="$EV"
mkdir -p "$EV" "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] tui_app $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
cd "$REPO"
source "$HOME/workspace/toolchain-ocaml-4.14.1/env.sh"

# ---- oracle build (prebuilt closure in oracle-build/work) ----
step "oracle build"
OWORK="$EV/oracle-build/work"
cp "$CRATE/tests/oracle_tui_app.ml" "$OWORK/oracle_tui_app.ml"
( cd "$OWORK" && timeout 120 "$OCAMLC" -thread -I . -c oracle_tui_app.ml ) > "$EV/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -12 "$EV/oracle_build.log"; exit 1; }
CMOS=""
for f in $(cat "$OWORK/order.txt"); do
  case "$f" in *.ml) CMOS="$CMOS $OWORK/${f%.ml}.cmo";; esac
done
timeout 120 "$OCAMLC" -custom -thread -I "$OWORK" -o "$WORK/oracle" \
  unix.cma threads.cma $CMOS "$OWORK/oracle_tui_app.cmo" \
  "$OWORK/pty_stubs.o" "$OWORK/term_stubs.o" >> "$EV/oracle_build.log" 2>&1 \
  || { echo "ORACLE LINK FAILED"; tail -12 "$EV/oracle_build.log"; exit 1; }
step "oracle run"
TZ=UTC0 timeout 120 "$WORK/oracle" > "$EV/oracle.txt" 2> "$EV/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -8 "$EV/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EV/oracle.txt")"

# ---- sla native (whole) ----
step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_app_harness.sla" > "$WORK/unit.sa" 2> "$EV/dump.err" \
  || { echo "DUMP FAILED"; tail -8 "$EV/dump.err"; exit 1; }
step "build-asm whole"
SA_NO_INLINE=1 timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EV/build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EV/build.err"; exit 1; }
# heap stays 256MB: 2GB .bss breaks PC32 relocations in chunked link
# 217MB unit.s OOMs GNU as in this VM: split at function-label
# boundaries, assemble chunks, link together (semantics unchanged).
step "split asm"
rm -rf "$WORK/chunks"; mkdir -p "$WORK/chunks"
python3 "$CRATE/tests/split_asm.py" "$WORK/unit.s" "$WORK/chunks" 16 > "$EV/split.log" 2>&1 \
  || { echo "SPLIT FAILED"; tail -8 "$EV/split.log"; exit 1; }
OBJS=""
for cs in "$WORK"/chunks/chunk*.s; do
  co="${cs%.s}.o"
  timeout 120 as --reduce-memory-overheads -o "$co" "$cs" 2> "$EV/as.err" \
    || { echo "AS FAILED $cs"; tail -8 "$EV/as.err"; exit 1; }
  OBJS="$OBJS $co"
done
ld -o "$WORK/unit.bin" $OBJS || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EV/sla.txt" 2> "$EV/run.err") \
  || { echo "RUN FAILED"; tail -8 "$EV/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EV/sla.txt")"
if diff -u "$EV/oracle.txt" "$EV/sla.txt" > "$EV/diff.txt"; then
  echo "PASS tui_app whole-mode differential: $(wc -l < "$EV/oracle.txt") lines, 0 diff" | tee "$EV/verdict.txt"
else
  echo "FAIL tui_app whole-mode differential" | tee "$EV/verdict.txt"; head -60 "$EV/diff.txt"; exit 1
fi
step "done"
