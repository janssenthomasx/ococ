#!/usr/bin/env bash
# tui_plugin_js native differential (whole route). The oracle compiles
# the real lib/json.ml, lib/plugin_ocaml.ml and lib/tui_plugin_js.ml
# and drives them against scripted fake plugins (tests/fake_plugin.sh)
# and real temp dirs; the SLA harness mirrors every scenario with
# injected fs facts and a scripted host.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_plugin_js"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/tui_plugin_js}"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/plugin_ocaml.ml" "$REPO_ROOT/lib/tui_plugin_js.ml" "$CRATE/tests/oracle_tui_plugin_js.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/plugin_ocaml.ml" "$WORK/tui_plugin_js.ml" "$WORK/oracle_tui_plugin_js.ml" \
  > "$EVIDENCE/tui_plugin_js_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_plugin_js_oracle_build.log"; exit 1; }
mkdir -p "$WORK/run"
timeout 120 "$OCAMLRUN" "$WORK/oracle" "$WORK/run" "$CRATE/tests/fake_plugin.sh" \
  > "$EVIDENCE/tui_plugin_js_ocaml.txt" 2> "$EVIDENCE/tui_plugin_js_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_plugin_js_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_plugin_js_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_plugin_js_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tui_plugin_js_dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/tui_plugin_js_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tui_plugin_js_build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/tui_plugin_js_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tui_plugin_js_sla.txt" 2> "$EVIDENCE/tui_plugin_js_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_plugin_js_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_plugin_js_sla.txt")"

if diff -u "$EVIDENCE/tui_plugin_js_ocaml.txt" "$EVIDENCE/tui_plugin_js_sla.txt" > "$EVIDENCE/tui_plugin_js_diff.txt"; then
  echo "PASS tui_plugin_js native differential: $(wc -l < "$EVIDENCE/tui_plugin_js_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_plugin_js_verdict.txt"
else
  echo "FAIL tui_plugin_js native differential" | tee "$EVIDENCE/tui_plugin_js_verdict.txt"
  head -80 "$EVIDENCE/tui_plugin_js_diff.txt"
  exit 1
fi
step "done"
