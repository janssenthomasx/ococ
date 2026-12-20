#!/usr/bin/env bash
# plugin_js whole-mode differential. The oracle runs the
# real lib/plugin_js.ml (+ real lib/json.ml, mirror stubs
# for Plugin / Ai_freeform) against scripted fake plugin
# processes (tests/fake_plugin.ml) over real fork/pipe
# NDJSON. The SLA side ports plugin_js with the transport
# (select outcomes, EOF, deadline, child exit) scripted as
# injected facts mirroring the same plugin behavior.
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/plugin_js"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-z-evidence/plugin_js}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
# Native oracle: the 16 MiB frame scenarios are quadratic
# in the original's string-concat buffer; bytecode takes
# >30s per frame and trips the request timeout, native
# runs them in seconds. Semantics are identical.
OCAMLOPT="${OCAMLOPT:-$HOME_TC/bin/ocamlopt.opt}"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/plugin_js.ml" "$WORK/"
cp "$CRATE/tests/plugin_stub.ml" "$WORK/plugin.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/fake_plugin.ml" "$CRATE/tests/plugin_js_oracle.ml" "$WORK/"
timeout 120 "$OCAMLOPT" -thread -I "$WORK" -o "$WORK/fake_plugin" unix.cmxa threads.cmxa \
  "$WORK/fake_plugin.ml" \
  > "$EVIDENCE/plugin_js_fake_build.log" 2>&1 \
  || { echo "FAKE PLUGIN BUILD FAILED"; tail -20 "$EVIDENCE/plugin_js_fake_build.log"; exit 1; }
timeout 120 "$OCAMLOPT" -thread -I "$WORK" -o "$WORK/oracle" unix.cmxa threads.cmxa \
  "$WORK/json.ml" "$WORK/plugin.ml" "$WORK/ai_freeform.ml" \
  "$WORK/plugin_js.ml" "$WORK/plugin_js_oracle.ml" \
  > "$EVIDENCE/plugin_js_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/plugin_js_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$WORK/oracle" "$WORK/fake_plugin" > "$EVIDENCE/plugin_js_ocaml.txt" 2> "$EVIDENCE/plugin_js_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/plugin_js_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/plugin_js_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/plugin_js_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/plugin_js_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/plugin_js_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/plugin_js_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/plugin_js_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/plugin_js_sla.txt" 2> "$EVIDENCE/plugin_js_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/plugin_js_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/plugin_js_sla.txt")"

if diff -u "$EVIDENCE/plugin_js_ocaml.txt" "$EVIDENCE/plugin_js_sla.txt" > "$EVIDENCE/plugin_js_diff.txt"; then
  echo "PASS plugin_js whole-mode differential: $(wc -l < "$EVIDENCE/plugin_js_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/plugin_js_verdict.txt"
else
  echo "FAIL plugin_js whole-mode differential" | tee "$EVIDENCE/plugin_js_verdict.txt"
  head -80 "$EVIDENCE/plugin_js_diff.txt"
  exit 1
fi
step "done"
