#!/usr/bin/env bash
# plugin_wiring whole-mode differential. The oracle runs the
# real lib/plugin_wiring.ml (+ real lib/json.ml,
# lib/plugin_ocaml.ml, lib/mime.ml) against mirror stubs
# for Plugin / Plugin_js / Plugin_transform / Tool_loop /
# Message / Codemode_exec / Artifact_provider /
# Catalog_fetch / Ai_freeform whose surfaces carry the same
# scripted behavior the SLA side models as injected facts
# (G295-G299). Route: TEST_SLA --dump-sa -> SA build-asm
# whole -> as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/plugin_wiring"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ac2-evidence/plugin_wiring}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/plugin_ocaml.ml" \
   "$REPO_ROOT/lib/mime.ml" "$REPO_ROOT/lib/plugin_wiring.ml" "$WORK/"
cp "$CRATE/tests/pwlog.ml" "$WORK/pwlog.ml"
cp "$CRATE/tests/plugin_stub.ml" "$WORK/plugin.ml"
cp "$CRATE/tests/ai_freeform_stub.ml" "$WORK/ai_freeform.ml"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$CRATE/tests/codemode_exec_stub.ml" "$WORK/codemode_exec.ml"
cp "$CRATE/tests/artifact_provider_stub.ml" "$WORK/artifact_provider.ml"
cp "$CRATE/tests/catalog_fetch_stub.ml" "$WORK/catalog_fetch.ml"
cp "$CRATE/tests/plugin_js_stub.ml" "$WORK/plugin_js.ml"
cp "$CRATE/tests/plugin_transform_stub.ml" "$WORK/plugin_transform.ml"
cp "$CRATE/tests/tool_loop_stub.ml" "$WORK/tool_loop.ml"
cp "$CRATE/tests/plugin_wiring_oracle.ml" "$WORK/"
timeout 120 "$OCAMLOPT" -thread -I "$WORK" -o "$WORK/oracle" unix.cmxa threads.cmxa \
  "$WORK/pwlog.ml" "$WORK/json.ml" "$WORK/plugin_ocaml.ml" \
  "$WORK/plugin.ml" "$WORK/ai_freeform.ml" "$WORK/message.ml" \
  "$WORK/codemode_exec.ml" "$WORK/artifact_provider.ml" \
  "$WORK/catalog_fetch.ml" "$WORK/mime.ml" "$WORK/plugin_js.ml" \
  "$WORK/plugin_transform.ml" "$WORK/tool_loop.ml" \
  "$WORK/plugin_wiring.ml" "$WORK/plugin_wiring_oracle.ml" \
  > "$EVIDENCE/plugin_wiring_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -40 "$EVIDENCE/plugin_wiring_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$WORK/oracle" > "$EVIDENCE/plugin_wiring_ocaml.txt" 2> "$EVIDENCE/plugin_wiring_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/plugin_wiring_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/plugin_wiring_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/plugin_wiring_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/plugin_wiring_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/plugin_wiring_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/plugin_wiring_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/plugin_wiring_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/plugin_wiring_sla.txt" 2> "$EVIDENCE/plugin_wiring_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/plugin_wiring_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/plugin_wiring_sla.txt")"

if diff -u "$EVIDENCE/plugin_wiring_ocaml.txt" "$EVIDENCE/plugin_wiring_sla.txt" > "$EVIDENCE/plugin_wiring_diff.txt"; then
  echo "PASS plugin_wiring whole-mode differential: $(wc -l < "$EVIDENCE/plugin_wiring_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/plugin_wiring_verdict.txt"
else
  echo "FAIL plugin_wiring whole-mode differential" | tee "$EVIDENCE/plugin_wiring_verdict.txt"
  head -80 "$EVIDENCE/plugin_wiring_diff.txt"
  exit 1
fi
step "done"
