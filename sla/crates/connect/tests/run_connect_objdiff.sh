#!/usr/bin/env bash
# connect whole-mode differential. The oracle runs the
# real lib/connect.ml (+ real lib/auth_login.ml,
# lib/auth_models.ml, lib/json.ml, lib/provider_plugins.ml,
# lib/tui_util.ml; mirror stubs for Credential, Fuzzy,
# Models_catalog, Tui_theme, Tui_dialog, Tui). The SLA
# side ports connect with the unported dependency surfaces
# mirrored locally (G280-G284).
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/connect"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ac2-evidence/connect}"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/auth_models.ml" \
  "$REPO_ROOT/lib/auth_login.ml" "$REPO_ROOT/lib/provider_plugins.ml" \
  "$REPO_ROOT/lib/tui_util.ml" "$REPO_ROOT/lib/connect.ml" "$WORK/"
cp "$CRATE/tests/credential_stub.ml" "$WORK/credential.ml"
cp "$CRATE/tests/fuzzy_stub.ml" "$WORK/fuzzy.ml"
cp "$CRATE/tests/models_catalog_stub.ml" "$WORK/models_catalog.ml"
cp "$CRATE/tests/tui_theme_stub.ml" "$WORK/tui_theme.ml"
cp "$CRATE/tests/tui_dialog_stub.ml" "$WORK/tui_dialog.ml"
cp "$CRATE/tests/tui_stub.ml" "$WORK/tui.ml"
cp "$CRATE/tests/connect_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/credential.ml" "$WORK/fuzzy.ml" \
  "$WORK/auth_models.ml" "$WORK/auth_login.ml" "$WORK/models_catalog.ml" \
  "$WORK/provider_plugins.ml" "$WORK/tui_util.ml" "$WORK/tui_theme.ml" \
  "$WORK/tui_dialog.ml" "$WORK/tui.ml" "$WORK/connect.ml" \
  "$WORK/connect_oracle.ml" \
  > "$EVIDENCE/connect_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/connect_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 env -u GITLAB_INSTANCE_URL "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/connect_ocaml.txt" 2> "$EVIDENCE/connect_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/connect_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/connect_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/connect_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/connect_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/connect_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/connect_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/connect_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/connect_sla.txt" 2> "$EVIDENCE/connect_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/connect_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/connect_sla.txt")"

if diff -u "$EVIDENCE/connect_ocaml.txt" "$EVIDENCE/connect_sla.txt" > "$EVIDENCE/connect_diff.txt"; then
  echo "PASS connect whole-mode differential: $(wc -l < "$EVIDENCE/connect_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/connect_verdict.txt"
else
  echo "FAIL connect whole-mode differential" | tee "$EVIDENCE/connect_verdict.txt"
  head -80 "$EVIDENCE/connect_diff.txt"
  exit 1
fi
step "done"
