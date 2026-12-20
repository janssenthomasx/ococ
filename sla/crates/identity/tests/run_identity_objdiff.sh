#!/usr/bin/env bash
# identity whole-mode differential: OCaml oracle (real
# lib/identity.ml against scripted Oauth_exec/Mcp_remote
# doubles whose pure parts are copied verbatim, plus real
# command execution) vs the SLA port compiled natively
# (dump-sa -> bear build-asm whole -> as/ld -> run).
# Seconds-level: every step capped at 120s (the oracle's
# 60s command-timeout case dominates its runtime).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/identity"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/identity}"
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
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$REPO_ROOT/lib/message.ml" "$WORK/"
cp "$REPO_ROOT/lib/credential.ml" "$WORK/"
cp "$REPO_ROOT/lib/oauth_page.ml" "$WORK/"
cp "$REPO_ROOT/lib/identity.ml" "$WORK/"
cp "$CRATE/tests/mcp_remote_double.ml" "$WORK/mcp_remote.ml"
cp "$CRATE/tests/oauth_exec_double.ml" "$WORK/oauth_exec.ml"
cp "$CRATE/tests/identity_oracle.ml" "$WORK/"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -o oracle unix.cma threads.cma \
  json.ml message.ml credential.ml oauth_page.ml mcp_remote.ml \
  oauth_exec.ml identity.ml identity_oracle.ml) > "$EVIDENCE/identity_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/identity_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$OCAMLRUN" oracle > "$EVIDENCE/identity_ocaml.txt" 2> "$EVIDENCE/identity_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/identity_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/identity_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/identity_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/identity_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/identity_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/identity_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/identity_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/identity_sla.txt" 2> "$EVIDENCE/identity_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/identity_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/identity_sla.txt")"

if diff -u "$EVIDENCE/identity_ocaml.txt" "$EVIDENCE/identity_sla.txt" > "$EVIDENCE/identity_diff.txt"; then
  echo "PASS identity whole-mode differential: $(wc -l < "$EVIDENCE/identity_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/identity_verdict.txt"
else
  echo "FAIL identity whole-mode differential" | tee "$EVIDENCE/identity_verdict.txt"
  head -60 "$EVIDENCE/identity_diff.txt"
  exit 1
fi
step "done"
