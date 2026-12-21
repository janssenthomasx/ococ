#!/usr/bin/env bash
# migrations whole-mode differential: OCaml oracle (real
# lib/migrations.ml + lib/json.ml + lib/mime.ml against
# scripted faces for Sqlite_store / Credential / Message /
# Global_paths / Provider_bedrock and a scripted Unix/Sys
# over the Mig_fs fact table) vs SLA port compiled natively
# (dump-sa -> build-asm whole -> as/ld -> native run). Every
# step capped at 120s. Exit 0 iff canonical outputs are
# identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/migrations"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ai2-evidence/migrations}"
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
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/mime.ml" "$REPO_ROOT/lib/migrations.ml" "$WORK/"
cp "$CRATE/tests/faces/"*.ml "$WORK/"
cp "$CRATE/tests/migrations_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  "$WORK/mig_fs.ml" "$WORK/unix.ml" "$WORK/sys.ml" "$WORK/thread.ml" \
  "$WORK/json.ml" "$WORK/mime.ml" \
  "$WORK/sqlite_store.ml" "$WORK/credential.ml" "$WORK/message.ml" \
  "$WORK/global_paths.ml" "$WORK/provider_bedrock.ml" \
  "$WORK/migrations.ml" "$WORK/migrations_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
mkdir -p "$WORK/fsroot"
timeout 120 env MIG_FSROOT="$WORK/fsroot" "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/migrations_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -30 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -30 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS migrations whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL migrations whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -120 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
