#!/usr/bin/env bash
# Native differential for the machine_link SLA crate (AH2).
# WHOLE=1 route: dump-sa -> build-asm whole -> as/ld -> native run,
# diffed against the OCaml oracle (real lib/machine_link.ml +
# oracle_src stubs, real threads/socketpairs/temp dirs/sqlite3/
# openssl). WORK and TMPDIR live under the evidence dir.
set -u
REPO="${REPO:-$(cd "$(dirname "$0")/../../../.." && pwd)}"
CRATE="$REPO/sla/crates/machine_link"
EV="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ah2-evidence/machine_link}"
WORK="$EV/work/objdiff"
source "$HOME/workspace/toolchain-ocaml-4.14.1/env.sh" 2>/dev/null || true
HOME_TC="${HOME_TC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr}"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"; OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export TMPDIR="$EV/tmp"
export CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs"
mkdir -p "$WORK" "$TMPDIR" "$WORK/fix"
t0=$(date +%s); step() { echo "[$(date +%T)] machine_link $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
cd "$REPO" || exit 1

# oracle build: real lib files + oracle_src stubs + oracle main
step "oracle build"
rm -f "$WORK"/*.cmi "$WORK"/*.cmo "$WORK"/oracle
cp lib/json.ml lib/x25519.ml lib/machine_link.ml "$WORK/"
cp "$CRATE/tests/oracle_src/provider_bedrock.ml" \
   "$CRATE/tests/oracle_src/http_server.ml" \
   "$CRATE/tests/oracle_src/sqlite_store.ml" "$WORK/"
cp "$CRATE/tests/machine_link_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/x25519.ml" "$WORK/provider_bedrock.ml" \
  "$WORK/http_server.ml" "$WORK/sqlite_store.ml" \
  "$WORK/machine_link.ml" "$WORK/machine_link_oracle.ml" \
  > "$EV/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EV/oracle_build.log"; exit 1; }

step "oracle run"
# oracle prints progress per case; pure-OCaml AES-GCM in bytecode
# costs ~12s per 65KB roundtrip, so allow 240s with output flowing
FIXDIR="$WORK/fix" timeout 1200 "$OCAMLRUN" "$WORK/oracle" \
  > "$EV/oracle.txt" 2> "$EV/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -20 "$EV/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EV/oracle.txt")"

# sla native
step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/machine_link_harness.sla" \
  > "$WORK/unit.sa" 2> "$EV/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EV/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EV/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EV/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
timeout 300 "$WORK/unit.bin" > "$EV/sla.txt" 2> "$EV/sla_err.log" \
  || { echo "NATIVE RUN FAILED rc=$?"; tail -20 "$EV/sla_err.log"; exit 1; }
step "sla lines: $(wc -l < "$EV/sla.txt")"

if diff -u "$EV/oracle.txt" "$EV/sla.txt" > "$EV/diff.txt"; then
  echo "DIFF 0 ($(wc -l < "$EV/oracle.txt") lines)" | tee "$EV/verdict.txt"
else
  echo "DIFF NONZERO" | tee "$EV/verdict.txt"
  head -100 "$EV/diff.txt"
  exit 1
fi
