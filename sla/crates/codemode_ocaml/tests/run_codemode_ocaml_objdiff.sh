#!/usr/bin/env bash
# Differential runner for codemode_ocaml: OCaml oracle (real lib
# json/message/codemode_path/codemode_ocaml + scripted-host driver)
# vs SLA harness, whole native route.
set -u
ROOT=$(cd "$(dirname "$0")/../../../.." && pwd)
CRATE="$ROOT/sla/crates/codemode_ocaml"
EVID="$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/codemode_ocaml"
WORK="$EVID/work"
rm -rf "$WORK"; mkdir -p "$WORK"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
source "$HOME_OCAML/env.sh"
export CAML_LD_LIBRARY_PATH="$HOME_OCAML/root/usr/lib/ocaml/stublibs:$CAML_LD_LIBRARY_PATH"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
set -e
cp "$ROOT/lib/json.ml" "$ROOT/lib/message.ml" "$ROOT/lib/codemode_path.ml" "$ROOT/lib/codemode_ocaml.ml" "$WORK/"
cp "$CRATE/tests/oracle_codemode_ocaml.ml" "$WORK/"
( cd "$WORK" && ocamlc -thread -o oracle unix.cma threads.cma json.ml message.ml codemode_path.ml codemode_ocaml.ml oracle_codemode_ocaml.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 ./oracle ) > "$EVID/codemode_ocaml_ocaml.txt" 2> "$WORK/oracle_run.log"
cd "$CRATE"
timeout 120 "$TEST_SLA" --dump-sa tests/codemode_ocaml_harness.sla > "$WORK/harness.sa" 2> "$WORK/dump_sa.err"
HARNESS_SA="$WORK/harness.sa"
timeout 120 "$SA" build-asm "$HARNESS_SA" --target x86_64 -o "$WORK/harness.s" > "$WORK/build_asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$EVID/codemode_ocaml_sla.txt" 2> "$WORK/harness_run.log"
if diff -u "$EVID/codemode_ocaml_ocaml.txt" "$EVID/codemode_ocaml_sla.txt" > "$EVID/codemode_ocaml.diff"; then
    echo "codemode_ocaml DIFF PASS ($(wc -l < "$EVID/codemode_ocaml_ocaml.txt") lines)"
else
    echo "codemode_ocaml DIFF FAIL"
    head -120 "$EVID/codemode_ocaml.diff"
    exit 1
fi
