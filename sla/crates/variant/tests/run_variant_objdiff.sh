#!/usr/bin/env bash
# Differential runner for variant: OCaml oracle (real lib
# json/message/codemode_path/variant + scripted-host driver)
# vs SLA harness, whole native route.
set -u
ROOT=$(cd "$(dirname "$0")/../../../.." && pwd)
CRATE="$ROOT/sla/crates/variant"
EVID="$HOME/workspace/goals/goal/hidden_files/ococ-port-aa2-evidence/variant"
WORK="$EVID/work"
rm -rf "$WORK"; mkdir -p "$WORK"
HOME_OCAML="$HOME/workspace/toolchain-ocaml-4.14.1"
source "$HOME_OCAML/env.sh"
export CAML_LD_LIBRARY_PATH="$HOME_OCAML/root/usr/lib/ocaml/stublibs:$CAML_LD_LIBRARY_PATH"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe"
SA="$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe"
export SA_STD_PATH="$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local"
set -e
cp "$ROOT/lib/json.ml" "$ROOT/lib/provider_packages.ml" "$ROOT/lib/variant.ml" "$WORK/"
cp "$CRATE/tests/oracle_variant.ml" "$WORK/"
( cd "$WORK" && ocamlc -thread -o oracle unix.cma threads.cma json.ml provider_packages.ml variant.ml oracle_variant.ml ) > "$WORK/oracle_build.log" 2>&1
( cd "$WORK" && timeout 60 ./oracle ) > "$EVID/variant_ocaml.txt" 2> "$WORK/oracle_run.log"
cd "$CRATE"
timeout 120 "$TEST_SLA" --dump-sa tests/variant_harness.sla > "$WORK/harness.sa" 2> "$WORK/dump_sa.err"
HARNESS_SA="$WORK/harness.sa"
timeout 120 "$SA" build-asm "$HARNESS_SA" --target x86_64 -o "$WORK/harness.s" > "$WORK/build_asm.log" 2>&1
sed -i 's/SA_HEAP_BYTES, [0-9]*/SA_HEAP_BYTES, 2000000000/' "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
( ulimit -s unlimited; timeout 60 "$WORK/harness" ) > "$EVID/variant_sla.txt" 2> "$WORK/harness_run.log"
if diff -u "$EVID/variant_ocaml.txt" "$EVID/variant_sla.txt" > "$EVID/variant.diff"; then
    echo "variant DIFF PASS ($(wc -l < "$EVID/variant_ocaml.txt") lines)"
else
    echo "variant DIFF FAIL"
    head -120 "$EVID/variant.diff"
    exit 1
fi
