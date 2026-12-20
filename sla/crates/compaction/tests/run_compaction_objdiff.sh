#!/usr/bin/env bash
# compaction whole-mode differential. The oracle compiles the
# real lib/compaction.ml with lib/json.ml + lib/message.ml +
# lib/mime.ml (copies in oracle_src/) and verbatim extracts of
# Config (extra field only), Tui_util (utf8_length/prefix) and
# Provider_openai.json_to_string, and dumps settings / ceiling /
# estimate / message-text / checkpoint / split / prompt /
# transcript / plan / window results; the SLA harness mirrors
# it case for case. SLA side: dump-sa -> build-asm whole ->
# as/ld -> native run.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/compaction"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ae3-evidence-compaction}"
HOME_TC="${HOME_TC:-$HOME/workspace/toolchain142/usr}"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/sla-frontend/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-sa/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
for f in json message mime config tui_util provider_openai compaction; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_compaction.ml" "$WORK/"
timeout 300 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/mime.ml" \
  "$WORK/config.ml" "$WORK/tui_util.ml" \
  "$WORK/provider_openai.ml" "$WORK/compaction.ml" \
  "$WORK/oracle_compaction.ml" > "$EVIDENCE/compaction_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/compaction_oracle_build.log"; exit 1; }
timeout 300 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/compaction_ocaml.txt" 2> "$EVIDENCE/compaction_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/compaction_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/compaction_ocaml.txt")"

step "dump-sa"
timeout 300 "$TEST_SLA" --dump-sa "$CRATE/tests/compaction_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/compaction_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/compaction_dump.err"; exit 1; }
step "build-asm whole"
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/compaction_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/compaction_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 300 "$WORK/unit.bin" > "$EVIDENCE/compaction_sla.txt" 2> "$EVIDENCE/compaction_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/compaction_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/compaction_sla.txt")"

if diff -u "$EVIDENCE/compaction_ocaml.txt" "$EVIDENCE/compaction_sla.txt" > "$EVIDENCE/compaction_diff.txt"; then
  echo "PASS compaction whole-mode differential: $(wc -l < "$EVIDENCE/compaction_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/compaction_verdict.txt"
else
  echo "FAIL compaction whole-mode differential" | tee "$EVIDENCE/compaction_verdict.txt"
  head -60 "$EVIDENCE/compaction_diff.txt"
  exit 1
fi
step "done"
