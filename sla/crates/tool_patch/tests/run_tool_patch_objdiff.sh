#!/usr/bin/env bash
# tool_patch whole-mode differential: OCaml oracle (real
# lib/tool_patch.ml + Tool_edit/Tool_read/File_access/
# File_mutation/Unicode_norm/Mime, run unprivileged so chmod
# permission arms are real) vs SLA port compiled natively
# (dump-sa -> bear build-asm whole -> as/ld -> run).
# Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_patch"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ab2-evidence/tool_patch}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work-tool_patch"
rm -rf "$WORK"; mkdir -p "$WORK"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "regenerate cases"
timeout 120 python3 "$CRATE/tests/gen_cases.py" > "$EVIDENCE/tool_patch_gen.log" 2>&1 \
  || { echo "GEN FAILED"; tail -20 "$EVIDENCE/tool_patch_gen.log"; exit 1; }

step "build oracle"
for f in unicode_norm mime file_access file_mutation tool_read tool_edit tool_patch; do
  cp "$REPO_ROOT/lib/$f.ml" "$WORK/"
done
cp "$CRATE/tests/tool_patch_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/unicode_norm.ml" "$WORK/mime.ml" "$WORK/file_access.ml" "$WORK/file_mutation.ml" \
  "$WORK/tool_read.ml" "$WORK/tool_edit.ml" "$WORK/tool_patch.ml" "$WORK/tool_patch_oracle.ml" \
  > "$EVIDENCE/tool_patch_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/tool_patch_oracle_build.log"; exit 1; }

step "run oracle (unprivileged)"
rm -rf /tmp/tp_ab2_root
mkdir -p /tmp/tp_ab2_root/home
chmod 777 /tmp/tp_ab2_root /tmp/tp_ab2_root/home
# nobody cannot traverse $HOME; stage ocamlrun + stublibs in /tmp.
mkdir -p /tmp/tp_ab2_toolchain/stublibs
cp "$OCAMLRUN" /tmp/tp_ab2_toolchain/ocamlrun
cp "$OCAMLLIB"/stublibs/*.so /tmp/tp_ab2_toolchain/stublibs/
cp "$WORK/oracle" /tmp/tp_ab2_toolchain/oracle
chmod 755 /tmp/tp_ab2_toolchain /tmp/tp_ab2_toolchain/stublibs /tmp/tp_ab2_toolchain/ocamlrun /tmp/tp_ab2_toolchain/oracle
chmod 644 /tmp/tp_ab2_toolchain/stublibs/*.so
(umask 022; timeout 120 setpriv --reuid=nobody --regid=nogroup --clear-groups \
  env HOME=/tmp/tp_ab2_root/home CAML_LD_LIBRARY_PATH=/tmp/tp_ab2_toolchain/stublibs \
  /tmp/tp_ab2_toolchain/ocamlrun /tmp/tp_ab2_toolchain/oracle > "$EVIDENCE/tool_patch_ocaml.txt" 2> "$EVIDENCE/tool_patch_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -20 "$EVIDENCE/tool_patch_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_patch_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_patch_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_patch_dump.err" \
  || { echo "DUMP FAILED"; tail -30 "$EVIDENCE/tool_patch_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tool_patch_build.err" \
  || { echo "BUILD FAILED"; tail -30 "$EVIDENCE/tool_patch_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2100000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tool_patch_sla.txt" 2> "$EVIDENCE/tool_patch_run.err") \
  || { echo "RUN FAILED"; tail -20 "$EVIDENCE/tool_patch_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_patch_sla.txt")"

if diff -u "$EVIDENCE/tool_patch_ocaml.txt" "$EVIDENCE/tool_patch_sla.txt" > "$EVIDENCE/tool_patch_diff.txt"; then
  echo "PASS tool_patch whole-mode differential: $(wc -l < "$EVIDENCE/tool_patch_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tool_patch_verdict.txt"
else
  echo "FAIL tool_patch whole-mode differential" | tee "$EVIDENCE/tool_patch_verdict.txt"
  head -80 "$EVIDENCE/tool_patch_diff.txt"
  exit 1
fi
step "done"
