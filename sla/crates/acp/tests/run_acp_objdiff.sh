#!/usr/bin/env bash
# acp whole native differential. The oracle drives the real
# lib/acp.ml with real lib/json.ml, lib/message.ml,
# lib/session.ml and lib/unicode_norm.ml under TZ=UTC0;
# permission/session_store/session_deep/sqlite_store/
# tool_patch/tool_edit/catalog_fetch are stub faces (verbatim
# extractions where behavior matters). The SLA harness mirrors
# the scenarios with injected host state. AG2 expansion: all
# unit functions are within the default 5000-instruction
# fn-size guard (999 fns, max <5000) and the unit is ~44MB
# (under the 64MiB SA source cap), so the native leg runs a
# single whole build-asm with SA defaults (SA_NO_INLINE=1,
# the whole-assembly caliber) -- no fn-size raise, no
# SA_MAX_SOURCE_BYTES raise, no chunk split. The whole
# build-asm step may exceed 120s; its timeout is 900s.
# ORACLE_ONLY=1 stops after the oracle leg; SKIP_NATIVE=1
# stops after dump-sa.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/acp"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ag2-evidence/acp-expand}"
HOME_TC="${HOME_TC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr}"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
# No crate-level raises: SA defaults apply (fn-size error
# 5000, source cap 64MiB).
mkdir -p "$EVIDENCE"
# Unit/chunks are ~82MB+: keep work in EVIDENCE, not /tmp tmpfs.
WORK="$(mktemp -d "$EVIDENCE/.work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/unicode_norm.ml" \
   "$REPO_ROOT/lib/message.ml" "$REPO_ROOT/lib/session.ml" \
   "$REPO_ROOT/lib/acp.ml" "$WORK/"
cp "$CRATE/tests/permission_stub.ml" "$WORK/permission.ml"
cp "$CRATE/tests/session_store_stub.ml" "$WORK/session_store.ml"
cp "$CRATE/tests/session_deep_stub.ml" "$WORK/session_deep.ml"
cp "$CRATE/tests/sqlite_store_stub.ml" "$WORK/sqlite_store.ml"
cp "$CRATE/tests/tool_edit_stub.ml" "$WORK/tool_edit.ml"
cp "$CRATE/tests/tool_patch_stub.ml" "$WORK/tool_patch.ml"
cp "$CRATE/tests/catalog_fetch_stub.ml" "$WORK/catalog_fetch.ml"
cp "$CRATE/tests/acp_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/unicode_norm.ml" "$WORK/message.ml" \
  "$WORK/session.ml" "$WORK/permission.ml" "$WORK/session_store.ml" \
  "$WORK/session_deep.ml" "$WORK/sqlite_store.ml" "$WORK/tool_edit.ml" \
  "$WORK/tool_patch.ml" "$WORK/catalog_fetch.ml" "$WORK/acp.ml" \
  "$WORK/acp_oracle.ml" \
  > "$EVIDENCE/acp_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/acp_oracle_build.log"; exit 1; }
TZ=UTC0 timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/acp_ocaml.txt" \
  2> "$EVIDENCE/acp_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/acp_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/acp_ocaml.txt")"
if [ "${ORACLE_ONLY:-0}" = "1" ]; then
  echo "ORACLE_ONLY: stopping after oracle leg (WIP, not PASS)"
  exit 0
fi

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/acp_harness.sla" \
  > "$EVIDENCE/acp_unit.sa" 2> "$EVIDENCE/acp_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/acp_dump.err"; exit 1; }
step "unit lines: $(wc -l < "$EVIDENCE/acp_unit.sa")"
if [ "${SKIP_NATIVE:-0}" = "1" ]; then
  echo "SKIP_NATIVE: oracle + dump-sa verified; native leg pending (WIP, not PASS)"
  exit 0
fi
python3 - "$EVIDENCE/acp_unit.sa" "$WORK/runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature (73097)",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" \
    2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm whole (single invocation, SA defaults)"
# Whole single build-asm of the full unit plus the generated
# runtime externs file; --object emits one .s per input.
# SA_NO_INLINE=1 is the whole-assembly caliber (fn-size
# guard counts pre-inline function sizes).
SA_NO_INLINE=1 timeout 900 "$SA" build-asm \
  "$EVIDENCE/acp_unit.sa" "$WORK/runtime.sa" \
  --object --out-dir "$WORK" \
  2> "$EVIDENCE/acp_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/acp_build.err"; exit 1; }
as -o "$WORK/acp_unit.o" "$WORK/acp_unit.s" \
  || { echo "ASSEMBLE FAILED unit"; exit 1; }
ld -o "$WORK/unit.bin" "$WORK/acp_unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/acp_sla.txt" 2> "$EVIDENCE/acp_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/acp_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/acp_sla.txt")"

if diff -u "$EVIDENCE/acp_ocaml.txt" "$EVIDENCE/acp_sla.txt" \
     > "$EVIDENCE/acp_diff.txt"; then
  echo "PASS acp whole native differential: $(wc -l < "$EVIDENCE/acp_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/acp_verdict.txt"
else
  echo "FAIL acp whole native differential" \
    | tee "$EVIDENCE/acp_verdict.txt"
  head -60 "$EVIDENCE/acp_diff.txt"
  exit 1
fi
step "done"
