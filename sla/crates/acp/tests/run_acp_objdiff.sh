#!/usr/bin/env bash
# acp object-mode differential. The oracle drives the real
# lib/acp.ml with real lib/json.ml, lib/message.ml,
# lib/session.ml and lib/unicode_norm.ml under TZ=UTC0;
# permission/session_store/session_deep/sqlite_store/
# tool_patch/tool_edit/catalog_fetch are stub faces (verbatim
# extractions where behavior matters). The SLA harness mirrors
# the scenarios with injected host state. Crate-level fn-size
# raise per xiaomao ruling relay 74991 (GAPS AD4-acp-4):
# --fn-size-error 150000 (max h_history_messages 119210 of 103
# functions over the default 5000) and SA_MAX_SOURCE_BYTES
# 536870912 (unit ~82MB over the 64MiB cap); representation
# rework is deferred. The native leg and any self-check leg
# (interp: SA --fn-size-error 150000 run acp_unit.sa with the
# same SA_MAX_SOURCE_BYTES) must use exactly these limits, and
# the rerun (bear SA) must apply the same raise. Native leg
# has not been run yet (WIP, not PASS). ORACLE_ONLY=1 stops
# after the oracle leg; SKIP_NATIVE=1 stops after dump-sa.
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
# Crate-level limits (relay 74991, GAPS AD4-acp-4): same values
# for the native leg, self-check legs and the bear-SA rerun.
FN_SIZE_ERROR="${FN_SIZE_ERROR:-150000}"
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-536870912}"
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
  echo "SKIP_NATIVE: oracle + dump-sa verified; native leg pending bear SA rerun with --fn-size-error $FN_SIZE_ERROR SA_MAX_SOURCE_BYTES=$SA_MAX_SOURCE_BYTES (WIP, not PASS)"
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
  timeout 120 "$SA" --fn-size-error "$FN_SIZE_ERROR" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" \
    2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object (8 chunks, jobs 4)"
# The merge SA emit is quadratic in function size and this unit
# is ~2.2M SA lines; a single build-asm exceeded 3600s wall
# under multi-worker CPU contention (batch AD wall, cf.
# aisdk_native). Split the dumped unit into 8 function chunks
# (consts renamed per chunk, cross-chunk calls as @extern) and
# batch-build them; semantics unchanged.
mkdir -p "$WORK/chunks" "$WORK/chunkout"
python3 - "$EVIDENCE/acp_unit.sa" "$WORK/chunks" 8 <<'PYEOF'
import re, sys, os
src_path, outdir, nchunks = sys.argv[1], sys.argv[2], int(sys.argv[3])
lines = open(src_path).read().splitlines()
consts, externs, funcs = [], [], []
cur = None
for line in lines:
    if line.startswith('@const '):
        consts.append(line); cur = None
    elif line.startswith('@extern '):
        externs.append(line); cur = None
    elif line.startswith('@') and '(' in line:
        name = line[1:line.index('(')]
        cur = [name, line, [line]]
        funcs.append(cur)
    elif cur is not None:
        cur[2].append(line)
chunks = [[] for _ in range(nchunks)]
sizes = [0]*nchunks
for f in sorted(funcs, key=lambda f: -len(f[2])):
    i = min(range(nchunks), key=lambda k: sizes[k])
    chunks[i].append(f); sizes[i] += len(f[2])
all_names = {f[0]: f[1] for f in funcs}
os.makedirs(outdir, exist_ok=True)
for ci, chunk in enumerate(chunks):
    local = {f[0] for f in chunk}
    out = ['// generated by ocaml-sci sla frontend unit 7 (sla -> sa)']
    for c in consts:
        out.append(re.sub(r'SLA_STR_(\d+)', r'SLA_STR_C%d_\1' % ci, c))
    out.append('')
    out.extend(externs)
    for name, sig in all_names.items():
        if name not in local:
            ext = '@extern ' + sig[1:]
            if ext.endswith(':'): ext = ext[:-1]
            out.append(ext)
    for name, sig, body in chunk:
        for line in body:
            out.append(re.sub(r'SLA_STR_(\d+)', r'SLA_STR_C%d_\1' % ci, line))
    open(os.path.join(outdir, 'chunk%d.sa' % ci), 'w').write('\n'.join(out)+'\n')
PYEOF
SA_NO_INLINE=1 timeout 120 "$SA" --fn-size-error "$FN_SIZE_ERROR" build-asm \
  "$WORK/chunks/chunk0.sa" "$WORK/chunks/chunk1.sa" \
  "$WORK/chunks/chunk2.sa" "$WORK/chunks/chunk3.sa" \
  "$WORK/chunks/chunk4.sa" "$WORK/chunks/chunk5.sa" \
  "$WORK/chunks/chunk6.sa" "$WORK/chunks/chunk7.sa" \
  --object --jobs 4 --out-dir "$WORK/chunkout" \
  2> "$EVIDENCE/acp_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/acp_build.err"; exit 1; }
for i in 0 1 2 3 4 5 6 7; do
  as -o "$WORK/chunkout/chunk$i.o" "$WORK/chunkout/chunk$i.s" \
    || { echo "ASSEMBLE FAILED chunk$i"; exit 1; }
done
ld -o "$WORK/unit.bin" "$WORK/chunkout"/chunk*.o "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/acp_sla.txt" 2> "$EVIDENCE/acp_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/acp_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/acp_sla.txt")"

if diff -u "$EVIDENCE/acp_ocaml.txt" "$EVIDENCE/acp_sla.txt" \
     > "$EVIDENCE/acp_diff.txt"; then
  echo "PASS acp object-mode differential: $(wc -l < "$EVIDENCE/acp_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/acp_verdict.txt"
else
  echo "FAIL acp object-mode differential" \
    | tee "$EVIDENCE/acp_verdict.txt"
  head -60 "$EVIDENCE/acp_diff.txt"
  exit 1
fi
step "done"
