#!/usr/bin/env bash
# tui_input object-mode differential. The oracle drives the
# real lib/tui_input.ml + real lib/fuzzy.ml + real
# lib/fuzzy_accents.ml; Tui_util is the verbatim stub face
# (tui_util_stub.ml: decode/graphemes/wrap/line-range closure).
# Host surfaces (env, editor process, temp file) are real in
# the oracle (editor scripts under /tmp) and scripted into
# TiEditorHost in the SLA harness. Crate-level fn-size raise:
# 23 functions exceed the default 5000 instruction limit
# (max ti_step 107004, ti_history_move 23113; wide TiState
# copy expansion), so build-asm legs use
# --fn-size-error 150000 (acp precedent, relay 74991;
# sla/GAPS.md AD3-tui_input-4). Without the raise the native
# leg fails FnSizeLimitExceeded (rerun3 BUILD FAILED).
# Native leg pending bear SA rerun (WIP, not PASS).
set -u
FN_SIZE_ERROR="${FN_SIZE_ERROR:-150000}"
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_input"
# Tool locations are machine-specific: env override wins, the
# defaults probe the known layouts so the script runs unchanged
# on the runner (toolchain-ocaml-4.14.1) and locally
# (toolchain). The old defaults hard-coded one machine's
# ~/workspace/toolchain + ~/workspace/ocaml-sci-merge +
# ~/workspace/v_extends evidence dir, which do not exist on
# other machines and surfaced only as a late BUILD FAILED.
EVIDENCE="${EVIDENCE:-$REPO_ROOT/.tmp/tui_input-evidence}"
if [ -z "${HOME_TC:-}" ]; then
  for cand in "$HOME/workspace/toolchain-ocaml-4.14.1/root/usr" \
              "$HOME/workspace/toolchain/root/usr"; do
    if [ -x "$cand/bin/ocamlc.opt" ]; then HOME_TC="$cand"; break; fi
  done
  HOME_TC="${HOME_TC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr}"
fi
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
# test_sla / SA live in an ocaml-sci checkout whose directory
# name varies per machine; probe the known names next to $HOME
# and next to this repo, per tool.
probe_tool() { # $1 = path under _build/default, $2 = fallback
  for root in "$HOME/workspace/ocaml-sci-merge" \
              "$REPO_ROOT/../ocaml-sci-merge" \
              "$HOME/workspace/ocaml-sci" \
              "$REPO_ROOT/../ocaml-sci"; do
    if [ -x "$root/_build/default/$1" ]; then
      echo "$root/_build/default/$1"; return
    fi
  done
  echo "$2"
}
TEST_SLA="${TEST_SLA:-$(probe_tool test/test_sla.exe \
  "$HOME/workspace/ocaml-sci-merge/_build/default/test/test_sla.exe")}"
SA="${SA:-$(probe_tool bin/main.exe \
  "$HOME/workspace/ocaml-sci-merge/_build/default/bin/main.exe")}"
# Derive OCAMLLIB from the chosen ocamlc so an OCAMLC override
# does not silently pair with another toolchain's stdlib.
if [ -z "${OCAMLLIB:-}" ]; then
  ocaml_lib="$(dirname "$(dirname "$OCAMLC")")/lib/ocaml"
  if [ -d "$ocaml_lib" ]; then OCAMLLIB="$ocaml_lib";
  else OCAMLLIB="$HOME_TC/lib/ocaml"; fi
fi
export OCAMLLIB
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
# Preflight: name the missing tool and its env knob up front
# instead of failing deep in a leg with a bare BUILD FAILED.
# SA is only needed for the native leg, so it warns here and
# is re-checked before build-asm (SKIP_NATIVE=1 stops after
# the oracle + dump-sa legs).
missing=0
for tool in "OCAMLC:$OCAMLC" "OCAMLRUN:$OCAMLRUN" "TEST_SLA:$TEST_SLA"; do
  if [ ! -x "${tool#*:}" ]; then
    echo "MISSING TOOL ${tool%%:*}: ${tool#*:} (set ${tool%%:*} or HOME_TC)"
    missing=1
  fi
done
[ "$missing" -eq 0 ] || exit 1
if [ ! -x "$SA" ]; then
  echo "WARNING SA not found: $SA (set SA; native leg will fail)"
fi
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/fuzzy.ml" "$REPO_ROOT/lib/fuzzy_accents.ml" \
  "$REPO_ROOT/lib/tui_input.ml" "$WORK/"
cp "$CRATE/tests/tui_util_stub.ml" "$WORK/tui_util.ml"
cp "$CRATE/tests/tui_input_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma \
  "$WORK/tui_util.ml" "$WORK/fuzzy_accents.ml" "$WORK/fuzzy.ml" \
  "$WORK/tui_input.ml" "$WORK/tui_input_oracle.ml" \
  > "$EVIDENCE/tui_input_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_input_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_input_ocaml.txt" \
  2> "$EVIDENCE/tui_input_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_input_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_input_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_input_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/tui_input_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_input_dump.err"; exit 1; }
step "dump-sa lines: $(wc -l < "$WORK/unit.sa")"
if [ "${SKIP_NATIVE:-0}" = "1" ]; then
  echo "SKIP_NATIVE=1: oracle + dump-sa legs done, native leg not run"
  exit 0
fi
if [ ! -x "$SA" ]; then
  echo "MISSING TOOL SA: $SA (set SA to the bear SA main.exe)"
  exit 1
fi
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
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
# is ~255k SA lines; a single build-asm exceeded 3600s wall
# under multi-worker CPU contention (batch AD wall, cf.
# aisdk_native). Split the dumped unit into 8 function chunks
# (consts renamed per chunk, cross-chunk calls as @extern) and
# batch-build them; semantics unchanged.
mkdir -p "$WORK/chunks" "$WORK/chunkout"
python3 - "$WORK/unit.sa" "$WORK/chunks" 8 <<'PYEOF'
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
SA_NO_INLINE=1 timeout 3600 "$SA" --fn-size-error "$FN_SIZE_ERROR" build-asm \
  "$WORK/chunks/chunk0.sa" "$WORK/chunks/chunk1.sa" \
  "$WORK/chunks/chunk2.sa" "$WORK/chunks/chunk3.sa" \
  "$WORK/chunks/chunk4.sa" "$WORK/chunks/chunk5.sa" \
  "$WORK/chunks/chunk6.sa" "$WORK/chunks/chunk7.sa" \
  --object --jobs 4 --out-dir "$WORK/chunkout" \
  2> "$EVIDENCE/tui_input_build.err" \
  || { echo "BUILD FAILED (SA=$SA)"; tail -8 "$EVIDENCE/tui_input_build.err"; exit 1; }
for i in 0 1 2 3 4 5 6 7; do
  as -o "$WORK/chunkout/chunk$i.o" "$WORK/chunkout/chunk$i.s" \
    || { echo "ASSEMBLE FAILED chunk$i"; exit 1; }
done
ld -o "$WORK/unit.bin" "$WORK/chunkout"/chunk*.o "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/tui_input_sla.txt" 2> "$EVIDENCE/tui_input_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_input_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_input_sla.txt")"

if diff -u "$EVIDENCE/tui_input_ocaml.txt" "$EVIDENCE/tui_input_sla.txt" \
     > "$EVIDENCE/tui_input_diff.txt"; then
  echo "PASS tui_input object-mode differential: $(wc -l < "$EVIDENCE/tui_input_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/tui_input_verdict.txt"
else
  echo "FAIL tui_input object-mode differential" \
    | tee "$EVIDENCE/tui_input_verdict.txt"
  head -60 "$EVIDENCE/tui_input_diff.txt"
  exit 1
fi
step "done"
