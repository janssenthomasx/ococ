#!/usr/bin/env bash
# provider_anthropic object-mode differential. The oracle compiles
# the real lib/provider_anthropic.ml plus dependency surfaces
# (oracle_src: verbatim json/mime/provider_error/stream, narrow
# message/ai_freeform/turn/ai_core/effort_updates/provider_openai
# faces) and dumps constants, scrub/fit/binding predicates, betas,
# usage mapping, error classification, media/message lowering,
# request bodies (sampling, tools, thinking, context management,
# cache placement, held system/tool updates), the stream parser
# state machine and SSE framing.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_anthropic"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ococ-sla/evidence/provider_anthropic}"
OCAMLC="${OCAMLC:-$HOME/.opam/5.3.0/bin/ocamlc}"
OCAMLRUN="${OCAMLRUN:-$HOME/.opam/5.3.0/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ococ-sla/sla-frontend/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ococ-sla/bear-sa/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/ococ-sla/sci-std}"
export TMPDIR="${TMPDIR:-$HOME/workspace/tmpdir}"
# The merged unit (this crate plus turn/stream/provider_error/
# message imports) exceeds bear-sa's default 64MiB source cap.
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-268435456}"
mkdir -p "$EVIDENCE" "$TMPDIR"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE"/tests/oracle_src/*.ml "$WORK/"
cp "$CRATE/tests/oracle_provider_anthropic.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma str.cma threads.cma \
  "$WORK/message.ml" "$WORK/json.ml" "$WORK/mime.ml" "$WORK/ai_freeform.ml" \
  "$WORK/provider_error.ml" "$WORK/stream.ml" "$WORK/turn.ml" \
  "$WORK/ai_core.ml" "$WORK/effort_updates.ml" "$WORK/provider_openai.ml" \
  "$WORK/provider_anthropic.ml" "$WORK/oracle_provider_anthropic.ml" > "$EVIDENCE/provider_anthropic_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/provider_anthropic_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_anthropic_ocaml.txt" 2> "$EVIDENCE/provider_anthropic_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_anthropic_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_anthropic_ocaml.txt")"

step "dump-sa"
timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_anthropic_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_anthropic_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_anthropic_dump.err"; exit 1; }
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
  timeout 180 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/provider_anthropic_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/provider_anthropic_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/provider_anthropic_sla.txt" 2> "$EVIDENCE/provider_anthropic_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/provider_anthropic_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_anthropic_sla.txt")"

if diff -u "$EVIDENCE/provider_anthropic_ocaml.txt" "$EVIDENCE/provider_anthropic_sla.txt" > "$EVIDENCE/provider_anthropic_diff.txt"; then
  echo "PASS provider_anthropic object-mode differential: $(wc -l < "$EVIDENCE/provider_anthropic_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_anthropic_verdict.txt"
else
  echo "FAIL provider_anthropic object-mode differential" | tee "$EVIDENCE/provider_anthropic_verdict.txt"
  head -80 "$EVIDENCE/provider_anthropic_diff.txt"
  exit 1
fi
step "done"
