#!/usr/bin/env bash
# provider_alibaba object-mode differential. The oracle
# drives the real lib/provider_alibaba.ml against mirror
# stubs for the unported dependencies (Provider_openai /
# Provider_anthropic / Provider_responses / Ai_core /
# Stream / Turn / Message, tests/stubs/): type shapes
# verbatim where Alibaba reaches them, small JSON helpers
# verbatim, protocol engines as deterministic encodings of
# every forwarded input. The SLA side ports
# provider_alibaba.ml plus the same mirrors (po_/pan_/pr_/
# pa_stream_/pa_turn_ helpers). Floats compare by exact
# bits. See GAPS.md AD1-AD4 for the caliber limits.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_alibaba"
EVIDENCE="${EVIDENCE:-$HOME/workspace/v_extends/ococ-ad/provider_alibaba}"
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ocaml-sci-merge/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ocaml-sci-merge/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/sci_local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/stubs/message.ml" "$CRATE/tests/stubs/ai_core.ml" \
   "$CRATE/tests/stubs/stream.ml" "$CRATE/tests/stubs/turn.ml" \
   "$CRATE/tests/stubs/provider_openai.ml" \
   "$CRATE/tests/stubs/provider_anthropic.ml" \
   "$CRATE/tests/stubs/provider_responses.ml" \
   "$REPO_ROOT/lib/provider_alibaba.ml" \
   "$CRATE/tests/provider_alibaba_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  "$WORK/message.ml" "$WORK/ai_core.ml" "$WORK/stream.ml" \
  "$WORK/turn.ml" "$WORK/provider_openai.ml" \
  "$WORK/provider_anthropic.ml" "$WORK/provider_responses.ml" \
  "$WORK/provider_alibaba.ml" "$WORK/provider_alibaba_oracle.ml" \
  > "$EVIDENCE/provider_alibaba_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/provider_alibaba_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_alibaba_ocaml.txt" 2> "$EVIDENCE/provider_alibaba_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_alibaba_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_alibaba_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_alibaba_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_alibaba_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_alibaba_dump.err"; exit 1; }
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
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
# unit is ~610k SA lines (protocol mirrors);
# leaf inlining expansion makes build-asm exceed the
# 120s caliber on a shared 1.5-CPU VM, so disable it
# (semantics unchanged) and allow 1800s.
SA_NO_INLINE=1 timeout 1800 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/provider_alibaba_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/provider_alibaba_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/provider_alibaba_sla.txt" 2> "$EVIDENCE/provider_alibaba_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/provider_alibaba_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_alibaba_sla.txt")"

if diff -u "$EVIDENCE/provider_alibaba_ocaml.txt" "$EVIDENCE/provider_alibaba_sla.txt" > "$EVIDENCE/provider_alibaba_diff.txt"; then
  echo "PASS provider_alibaba object-mode differential: $(wc -l < "$EVIDENCE/provider_alibaba_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_alibaba_verdict.txt"
else
  echo "FAIL provider_alibaba object-mode differential" | tee "$EVIDENCE/provider_alibaba_verdict.txt"
  head -60 "$EVIDENCE/provider_alibaba_diff.txt"
  exit 1
fi
step "done"
