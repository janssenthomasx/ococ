#!/usr/bin/env bash
# provider_zai_venice object-mode differential. The oracle drives
# the real lib/provider_zai_venice.ml and real lib/stream.ml over
# stub faces for the unported dependencies (message_stub.ml:
# Message.json verbatim; turn_stub.ml: event/native face +
# with_raw verbatim; provider_openai_stub.ml: verbatim JSON
# helpers, injected body/lower_message, scripted parser;
# provider_anthropic_stub.ml: injected body, verbatim sse_events
# framing branch). The SLA harness injects the same base bodies,
# payload lists and parser scripts (GAPS.md AD1-AD5).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_zai_venice"
EVIDENCE="${EVIDENCE:-$HOME/workspace/v_extends/ococ-ad/provider_zai_venice}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ocaml-sci-merge/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ocaml-sci-merge/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/sci}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/message_stub.ml" "$WORK/message.ml"
cp "$REPO_ROOT/lib/stream.ml" "$WORK/stream.ml"
cp "$CRATE/tests/turn_stub.ml" "$WORK/turn.ml"
cp "$CRATE/tests/provider_openai_stub.ml" "$WORK/provider_openai.ml"
cp "$CRATE/tests/provider_anthropic_stub.ml" "$WORK/provider_anthropic.ml"
cp "$REPO_ROOT/lib/provider_zai_venice.ml" "$WORK/"
cp "$CRATE/tests/provider_zai_venice_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  "$WORK/message.ml" "$WORK/stream.ml" "$WORK/turn.ml" \
  "$WORK/provider_openai.ml" "$WORK/provider_anthropic.ml" \
  "$WORK/provider_zai_venice.ml" \
  "$WORK/provider_zai_venice_oracle.ml" \
  > "$EVIDENCE/provider_zai_venice_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/provider_zai_venice_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_zai_venice_ocaml.txt" 2> "$EVIDENCE/provider_zai_venice_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_zai_venice_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_zai_venice_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_zai_venice_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_zai_venice_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_zai_venice_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/provider_zai_venice_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/provider_zai_venice_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/provider_zai_venice_sla.txt" 2> "$EVIDENCE/provider_zai_venice_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/provider_zai_venice_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_zai_venice_sla.txt")"

if diff -u "$EVIDENCE/provider_zai_venice_ocaml.txt" "$EVIDENCE/provider_zai_venice_sla.txt" > "$EVIDENCE/provider_zai_venice_diff.txt"; then
  echo "PASS provider_zai_venice object-mode differential: $(wc -l < "$EVIDENCE/provider_zai_venice_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_zai_venice_verdict.txt"
else
  echo "FAIL provider_zai_venice object-mode differential" | tee "$EVIDENCE/provider_zai_venice_verdict.txt"
  head -60 "$EVIDENCE/provider_zai_venice_diff.txt"
  exit 1
fi
step "done"
