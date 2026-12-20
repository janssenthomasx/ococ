#!/usr/bin/env bash
# api_with object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object +
# runtime -> ld -> run). Seconds-level route: every step
# capped at 120s. Exit 0 iff canonical outputs are identical.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/api_with"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-r-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tool_updates.ml" "$REPO_ROOT/lib/ai_loop.ml" "$REPO_ROOT/lib/embedding.ml" "$REPO_ROOT/lib/api_with.ml" "$WORK/"
cp "$CRATE/tests/ai_http_runtime_stub.ml" "$WORK/ai_http_runtime.ml"
cp "$CRATE/tests/ai_request_transport_stub.ml" "$WORK/ai_request_transport.ml"
cp "$CRATE/tests/api_with_oracle.ml" "$WORK/main.ml"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/tool_updates.ml" "$WORK/ai_http_runtime.ml" "$WORK/ai_request_transport.ml" "$WORK/ai_loop.ml" "$WORK/embedding.ml" "$WORK/api_with.ml" "$WORK/main.ml" > "$EVIDENCE/api_with_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/api_with_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/api_with_ocaml.txt" 2> "$EVIDENCE/api_with_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/api_with_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/api_with_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/api_with_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/api_with_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/api_with_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/api_with_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/api_with_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/api_with_sla.txt" 2> "$EVIDENCE/api_with_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/api_with_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/api_with_sla.txt")"

if diff -u "$EVIDENCE/api_with_ocaml.txt" "$EVIDENCE/api_with_sla.txt" > "$EVIDENCE/api_with_diff.txt"; then
  echo "PASS api_with object-mode differential: $(wc -l < "$EVIDENCE/api_with_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/api_with_verdict.txt"
else
  echo "FAIL api_with object-mode differential" | tee "$EVIDENCE/api_with_verdict.txt"
  head -40 "$EVIDENCE/api_with_diff.txt"
  exit 1
fi
step "done"
