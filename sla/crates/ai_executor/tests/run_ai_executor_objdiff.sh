#!/usr/bin/env bash
# ai_executor object-mode differential. The oracle compiles the real
# lib/ai_executor.ml + lib/provider_error.ml + lib/json.ml with
# Provider_transport/Tui_util surfaces extracted verbatim (the real
# provider_transport pulls in the whole provider chain). The wall
# clock is pinned for retry_after_ms cases; handler/middleware/
# driver/connect are scripted identically on both sides.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/ai_executor"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-u-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/json.ml" "$CRATE/tests/oracle_src/provider_error.ml" "$CRATE/tests/oracle_src/provider_transport.ml" "$CRATE/tests/oracle_src/tui_util.ml" "$CRATE/tests/oracle_src/ai_executor.ml" "$WORK/"
cp "$CRATE/tests/oracle_ai_executor.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/provider_error.ml" "$WORK/provider_transport.ml" "$WORK/tui_util.ml" \
  "$WORK/ai_executor.ml" "$WORK/oracle_ai_executor.ml" > "$EVIDENCE/ai_executor_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/ai_executor_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ai_executor_ocaml.txt" 2> "$EVIDENCE/ai_executor_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/ai_executor_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/ai_executor_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/ai_executor_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/ai_executor_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/ai_executor_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/ai_executor_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/ai_executor_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/ai_executor_sla.txt" 2> "$EVIDENCE/ai_executor_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/ai_executor_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/ai_executor_sla.txt")"

if diff -u "$EVIDENCE/ai_executor_ocaml.txt" "$EVIDENCE/ai_executor_sla.txt" > "$EVIDENCE/ai_executor_diff.txt"; then
  echo "PASS ai_executor object-mode differential: $(wc -l < "$EVIDENCE/ai_executor_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/ai_executor_verdict.txt"
else
  echo "FAIL ai_executor object-mode differential" | tee "$EVIDENCE/ai_executor_verdict.txt"
  head -60 "$EVIDENCE/ai_executor_diff.txt"
  exit 1
fi
step "done"
