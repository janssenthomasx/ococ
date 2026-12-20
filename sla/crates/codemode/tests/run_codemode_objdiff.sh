#!/usr/bin/env bash
# codemode object-mode differential. The oracle compiles the
# real lib/codemode.ml against oracle_src dependency copies
# (real lib/json.ml; Message.json type, Tui_util.utf8_* and
# Instructions.make_source verbatim slices) and dumps the full
# public surface; the SLA harness mirrors it case for case.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/codemode"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ae-evidence-codemode}"
OCAMLC="${OCAMLC:-/usr/bin/ocamlc}"
OCAMLRUN="${OCAMLRUN:-/usr/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$("$OCAMLC" -where)}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/bear-sa}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/"
cp "$CRATE/tests/oracle_codemode.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/tui_util.ml" \
  "$WORK/instructions.ml" "$WORK/codemode.ml" "$WORK/oracle_codemode.ml" > "$EVIDENCE/codemode_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/codemode_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/codemode_ocaml.txt" 2> "$EVIDENCE/codemode_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/codemode_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/codemode_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/codemode_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/codemode_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/codemode_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/codemode_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/codemode_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/codemode_sla.txt" 2> "$EVIDENCE/codemode_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/codemode_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/codemode_sla.txt")"

if diff -u "$EVIDENCE/codemode_ocaml.txt" "$EVIDENCE/codemode_sla.txt" > "$EVIDENCE/codemode_diff.txt"; then
  echo "PASS codemode object-mode differential: $(wc -l < "$EVIDENCE/codemode_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/codemode_verdict.txt"
else
  echo "FAIL codemode object-mode differential" | tee "$EVIDENCE/codemode_verdict.txt"
  head -60 "$EVIDENCE/codemode_diff.txt"
  exit 1
fi
step "done"
