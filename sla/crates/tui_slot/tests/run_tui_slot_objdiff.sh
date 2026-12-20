#!/usr/bin/env bash
# tui_slot object-mode differential: OCaml oracle vs SLA port compiled
# natively (dump-sa -> bear build-asm --object + runtime -> ld -> run).
# Seconds-level route; every step capped at 120s. Exit 0 iff the two
# canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_slot"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-sla-slice3-evidence/tui_slot}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlopt.opt}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "generate cases"
python3 "$CRATE/tests/gen_tui_slot_cases.py" > "$EVIDENCE/tui_slot_gen.log" 2>&1 \
  || { echo "CASE GENERATION FAILED"; tail -20 "$EVIDENCE/tui_slot_gen.log"; exit 1; }

step "build oracle"
cp "$REPO_ROOT/lib/tui_slot.ml" "$WORK/tui_slot.ml"
cp "$CRATE/tests/tui_slot_cases.ml" "$WORK/tui_slot_cases.ml"
cp "$CRATE/tests/tui_slot_oracle.ml" "$WORK/tui_slot_oracle.ml"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -I "$WORK" tui_slot.ml tui_slot_cases.ml tui_slot_oracle.ml -o oracle) \
  > "$EVIDENCE/tui_slot_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_slot_oracle_build.log"; exit 1; }
"$WORK/oracle" > "$EVIDENCE/tui_slot_oracle.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/tui_slot_oracle.txt")"

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_slot_harness.sla" > "$WORK/tui_slot.sa" 2> "$EVIDENCE/tui_slot_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_slot_dump.err"; exit 1; }

python3 - "$WORK/tui_slot.sa" "$WORK/tui_slot_runtime.sa" <<'PY'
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
PY
rkey=$(sha256sum "$WORK/tui_slot_runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/tui_slot_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/tui_slot.sa" --object -o "$WORK/tui_slot.s" 2> "$EVIDENCE/tui_slot_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_slot_build.err"; exit 1; }
as -o "$WORK/tui_slot.o" "$WORK/tui_slot.s" && ld -o "$WORK/tui_slot.bin" "$WORK/tui_slot.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
timeout 120 "$WORK/tui_slot.bin" > "$EVIDENCE/tui_slot_sla.txt" 2> "$EVIDENCE/tui_slot_run.err" \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_slot_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_slot_sla.txt")"

if diff -u "$EVIDENCE/tui_slot_oracle.txt" "$EVIDENCE/tui_slot_sla.txt" > "$EVIDENCE/tui_slot_diff.txt"; then
  echo "PASS tui_slot object-mode differential: $(wc -l < "$EVIDENCE/tui_slot_oracle.txt") lines, 0 diff" | tee "$EVIDENCE/tui_slot_verdict.txt"
else
  echo "FAIL tui_slot object-mode differential" | tee "$EVIDENCE/tui_slot_verdict.txt"
  head -40 "$EVIDENCE/tui_slot_diff.txt"
  exit 1
fi
step "done"
