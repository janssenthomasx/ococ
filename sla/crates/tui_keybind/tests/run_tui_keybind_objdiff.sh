#!/usr/bin/env bash
# tui_keybind object-mode differential: OCaml oracle vs SLA port compiled
# natively (dump-sa -> bear build-asm --object + runtime -> ld -> run).
# Seconds-level route; every step capped at 120s. Native run uses an
# unlimited stack (recursive-descent frames are aggregate-heavy).
# Exit 0 iff the two canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_keybind"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-m-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export OCAMLLIB="$HOME_TC/lib/ocaml"
export CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml"
export LD_LIBRARY_PATH="$HOME_TC/lib/x86_64-linux-gnu${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tui_keybind.ml" "$WORK/"
cp "$CRATE/tests/tui_keybind_oracle.ml" "$WORK/oracle.ml"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -o oracle unix.cma threads.cma json.ml tui_keybind.ml oracle.ml) \
  > "$EVIDENCE/tui_keybind_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_keybind_oracle_build.log"; exit 1; }
timeout 120 "$HOME_TC/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/tui_keybind_ocaml.txt" 2> "$EVIDENCE/tui_keybind_ocaml_stderr.txt" \
  || { echo "ORACLE RUN FAILED"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_keybind_ocaml.txt")"
if [ ! -s "$EVIDENCE/tui_keybind_ocaml.txt" ]; then echo "ORACLE EMPTY"; exit 1; fi

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_keybind_harness.sla" > "$WORK/tui_keybind.sa" 2> "$EVIDENCE/tui_keybind_dump.err" \
  || { echo "DUMP FAILED"; grep -v fn-size-guard "$EVIDENCE/tui_keybind_dump.err" | head -5; exit 1; }

python3 - "$WORK/tui_keybind.sa" "$WORK/tui_keybind_runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature", f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
rkey=$(sha256sum "$WORK/tui_keybind_runtime.sa" | cut -c1-16)h2g
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/tui_keybind_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/tui_keybind.sa" --object -o "$WORK/tui_keybind.s" 2> "$EVIDENCE/tui_keybind_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_keybind_build.err"; exit 1; }
as -o "$WORK/tui_keybind.o" "$WORK/tui_keybind.s" && ld -o "$WORK/tui_keybind.bin" "$WORK/tui_keybind.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/tui_keybind.bin" > "$EVIDENCE/tui_keybind_sla.txt" 2> "$EVIDENCE/tui_keybind_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_keybind_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_keybind_sla.txt")"
if [ ! -s "$EVIDENCE/tui_keybind_sla.txt" ]; then echo "SLA OUTPUT EMPTY"; exit 1; fi

if diff -u "$EVIDENCE/tui_keybind_ocaml.txt" "$EVIDENCE/tui_keybind_sla.txt" > "$EVIDENCE/tui_keybind_diff.txt"; then
  echo "PASS tui_keybind object-mode differential: $(wc -l < "$EVIDENCE/tui_keybind_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_keybind_verdict.txt"
else
  echo "FAIL tui_keybind object-mode differential" | tee "$EVIDENCE/tui_keybind_verdict.txt"
  head -40 "$EVIDENCE/tui_keybind_diff.txt"
  exit 1
fi
step "done"
