#!/usr/bin/env bash
# tui_graphics object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_graphics"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-k-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/tui_graphics.ml" "$WORK/tui_graphics.ml"
cp "$CRATE/tests/tui_graphics_oracle.ml" "$WORK/tui_graphics_oracle.ml"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -I "$WORK" -o oracle unix.cma threads.cma tui_graphics.ml tui_graphics_oracle.ml) \
  > "$EVIDENCE/tui_graphics_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_graphics_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_graphics_ocaml.txt" 2> "$EVIDENCE/tui_graphics_exn_evidence.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_graphics_exn_evidence.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_graphics_ocaml.txt")"

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_graphics_harness.sla" > "$WORK/tui_graphics.sa" 2> "$EVIDENCE/tui_graphics_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_graphics_dump.err"; exit 1; }

python3 - "$WORK/tui_graphics.sa" "$WORK/tui_graphics_runtime.sa" <<'PY'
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
rkey=$(sha256sum "$WORK/tui_graphics_runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/tui_graphics_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/tui_graphics.sa" --object -o "$WORK/tui_graphics.s" 2> "$EVIDENCE/tui_graphics_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_graphics_build.err"; exit 1; }
as -o "$WORK/tui_graphics.o" "$WORK/tui_graphics.s" && ld -o "$WORK/tui_graphics.bin" "$WORK/tui_graphics.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
timeout 120 "$WORK/tui_graphics.bin" > "$EVIDENCE/tui_graphics_sla.txt" 2> "$EVIDENCE/tui_graphics_run.err" \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_graphics_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_graphics_sla.txt")"

if diff -u "$EVIDENCE/tui_graphics_ocaml.txt" "$EVIDENCE/tui_graphics_sla.txt" > "$EVIDENCE/tui_graphics_diff.txt"; then
  echo "PASS tui_graphics object-mode differential: $(wc -l < "$EVIDENCE/tui_graphics_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_graphics_verdict.txt"
else
  echo "FAIL tui_graphics object-mode differential" | tee "$EVIDENCE/tui_graphics_verdict.txt"
  head -40 "$EVIDENCE/tui_graphics_diff.txt"
  exit 1
fi
step "done"
