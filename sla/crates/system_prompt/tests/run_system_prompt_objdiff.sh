#!/usr/bin/env bash
# system_prompt object-mode differential. The oracle compiles
# the real lib/system_prompt.ml against the Json/Instructions
# faces in tests/oracle_src/ and dumps canonical lines for
# every prompt constant, render/optimize rule, date/platform
# mapping, ancestor walk (temp fixture tree), builtin source
# transition, and codemode catalog case.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/system_prompt"
<<<<<<< HEAD
<<<<<<< HEAD
=======
>>>>>>> 8493422 (system_prompt: AA fix round, objdiff 238 lines 0 diff)
EVIDENCE="${EVIDENCE:-$CRATE/tests/evidence}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/OCAMLC/
# OCAMLRUN/SA_STD_PATH), then sibling toolchain trees next to
# this repo, then PATH. No machine-specific absolute defaults.
SIBLING="$(dirname "$REPO_ROOT")"
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="${OCAMLC:-ocamlc}"
OCAMLRUN="${OCAMLRUN:-ocamlrun}"
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
<<<<<<< HEAD
=======
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-aa-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
>>>>>>> 689d5c6 (system_prompt: SLA port text (batch AA), differential pending lead rerun)
=======
>>>>>>> 8493422 (system_prompt: AA fix round, objdiff 238 lines 0 diff)
export TZ="${TZ:-UTC0}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/json.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/instructions.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/system_prompt.ml" "$WORK/"
cp "$CRATE/tests/oracle_system_prompt.ml" "$WORK/"
<<<<<<< HEAD
<<<<<<< HEAD
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
=======
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
>>>>>>> 689d5c6 (system_prompt: SLA port text (batch AA), differential pending lead rerun)
=======
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
>>>>>>> 8493422 (system_prompt: AA fix round, objdiff 238 lines 0 diff)
  "$WORK/json.ml" "$WORK/instructions.ml" "$WORK/system_prompt.ml" \
  "$WORK/oracle_system_prompt.ml" > "$EVIDENCE/system_prompt_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/system_prompt_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/system_prompt_ocaml.txt" 2> "$EVIDENCE/system_prompt_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/system_prompt_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/system_prompt_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/system_prompt_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/system_prompt_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/system_prompt_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/system_prompt_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/system_prompt_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/system_prompt_sla.txt" 2> "$EVIDENCE/system_prompt_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/system_prompt_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/system_prompt_sla.txt")"

if diff -u "$EVIDENCE/system_prompt_ocaml.txt" "$EVIDENCE/system_prompt_sla.txt" > "$EVIDENCE/system_prompt_diff.txt"; then
  echo "PASS system_prompt object-mode differential: $(wc -l < "$EVIDENCE/system_prompt_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/system_prompt_verdict.txt"
else
  echo "FAIL system_prompt object-mode differential" | tee "$EVIDENCE/system_prompt_verdict.txt"
  head -60 "$EVIDENCE/system_prompt_diff.txt"
  exit 1
fi
step "done"
