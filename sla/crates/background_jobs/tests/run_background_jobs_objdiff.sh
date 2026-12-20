#!/usr/bin/env bash
# background_jobs object-mode differential (two-part harness):
# oracle vs SLA port compiled natively. Part A runs s01-s18 and
# dumps state; bj_codegen.py builds part B's state constructor;
# part B runs s19-s36. Native output needs no stdout: decode.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/background_jobs"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-merge-evidence/background_jobs}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"; OCAMLRUN="$HOME_TC/bin/ocamlrun"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"; WORK="$(mktemp -d)"; trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
cd "$REPO_ROOT"

step "oracle"
cp lib/json.ml lib/background_jobs.ml "$WORK/"
cp "$CRATE/tests/background_jobs_oracle.ml" "$WORK/oracle.ml"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/background_jobs.ml" "$WORK/oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -5 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

build_native() { # $1 harness sla, $2 out bin, $3 tag
  timeout 120 "$TEST_SLA" --dump-sa "$1" > "$WORK/$3.sa" 2> "$EVIDENCE/$3_dump.err" || return 1
  python3 - "$WORK/$3.sa" "$WORK/$3_runtime.sa" <<'PY'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
open(sys.argv[2], "w").write("\n".join(["@extern main() -> " + sig] + externs) + "\n")
PY
  local rkey=$(sha256sum "$WORK/$3_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    timeout 120 "$SA" build-asm "$WORK/$3_runtime.sa" --runtime -o "$WORK/$3_runtime.s" 2> "$EVIDENCE/$3_runtime.err" \
      && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/$3_runtime.s" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/$3_runtime.s" || return 1
  fi
  timeout 120 "$SA" build-asm "$WORK/$3.sa" --object -o "$WORK/$3.s" 2> "$EVIDENCE/$3_build.err" || return 1
  as -o "$WORK/$3.o" "$WORK/$3.s" && ld -o "$2" "$WORK/$3.o" "$EVIDENCE/runtime_${rkey}.o" || return 1
}

step "part A native"
build_native "$CRATE/tests/background_jobs_harness_a.sla" "$WORK/a.bin" a || { echo "PART A BUILD FAILED"; tail -5 "$EVIDENCE/a_build.err" "$EVIDENCE/a_dump.err" 2>/dev/null; exit 1; }
(ulimit -s unlimited; timeout 120 "$WORK/a.bin" > "$EVIDENCE/sla_a_full.txt" 2> "$EVIDENCE/a_run.err") || { echo "PART A RUN FAILED"; tail -5 "$EVIDENCE/a_run.err"; exit 1; }
step "part A lines: $(wc -l < "$EVIDENCE/sla_a_full.txt")"

step "codegen part B"
python3 "$CRATE/tests/bj_codegen.py" "$EVIDENCE/sla_a_full.txt" "$EVIDENCE/sla_a.txt" "$CRATE/tests/background_jobs_harness_b.sla" "$WORK/background_jobs_harness_b_gen.sla" \
  || { echo "CODEGEN FAILED"; exit 1; }
cp "$WORK/background_jobs_harness_b_gen.sla" "$CRATE/tests/background_jobs_harness_b_gen.sla"

step "part B native"
build_native "$CRATE/tests/background_jobs_harness_b_gen.sla" "$WORK/b.bin" b || { echo "PART B BUILD FAILED"; tail -5 "$EVIDENCE/b_build.err" "$EVIDENCE/b_dump.err" 2>/dev/null; exit 1; }
(ulimit -s unlimited; timeout 120 "$WORK/b.bin" > "$EVIDENCE/sla_b.txt" 2> "$EVIDENCE/b_run.err") || { echo "PART B RUN FAILED"; tail -5 "$EVIDENCE/b_run.err"; exit 1; }
step "part B lines: $(wc -l < "$EVIDENCE/sla_b.txt")"

cat "$EVIDENCE/sla_a.txt" "$EVIDENCE/sla_b.txt" > "$EVIDENCE/sla.txt"
if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS background_jobs object-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL background_jobs object-mode differential" | tee "$EVIDENCE/verdict.txt"; head -40 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
