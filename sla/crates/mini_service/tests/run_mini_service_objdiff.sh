#!/usr/bin/env bash
# mini_service object-mode differential. The oracle compiles the
# real lib/mini_service.ml with real model_ref/tui_theme/fuzzy
# and narrow host stubs (copies in oracle_src/) and dumps
# target/queue/permission/form/menu/mention/theme results; the
# SLA harness mirrors it case for case.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/mini_service"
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
for f in model_ref tui_util fuzzy_accents fuzzy permission agent \
         message session tui_input mini tui_theme mini_service; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_mini_service.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/model_ref.ml" "$WORK/tui_util.ml" "$WORK/fuzzy_accents.ml" \
  "$WORK/fuzzy.ml" "$WORK/permission.ml" "$WORK/agent.ml" \
  "$WORK/message.ml" "$WORK/session.ml" "$WORK/tui_input.ml" \
  "$WORK/mini.ml" "$WORK/tui_theme.ml" "$WORK/mini_service.ml" \
  "$WORK/oracle_mini_service.ml" > "$EVIDENCE/mini_service_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/mini_service_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/mini_service_ocaml.txt" 2> "$EVIDENCE/mini_service_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/mini_service_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/mini_service_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/mini_service_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/mini_service_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/mini_service_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/mini_service_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/mini_service_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/mini_service_sla.txt" 2> "$EVIDENCE/mini_service_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/mini_service_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/mini_service_sla.txt")"

if diff -u "$EVIDENCE/mini_service_ocaml.txt" "$EVIDENCE/mini_service_sla.txt" > "$EVIDENCE/mini_service_diff.txt"; then
  echo "PASS mini_service object-mode differential: $(wc -l < "$EVIDENCE/mini_service_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/mini_service_verdict.txt"
else
  echo "FAIL mini_service object-mode differential" | tee "$EVIDENCE/mini_service_verdict.txt"
  head -60 "$EVIDENCE/mini_service_diff.txt"
  exit 1
fi
step "done"
