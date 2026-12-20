#!/usr/bin/env bash
# machine object-mode differential. Oracle: real lib/machine.ml
# (oracle_src copy) + real lib/json.ml + Service/Http_engine
# faces, compiled and run on 25027 (OCaml 4.14.1) with TZ=UTC0
# so Unix.localtime matches the harness's injected parts.
# SLA side: dump-sa -> bear build-asm --object + runtime -> run.
# Env: TEST_SLA, SA, SA_STD_PATH, EVIDENCE, SSH27_BIN.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/machine"
EVIDENCE="${EVIDENCE:-$HOME/workspace/ococ-sla/evidence/machine}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ococ-sla/sla-frontend/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ococ-sla/bear-sa/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/ococ-sla/sci-std}"
SSH27_BIN="${SSH27_BIN:-$HOME/workspace/kit-relay-watch/ssh27.sh}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "oracle on 25027"
RDIR="/media/vdb/xiaohuoji-work/aa-machine-oracle"
"$SSH27_BIN" "mkdir -p $RDIR" || { echo "SSH FAILED"; exit 1; }
for f in json.ml service.ml http_engine.ml machine.ml; do
  base64 -w0 "$CRATE/tests/oracle_src/$f" | "$SSH27_BIN" "base64 -d > $RDIR/$f" || { echo "TRANSFER FAILED $f"; exit 1; }
done
base64 -w0 "$CRATE/tests/oracle_machine.ml" | "$SSH27_BIN" "base64 -d > $RDIR/oracle_machine.ml" || { echo "TRANSFER FAILED oracle"; exit 1; }
"$SSH27_BIN" "cd $RDIR && md5sum json.ml service.ml http_engine.ml machine.ml oracle_machine.ml" > "$EVIDENCE/machine_oracle_md5.txt"
md5sum "$CRATE/tests/oracle_src/json.ml" "$CRATE/tests/oracle_src/service.ml" "$CRATE/tests/oracle_src/http_engine.ml" "$CRATE/tests/oracle_src/machine.ml" "$CRATE/tests/oracle_machine.ml" >> "$EVIDENCE/machine_oracle_md5.txt"
"$SSH27_BIN" "cd $RDIR && timeout 120 ocamlc -thread -I . -o oracle unix.cma threads.cma json.ml service.ml http_engine.ml machine.ml oracle_machine.ml" > "$EVIDENCE/machine_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/machine_oracle_build.log"; exit 1; }
"$SSH27_BIN" "cd $RDIR && TZ=UTC0 timeout 120 ./oracle" > "$EVIDENCE/machine_ocaml.txt" 2> "$EVIDENCE/machine_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/machine_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/machine_ocaml.txt")"
if [ ! -s "$EVIDENCE/machine_ocaml.txt" ]; then echo "ORACLE EMPTY"; exit 1; fi

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/machine_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/machine_dump.err" \
  || { echo "DUMP FAILED"; grep -v fn-size-guard "$EVIDENCE/machine_dump.err" | head -8; exit 1; }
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
out = ["// generated: runtime externs + main real signature",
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/machine_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/machine_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/machine_sla.txt" 2> "$EVIDENCE/machine_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/machine_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/machine_sla.txt")"
if [ ! -s "$EVIDENCE/machine_sla.txt" ]; then echo "SLA OUTPUT EMPTY"; exit 1; fi

if diff -u "$EVIDENCE/machine_ocaml.txt" "$EVIDENCE/machine_sla.txt" > "$EVIDENCE/machine_diff.txt"; then
  echo "PASS machine object-mode differential: $(wc -l < "$EVIDENCE/machine_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/machine_verdict.txt"
else
  echo "FAIL machine object-mode differential" | tee "$EVIDENCE/machine_verdict.txt"
  head -60 "$EVIDENCE/machine_diff.txt"
  exit 1
fi
step "done"
