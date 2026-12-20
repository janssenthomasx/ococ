#!/usr/bin/env bash
# machine object-mode differential. Oracle: real lib/machine.ml
# (oracle_src copy) + real lib/json.ml + Service/Http_engine
# faces, compiled and run locally with TZ=UTC0 so
# Unix.localtime matches the harness's injected parts.
# SLA side: dump-sa -> bear build-asm --object + runtime -> run.
# Env: TEST_SLA, SA, SA_STD_PATH, EVIDENCE, OCAMLC, OCAMLRUN.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/machine"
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
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle (local, self-contained)"
for f in json.ml service.ml http_engine.ml machine.ml; do
  cp "$CRATE/tests/oracle_src/$f" "$WORK/$f"
done
cp "$CRATE/tests/oracle_machine.ml" "$WORK/oracle_machine.ml"
md5sum "$WORK/json.ml" "$WORK/service.ml" "$WORK/http_engine.ml" "$WORK/machine.ml" "$WORK/oracle_machine.ml" > "$EVIDENCE/machine_oracle_md5.txt"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/service.ml" "$WORK/http_engine.ml" "$WORK/machine.ml" "$WORK/oracle_machine.ml" > "$EVIDENCE/machine_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/machine_oracle_build.log"; exit 1; }
TZ=UTC0 timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/machine_ocaml.txt" 2> "$EVIDENCE/machine_oracle_err.log" \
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
