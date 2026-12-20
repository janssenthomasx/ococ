#!/usr/bin/env bash
# service whole-mode differential (WHOLE=0 keeps the object+runtime
# fallback). The oracle compiles the real
# lib/service.ml (oracle_src/service.ml: verbatim except mechanical
# host-seam substitutions) with lib/json.ml (verbatim copy) plus
# scripted Host / Http_server / Http_engine / Global_paths stubs
# and dumps config/info JSON, probe/decide/ensure state machines,
# service get/set/unset, CORS/connection URLs, serve resolution,
# standalone start/stop, connection resolution and the exact host
# call log; the SLA harness mirrors it case for case against the
# SvcWorld scripted host model.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/service"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/service}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/json.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/host.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/http_server.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/http_engine.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/global_paths.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/service.ml" "$WORK/"
cp "$CRATE/tests/service_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/host.ml" "$WORK/http_server.ml" \
  "$WORK/http_engine.ml" "$WORK/global_paths.ml" \
  "$WORK/service.ml" \
  "$WORK/service_oracle.ml" > "$EVIDENCE/service_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/service_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/service_ocaml.txt" 2> "$EVIDENCE/service_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/service_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/service_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/service_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/service_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/service_dump.err"; exit 1; }
if [ "${WHOLE:-1}" = "1" ]; then
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/service_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/service_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
else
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/service_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/service_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
fi
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/service_sla.txt" 2> "$EVIDENCE/service_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/service_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/service_sla.txt")"

if diff -u "$EVIDENCE/service_ocaml.txt" "$EVIDENCE/service_sla.txt" > "$EVIDENCE/service_diff.txt"; then
  echo "PASS service whole-mode differential: $(wc -l < "$EVIDENCE/service_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/service_verdict.txt"
else
  echo "FAIL service whole-mode differential" | tee "$EVIDENCE/service_verdict.txt"
  head -60 "$EVIDENCE/service_diff.txt"
  exit 1
fi
step "done"
