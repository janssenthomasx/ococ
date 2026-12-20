#!/usr/bin/env bash
# provider_transport object-mode differential. The oracle
# compiles the real lib/provider_transport.ml + real
# lib/provider_error.ml + real lib/stream.ml + real
# lib/json.ml with scripted stubs (Provider_openai,
# Provider_anthropic, Sqrequest, Debug_log, Ai_core,
# Simulated_provider, Message). Spawn engines run against a
# fake curl/sqrequest script; the resident pool runs against
# a fake host program; direct run_source cases use scripted
# poll/abort/finish. TZ=UTC makes parse_http_date's
# mktime/gmtime correction the identity.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_transport"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/provider_transport}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export TZ=UTC
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/provider_error.ml" \
   "$REPO_ROOT/lib/stream.ml" "$REPO_ROOT/lib/provider_transport.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/message.ml" "$CRATE/tests/oracle_src/debug_log.ml" \
   "$CRATE/tests/oracle_src/ai_core.ml" "$CRATE/tests/oracle_src/sqrequest.ml" \
   "$CRATE/tests/oracle_src/provider_openai.ml" \
   "$CRATE/tests/oracle_src/provider_anthropic.ml" \
   "$CRATE/tests/oracle_src/simulated_provider.ml" \
   "$CRATE/tests/oracle_src/fake_host.ml" "$WORK/"
cp "$CRATE/tests/provider_transport_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/message.ml" "$WORK/json.ml" "$WORK/debug_log.ml" \
  "$WORK/provider_error.ml" "$WORK/stream.ml" "$WORK/ai_core.ml" \
  "$WORK/sqrequest.ml" "$WORK/provider_openai.ml" \
  "$WORK/provider_anthropic.ml" "$WORK/simulated_provider.ml" \
  "$WORK/provider_transport.ml" "$WORK/provider_transport_oracle.ml" \
  > "$EVIDENCE/provider_transport_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/provider_transport_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLC" -custom -I "$WORK" -o "$WORK/fake_host" unix.cma "$WORK/fake_host.ml" \
  > "$EVIDENCE/fake_host_build.log" 2>&1 \
  || { echo "FAKE HOST BUILD FAILED"; tail -20 "$EVIDENCE/fake_host_build.log"; exit 1; }
cp "$CRATE/tests/oracle_src/fake_curl.sh" "$WORK/fake_curl.sh"
chmod +x "$WORK/fake_curl.sh"

step "run oracle"
PT_WORK="$WORK" PT_FAKE_CURL="$WORK/fake_curl.sh" PT_FAKE_HOST="$WORK/fake_host" \
  timeout 120 "$OCAMLRUN" "$WORK/oracle" \
  > "$EVIDENCE/provider_transport_ocaml.txt" 2> "$EVIDENCE/provider_transport_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_transport_oracle_err.log"; exit 1; }
warn_count=$(grep -c "using curl for a free model" "$EVIDENCE/provider_transport_oracle_err.log" || true)
{
  echo "== stderr-warn =="
  echo "$warn_count"
  echo "--"
} >> "$EVIDENCE/provider_transport_ocaml.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/provider_transport_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_transport_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_transport_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_transport_dump.err"; exit 1; }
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
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/provider_transport_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/provider_transport_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/provider_transport_sla.txt" 2> "$EVIDENCE/provider_transport_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/provider_transport_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_transport_sla.txt")"

if diff -u "$EVIDENCE/provider_transport_ocaml.txt" "$EVIDENCE/provider_transport_sla.txt" > "$EVIDENCE/provider_transport_diff.txt"; then
  echo "PASS provider_transport differential: $(wc -l < "$EVIDENCE/provider_transport_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_transport_verdict.txt"
else
  echo "FAIL provider_transport differential" | tee "$EVIDENCE/provider_transport_verdict.txt"
  head -80 "$EVIDENCE/provider_transport_diff.txt"
  exit 1
fi
step "done"
