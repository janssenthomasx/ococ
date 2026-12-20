#!/usr/bin/env bash
# provider_compact whole+object differential. The oracle
# compiles the real lib/provider_compact.ml against verbatim
# dependency extracts in oracle_src/ (Message.json, Json
# escape/to_string, Turn usage/billing, Ai_core
# sanitize/Media/Content_part/Compaction/Request_encoding,
# Provider_openai json_to_string/field/float_field/
# sum_tokens/error, Provider_transport timeouts/auth/
# request/make_request/error/response_info, Provider_responses
# map_usage, Stream.Json) plus scripted transport defaults
# and a scripted Provider_responses wire body; the SLA
# harness mirrors it case for case and is compiled natively
# in both whole mode (dump-sa -> bear build-asm -> as/ld ->
# run) and object mode (build-asm --object + runtime object).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_compact"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae5-evidence-provider_compact}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/
# OCAMLC/OCAMLRUN/SA_STD_PATH), then sibling toolchain
# trees next to this repo, then PATH. No machine-specific
# absolute defaults beyond the sibling layout.
pick() { # pick ENVVAL CANDIDATE... FALLBACK
  if [ -n "$1" ]; then echo "$1"; return; fi
  shift
  for c in "$@"; do if [ -e "$c" ]; then echo "$c"; return; fi; done
}
TEST_SLA="$(pick "${TEST_SLA:-}" "$SIBLING/sla-frontend/_build/default/test/test_sla.exe" "test_sla")"
SA="$(pick "${SA:-}" "$SIBLING/bear-sa/_build/default/bin/main.exe" "sa")"
OCAMLC="$(pick "${OCAMLC:-}" "$SIBLING/toolchain142/usr/bin/ocamlc" "ocamlc")"
OCAMLRUN="$(pick "${OCAMLRUN:-}" "$SIBLING/toolchain142/usr/bin/ocamlrun" "ocamlrun")"
if [ -d "$SIBLING/toolchain142/usr/lib/ocaml" ]; then
  export OCAMLLIB="${OCAMLLIB:-$SIBLING/toolchain142/usr/lib/ocaml}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
if [ -z "${SA_STD_PATH:-}" ] && [ -d "$SIBLING/sci-std" ]; then SA_STD_PATH="$SIBLING/sci-std"; fi
export SA_STD_PATH="${SA_STD_PATH:-}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
for f in message json turn provider_error ai_core provider_openai provider_transport provider_responses stream provider_compact; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_provider_compact.ml" "$WORK/"
timeout 180 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  "$WORK/message.ml" "$WORK/json.ml" "$WORK/turn.ml" \
  "$WORK/provider_error.ml" "$WORK/ai_core.ml" \
  "$WORK/provider_openai.ml" "$WORK/provider_transport.ml" \
  "$WORK/provider_responses.ml" "$WORK/stream.ml" \
  "$WORK/provider_compact.ml" \
  "$WORK/oracle_provider_compact.ml" \
  > "$EVIDENCE/provider_compact_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/provider_compact_oracle_build.log"; exit 1; }
timeout 180 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_compact_ocaml.txt" \
  2> "$EVIDENCE/provider_compact_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_compact_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_compact_ocaml.txt")"

step "dump-sa"
timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_compact_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/provider_compact_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_compact_dump.err"; exit 1; }

step "build-asm whole"
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/provider_compact_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/provider_compact_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 180 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/provider_compact_sla_whole.txt" 2> "$EVIDENCE/provider_compact_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/provider_compact_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/provider_compact_sla_whole.txt")"

step "build-asm object"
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
  timeout 300 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit_object.s" \
  2> "$EVIDENCE/provider_compact_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/provider_compact_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 180 "$WORK/unit_object.bin" \
  > "$EVIDENCE/provider_compact_sla_object.txt" 2> "$EVIDENCE/provider_compact_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/provider_compact_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/provider_compact_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/provider_compact_ocaml.txt" "$EVIDENCE/provider_compact_sla_${mode}.txt" \
      > "$EVIDENCE/provider_compact_diff_${mode}.txt"; then
    echo "PASS provider_compact ${mode}-mode differential: $(wc -l < "$EVIDENCE/provider_compact_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL provider_compact ${mode}-mode differential"
    head -60 "$EVIDENCE/provider_compact_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS provider_compact whole+object differential: $(wc -l < "$EVIDENCE/provider_compact_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/provider_compact_verdict.txt"
else
  echo "FAIL provider_compact whole+object differential" \
    | tee "$EVIDENCE/provider_compact_verdict.txt"
  exit 1
fi
step "done"
