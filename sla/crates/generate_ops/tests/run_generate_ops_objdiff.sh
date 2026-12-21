#!/usr/bin/env bash
# generate_ops whole+object differential. The oracle compiles
# the real lib/generate_ops.ml verbatim (plus verbatim lib
# json/provider_media/ai_media_jobs/ai_media_outcomes/ai_speech/
# stream/provider_env/provider_packages/ai_job_outcomes/
# model_ref) against scripted dependency faces in oracle_src/
# (http, text_generate, clock, sleep, random, identifiers,
# catalog, credentials, decision/embedding/video_generation
# services, background jobs, blob store); the SLA harness
# mirrors the same cases over its GoEnv host table and is
# compiled natively in whole mode (dump-sa -> bear build-asm
# -> as/ld -> run) and object mode (build-asm --object +
# runtime object).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/generate_ops"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae7-evidence-generate_ops}"
pick() {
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
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-268435456}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/"
cp "$CRATE/tests/oracle_generate_ops.ml" "$WORK/"
ORDER="host_log unix thread random json message provider_error models_catalog credential server_media provider_transport model_ref provider_env provider_packages background_jobs sqlite_store provider_cohere ai_job_outcomes stream provider_media ai_media_outcomes ai_speech ai_media_jobs decision embedding session_runner video_generation generate_ops oracle_generate_ops"
FILES=""
for f in $ORDER; do FILES="$FILES $WORK/$f.ml"; done
timeout 180 "$OCAMLC" -w -31 -I "$WORK" -o "$WORK/oracle" \
  $FILES \
  > "$EVIDENCE/generate_ops_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/generate_ops_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/generate_ops_ocaml.txt" \
  2> "$EVIDENCE/generate_ops_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/generate_ops_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/generate_ops_ocaml.txt")"

step "dump-sa"
timeout 300 "$TEST_SLA" --dump-sa "$CRATE/tests/generate_ops_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/generate_ops_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/generate_ops_dump.err"; exit 1; }

step "build-asm whole"
# GoEnv/JsonT by-value copies inline >5000 instructions of
# deep-copy glue per site (fn-size guard); the guard is
# raised for this crate only, see GAPS AE7-generate_ops-1.
# SA_MAX_SOURCE_BYTES likewise above.
timeout 600 "$SA" build-asm --fn-size-error 600000 "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/generate_ops_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/generate_ops_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 300 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/generate_ops_sla_whole.txt" 2> "$EVIDENCE/generate_ops_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/generate_ops_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/generate_ops_sla_whole.txt")"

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
  timeout 600 "$SA" build-asm --fn-size-error 600000 "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
timeout 600 "$SA" build-asm --fn-size-error 600000 "$WORK/unit.sa" --object -o "$WORK/unit_object.s" \
  2> "$EVIDENCE/generate_ops_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/generate_ops_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 300 "$WORK/unit_object.bin" \
  > "$EVIDENCE/generate_ops_sla_object.txt" 2> "$EVIDENCE/generate_ops_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/generate_ops_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/generate_ops_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/generate_ops_ocaml.txt" "$EVIDENCE/generate_ops_sla_${mode}.txt" \
      > "$EVIDENCE/generate_ops_diff_${mode}.txt"; then
    echo "PASS generate_ops ${mode}-mode differential: $(wc -l < "$EVIDENCE/generate_ops_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL generate_ops ${mode}-mode differential"
    head -80 "$EVIDENCE/generate_ops_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS generate_ops whole+object differential: $(wc -l < "$EVIDENCE/generate_ops_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/generate_ops_verdict.txt"
else
  echo "FAIL generate_ops whole+object differential" \
    | tee "$EVIDENCE/generate_ops_verdict.txt"
  exit 1
fi
step "done"
