#!/usr/bin/env bash
# config_load whole+object differential. The oracle compiles
# the real lib/config_load.ml plus its real dependency
# modules (json, model_ref, global_paths, config,
# config_discovery, project_id) verbatim from oracle_src/
# and runs against a real /tmp/ae7-cl fixture tree; the SLA
# harness mirrors the same cases over its ClWorld injected
# host table (env/files/cwd/project_id) and is compiled
# natively in whole mode (dump-sa -> bear build-asm ->
# as/ld -> run) and object mode (build-asm --object +
# runtime object).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/config_load"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae7-evidence-config_load}"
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
cp "$CRATE/tests/oracle_config_load.ml" "$WORK/"
ORDER="json model_ref global_paths config config_discovery project_id config_load oracle_config_load"
FILES=""
for f in $ORDER; do FILES="$FILES $WORK/$f.ml"; done
timeout 180 "$OCAMLC" -w -31 -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma $FILES \
  > "$EVIDENCE/config_load_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/config_load_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/config_load_ocaml.txt" \
  2> "$EVIDENCE/config_load_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/config_load_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/config_load_ocaml.txt")"

step "dump-sa"
timeout 300 "$TEST_SLA" --dump-sa "$CRATE/tests/config_load_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/config_load_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/config_load_dump.err"; exit 1; }

step "build-asm whole"
# The imported config/global_paths/config_discovery/project_id
# crates plus this crate's JsonT/CfgInfo by-value copies
# inline large deep-copy glue per site (fn-size guard); the
# guard is raised for this crate only, see GAPS
# AE7-config_load-1. SA_MAX_SOURCE_BYTES likewise above.
timeout 600 "$SA" build-asm --fn-size-error 200000 "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/config_load_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/config_load_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 300 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/config_load_sla_whole.txt" 2> "$EVIDENCE/config_load_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/config_load_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/config_load_sla_whole.txt")"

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
  timeout 600 "$SA" build-asm --fn-size-error 200000 "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
timeout 600 "$SA" build-asm --fn-size-error 200000 "$WORK/unit.sa" --object -o "$WORK/unit_object.s" \
  2> "$EVIDENCE/config_load_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/config_load_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 268435456/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 300 "$WORK/unit_object.bin" \
  > "$EVIDENCE/config_load_sla_object.txt" 2> "$EVIDENCE/config_load_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/config_load_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/config_load_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/config_load_ocaml.txt" "$EVIDENCE/config_load_sla_${mode}.txt" \
      > "$EVIDENCE/config_load_diff_${mode}.txt"; then
    echo "PASS config_load ${mode}-mode differential: $(wc -l < "$EVIDENCE/config_load_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL config_load ${mode}-mode differential"
    head -80 "$EVIDENCE/config_load_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS config_load whole+object differential: $(wc -l < "$EVIDENCE/config_load_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/config_load_verdict.txt"
else
  echo "FAIL config_load whole+object differential" \
    | tee "$EVIDENCE/config_load_verdict.txt"
  exit 1
fi
step "done"
