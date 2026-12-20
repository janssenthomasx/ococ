#!/usr/bin/env bash
# instructions whole+object differential. The oracle compiles
# the real lib/instructions.ml with lib/json.ml verbatim and
# verbatim extracts of its dependency surfaces (global_paths
# t/join, config_discovery normalize/resolve, tool_edit
# file_diff, permission evaluate, reference info,
# provider_bedrock sha256_hex) from oracle_src/, builds a
# fixed filesystem fixture under /tmp/ae4-instructions-oracle
# and dumps discovery/load/glob/skill/YAML/guidance results;
# the SLA harness mirrors it case for case over the host
# table for the same tree and is compiled natively in both
# whole mode (dump-sa -> bear build-asm -> as/ld -> run) and
# object mode (build-asm --object + runtime object).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/instructions"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-instructions}"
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
for f in json global_paths config_discovery tool_edit permission reference provider_bedrock instructions; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_instructions.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/global_paths.ml" "$WORK/config_discovery.ml" \
  "$WORK/tool_edit.ml" "$WORK/permission.ml" "$WORK/reference.ml" \
  "$WORK/provider_bedrock.ml" "$WORK/instructions.ml" \
  "$WORK/oracle_instructions.ml" \
  > "$EVIDENCE/instructions_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/instructions_oracle_build.log"; exit 1; }
timeout 180 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/instructions_ocaml.txt" \
  2> "$EVIDENCE/instructions_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/instructions_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/instructions_ocaml.txt")"

step "dump-sa"
timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/instructions_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/instructions_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/instructions_dump.err"; exit 1; }

step "build-asm whole"
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/instructions_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/instructions_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 180 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/instructions_sla_whole.txt" 2> "$EVIDENCE/instructions_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/instructions_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/instructions_sla_whole.txt")"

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
  2> "$EVIDENCE/instructions_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/instructions_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 180 "$WORK/unit_object.bin" \
  > "$EVIDENCE/instructions_sla_object.txt" 2> "$EVIDENCE/instructions_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/instructions_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/instructions_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/instructions_ocaml.txt" "$EVIDENCE/instructions_sla_${mode}.txt" \
      > "$EVIDENCE/instructions_diff_${mode}.txt"; then
    echo "PASS instructions ${mode}-mode differential: $(wc -l < "$EVIDENCE/instructions_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL instructions ${mode}-mode differential"
    head -60 "$EVIDENCE/instructions_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS instructions whole+object differential: $(wc -l < "$EVIDENCE/instructions_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/instructions_verdict.txt"
else
  echo "FAIL instructions whole+object differential" \
    | tee "$EVIDENCE/instructions_verdict.txt"
  exit 1
fi
step "done"
