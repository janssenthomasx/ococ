#!/usr/bin/env bash
# tui_util whole+object differential (AE6 rerun of the AE3
# port). The oracle compiles the real lib/tui_util.ml (copy
# in oracle_src/) and dumps utf8/grapheme/width/truncate/
# wrap/path/filetype/marquee/model/session/permission/
# collapse/parse results; the SLA harness mirrors it case
# for case, compiled natively in whole mode (dump-sa ->
# build-asm -> as/ld) and object mode (build-asm --object
# + runtime object). timing_log env/clock/file surface is
# host-injected on the SLA side, mirrored on the oracle.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_util"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae6-evidence-tui_util}"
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
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-268435456}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/tui_util.ml" "$WORK/"
cp "$CRATE/tests/oracle_tui_util.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma \
  "$WORK/tui_util.ml" \
  "$WORK/oracle_tui_util.ml" \
  > "$EVIDENCE/tui_util_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_util_oracle_build.log"; exit 1; }
timeout 180 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_util_ocaml.txt" \
  2> "$EVIDENCE/tui_util_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_util_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_util_ocaml.txt")"

step "dump-sa"
timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_util_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/tui_util_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_util_dump.err"; exit 1; }

step "build-asm whole"
timeout 300 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit_whole.s" \
  2> "$EVIDENCE/tui_util_build_whole.err" \
  || { echo "WHOLE BUILD FAILED"; grep -v warning "$EVIDENCE/tui_util_build_whole.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 1000000000/' "$WORK/unit_whole.s"
as -o "$WORK/unit_whole.o" "$WORK/unit_whole.s" && ld -o "$WORK/unit_whole.bin" "$WORK/unit_whole.o" \
  || { echo "WHOLE LINK FAILED"; exit 1; }
step "native run whole"
(ulimit -s unlimited; timeout 180 "$WORK/unit_whole.bin" \
  > "$EVIDENCE/tui_util_sla_whole.txt" 2> "$EVIDENCE/tui_util_run_whole.err") \
  || { echo "WHOLE RUN FAILED"; tail -5 "$EVIDENCE/tui_util_run_whole.err"; exit 1; }
step "sla whole lines: $(wc -l < "$EVIDENCE/tui_util_sla_whole.txt")"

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
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 1000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit_object.s" \
  2> "$EVIDENCE/tui_util_build_object.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/tui_util_build_object.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 1000000000/' "$WORK/unit_object.s"
as -o "$WORK/unit_object.o" "$WORK/unit_object.s" && ld -o "$WORK/unit_object.bin" "$WORK/unit_object.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run object"
(ulimit -s unlimited; timeout 180 "$WORK/unit_object.bin" \
  > "$EVIDENCE/tui_util_sla_object.txt" 2> "$EVIDENCE/tui_util_run_object.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/tui_util_run_object.err"; exit 1; }
step "sla object lines: $(wc -l < "$EVIDENCE/tui_util_sla_object.txt")"

fail=0
for mode in whole object; do
  if diff -u "$EVIDENCE/tui_util_ocaml.txt" "$EVIDENCE/tui_util_sla_${mode}.txt" \
      > "$EVIDENCE/tui_util_diff_${mode}.txt"; then
    echo "PASS tui_util ${mode}-mode differential: $(wc -l < "$EVIDENCE/tui_util_ocaml.txt") lines, 0 diff"
  else
    echo "FAIL tui_util ${mode}-mode differential"
    head -60 "$EVIDENCE/tui_util_diff_${mode}.txt"
    fail=1
  fi
done
if [ "$fail" -eq 0 ]; then
  echo "PASS tui_util whole+object differential: $(wc -l < "$EVIDENCE/tui_util_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/tui_util_verdict.txt"
else
  echo "FAIL tui_util whole+object differential" \
    | tee "$EVIDENCE/tui_util_verdict.txt"
  exit 1
fi
step "done"
