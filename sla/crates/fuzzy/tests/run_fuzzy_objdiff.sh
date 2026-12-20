#!/usr/bin/env bash
# fuzzy whole/object-mode differential. The oracle compiles the
# real lib/fuzzy.ml verbatim from oracle_src/ (with verbatim
# lib/fuzzy_accents.ml and the Tui_util.decode extract) and
# dumps leaf surfaces, single/spaces/algorithm scores, heap
# order, localeCompare pairs/sorts and go results with
# score_fn call logs over the shared corpus; the SLA
# harness mirrors it case for case and is compiled natively
# (dump-sa -> bear build-asm whole -> as/ld -> run).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/fuzzy"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-fuzzy}"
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
for f in tui_util fuzzy_accents fuzzy; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_fuzzy.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" \
  unix.cma \
  "$WORK/tui_util.ml" "$WORK/fuzzy_accents.ml" \
  "$WORK/fuzzy.ml" "$WORK/oracle_fuzzy.ml" \
  > "$EVIDENCE/fuzzy_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/fuzzy_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/fuzzy_ocaml.txt" \
  2> "$EVIDENCE/fuzzy_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/fuzzy_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/fuzzy_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/fuzzy_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/fuzzy_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/fuzzy_dump.err"; exit 1; }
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
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
for MODE in whole object; do
  if [ "$MODE" = object ]; then OBJECT_FLAG="--object"; else OBJECT_FLAG=""; fi
  step "build-asm $MODE"
  timeout 120 "$SA" build-asm "$WORK/unit.sa" $OBJECT_FLAG -o "$WORK/unit_$MODE.s" \
    2> "$EVIDENCE/fuzzy_build_$MODE.err" \
    || { echo "BUILD FAILED ($MODE)"; grep -v warning "$EVIDENCE/fuzzy_build_$MODE.err" | tail -8; exit 1; }
  sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/unit_$MODE.s"
  as -o "$WORK/unit_$MODE.o" "$WORK/unit_$MODE.s" \
    || { echo "ASSEMBLE FAILED ($MODE)"; exit 1; }
  if [ "$MODE" = object ]; then
    ld -o "$WORK/unit_$MODE.bin" "$WORK/unit_$MODE.o" "$EVIDENCE/runtime_${rkey}.o" \
      2> "$EVIDENCE/fuzzy_link_$MODE.err" \
      || { echo "LINK FAILED ($MODE)"; tail -5 "$EVIDENCE/fuzzy_link_$MODE.err"; exit 1; }
  else
    ld -o "$WORK/unit_$MODE.bin" "$WORK/unit_$MODE.o" \
      2> "$EVIDENCE/fuzzy_link_$MODE.err" \
      || { echo "LINK FAILED ($MODE)"; tail -5 "$EVIDENCE/fuzzy_link_$MODE.err"; exit 1; }
  fi
  step "native run $MODE"
  (ulimit -s unlimited; timeout 120 "$WORK/unit_$MODE.bin" \
    > "$EVIDENCE/fuzzy_sla_$MODE.txt" 2> "$EVIDENCE/fuzzy_run_$MODE.err") \
    || { echo "RUN FAILED ($MODE)"; tail -5 "$EVIDENCE/fuzzy_run_$MODE.err"; exit 1; }
  step "sla lines ($MODE): $(wc -l < "$EVIDENCE/fuzzy_sla_$MODE.txt")"
  if diff -u "$EVIDENCE/fuzzy_ocaml.txt" "$EVIDENCE/fuzzy_sla_$MODE.txt" \
      > "$EVIDENCE/fuzzy_diff_$MODE.txt"; then
    echo "PASS fuzzy $MODE-mode differential: $(wc -l < "$EVIDENCE/fuzzy_ocaml.txt") lines, 0 diff" \
      | tee "$EVIDENCE/fuzzy_verdict_$MODE.txt"
  else
    echo "FAIL fuzzy $MODE-mode differential" \
      | tee "$EVIDENCE/fuzzy_verdict_$MODE.txt"
    head -60 "$EVIDENCE/fuzzy_diff_$MODE.txt"
    exit 1
  fi
done
step "done"
