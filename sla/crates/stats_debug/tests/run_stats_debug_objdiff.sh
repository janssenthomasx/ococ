#!/usr/bin/env bash
# stats_debug whole/object-mode differential. The oracle compiles
# the real lib/stats_debug.ml with lib/json.ml and
# lib/global_paths.ml verbatim plus the Fuzzy.locale_compare
# extract (with Tui_util.decode) from oracle_src/, and runs
# twice -- TZ=Asia/Shanghai (full case list) and
# TZ=America/New_York (timezone-dependent cases) -- because
# Unix.localtime/mktime are the module's only host face.
# The SLA harness mirrors both sections with the timezone
# injected as SdTz data and is compiled natively (dump-sa
# -> bear build-asm whole -> as/ld -> run).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/stats_debug"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/ae4-evidence-stats_debug}"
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
for f in json global_paths fuzzy stats_debug; do
  cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"
done
cp "$CRATE/tests/oracle_stats_debug.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/global_paths.ml" "$WORK/fuzzy.ml" \
  "$WORK/stats_debug.ml" "$WORK/oracle_stats_debug.ml" \
  > "$EVIDENCE/stats_debug_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/stats_debug_oracle_build.log"; exit 1; }
TZ=Asia/Shanghai timeout 120 "$OCAMLRUN" "$WORK/oracle" shanghai \
  > "$EVIDENCE/stats_debug_ocaml.txt" \
  2> "$EVIDENCE/stats_debug_oracle_err.log" \
  || { echo "ORACLE RUN FAILED (shanghai)"; tail -5 "$EVIDENCE/stats_debug_oracle_err.log"; exit 1; }
TZ=America/New_York timeout 120 "$OCAMLRUN" "$WORK/oracle" new_york \
  >> "$EVIDENCE/stats_debug_ocaml.txt" \
  2>> "$EVIDENCE/stats_debug_oracle_err.log" \
  || { echo "ORACLE RUN FAILED (new_york)"; tail -5 "$EVIDENCE/stats_debug_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/stats_debug_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/stats_debug_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/stats_debug_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/stats_debug_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  2> "$EVIDENCE/stats_debug_build.err" \
  || { echo "BUILD FAILED"; grep -v warning "$EVIDENCE/stats_debug_build.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/stats_debug_sla.txt" 2> "$EVIDENCE/stats_debug_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/stats_debug_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/stats_debug_sla.txt")"

if diff -u "$EVIDENCE/stats_debug_ocaml.txt" "$EVIDENCE/stats_debug_sla.txt" \
    > "$EVIDENCE/stats_debug_diff.txt"; then
  echo "PASS stats_debug whole-mode differential: $(wc -l < "$EVIDENCE/stats_debug_ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/stats_debug_verdict.txt"
else
  echo "FAIL stats_debug whole-mode differential" \
    | tee "$EVIDENCE/stats_debug_verdict.txt"
  head -60 "$EVIDENCE/stats_debug_diff.txt"
  exit 1
fi

step "build runtime (object mode)"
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
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" \
    2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit_obj.s" \
  2> "$EVIDENCE/stats_debug_build_obj.err" \
  || { echo "OBJECT BUILD FAILED"; grep -v warning "$EVIDENCE/stats_debug_build_obj.err" | tail -8; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2000000000/' "$WORK/unit_obj.s"
as -o "$WORK/unit_obj.o" "$WORK/unit_obj.s" && ld -o "$WORK/unit_obj.bin" "$WORK/unit_obj.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "OBJECT LINK FAILED"; exit 1; }
step "native run (object)"
(ulimit -s unlimited; timeout 120 "$WORK/unit_obj.bin" \
  > "$EVIDENCE/stats_debug_sla_obj.txt" 2> "$EVIDENCE/stats_debug_run_obj.err") \
  || { echo "OBJECT RUN FAILED"; tail -5 "$EVIDENCE/stats_debug_run_obj.err"; exit 1; }

if diff -u "$EVIDENCE/stats_debug_ocaml.txt" "$EVIDENCE/stats_debug_sla_obj.txt" \
    > "$EVIDENCE/stats_debug_diff_obj.txt"; then
  echo "PASS stats_debug object-mode differential: $(wc -l < "$EVIDENCE/stats_debug_ocaml.txt") lines, 0 diff" \
    | tee -a "$EVIDENCE/stats_debug_verdict.txt"
else
  echo "FAIL stats_debug object-mode differential" \
    | tee -a "$EVIDENCE/stats_debug_verdict.txt"
  head -60 "$EVIDENCE/stats_debug_diff_obj.txt"
  exit 1
fi
step "done"
