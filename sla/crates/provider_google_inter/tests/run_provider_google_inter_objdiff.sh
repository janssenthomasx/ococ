#!/usr/bin/env bash
# provider_google_inter object-mode differential. The oracle
# compiles the real lib/provider_google_inter.ml (oracle_src
# verbatim copies of its lib dependencies) and dumps canonical
# lines; the SLA harness mirrors them.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/provider_google_inter"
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
# The dumped unit is ~216MB of .sa text; lift the source cap.
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-400000000}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

ORACLE_SRC="json mime message stream turn global_paths which_util ai_core ai_tool_stream ai_freeform provider_error provider_openai provider_gemini provider_responses provider_google_inter"

step "build oracle"
for f in $ORACLE_SRC; do cp "$CRATE/tests/oracle_src/$f.ml" "$WORK/"; done
cp "$CRATE/tests/oracle_provider_google_inter.ml" "$WORK/"
ORACLE_FILES=""
for f in $ORACLE_SRC; do ORACLE_FILES="$ORACLE_FILES $WORK/$f.ml"; done
timeout 300 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma $ORACLE_FILES "$WORK/oracle_provider_google_inter.ml" \
  > "$EVIDENCE/provider_google_inter_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/provider_google_inter_oracle_build.log"; exit 1; }
timeout 300 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/provider_google_inter_ocaml.txt" 2> "$EVIDENCE/provider_google_inter_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/provider_google_inter_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/provider_google_inter_ocaml.txt")"

step "dump-sa"
timeout 600 "$TEST_SLA" --dump-sa "$CRATE/tests/provider_google_inter_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/provider_google_inter_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/provider_google_inter_dump.err"; exit 1; }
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
  timeout 300 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 900 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/provider_google_inter_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/provider_google_inter_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 300 "$WORK/unit.bin" > "$EVIDENCE/provider_google_inter_sla.txt" 2> "$EVIDENCE/provider_google_inter_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/provider_google_inter_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/provider_google_inter_sla.txt")"

if diff -u "$EVIDENCE/provider_google_inter_ocaml.txt" "$EVIDENCE/provider_google_inter_sla.txt" > "$EVIDENCE/provider_google_inter_diff.txt"; then
  echo "PASS provider_google_inter object-mode differential: $(wc -l < "$EVIDENCE/provider_google_inter_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/provider_google_inter_verdict.txt"
else
  echo "FAIL provider_google_inter object-mode differential" | tee "$EVIDENCE/provider_google_inter_verdict.txt"
  head -80 "$EVIDENCE/provider_google_inter_diff.txt"
  exit 1
fi
step "done"
