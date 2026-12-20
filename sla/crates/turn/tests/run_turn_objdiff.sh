#!/usr/bin/env bash
# turn object-mode differential. The oracle compiles the real
# lib/turn.ml (with lib/message.ml clock-seamed, lib/json.ml,
# lib/stream.ml verbatim from oracle_src/) and dumps canonical
# lines for decode, the strict Stream.Json parser, the
# ResponseFold fold, SSE framing, json_text and tokens.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/turn"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/evidence/turn}"
# Toolchain resolution: explicit env wins (TEST_SLA/SA/OCAMLC/
# OCAMLRUN/SA_STD_PATH), then sibling toolchain trees next to
# this repo, then PATH. No machine-specific absolute defaults.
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
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/message.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/json.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/stream.ml" "$WORK/"
cp "$CRATE/tests/oracle_src/turn.ml" "$WORK/"
cp "$CRATE/tests/oracle_turn.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/message.ml" "$WORK/json.ml" "$WORK/stream.ml" \
  "$WORK/turn.ml" "$WORK/oracle_turn.ml" > "$EVIDENCE/turn_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/turn_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/turn_ocaml.txt" 2> "$EVIDENCE/turn_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/turn_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/turn_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/turn_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/turn_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/turn_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/turn_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/turn_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/turn_sla.txt" 2> "$EVIDENCE/turn_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/turn_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/turn_sla.txt")"

if diff -u "$EVIDENCE/turn_ocaml.txt" "$EVIDENCE/turn_sla.txt" > "$EVIDENCE/turn_diff.txt"; then
  echo "PASS turn object-mode differential: $(wc -l < "$EVIDENCE/turn_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/turn_verdict.txt"
else
  echo "FAIL turn object-mode differential" | tee "$EVIDENCE/turn_verdict.txt"
  head -60 "$EVIDENCE/turn_diff.txt"
  exit 1
fi
step "done"
