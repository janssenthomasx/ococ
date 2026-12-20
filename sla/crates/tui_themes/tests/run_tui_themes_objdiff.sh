#!/usr/bin/env bash
# tui_themes object-mode differential. The oracle compiles the
# real lib/tui_themes.ml with real dependency copies (json,
# tui_theme, fuzzy, fuzzy_accents; tui_util trimmed to the
# decode function Fuzzy uses) and dumps ansi/oklch probes,
# every built-in theme in both modes, v1/v2 resolution,
# registry, discovery over a real /tmp tree, system theme
# generation and config selection.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_themes"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-u-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/"
cp "$CRATE/tests/oracle_tui_themes.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/fuzzy_accents.ml" "$WORK/tui_util.ml" \
  "$WORK/fuzzy.ml" "$WORK/tui_theme.ml" "$WORK/tui_themes.ml" \
  "$WORK/oracle_tui_themes.ml" > "$EVIDENCE/tui_themes_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_themes_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_themes_ocaml.txt" 2> "$EVIDENCE/tui_themes_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_themes_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_themes_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_themes_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tui_themes_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_themes_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/tui_themes_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_themes_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tui_themes_sla.txt" 2> "$EVIDENCE/tui_themes_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_themes_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_themes_sla.txt")"

if diff -u "$EVIDENCE/tui_themes_ocaml.txt" "$EVIDENCE/tui_themes_sla.txt" > "$EVIDENCE/tui_themes_diff.txt"; then
  echo "PASS tui_themes object-mode differential: $(wc -l < "$EVIDENCE/tui_themes_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_themes_verdict.txt"
else
  echo "FAIL tui_themes object-mode differential" | tee "$EVIDENCE/tui_themes_verdict.txt"
  head -60 "$EVIDENCE/tui_themes_diff.txt"
  exit 1
fi
step "done"
