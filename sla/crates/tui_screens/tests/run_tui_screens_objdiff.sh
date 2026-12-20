#!/usr/bin/env bash
# tui_screens object-mode differential. The oracle compiles the
# real lib/tui_screens.ml (oracle_src/tui_screens.ml verbatim,
# with lib/json.ml, lib/qr.ml, lib/tui_theme.ml,
# lib/tui_keybind.ml verbatim and narrow faces of Tui, Tui_util,
# Tui_dialog, Tui_dialogs, Worktree, Tui_feature, Stats_debug)
# and dumps canonical lines for the screen surfaces.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_screens"
SIBLING="$(dirname "$REPO_ROOT")"
EVIDENCE="${EVIDENCE:-$SIBLING/evidence/tui_screens}"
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
for f in json.ml tui_theme.ml tui_util.ml tui.ml qr.ml tui_keybind.ml \
         stats_debug.ml tui_feature.ml tui_dialog.ml tui_dialogs.ml \
         worktree.ml tui_screens.ml; do
  cp "$CRATE/tests/oracle_src/$f" "$WORK/"
done
cp "$CRATE/tests/oracle_tui_screens.ml" "$WORK/"
timeout 180 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/tui_theme.ml" "$WORK/tui_util.ml" "$WORK/tui.ml" \
  "$WORK/qr.ml" "$WORK/tui_keybind.ml" "$WORK/stats_debug.ml" \
  "$WORK/tui_feature.ml" "$WORK/tui_dialog.ml" "$WORK/tui_dialogs.ml" \
  "$WORK/worktree.ml" "$WORK/tui_screens.ml" \
  "$WORK/oracle_tui_screens.ml" > "$EVIDENCE/tui_screens_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_screens_oracle_build.log"; exit 1; }
TZ=UTC0 timeout 180 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_screens_ocaml.txt" 2> "$EVIDENCE/tui_screens_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tui_screens_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tui_screens_ocaml.txt")"

step "dump-sa"
timeout 300 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_screens_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tui_screens_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tui_screens_dump.err"; exit 1; }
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
  timeout 180 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 300 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/tui_screens_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tui_screens_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 180 "$WORK/unit.bin" > "$EVIDENCE/tui_screens_sla.txt" 2> "$EVIDENCE/tui_screens_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tui_screens_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tui_screens_sla.txt")"

if diff -u "$EVIDENCE/tui_screens_ocaml.txt" "$EVIDENCE/tui_screens_sla.txt" > "$EVIDENCE/tui_screens_diff.txt"; then
  echo "PASS tui_screens object-mode differential: $(wc -l < "$EVIDENCE/tui_screens_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/tui_screens_verdict.txt"
else
  echo "FAIL tui_screens object-mode differential" | tee "$EVIDENCE/tui_screens_verdict.txt"
  head -80 "$EVIDENCE/tui_screens_diff.txt"
  exit 1
fi
step "done"
