#!/usr/bin/env bash
# tool_glob object-mode differential: oracle (real lib/tool_glob.ml
# with stubbed host modules + a fake rg script, so run_rg's
# fork/pipe/select path runs for real) vs SLA port compiled natively.
# Host facts on the SLA side are injected per case (TODO(G79)).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_glob"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-s-evidence/tool_glob}"
FIX="$EVIDENCE/fix"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"; OCAMLRUN="$HOME_TC/bin/ocamlrun"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"; WORK="$(mktemp -d)"; trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
cd "$REPO_ROOT"

step "fixture"
rm -rf "$FIX"
mkdir -p "$FIX/proj/src/sub"
echo hi > "$FIX/file.txt"
mkfifo "$FIX/fifo"
ln -s proj "$FIX/linkdir"
ln -s file.txt "$FIX/linkfile"
ln -s nowhere "$FIX/dangling"
cat > "$EVIDENCE/fake-rg" <<'RG'
#!/bin/sh
printf '%s\n' "$@" > "$TG_ARGS_FILE"
if [ -n "$TG_RG_SLEEP" ]; then sleep "$TG_RG_SLEEP"; fi
if [ -n "$TG_RG_LINES" ]; then cat "$TG_RG_LINES"; fi
if [ -n "$TG_RG_STDERR" ]; then cat "$TG_RG_STDERR" >&2; fi
exit "${TG_RG_CODE:-0}"
RG
chmod +x "$EVIDENCE/fake-rg"

step "oracle"
cp lib/json.ml lib/message.ml lib/tool_glob.ml "$WORK/"
cp "$CRATE/tests/stubs/file_access.ml" "$CRATE/tests/stubs/tool_read.ml" \
   "$CRATE/tests/stubs/global_paths.ml" "$CRATE/tests/stubs/which_util.ml" \
   "$CRATE/tests/stubs/deps.ml" "$WORK/"
# Tool_bash stub: utf8_lossy extracted verbatim from lib/tool_bash.ml.
python3 - "$REPO_ROOT/lib/tool_bash.ml" "$WORK/tool_bash.ml" <<'PY'
import sys
src = open(sys.argv[1]).read()
start = src.index("let utf8_lossy")
end = src.index("  Buffer.contents buf", start) + len("  Buffer.contents buf")
open(sys.argv[2], "w").write(src[start:end] + "\n")
PY
cp "$CRATE/tests/tool_glob_oracle.ml" "$WORK/oracle.ml"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/file_access.ml" "$WORK/tool_read.ml" \
  "$WORK/global_paths.ml" "$WORK/which_util.ml" "$WORK/deps.ml" "$WORK/tool_bash.ml" \
  "$WORK/tool_glob.ml" "$WORK/oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -8 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 env -u HOME "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -8 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_glob_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -8 "$EVIDENCE/dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PY'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
open(sys.argv[2], "w").write("\n".join(["@extern main() -> " + sig] + externs) + "\n")
PY
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" || { echo "RUNTIME FAILED"; tail -5 "$EVIDENCE/runtime.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"
if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS tool_glob object-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL tool_glob object-mode differential" | tee "$EVIDENCE/verdict.txt"; head -40 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
