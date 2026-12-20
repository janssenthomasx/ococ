#!/usr/bin/env bash
# tool_grep native differential: oracle (real lib/tool_grep.ml +
# lib/tool_glob.ml with stubbed host modules + fake rg, so run_rg's
# fork/pipe/select path runs for real) vs SLA port, whole route.
# Host facts on the SLA side are injected per case (TODO(G174)).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_grep"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-w-evidence/tool_grep}"
FIX="$EVIDENCE/fix"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="$HOME_TC/bin/ocamlc.opt"; OCAMLRUN="$HOME_TC/bin/ocamlrun"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"; rm -rf "$WORK"; mkdir -p "$WORK"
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
cp lib/json.ml lib/message.ml lib/tool_glob.ml lib/tool_grep.ml "$WORK/"
cp "$CRATE/tests/stubs/file_access.ml" "$CRATE/tests/stubs/tool_read.ml" \
   "$CRATE/tests/stubs/global_paths.ml" "$CRATE/tests/stubs/which_util.ml" \
   "$CRATE/tests/stubs/deps.ml" "$WORK/"
python3 - "$REPO_ROOT/lib/tool_bash.ml" "$WORK/tool_bash.ml" <<'PY'
import sys
src = open(sys.argv[1]).read()
start = src.index("let utf8_lossy")
end = src.index("  Buffer.contents buf", start) + len("  Buffer.contents buf")
open(sys.argv[2], "w").write(src[start:end] + "\n")
PY
cp "$CRATE/tests/tool_grep_oracle.ml" "$WORK/oracle.ml"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/file_access.ml" "$WORK/tool_read.ml" \
  "$WORK/global_paths.ml" "$WORK/which_util.ml" "$WORK/deps.ml" "$WORK/tool_bash.ml" \
  "$WORK/tool_glob.ml" "$WORK/tool_grep.ml" "$WORK/oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -8 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 env -u HOME "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -8 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_grep_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -8 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"
if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS tool_grep native differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL tool_grep native differential" | tee "$EVIDENCE/verdict.txt"; head -40 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
