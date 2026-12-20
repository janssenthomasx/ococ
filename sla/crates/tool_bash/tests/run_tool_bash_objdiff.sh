#!/usr/bin/env bash
# tool_bash whole-mode differential. The oracle runs the
# real lib/tool_bash.ml (over real json, shell_result,
# file_access, shell_analysis, which_util, deps and
# global_paths, plus mirror stubs for shell_select,
# tool_read, tui_util, message, background_jobs and
# permission) against real /bin/sh children in temp
# dirs. The SLA side ports tool_bash with the host
# transport (spawn/wait/clock/cancel/filesystem facts)
# scripted as injected TbHost facts mirroring the same
# outcomes (G285-G289).
# Route: TEST_SLA --dump-sa -> SA build-asm whole ->
# as/ld -> native run. Every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_bash"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ac2-evidence/tool_bash}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK/build" "$WORK/tmp"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
BUILD="$WORK/build"
for m in json shell_result file_access shell_analysis which_util deps global_paths tool_bash; do
  cp "$REPO_ROOT/lib/$m.ml" "$BUILD/$m.ml"
done
cp "$CRATE/tests/message_stub.ml" "$BUILD/message.ml"
cp "$CRATE/tests/permission_stub.ml" "$BUILD/permission.ml"
cp "$CRATE/tests/background_jobs_stub.ml" "$BUILD/background_jobs.ml"
cp "$CRATE/tests/shell_select_stub.ml" "$BUILD/shell_select.ml"
cp "$CRATE/tests/tool_read_stub.ml" "$BUILD/tool_read.ml"
cp "$CRATE/tests/tui_util_stub.ml" "$BUILD/tui_util.ml"
cp "$CRATE/tests/tool_bash_oracle.ml" "$BUILD/"
timeout 120 "$OCAMLC" -thread -I "$BUILD" -o "$BUILD/oracle.bc" \
  unix.cma threads.cma \
  "$BUILD/json.ml" "$BUILD/message.ml" "$BUILD/permission.ml" \
  "$BUILD/which_util.ml" "$BUILD/global_paths.ml" "$BUILD/deps.ml" \
  "$BUILD/file_access.ml" "$BUILD/shell_result.ml" \
  "$BUILD/shell_analysis.ml" "$BUILD/shell_select.ml" \
  "$BUILD/tool_read.ml" "$BUILD/tui_util.ml" \
  "$BUILD/background_jobs.ml" "$BUILD/tool_bash.ml" \
  "$BUILD/tool_bash_oracle.ml" \
  > "$EVIDENCE/tool_bash_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/tool_bash_oracle_build.log"; exit 1; }

step "run oracle"
(cd "$WORK" && timeout 120 env -i \
  HOME="$WORK/home" PATH="/usr/bin:/bin" TMPDIR="$WORK/tmp" \
  OCAMLLIB="$OCAMLLIB" CAML_LD_LIBRARY_PATH="$CAML_LD_LIBRARY_PATH" \
  "$OCAMLRUN" "$BUILD/oracle.bc" "$WORK" \
  > "$EVIDENCE/tool_bash_ocaml.txt" 2> "$EVIDENCE/tool_bash_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/tool_bash_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/tool_bash_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_bash_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_bash_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/tool_bash_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/tool_bash_build.err" \
  || { echo "BUILD FAILED"; grep -m5 "error" "$EVIDENCE/tool_bash_build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }

TB_PASSWD="$(python3 - <<'PYEOF'
entries = []
with open("/etc/passwd") as fh:
    for line in fh:
        parts = line.rstrip("\n").split(":")
        if len(parts) >= 6 and parts[0] and parts[5]:
            entries.append(parts[0] + "=" + parts[5])
print(";".join(entries))
PYEOF
)"
TB_GIT_ANCESTORS="$(python3 - "$WORK" <<'PYEOF'
import os, sys
d = sys.argv[1]
hits = []
while True:
    if os.path.exists(os.path.join(d, ".git")) or os.path.exists(os.path.join(d, ".hg")):
        hits.append(d)
    parent = os.path.dirname(d)
    if parent == d:
        break
    d = parent
print(":".join(hits))
PYEOF
)"

step "native run"
(ulimit -s unlimited; timeout 120 env -i \
  TB_WORK="$WORK" TB_PASSWD="$TB_PASSWD" TB_GIT_ANCESTORS="$TB_GIT_ANCESTORS" \
  "$WORK/unit.bin" > "$EVIDENCE/tool_bash_sla.txt" 2> "$EVIDENCE/tool_bash_sla_err.log") \
  || { echo "SLA RUN FAILED"; tail -10 "$EVIDENCE/tool_bash_sla_err.log"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/tool_bash_sla.txt")"

if diff -u "$EVIDENCE/tool_bash_ocaml.txt" "$EVIDENCE/tool_bash_sla.txt" > "$EVIDENCE/tool_bash_diff.txt"; then
  lines=$(wc -l < "$EVIDENCE/tool_bash_ocaml.txt")
  echo "PASS tool_bash differential: $lines lines, 0 diff" | tee "$EVIDENCE/tool_bash_verdict.txt"
else
  echo "FAIL tool_bash differential" | tee "$EVIDENCE/tool_bash_verdict.txt"
  head -100 "$EVIDENCE/tool_bash_diff.txt"
  exit 1
fi
