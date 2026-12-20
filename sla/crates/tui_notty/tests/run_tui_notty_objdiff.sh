#!/usr/bin/env bash
# tui_notty whole-mode differential: OCaml oracle (real
# lib/tui_notty.ml + lib/tui_util.ml with scripted Notty /
# Notty_unix / Tui / Tui_dialog / Session stubs and C
# term-restore stubs) vs SLA port compiled natively
# (dump-sa -> bear build-asm whole -> as/ld -> run).
# Seconds-level: every step capped at 120s.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_notty"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ae3-evidence/tui_notty}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
OCAMLMKLIB="${OCAMLMKLIB:-$HOME_TC/bin/ocamlmklib}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
mkdir -p "$WORK/oracle"
t0=$(date +%s); step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
rm -rf "$WORK/oracle"; mkdir -p "$WORK/oracle"
cp "$CRATE/tests/oracle_src/"*.ml "$WORK/oracle/"
cp "$CRATE/tests/oracle_src/term_restore_stubs.c" "$WORK/oracle/"
cp "$CRATE/tests/tui_notty_oracle.ml" "$WORK/oracle/"
cd "$WORK/oracle"
timeout 120 "$OCAMLC" -c term_restore_stubs.c > "$EVIDENCE/oracle_c_build.log" 2>&1 \
  || { echo "C STUB BUILD FAILED"; tail -20 "$EVIDENCE/oracle_c_build.log"; exit 1; }
timeout 120 "$OCAMLMKLIB" -o term_restore term_restore_stubs.o -lutil >> "$EVIDENCE/oracle_c_build.log" 2>&1 \
  || { echo "MKLIB FAILED"; tail -20 "$EVIDENCE/oracle_c_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK/oracle" -o "$WORK/oracle/oracle" \
  unix.cma threads.cma \
  "$WORK/oracle/tui_theme.ml" "$WORK/oracle/tui_themes.ml" \
  "$WORK/oracle/tui_util.ml" "$WORK/oracle/notty.ml" \
  "$WORK/oracle/notty_unix.ml" "$WORK/oracle/session.ml" \
  "$WORK/oracle/tui.ml" "$WORK/oracle/tui_dialog.ml" \
  "$WORK/oracle/tui_notty.ml" -dllib -lterm_restore \
  "$WORK/oracle/tui_notty_oracle.ml" > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
rm -f "$WORK/oracle/clog.txt"
TN_REPORT="$EVIDENCE/oracle.out" TN_CAPTURE="$WORK/oracle/capture.bin" \
TN_CLOG="$WORK/oracle/clog.txt" \
CAML_LD_LIBRARY_PATH="$WORK/oracle:$OCAMLLIB/stublibs:$OCAMLLIB" \
timeout 120 "$OCAMLRUN" "$WORK/oracle/oracle" > "$EVIDENCE/oracle_stdout.log" 2> "$EVIDENCE/oracle.err" \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/oracle.err"; exit 1; }
step "oracle atexit"
rm -f "$WORK/oracle/clog_atexit.txt" "$WORK/oracle/capture_atexit.bin"
TN_REPORT="$WORK/oracle/atexit_report.txt" TN_CAPTURE="$WORK/oracle/capture_atexit.bin" \
TN_CLOG="$WORK/oracle/clog_atexit.txt" \
CAML_LD_LIBRARY_PATH="$WORK/oracle:$OCAMLLIB/stublibs:$OCAMLLIB" \
timeout 120 "$OCAMLRUN" "$WORK/oracle/oracle" atexit > "$EVIDENCE/oracle_atexit_stdout.log" 2> "$EVIDENCE/oracle_atexit.err" \
  || { echo "ORACLE ATEXIT RUN FAILED"; tail -10 "$EVIDENCE/oracle_atexit.err"; exit 1; }
python3 - "$WORK/oracle/capture_atexit.bin" "$WORK/oracle/clog_atexit.txt" "$EVIDENCE/oracle.out" <<'PYEOF2'
import sys
cap = open(sys.argv[1], 'rb').read()
def esc(b):
    out = []
    for x in b:
        if x == 92:
            out.append('\\\\')
        elif 32 <= x <= 126:
            out.append(chr(x))
        else:
            out.append('\\x%02x' % x)
    return ''.join(out)
lines = []
lines.append('atexit.out=' + esc(cap))
clog = []
try:
    clog = open(sys.argv[2], 'rb').read().split(b'\n')
except FileNotFoundError:
    clog = []
clog = [c for c in clog if c != b'']
lines.append('atexit.clogcount=%d' % len(clog))
for i, c in enumerate(clog):
    lines.append('atexit.clog%d=%s' % (i, esc(c)))
with open(sys.argv[3], 'a') as f:
    f.write('\n'.join(lines) + '\n')
PYEOF2
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.out")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_notty_harness.sla" > "$WORK/harness.sa" 2> "$EVIDENCE/harness_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/harness_dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" 2> "$EVIDENCE/harness_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/harness_build.err"; exit 1; }
sed -i -E 's/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, 2100000000/' "$WORK/harness.s"
timeout 120 as -o "$WORK/harness.o" "$WORK/harness.s" && timeout 120 ld -o "$WORK/harness" "$WORK/harness.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/harness" > "$EVIDENCE/sla.out" 2> "$EVIDENCE/sla.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/sla.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.out")"

if diff -u "$EVIDENCE/oracle.out" "$EVIDENCE/sla.out" > "$EVIDENCE/diff.txt"; then
  echo "PASS tui_notty whole-mode differential: $(wc -l < "$EVIDENCE/oracle.out") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL tui_notty whole-mode differential" | tee "$EVIDENCE/verdict.txt"
  head -100 "$EVIDENCE/diff.txt"
  exit 1
fi
step "done"
