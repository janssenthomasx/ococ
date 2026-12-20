#!/usr/bin/env bash
# pty whole-mode differential: OCaml oracle (real lib/pty.ml
# closure: json, which_util, shell_select, global_paths,
# project_id, websocket + stub faces message/tool_bash/
# machine_link/http_server + scripted C pty host) vs SLA port
# compiled natively (dump-sa -> build-asm whole -> as/ld ->
# native run). Every step capped at 120s. Exit 0 iff canonical
# outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/pty"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-ag2-evidence/pty}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
OCAMLMKLIB="${OCAMLMKLIB:-$HOME_TC/bin/ocamlmklib}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-bce7ff5/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export SA_MAX_SOURCE_BYTES=200000000
mkdir -p "$EVIDENCE"
WORK="$EVIDENCE/work"
CAML_LD_LIBRARY_PATH="$WORK:$CAML_LD_LIBRARY_PATH"
rm -rf "$WORK"
mkdir -p "$WORK/build" "$WORK/home" "$WORK/work/a" "$WORK/stub/scripts" "$WORK/bin"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
ORACLE_ML="json which_util shell_select global_paths project_id websocket"
STUB_ML="message http_server machine_link tool_bash"
for f in $ORACLE_ML; do cp "$REPO_ROOT/lib/$f.ml" "$WORK/"; done
for f in $STUB_ML; do cp "$CRATE/tests/$f.ml" "$WORK/"; done
cp "$REPO_ROOT/lib/pty.ml" "$WORK/"
cp "$CRATE/tests/pty_oracle.ml" "$WORK/"
cp "$CRATE/tests/pty_stub.c" "$WORK/"
ORACLE_FILES=""
for f in $ORACLE_ML $STUB_ML pty; do ORACLE_FILES="$ORACLE_FILES $WORK/$f.ml"; done
timeout 120 "$OCAMLC" -c -I "$OCAMLLIB" -o "$WORK/pty_stub.o" "$WORK/pty_stub.c" \
  > "$EVIDENCE/stub_build.log" 2>&1 \
  || { echo "STUB BUILD FAILED"; tail -20 "$EVIDENCE/stub_build.log"; exit 1; }
timeout 120 "$OCAMLMKLIB" -o "$WORK/pty_stub" "$WORK/pty_stub.o" -cclib -lutil \
  >> "$EVIDENCE/stub_build.log" 2>&1 \
  || { echo "STUB LIB FAILED"; tail -20 "$EVIDENCE/stub_build.log"; exit 1; }
timeout 120 "$OCAMLC" -a -o "$WORK/pty_stub.cma" -dllib -lpty_stub -cclib -lpty_stub \
  >> "$EVIDENCE/stub_build.log" 2>&1 \
  || { echo "STUB CMA FAILED"; tail -20 "$EVIDENCE/stub_build.log"; exit 1; }
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/build/oracle" unix.cma threads.cma \
  "$WORK/pty_stub.cma" $ORACLE_FILES "$WORK/pty_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
export WORK
export PTY_STUB_DIR="$WORK/stub"
ORACLE_ENV=(env -i "HOME=$WORK/home" "PATH=$HOME_TC/bin:/usr/bin:/bin" "SHELL=/bin/bash" "TERM=xterm-256color" "WORK=$WORK" "PTY_STUB_DIR=$WORK/stub" "CAML_LD_LIBRARY_PATH=$WORK:$OCAMLLIB/stublibs:$OCAMLLIB" "OCAMLLIB=$OCAMLLIB")
timeout 120 "${ORACLE_ENV[@]}" "$OCAMLRUN" "$WORK/build/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
# basename self-exec run (oracle copied as main.exe)
cp "$WORK/build/oracle" "$WORK/build/main.exe"
timeout 120 "${ORACLE_ENV[@]}" SCENARIO_ONLY=basename "$OCAMLRUN" "$WORK/build/main.exe" >> "$EVIDENCE/oracle.txt" 2>> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE BASENAME RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
# append canonicalized stderr section + done marker
python3 - "$EVIDENCE/oracle_err.log" "$WORK" >> "$EVIDENCE/oracle.txt" <<'PYEOF'
import re, sys
path, work = sys.argv[1], sys.argv[2]
print("== stderr")
roots = ["rtE","rtF","rtF2","rtH","rtH2","rtI","rtJ","rtJ2","rtBase"]
try:
    lines = open(path, errors="replace").read().splitlines()
except OSError:
    lines = []
for line in lines:
    line = re.sub(r'[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}', 'UUID', line)
    for r in roots:
        line = line.replace(f'"{r}/', '"$WORK/' + r + '/')
        line = line.replace(f' {r}/', ' $WORK/' + r + '/')
    line = re.sub(r'rtG-[a-z0-9]+/', lambda m: '$WORK/' + m.group(0), line)
    line = re.sub(r'rtGS-[a-z0-9]+/', lambda m: '$WORK/' + m.group(0), line)
    print(line)
print("== done")
PYEOF
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/pty_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/dump.err"; exit 1; }
step "build-asm whole"
timeout 120 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/build.err"; exit 1; }
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

for f in oracle sla; do
  python3 - "$EVIDENCE/$f.txt" <<'PYEOF'
import re, sys
p = sys.argv[1]
s = open(p, encoding="utf-8", errors="replace").read()
s = re.sub(r"PATH=[^\x1f]*", "PATH=N", s)
s = re.sub(r"CAML_LD_LIBRARY_PATH=[^\x1f]*", "CAML_LD_LIBRARY_PATH=N", s)
s = re.sub(r"OCAMLLIB=[^\x1f]*", "OCAMLLIB=N", s)
open(p, "w", encoding="utf-8").write(s)
PYEOF
done
if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS pty whole-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL pty whole-mode differential" | tee "$EVIDENCE/verdict.txt"; head -80 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
