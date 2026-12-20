#!/usr/bin/env bash
# sqrequest object-mode differential. The OCaml oracle runs
# the real lib/sqrequest.ml on a fixture tree under $WORK
# (sqrequest candidates next to the oracle binary, PATH
# dirs, env overrides, real chmod, real Debug_log file);
# the SLA harness injects the same fixture as SqState
# facts. Oracle output paths are normalized $WORK -> /w.
# The oracle is a -custom bytecode executable (sq_stub.c
# provides unsetenv, absent from OCaml 4.14's Unix), so
# /proc/self/exe, Sys.executable_name and argv0 all name
# $WORK/oracle.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/sqrequest"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-v-evidence/sqrequest}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
rm -rf /tmp/sqreq.* 2>/dev/null
WORK="$(mktemp -d /tmp/sqreq.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/global_paths.ml" "$REPO_ROOT/lib/debug_log.ml" "$REPO_ROOT/lib/sqrequest.ml" "$WORK/"
cp "$CRATE/tests/sqrequest_oracle.ml" "$CRATE/tests/sq_stub.c" "$WORK/"
(cd "$WORK" && timeout 120 "$OCAMLC" -c sq_stub.c) > "$EVIDENCE/sqrequest_oracle_build.log" 2>&1 \
  || { echo "STUB BUILD FAILED"; tail -20 "$EVIDENCE/sqrequest_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLC" -custom -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/sq_stub.o" \
  "$WORK/json.ml" "$WORK/global_paths.ml" "$WORK/debug_log.ml" "$WORK/sqrequest.ml" \
  "$WORK/sqrequest_oracle.ml" >> "$EVIDENCE/sqrequest_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/sqrequest_oracle_build.log"; exit 1; }
mkdir -p "$WORK/fix" "$WORK/cwd" "$WORK/xdg"
SQWORK="$WORK" XDG_DATA_HOME="$WORK/xdg" timeout 120 "$WORK/oracle" > "$EVIDENCE/sqrequest_ocaml_raw.txt" 2> "$EVIDENCE/sqrequest_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/sqrequest_oracle_err.log"; exit 1; }
python3 - "$EVIDENCE/sqrequest_ocaml_raw.txt" "$EVIDENCE/sqrequest_ocaml.txt" "$WORK" <<'PYEOF'
import sys
src = open(sys.argv[1]).read()
src = src.replace(sys.argv[3], "/w")
open(sys.argv[2], "w").write(src)
PYEOF
step "oracle lines: $(wc -l < "$EVIDENCE/sqrequest_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/sqrequest_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/sqrequest_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/sqrequest_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/sqrequest_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/sqrequest_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sqrequest_sla.txt" 2> "$EVIDENCE/sqrequest_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/sqrequest_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sqrequest_sla.txt")"

if diff -u "$EVIDENCE/sqrequest_ocaml.txt" "$EVIDENCE/sqrequest_sla.txt" > "$EVIDENCE/sqrequest_diff.txt"; then
  echo "PASS sqrequest object-mode differential: $(wc -l < "$EVIDENCE/sqrequest_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/sqrequest_verdict.txt"
else
  echo "FAIL sqrequest object-mode differential" | tee "$EVIDENCE/sqrequest_verdict.txt"
  head -60 "$EVIDENCE/sqrequest_diff.txt"
  exit 1
fi
step "done"
