#!/usr/bin/env bash
# store_wiring object-mode differential. The oracle runs
# the real lib/store_wiring.ml against mirror stubs for
# Sqlite_store / Migrations / Session_store / Session /
# Message / Global_paths (tests/stubs/) plus the real
# Json and Credential modules; the driver materializes a
# real sqlite file from the scripted mirror disk before
# each open so probe reads real sqlite3 output. The SLA
# side ports store_wiring plus the same mirrors, with
# probe subprocess outcomes injected from the same disk
# state. Temporary paths are relative on both sides.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/store_wiring"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-v-evidence/store_wiring}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
rm -rf /tmp/tmp.* 2>/dev/null
# Fixed work dir whose basename is CWD: the O15 default-location
# line prints the cwd-normalized slug, which must be stable and
# equal to the SLA side's scripted cwd ("CWD").
WORK="/tmp/swcwd/CWD"
rm -rf "$WORK"
mkdir -p "$WORK"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/credential.ml" \
   "$REPO_ROOT/lib/store_wiring.ml" "$WORK/"
cp "$CRATE/tests/stubs/message.ml" "$CRATE/tests/stubs/session.ml" \
   "$CRATE/tests/stubs/session_store.ml" "$CRATE/tests/stubs/sqlite_store.ml" \
   "$CRATE/tests/stubs/migrations.ml" "$CRATE/tests/stubs/global_paths.ml" \
   "$WORK/"
cp "$CRATE/tests/store_wiring_oracle.ml" "$WORK/"
cat > "$WORK/wrap.sh" <<'EOF'
#!/bin/sh
printf '%s\n' "$*" >> argv.log
exec /usr/bin/sqlite3 "$@"
EOF
cat > "$WORK/sig.sh" <<'EOF'
#!/bin/sh
kill -SEGV $$
EOF
chmod +x "$WORK/wrap.sh" "$WORK/sig.sh"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/message.ml" "$WORK/credential.ml" \
  "$WORK/session.ml" "$WORK/session_store.ml" "$WORK/sqlite_store.ml" \
  "$WORK/global_paths.ml" "$WORK/migrations.ml" \
  "$WORK/store_wiring.ml" "$WORK/store_wiring_oracle.ml" \
  > "$EVIDENCE/store_wiring_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/store_wiring_oracle_build.log"; exit 1; }
(cd "$WORK" && timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/store_wiring_ocaml.txt" 2> "$EVIDENCE/store_wiring_oracle_err.log") \
  || { echo "ORACLE RUN FAILED"; tail -10 "$EVIDENCE/store_wiring_oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/store_wiring_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/store_wiring_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/store_wiring_dump.err" \
  || { echo "DUMP FAILED"; tail -10 "$EVIDENCE/store_wiring_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/store_wiring_build.err" \
  || { echo "BUILD FAILED"; tail -10 "$EVIDENCE/store_wiring_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/store_wiring_sla.txt" 2> "$EVIDENCE/store_wiring_run.err") \
  || { echo "RUN FAILED"; tail -10 "$EVIDENCE/store_wiring_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/store_wiring_sla.txt")"

if diff -u "$EVIDENCE/store_wiring_ocaml.txt" "$EVIDENCE/store_wiring_sla.txt" > "$EVIDENCE/store_wiring_diff.txt"; then
  echo "PASS store_wiring object-mode differential: $(wc -l < "$EVIDENCE/store_wiring_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/store_wiring_verdict.txt"
else
  echo "FAIL store_wiring object-mode differential" | tee "$EVIDENCE/store_wiring_verdict.txt"
  head -80 "$EVIDENCE/store_wiring_diff.txt"
  exit 1
fi
step "done"
