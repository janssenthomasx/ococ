#!/usr/bin/env bash
# tool_output object-mode differential. Two identical
# fixture trees (fix/ oracle, fixsla/ SLA): data/ writable,
# data2/tool-output a regular file, blocker file with
# data3 under it, data4/tool-output retention files at
# fixed mtimes around now=1700000000. The oracle seeds
# Random 42; the SLA side gets the same Random.int 256
# sequence via TO_RNG. Saved-file names embed wall-clock
# time: normalized to tool_ID in outputs, and the saved
# file contents are compared as a sorted hash set.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tool_output"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-p-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }
E=1700000000

build_fixture() {
  local F="$1"
  mkdir -p "$F/data" "$F/data2" "$F/data4/tool-output"
  echo x > "$F/data2/tool-output"
  echo x > "$F/blocker"
  local D="$F/data4/tool-output"
  echo old > "$D/tool_000000000001"; touch -d "@$((E-8*86400))" "$D/tool_000000000001"
  echo new > "$D/tool_000000000002"; touch -d "@$((E-86400))" "$D/tool_000000000002"
  echo old > "$D/tool_000000000003"; touch -d "@$((E-7*86400-3600))" "$D/tool_000000000003"
  echo new > "$D/tool_000000000004"; touch -d "@$((E-7*86400+3600))" "$D/tool_000000000004"
  echo x > "$D/other.txt"; touch -d "@$((E-30*86400))" "$D/other.txt"
  echo x > "$D/tool_ZZZZZZZZZZZZ"; touch -d "@$((E-30*86400))" "$D/tool_ZZZZZZZZZZZZ"
  echo old > "$F/data4/target_old"; touch -d "@$((E-8*86400))" "$F/data4/target_old"
  echo new > "$F/data4/target_new"; touch -d "@$((E-86400))" "$F/data4/target_new"
  ln -s ../target_old "$D/tool_000000000005"
  ln -s ../target_new "$D/tool_000000000006"
  ln -s ../nonexistent "$D/tool_000000000007"
}
build_fixture "$WORK/fix"
build_fixture "$WORK/fixsla"

step "rng sequence"
cat > "$WORK/rnggen.ml" <<'EOF'
let () =
  Random.init 42;
  let parts = List.init 600 (fun _ -> string_of_int (Random.int 256)) in
  print_string (String.concat "," parts)
EOF
timeout 60 "$OCAMLC" -o "$WORK/rnggen" "$WORK/rnggen.ml" > "$EVIDENCE/tool_output_rnggen.log" 2>&1 \
  || { echo "RNGGEN BUILD FAILED"; tail -5 "$EVIDENCE/tool_output_rnggen.log"; exit 1; }
TO_RNG="$(timeout 60 "$OCAMLRUN" "$WORK/rnggen")"

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tui_util.ml" "$REPO_ROOT/lib/tool_output.ml" "$WORK/"
cp "$CRATE/tests/tool_output_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/tui_util.ml" "$WORK/tool_output.ml" \
  "$WORK/tool_output_oracle.ml" > "$EVIDENCE/tool_output_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tool_output_oracle_build.log"; exit 1; }
FIXDIR="$WORK/fix" timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tool_output_ocaml_raw.txt" 2> "$EVIDENCE/tool_output_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/tool_output_oracle_err.log"; exit 1; }
sed -e "s|$WORK/fix|/fix|g" -e 's/tool_[0-9a-f]\{12\}[0-9A-Za-z]\{14\}/tool_ID/g' \
  "$EVIDENCE/tool_output_ocaml_raw.txt" > "$EVIDENCE/tool_output_ocaml.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/tool_output_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/tool_output_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/tool_output_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/tool_output_dump.err"; exit 1; }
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
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/tool_output_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/tool_output_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; FIXDIR="$WORK/fixsla" TO_RNG="$TO_RNG" timeout 120 "$WORK/unit.bin" > "$EVIDENCE/tool_output_sla_raw.txt" 2> "$EVIDENCE/tool_output_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/tool_output_run.err"; exit 1; }
sed -e "s|$WORK/fixsla|/fix|g" -e 's/tool_[0-9a-f]\{12\}[0-9A-Za-z]\{14\}/tool_ID/g' \
  "$EVIDENCE/tool_output_sla_raw.txt" > "$EVIDENCE/tool_output_sla.txt"
step "sla lines: $(wc -l < "$EVIDENCE/tool_output_sla.txt")"

# saved-file contents as sorted hash sets
( cd "$WORK/fix/data/tool-output" 2>/dev/null && for f in *; do sha256sum "$f"; done | awk '{print $1}' | sort ) > "$EVIDENCE/tool_output_saved_ocaml.txt"
( cd "$WORK/fixsla/data/tool-output" 2>/dev/null && for f in *; do sha256sum "$f"; done | awk '{print $1}' | sort ) > "$EVIDENCE/tool_output_saved_sla.txt"

ok=1
if ! diff -u "$EVIDENCE/tool_output_ocaml.txt" "$EVIDENCE/tool_output_sla.txt" > "$EVIDENCE/tool_output_diff.txt"; then ok=0; fi
if ! diff -u "$EVIDENCE/tool_output_saved_ocaml.txt" "$EVIDENCE/tool_output_saved_sla.txt" > "$EVIDENCE/tool_output_saved_diff.txt"; then ok=0; fi
if [ $ok -eq 1 ]; then
  echo "PASS tool_output object-mode differential: $(wc -l < "$EVIDENCE/tool_output_ocaml.txt") lines, 0 diff, saved-file hashes equal" | tee "$EVIDENCE/tool_output_verdict.txt"
else
  echo "FAIL tool_output object-mode differential" | tee "$EVIDENCE/tool_output_verdict.txt"
  head -60 "$EVIDENCE/tool_output_diff.txt"
  head -20 "$EVIDENCE/tool_output_saved_diff.txt"
  exit 1
fi
step "done"
