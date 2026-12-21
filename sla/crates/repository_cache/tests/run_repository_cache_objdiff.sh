#!/usr/bin/env bash
# repository_cache object-mode differential: OCaml oracle
# (lib/repository_cache.ml, run twice, byte-identical) vs SLA
# port via dump-sa -> build-js -> node (JS leg) and, unless
# SKIP_NATIVE=1, dump-sa -> build-asm --object + runtime -> ld
# -> run (native leg, xiaomao bear-SA rerun). FN_SIZE default
# 5000, never raise. ORACLE_ONLY=1 stops after oracle leg.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/repository_cache"
EVIDENCE="${EVIDENCE:-$HOME/workspace/v_extends/ococ-ad8/repository_cache}"
HOME_TC="$HOME/workspace/toolchain/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/ocaml-sci-merge/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/ocaml-sci-merge/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/sci}"
export SA_MAX_SOURCE_BYTES="${SA_MAX_SOURCE_BYTES:-536870912}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/repository.ml" \
   "$REPO_ROOT/lib/repository_cache.ml" \
   "$CRATE/tests/repository_cache_oracle.ml" "$WORK/"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -I "$WORK" \
   -o oracle unix.cma threads.cma json.ml repository.ml \
   repository_cache.ml repository_cache_oracle.ml) \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
for i in 1 2; do
  timeout 120 "$OCAMLRUN" "$WORK/oracle" \
    > "$EVIDENCE/ocaml$i.txt" 2> "$EVIDENCE/oracle_err$i.log" \
    || { echo "ORACLE RUN FAILED $i"; tail -5 "$EVIDENCE/oracle_err$i.log"; exit 1; }
done
cp "$EVIDENCE/ocaml1.txt" "$EVIDENCE/ocaml.txt"
diff -q "$EVIDENCE/ocaml1.txt" "$EVIDENCE/ocaml2.txt" > /dev/null \
  || { echo "FAIL oracle not byte-identical x2"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/ocaml.txt") (byte-identical x2)"
[ -s "$EVIDENCE/ocaml.txt" ] || { echo "ORACLE EMPTY"; exit 1; }
if [ "${ORACLE_ONLY:-0}" = "1" ]; then
  echo "ORACLE_ONLY: stopping after oracle leg (WIP, not PASS)"; exit 0
fi

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/repository_cache_harness.sla" \
  > "$EVIDENCE/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; grep -v fn-size-guard "$EVIDENCE/dump.err" | head -5; exit 1; }
step "unit lines: $(wc -l < "$EVIDENCE/unit.sa")"
step "JS leg (build-js -> node)"
(ulimit -s unlimited; timeout 300 "$SA" --fn-size-error "${FN_SIZE:-5000}" \
   build-js "$EVIDENCE/unit.sa" -o "$EVIDENCE/harness.mjs") \
  2> "$EVIDENCE/buildjs.err" \
  || { echo "BUILD-JS FAILED"; tail -5 "$EVIDENCE/buildjs.err"; exit 1; }
timeout 300 node --jitless --stack-size=8000 --max-old-space-size=2048 \
  "$EVIDENCE/harness.mjs" > "$EVIDENCE/js.txt" 2> "$EVIDENCE/js.err"
js_rc=$?
js_lines=$(wc -l < "$EVIDENCE/js.txt")
oracle_lines=$(wc -l < "$EVIDENCE/ocaml.txt")
if [ "$js_rc" -eq 0 ] && [ "$js_lines" -eq "$oracle_lines" ]; then
  if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/js.txt" > "$EVIDENCE/js_diff.txt"; then
    step "JS differential: $js_lines lines, 0 diff"
  else
    echo "FAIL JS differential"; head -60 "$EVIDENCE/js_diff.txt"; exit 1
  fi
else
  head -n "$js_lines" "$EVIDENCE/ocaml.txt" > "$WORK/prefix.txt"
  if diff -u "$WORK/prefix.txt" "$EVIDENCE/js.txt" > "$EVIDENCE/js_diff.txt"; then
    step "JS differential: PREFIX $js_lines/$oracle_lines lines, 0 diff; node rc=$js_rc (WIP, not PASS)"
  else
    echo "FAIL JS differential (prefix)"; head -60 "$EVIDENCE/js_diff.txt"; exit 1
  fi
fi
if [ "${SKIP_NATIVE:-0}" = "1" ]; then
  echo "SKIP_NATIVE: oracle + dump-sa + JS verified; native pending bear SA rerun (WIP, not PASS)"
  exit 0
fi

cp "$EVIDENCE/unit.sa" "$WORK/unit.sa"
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
  timeout 120 "$SA" --fn-size-error "${FN_SIZE:-5000}" build-asm \
    "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" \
    2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout "${BUILD_TIMEOUT:-120}" "$SA" --fn-size-error "${FN_SIZE:-5000}" \
  build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" \
  2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" \
  && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout "${RUN_TIMEOUT:-120}" "$WORK/unit.bin" \
   > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/run.err"; exit 1; }
if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS object-mode differential: $(wc -l < "$EVIDENCE/ocaml.txt") lines, 0 diff" \
    | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL object-mode differential" | tee "$EVIDENCE/verdict.txt"
  head -60 "$EVIDENCE/diff.txt"; exit 1
fi
step "done"
