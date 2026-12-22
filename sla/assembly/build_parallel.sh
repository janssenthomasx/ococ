#!/bin/bash
# Parallel whole-program build (<=99s target) + incremental rebuilds.
# Usage: build_parallel.sh <repo> <workdir> [K]
# Env: TEST_SLA, SA, SA_STD_PATH (defaults: 25027 layout under <repo>)
set -u
REPO=${1:?repo}; WORK=${2:?workdir}; K=${3:-8}
TEST_SLA=${TEST_SLA:-$REPO/test_sla.exe}
SA=${SA:-$REPO/sa_main.exe}
export SA_STD_PATH=${SA_STD_PATH:-/media/vdb/xiaomao/sci-local}
export SA_HEAP_BYTES=2147483648 SA_MAX_SOURCE_BYTES=536870912
ulimit -s unlimited
mkdir -p "$WORK/units" "$WORK/obj"
T0=$(date +%s.%N)
tlog() { python3 -c "print(f'[{float(\"$(date +%s.%N)\")-float(\"$T0\"):.1f}s] $1')"; }

# 1. assemble units (hash-skip: assemble is cheap, always run)
CRATES=$(ls "$REPO/sla/crates" | tr '\n' ' ')
t0=$(date +%s.%N)
python3 "$REPO/sla/assembly/assemble_units.py" "$WORK/units" "$K" $CRATES \
  --main "$REPO/sla/assembly/full_main.sla" --main-crate cli > "$WORK/assemble_units.log" 2>&1 \
  || { echo ASSEMBLE FAILED; tail -5 "$WORK/assemble_units.log"; exit 1; }
tlog "assemble_units done"

# 2. per-unit dump-sa + strip stubs + build-asm --object + as (parallel, incremental)
build_unit() {
  local i=$1
  local sla="$WORK/units/unit$i.sla" sa="$WORK/obj/unit$i.sa" sax="$WORK/obj/unit$i.x.sa"
  local s="$WORK/obj/unit$i.s" o="$WORK/obj/unit$i.o" h="$WORK/obj/unit$i.hash"
  local stubs
  stubs=$(python3 -c "import json;print(' '.join(json.load(open('$WORK/units/units.json'))['units'][$i]['stubs']))")
  local nh
  nh=$(sha256sum "$sla" | cut -d' ' -f1)
  if [ -f "$o" ] && [ -f "$h" ] && [ "$(cat "$h")" = "$nh" ]; then
    echo "unit$i cached" > "$WORK/obj/unit$i.log"; return 0
  fi
  local t0=$(date +%s.%N)
  "$TEST_SLA" --dump-sa "$sla" > "$sa" 2> "$WORK/obj/unit$i.dump.err" \
    || { echo "unit$i DUMP FAILED" > "$WORK/obj/unit$i.log"; tail -3 "$WORK/obj/unit$i.dump.err" >> "$WORK/obj/unit$i.log"; return 1; }
  local t1=$(date +%s.%N)
  python3 "$REPO/sla/assembly/strip_stubs.py" "$sa" "$sax" $stubs >> "$WORK/obj/unit$i.log" 2>&1
  SA_NO_INLINE=1 "$SA" build-asm "$sax" --object --fn-size-error "${FN_SIZE_ERROR:-5000}" -o "$s" > "$WORK/obj/unit$i.build.err" 2>&1 \
    || { echo "unit$i BUILD FAILED" >> "$WORK/obj/unit$i.log"; tail -5 "$WORK/obj/unit$i.build.err" >> "$WORK/obj/unit$i.log"; return 1; }
  local t2=$(date +%s.%N)
  echo "$nh" > "$WORK/obj/unit$i.shash"
  python3 -c "print(f'unit$i dump={float(\"$t1\")-float(\"$t0\"):.1f}s build={float(\"$t2\")-float(\"$t1\"):.1f}s')" >> "$WORK/obj/unit$i.log"
}
assemble_unit() {
  local i=$1
  local s="$WORK/obj/unit$i.s" o="$WORK/obj/unit$i.o" h="$WORK/obj/unit$i.hash"
  local nh
  nh=$(cat "$WORK/obj/unit$i.shash" 2>/dev/null || echo none)
  if [ -f "$o" ] && [ -f "$h" ] && [ "$(cat "$h")" = "$nh" ]; then return 0; fi
  [ -f "$s" ] || return 1
  local t2=$(date +%s.%N)
  as -o "$o" "$s" || { echo "unit$i AS FAILED" >> "$WORK/obj/unit$i.log"; return 1; }
  local syms
  syms=$(nm "$o" | awk '$2=="T" && $3 ~ /^(__sla_|sa_f___sla_)/ {print $3}')
  if [ -n "$syms" ]; then
    local args=""; for sym in $syms; do args="$args --weaken-symbol=$sym"; done
    objcopy $args "$o" || return 1
  fi
  local t3=$(date +%s.%N)
  echo "$nh" > "$h"
  python3 -c "print(f'unit$i as+weaken={float(\"$t3\")-float(\"$t2\"):.1f}s')" >> "$WORK/obj/unit$i.log"
}
export -f build_unit assemble_unit 2>/dev/null || true
export WORK REPO TEST_SLA SA
seq 0 $((K-1)) | xargs -P "${PAR_B:-4}" -I{} bash -c 'build_unit {}'
tlog "build-asm phase done"
seq 0 $((K-1)) | xargs -P "${PAR_A:-2}" -I{} bash -c 'assemble_unit {}'
FAIL=0
for i in $(seq 0 $((K-1))); do grep -q "FAILED" "$WORK/obj/unit$i.log" && FAIL=1; cat "$WORK/obj/unit$i.log"; done
[ $FAIL = 1 ] && { echo UNITS FAILED; exit 1; }
tlog "units done"

# 3. runtime.o (cached by extern-set hash)
python3 - "$WORK" "$WORK/runtime.sa" <<'PY'
import re, sys, glob
externs, seen = [], set()
sig = "void"
for path in sorted(glob.glob(sys.argv[1] + "/obj/unit*.x.sa")):
    with open(path) as f:
        for line in f:
            if line.startswith("@extern "):
                name = line.split("(")[0].split()[-1]
                if name not in seen: seen.add(name); externs.append(line.rstrip("\n"))
            elif line.startswith("@main"):
                m = re.search(r"@main\(\)\s*->\s*(\w+)", line)
                if m: sig = m.group(1)
            elif line.strip() and not line.startswith("//"):
                break
open(sys.argv[2], "w").write("\n".join([f"@extern main() -> {sig}"] + externs) + "\n")
PY
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$WORK/obj/runtime_$rkey.o" ]; then
  "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$WORK/runtime.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 1000000000/' "$WORK/runtime.s" \
    && as -o "$WORK/obj/runtime_$rkey.o" "$WORK/runtime.s" \
    || { echo RUNTIME FAILED; tail -5 "$WORK/runtime.err"; exit 1; }
fi
tlog "runtime done"

# 4. link
# hark sla-size r20m: identical-code folding by default (ld.lld --icf=all);
# SLA_ICF=0 or no ld.lld falls back to GNU ld.  Verified: 25/25 crates,
# obj harnesses, cli vs OCaml oracle in --object + ICF links.
if [ "${SLA_ICF:-1}" != 0 ] && command -v ld.lld >/dev/null; then SLA_LD="ld.lld --icf=all"; else SLA_LD=ld; fi
$SLA_LD -o "$WORK/opencode-sla" "$WORK"/obj/unit*.o "$WORK/obj/runtime_$rkey.o" 2> "$WORK/ld.err" \
  || { echo LINK FAILED; head -20 "$WORK/ld.err"; exit 1; }
tlog "link done"
ls -la "$WORK/opencode-sla"
