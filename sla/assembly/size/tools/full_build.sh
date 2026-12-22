#!/bin/bash
# Full-machine SLA build for the aarch64 sandbox (x86-64 cross binutils), low parallelism.
# Mirrors ococ sla/assembly/build_parallel.sh (K units, dump-sa, strip_stubs, build-asm --object,
# as + objcopy weaken of __sla_* globals, runtime.o, ld), with per-stage timing.
# Usage: full_build.sh <ococ-repo> <workdir> <K> <test_sla> <sa>
# Env: SA_STD_PATH (sa_std root), PAR_B (build-asm jobs, default 1), PAR_A (as jobs, default 1),
#      BASM_ENV (extra env for build-asm, default "SA_NO_INLINE=1" as upstream),
#      FN_SIZE_ERROR (default 5000), HEAP (runtime SA_HEAP_BYTES, default 1000000000),
#      AS_FLAGS (default --reduce-memory-overheads), CROSS (binutils prefix, default x86_64-linux-gnu-),
#      LINKER (default ${CROSS}ld; e.g. "ld.lld"), LDFLAGS_EXTRA, WEAKEN (1 default; 0 = skip objcopy weaken)
set -u
REPO=${1:?repo}; WORK=${2:?workdir}; K=${3:-32}; TEST_SLA=${4:?test_sla}; SA=${5:?sa}
CROSS=${CROSS:-x86_64-linux-gnu-}
export SA_STD_PATH=${SA_STD_PATH:-/workspace/work/sci}
export SA_MAX_SOURCE_BYTES=536870912
BASM_ENV=${BASM_ENV:-SA_NO_INLINE=1}
AS_FLAGS=${AS_FLAGS:---reduce-memory-overheads}
# r20m: ICF link by default (SLA_ICF=0 -> GNU ld)
if [ "${SLA_ICF:-1}" != 0 ]; then LINKER=${LINKER:-ld.lld}; LDFLAGS_EXTRA=${LDFLAGS_EXTRA---icf=all}; else LINKER=${LINKER:-${CROSS}ld}; fi
WEAKEN=${WEAKEN:-1}
# upstream 681808e+ (ef695e0): object units bake SA_HEAP_MB into the alloc-inline bound;
# HEAP_MB sets it for units and runtime alike and makes HEAP match (must agree).
if [ -n "${HEAP_MB:-}" ]; then export SA_HEAP_MB=$HEAP_MB; HEAP=$((HEAP_MB*1048576)); fi
ulimit -s unlimited
mkdir -p "$WORK/units" "$WORK/obj"
now() { date +%s.%N; }
T0=$(now)
tlog() { echo "[$(echo "$(now) - $T0" | bc | xargs printf %.1f)s] $*" | tee -a "$WORK/stages.log"; }
: > "$WORK/stages.log"
tlog "start K=$K test_sla=$TEST_SLA sa=$SA basm_env='$BASM_ENV' as_flags='$AS_FLAGS' linker=$LINKER"

t=$(now)
CRATES=$(ls "$REPO/sla/crates" | tr '\n' ' ')
python3 "$REPO/sla/assembly/assemble_units.py" "$WORK/units" "$K" $CRATES \
  --main "$REPO/sla/assembly/full_main.sla" --main-crate cli > "$WORK/assemble_units.log" 2>&1 \
  || { echo ASSEMBLE FAILED; tail -5 "$WORK/assemble_units.log"; exit 1; }
tlog "assemble_units $(echo "$(now) - $t" | bc)s"

build_unit() {
  local i=$1 W=$WORK
  local sla="$W/units/unit$i.sla" sa="$W/obj/unit$i.sa" sax="$W/obj/unit$i.x.sa" s="$W/obj/unit$i.s"
  local stubs; stubs=$(python3 -c "import json;print(' '.join(json.load(open('$W/units/units.json'))['units'][$i]['stubs']))")
  /usr/bin/time -f "%e %M" -o "$W/obj/unit$i.dump.time" "$TEST_SLA" --dump-sa "$sla" > "$sa" 2> "$W/obj/unit$i.dump.err" \
    || { echo "unit$i DUMP FAILED" > "$W/obj/unit$i.log"; tail -3 "$W/obj/unit$i.dump.err" >> "$W/obj/unit$i.log"; return 1; }
  python3 "$REPO/sla/assembly/strip_stubs.py" "$sa" "$sax" $stubs > /dev/null 2>&1
  rm -f "$sa"
  env $BASM_ENV /usr/bin/time -f "%e %M" -o "$W/obj/unit$i.basm.time" "$SA" build-asm "$sax" --object --fn-size-error "${FN_SIZE_ERROR:-5000}" -o "$s" > "$W/obj/unit$i.build.err" 2>&1 \
    || { echo "unit$i BUILD FAILED" >> "$W/obj/unit$i.log"; grep -v warning "$W/obj/unit$i.build.err" | tail -5 >> "$W/obj/unit$i.log"; return 1; }
  echo "unit$i ok" >> "$W/obj/unit$i.log"
}
assemble_unit() {
  local i=$1 W=$WORK
  local s="$W/obj/unit$i.s" o="$W/obj/unit$i.o"
  [ -f "$s" ] || return 1
  /usr/bin/time -f "%e %M" -o "$W/obj/unit$i.as.time" ${CROSS}as $AS_FLAGS -o "$o" "$s" 2> "$W/obj/unit$i.as.err" \
    || { echo "unit$i AS FAILED" >> "$W/obj/unit$i.log"; tail -3 "$W/obj/unit$i.as.err" >> "$W/obj/unit$i.log"; return 1; }
  local t0=$(date +%s.%N)
  if [ "$WEAKEN" = 1 ]; then
    local syms; syms=$(${CROSS}nm "$o" | awk '$2=="T" && $3 ~ /^(__sla_|sa_f___sla_)/ {print $3}')
    if [ -n "$syms" ]; then
      local args=""; for sym in $syms; do args="$args --weaken-symbol=$sym"; done
      ${CROSS}objcopy $args "$o" || { echo "unit$i WEAKEN FAILED" >> "$W/obj/unit$i.log"; return 1; }
    fi
  fi
  echo "$(echo "$(date +%s.%N) - $t0" | bc)" > "$W/obj/unit$i.weaken.time"
  [ "${KEEP_S:-0}" = 1 ] || { stat -c%s "$s" > "$W/obj/unit$i.s.size"; rm -f "$s"; }
}
export -f build_unit assemble_unit
export WORK REPO TEST_SLA SA BASM_ENV AS_FLAGS CROSS WEAKEN
t=$(now)
seq 0 $((K-1)) | xargs -P "${PAR_B:-1}" -I{} bash -c 'build_unit {}'
tlog "dump+build-asm phase $(echo "$(now) - $t" | bc)s"
t=$(now)
seq 0 $((K-1)) | xargs -P "${PAR_A:-1}" -I{} bash -c 'assemble_unit {}'
tlog "as+weaken phase $(echo "$(now) - $t" | bc)s"
FAIL=0
for i in $(seq 0 $((K-1))); do grep -q "FAILED" "$WORK/obj/unit$i.log" 2>/dev/null && { FAIL=1; cat "$WORK/obj/unit$i.log"; }; done
[ $FAIL = 1 ] && { tlog "UNITS FAILED"; exit 1; }

t=$(now)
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
open(sys.argv[2], "w").write("\n".join([f"@extern main() -> {sig}"] + externs) + "\n")
PY
"$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$WORK/runtime.err" \
  && sed -i -E "s/\.equ SA_HEAP_BYTES, [0-9]+/.equ SA_HEAP_BYTES, ${HEAP:-1000000000}/" "$WORK/runtime.s" \
  && ${CROSS}as -o "$WORK/obj/runtime.o" "$WORK/runtime.s" \
  || { tlog "RUNTIME FAILED"; tail -5 "$WORK/runtime.err"; exit 1; }
tlog "runtime $(echo "$(now) - $t" | bc)s"
t=$(now)
/usr/bin/time -f "%e %M" -o "$WORK/ld.time" $LINKER ${LDFLAGS_EXTRA:-} -o "$WORK/opencode-sla" "$WORK"/obj/unit*.o "$WORK/obj/runtime.o" 2> "$WORK/ld.err" \
  || { tlog "LINK FAILED"; head -20 "$WORK/ld.err"; exit 1; }
tlog "link $(echo "$(now) - $t" | bc)s ($(cat $WORK/ld.time))"
ls -la "$WORK/opencode-sla" | tee -a "$WORK/stages.log"
${CROSS}size "$WORK/opencode-sla" | tee -a "$WORK/stages.log"
python3 - "$WORK" <<'PY' | tee -a "$WORK/stages.log"
import glob,sys,os
W=sys.argv[1]
def col(ext):
    t=m=0.0
    for p in glob.glob(W+"/obj/unit*."+ext+".time"):
        a=open(p).read().split()
        if not a: continue
        t+=float(a[0]); m=max(m,float(a[1]) if len(a)>1 else 0)
    return t,m
for e in ("dump","basm","as"):
    t,m=col(e); print(f"sum {e}: {t:.1f} cpu-s(wall per unit summed), peak RSS {m/1024:.0f} MB")
w=sum(float(open(p).read() or 0) for p in glob.glob(W+"/obj/unit*.weaken.time")); print(f"sum weaken: {w:.1f}s")
sa=sum(os.path.getsize(p) for p in glob.glob(W+"/obj/unit*.x.sa")); print(f"total SA bytes: {sa}")
s=sum(int(open(p).read()) for p in glob.glob(W+"/obj/unit*.s.size")); print(f"total .s bytes: {s}")
PY
tlog "done"
