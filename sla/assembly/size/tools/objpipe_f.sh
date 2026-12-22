#!/usr/bin/env bash
# objpipe.sh <tag> <harness.sla> <outdir> <test_sla> <sa>: crate harness through --object + --runtime (one unit + runtime.o), run, compare with base
set -u
tag=$1; h=$2; out=$3; TS=$4; SA=$5
mkdir -p $out; export SA_MAX_SOURCE_BYTES=268435456 SA_STD_PATH=${SA_STD_PATH:-/workspace/work/sci}
"$TS" --dump-sa "$h" > $out/$tag.sa 2> $out/$tag.dump.err || { echo "$tag DUMP FAIL"; exit 1; }
"$SA" build-asm $out/$tag.sa --object --fn-size-error ${FNS:-600000} -o $out/$tag.s 2> $out/$tag.basm.err || { echo "$tag BASM FAIL"; grep -v warning $out/$tag.basm.err | tail -3; exit 1; }
[ -n "${SFILT:-}" ] && { python3 $SFILT $out/$tag.s $out/$tag.f.s 2>$out/$tag.filt.err && mv $out/$tag.f.s $out/$tag.s || { echo "$tag FILT FAIL"; exit 1; }; }
python3 - $out/$tag.sa $out/$tag.rt.sa <<'PY'
import re,sys
ext=[];seen=set();sig="void"
for l in open(sys.argv[1]):
    if l.startswith("@extern "):
        n=l.split("(")[0].split()[-1]
        if n not in seen: seen.add(n); ext.append(l.rstrip("\n"))
    elif l.startswith("@main"):
        m=re.search(r"@main\(\)\s*->\s*(\w+)",l)
        if m: sig=m.group(1)
open(sys.argv[2],"w").write("\n".join([f"@extern main() -> {sig}"]+ext)+"\n")
PY
"$SA" build-asm $out/$tag.rt.sa --runtime -o $out/$tag.rt.s 2> $out/$tag.rt.err || { echo "$tag RT FAIL"; tail -3 $out/$tag.rt.err; exit 1; }
x86_64-linux-gnu-as -o $out/$tag.o $out/$tag.s && x86_64-linux-gnu-as -o $out/$tag.rt.o $out/$tag.rt.s || { echo "$tag AS FAIL"; exit 1; }
x86_64-linux-gnu-ld ${LDX:-} -o $out/$tag.bin $out/$tag.o $out/$tag.rt.o 2> $out/$tag.ld.err || { echo "$tag LD FAIL"; head -3 $out/$tag.ld.err; exit 1; }
(ulimit -s unlimited; timeout ${RUNTO:-300} qemu-x86_64 -s 1073741824 $out/$tag.bin > $out/$tag.out 2> $out/$tag.run.err); rc=$?
ref=/workspace/work/sla-size/run/base/$tag.out; [ -f $ref ] || ref=/workspace/work/sla-size/run/xbase/$tag.out
if cmp -s $ref $out/$tag.out; then r=DIFF0; else r="DIFFX ref=$(wc -l < $ref) new=$(wc -l < $out/$tag.out)"; fi
echo "$tag rc=$rc $r text=$(x86_64-linux-gnu-size $out/$tag.o | awk 'NR==2{print $1}') lines=$(wc -l < $out/$tag.out)"
rm -f $out/$tag.s $out/$tag.rt.s
