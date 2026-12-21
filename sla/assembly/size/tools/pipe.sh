#!/usr/bin/env bash
# usage: pipe.sh <tag> <harness.sla> <outdir> [test_sla] [sa]
set -u
tag=$1; h=$2; out=$3; TS=${4:-/workspace/work/sla-size/sla-frontend/_build/default/test/test_sla.exe}; SA=${5:-/workspace/work/sla-size/ocaml-sci/_build/default/bin/main.exe}
mkdir -p $out; export SA_MAX_SOURCE_BYTES=268435456
T() { local s=$(date +%s.%N); "$@"; local rc=$?; echo "$(echo "$(date +%s.%N) - $s" | bc)" ; return $rc; }
s=$(date +%s.%N); /usr/bin/time -f "%e %M" -o $out/$tag.dump.time "$TS" --dump-sa "$h" > $out/$tag.sa 2> $out/$tag.dump.err || { echo "$tag DUMP FAIL"; tail -3 $out/$tag.dump.err; exit 1; }
/usr/bin/time -f "%e %M" -o $out/$tag.basm.time "$SA" build-asm --fn-size-error ${FNS:-200000} $out/$tag.sa -o $out/$tag.s 2> $out/$tag.basm.err || { echo "$tag BASM FAIL"; grep -v warning $out/$tag.basm.err | tail -5; exit 1; }
sed -i -E "s/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, ${HEAP:-2000000000}/" $out/$tag.s
/usr/bin/time -f "%e %M" -o $out/$tag.as.time x86_64-linux-gnu-as -o $out/$tag.o $out/$tag.s || { echo "$tag AS FAIL"; exit 1; }
x86_64-linux-gnu-ld -o $out/$tag.bin $out/$tag.o || { echo "$tag LD FAIL"; exit 1; }
(ulimit -s unlimited; /usr/bin/time -f "%e %M" -o $out/$tag.run.time timeout ${RUNTO:-300} qemu-x86_64 -s 1073741824 $out/$tag.bin > $out/$tag.out 2> $out/$tag.run.err); echo "rc=$?" > $out/$tag.rc
echo "$tag sa=$(stat -c%s $out/$tag.sa) s=$(stat -c%s $out/$tag.s) text=$(x86_64-linux-gnu-size $out/$tag.o | awk 'NR==2{print $1}') dump=$(cat $out/$tag.dump.time) basm=$(cat $out/$tag.basm.time) as=$(cat $out/$tag.as.time) run=$(cat $out/$tag.run.time 2>/dev/null) $(cat $out/$tag.rc) lines=$(wc -l < $out/$tag.out)"
