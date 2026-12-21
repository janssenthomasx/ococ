#!/bin/bash
# cli.sh <arm> <harness> <heap...>: dump+basm once, then as/ld/run per heap value
source /workspace/tools/sla-size-env.sh
export SA_STD_PATH=/workspace/work/sci SA_MAX_SOURCE_BYTES=536870912
cd /workspace/work/sla-size/run/p3; A=$1; H=$2; shift 2; mkdir -p $A; L=$A/log.txt
TS=/workspace/work/sla-size/run/test_sla.p2b; SA=/workspace/work/sla-size/run/sa.final
[ -f $A/cli.s ] || { /usr/bin/time -f "%e %M" -o $A/dump.time $TS --dump-sa $H > $A/cli.sa 2> $A/dump.err || { echo DUMPFAIL >> $L; tail -3 $A/dump.err >> $L; exit 1; }
  /usr/bin/time -f "%e %M" -o $A/basm.time $SA build-asm --fn-size-error 600000 $A/cli.sa -o $A/cli.s 2> $A/basm.err || { echo BASMFAIL >> $L; grep -v warning $A/basm.err | tail -3 >> $L; exit 1; }; }
for hp in "$@"; do
  sed -E "s/SA_HEAP_BYTES,[[:space:]]*[0-9]+/SA_HEAP_BYTES, $hp/" $A/cli.s > $A/h.s
  /usr/bin/time -f "%e %M" -o $A/as.time x86_64-linux-gnu-as -o $A/cli.o $A/h.s 2>/dev/null || { echo "heap=$hp ASFAIL" >> $L; continue; }
  rm -f $A/h.s; x86_64-linux-gnu-ld -o $A/cli.bin $A/cli.o 2>/dev/null
  (ulimit -s unlimited; cd /workspace/work/sla-size/run; /usr/bin/time -f "%e %M" -o /workspace/work/sla-size/run/p3/$A/run.time timeout 900 qemu-x86_64 -s 1073741824 /workspace/work/sla-size/run/p3/$A/cli.bin > /workspace/work/sla-size/run/p3/$A/out.$hp 2> /workspace/work/sla-size/run/p3/$A/err.$hp); rc=$?
  echo "heap=$hp rc=$rc lines=$(wc -l < $A/out.$hp) run=$(tail -1 $A/run.time) as=$(cat $A/as.time) err=$(head -c 120 $A/err.$hp | tr '\n' ' ')" >> $L
done; echo "text=$(x86_64-linux-gnu-size $A/cli.o | awk 'NR==2{print $1}')" >> $L; echo DONE >> $L
