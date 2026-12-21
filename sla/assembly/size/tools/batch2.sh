#!/usr/bin/env bash
# batch2.sh <arm-dir> <test_sla> <sa>
arm=$1; TS=$2; SA=$3
C=/workspace/work/sla-size/ococ/sla/crates
while read c h; do [ -z "$c" ] && continue; h=${h:-${c}_harness.sla}
  if [ $c = generate_ops ]; then export HEAP=268435456 FNS=600000; else unset HEAP FNS; fi
  ./pipe.sh $c $C/$c/tests/$h $arm $TS $SA >> $arm/summary.txt 2>&1
done < crates.txt
echo DONE >> $arm/summary.txt
