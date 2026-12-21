#!/usr/bin/env bash
# dif.sh <outdir> <test_sla> <sa>: run the 25 crate harnesses (whole mode) and compare stdout with the original arm (base/xbase)
cd /workspace/work/sla-size/run
O=$1; TS=$2; SA=$3; C=/workspace/work/sla-size/ococ/sla/crates
mkdir -p $O; : > $O/summary.txt
for c in $(cat crates.txt crates2.txt | grep -vx cli); do
  case $c in generate_ops) export FNS=600000 HEAP=256000000;; *) export FNS=600000 HEAP=2000000000;; esac
  export RUNTO=900
  ./pipe.sh $c $C/$c/tests/${c}_harness.sla $O $TS $SA >> $O/summary.txt 2>&1
  ref=base/$c.out; [ -f $ref ] || ref=xbase/$c.out
  if cmp -s $ref $O/$c.out; then echo "DIFF0 $c $(wc -l < $O/$c.out) lines" >> $O/summary.txt; else echo "DIFFX $c ref=$(wc -l < $ref) new=$(wc -l < $O/$c.out)" >> $O/summary.txt; fi
  rm -f $O/$c.s $O/$c.bin
done
echo DONE >> $O/summary.txt
