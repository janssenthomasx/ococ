#!/bin/bash
source /workspace/tools/sla-size-env.sh
cd /workspace/work/sla-size/run; O=final; C=/workspace/work/sla-size/ococ/sla/crates
for c in "$@"; do export FNS=600000 HEAP=2000000000 RUNTO=900
 ./pipe.sh $c $C/$c/tests/${c}_harness.sla $O /workspace/work/sla-size/run/test_sla.p2b /workspace/work/sla-size/run/sa.final >> $O/summary.txt 2>&1
 ref=base/$c.out; [ -f $ref ] || ref=xbase/$c.out
 if cmp -s $ref $O/$c.out; then echo "DIFF0 $c $(wc -l < $O/$c.out) lines" >> $O/summary.txt; else echo "DIFFX $c ref=$(wc -l < $ref) new=$(wc -l < $O/$c.out)" >> $O/summary.txt; fi
 rm -f $O/$c.s $O/$c.bin; done; echo DONE >> $O/summary.txt
