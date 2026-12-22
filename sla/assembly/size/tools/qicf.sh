#!/bin/bash
# qicf.sh <tag> <sa.exe>: ICF equivalence in object mode, NO gc-sections: all 25 crates + cli harness (nr, p3) via --object + runtime.o + ld.lld --icf=all
S=/workspace/work/sla-size; C=$S/ococ/sla/crates; T=$1; SAE=$2; TSX=${TSX:-$S/full/ts_H6.exe}
unset http_proxy https_proxy
export SA_STD_PATH=/workspace/work/sci
export SA_NO_INLINE=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_REGALLOC=1 $EXTRA
L=$S/full/qicf_$T.log; : > $L; cd $S/run
echo "== start $(date +%T)" >> $L
for c in $(cat crates.txt crates2.txt | grep -vx cli); do
  env SA_FUNCTION_SECTIONS=1 SA_HEAP_MB=1907 LDX= RUNTO=900 bash $S/run/objpipe_icf.sh $c $C/$c/tests/${c}_harness.sla $S/run/i_$T $TSX $SAE 2>/dev/null | grep -v Warning >> $L
  rm -f $S/run/i_$T/$c.o $S/run/i_$T/$c.sa
done
echo "CRATES DIFF0: $(grep -c DIFF0 $L)" >> $L
for h in cli_harness cli_harness_p3; do
  env SA_FUNCTION_SECTIONS=1 SA_HEAP_MB=1907 LDX= RUNTO=900 bash $S/run/objpipe_icf.sh $h $C/cli/tests/$h.sla $S/run/i_$T $TSX $SAE 2>/dev/null | grep -v Warning >> $L
  cmp -s $S/run/i_$T/$h.out $S/run/p3/oracle/oracle.txt && echo "$h ICF == oracle ($(wc -l < $S/run/i_$T/$h.out) lines)" >> $L || echo "$h ICF DIFF oracle ($(wc -l < $S/run/i_$T/$h.out) lines)" >> $L
done
echo "ICFDONE $(date +%T)" >> $L
