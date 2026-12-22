#!/bin/bash
S=/workspace/work/sla-size; F=$S/full; R=$S/ococ; C=$R/sla/crates
unset http_proxy https_proxy
L=$F/q22w.log
cd $S/run/p3
export TS=$F/ts_V.exe SA=$F/sa_D.exe SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1
./cli22.sh v_nr $C/cli/tests/cli_harness.sla 1900000000 1300000000 1000000000
./cli22.sh v_p3 $C/cli/tests/cli_harness_p3.sla 1900000000 448000000 384000000
for a in v_nr v_p3; do for f in $a/out.*; do cmp -s $f oracle/oracle.txt && echo "$f == oracle" || echo "$f DIFF $(wc -l < $f)"; done; done >> $L 2>&1
cat v_nr/log.txt v_p3/log.txt >> $L; rm -f v_*/cli.s v_*/cli.sa v_*/cli.o
echo CLIDONE >> $L
cd $S/run && ./dif.sh $S/run/d22V $F/ts_V.exe $F/sa_D.exe
echo "DIFF0 count: $(grep -c DIFF0 d22V/summary.txt)" >> $L; grep DIFFX d22V/summary.txt >> $L
for c in json fuzzy tui_input tool_edit; do
  env SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_HEAP_MB=1907 LDX=--gc-sections SA_STD_PATH=/workspace/work/sci bash $S/run/objpipe.sh $c $C/$c/tests/${c}_harness.sla $S/run/o22V $F/ts_V.exe $F/sa_D.exe 2>/dev/null | grep -v Warning >> $L
done
echo QWDONE >> $L
