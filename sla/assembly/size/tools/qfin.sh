#!/bin/bash
# qfin.sh <tag> <sa.exe>: final-config equivalence: 25-crate whole-mode diff, obj harnesses, cli vs OCaml oracle
S=/workspace/work/sla-size; F=$S/full; C=$S/ococ/sla/crates; T=$1; SAE=$2; TSX=${TSX:-$F/ts_G.exe}
unset http_proxy https_proxy
export SA_STD_PATH=/workspace/work/sci
export SA_NO_INLINE=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_REGALLOC=1
L=$F/qfin_$T.log; : > $L
echo "== start $(date +%T) ts=$TSX" >> $L
cd $S/run/p3
export TS=$TSX SA=$SAE
./cli22.sh ${T}_nr $C/cli/tests/cli_harness.sla 1900000000 1300000000 1000000000
./cli22.sh ${T}_p3 $C/cli/tests/cli_harness_p3.sla 1900000000 448000000 384000000
for a in ${T}_nr ${T}_p3; do for f in $a/out.*; do cmp -s $f oracle/oracle.txt && echo "$f == oracle" || echo "$f DIFF $(wc -l < $f)"; done; cat $a/log.txt; done >> $L 2>&1
rm -f ${T}_*/cli.s ${T}_*/cli.sa ${T}_*/cli.o
echo "CLIDONE $(date +%T)" >> $L
for c in json qr mime fuzzy tui_input tool_edit config_load message_json; do
  env SA_FUNCTION_SECTIONS=1 SA_HEAP_MB=1907 LDX=--gc-sections bash $S/run/objpipe.sh $c $C/$c/tests/${c}_harness.sla $S/run/o_$T $TSX $SAE 2>/dev/null | grep -v Warning >> $L
done
echo "OBJDONE $(date +%T)" >> $L
cd $S/run && ./dif.sh $S/run/d_$T $TSX $SAE
echo "DIFF0 count: $(grep -c DIFF0 d_$T/summary.txt)" >> $L; grep DIFFX d_$T/summary.txt >> $L
echo "FINDONE $(date +%T)" >> $L
