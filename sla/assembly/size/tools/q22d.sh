#!/bin/bash
S=/workspace/work/sla-size; F=$S/full; R=$S/ococ
unset http_proxy https_proxy
DENV="SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1"
L=$F/q22d.log
echo "== D start $(date +%T)" >> $L
env HEAP_MB=954 BASM_ENV="$DENV" bash $S/tools/full_build.sh $R $F/r22D 32 $F/ts_M.exe $F/sa_D.exe > $F/r22D.log 2>&1
echo "== D rc=$? $(date +%T)" >> $L
bash $S/tools/smoke.sh $F/r22D/opencode-sla >> $L 2>&1
( cd $F/r22D && x86_64-linux-gnu-ld --gc-sections -o opencode-sla.gc obj/unit*.o obj/runtime.o 2> ld_gc.err; echo "gc rc=$?"; ls -l opencode-sla.gc; x86_64-linux-gnu-size opencode-sla.gc ) >> $L 2>&1
bash $S/tools/smoke.sh $F/r22D/opencode-sla.gc >> $L 2>&1
echo SMOKEDONE >> $L
# cli vs oracle (whole mode: slot share + imm32 + no alloc inline apply; object-only switches do not)
cd $S/run/p3
export TS=$F/ts_M.exe SA=$F/sa_D.exe SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1
./cli22.sh d_nr $R/sla/crates/cli/tests/cli_harness.sla 1900000000 1300000000 1000000000
./cli22.sh d_p3 $S/run/p3/cli_harness_p3.sla 1900000000 448000000 384000000
for a in d_nr d_p3; do for f in $a/out.*; do cmp -s $f oracle/oracle.txt && echo "$f == oracle" || echo "$f DIFF $(wc -l < $f)"; done; done >> $L 2>&1
cat d_nr/log.txt d_p3/log.txt >> $L
rm -f d_nr/cli.s d_p3/cli.s d_nr/cli.sa d_p3/cli.sa d_nr/cli.o d_p3/cli.o
echo CLIDONE >> $L
cd $S/run && ./dif.sh $S/run/d22D $F/ts_M.exe $F/sa_D.exe
echo "DIFF0 count: $(grep -c DIFF0 d22D/summary.txt)" >> $L; grep DIFFX d22D/summary.txt >> $L
echo QDDONE >> $L
