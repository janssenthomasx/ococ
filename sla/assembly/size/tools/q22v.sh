#!/bin/bash
S=/workspace/work/sla-size; F=$S/full; R=$S/ococ; C=$R/sla/crates
unset http_proxy https_proxy
export SA_STD_PATH=/workspace/work/sci
DENV="SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1"
L=$F/q22v.log
# 1. object-mode crate harnesses with every switch (D backend, memcpy frontend)
for c in json qr mime fuzzy tui_input tool_edit config_load message_json; do
  env $DENV SA_HEAP_MB=1907 LDX=--gc-sections bash $S/run/objpipe.sh $c $C/$c/tests/${c}_harness.sla $S/run/o22D $F/ts_M.exe $F/sa_D.exe >> $L 2>&1
done
echo OBJDONE >> $L
# 2. cli p3 harness (per-case heap reset) with D, whole mode
cd $S/run/p3
export TS=$F/ts_M.exe SA=$F/sa_D.exe
env SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 ./cli22.sh d_p3 $C/cli/tests/cli_harness_p3.sla 1900000000 448000000 384000000
for f in d_p3/out.*; do cmp -s $f oracle/oracle.txt && echo "$f == oracle" || echo "$f DIFF $(wc -l < $f)"; done >> $L 2>&1
cat d_p3/log.txt >> $L; rm -f d_p3/cli.s d_p3/cli.sa d_p3/cli.o
echo P3DONE >> $L
# 3. full build V (vgrow frontend)
echo "== V start $(date +%T)" >> $L
env HEAP_MB=954 BASM_ENV="$DENV" bash $S/tools/full_build.sh $R $F/r22V 32 $F/ts_V.exe $F/sa_D.exe > $F/r22V.log 2>&1
echo "== V rc=$? $(date +%T)" >> $L
bash $S/tools/smoke.sh $F/r22V/opencode-sla >> $L 2>&1
( cd $F/r22V && x86_64-linux-gnu-ld --gc-sections -o opencode-sla.gc obj/unit*.o obj/runtime.o 2> ld_gc.err; echo "gc rc=$?"; ls -l opencode-sla.gc; x86_64-linux-gnu-size opencode-sla.gc ) >> $L 2>&1
bash $S/tools/smoke.sh $F/r22V/opencode-sla.gc >> $L 2>&1
for d in r22D r22V; do n=0; for o in $F/$d/obj/unit*.o; do k=$(x86_64-linux-gnu-readelf -rW $o | grep -c 'sa_heap_free'); n=$((n+k)); done; echo "$d free call sites: $n" >> $L; done
echo VDONE >> $L
