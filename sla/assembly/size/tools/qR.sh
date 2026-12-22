#!/bin/bash
# qR.sh <tag> <sa.exe> [extra basm env]: full build with V frontend + density switches + extra, smoke
S=/workspace/work/sla-size; F=$S/full; R=$S/ococ
unset http_proxy https_proxy
export SA_STD_PATH=/workspace/work/sci
T=$1; SAE=$2; shift 2
DENV="SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 $*"
L=$F/q$T.log; : > $L
echo "== $T start $(date +%T) env=$DENV" >> $L
env HEAP_MB=954 BASM_ENV="$DENV" bash $S/tools/full_build.sh $R $F/$T 32 ${TSX:-$F/ts_V.exe} $SAE > $F/$T.log 2>&1
echo "== $T rc=$? $(date +%T)" >> $L
ls -l $F/$T/opencode-sla >> $L; x86_64-linux-gnu-size $F/$T/opencode-sla >> $L
bash $S/tools/smoke.sh $F/$T/opencode-sla >> $L 2>&1
echo QDONE >> $L
