#!/bin/bash
# qf.sh <outdir> <filter.py|''> crates... : obj-mode harness with all density switches + optional asm filter
S=/workspace/work/sla-size; F=$S/full; C=$S/ococ/sla/crates; O=$1; FL=$2; shift 2
unset http_proxy https_proxy
for c in "$@"; do
  env SFILT=$FL SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 ${XENV:-} SA_HEAP_MB=1907 LDX=--gc-sections SA_STD_PATH=/workspace/work/sci bash $S/run/objpipe_f.sh $c $C/$c/tests/${c}_harness.sla $O $F/ts_V.exe ${SAX:-$F/sa_D.exe} 2>/dev/null | grep -v Warning
done
