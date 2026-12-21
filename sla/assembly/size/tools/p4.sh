#!/bin/bash
source /workspace/tools/sla-size-env.sh
source /workspace/tools/sla-size-env.sh 2>/dev/null
cd /workspace/work/sla-size
R=/workspace/work/sla-size/ococ; TS=/workspace/work/sla-size/run/test_sla.p2b; SA=/workspace/work/sla-size/run/sa.final
BASM_ENV="SA_NO_INLINE=1" bash tools/full_build.sh $R full/fin 32 $TS $SA > full/fin.log 2>&1
BASM_ENV="SA_INLINE_MAX_BODY=16 SA_INLINE_MAX_INNER_CALLS=0" bash tools/full_build.sh $R full/tiny 32 $TS $SA > full/tiny.log 2>&1
BASM_ENV="SA_P4_DEFAULT=1" bash tools/full_build.sh $R full/inl 32 $TS $SA > full/inl.log 2>&1
echo P4DONE > full/p4.done
