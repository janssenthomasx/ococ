#!/bin/bash
source /workspace/tools/sla-size-env.sh
cd /workspace/work/sla-size
BASM_ENV="SA_NO_INLINE=1" bash tools/full_build.sh /workspace/work/sla-size/ococ full/rel 32 /workspace/work/sla-size/run/test_sla.p2b /workspace/work/sla-size/run/sa.rel > full/rel.log 2>&1
bash tools/smoke.sh full/rel/opencode-sla > full/rel/smoke.txt 2>&1
cd run && ./dif.sh rel /workspace/work/sla-size/run/test_sla.p2b /workspace/work/sla-size/run/sa.rel
echo RELDONE > /workspace/work/sla-size/full/rel.done
