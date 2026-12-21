#!/bin/bash
source /workspace/tools/sla-size-env.sh
export SA_STD_PATH=/workspace/work/sci HEAP=268435456 FNS=600000 RUNTO=300
cd /workspace/work/sla-size/run; C=/workspace/work/sla-size/ococ/sla/crates
printf '#!/bin/sh\nSLA_MOVE=0 exec /workspace/work/sla-size/run/test_sla.p2b "$@"\n' > g38/ts.p2bmoveoff; chmod +x g38/ts.p2bmoveoff
printf '#!/bin/sh\nSLA_REL_OUTLINE=0 exec /workspace/work/sla-size/run/test_sla.p2b "$@"\n' > g38/ts.p2brel0; chmod +x g38/ts.p2brel0
for p in tui_graphics/tests/tg_probe auth_models/tests/am_probe auth_models/tests/am_probe2 config_watch/tests/probe_aggvec; do
  n=$(basename $p)
  for arm in off:./test_sla.off p1:./test_sla.new p2:g38/ts.p2brel0 p2moveoff:g38/ts.p2bmoveoff p2b:./test_sla.p2b; do
    a=${arm%%:*}; ts=${arm#*:}
    ./pipe.sh ${n}_$a $C/$p.sla g38/out $ts ./sa.final >> g38/summary.txt 2>&1
    echo "$n $a md5=$(md5sum < g38/out/${n}_$a.out | cut -c1-12) $(cat g38/out/${n}_$a.rc 2>/dev/null) lines=$(wc -l < g38/out/${n}_$a.out 2>/dev/null)" >> g38/table.txt
    rm -f g38/out/${n}_$a.s g38/out/${n}_$a.bin
  done
  # interpreter reference
  timeout 120 ./test_sla.p2b $C/$p.sla > g38/out/${n}_interp.out 2>&1; echo "$n interp md5=$(md5sum < g38/out/${n}_interp.out | cut -c1-12) rc=$? lines=$(wc -l < g38/out/${n}_interp.out)" >> g38/table.txt
done; echo DONE >> g38/table.txt
