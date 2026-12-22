#!/bin/bash
# H17 rest of chain (r20H17 already started by chainH17.sh, parent killed)
cd /workspace/work/sla-size
while ! grep -q QDONE full/qr20H17.log 2>/dev/null; do sleep 10; done
export EXTRA="SA_XMM15_ZERO=1" SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qfin2.sh H17 /workspace/work/sla-size/full/sa_H17.exe
echo CHAINDONE >> full/qfin_H17.log
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qicf.sh H17 /workspace/work/sla-size/full/sa_H17.exe
