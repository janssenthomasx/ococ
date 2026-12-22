#!/bin/bash
# H16: H15 + SA_MOVE_ELIDE_ZFILL=4 (zero up to 4 uncovered words of *t explicitly)
cd /workspace/work/sla-size
while ! grep -q ICFDONE full/qicf_H15.log 2>/dev/null; do sleep 10; done
export EXTRA="SA_XMM15_ZERO=1" SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qR.sh r20H16 /workspace/work/sla-size/full/sa_H16.exe SA_REGALLOC=1 SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qfin2.sh H16 /workspace/work/sla-size/full/sa_H16.exe
echo CHAINDONE >> full/qfin_H16.log
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qicf.sh H16 /workspace/work/sla-size/full/sa_H16.exe
