#!/bin/bash
# H18: H17 + SA_PUSH_IMM + SA_ABS32_K + SA_EPI_STUB + SA_PRO_STUB + SA_NARROW + SA_XCHG
cd /workspace/work/sla-size
export EXTRA="SA_XMM15_ZERO=1" SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qR.sh r20H18 /workspace/work/sla-size/full/sa_H18.exe SA_REGALLOC=1 SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qfin2.sh H18 /workspace/work/sla-size/full/sa_H18.exe
echo CHAINDONE >> full/qfin_H18.log
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qicf.sh H18 /workspace/work/sla-size/full/sa_H18.exe
