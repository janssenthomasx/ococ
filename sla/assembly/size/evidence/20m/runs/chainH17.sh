#!/bin/bash
# H17: H16 + SA_IMM32_ZX (mov r64, 1..0xFFFFFFFF -> mov r32)
cd /workspace/work/sla-size
while ! grep -q ICFDONE full/qicf_H16.log 2>/dev/null; do sleep 10; done
export EXTRA="SA_XMM15_ZERO=1" SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qR.sh r20H17 /workspace/work/sla-size/full/sa_H17.exe SA_REGALLOC=1 SA_XMM15_ZERO=1
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qfin2.sh H17 /workspace/work/sla-size/full/sa_H17.exe
echo CHAINDONE >> full/qfin_H17.log
TSX=/workspace/work/sla-size/full/ts_H12.exe run/qicf.sh H17 /workspace/work/sla-size/full/sa_H17.exe
