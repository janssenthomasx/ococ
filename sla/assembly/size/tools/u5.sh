#!/bin/bash
# u5.sh <sa.exe> <in.x.sa> <tag> [env...]: unit5 build-asm --object + as, print .text size
S=/workspace/work/sla-size; SAE=$1; IN=$2; T=$3; shift 3
unset http_proxy https_proxy; export SA_STD_PATH=/workspace/work/sci
D="SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_REGALLOC=1 SA_XMM15_ZERO=1 $*"
O=$S/work20/t/u5_$T
/usr/bin/time -f "%e" -o $O.bt env $D $SAE build-asm $IN --object --fn-size-error 600000 -o $O.s 2> $O.err || { echo FAIL; tail -3 $O.err; exit 1; }
x86_64-linux-gnu-as --reduce-memory-overheads $O.s -o $O.o 2>>$O.err
python3 - $O.o <<'P'
import subprocess,sys
out=subprocess.run(['x86_64-linux-gnu-size','-A',sys.argv[1]],capture_output=True,text=True).stdout
t=sum(int(l.split()[1]) for l in out.splitlines() if l.startswith('.text'))
print('text',t)
P
echo "basm $(cat $O.bt)s"
