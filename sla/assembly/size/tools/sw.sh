#!/bin/bash
# sw.sh <label> <sa.exe> <unit.x.sa> [ENV...] : build-asm --object + as, print .text size
L=$1; SA=$2; U=$3; shift 3
unset http_proxy https_proxy
env SA_NO_INLINE=1 SA_FUNCTION_SECTIONS=1 SA_NO_ALLOC_INLINE=1 "$@" $SA build-asm $U --object --fn-size-error 5000 -o $L.s 2>$L.err || { echo "$L BASM FAIL"; tail -3 $L.err; exit 1; }
x86_64-linux-gnu-as --reduce-memory-overheads -o $L.o $L.s 2>/dev/null || { echo "$L AS FAIL"; exit 1; }
T=$(x86_64-linux-gnu-size -A $L.o | awk '$1 ~ /^\.text/ {s+=$2} END{print s}')
echo "$L text=$T o=$(stat -c%s $L.o) s=$(stat -c%s $L.s)"
rm -f $L.s
