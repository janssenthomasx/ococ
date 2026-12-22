#!/bin/bash
# ut.sh <label> <unit#> [FRONTEND ENV...]: dump unit with frontend env, strip stubs, build-asm (regalloc config), as, .text
L=$1; i=$2; shift 2
S=/workspace/work/sla-size; W=$S/full/r22F; R=$S/ococ
unset http_proxy https_proxy; export SA_STD_PATH=/workspace/work/sci SA_MAX_SOURCE_BYTES=536870912
stubs=$(python3 -c "import json;print(' '.join(json.load(open('$W/units/units.json'))['units'][$i]['stubs']))")
env "$@" $S/full/ts_V.exe --dump-sa $W/units/unit$i.sla > $L.sa 2>$L.derr || { echo DUMPFAIL; exit 1; }
python3 $R/sla/assembly/strip_stubs.py $L.sa $L.x.sa $stubs >/dev/null 2>&1
./sw.sh $L ${SAE:-$S/full/sa_X.exe} $L.x.sa SA_SLOT_SHARE=1 SA_IMM32_MOV=1 SA_ALLOC_DIE=1 SA_MEMCPY_CALL=1 SA_REGALLOC=1
echo "  sa_lines=$(wc -l < $L.x.sa)"; rm -f $L.sa
