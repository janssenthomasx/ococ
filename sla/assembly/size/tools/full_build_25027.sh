#!/bin/bash
# full_build_25027.sh: full-machine SLA build of opencode-sla for the 25027 host (8 cores / 16 GB).
# Wraps tools/full_build.sh (same stages: assemble_units -> dump-sa -> strip_stubs -> build-asm --object
# -> as + weaken -> runtime.o -> ld) with parallelism sized from the sandbox measurements
# (2026-12-21, K=32, Phase 2b, per-unit peaks: dump 133 MB, build-asm 367 MB, as 891 MB with
# --reduce-memory-overheads; ld 50 MB). 8 x 367 MB + 6 x 891 MB stays well under 16 GB.
#
# Usage: full_build_25027.sh <ococ-repo> <workdir> <test_sla.exe> <sa main.exe> [K]
# Env overrides (all optional):
#   PAR_B   build-asm jobs (default: nproc, max 8)
#   PAR_A   as jobs        (default: 6; memory-bound, ~0.9 GB each)
#   K       units          (default 32; 48 balances 8 cores better, same total work)
#   BASM_ENV               (default SA_NO_INLINE=1, the measured default; see report Phase 4)
#   HEAP    runtime SA_HEAP_BYTES (default 1000000000)
#   LINKER  (default: ${CROSS}ld; ld.lld works, --icf=safe gives ~0 because SA emits one .text per unit)
# On an x86-64 host CROSS is empty (native binutils) and the smoke check runs the binary directly;
# on aarch64 it uses x86_64-linux-gnu- binutils and qemu-x86_64.
set -u
REPO=${1:?ococ repo}; WORK=${2:?workdir}; TS=${3:?test_sla.exe}; SA=${4:?sa main.exe}; K=${5:-${K:-32}}
HERE=$(cd "$(dirname "$0")" && pwd)
NP=$(nproc); [ "$NP" -gt 8 ] && NP=8
export PAR_B=${PAR_B:-$NP}
export PAR_A=${PAR_A:-6}
export BASM_ENV=${BASM_ENV:-SA_NO_INLINE=1}
export HEAP=${HEAP:-1000000000}
if [ "$(uname -m)" = x86_64 ]; then export CROSS=${CROSS:-}; RUN=""; else export CROSS=${CROSS:-x86_64-linux-gnu-}; RUN="qemu-x86_64"; fi
export SA_STD_PATH=${SA_STD_PATH:?set SA_STD_PATH to the sci checkout (sa_std root)}
# memory guard: refuse to start if less than 12 GB is available
avail=$(awk '/MemAvailable/{print int($2/1024)}' /proc/meminfo)
[ "$avail" -lt 12000 ] && { echo "only ${avail} MB available; lower PAR_A/PAR_B"; exit 2; }
for t in python3 bc /usr/bin/time ${CROSS}as ${CROSS}nm ${CROSS}objcopy ${LINKER:-${CROSS}ld}; do
  command -v $t >/dev/null || { echo "missing tool: $t"; exit 2; }; done
echo "25027 build: K=$K PAR_B=$PAR_B PAR_A=$PAR_A BASM_ENV='$BASM_ENV' CROSS='${CROSS}'"
bash "$HERE/full_build.sh" "$REPO" "$WORK" "$K" "$TS" "$SA" || exit 1
B="$WORK/opencode-sla"
ls -la "$B"; ${CROSS}size "$B"
# smoke: --version / --help / run --help must print (compare against an OCaml build's output if SMOKE_REF is set)
for a in "--version" "--help" "run --help"; do
  n=$(echo $a | tr -d ' -'); timeout 60 $RUN "$B" $a > "$WORK/smoke.$n" 2>&1; rc=$?
  if [ -n "${SMOKE_REF:-}" ]; then cmp -s "$SMOKE_REF/$n.txt" "$WORK/smoke.$n" && echo "SAME rc=$rc: $a" || echo "DIFF rc=$rc: $a"
  else echo "rc=$rc $(wc -c < "$WORK/smoke.$n") B: $a"; fi
done
